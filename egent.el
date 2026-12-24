;;; egent.el --- Interface to coding agents        -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Augusto Stoffel

;; Author: Augusto Stoffel <arstoffel@gmail.com>
;; Keywords: tools, comm
;; Package-Requires: ((emacs "31.1") (futur "2.1") (transient "0.12"))
;; Version: 0

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Egent lets you converse with coding agents from Emacs.  It is
;; multi-backend: this file provides the user interface and a small
;; protocol that backends implement.  The vocabulary is that of the
;; Agent Client Protocol (ACP): a session is a conversation with an
;; agent; each prompt starts a prompt turn, during which the agent
;; streams agent messages and thoughts, makes tool calls, updates its
;; plan and may send permission requests.
;;
;; Backends:
;; - `egent-acp' talks to any ACP agent, such as claude-agent-acp,
;;   pi-acp, codex-acp or gemini.
;; - `egent-claude' talks to Claude Code directly, in its streaming mode.
;; - `egent-t3' drives threads of a T3 Code server.
;;
;; Entry points: `egent-find-session' starts a session and
;; `egent-list-sessions' lists the sessions.
;;
;; Writing a backend: define a struct including `egent--session'
;; with the constructor `egent-BACKEND--session-create' and methods of
;; the generic functions in the "Backend protocol" section below.  The
;; ones that take a backend argument are specialized on
;; `(eql BACKEND)', the :backend property of providers; the library
;; `egent-BACKEND' is loaded on demand.  Backends report
;; what happens with the functions of the "Frontend protocol" section.
;; Asynchronous operations return futurs (see futur.el).

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'futur)
(require 'project)
(require 'tabulated-list)
(require 'transient)
(require 'treesit)

;;; Customization

(defgroup egent nil
  "Interface to coding agents."
  :group 'tools
  :prefix "egent-")

(defcustom egent-providers nil
  "Providers of coding agents known to Egent.
Each element has the form (NAME . PLIST), where NAME is a symbol.
PLIST can contain the following keys:

  :backend The backend symbol, `acp', `claude' or `t3'.
  :wrapper A modifier for every subprocess this provider starts.
           Overrides `egent-command-wrapper', which see.
  :options An alist of (ID . VALUE) config options to set when the
           session starts, for example ((\"model\" . \"haiku\")).  The
           mode is the option \"mode\".

Backends can recognize further keys; for example `acp' requires a
:command entry.  The customization interface offers ready-made PLISTs
for some agents."
  :type
  (cl-labels ((match-provider (sym &optional cmd)
                (lambda (_ it)
                  (and (listp it)
                       (eq sym (plist-get it :backend))
                       (or (not cmd) (equal cmd (plist-get it :command)))))))
    `(alist
      :key-type (symbol :tag "Name")
      :value-type
      (choice
       (sexp :tag "Claude Agent via SDK"
             :match ,(match-provider 'claude))
       (sexp :tag "T3"
             :match ,(match-provider 't3))
       ,@(let ((file (expand-file-name "acp-registry.json"
                                       (file-name-directory
                                        (or (macroexp-file-name)
                                            default-directory)))))
           (unless (file-exists-p file)
             (with-temp-file file
               (url-insert-file-contents
                "https://cdn.agentclientprotocol.com\
/registry/v1/latest/registry.json")))
           (when (file-exists-p file)
             (with-temp-buffer
               (insert-file-contents file)
               (let ((prefix (pcase system-type
                               ('darwin "darwin-")
                               ('windows-nt "windows-")
                               ('gnu/linux "linux-")))
                     (registry (json-parse-buffer :object-type 'alist
                                                  :array-type 'list)))
                 (mapcan
                  (lambda (agent)
                    (let-alist agent
                      (when-let*
                          ((command
                            (cond
                             (.distribution.npx
                              `("npx" "-y" ,.distribution.npx.package
                                ,@.distribution.npx.args))
                             (.distribution.uvx
                              `("uvx" ,.distribution.uvx.package
                                ,@.distribution.uvx.args))
                             ((when-let* ((_ (stringp prefix))
                                          (entry (car (any (lambda (it)
                                                             (string-prefix-p
                                                              prefix
                                                              (symbol-name (car it))))
                                                           .distribution.binary))))
                                ;; Assume the binary is installed on PATH.
                                (cons (file-name-nondirectory
                                       (alist-get 'cmd (cdr entry)))
                                      (alist-get 'args (cdr entry))))))))
                        (list `(sexp :tag ,(concat .name " via ACP")
                                     :match ,(match-provider 'acp command)
                                     :value (:backend acp :command ,command))))))
                  (alist-get 'agents registry))))))
       (sexp :tag "Custom provider")))))

(defcustom egent-default-provider nil
  "Name of the provider to use, or a list of names, or nil for all.
The names are keys of `egent-providers'.  Commands that work with one
provider, such as `egent-find-session', use the first one; commands that
work with several, such as `egent-list-sessions', use all of them.
This can be set as a file or directory local variable.  Buffers
created by Egent inherit the value of the buffer they are created
from."
  :type '(choice (const :tag "All providers" nil)
                 (symbol :tag "Provider")
                 (repeat :tag "Providers" symbol))
  :local t
  :safe (lambda (value)
          (or (symbolp value)
              (and (proper-list-p value) (all #'symbolp value)))))

(defcustom egent-command-wrapper nil
  "A wrapper applied to all subprocesses created by Egent.

It can be a list, a string, or a function.  A list is prepended to the
command line to be sent to `make-process'.  A string does the same,
after being split with `split-string-and-unquote'.  A function receives
as argument a command list and is supposed to return a modified command
list.

Alternatively, you can include a :wrapper property in any provider
definition to override this variable."
  :type '(choice (const :tag "No wrapper" nil)
                 (repeat :tag "Command prefix" string)
                 (string :tag "Command prefix as string")
                 (function :tag "Function"))
  :risky t)

(defcustom egent-buffer-name "*%p: %d*"
  "Name of session buffers.
This is a string passed to `format-spec', where %p stands for the
provider name, %d for the base name of the session directory and %t
for the session title, or \"(untitled)\" if there is none.  It can
also be a function, called with the session, an `egent--session'
object, as its only argument, that returns the name.  Session buffers
are renamed when their title changes."
  :type '(choice string function))

(defcustom egent-prompt-format (propertize "%p> " 'face 'comint-highlight-prompt)
  "Prompt of session buffers.
This is a string or function, as in `egent-buffer-name'.  The faces of
the text are kept.  The prompt is updated when the title changes."
  :type '(choice string function))

(defcustom egent-output-hook nil
  "Hook run in the session buffer after the agent changed its text.
The changes are in the text before the prompt."
  :type 'hook)

(defcustom egent-status-change-functions nil
  "Abnormal hook run after the status of a session changed.
Each function is called in the session buffer, if it is still live,
with two arguments: the session and its previous status.  The new
status is available as `egent--session-status'.  See the `status'
slot of `egent--session' for the possible values."
  :type 'hook)

(defcustom egent-collapse-activity t
  "When to hide the details of agent thoughts and tool calls.
If nil, never hide them.  If t, hide them from the start.  If
`butlast', show the details of the latest thought or tool call and hide
them once the agent moves on to another thought, tool call or message.
The details of a tool call that is the subject of a permission request
are always shown.  Clicking the icon of a block toggles its details."
  :type '(choice (const :tag "Never" nil)
                 (const :tag "Always" t)
                 (const :tag "All but the latest" butlast)))

(defcustom egent-abbreviate-prompts nil
  "Whether to abbreviate long prompts after submission.
If non-nil, it should be a cons (LIMIT . KEEP).
A prompt longer than LIMIT lines is truncated after KEEP lines."
  :type '(choice (const :tag "Don't abbreviate" nil)
                 (cons :tag "Abbreviate when"
                  (natnum :tag "Prompt longer than" 7)
                  (natnum :tag "Number of lines to keep" 5))))

(defcustom egent-render-markdown t
  "Whether to render the Markdown text of agent messages.
Rendering uses `markdown-ts-mode' and needs the tree-sitter grammars
for `markdown' and `markdown-inline'.  Messages are shown as plain text
if the grammars are missing."
  :type 'boolean)

(defcustom egent-send-immediately nil
  "How to proceed when a prompt is entered while the agent is busy.

If nil, enqueue the prompt and submit it once the agent finishes the
current turn.  Otherwise, steer the agent, i.e., send the prompt
immediately.

Set this variable to change the default behavior, or use the command
`egent-send-immediately' to steer the agent just once."
  :type 'boolean)

(defcustom egent-logging-level 0
  "How much Egent logs, a number between 0 and 4.
The levels are 0 for nothing, 1 for errors, 2 for warnings, 3 for
informational messages and 4 for debugging information, which includes
the traffic with the agents.  Each level includes the previous ones.
The messages go to the buffer \"*egent-log*\"."
  :type '(choice (const :tag "Nothing" 0)
                 (const :tag "Errors" 1)
                 (const :tag "Warnings" 2)
                 (const :tag "Information" 3)
                 (const :tag "Debugging" 4))
  :safe (lambda (value) (and (integerp value) (<= 0 value 4))))

;;;; Faces

(defgroup egent-faces nil
  "Faces used by Egent."
  :group 'egent)

(defface egent-activity '((t :inherit shadow))
  "Face for tool calls, plans and other activity in session buffers.")

(defface egent-thought '((t :inherit (shadow italic)))
  "Face for agent thoughts.")

(defface egent-notice '((t :inherit (shadow italic)))
  "Face for notices about the session.")

(defface egent-error '((t :inherit error))
  "Face for errors.")

(defface egent-question '((t :inherit warning))
  "Face for the headings of questions and permission requests.")

(defface egent-cancelled-input
  '((t :strike-through t :inherit comint-highlight-input))
  "Face for input that was removed from the queue without being sent.")

(defface egent-queued-input '((t :inherit (italic comint-highlight-input)))
  "Face for input of prompts waiting in the queue.")

;;;; Icons

(defgroup egent-icons nil
  "Icons used by Egent."
  :group 'egent)

(define-icon egent-open nil
  '((image "outline-open.svg" "outline-open.pbm" :height (0.8 . em))
    (symbol "▼")
    (text "[-]"))
  "Icon of an expanded block in session buffers."
  :version "0.1"
  :help-echo "Hide details")

(define-icon egent-closed nil
  '((image "outline-close.svg" "outline-close.pbm" :height (0.8 . em))
    (symbol "▶")
    (text "[+]"))
  "Icon of a collapsed block in session buffers."
  :version "0.1"
  :help-echo "Show details")

(define-icon egent-status-completed nil
  '((symbol "✓" :face success)
    (text "[done]" :face success))
  "Icon of a completed tool call in session buffers."
  :version "0.1")

(define-icon egent-status-failed nil
  '((symbol "✗" :face error)
    (text "[failed]" :face error))
  "Icon of a failed tool call in session buffers."
  :version "0.1")

(define-icon egent-status-pending nil
  '((symbol "⏸" :face warning)
    (text "[pending]" :face warning))
  "Icon of a pending tool call in session buffers."
  :version "0.1")

(define-icon egent-status-in-progress nil
  '((symbol "▶" :face warning)
    (text "[running]" :face warning))
  "Icon of a running tool call in session buffers."
  :version "0.1")

;;; Helpers

(defun -log-message (name format-string args)
  "Write a message to the log buffer, with the level NAME.
The message is formed by calling `format' with FORMAT-STRING and ARGS.
See `egent-logging-level'."
  (with-current-buffer (let ((bufname "*egent-log*"))
                         (or (get-buffer bufname)
                             (with-current-buffer (get-buffer-create bufname)
                               (setq buffer-undo-list t truncate-lines t)
                               (current-buffer))))
    (save-excursion
      (goto-char (point-max))
      (insert (format-time-string "[%T] ") name ": "
              (let ((print-escape-newlines t))
                (apply #'format format-string args))
              ?\n))))

(defmacro -log-error (format-string &rest args)
  "Log an error, calling `format' on FORMAT-STRING and ARGS."
  (declare (indent 1) (debug t))
  `(when (>= egent-logging-level 1)
     (-log-message "error" ,format-string (list ,@args))))

(defmacro -log-warning (format-string &rest args)
  "Log a warning, calling `format' on FORMAT-STRING and ARGS."
  (declare (indent 1) (debug t))
  `(when (>= egent-logging-level 2)
     (-log-message "warning" ,format-string (list ,@args))))

(defmacro -log-info (format-string &rest args)
  "Log information, calling `format' on FORMAT-STRING and ARGS."
  (declare (indent 1) (debug t))
  `(when (>= egent-logging-level 3)
     (-log-message "info" ,format-string (list ,@args))))

(defmacro -log-debug (format-string &rest args)
  "Log debugging information, calling `format' on FORMAT-STRING and ARGS."
  (declare (indent 1) (debug t))
  `(when (>= egent-logging-level 4)
     (-log-message "debug" ,format-string (list ,@args))))

(defun -expand-command (wrapper command args)
  "Compute the actual command to use to create a subprocess.

If WRAPPER, COMMAND and ARGS are lists, just concatenate them.
If WRAPPER or COMMAND is a string, turn it into lists with
`split-string-and-unquote'.
If COMMAND is a function, call it with ARGS as arguments, and expect a
list.
If WRAPPER is a function, call it with the list obtained from COMMAND
and ARGS, and use that as final result."
  (cl-labels ((transform (w v)
                (cond
                  ((functionp w) (funcall w v))
                  ((stringp w) (append (split-string-and-unquote w) v))
                  (t (append w v)))))
    (transform (or wrapper egent-command-wrapper)
               (transform command args))))

;;; Sessions

(cl-defstruct (-session
               (:constructor nil)
               (:copier nil))
  "Base structure of sessions, to be included by backends."
  (provider nil :documentation "\
The provider, an element (NAME . CONFIG) of `egent-providers'.")
  (id nil :documentation "\
The backend's id of the session, such as an ACP session id.  If it is
non-nil when the session starts, the saved session with that id is
resumed instead of creating a new one.")
  (buffer nil :documentation "The session buffer.")
  (status 'starting :documentation "\
One of `starting', `ready', `busy' (during a prompt turn) or `dead'.")
  (updated nil :documentation "Time of the last activity, a Lisp time.")
  (title nil :documentation "Title of the session, as given by the agent.")
  (commands nil :documentation "\
Available slash commands, an alist whose entries have the form
(NAME (annotation . ANNOTATION) (description . DESCRIPTION)).  The
annotation is shown next to the name when completing, for example a
hint about the input the command takes.  Both are strings or nil.")
  (token-usage nil :documentation "\
Context usage, a cons (USED . CONTEXT-SIZE) or nil.")
  (token-cost nil :documentation "\
Cost of the session so far, a cons (AMOUNT . CURRENCY) or nil.")
  (turn nil :documentation "Futur of the current prompt turn, if any.")
  (queue nil :documentation "Prompts waiting for the current turn to end."))

(defun -session-directory (session)
  "Return the working directory of SESSION."
  (buffer-local-value 'default-directory (-session-buffer session)))

(defvar-local -session nil
  "The session shown in the current buffer.")

(defvar-local -session-cache nil
  "Place to cache computed data for the current buffer session.")

(defmacro -with-session-buffer (session &rest body)
  "Run BODY in the buffer of SESSION, if it is still live."
  (declare (indent 1) (debug t))
  (let ((buf (gensym "buffer")))
    `(let ((,buf (-session-buffer ,session)))
       (when (buffer-live-p ,buf)
         (with-current-buffer ,buf ,@body)))))

;; Setting the status runs `egent-status-change-functions'.
(defun -set-status (session status)
  "Set the status of SESSION to STATUS and return STATUS.
If this is a change, run `egent-status-change-functions'.  This is the
setter of `-session-status', so use (setf (-session-status SESSION) STATUS)."
  (unless (egent--session-p session)
    (signal 'wrong-type-argument (list 'egent--session session)))
  (let ((old (-session-status session)))
    (unless (eq old status)
      (aset session (cl-struct-slot-offset 'egent--session 'status) status)
      (-with-session-buffer session
        (run-hook-with-args 'egent-status-change-functions session old))))
  status)

(gv-define-setter -session-status (status session)
  `(-set-status ,session ,status))

(defun -report-failure (session what err)
  "Show a notice in the buffer of SESSION about the failure ERR of WHAT.
The notice reads \"WHAT failed: MESSAGE\", so WHAT describes the
operation, for example \"Setting the option\".

This is for the error handler of futurs whose value is not needed, but
whose failure the user should learn about, as in

  (futur-bind FUTUR #\='ignore
              (lambda (err) (-report-failure SESSION \"Setting the option\" err)))"
  (-with-session-buffer session
    (-notice session
             (format "%s failed: %s" what (error-message-string err))
             'egent-error)))

(defun -format-session (template session)
  "Expand TEMPLATE, a buffer name or prompt, for SESSION.
TEMPLATE is a function called with SESSION, or a string for
`format-spec' with the specs described in `egent-buffer-name'."
  (if (functionp template)
      (funcall template session)
    (format-spec
     template
     `((?p . ,(symbol-name (car (-session-provider session))))
       (?d . ,(file-name-nondirectory
               (directory-file-name (-session-directory session))))
       (?t . ,(or (-session-title session) "(untitled)"))))))

(defun -current-session ()
  "Return the session of the current buffer, or signal an error."
  (or -session
      (when-let* ((buffer (car (-session-buffers (mapcar #'car (-providers))
                                                 default-directory))))
        (buffer-local-value '-session buffer))
      (user-error "No session here")))

;;; Backend protocol

(cl-defgeneric -list-sessions (backend provider directory)
  "Return a futur of the sessions saved by PROVIDER.
The value is a list of alists with keys `id', `title', `directory' and
`updated' (an ISO 8601 time string), where only `id' is mandatory.
PROVIDER is an entry of `egent-providers', BACKEND its :backend
property, and DIRECTORY, if non-nil, restricts the listing to the
sessions in that directory or, if the backend has a notion of projects,
those of the projects inside it.")

(cl-defgeneric -fork-session (backend provider session-id fork-point)
  "Return a futur of an alist describing a copy of a saved session.
Its keys are `id', `directory' and, if the backend gives the copy a
title, `title'.

PROVIDER is an entry of `egent-providers', BACKEND its :backend
property, and SESSION-ID indicates the session to be forked.
FORK-POINT, if non-nil, is a marker in a session buffer; the copy should
include only the messages up to and including the message shown before
the marker.  Backends that can't do that, or can't fork at all, signal a
`user-error'.")

(cl-defgeneric -session-start (session)
  "Start SESSION, that is, launch the agent and create a session.
If the id of SESSION is non-nil, resume the saved session with that
id, showing its history.  Return a futur that completes when the
session is ready for prompts.")

(cl-defgeneric -session-send-message (session text)
  "Send the prompt TEXT, a string, to SESSION, starting a prompt turn.
Return a futur that completes when the turn ends, with the stop reason
as value, a string such as \"end_turn\" or \"cancelled\".

If a turn is already running, that is, if `egent--session-turn' is
non-nil, steer the agent by sending TEXT right away, without waiting for
the turn to end, and return nil.  Backends that cannot do this signal a
`user-error'.  Queueing is up to the caller.")

(cl-defgeneric -session-cancel (session)
  "Ask the agent of SESSION to cancel the current prompt turn.
The futur returned by `egent--session-send-message' should then complete with
the stop reason \"cancelled\".")

(cl-defgeneric -session-rename (session title)
  "Set the title of SESSION to TITLE, a string.
Return a futur that completes when the title is set.")

(cl-defgeneric -session-close (session)
  "Terminate SESSION and release its resources."
  (ignore session))

(cl-defgeneric -session-live-p (session)
  "Return non-nil if SESSION can still take prompts."
  (not (eq (-session-status session) 'dead)))

(cl-defgeneric -session-get-options (session)
  "Return the configuration options supported by SESSION.

The result is an alist whose entries are of the form
  (OPTION-ID (name . NAME)
             (description . DESCRIPTION)
             (value . VALUE-ID)
             (options OPTION ...))

ID is an identifier, NAME and DESCRIPTION are for the UI, and VALUE-ID
specifies the current value of that setting.  Those should all be
strings.

Each OPTION is a possible value for that setting, in the format
  (VALUE-ID (name . NAME) (description . DESCRIPTION)).

The following OPTION-IDs have a special meaning: \"mode\", \"model\",
\"effort\".  Where applicable backends should map their internal names
to those.")

(cl-defgeneric -session-set-options (session options)
  "Set configuration options for session SESSION.

OPTIONS is a list whose elements are cons cells (OPTION-ID . VALUE-ID).")

;;; Providers and saved sessions

(defun -provider-backend (provider)
  "Return the backend of PROVIDER, ensuring it's loaded.
PROVIDER should be an entry of `egent-providers'."
  (let ((backend (or (plist-get (cdr provider) :backend)
                     (user-error "Provider %s has no :backend" (car provider)))))
    (require (intern (format "egent-%s" backend)))
    backend))

(defun -providers ()
  "Return the providers of the current context.
These are the elements of `egent-providers' named by
`egent-default-provider', or all of them if it names none."
  (or (delq nil (mapcar (lambda (name) (assq name egent-providers))
                        (ensure-list egent-default-provider)))
      egent-providers
      (user-error "No providers; see `egent-providers'")))

(defun -read-provider ()
  "Return the name of a provider of the current context.
Ask for it among the providers given by `egent--providers', unless there
is exactly one."
  (let ((names (mapcar #'car (-providers))))
    (if (cdr names)
        (let ((default (symbol-name (car names))))
          (intern (completing-read (format-prompt "Provider" default)
                                   (mapcar #'symbol-name names)
                                   nil t nil nil default)))
      (car names))))

(defun -session-buffers (&optional providers directory)
  "Return the live session buffers, most recently used first.
If PROVIDERS, a list of provider names, or DIRECTORY are non-nil, return
only those of these providers or whose directory contains DIRECTORY."
  (seq-filter
   (lambda (buffer)
     (when-let* ((session (buffer-local-value '-session buffer)))
       (and (-session-live-p session)
            (or (not providers) (memq (car (-session-provider session)) providers))
            (or (not directory)
                (file-in-directory-p directory (-session-directory session))))))
   (buffer-list)))

(defun -provider-sessions (provider directory)
  "List the sessions saved by PROVIDER, a key of `egent-providers'.
If DIRECTORY is non-nil, list only the sessions in that directory or, if
the backend has a notion of projects, those of the projects inside it.
Return a futur of a list of alists with keys `id', `title', `directory'
and `updated' (an ISO 8601 time string), where only `id' is mandatory.

The backend handles this with `egent--list-sessions'."
  (let ((entry (or (assq provider egent-providers)
                   (error "Unknown provider: %s" provider))))
    (-list-sessions (-provider-backend entry) entry directory)))

(defvar -session-history nil
  "Minibuffer history of the sessions chosen with `egent-find-session'.")

(defun -saved-session-time (saved)
  "Return the time of the last update of STORED, a saved session, or nil."
  (when-let* ((updated (alist-get 'updated saved)))
    (ignore-errors
      (let ((current-time-list nil))
        (encode-time (parse-time-string updated))))))

(defun -truncate-left (string width)
  "Truncate STRING to WIDTH columns, replacing its start with an ellipsis.
Return STRING with a `help-echo' property of the full text if truncated."
  (if (<= (string-width string) width)
      string
    (let ((ellipsis (if (char-displayable-p ?…) "…" "...")))
      (propertize (concat ellipsis
                          (truncate-string-to-width
                           string (string-width string)
                           (- (string-width string) (- width (string-width ellipsis)))))
                  'help-echo string))))

(defun -saved-session-annotation (provider saved column)
  "Return the completion annotation of STORED, a saved session of PROVIDER.
Like `marginalia-annotate-buffer', it shows the provider, the time of
the last update and the directory, truncated at its start to at most 40
columns.  The annotation starts at COLUMN of the window."
  (let* ((face 'completions-annotations)
         (rest (concat
                "  " (propertize (symbol-name provider) 'face face)
                "  " (propertize (format "%-12s"
                                         (-format-time
                                          (-saved-session-time saved)))
                                 'face face)
                "  " (propertize
                      (-truncate-left
                       (if-let* ((directory (alist-get 'directory saved)))
                           (abbreviate-file-name directory)
                         "")
                       40)
                      'face face))))
    (concat (propertize " " 'display `(space :align-to (+ left ,column)))
            rest)))

(defun -saved-session-table (provider sessions)
  "Return a completion table for the titles of SESSIONS, saved by PROVIDER.
Candidates are annotated by `egent--saved-session-annotation' and kept
most recently updated first.  The annotations are aligned like those of
`marginalia-mode' with `marginalia-align' set to `left': at the width of
the longest candidate, rounded up to a multiple of 10, and at least 20."
  (let* ((cands (mapcar (lambda (saved)
                          (cons (or (alist-get 'title saved)
                                    (alist-get 'id saved))
                                saved))
                        (sort sessions
                              :key (lambda (saved)
                                     (if-let* ((time (-saved-session-time saved)))
                                         (float-time time)
                                       0))
                              :reverse t)))
         (column (* 10 (ceiling (apply #'max 20
                                       (mapcar (lambda (c) (string-width (car c)))
                                               cands))
                                10))))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata
            (category . egent-session)
            (display-sort-function . identity)
            (cycle-sort-function . identity)
            (annotation-function
             . ,(lambda (cand)
                  (when-let* ((saved (cdr (assoc cand cands))))
                    (-saved-session-annotation provider saved column)))))
        (complete-with-action action cands string predicate)))))

(defvar -saved-sessions-cache nil
  "The last result of `egent--saved-sessions', as (KEY TIME . SESSIONS).")

(defun -saved-sessions (provider directory)
  "Return the sessions saved by PROVIDER in DIRECTORY, waiting for them.
The result is as for `egent--provider-sessions', or nil if listing the
sessions fails.  A result at most a few seconds old is reused, so that
`egent-find-session' lists the sessions only once when it offers them for
completion and then looks up the chosen one."
  (let ((key (cons provider
                   (file-name-as-directory (expand-file-name directory)))))
    (pcase -saved-sessions-cache
      ((and `(,(pred (equal key)) ,time . ,sessions)
            (guard (let ((current-time-list nil))
                     (time-less-p (time-since time) 10))))
       sessions)
      (_
       (let ((sessions (futur-blocking-wait-to-get-result
                        (condition-case err
                            (-provider-sessions provider (cdr key))
                          (t (futur-failed err)))
                        (lambda (err)
                          (-log-error "Listing the sessions of %s failed: %s"
                                      provider (error-message-string err))
                          nil))))
         (setq -saved-sessions-cache
               `(,key ,(let ((current-time-list nil)) (current-time))
                      . ,sessions))
         sessions)))))

;;; Blocks

;; The session buffer is a sequence of blocks, each displaying an agent
;; message, a thought, a tool call, etc.  Blocks are separated by blank
;; lines and inserted at the output marker, which is right before the
;; prompt.  This way the prompt stays available at all times, also
;; during a prompt turn.

;; A block is a part of the session buffer displaying one item.  It is a
;; cons (TYPE . ATTRIBUTES), where TYPE is one of `message', `thought',
;; `user', `tool', `plan', `permission', `question' or `notice', and
;; ATTRIBUTES is an alist.  What the block shows, such as the text of a
;; message or the title and content of a tool call, is not kept in the
;; block, only in the buffer.  The attributes are what the code needs to
;; know otherwise, depending on the type, and
;; - `position', a marker at the start of the block, and
;; - `id', the key in `egent--blocks', which is omitted for blocks that
;;   are never looked up again, such as notices.
;; The text of the block has the block as its `egent-block' property, so
;; the end of the block is where that property ends.  Whether a block is
;; collapsed is the `egent-collapsed' property of its toggle button.
;; The functions `egent--insert-TYPE-block' show a block, inserting it or
;; rendering it again if its id is known.  They keep the identity of the
;; cons, which the text properties and the buttons refer to.

;;;; Output edits and undo

(defun -call-with-output-edit (position function)
  "Call FUNCTION, an edit of the text from POSITION on, without recording undo.
FUNCTION is called with point at POSITION, and point is restored after.
The output of the agent is not for the user to undo, but the text typed
at the prompt, after the output, is.  Move the positions of the undo
entries from POSITION on by the change in the size of the buffer."
  (let ((size (buffer-size))
        (position (if (markerp position) (marker-position position) position)))
    (unwind-protect
        (let ((buffer-undo-list t)
              (inhibit-read-only t))
          (save-excursion
            (goto-char position)
            (funcall function)))
      (unless (eq buffer-undo-list t)
        (let ((delta (- (buffer-size) size)))
          (unless (zerop delta)
            ;; Shift the undo list: Add DELTA to the positions at or
            ;; after POSITION in `buffer-undo-list'.
            (let ((list buffer-undo-list)
                  (shift (lambda (n) (if (>= n position) (+ n delta) n))))
              (while list
                (pcase (car list)
                  ((and (pred integerp) point)
                   (setcar list (funcall shift point)))
                  ((and `(,(pred integerp) . ,(pred integerp)) entry)
                   (setcar entry (funcall shift (car entry)))
                   (setcdr entry (funcall shift (cdr entry))))
                  ((and `(,(pred stringp) . ,(pred integerp)) entry)
                   (setcdr entry (funcall shift (cdr entry))))
                  ((and `(nil ,_ ,_ ,(pred integerp) . ,(pred integerp)) entry)
                   (let ((range (nthcdr 3 entry)))
                     (setcar range (funcall shift (car range)))
                     (setcdr range (funcall shift (cdr range))))))
                (pop list)))))))))

(defmacro -with-output-edit (position &rest body)
  "Run BODY at POSITION, editing the text from there on, without recording undo.
Point is restored afterwards.  See `egent--call-with-output-edit'."
  (declare (indent 1) (debug t))
  `(-call-with-output-edit ,position (lambda () ,@body)))

;;;; Block structure

(defvar-local -output-marker nil
  "Marker where new blocks are inserted, right before the prompt.")

(defvar-local -blocks nil
  "Hash table of blocks that can be updated, by id.")

(defvar -block-prefix "  "
  "Indentation of the lines of a block after the first one.
This is the `line-prefix' of those lines and the `wrap-prefix' of all
lines of the block.")

(defvar-local -pending-elicitations nil
  "Blocks of the pending elicitations, oldest first.
An elicitation is a request of the agent for the user's answer: a
permission request or a question.")

(defun -block-end (block)
  "Return the end of BLOCK, without the separator after it."
  (let ((start (alist-get 'position block)))
    (if (eq (get-text-property start 'egent-block) block)
        (next-single-property-change start 'egent-block nil (point-max))
      ;; A block without text, so far.
      start)))

(defun -get-block-create (type attributes)
  "Return the block of TYPE with ATTRIBUTES, creating it if needed.
ATTRIBUTES is an alist.  If it has the key `id', and a block with that
id exists, that block gets the new ATTRIBUTES.  Otherwise a block with
ATTRIBUTES is made, with a `position' where its text goes, before the
prompt, and its separator.  Insert the text of the block at its
position, see `-clear-block' and `-finish-block'.  Thoughts and tool
calls start collapsed if `egent-collapse-activity' is t."
  (let* ((id (alist-get 'id attributes))
         (attributes (seq-remove (lambda (entry) (eq (car entry) 'position))
                                 attributes))
         (block (and id (gethash id -blocks))))
    (if block
        (setcdr block (cons (assq 'position (cdr block)) attributes))
      (setq block (cons type attributes))
      ;; Collapsing an earlier block changes no text before the output
      ;; marker, so this edit covers it too.
      (-with-output-edit -output-marker
        (when (and (eq egent-collapse-activity 'butlast)
                   (memq type '(thought tool message)))
          ;; Look back from the last block until a thought, tool call or
          ;; message; collapse it unless it is a message or already hidden.
          (let ((activity (-block-before -output-marker)))
            (while (and activity
                        (not (memq (car activity) '(thought tool message))))
              (setq activity (-block-before (alist-get 'position activity))))
            (when (and activity
                       (not (eq (car activity) 'message))
                       (not (-block-hidden-p activity)))
              (-collapse-block activity t))))
        (setf (alist-get 'position (cdr block)) (copy-marker (point)))
        (insert (propertize "\n\n" 'field 'output)))
      (when id (puthash id block -blocks)))
    block))

(defun -clear-block (block)
  "Delete the text of BLOCK, and return whether it was collapsed.
A block without text starts collapsed if it is a thought or tool call
and `egent-collapse-activity' is t.  Call this with point at the
position of BLOCK, in `-with-output-edit'."
  (let* ((start (alist-get 'position block))
         (hidden (if (button-at start)
                     (-block-hidden-p block)
                   (and (eq egent-collapse-activity t)
                        (memq (car block) '(thought tool))
                        t))))
    (delete-region start (-block-end block))
    hidden))

(defun -finish-block (block hidden)
  "Tie the text inserted at the position of BLOCK to it.
Collapse BLOCK if HIDDEN.  Call this with point at the end of the text,
in `-with-output-edit'."
  (add-text-properties (alist-get 'position block) (point)
                       `(field output egent-block ,block))
  (-collapse-block block hidden))

(defun -append-to-block (block string)
  "Insert STRING at the end of BLOCK."
  (let ((inhibit-read-only t)
        (end (-block-end block)))
    (-with-output-edit end
      (insert string)
      (add-text-properties end (point) `(field output egent-block ,block))
      (when (eq (car block) 'thought)
        (put-text-property end (point) 'face 'egent-thought)
        (add-text-properties end (point)
                             `(wrap-prefix ,-block-prefix
                              line-prefix ,-block-prefix)))
      (when (-block-hidden-p block)
        (put-text-property end (point) 'invisible 'egent-hidden)))
    ;; New text can change the meaning of the text before it, such as
    ;; a delimiter that pairs with an earlier one, so render the whole
    ;; of a Markdown block again, as far as it is displayed.
    (when (eq (car block) 'message)
      (jit-lock-refontify (alist-get 'position block) (-block-end block)))
    (run-hooks 'egent-output-hook)))

(defun -block-before (position)
  "Return the block that ends right before the separator before POSITION.
POSITION is where a block, or the output marker, is.  Return nil if
there is no such block."
  (when (> position (+ (point-min) 2))
    (get-text-property (- position 3) 'egent-block)))

(defun -scroll-to-bottom-maybe ()
  "Scroll to follow output the agent inserted before the prompt.
In each window showing the buffer with point at the end of the buffer,
scroll such that point is on the last line."
  ;; FIXME: this could be used in egent-output-hook, but leads to
  ;; performance issues.
  (dolist (window (get-buffer-window-list nil nil t))
    (when (= (window-point window) (point-max))
      (with-selected-window window
        (recenter (- -1 scroll-margin))))))

;;;; Inserting blocks

(defvar-keymap -block-title-map
  :doc "Keymap active on the header of collapsible blocks."
  "TAB" #'egent-toggle-block
  "RET" #'egent-toggle-block)

(define-button-type '-toggle
  'action #'egent-toggle-block
  'face 'egent-activity)

(defun -show-toggle-icon (button hidden)
  "Show on the toggle BUTTON the icon of a collapsed block if HIDDEN.
Otherwise show the icon of an expanded block.  As `outline-minor-mode'
does, the icon is the `display' property of the button, which covers a
placeholder in the buffer."
  (let* ((icon (if hidden 'egent-closed 'egent-open))
         (elements (icon-elements icon)))
    (button-put button 'display
                (or (plist-get elements 'image) (plist-get elements 'string)))
    (button-put button 'help-echo
                (get-text-property 0 'help-echo (icon-string icon)))
    (button-put button 'egent-collapsed hidden)))

(defun -insert-toggle (block)
  "Insert the button that collapses or expands BLOCK, and a space."
  (let ((start (point)))
    ;; The button covers the first space, which is its placeholder.
    (insert "  ")
    (-show-toggle-icon (make-button start (1+ start) 'type '-toggle
                                    'button-data block 'evaporate t)
                       nil)))

(defun -insert-label (label &optional face)
  "Insert LABEL, the rest of the first line of a collapsible block.
LABEL gets FACE, or `egent-activity' by default, under its own faces."
  (let ((start (point)))
    (insert label)
    (put-text-property start (point) 'keymap -block-title-map)
    (add-face-text-property start (point) (or face 'egent-activity) t)))

(defun -insert-button (label action data help &optional full)
  "Insert a button showing LABEL in brackets, truncated unless FULL.
Clicking it calls ACTION with DATA; HELP is its help echo.  Separate it
from a button right before it."
  (when (eq (char-before) ?\])
    (insert ?\s))
  (let ((start (point)))
    (insert ?\[ (if full label (truncate-string-to-width label 20 nil nil t)) ?\])
    (make-button start (point) 'action action 'button-data data
                 'help-echo help 'evaporate t)))

(defun -insert-body (text &optional face)
  "Insert TEXT as the details of a block, after its first line.
If FACE is non-nil, apply it to TEXT."
  (unless (string-empty-p text)
    (let ((start (point)))
      (insert "\n" text)
      (when face
        (put-text-property start (point) 'face face)))))

(defun -insert-diff (path old new)
  "Insert a diff of PATH from OLD to NEW, strings, fontified as in Diff mode.
OLD is nil for a new file."
  (let ((label (cond ((null path) "file")
                     ((file-in-directory-p path default-directory)
                      (file-relative-name path))
                     (t (abbreviate-file-name path)))))
    (if (not (executable-find "diff"))
        (insert (or new ""))
      (let ((old-file (make-temp-file "egent-old"))
            (new-file (make-temp-file "egent-new"))
            (diff-buffer (generate-new-buffer " *egent-diff*" t))
            from to)
        (unwind-protect
            (let ((coding-system-for-write 'utf-8))
              (write-region (or old "") nil old-file nil 'silent)
              (write-region (or new "") nil new-file nil 'silent)
              (diff-no-select old-file new-file
                              (list "-u"
                                    "--label" (if old label "/dev/null")
                                    "--label" label)
                              t diff-buffer)
              (with-current-buffer diff-buffer
                (font-lock-mode 1)
                (font-lock-ensure)
                ;; Skip the command line before the diff and the status
                ;; line after it.
                (goto-char (point-min))
                (forward-line 1)
                (setq from (point))
                (goto-char (point-max))
                (when (re-search-backward "^Diff finished" from t)
                  (skip-chars-backward "\n"))
                (setq to (point)))
              (insert-buffer-substring diff-buffer from to)
              (insert "\n"))
          (delete-file old-file)
          (delete-file new-file)
          (kill-buffer diff-buffer))))))

(defun -insert-tool-content (items)
  "Insert ITEMS, the details of a tool call, after its first line.
Each item is a plist with a :type key.  For `markdown' items, :text is
rendered as Markdown.  For `text' items, :text is shown as is, with the
face :face if present.  For `diff' items, the keys :path, :old and :new
give a file and its old and new contents, and a diff is shown."
  (dolist (item items)
    (let ((start (point)))
      (insert "\n")
      (let ((content (point)))
        (pcase (plist-get item :type)
          ('markdown
           (insert (plist-get item :text)))
          ('text
           (insert (plist-get item :text))
           (when-let* ((face (plist-get item :face)))
             (put-text-property content (point) 'face face)))
          ('diff
           (-insert-diff (plist-get item :path)
                         (plist-get item :old) (plist-get item :new))))
        ;; Drop trailing whitespace, and the item if nothing is left.
        (let ((end (point)))
          (skip-chars-backward " \t\n" content)
          (delete-region (point) end))
        (if (= (point) content)
            (delete-region start (point))
          (when (eq (plist-get item :type) 'markdown)
            ;; Rendered when displayed.  See `egent--fontify-region'.
            (put-text-property content (point) 'egent-markdown
                               (cons (copy-marker content)
                                     (point-marker)))
            ;; The renderer hides the line break after a closing code
            ;; fence, so provide one, rather than let it hide the one
            ;; that separates the block from the next.
            (when (save-excursion
                    (goto-char (pos-bol))
                    (looking-at-p "[ \t]*\\(```\\|~~~\\)"))
              (insert "\n"))))))))

(defun -status-string (status)
  "Return a short indicator for the tool call STATUS, followed by a space.
Return nil if STATUS is nil or unknown."
  (when-let* ((icon (pcase status
                      ("completed" 'egent-status-completed)
                      ("failed" 'egent-status-failed)
                      ("pending" 'egent-status-pending)
                      ("in_progress" 'egent-status-in-progress))))
    (concat (icon-string icon) " ")))

(defun -insert-message-block (attributes text)
  "Show the agent message with ATTRIBUTES, which has TEXT.
Return the block."
  (let ((block (-get-block-create 'message attributes)))
    (-with-output-edit (alist-get 'position block)
      (let ((hidden (-clear-block block)))
        (insert text)
        (-finish-block block hidden)))
    (run-hooks 'egent-output-hook)
    block))

(defun -insert-thought-block (attributes text)
  "Show the agent thought with ATTRIBUTES, which has TEXT.
Return the block."
  (let ((block (-get-block-create 'thought attributes)))
    (-with-output-edit (alist-get 'position block)
      (let ((hidden (-clear-block block))
            (start (point)))
        (-insert-toggle block)
        (-insert-label "Thinking")
        (-insert-body text 'egent-thought)
        ;; Continuation lines, wrapped or not, are indented.
        (add-text-properties (1+ start) (point)
                             `(wrap-prefix ,-block-prefix
                               line-prefix ,-block-prefix))
        (-finish-block block hidden)))
    (run-hooks 'egent-output-hook)
    block))

(defun -insert-user-block (attributes text)
  "Show the user message with ATTRIBUTES, which has TEXT.
Return the block."
  (let ((block (-get-block-create 'user attributes)))
    (-with-output-edit (alist-get 'position block)
      (let ((hidden (-clear-block block))
            input-start)
        (insert (-prompt-string))
        (setq input-start (point))
        (insert (string-trim-right text))
        (add-face-text-property input-start (point) 'comint-highlight-input)
        (-abbreviate-prompt input-start (point))
        (-finish-block block hidden)
        ;; Unlike the prompt, the input is not part of the output field.
        (remove-list-of-text-properties input-start (point) '(field))))
    (run-hooks 'egent-output-hook)
    block))

(defun -insert-tool-block (attributes title content)
  "Show the tool call with ATTRIBUTES, TITLE and CONTENT.
ATTRIBUTES has the keys `kind', `status' and `files', and CONTENT is a
list of items, see `-insert-tool-content'.  Return the block."
  (let ((block (-get-block-create 'tool attributes)))
    (-with-output-edit (alist-get 'position block)
      (let ((hidden (-clear-block block))
            (start (point)))
        (let-alist block
          (-insert-toggle block)
          (when-let* ((status (-status-string .status)))
            (insert status))
          (-insert-label (if (or (null title) (string-empty-p title))
                             (or .kind "Tool call")
                           title))
          (-insert-tool-content content))
        (add-text-properties (1+ start) (point)
                             `(wrap-prefix ,-block-prefix
                               line-prefix ,-block-prefix))
        (-finish-block block hidden)))
    (run-hooks 'egent-output-hook)
    block))

(defun -insert-plan-block (entries)
  "Show the plan with ENTRIES, plists with keys :content and :status.
Return the block."
  (let ((block (-get-block-create 'plan '((id . plan)))))
    (-with-output-edit (alist-get 'position block)
      (let ((hidden (-clear-block block))
            (start (point)))
        (-insert-toggle block)
        (-insert-label "Plan")
        (-insert-body (mapconcat
                       (lambda (entry)
                         (concat (-status-string (plist-get entry :status))
                                 (plist-get entry :content)))
                       entries
                       "\n")
                      'egent-activity)
        (add-text-properties (1+ start) (point)
                             `(wrap-prefix ,-block-prefix
                               line-prefix ,-block-prefix))
        (-finish-block block hidden)))
    (run-hooks 'egent-output-hook)
    block))

(defun -insert-permission-block (attributes)
  "Show the permission request with ATTRIBUTES, and return the block.
ATTRIBUTES is an alist with the keys `id', which the backend chooses;
`description', which describes the action; `options', the possible
answers, a list of alists with the key `name'; and optionally
`tool-call', the id of the tool call the request is about.  Make the
request wait for an answer with `-register-elicitation'."
  (let ((block (-get-block-create 'permission attributes)))
    (-with-output-edit (alist-get 'position block)
      (let ((hidden (-clear-block block))
            (start (point)))
        (let-alist block
          (insert "Permission request: ")
          (add-face-text-property start (1- (point)) 'egent-question)
          (insert .description ?\n)
          ;; The buttons stay after the answer, but refuse to answer again.
          (dolist (option .options)
            (let-alist option
              (-insert-button .name #'-permission-button (cons block .name)
                              (format "Answer “%s”" .name)))))
        (add-text-properties (1+ start) (point)
                             `(wrap-prefix ,-block-prefix
                               line-prefix ,-block-prefix))
        (-finish-block block hidden)))
    (run-hooks 'egent-output-hook)
    block))

(defun -insert-question-block (attributes)
  "Show the question with ATTRIBUTES, and return the block.
ATTRIBUTES is an alist with the keys `id', which the backend chooses;
`description', the text of the question; `name', a short label of it,
or nil; `options', the suggested answers, a list of alists with the
keys `name' and `description'; and `multiple', non-nil if the user can
choose several options.  The user can also type an arbitrary answer,
a string or, if `multiple', a list of strings.  Make the question wait
for an answer with `-register-elicitation'."
  (let ((block (-get-block-create 'question attributes)))
    (-with-output-edit (alist-get 'position block)
      (let ((hidden (-clear-block block))
            (start (point)))
        (let-alist block
          (insert (if .name (format "Question (%s):" .name) "Question:"))
          (add-face-text-property start (point) 'egent-question)
          (insert ?\s .description)
          (let* ((char (if .multiple ?■ ?●))
                 (bullet (if (char-displayable-p char) char ?-)))
            (dolist (option .options)
              (let-alist option
                (insert ?\n bullet ?\s .name)
                (when .description
                  (let ((start (point)))
                    (insert "  " .description)
                    (add-face-text-property start (point) 'egent-activity)))))
            ;; Whatever the options, the user can answer something else.
            (when .options
              (insert ?\n bullet " Something else")))
          (let ((start (point)))
            (insert "\n" (substitute-command-keys
                          (format "Enter %s, \\[complete-symbol] completes."
                                  (if .multiple
                                      "one or more comma-separated options"
                                    "one option"))))
            (add-face-text-property start (point) 'shadow)))
        (add-text-properties (1+ start) (point)
                             `(wrap-prefix ,-block-prefix
                               line-prefix ,-block-prefix))
        (-finish-block block hidden)))
    (run-hooks 'egent-output-hook)
    block))

(defun -insert-notice-block (text face)
  "Show TEXT as a notice, with FACE if non-nil.  Return the block."
  (let ((block (-get-block-create 'notice nil)))
    (-with-output-edit (alist-get 'position block)
      (let ((hidden (-clear-block block))
            (start (point)))
        (insert text)
        (add-face-text-property start (point) (or face 'egent-notice))
        (-finish-block block hidden)))
    (run-hooks 'egent-output-hook)
    block))

;;;; Collapsing and abbreviation

(defun -block-hidden-p (block)
  "Return non-nil if the details of BLOCK are collapsed."
  (when-let* ((button (button-at (alist-get 'position block))))
    (button-get button 'egent-collapsed)))

(defun -collapse-block (block hidden)
  "Show BLOCK in the buffer collapsed if HIDDEN, else expanded.
The state is recorded as the `egent-collapsed' property of the toggle
button of BLOCK.  A collapsed block shows its first line up to the first
line break or to `fill-column', whichever comes first.  Do nothing for
blocks that can't be collapsed, which have no toggle button at their
start."
  (let ((inhibit-read-only t)
        (start (alist-get 'position block)))
    (when-let* ((button (button-at start))
                ((button-has-type-p button '-toggle)))
      (-show-toggle-icon button hidden)
      ;; Touch only the invisibility of collapsing, not the markup
      ;; hidden by the Markdown renderer.
      (save-excursion
        (goto-char start)
        (let ((end (-block-end block)))
          (while-let (((< (point) end))
                      (match (text-property-search-forward
                              'invisible 'egent-hidden t)))
            (remove-text-properties (prop-match-beginning match)
                                    (min end (prop-match-end match))
                                    '(invisible nil)))))
      (when hidden
        (-hide-block-body block)))))

(defun -hide-block-body (block)
  "Make the text of BLOCK after its first line invisible.
Leave alone the text that is invisible already, such as Markdown markup."
  (let ((inhibit-read-only t)
        (end (-block-end block)))
    (save-excursion
      (goto-char (alist-get 'position block))
      (move-to-column fill-column)
      (let ((from (point)))
        (while (< from end)
          (let ((to (next-single-property-change from 'invisible nil end)))
            (unless (get-text-property from 'invisible)
              (put-text-property from to 'invisible 'egent-hidden))
            (setq from to)))))))

;; The category of the overlays of abbreviated prompts.
(put '-abbreviate-prompt 'before-string "\n")
(put '-abbreviate-prompt 'evaporate t)
(put '-abbreviate-prompt 'keymap
     (define-keymap
       "RET" #'-expand-prompt
       "<mouse-2>" #'-expand-prompt))
(put '-abbreviate-prompt 'face '(button default))
(put '-abbreviate-prompt 'mouse-face 'highlight)
(put '-abbreviate-prompt 'follow-link t)
(put '-abbreviate-prompt 'help-echo "RET: show the whole prompt")

(defun -expand-prompt (event)
  "Show the lines of the abbreviated prompt at point, or where EVENT is."
  (interactive (list last-input-event) ignore)
  (let ((pos (if (mouse-event-p event)
                 (posn-point (event-start event))
               (point))))
    (dolist (ov (overlays-at pos))
      (when (eq (overlay-get ov 'category) '-abbreviate-prompt)
        (delete-overlay ov)))))

(defun -abbreviate-prompt (start end)
  "Abbreviate the prompt text between START and END.
If `egent-abbreviate-prompts' says so, hide the lines after the ones to
keep, replacing them with a button that shows them again.  Lines are
screen lines, as displayed in a window showing the buffer."
  (pcase egent-abbreviate-prompts
    (`(,limit . ,keep)
     (let* ((window (get-buffer-window nil t))
            ;; The first line also holds the prompt string.
            (bol (save-excursion (goto-char start) (pos-bol))))
       (when (> (count-screen-lines bol end nil window) limit)
         (let ((hidden (save-excursion
                         (goto-char bol)
                         (vertical-motion keep window)
                         (skip-chars-backward " \t\n")
                         (point))))
           (when (< start hidden end)
             (let ((ov (make-overlay hidden end nil t)))
               (overlay-put ov 'category '-abbreviate-prompt)
               (overlay-put ov 'display
                            (format "[%d more lines]"
                                    (count-screen-lines
                                     hidden end nil window)))))))))))

;;; Markdown

(defvar-local -markdown-buffer nil
  "The buffer that renders Markdown for this buffer, or `none'.
It is an indirect buffer in `markdown-ts-view-mode' that is created when
needed.  See `egent--fontify-region'.")

(defvar markdown-ts-view-mode-pre-init-hook)
(defvar treesit-auto-install-grammar)
(declare-function markdown-ts-view-mode "markdown-ts-mode")
(declare-function markdown-ts-mode-install-parsers "markdown-ts-mode")
(declare-function markdown-ts--code-block-ts-language "markdown-ts-mode")

(defun -code-block-parser (node)
  "Return the language of the code block NODE, and make sure it has a parser.
This is `markdown-ts--code-block-ts-language', which also arranges for
the fontification of code in languages without a tree-sitter mode,
except that it creates the parser of the language here, since embedded
parsers are not local ones.  See `egent--create-markdown-buffer'."
  (when-let* ((language (markdown-ts--code-block-ts-language node)))
    (when (treesit-language-available-p language)
      (treesit-parser-create language)
      language)))

(defun -create-markdown-buffer ()
  "Create the Markdown buffer for the current buffer.
Return nil if rendering is not possible."
  (when (and egent-render-markdown (treesit-available-p))
    (require 'markdown-ts-mode)
    ;; Offer to install the Markdown parsers, but never those of the
    ;; languages of code blocks, which must not interrupt rendering.
    (markdown-ts-mode-install-parsers nil)
    (when (and (treesit-language-available-p 'markdown)
               (treesit-language-available-p 'markdown-inline))
      (add-to-invisibility-spec 'markdown-ts--markup)
      (with-current-buffer (make-indirect-buffer
                            (current-buffer)
                            (generate-new-buffer-name " *egent-markdown*")
                            nil)
        ;; The view mode hides the line breaks of hidden fence lines
        ;; too.  Its hook would add a final newline to the text.
        (let ((markdown-ts-view-mode-pre-init-hook nil))
          (delay-mode-hooks (markdown-ts-view-mode)))
        ;; Embedded parsers must not be local ones, which Emacs
        ;; deletes as the text changes.  Emacs removes a deleted
        ;; parser of an indirect buffer from the parser list of that
        ;; buffer rather than from the list it shares with its base
        ;; buffer.  Any later edit of the text, in either buffer,
        ;; then signals an error.
        (treesit-parser-create 'markdown-inline)
        ;; A single parser sees its ranges as one text, so after the
        ;; end of a range it looks at the start of the next range.  Take
        ;; the line break after each inline element into the range, or a
        ;; closing delimiter at the end of a line, such as in
        ;; "- **Title:**", is not recognized for what follows it.
        (setq-local treesit-range-settings
                    (treesit-range-rules
                     :embed 'markdown-inline
                     :host 'markdown
                     :offset '(0 . 1)
                     '((inline) @markdown-inline)
                     :embed #'-code-block-parser
                     :host 'markdown
                     '((fenced_code_block
                        (info_string (language) @language)
                        (code_fence_content) @content))))
        ;; Fontify only the text the base buffer asks for.
        (setq-local font-lock-dont-widen t)
        (add-hook 'font-lock-extend-region-functions
                  #'-extend-region-to-inline nil t)
        (current-buffer)))))

(defun -inline-bounds (position)
  "Return the start and end of the inline element at POSITION, as a cons.
Return nil if there is none.  This is for Markdown buffers."
  (when-let* ((node (treesit-node-at position 'markdown))
              (inline (treesit-parent-until
                       node (lambda (n) (equal (treesit-node-type n) "inline"))
                       t)))
    (cons (treesit-node-start inline) (treesit-node-end inline))))

(defun -extend-region-to-inline ()
  "Extend the region to fontify to whole inline elements.
These can span lines, such as emphasis whose opening
delimiter is hidden only once the closing one arrives, on a later line.
This is a member of `font-lock-extend-region-functions' in Markdown
buffers."
  (defvar font-lock-beg)
  (defvar font-lock-end)
  (let ((beg font-lock-beg)
        (end font-lock-end))
    (when-let* ((bounds (-inline-bounds font-lock-beg)))
      (setq font-lock-beg (min font-lock-beg (car bounds))))
    (when-let* ((bounds (-inline-bounds (max (point-min) (1- font-lock-end)))))
      (setq font-lock-end (max font-lock-end (cdr bounds))))
    (or (/= beg font-lock-beg) (/= end font-lock-end))))

(defun -get-markdown-buffer ()
  "Return the buffer that renders Markdown for the current buffer.
Create it if necessary.  Return nil if rendering is not possible."
  (unless -markdown-buffer
    (setq -markdown-buffer (or (-create-markdown-buffer) 'none)))
  (and (buffer-live-p -markdown-buffer) -markdown-buffer))

(defun -markdown-region-at (position)
  "Return the start and end of the Markdown text at POSITION, as a cons.
Return nil if there is none."
  (or (get-text-property position 'egent-markdown)
      (when-let* ((block (get-text-property position 'egent-block))
                  ((eq (car block) 'message)))
        (cons (alist-get 'position block) (-block-end block)))))

(defun -fontify-region (start end)
  "Render the Markdown between START and END.
This is a function of `jit-lock-functions' in session buffers, so
Markdown, such as that of agent messages, is rendered when it is
displayed, and only the displayed part.  Each Markdown text is rendered
in the Markdown buffer, an indirect buffer narrowed to the text, which
shares the text and so the text properties."
  (when-let* ((work (-get-markdown-buffer)))
    (let ((pos start))
      (while (< pos end)
        (let ((next (min (next-single-property-change pos 'egent-block nil end)
                         (next-single-property-change pos 'egent-markdown nil end))))
          (when-let* ((region (-markdown-region-at pos)))
            (with-current-buffer work
              (let ((treesit-auto-install-grammar 'never))
                ;; The grammar misparses the end of the text, such as a
                ;; closing code fence, without a line break after it,
                ;; which is the next character.
                (widen)
                (narrow-to-region (car region) (min (1+ (cdr region)) (point-max)))
                ;; The inline parser keeps the ranges it was given
                ;; and parses them all again whenever one changes, so
                ;; forget those of the text rendered before.  Fontifying
                ;; sets those of the text to render now.
                (treesit-parser-set-included-ranges
                 (treesit-parser-create 'markdown-inline) nil)
                (font-lock-fontify-region pos next)
                ;; Overlays are used for the code block background;
                ;; those are not shared with the base buffer, so turn
                ;; the background of code blocks into a face.
                ;; Do this for all overlays of the text, since
                ;; fontification extends its region, and removes faces
                ;; there.
                (with-silent-modifications
                  (dolist (ov (overlays-in (car region) (cdr region)))
                    (when (overlay-get ov 'markdown-ts-code-block)
                      (let ((face (overlay-get ov 'face))
                            (from (max (car region) (overlay-start ov)))
                            (to (min (cdr region) (overlay-end ov))))
                        (while (< from to)
                          (let ((run-end (next-single-property-change
                                          from 'face nil to)))
                            (unless (memq face (ensure-list
                                                (get-text-property from 'face)))
                              (add-face-text-property from run-end face t))
                            (setq from run-end)))))))))
            ;; Fontifying removed the invisibility of a collapsed block.
            (when-let* ((block (get-text-property pos 'egent-block))
                        (_ (-block-hidden-p block)))
              (with-silent-modifications
                (-hide-block-body block))))
          (setq pos next)))))
  nil)

;;; Frontend protocol

;; Backends call these functions to report what happens in a session.
;; They can be called from any buffer.

(defun -notice (session text &optional face)
  "Show TEXT as a notice in SESSION's buffer, with FACE if non-nil."
  (-with-session-buffer session
    (-insert-notice-block text face)
    nil))

(defun -update-title (session title)
  "Set the title of SESSION to TITLE, if it changed, and show it.
The buffer name and the prompt reflect the title."
  (unless (equal title (-session-title session))
    (setf (-session-title session) title)
    (-with-session-buffer session
      (let ((name (-format-session egent-buffer-name session)))
        ;; Keep a name made unique from NAME, such as NAME<2>.
        (unless (string-match-p "\\`\\(?:<[0-9]+>\\)?\\'"
                                (string-remove-prefix name (buffer-name)))
          (rename-buffer name t)))
      (-update-prompt))
    (-refresh-menus session)))

(defun -insert-chunk (session type text id)
  "Append TEXT, a chunk of a streamed message, to a block in SESSION's buffer.
TYPE is `message' for agent messages or `thought' for agent thoughts.
ID identifies the message as it does for `egent--update-message'.  The
chunk goes to the block of that message, which is added if it does not
exist yet."
  (-with-session-buffer session
    (let* ((key (cons type id))
           (block (or (gethash key -blocks)
                      (pcase type
                        ('message (-insert-message-block `((id . ,key)) ""))
                        ('thought (-insert-thought-block `((id . ,key)) ""))))))
      ;; As in `-insert-body', the text of a thought starts on a new line.
      (-append-to-block
       block
       (if (and (eq type 'thought)
                (not (save-excursion
                       (goto-char (alist-get 'position block))
                       (search-forward "\n" (-block-end block) t))))
           (concat "\n" text)
         text)))
    nil))

(defun -update-message (session id type text &optional final)
  "Show or replace the message with ID in SESSION's buffer.
This is for backends that report the whole text of messages, rather than
chunks.  TYPE is `message' for agent messages, `thought' for agent
thoughts or `user' for user messages (which the agent sends when
replaying a session).  FINAL non-nil means the message is complete, which
adds a user message to the input history."
  (-with-session-buffer session
    (when (and final (eq type 'user))
      (comint-add-to-input-history (string-trim text)))
    (let ((attributes `((id . ,(cons type id)))))
      (pcase type
        ('message (-insert-message-block attributes text))
        ('thought (-insert-thought-block attributes text))
        ('user (-insert-user-block attributes text))))
    nil))

(defun -revert-file-buffers (files)
  "Revert the unmodified buffers visiting FILES that changed on disk."
  (dolist (file files)
    (when-let* ((buffer (find-buffer-visiting file)))
      (with-current-buffer buffer
        (unless (or (buffer-modified-p)
                    (verify-visited-file-modtime buffer))
          (revert-buffer t t t))))))

(defun -update-tool-call (session id props)
  "Show or update the tool call with ID in SESSION's buffer.
PROPS is an alist with the keys `title', `kind', `status' (a string as
in ACP: \"pending\", \"in_progress\", \"completed\" or \"failed\"),
`content', a list of items with the details to display (see
`-insert-tool-content'), and `files', a list of the files the tool call
affects.  PROPS is complete, it replaces what was shown before.  When
the tool call completes, unmodified buffers visiting its files are
reverted."
  (-with-session-buffer session
    (let ((old-status (alist-get 'status (gethash (cons 'tool id) -blocks))))
      (let-alist props
        (-insert-tool-block `((id . ,(cons 'tool id))
                              (kind . ,.kind)
                              (status . ,.status)
                              (files . ,.files))
                            .title .content)
        (when (and (equal .status "completed")
                   (not (equal old-status "completed")))
          (-revert-file-buffers .files))))
    nil))

(defun -update-plan (session entries)
  "Show the plan of SESSION, which now consists of ENTRIES.
Each entry is a plist with keys :content and :status, as in ACP."
  (-with-session-buffer session
    (-insert-plan-block entries)
    nil))

(defun -register-elicitation (block)
  "Make BLOCK a pending elicitation, which waits for the user's answer.
BLOCK is a permission request or a question, as shown by
`-insert-permission-block' or `-insert-question-block'.  If it has the
attribute `tool-call', the id of the tool call it is about, show the
details of that tool call.  Return a futur that completes with the
answer, see `-resolve-elicitation', or with nil if the request was
cancelled.  Call this in the session buffer."
  (let ((futur (futur-new #'ignore)))
    (setf (alist-get 'futur (cdr block)) futur)
    (when-let* ((id (alist-get 'tool-call block))
                (tool (gethash (cons 'tool id) -blocks)))
      (-with-output-edit (alist-get 'position tool)
        (-collapse-block tool nil)))
    (setq -pending-elicitations (append -pending-elicitations (list block)))
    (force-mode-line-update)
    (unless (get-buffer-window (current-buffer) 'visible)
      (message "%s %s: %s (in buffer %s)"
               (car (-session-provider -session))
               (pcase (car block)
                 ('permission "requests permission")
                 ('question "asks"))
               (alist-get 'description block)
               (buffer-name)))
    futur))

(defun -resolve-elicitation (block answer &optional echo)
  "Answer the permission request or question of BLOCK with ANSWER.
ANSWER is the name of an option, or for a question that allows several
answers a list of them.  A question can also be answered with any other
string.  ANSWER nil means the request was cancelled.
If ECHO is non-nil, show the answer as if the user had typed it at the
prompt, as when it was given with a button or `egent-answer'."
  (let* ((futur (alist-get 'futur block))
         (text (if (listp answer) (string-join answer ", ") answer)))
    (when (memq block -pending-elicitations)
      (setq -pending-elicitations (delq block -pending-elicitations))
      ;; Having a choice marks the request as answered.
      (setf (alist-get 'choice (cdr block)) (or answer 'cancelled))
      (pcase (car block)
        ('permission (-insert-permission-block (cdr block)))
        ('question (-insert-question-block (cdr block))))
      (when (and echo answer)
        (-insert-user-block nil text))
      (force-mode-line-update)
      (futur-deliver-value futur answer))))

(defun -check-pending (block)
  "Signal an error if the request of BLOCK was already answered."
  (unless (memq block -pending-elicitations)
    (user-error "This request was already answered")))

(defun -permission-button (data)
  "Answer a permission request; DATA is (BLOCK . OPTION-NAME)."
  (-check-pending (car data))
  (-resolve-elicitation (car data) (cdr data) t))

(defun -cancel-elicitations ()
  "Answer all pending permission requests and questions as cancelled."
  (dolist (block -pending-elicitations)
    (-resolve-elicitation block nil)))

(defun -on-exit (session reason)
  "Report that the agent of SESSION terminated, for the given REASON."
  (unless (eq (-session-status session) 'dead)
    (setf (-session-status session) 'dead)
    (-with-session-buffer session
      (-cancel-elicitations)
      (-notice session (format "Agent terminated: %s" (string-trim reason))
               'egent-error))
    (-refresh-menus session)))

;;; Prompt turns

;; The queue of a session has entries of the form (MARKER . TEXT).
;; Queued prompts stay in the buffer as typed input, and MARKER is the
;; start of that input, which is how we find the entry at point.

(defun -queued-entry-at-point ()
  "Return the queue entry whose input in the buffer includes point, or nil.
The input is the field after the prompt."
  (let ((start (field-beginning)))
    (car (any (lambda (entry) (and (car entry) (= (car entry) start)))
              (-session-queue -session)))))

(defun -dequeue (entry session &optional discarded)
  "Remove ENTRY from the queue of SESSION.
In the buffer, if DISCARDED, the input is struck through."
  (setf (-session-queue session) (delq entry (-session-queue session)))
  (when-let* ((marker (car entry))
              (buffer (marker-buffer marker)))
    (with-current-buffer buffer
      (with-silent-modifications
        (let ((end (field-end marker)))
          (remove-text-properties marker end '(face nil))
          (when discarded
            (add-face-text-property marker end 'egent-cancelled-input)))))))

(defun -next-prompt (session)
  "Start a prompt turn of SESSION with a queued prompt, if possible."
  (when (and (eq (-session-status session) 'ready)
             (-session-queue session))
    (let* ((entry (car (-session-queue session)))
           (text (cdr entry)))
      (-dequeue entry session)
      (setf (-session-updated session) (let ((current-time-list nil))
                                         (current-time)))
      (setf (-session-status session) 'busy)
      (-refresh-menus session)
      (let ((turn (condition-case err
                      (-session-send-message session text)
                    (t (futur-failed err)))))
        (setf (-session-turn session) turn)
        (futur-let* ((reason <- turn))
          :on-error (lambda (err) (-end-turn session turn nil err))
          (-end-turn session turn reason)
          nil)))))

(defun -end-turn (session turn reason &optional err)
  "Clean up after the prompt TURN of SESSION ended.
REASON is the stop reason, or nil if the turn failed with ERR."
  (when (eq turn (-session-turn session))
    (setf (-session-turn session) nil
          (-session-updated session) (let ((current-time-list nil))
                                       (current-time)))
    (when (eq (-session-status session) 'busy)
      (setf (-session-status session) 'ready))
    (unwind-protect
        (-with-session-buffer session
          (-cancel-elicitations)
          (remhash 'plan -blocks)
          (cond
           (err (-notice session (format "Prompt turn failed: %s"
                                         (error-message-string err))
                         'egent-error))
           ((equal reason "end_turn"))
           ((equal reason "cancelled") (-notice session "Cancelled."))
           (t (-notice session
                       (format "Prompt turn ended: %s"
                               (string-replace "_" " " (format "%s" reason)))
                       'egent-error))))
      (-refresh-menus session)
      (-next-prompt session))))

;;; Commands

;;;###autoload
(defun egent-find-session (provider directory &optional name)
  "Start a session with PROVIDER working in DIRECTORY and show its buffer.
NAME is the id or title of a session saved by PROVIDER, which is then
resumed, or else the title of the new session.  If that session is
already open, show its buffer instead.  If NAME is nil or empty, start a
new untitled session.

Interactively, ask for the provider, among those given by
`egent-default-provider', unless there is only one.  Then ask for a
session, offering the saved sessions of the provider for completion; an
empty answer starts a new session.  The directory is the current
project's root or, outside of projects, `default-directory'.  With a
prefix argument, also ask for a directory."
  (interactive
   (let* ((provider (-read-provider))
          (root (if-let* ((project (project-current)))
                    (project-root project)
                  default-directory))
          (directory (if current-prefix-arg
                         (read-directory-name "Directory: " root root t)
                       root)))
     (list provider
           directory
           (completing-read
            "Session (empty for a new one): "
            (-saved-session-table provider
                                   (-saved-sessions provider directory))
            nil nil nil '-session-history))))
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         (name (unless (length= name 0) name))
         (saved (when name
                   (car (any (lambda (saved)
                               (or (equal name (alist-get 'id saved))
                                   (equal name (alist-get 'title saved))))
                             (-saved-sessions provider directory)))))
         (open (when saved
                 (-menu-entry-buffer
                  (cons provider (alist-get 'id saved))))))
    (pop-to-buffer
     (or open
         (when saved
           (let-alist saved
             (-new-session provider
                           (file-name-as-directory
                            (expand-file-name (or .directory directory)))
                           .id .title)))
         (-new-session provider directory nil name)))))

(defun -new-session (provider directory &optional id title)
  "Start a session with PROVIDER in DIRECTORY and return its buffer.
If ID is non-nil, resume the saved session with that id.  TITLE is the
title of the session, if known.  In the new buffer,
`egent-default-provider' is PROVIDER.  Prompts sent while the session
starts are queued."
  (let* ((entry (or (assq provider egent-providers)
                    (error "Unknown provider: %s" provider)))
         (session (funcall (intern (format "egent-%s--session-create"
                                           (-provider-backend entry)))
                           :provider entry
                           :id id
                           :title title
                           :updated (let ((current-time-list nil))
                                      (current-time))))
         (buffer (generate-new-buffer "*egent*")))
    (setf (-session-buffer session) buffer)
    (with-current-buffer buffer
      (setq default-directory directory)
      (rename-buffer (-format-session egent-buffer-name session) t)
      (egent-session-mode)
      (setq egent-default-provider provider
            -session session)
      (-update-prompt)
      (goto-char (point-max))
      (-notice session (format "%s %s in %s…"
                               (if id "Resuming" "Starting")
                               provider (abbreviate-file-name directory))))
    (-refresh-menus session)
    (futur-let* ((_ <- (condition-case err
                           (-session-start session)
                         (t (futur-failed err)))))
      :on-error (lambda (err)
                  (-report-failure session "Starting the session" err)
                  (setf (-session-status session) 'dead)
                  (-session-close session)
                  (-refresh-menus session))
      (unless (eq (-session-status session) 'dead)
        (setf (-session-status session) 'ready)
        (-notice session (if id "Session resumed." "Session started."))
        (-refresh-menus session)
        (-next-prompt session)))
    buffer))

(defun egent-rename-session (session title)
  "Rename SESSION to TITLE.
Interactively, rename the session at point in a session list, or the
session of the current session buffer."
  (interactive
   (let ((session (cond
                   ((derived-mode-p 'egent-menu-mode)
                    (buffer-local-value '-session (-menu-buffer-at-point)))
                   ((derived-mode-p 'egent-session-mode) -session)
                   (t (user-error "Not in a session or session list")))))
     (list session
           (read-string "Rename session to: "
                        nil nil (-session-title session))))
   egent-session-mode egent-menu-mode)
  (futur-bind (condition-case err
                  (-session-rename session title)
                (t (futur-failed err)))
              #'ignore
              (lambda (err)
                (-report-failure session "Renaming the session" err))))

;;;; Forking

(defun egent-fork-session (source &optional nodisplay)
  "Fork the saved session SOURCE and show the new session, unless NODISPLAY.
SOURCE is either a cons (PROVIDER . SESSION-ID) or a marker in the
buffer of an open session.  A cons designates a saved session, and the
new session is a copy of it.  A marker designates the session of its
buffer, and the new session has the messages of the original only up to
and including the last message shown before the marker, unless the
marker is at the prompt, in which case it is a copy as well.

The new session works in the directory of the original.  Backends that
can only copy sessions signal a `user-error' for a marker that is not at
the prompt.

Interactively, fork the session at point in a session list, or the
session of the current session buffer, at point.

Return a futur of the buffer of the new session."
  (interactive
   (list (cond
          ((derived-mode-p 'egent-menu-mode)
           (pcase (or (tabulated-list-get-id) (user-error "No session here"))
             (`(,_ . ,_) (tabulated-list-get-id))
             (_ (user-error "This session has not started yet"))))
          ((derived-mode-p 'egent-session-mode) (point-marker))
          (t (user-error "Not in a session or session list"))))
   egent-session-mode egent-menu-mode)
  (futur-let*
      ((`(,provider ,session-id ,fork-point)
        (pcase source
          (`(,provider . ,id) (list provider id nil))
          ((pred markerp)
           (with-current-buffer (marker-buffer source)
             (list (car (-session-provider -session))
                   (or (-session-id -session)
                       (user-error "This session has not started yet"))
                   (and (< source -output-marker) source))))))
       (entry (or (assq provider egent-providers)
                  (user-error "Unknown provider: %s" provider)))
       (forked <- (-fork-session (-provider-backend entry)
                                 entry session-id fork-point))
       ;; This runs in a futur continuation, so in a thread, but the
       ;; backends make their processes readable from the main thread.
       (buffer (let-alist forked
                 (-new-session provider
                               (file-name-as-directory
                                (expand-file-name .directory))
                               .id .title))))
    :on-error (lambda (err)
                (message "Forking the session failed: %s"
                         (error-message-string err)))
    (unless nodisplay (pop-to-buffer buffer))
    buffer))

;;; Session buffer

;;;; Prompt and input

(defun -prompt-string ()
  "Return the prompt, with the properties of a comint prompt."
  (propertize (-format-session egent-prompt-format -session)
              'egent-prompt t 'field 'output 'read-only t
              'rear-nonsticky t 'front-sticky '(read-only)))

(defun -update-prompt ()
  "Compute the prompt of the current buffer and replace the current one."
  (when-let* ((proc (get-buffer-process (current-buffer)))
              (start (marker-position -output-marker)))
    (let* ((inhibit-read-only t)
           (end (process-mark proc))
           (old-length (- end start)))
      ;; Insert the new prompt before deleting the old one, so that
      ;; point at the old prompt ends up after the new one.
      (-with-output-edit start
        (insert (-prompt-string))
        (delete-region (point) (+ (point) old-length))
        (set-marker -output-marker start)
        (set-marker end (point))))))

(defun -insert-prompt ()
  "Insert a new prompt at the end of the buffer.
Text before it becomes part of the history; new blocks are inserted
right before the prompt.  Forget the undo history, which is that of
the previous prompts."
  (let ((inhibit-read-only t)
        (proc (get-buffer-process (current-buffer))))
    (save-excursion
      (goto-char (point-max))
      (let ((start (point)))
        (insert (-prompt-string))
        (set-marker -output-marker start)
        (set-marker (process-mark proc) (point))))
    (unless (eq buffer-undo-list t)
      (setq buffer-undo-list nil))))

(defun -typed-answer (block text)
  "Return the answer that TEXT, typed at the prompt, gives to BLOCK.
BLOCK is a pending permission request or question.  For a permission
request, TEXT must be the name of an option, ignoring case.
Return nil if TEXT is not a valid answer."
  (setq text (string-trim text))
  (let-alist block
    (pcase (car block)
      ('question (if .multiple (split-string text "[ \t]*,[ \t]*" t) text))
      ('permission
       (assoc-string text (mapcar (lambda (o) (alist-get 'name o)) .options)
                     t)))))

(defun -send-input (_proc input)
  "Send INPUT, typed at the prompt, to the current session.
This is the `comint-input-sender' of `egent-session-mode'.  If a
permission request or question is pending, INPUT answers the oldest one
instead."
  (unless (-session-live-p -session)
    (user-error "The session has terminated"))
  (let* ((inhibit-read-only t)
         (start comint-last-input-start)
         (end (field-end start))
         (block (car -pending-elicitations)))
    (-abbreviate-prompt start end)
    ;; Comint has inserted a newline after the input; make that a
    ;; blank line before the new prompt.
    (save-excursion
      (goto-char (point-max))
      (insert (propertize "\n" 'field 'output)))
    (-insert-prompt)
    (goto-char (point-max))
    (cond ((string-blank-p input) nil)
          (block
           (if-let* ((answer (-typed-answer block input)))
               (-resolve-elicitation block answer)
             (-notice
              -session
              (format "Answer one of: %s"
                      (mapconcat (lambda (o) (alist-get 'name o))
                                 (alist-get 'options block)
                                 ", "))
              'egent-error)))
          (t
           (let ((text (string-trim-right input)))
             ;; With `egent-send-immediately', steer the agent; this
             ;; signals a `user-error' if the backend can't do that.
             (if (and egent-send-immediately (-session-turn -session))
                 (-session-send-message -session text)
               (with-silent-modifications
                 (put-text-property start end 'face 'egent-queued-input))
               (setf (-session-queue -session)
                     (append (-session-queue -session)
                             (list (cons (copy-marker start) text))))
               (-next-prompt -session)))))))

(defun -old-input ()
  "Return the old input on the current line, for `comint-send-input'.
Strip the prompt.  Lines without one are output, not input, and give
the empty string, so that RET on them sends nothing."
  (let ((bol (pos-bol)))
    (if (get-text-property bol 'egent-prompt)
        (buffer-substring-no-properties
         (next-single-property-change bol 'egent-prompt nil (pos-eol))
         (pos-eol))
      "")))

(defun -completion-at-point ()
  "Complete the word at point in the prompt input.
A word starting with a slash at the beginning of the input completes to
the slash commands of the agent; one starting with @ completes to file
names.  If there is a question pending, the possible answers are
offered.

This intended as a member of `completion-at-point-functions'."
  (when-let* ((session -session)
              (pmark (process-mark (get-buffer-process (current-buffer))))
              (_ (<= pmark (point)))
              (start (save-excursion
                       (skip-chars-backward "^ \t\n" pmark)
                       (point)))
              (end (save-excursion
                     (skip-chars-forward "^ \t\n")
                     (point))))
    (cond
     ((and (= start pmark) (eq (char-after start) ?/))
      (let* ((commands (-session-commands session))
             (metadata `(metadata
                         (category . egent-command)
                         (annotation-function
                          . ,(lambda (name)
                               (let-alist (cdr (assoc name commands))
                                 (when .annotation (concat " " .annotation)))))
                         (company-doc-buffer
                          . ,(lambda (name)
                               (let-alist (cdr (assoc name commands))
                                 (when .description
                                   (with-current-buffer (get-buffer-create " *egent-doc*")
                                     (erase-buffer)
                                     (insert .description)
                                     (unless (search-backward "\n" nil t)
                                       (fill-region (point-min) (point-max)))
                                     (current-buffer)))))))))
        (list (1+ start) end
              (lambda (string predicate action)
                (if (eq action 'metadata)
                    metadata
                  (complete-with-action action commands string predicate))))))
     ((eq (char-after start) ?@)
      (list (1+ start) end #'completion-file-name-table))
     (-pending-elicitations
      (let* ((block (car -pending-elicitations))
             (cands (mapcar (lambda (o) (alist-get 'name o))
                            (alist-get 'options block))))
        (list start end
              (lambda (string pred action)
                (if (eq action 'metadata)
                    `(metadata
                      (category . egent-answer)
                      (display-sort-function . ,#'identity))
                  (complete-with-action action cands string pred)))))))))

(defun -maybe-complete (command)
  "Run COMMAND, then complete if originally just after prompt.
To be used as :filter property of a menu item."
  (when (and (get-text-property (1- (point)) 'egent-prompt)
             (not (get-text-property (point) 'egent-prompt)))
    (lambda () (interactive)
      (setq this-command command)
      (call-interactively command)
      (completion-at-point))))

;;;; Mode line and header line

(defun -mode-line-process ()
  "Return the status shown in the mode line of a session buffer."
  (when -session
    (let ((queued (length (-session-queue -session))))
      (concat
       (pcase (-session-status -session)
         ('starting ":Starting")
         ('busy (if-let* ((block (car -pending-elicitations)))
                    (format ":%s" (capitalize (symbol-name (car block))))
                  ":Working"))
         ('dead ":Terminated"))
       (when (plusp queued) (format "[%s queued]" queued))))))

(defun -choice-name (choices value-id)
  "Return the display name of VALUE-ID, a value among CHOICES, as a string.
CHOICES is as in the `options' entry of the result of
`egent--session-get-options'.  Return nil if VALUE-ID is nil, that is,
if there is no value."
  (or (alist-get 'name (cdr (assoc value-id choices)))
      (and value-id (format "%s" value-id))))

(defvar -header-line-separator " · ")

(defun -header-line-item (text)
  "Return TEXT as an item of the header line, after a separator.
Return the empty string if TEXT is nil."
  (if text
      (concat -header-line-separator (string-replace "%" "%%" text))
    ""))

(defun -header-line-title ()
  "Return the title item of the header line."
  (with-memoization (alist-get 'title -session-cache)
    (-header-line-item (-session-title -session))))

(defun -header-line-mode ()
  "Return the mode item of the header line."
  (with-memoization (alist-get 'mode -session-cache)
    (-header-line-item
     (unless (eq (-session-status -session) 'starting)
       (let-alist (cdr (assoc "mode" (-session-get-options -session)))
         (when .value
           (concat "mode: " (-choice-name .options .value))))))))

(defun -header-line-model ()
  "Return the model item of the header line."
  (with-memoization (alist-get 'model -session-cache)
    (-header-line-item
     (unless (eq (-session-status -session) 'starting)
       (let-alist (cdr (assoc "model" (-session-get-options -session)))
         (when .value
           (concat "model: " (-choice-name .options .value))))))))

(defun -header-line-context ()
  "Return the context usage item of the header line."
  (with-memoization (alist-get 'context -session-cache)
    (-header-line-item
     (pcase (-session-token-usage -session)
       (`(,used . ,size)
        (format "context: %s/%s"
                (file-size-human-readable used 'si)
                (file-size-human-readable size 'si)))))))

(defun -header-line-cost ()
  "Return the cost item of the header line."
  (with-memoization (alist-get 'cost -session-cache)
    (-header-line-item
     (pcase (-session-token-cost -session)
       (`(,amount . ,currency)
        (format "cost: %.2f %s" amount currency))))))

(defvar -header-line-format
  '(-session
    ((:propertize (:eval (symbol-name (car (-session-provider -session))))
                  face bold)
     (:eval (-header-line-title))
     (:eval (-header-line-mode))
     (:eval (-header-line-model))
     (:eval (-header-line-context))
     (:eval (-header-line-cost))))
  "Header line of session buffers, a mode line construct.")
(put '-header-line-format 'risky-local-variable t)

(defun -header-line-menu (event)
  "Pop up the session menu at EVENT, a click on the header line."
  (interactive "e" ignore)
  (with-current-buffer (window-buffer (posn-window (event-start event)))
    (popup-menu (symbol-value '-session-mode-menu) event)))

;;;; Major mode

(defvar-keymap egent-session-mode-map
  :doc "Keymap for `egent-session-mode'."
  "<header-line> <down-mouse-1>" #'-header-line-menu
  "/" (list 'menu-item nil #'self-insert-command :filter #'-maybe-complete)
  "@" (list 'menu-item nil #'self-insert-command :filter #'-maybe-complete)
  "C-c C-a" #'egent-answer
  "C-c C-d" #'egent-quit
  "C-c C-f" #'egent-fork-session
  "C-c RET" #'egent-send-immediately
  "C-c C-r" #'egent-rename-session
  "C-c C-s" #'egent-session-settings
  "C-c C-u" #'egent-clear-queue
  "S-<return>" #'newline)

(easy-menu-define -session-mode-menu egent-session-mode-map
  "Menu for `egent-session-mode'."
  `("Egent"
    ["Flush Queue" egent-send-immediately
     :active (and -session (-session-queue -session))
     :help "Send new prompts waiting in the queue (steering)"]
    ["Clear Queue" egent-clear-queue
     :active (and -session (-session-queue -session))
     :help "Discard prompts waiting in the queue"]
    ["Interrupt" comint-interrupt-subjob
     :active (and -session (-session-turn -session))
     :help "Cancel the current prompt turn and discard queued prompts"]
    ["Quit Session" egent-quit
     :help "Terminate this session, keeping the buffer"]
    ["Rename Session" egent-rename-session
     :help "Change the current session title"]
    ["Fork Session" egent-fork-session
     :help "Start a new session branching off from the current one"]
    ("Session Settings" :filter -settings-menu-items)
    "---"
    ["Find or Start Session" egent-find-session
     :help "Start a new session or resume a saved one"]
    ["List Sessions" egent-list-sessions
     :help "List the open and saved sessions"]
    ["Customize Egent" (customize-group 'egent)]))

(define-derived-mode egent-session-mode comint-mode "Egent"
  "Major mode for conversing with a coding agent.
Type a prompt after the prompt string and press \\<egent-session-mode-map>\\[comint-send-input] to send it.
Prompts sent while the agent is working are queued.  While the agent
waits for the answer to a permission request or question, input answers
it instead.
\\{egent-session-mode-map}"
  :interactive nil
  (setq header-line-format '-header-line-format)
  (setq list-buffers-directory default-directory)
  (setq -blocks (make-hash-table :test #'equal))
  (setq -output-marker (point-min-marker))
  (set-marker-insertion-type -output-marker t)
  (add-to-invisibility-spec '(egent-hidden . t))
  ;; Font lock never fontifies session buffers, since it would remove the
  ;; `face' properties we put on blocks.  Markdown is rendered when it is
  ;; displayed, by a function we register with jit-lock.
  (setq font-lock-defaults nil)
  (setq-local jit-lock-contextually nil)
  (jit-lock-register #'-fontify-region)
  ;; Completion
  (setq-local indent-line-function #'ignore)
  (add-hook 'completion-at-point-functions #'-completion-at-point nil t)
  ;; Killing and yanking
  (setq-local filter-buffer-substring-function #'-filter-buffer-substring)
  (make-local-variable 'yank-excluded-properties)
  (cl-pushnew 'face yank-excluded-properties)
  (visual-line-mode 1)
  ;; Comint stuff
  (setq-local comint-use-prompt-regexp nil)
  (setq-local comint-get-old-input #'-old-input)
  (setq-local comint-input-sender #'-send-input)
  (setq mode-line-process '(:eval (-mode-line-process)))
  (add-hook 'interrupt-process-functions #'-interrupt-process -90 t)
  (add-hook 'kill-buffer-hook #'-kill-buffer-hook nil t)
  (add-hook 'context-menu-functions #'-session-context-menu nil t)
  ;; As in ielm, a dummy process provides the process mark and the
  ;; machinery behind `comint-send-input'.  The actual communication
  ;; happens elsewhere.
  (unless (get-buffer-process (current-buffer))
    (make-pipe-process :name "egent" :buffer (current-buffer)
                       :noquery t :filter #'ignore)))

(defun -filter-buffer-substring (beg end &optional delete)
  "Return the visible text between BEG and END, as a string.
If DELETE is non-nil, delete the whole region, including invisible text.
Used as `filter-buffer-substring-function' in session buffers."
  ;; TODO: This bluntly removes all Markdown markup.  It would be
  ;; nicer to preserve markup of elements entirely contained in the
  ;; region.
  (let ((string (buffer-substring--filter beg end delete))
        (pos 0)
        (pieces nil))
    (while-let ((end (and (< pos (length string))
                          (next-single-property-change pos 'invisible string
                                                       (length string)))))
      (unless (invisible-p (get-text-property pos 'invisible string))
        (push (substring string pos end) pieces))
      (setq pos end))
    (apply #'concat (nreverse pieces))))

(defun -kill-buffer-hook ()
  "Terminate the session of the buffer being killed."
  (when -session
    (-cancel-elicitations)
    (setf (-session-status -session) 'dead)
    (-session-close -session)
    (run-at-time 0 nil #'-refresh-menus)))

;;;; Prompt queue

(defun -interrupt-process (&rest _)
  "Cancel the current prompt turn and discard queued prompts.
Runs from `interrupt-process-functions' in session buffers, which makes
\\[comint-interrupt-subjob] work as expected.  Always return non-nil, to
prevent the default function from signaling the dummy process."
  (let ((session (-current-session)))
    (when-let* ((queue (-session-queue session)))
      (dolist (entry queue)
        (-dequeue entry session t))
      (message "Discarded %s queued prompt%s" (length queue)
               (if (length= queue 1) "" "s")))
    (if (not (-session-turn session))
        (message "No prompt turn to cancel")
      (-with-session-buffer session (-cancel-elicitations))
      (-session-cancel session))
    (-refresh-menus session)
    t))

(defun egent-clear-queue (&optional arg)
  "Remove queued prompts from the queue.
At the prompt, clear the whole queue.  With point on a queued prompt,
remove just that one.  With a prefix argument, send the prompts to the
agent right away, as steering prompts."
  (interactive "P" egent-session-mode)
  (let* ((session (-current-session))
         (entry (-queued-entry-at-point))
         (queue (cond
                 (entry (list entry))
                 ((>= (point) (process-mark (get-buffer-process
                                             (current-buffer))))
                  (copy-sequence (-session-queue session)))
                 (t (user-error
                     "Point is neither at the prompt nor on a queued prompt")))))
    (dolist (entry queue)
      (when arg ; Send first, so that the queue is intact if that fails.
        (-session-send-message session (cdr entry)))
      (-dequeue entry session (not arg)))
    (message "%s %s queued prompt%s" (if arg "Sent" "Discarded")
             (length queue) (if (length= queue 1) "" "s"))
    (-refresh-menus session)))

(defun -session-context-menu (menu click)
  "Context menu for the queued prompt at CLICK in a session buffer.
MENU and CLICK are as expected of a member of `context-menu-functions'."
  (mouse-set-point click)
  (when (and -session (-queued-entry-at-point))
    (dolist (item '(["Queued Prompt" nil :active nil]
                    ["Send Immediately" (egent-clear-queue t)
                     :keys "\\[universal-argument] \\[egent-clear-queue]"
                     :help "Send this prompt to the agent right away (steering)"]
                    ["Cancel" egent-clear-queue
                     :help "Remove this prompt from the queue"]
                    "--"))
      (easy-menu-add-item menu nil item)))
  menu)

(defun egent-send-immediately ()
  "Steer the agent by sending a prompt right away.
Like `comint-send-input', but does not wait for the current turn to end.
Signal an error if the backend does not support steering."
  (interactive nil egent-session-mode)
  (let ((egent-send-immediately t))
    (comint-send-input)))

;;;; Session settings

(defclass -transient-setting (transient-suffix)
  ((current :initarg :current :initform nil
            :documentation "Value id of the current value of the setting.")
   (help :initarg :help :initform nil
         :documentation "Description of the setting, a string or nil.")
   (choices :initarg :choices :initform nil
            :documentation "\
The possible values, as in the `options' entry of the result of
`egent--session-get-options'."))
  "Transient class for Egent session settings.")

(cl-defmethod transient-format ((obj -transient-setting))
  "Show the key, the name and the value of the setting, then its help."
  (let ((help (unless (length= (oref obj help) 0)
                (propertize (string-replace "\n" "\n   " (oref obj help))
                            'face 'font-lock-doc-face))))
    (concat " " (transient-format-key obj)
            " " (transient-format-description obj)
            ": " (transient-format-value obj)
            (when help "\n  ")
            help)))

(cl-defmethod transient-format-value ((obj -transient-setting))
  (if-let* ((value-id (oref obj current))
            (name (-choice-name (oref obj choices) value-id)))
      (propertize name 'face 'transient-value)
    "unset"))

(defclass -transient-setting-toggle (-transient-setting) ()
  "Class for settings with two values, which the suffix switches.")

(cl-defmethod transient-infix-read ((obj -transient-setting-toggle))
  (let ((ids (mapcar #'car (oref obj choices))))
    (or (cadr (member (oref obj current) ids)) (car ids))))

(cl-defmethod transient-format-value ((obj -transient-setting-toggle))
  (concat
   (propertize "[" 'face 'transient-delimiter)
   (mapconcat (lambda (choice)
                (propertize (-choice-name (oref obj choices) (car choice))
                            'face (if (equal (car choice) (oref obj current))
                                      'transient-value
                                    'transient-inactive-value)))
              (oref obj choices)
              (propertize "|" 'face 'transient-delimiter))
   (propertize "]" 'face 'transient-delimiter)))

(defclass -transient-setting-menu (-transient-setting) ()
  "Class for settings with other numbers of values, chosen by completion.")

(cl-defmethod transient-infix-read ((obj -transient-setting-menu))
  (let* ((choices (oref obj choices))
         (names (mapcar (lambda (c) (cons (-choice-name choices (car c))
                                          (car c)))
                        choices))
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      `(metadata
                        (display-sort-function . ,#'identity)
                        (annotation-function
                         . ,(lambda (name)
                              (when-let* ((id (cdr (assoc name names)))
                                          (desc (alist-get
                                                 'description
                                                 (cdr (assoc id choices))))
                                          (_ (not (string-empty-p desc))))
                                (concat #("  " 1 2 (display (space :align-to 40)))
                                        desc)))))
                    (complete-with-action action names string pred)))))
    (cdr (assoc (completing-read (format "%s: " (oref obj description))
                                 table nil t nil nil
                                 (-choice-name (oref obj choices) (oref obj current)))
                names))))

(defun -set-option (session id name value value-name)
  "Set the option ID of SESSION to VALUE, then report the outcome.
NAME and VALUE-NAME are the display names of the option and of VALUE."
  (futur-let*
      ((_ <- (condition-case err
                 (-session-set-options session (list (cons id value)))
               (t (futur-failed err)))))
    :on-error (lambda (err)
                (-report-failure session "Setting the option" err))
    (-refresh-menus session)
    (message "%s set to `%s'" name value-name)
    nil))

(defun -settings-children (_children)
  "Return the suffixes of the settings menu, for the session in its scope."
  (let ((session (transient-scope))
        (taken '(?m ?p)))
    (mapcar
     (pcase-lambda (`(,id . ,props))
       (let-alist props
         (let ((key (or (cdr (assoc id '(("model" . ?m) ("mode" . ?p))))
                        (car (any (lambda (k) (not (member k taken)))
                                  `(,(downcase (string-to-char (or .name id)))
                                    ?1 ?2 ?3 ?4 ?5 ?6 ?7 ?8 ?9 ?0))))))
           (push key taken)
           (transient-parse-suffix
            #'-settings-transient
            (list
             (char-to-string key)
             (or .name id)
             (lambda ()
               (interactive)
               (let* ((obj (transient-suffix-object))
                      (value (transient-infix-read obj)))
                 (-set-option session id (oref obj description)
                              value (-choice-name (oref obj choices) value))))
             :class (if (length= .options 2)
                        '-transient-setting-toggle
                      '-transient-setting-menu)
             :current .value
             :help .description
             :choices .options)))))
     (-session-get-options session))))

(transient-define-prefix -settings-transient ()
  "Transient menu for `egent-session-settings'."
  [:class transient-column
   :description (lambda ()
                  (format "Session settings: %s\n"
                          (or (-session-title (transient-scope))
                              "(untitled)")))
   :setup-children -settings-children])
(put '-settings-transient 'completion-predicate 'ignore)

(defun -settings-menu-items (_items)
  "Return the items of the session settings submenu of the current session.
Each setting is a submenu with a radio item for each of its values.  To
be used as :filter property of a menu item."
  (when-let* ((session -session))
    (mapcar
     (pcase-lambda (`(,id . ,props))
       (let-alist props
         `(,(or .name id)
           :help ,.description
           ,@(mapcar
              (pcase-lambda (`(,value-id . ,choice))
                (let ((value-name (-choice-name .options value-id)))
                  `[,value-name
                    ,(lambda ()
                       (interactive)
                       (-set-option session id (or .name id)
                                    value-id value-name))
                    :style radio
                    :selected ,(equal value-id .value)
                    :help ,(alist-get 'description choice)]))
              .options))))
     (-session-get-options session))))

(defun egent-session-settings ()
  "Show a menu to view and change the settings of the current session.
Choosing a setting sets it and quits the menu.  A setting with two
values is switched to the other one; for the others, the value is read
with completion."
  (interactive nil egent-session-mode)
  (let ((session (-current-session)))
    (unless (-session-get-options session)
      (user-error "This agent has no settings"))
    (transient-setup '-settings-transient nil nil :scope session)))

;;;; Other commands

(defun egent-toggle-block (&optional block)
  "Collapse or expand the block at point.
Non-interactively, toggle BLOCK if non-nil, as the toggle button of a
block does."
  (interactive nil egent-session-mode)
  (let ((block (or block (get-text-property (point) 'egent-block))))
    (unless (and block (memq (car block) '(thought tool plan)))
      (user-error "Nothing to toggle here"))
    (-with-output-edit (alist-get 'position block)
      (-collapse-block block (not (-block-hidden-p block))))))

(defun egent-answer ()
  "Answer the oldest pending permission request or question of the session."
  (interactive nil egent-session-mode)
  (let* ((block (or (car -pending-elicitations)
                    (user-error "No pending permission request or question")))
         (options (alist-get 'options block))
         (names (mapcar (lambda (o) (alist-get 'name o)) options))
         (table (lambda (string predicate action)
                  (if (eq action 'metadata)
                      `(metadata
                        (category . egent-answer)
                        (display-sort-function . identity)
                        (cycle-sort-function . identity)
                        (annotation-function
                         . ,(lambda (name)
                              (when-let*
                                  ((option (car (any (lambda (o)
                                                       (equal (alist-get 'name o) name))
                                                     options)))
                                   (description (alist-get 'description option)))
                                (concat "  " description)))))
                    (complete-with-action action names string predicate))))
         (prompt (if-let* ((description (alist-get 'description block)))
                     (concat description " ") "Answer: "))
         (mustmatch (eq (car block) 'permission))
         (answer (if (alist-get 'multiple block)
                     (or (completing-read-multiple prompt table nil mustmatch)
                         (user-error "No answer given"))
                   (let ((answer (completing-read prompt table nil mustmatch)))
                     (when (string-empty-p answer)
                       (user-error "No answer given"))
                     answer))))
    (-resolve-elicitation block answer t)))

(defun egent-quit ()
  "Terminate the current session, keeping its buffer."
  (interactive nil egent-session-mode)
  (let ((session (-current-session)))
    (when (-session-live-p session)
      (-with-session-buffer session (-cancel-elicitations))
      (setf (-session-status session) 'dead)
      (-session-close session)
      (-notice session "Session terminated.")
      (-refresh-menus session))))

;;; Menu buffer

;; The session list shows the open sessions and the sessions saved by
;; the providers, which can be resumed from there.
;;
;; In a session list buffer, `list-buffers-directory' is the directory
;; whose sessions the list shows, or nil for all of them.  This is a
;; slight abuse of the variable, which is meant for the directory of
;; buffers that don't visit files, but it saves a variable of our own.

(defvar-local -saved-sessions nil
  "Alist (PROVIDER . SESSIONS) of the saved sessions in the session list.
SESSIONS is a list of alists, as returned by `egent--provider-sessions'.")

(defvar-local -menu-pending 0
  "Number of providers whose saved sessions are being listed.")

(defun -session-state (session)
  "Return a short description of the state of SESSION."
  (pcase (-session-status session)
    ('starting "starting")
    ('ready "idle")
    ('busy (if-let* ((block (car (-with-session-buffer session -pending-elicitations))))
               (symbol-name (car block))
             "working"))
    ('dead "terminated")))

(defun -format-time (time)
  "Format TIME, a Lisp time, briefly, or return \"\" if nil.
The result has a property `egent-time' with TIME as a float, for sorting."
  (if (not time)
      ""
    (let ((current-time-list nil))
      (propertize (format-time-string
                   (if (time-less-p (time-subtract nil (* 20 3600)) time)
                       "%R" "%F")
                   time)
                  'egent-time (float-time time)))))

(defun -menu-time< (a b)
  "Return non-nil if the session list entry A was updated before B."
  (let ((time (lambda (entry)
                (or (get-text-property 0 'egent-time (aref (cadr entry) 1)) 0))))
    (< (funcall time a) (funcall time b))))

(defun -open-session-entry (buffer)
  "Return the session list entry of the session of BUFFER.
Its id is (PROVIDER . ID), like the entry of the saved session, so that
it keeps its place when the session is resumed, or BUFFER if the session
has no id yet."
  (let* ((session (buffer-local-value '-session buffer))
         (state (-session-state session))
         (provider (car (-session-provider session))))
    (list (if-let* ((id (-session-id session))) (cons provider id) buffer)
          (vector
           (propertize state 'face
                       (pcase state
                         ((or "permission" "question") 'egent-question)
                         ("working" 'egent-activity)
                         ("terminated" 'shadow)
                         (_ 'default)))
           (-format-time (-session-updated session))
           (truncate-string-to-width (or (-session-title session) "") 40 nil nil t)
           (symbol-name provider)
           (abbreviate-file-name (-session-directory session))))))

(defun -saved-session-entry (provider saved)
  "Return the session list entry of STORED, a saved session of PROVIDER."
  (list (cons provider (alist-get 'id saved))
        (vector (propertize "inactive" 'face 'shadow)
                (-format-time (-saved-session-time saved))
                (truncate-string-to-width (or (alist-get 'title saved) "") 40
                                          nil nil t)
                (symbol-name provider)
                (if-let* ((directory (alist-get 'directory saved)))
                    (abbreviate-file-name directory) ""))))

(defun -menu-includes-p (session)
  "Return non-nil if the session list in the current buffer shows SESSION.
If the buffer of SESSION was killed, its directory is unknown, so assume
that this list may have shown it."
  (or (not (buffer-live-p (-session-buffer session)))
      (and (assq (car (-session-provider session)) (-providers))
           (or (not list-buffers-directory)
               (file-in-directory-p (-session-directory session)
                                    list-buffers-directory)))))

(defun -menu-entries ()
  "Return the entries of the session list, for `tabulated-list-entries'."
  (let* ((open (seq-filter
                (lambda (buffer)
                  (when-let* ((session (buffer-local-value '-session buffer)))
                    (-menu-includes-p session)))
                (buffer-list)))
         (ids (mapcar (lambda (buffer)
                        (let ((session (buffer-local-value '-session buffer)))
                          (cons (car (-session-provider session)) (-session-id session))))
                      open)))
    (append
     (mapcar #'-open-session-entry open)
     (mapcan (pcase-lambda (`(,provider . ,sessions))
               (mapcan (lambda (saved)
                         (unless (member (cons provider (alist-get 'id saved)) ids)
                           (list (-saved-session-entry provider saved))))
                       sessions))
             -saved-sessions))))

(defun -list-saved-sessions ()
  "Ask the current providers for their saved sessions, for the session list.
Keep showing the sessions known so far, and replace those of each
provider as its answer comes in."
  (let ((buffer (current-buffer))
        (directory list-buffers-directory))
    (setq -saved-sessions (seq-filter (lambda (entry)
                                        (assq (car entry) (-providers)))
                                      -saved-sessions))
    (setq -menu-pending 0)
    (dolist (provider (-providers))
      (incf -menu-pending)
      (futur-let*
          ((name (car provider))
           (default-directory (or directory default-directory))
           (sessions <- (condition-case err
                            (-provider-sessions name directory)
                          (t (futur-failed err)))))
        :on-error (lambda (err)
                    (-log-error "Listing the sessions of %s failed: %s"
                                name (error-message-string err))
                    (-update-saved-sessions buffer name nil t))
        (-update-saved-sessions buffer name sessions)))
    (force-mode-line-update)))

(defun -update-saved-sessions (buffer provider sessions &optional failed)
  "Show the saved SESSIONS of PROVIDER in the session list BUFFER.
They replace those shown before, unless FAILED, in which case the old
ones stay."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (decf -menu-pending)
      (unless failed
        (setf (alist-get provider -saved-sessions nil t) sessions))
      (-menu-print)
      (force-mode-line-update)))
  nil)

(defun -menu-entry-buffer (id)
  "Return the buffer of the open session whose session list entry is ID.
Return nil if the session is not open."
  (pcase id
    ((pred bufferp) (and (buffer-live-p id) id))
    (`(,provider . ,session-id)
     (car (any (lambda (buffer)
                 (when-let* ((session (buffer-local-value '-session buffer)))
                   (and (eq (car (-session-provider session)) provider)
                        (equal (-session-id session) session-id))))
               (buffer-list))))))

(defun -menu-buffer-at-point (&optional ensure)
  "Return the buffer of the session at point, optionally opening it.
If the session at point is not open, resume it when ENSURE is non-nil
and signal an error otherwise."
  (let ((id (or (tabulated-list-get-id) (user-error "No session here"))))
    (or (-menu-entry-buffer id)
        (unless ensure (user-error "No open session here"))
        (pcase id
          ((pred bufferp)
           (-menu-print)
           (user-error "The session buffer has been killed"))
          (`(,provider . ,session-id)
           (let ((saved (car (any (lambda (saved)
                                    (equal (alist-get 'id saved) session-id))
                                  (alist-get provider -saved-sessions)))))
             (-new-session provider
                           (file-name-as-directory
                            (or (alist-get 'directory saved)
                                list-buffers-directory
                                default-directory))
                           session-id
                           (alist-get 'title saved))))))))

(defun egent-menu-visit ()
  "Show the session at point, resuming it if it is saved."
  (interactive nil egent-menu-mode)
  (pop-to-buffer (-menu-buffer-at-point t)))

(defun egent-menu-display ()
  "Show the session at point in another window, without selecting it."
  (interactive nil egent-menu-mode)
  (display-buffer (-menu-buffer-at-point t) t))

(defun egent-menu-quit-session ()
  "Terminate the session at point, keeping its buffer."
  (interactive nil egent-menu-mode)
  (with-current-buffer (-menu-buffer-at-point)
    (egent-quit)))

(defun egent-menu-kill-buffer ()
  "Kill the buffer of the session at point, terminating the session."
  (interactive nil egent-menu-mode)
  (kill-buffer (-menu-buffer-at-point))
  (-menu-print))

(defvar-keymap egent-menu-mode-map
  :doc "Keymap for `egent-menu-mode'."
  "RET" #'egent-menu-visit
  "o" #'egent-menu-display
  "C-o" #'egent-menu-display
  "k" #'egent-menu-quit-session
  "D" #'egent-menu-kill-buffer
  "R" #'egent-rename-session
  "F" #'egent-fork-session)

(easy-menu-define nil egent-menu-mode-map
  "Menu for `egent-menu-mode'."
  '("Egent"
    ["Refresh" revert-buffer
     :help "Reload the list of saved sessions"]
    ["Quit" quit-window
     :help "Close the session list"]
    "---"
    ["Customize Egent" (customize-group 'egent)]))

(defun -menu-context-menu (menu click)
  "Context menu for the session at CLICK in a session list.
MENU and CLICK are as expected of a member of `context-menu-functions'."
  (mouse-set-point click)
  (when (tabulated-list-get-id)
    (dolist (item '(["Visit Session" egent-menu-visit
                     :help "Show the session at point, resuming it if it is saved"]
                    ["Display Session" egent-menu-display
                     :help "Show the session at point in another window"]
                    ["Rename Session" egent-rename-session]
                    ["Fork Session" egent-fork-session]
                    ["Quit Session" egent-menu-quit-session]
                    ["Kill Buffer" egent-menu-kill-buffer]))
      (easy-menu-add-item menu nil item)))
  menu)

(define-derived-mode egent-menu-mode tabulated-list-mode
  "Egent Sessions"
  "Major mode for listing Egent sessions.
The list shows the open sessions and the sessions saved by the
providers, most recently updated first.
\\{egent-menu-mode-map}"
  :interactive nil
  (setq tabulated-list-format [("State" 10 t)
                               ("Updated" 10 -menu-time<)
                               ("Title" 40 t)
                               ("Provider" 10 t)
                               ("Directory" 0 t)]
        tabulated-list-sort-key '("Updated" . t)
        tabulated-list-entries #'-menu-entries
        tabulated-list-padding 1
        mode-line-process '(:eval (when (plusp -menu-pending) ":Loading")))
  (add-hook 'tabulated-list-revert-hook #'-list-saved-sessions nil t)
  (add-hook 'context-menu-functions #'-menu-context-menu nil t)
  (tabulated-list-init-header))

(defun -menu-print ()
  "Print the session list in the current buffer.
Keep point, and the point of the windows showing the buffer, on the
same session, or move it to the top if the session is gone."
  (let ((windows (mapcar (lambda (window)
                           (cons window (tabulated-list-get-id (window-point window))))
                         (get-buffer-window-list nil nil t))))
    (tabulated-list-print t)
    (pcase-dolist (`(,window . ,id) windows)
      (set-window-point
       window
       (save-excursion
         (goto-char (point-min))
         (while (and (not (eobp)) id (not (equal (tabulated-list-get-id) id)))
           (forward-line 1))
         (if (and id (not (eobp))) (point) (point-min)))))))

(defun -refresh-menus (&optional session)
  "Reset the cache of SESSION and redisplay the session lists in windows.
Call this whenever SESSION changed, in particular when a backend
updates its title, options, commands or usage.  Skip the lists that do
not show SESSION.  If SESSION is nil, as when there is no session to
ask, redisplay all of them and reset no cache."
  (when session
    (-with-session-buffer session
      (setq -session-cache nil)))
  (dolist (buffer (delete-dups
                   (mapcar #'window-buffer (window-list-1 nil 'nomini t))))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'egent-menu-mode)
                 (or (not session) (-menu-includes-p session)))
        (-menu-print)))))

;;;###autoload
(defun egent-list-sessions (&optional project)
  "List the open sessions and the sessions saved by the providers.

If PROJECT is a project object or a directory (as a string), list only
the sessions in it, considering only the providers named by the
directory-local value of `egent-default-provider'.

If PROJECT is nil, list all sessions, considering only the providers
named by the default value of `egent-default-provider'.

Interactively, use the current project.  With one prefix argument, ask
for a directory.  With two prefix arguments, list all sessions."
  (interactive
   (list (pcase (prefix-numeric-value current-prefix-arg)
           (16 nil)
           (4 (read-directory-name "List sessions in: " nil nil t))
           (_ (or (project-current) default-directory)))))
  (let* ((directory (cond ((stringp project) (file-name-as-directory
                                              (expand-file-name project)))
                          (project (project-root project))))
         (providers (if directory
                        (let ((default-directory directory))
                          (with-temp-buffer
                            (hack-dir-local-variables-non-file-buffer)
                            egent-default-provider))
                      (default-value 'egent-default-provider)))
         (buffer (get-buffer-create
                  (cond ((stringp project)
                         (format "*Egent Sessions: %s*"
                                 (file-name-nondirectory
                                  (directory-file-name directory))))
                        (project (format "*Egent Sessions: %s*"
                                         (project-name project)))
                        (t "*Egent Sessions*")))))
    (with-current-buffer buffer
      (egent-menu-mode)
      (setq egent-default-provider providers)
      (setq default-directory (or directory (expand-file-name "~/")))
      (setq list-buffers-directory directory)
      (-list-saved-sessions)
      (-menu-print))
    (pop-to-buffer buffer)))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent--"))
;; End:

(provide 'egent)
;;; egent.el ends here
