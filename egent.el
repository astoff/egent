;;; egent.el --- Interface to coding agents        -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Augusto Stoffel

;; Author: Augusto Stoffel <arstoffel@gmail.com>
;; Keywords: tools, comm
;; Package-Requires: ((emacs "31.1") (futur "2.1"))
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
;; - `egent-t3' drives threads of a T3 Code server.
;;
;; Entry points: `egent' starts or shows a session,
;; `egent-send-region' sends text to it from another buffer and
;; `egent-list-sessions' lists the sessions.
;;
;; Writing a backend: define a struct including `egent-session', an
;; autoloaded method of `egent--make-session' for the backend symbol
;; that requires the backend's file, and methods of the generic
;; functions in the "Backend protocol" section below.  Backends report
;; what happens with the functions of the "Frontend protocol" section.
;; Asynchronous operations return futurs (see futur.el).

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'format-spec)
(require 'futur)
(require 'icons)
(require 'iso8601)
(require 'project)
(require 'subr-x)
(require 'tabulated-list)

;;; Customization

(defgroup egent nil
  "Interface to coding agents."
  :group 'tools
  :prefix "egent-")

(defcustom egent-providers nil
  "Providers of coding agents known to `egent'.
Each element has the form (NAME . PLIST), where NAME is a symbol.
PLIST can contain the following keys:

  :type         The backend symbol, `acp' or `t3'.
  :command      For ACP agents, the command line as a list of strings.
  :environment  A list of \"VAR=VALUE\" strings for the agent process.
  :mode         The id of a mode to switch to when the session starts.
  :options      An alist of (ID . VALUE) config options to set when the
                session starts, for example ((\"model\" . \"haiku\")).

Backends can recognize further keys; see for example `egent-t3'.
The customization interface offers ready-made PLISTs for some agents."
  :type '(alist :key-type (symbol :tag "Name")
                :value-type
                (choice (const :tag "Claude" (:type acp :command ("claude-agent-acp")))
                        (const :tag "Pi" (:type acp :command ("pi-acp")))
                        (const :tag "Codex" (:type acp :command ("codex-acp")))
                        (const :tag "Gemini"
                               (:type acp :command ("gemini" "--experimental-acp")))
                        (const :tag "OpenCode" (:type acp :command ("opencode" "acp")))
                        (const :tag "T3" (:type t3))
                        (plist :tag "Custom provider"))))

(defcustom egent-current-provider nil
  "Name of the provider to use, or a list of names, or nil for all.
The names are keys of `egent-providers'.  Commands that work with one
provider, such as `egent', use the first one; commands that work with
several, such as `egent-list-sessions', use all of them.  This can be
set as a file or directory local variable.  Buffers created by Egent
inherit the value of the buffer they are created from."
  :type '(choice (const :tag "All providers" nil)
                 (symbol :tag "Provider")
                 (repeat :tag "Providers" symbol))
  :local t
  :safe (lambda (value)
          (or (symbolp value)
              (and (proper-list-p value) (all #'symbolp value)))))

(defcustom egent-buffer-name "*%p: %d*"
  "Name of session buffers.
This is a string passed to `format-spec', where %p stands for the
provider name, %d for the base name of the session directory and %t
for the session title, or \"(untitled)\" if there is none.  It can
also be a function, called with the `format-spec' alist as its only
argument, that returns the name.  Session buffers are renamed when
their title changes."
  :type '(choice string function))

(defcustom egent-prompt-format (propertize "%p> " 'face 'comint-highlight-prompt)
  "Prompt of session buffers.
This is a string or function, as in `egent-buffer-name'.  The faces of
the text are kept.  The prompt is updated when the title changes."
  :type '(choice string function))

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

(defcustom egent-markdown-renderer nil
  "How to render the Markdown text of agent messages.
If set to a major mode symbol like `gfm-view-mode', or the
`markdown-ts-view-mode' of Emacs, use that mode to render messages.
If t, show the text as is.  If nil, use `gfm-view-mode' if available,
else show the text as is."
  :type '(choice (const :tag "Plain text" t)
                 (const :tag "Auto-detect" nil)
                 (function :tag "Renderer")))

(defface egent-activity '((t :inherit shadow))
  "Face for tool calls, plans and other activity in session buffers.")

(defface egent-thought '((t :inherit (shadow italic)))
  "Face for agent thoughts.")

(defface egent-notice '((t :inherit (shadow italic)))
  "Face for notices about the session.")

(defface egent-error '((t :inherit error))
  "Face for errors.")

(defface egent-permission '((t :inherit warning))
  "Face for permission requests.")

(defface egent-status-completed '((t :inherit success))
  "Face for the status of completed tool calls.")

(defface egent-status-failed '((t :inherit error))
  "Face for the status of failed tool calls.")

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
  '((symbol "✓" :face egent-status-completed)
    (text "[done]" :face egent-status-completed))
  "Icon of a completed tool call in session buffers."
  :version "0.1")

(define-icon egent-status-failed nil
  '((symbol "✗" :face egent-status-failed)
    (text "[failed]" :face egent-status-failed))
  "Icon of a failed tool call in session buffers."
  :version "0.1")

(define-icon egent-status-running nil
  '((symbol "⏳" :face egent-activity)
    (text "[pending]" :face egent-activity))
  "Icon of a pending or running tool call in session buffers."
  :version "0.1")

(define-error 'egent-error "Egent error")

(defun -error-message (err)
  "Return the message of the error ERR.
Errors of type `egent-error' carry just a message."
  (if (and (eq (car-safe err) 'egent-error) (stringp (cadr err)))
      (cadr err)
    (error-message-string err)))

(defvar egent-log-buffer nil
  "Name of a buffer where backends log their traffic, or nil for no logging.")

(defun -log (format-string &rest args)
  "Log a message to `egent-log-buffer', if non-nil.
The message is formed by calling `format' with FORMAT-STRING and ARGS."
  (when egent-log-buffer
    (with-current-buffer (get-buffer-create egent-log-buffer)
      (save-excursion
        (goto-char (point-max))
        (insert (format-time-string "[%T] ")
                (apply #'format format-string args)
                ?\n)))))

;;; Sessions

(cl-defstruct (egent-session
               (:constructor nil)
               (:copier nil)
               (:conc-name -session-))
  "Base structure of sessions, to be included by backends."
  (provider nil :documentation "Name of the provider, a key of `egent-providers'.")
  (config nil :documentation "The provider's plist from `egent-providers'.")
  (id nil :documentation "\
The backend's id of the session, such as an ACP session id.  If it is
non-nil when the session starts, the stored session with that id is
resumed instead of creating a new one.")
  (buffer nil :documentation "The session buffer.")
  (directory nil :documentation "Working directory of the session.")
  (status 'starting :documentation "\
One of `starting', `ready', `busy' (during a prompt turn) or `dead'.")
  (title nil :documentation "Title of the session, as given by the agent.")
  (updated nil :documentation "Time of the last activity, a Lisp time.")
  (modes nil :documentation "\
Available modes, a list of (ID NAME DESCRIPTION).")
  (mode nil :documentation "Id of the current mode.")
  (options nil :documentation "\
Config options, a list of plists with keys :id, :name, :category,
:type, :value and :choices.  The latter is a list of (VALUE . NAME).")
  (commands nil :documentation "\
Available slash commands, a list of (NAME . DESCRIPTION).")
  (usage nil :documentation "\
Context usage, a plist with keys :used, :size and :cost.  The cost is
a cons (AMOUNT . CURRENCY).")
  (turn nil :documentation "Futur of the current prompt turn, if any.")
  (queue nil :documentation "Prompts waiting for the current turn to end."))

(defvar-local -session nil
  "The session shown in the current buffer.")

(defmacro -with-session (session &rest body)
  "Run BODY in the buffer of SESSION, if it is still live."
  (declare (indent 1) (debug t))
  (let ((buf (gensym "buffer")))
    `(let ((,buf (-session-buffer ,session)))
       (when (buffer-live-p ,buf)
         (with-current-buffer ,buf ,@body)))))

(defun -futur-call (function &rest args)
  "Call FUNCTION with ARGS and return the futur it returns.
If FUNCTION signals an error, return a failed futur instead."
  (condition-case err
      (apply function args)
    (error (futur-failed err))))

(defun -run (session futur what &optional on-error)
  "Report failures of FUTUR in the buffer of SESSION.
WHAT describes the operation, for the error message.  If ON-ERROR is
non-nil, call it with the error after reporting it.  Return nil."
  (ignore
   (futur-bind futur
               #'ignore
               (lambda (err)
                 (-with-session session
                   (-notice session
                            (format "%s failed: %s" what
                                    (-error-message err))
                            'egent-error)
                   (when on-error (funcall on-error err)))
                 nil))))

;;; Backend protocol

(cl-defgeneric -make-session (backend &rest args)
  "Return a new session object for BACKEND, a symbol.
ARGS are keyword arguments to initialize the slots of `egent-session'.
Backends should autoload their method and require their own file in it,
so that starting a session loads the backend.")

(cl-defgeneric -start (session)
  "Start SESSION, that is, launch the agent and create a session.
If the id of SESSION is non-nil, resume the stored session with that
id, showing its history.  Return a futur that completes when the
session is ready for prompts.")

(cl-defgeneric -list-sessions (backend provider directory)
  "List the stored sessions of PROVIDER, whose backend is BACKEND.
PROVIDER is a key of `egent-providers'.  If DIRECTORY is non-nil, list
only the sessions in that directory or, if the backend has a notion of
projects, the project containing it.  Return a futur of a list of
plists with keys :id, :title, :directory and :updated (an ISO 8601
time string), where only :id is mandatory."
  (ignore backend provider directory)
  (futur-done nil))

(cl-defgeneric -prompt (session text)
  "Send the prompt TEXT, a string, to SESSION, starting a prompt turn.
Return a futur that completes when the turn ends, with the stop reason
as value, a string such as \"end_turn\" or \"cancelled\".")

(cl-defgeneric -cancel (session)
  "Ask the agent of SESSION to cancel the current prompt turn.
The futur returned by `egent--prompt' should then complete with
the stop reason \"cancelled\".")

(cl-defgeneric -set-mode (session mode-id)
  "Switch SESSION to the mode with MODE-ID.
Return a futur that completes when the mode is set.")

(cl-defgeneric -set-option (session option-id value)
  "Set the config option of SESSION with OPTION-ID to VALUE.
Return a futur that completes when the option is set.")

(cl-defgeneric -shutdown (session)
  "Terminate SESSION and release its resources."
  (ignore session))

(cl-defgeneric -live-p (session)
  "Return non-nil if SESSION can still take prompts."
  (not (eq (-session-status session) 'dead)))

;;; Blocks

;; The session buffer is a sequence of blocks, each displaying an agent
;; message, a thought, a tool call, etc.  Blocks are separated by blank
;; lines and inserted at the output marker, which is right before the
;; prompt.  This way the prompt stays available at all times, also
;; during a prompt turn.

(cl-defstruct (-block
               (:constructor -block-make)
               (:copier nil))
  "A part of the session buffer displaying one item."
  type        ; One of `message', `thought', `user', `tool', `plan',
              ; `permission' or `notice'.
  id          ; Key in `egent--blocks', or nil.
  data        ; Plist of type-specific contents.
  start end   ; Markers delimiting the block, without separator.
  hidden      ; Non-nil if the details are collapsed.
  streaming)  ; Non-nil while text is being appended.

(defvar-local -output nil
  "Marker where new blocks are inserted, right before the prompt.")

(defvar-local -prompt ""
  "The current prompt, the expansion of `egent-prompt-format'.")

(defvar-local -blocks nil
  "Hash table of blocks that can be updated, by id.")

(defvar-local -last-block nil
  "The block inserted most recently.")

(defvar-local -latest-activity nil
  "The latest thought or tool call block, if its details are shown.
It is collapsed when the next one or a message comes, if
`egent-collapse-activity' is `butlast'.")

(defvar-local -permissions nil
  "Blocks of the permission requests waiting for an answer, oldest first.")

(defvar-local -permission-count 0
  "Number of permission requests made in the session, to make block ids.")

(defvar-keymap -header-map
  :doc "Keymap active on the header of collapsible blocks."
  "TAB" #'egent-toggle-block
  "RET" #'egent-toggle-block)

(defun -freeze-faces (start end)
  "Turn the `face' properties between START and END into `font-lock-face'.
Font lock removes `face' when it refontifies the session buffer, but
leaves `font-lock-face' alone.  This lets blocks be rendered with plain
`face' properties."
  (let ((from start))
    (while (< from end)
      (let ((to (next-single-property-change from 'face nil end)))
        (when-let* ((face (get-text-property from 'face)))
          (put-text-property from to 'font-lock-face face))
        (setq from to)))
    (remove-text-properties start end '(face nil))))

(defun -header (block label &optional face)
  "Return the first line of a collapsible BLOCK, showing LABEL.
LABEL gets FACE, or `egent-activity' by default."
  (concat
   (propertize (buttonize (icon-string (if (-block-hidden block)
                                           'egent-closed
                                         'egent-open))
                          #'-toggle-block block)
               'face 'egent-activity)
   " "
   (propertize label
               'face (or face 'egent-activity)
               'keymap -header-map)))

(defun -body-properties (block)
  "Return the text properties of the details of BLOCK."
  `(line-prefix "    " wrap-prefix "    "
    ,@(when (-block-hidden block) '(invisible egent-hidden))))

(defun -body (block text &optional face)
  "Return the details of BLOCK, TEXT, to follow its header.
If FACE is non-nil, apply it to TEXT."
  (if (string-empty-p text)
      ""
    (let ((string (concat "\n" text)))
      (when face
        (setq string (propertize string 'face face)))
      (add-text-properties 0 (length string) (-body-properties block) string)
      string)))

(defun -status-string (status)
  "Return a short indicator for the tool call STATUS.
The trailing zero-width space gives the ellipsis of a collapsed block,
which takes the face of the preceding character, the face
`egent-activity'."
  (if-let* ((icon (pcase status
                    ("completed" 'egent-status-completed)
                    ("failed" 'egent-status-failed)
                    ((or "pending" "in_progress") 'egent-status-running))))
      (concat " " (icon-string icon)
              (propertize "\N{ZERO WIDTH SPACE}" 'face 'egent-activity))
    ""))

(defun -render (block)
  "Return the string displaying BLOCK."
  (let ((data (-block-data block)))
    (pcase (-block-type block)
      ('message
       (if (-block-streaming block)
           (plist-get data :text)
         (or (plist-get data :rendered)
             (let ((rendered (-render-markdown
                              (string-trim (plist-get data :text)))))
               (setf (plist-get (-block-data block) :rendered) rendered)
               rendered))))
      ('thought
       (concat (-header block "Thinking")
               (-body block (plist-get data :text) 'egent-thought)))
      ('user
       (concat (propertize -prompt 'egent-prompt t)
               (propertize (string-trim-right (plist-get data :text))
                           'face 'comint-highlight-input)))
      ('tool
       (let ((title (plist-get data :title)))
         (concat (-header block
                          (if (or (null title) (string-empty-p title))
                              (or (plist-get data :kind) "Tool call")
                            title))
                 (-status-string (plist-get data :status))
                 (-body block (or (plist-get data :body) "")))))
      ('plan
       (concat
        (-header block "Plan")
        (-body block
               (mapconcat
                (lambda (entry)
                  (concat (pcase (plist-get entry :status)
                            ("completed" "[x] ")
                            ("in_progress" "[-] ")
                            (_ "[ ] "))
                          (plist-get entry :content)))
                (plist-get data :entries)
                "\n")
               'egent-activity)))
      ('permission
       (concat
        (propertize (concat "Permission requested: " (plist-get data :title))
                    'face 'egent-permission)
        "\n"
        (if-let* ((choice (plist-get data :choice)))
            (propertize (concat "    → " choice) 'face 'egent-activity)
          (concat
           "    "
           (mapconcat (lambda (option)
                        (buttonize (concat "[" (plist-get option :name) "]")
                                   #'-permission-button
                                   (cons block (plist-get option :id))
                                   (format "Answer “%s”" (plist-get option :name))))
                      (plist-get data :options)
                      " ")
           (propertize (substitute-command-keys
                        "  (or \\<egent-mode-map>\\[egent-answer])")
                       'face 'egent-activity)))))
      ('notice
       (propertize (plist-get data :text)
                   'face (or (plist-get data :face) 'egent-notice))))))

(defun -propertize-block (block string)
  "Add the text properties common to all of BLOCK to STRING and return it."
  (add-text-properties 0 (length string)
                       `(field output egent-block ,block)
                       string)
  string)

(defun -finalize-last-block ()
  "Mark the last block as complete, rendering it again if needed."
  (when-let* ((block -last-block)
              ((-block-streaming block)))
    (setf (-block-streaming block) nil)
    (when (memq (-block-type block) '(message user))
      (-redisplay-block block))))

(defun -insert-block (type data &optional id hidden streaming)
  "Insert a new block of TYPE with DATA before the prompt and return it.
ID, HIDDEN and STREAMING are the initial values of these slots."
  (-finalize-last-block)
  (when (and -latest-activity (memq type '(thought tool message)))
    (when (eq egent-collapse-activity 'butlast)
      (-set-block-hidden -latest-activity t))
    (setq -latest-activity nil))
  (let ((block (-block-make :type type :id id :data data
                            :hidden hidden :streaming streaming))
        (inhibit-read-only t))
    (save-excursion
      (goto-char -output)
      (let ((start (point)))
        (insert (-propertize-block block (-render block)))
        (-freeze-faces start (point))
        (setf (-block-start block) (copy-marker start)
              (-block-end block) (point-marker))
        (insert (propertize "\n\n" 'field 'output))))
    (when id (puthash id block -blocks))
    (when (and (memq type '(thought tool)) (not hidden))
      (setq -latest-activity block))
    (setq -last-block block)))

(defun -redisplay-block (block)
  "Render BLOCK again, replacing its old contents."
  (let ((inhibit-read-only t)
        (string (-propertize-block block (-render block)))
        (start (-block-start block))
        (end (-block-end block)))
    (save-excursion
      (goto-char start)
      (delete-region start end)
      (insert string)
      (-freeze-faces start (point))
      (set-marker end (point)))))

(defun -append-to-block (block string)
  "Insert STRING at the end of BLOCK."
  (let ((inhibit-read-only t)
        (end (-block-end block)))
    (save-excursion
      (goto-char end)
      (insert (-propertize-block block string))
      (-freeze-faces end (point))
      (set-marker end (point)))))

(defun -set-block-hidden (block hidden)
  "Collapse BLOCK if HIDDEN, else expand it."
  (unless (eq (not hidden) (not (-block-hidden block)))
    (setf (-block-hidden block) hidden)
    (-redisplay-block block)))

(defun -toggle-block (block)
  "Collapse BLOCK if it is expanded, and vice versa."
  (-set-block-hidden block (not (-block-hidden block))))

(defun egent-toggle-block ()
  "Collapse or expand the block at point."
  (interactive nil egent-mode)
  (let ((block (get-text-property (point) 'egent-block)))
    (unless (and block (memq (-block-type block) '(thought tool plan)))
      (user-error "Nothing to toggle here"))
    (-toggle-block block)))

;;; Markdown

(declare-function markdown-table-at-point-p "markdown-mode")
(declare-function markdown-table-align "markdown-mode")
(declare-function markdown-table-end "markdown-mode")

(defun -align-tables ()
  "Align all Markdown tables in the current buffer, if `markdown-mode' is on."
  (when (and (derived-mode-p 'markdown-mode)
             (fboundp 'markdown-table-align))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (if (markdown-table-at-point-p)
              (let ((start (line-beginning-position)))
                (markdown-table-align)
                (goto-char (markdown-table-end))
                ;; Make sure to progress.
                (when (<= (point) start)
                  (goto-char start)
                  (forward-line 1)))
            (forward-line 1)))))))

(defun -map-property-runs (prop function)
  "Call FUNCTION on each run of text with a non-nil PROP in the buffer.
FUNCTION receives the start, end and value of the run."
  (let ((from (point-min)))
    (while (< from (point-max))
      (let ((to (next-single-property-change from prop nil (point-max)))
            (value (get-text-property from prop)))
        (when value (funcall function from to value))
        (setq from to)))))

(defun -render-markdown (text)
  "Return TEXT, Markdown, as a string with text properties, like Eglot does.
Insert TEXT in a temporary buffer, put it in the mode chosen by
`egent-markdown-renderer' and extract the fontified result.  Return
TEXT unchanged if there is no renderer or it fails."
  (let ((render (cond ((eq t egent-markdown-renderer) nil)
                      (egent-markdown-renderer)
                      ((fboundp 'gfm-view-mode) #'gfm-view-mode))))
    (if (not render)
        text
      (condition-case nil
          (with-temp-buffer
            (setq-local markdown-fontify-code-blocks-natively t)
            ;; A blank first line keeps a renderer from taking the start
            ;; of TEXT for metadata, as `markdown-mode' does.  Trimmed below.
            (insert "\n" text)
            (let ((inhibit-message t) (message-log-max nil))
              (ignore-errors (delay-mode-hooks (funcall render)))
              (ignore-errors (-align-tables))
              (font-lock-ensure))
            (let ((inhibit-read-only t))
              ;; Renderers hide markup with `invisible' values that mean
              ;; something only in their own buffer.  Make them mean
              ;; something in the session buffer.
              (-map-property-runs 'invisible
                                  (lambda (from to _)
                                    (put-text-property from to 'invisible t))))
            (string-trim (buffer-string)))
        (error text)))))

;;; Frontend protocol

;; Backends call these functions to report what happens in a session.
;; They can be called from any buffer.

(defun -refresh (session)
  "Update the mode line and header line of SESSION's buffer.
Also update the session lists."
  (-with-session session (force-mode-line-update))
  (-refresh-session-lists))

(defun -notice (session text &optional face)
  "Show TEXT as a notice in SESSION's buffer, with FACE if non-nil."
  (-with-session session
    (-insert-block 'notice (list :text text :face face))
    nil))

(defun -insert-chunk (session type text)
  "Show TEXT, a chunk of a streamed message, in SESSION's buffer.
TYPE is `message' for agent messages, `thought' for agent thoughts or
`user' for user messages (which the agent sends when replaying a
session).  Consecutive chunks of the same type are joined."
  (-with-session session
    (let ((block -last-block))
      (unless (and block
                   (eq (-block-type block) type)
                   (-block-streaming block))
        (setq block (-insert-block type (list :text "") nil
                                   (and (eq type 'thought)
                                        (eq egent-collapse-activity t))
                                   t)))
      (let ((old (plist-get (-block-data block) :text)))
        (setf (plist-get (-block-data block) :text) (concat old text))
        (-append-to-block
         block
         (if (eq type 'thought)
             (let ((string (propertize (if (string-empty-p old)
                                           (concat "\n" text)
                                         text)
                                       'face 'egent-thought)))
               (add-text-properties 0 (length string)
                                    (-body-properties block) string)
               string)
           text))))
    nil))

(defun -update-message (session id type text &optional final)
  "Show or replace the message with ID in SESSION's buffer.
This is for backends that report the whole text of messages as it
grows, rather than chunks.  TYPE is as in `egent--insert-chunk' and
TEXT the text so far.  FINAL non-nil means the message is complete."
  (-with-session session
    (let ((block (gethash (cons type id) -blocks)))
      (if (not block)
          (-insert-block type (list :text text) (cons type id)
                         (and (eq type 'thought)
                              (eq egent-collapse-activity t))
                         (not final))
        (let ((data (-block-data block)))
          (unless (and (equal text (plist-get data :text))
                       (eq (not final) (-block-streaming block)))
            (setf (-block-data block) (list :text text)
                  (-block-streaming block) (not final))
            (-redisplay-block block)))))
    nil))

(defun -plist-merge (plist updates)
  "Return PLIST with the non-nil properties of UPDATES set."
  (while updates
    (when (cadr updates)
      (setq plist (plist-put plist (car updates) (cadr updates))))
    (setq updates (cddr updates)))
  plist)

(defun -revert-file-buffers (files)
  "Revert the unmodified buffers visiting FILES that changed on disk."
  (dolist (file files)
    (when-let* ((buffer (find-buffer-visiting file)))
      (with-current-buffer buffer
        (unless (or (buffer-modified-p)
                    (verify-visited-file-modtime buffer))
          (revert-buffer t t t))))))

(defun -update-tool-call (session id &rest props)
  "Show or update the tool call with ID in SESSION's buffer.
PROPS is a plist with keys :title, :kind, :status (a string as in ACP:
\"pending\", \"in_progress\", \"completed\" or \"failed\"), :body,
a string with the details to display, and :files, a list of the files
the tool call affects.  Only the non-nil properties change.  When the
tool call completes, unmodified buffers visiting its files are
reverted."
  (-with-session session
    (let* ((block (gethash (cons 'tool id) -blocks))
           (old-status (and block (plist-get (-block-data block) :status))))
      (if block
          (progn
            (setf (-block-data block) (-plist-merge (-block-data block) props))
            (-redisplay-block block))
        (setq block (-insert-block 'tool (-plist-merge nil props) (cons 'tool id)
                                   (eq egent-collapse-activity t))))
      (let ((data (-block-data block)))
        (when (and (equal (plist-get data :status) "completed")
                   (not (equal old-status "completed")))
          (-revert-file-buffers (plist-get data :files)))))
    nil))

(defun -update-plan (session entries)
  "Show the plan of SESSION, which now consists of ENTRIES.
Each entry is a plist with keys :content and :status, as in ACP."
  (-with-session session
    (if-let* ((block (gethash 'plan -blocks)))
        (progn
          (setf (plist-get (-block-data block) :entries) entries)
          (-redisplay-block block))
      (-insert-block 'plan (list :entries entries) 'plan))
    nil))

(defun -request-permission (session title options &optional tool-call-id)
  "Ask the user's permission for an action of the agent of SESSION.
TITLE describes the action.  OPTIONS is a list of plists with keys
:id, :name and :kind, the possible answers.  TOOL-CALL-ID is the id
of the tool call the request is about, if any.  Return a futur that
completes with the id of the chosen option, or nil if the request
was cancelled."
  (futur-new
   (lambda (futur)
     (-with-session session
       (when-let* ((tool (and tool-call-id
                              (gethash (cons 'tool tool-call-id) -blocks))))
         (-set-block-hidden tool nil))
       (let ((block (-insert-block 'permission
                                   (list :title title :options options
                                         :futur futur)
                                   (cons 'permission (incf -permission-count)))))
         (setq -permissions (append -permissions (list block)))
         (force-mode-line-update)
         (unless (get-buffer-window (current-buffer) 'visible)
           (message "%s requests permission: %s (in buffer %s)"
                    (-session-provider session) title (buffer-name)))))
     nil)))

(defun -resolve-permission (block option-id)
  "Answer the permission request of BLOCK with OPTION-ID.
OPTION-ID nil means the request was cancelled."
  (let* ((data (-block-data block))
         (futur (plist-get data :futur)))
    (when (memq block -permissions)
      (setq -permissions (delq block -permissions))
      (setf (plist-get (-block-data block) :choice)
            (if option-id
                (plist-get (seq-find (lambda (o) (equal (plist-get o :id) option-id))
                                     (plist-get data :options))
                           :name)
              "Cancelled"))
      (-redisplay-block block)
      (force-mode-line-update)
      (futur-deliver-value futur option-id))))

(defun -permission-button (data)
  "Answer a permission request; DATA is (BLOCK . OPTION-ID)."
  (unless (memq (car data) -permissions)
    (user-error "This request was already answered"))
  (-resolve-permission (car data) (cdr data)))

(defun -cancel-permissions ()
  "Answer all pending permission requests as cancelled."
  (dolist (block -permissions)
    (-resolve-permission block nil)))

(defun -update-info (session &rest props)
  "Update the information about SESSION.
PROPS is a plist whose keys are among :title, :modes, :mode,
:options, :commands and :usage, with values as described in the
slots of `egent-session'.  Only the given properties change."
  (while props
    (let ((value (cadr props)))
      (pcase (car props)
        (:title (unless (equal value (-session-title session))
                  (setf (-session-title session) value)
                  (-update-names session)))
        (:modes (setf (-session-modes session) value))
        (:mode (setf (-session-mode session) value))
        (:options (setf (-session-options session) value))
        (:commands (setf (-session-commands session) value))
        (:usage (setf (-session-usage session) value))))
    (setq props (cddr props)))
  (-refresh session))

(defun -on-exit (session reason)
  "Report that the agent of SESSION terminated, for the given REASON."
  (unless (eq (-session-status session) 'dead)
    (setf (-session-status session) 'dead)
    (-with-session session
      (-cancel-permissions)
      (-notice session (format "Agent terminated: %s" (string-trim reason))
               'egent-error))
    (-refresh session)))

;;; Prompt turns

(defun -start-session (session)
  "Start SESSION and send the prompts queued in the meantime."
  (setf (-session-status session) 'starting)
  (-refresh session)
  (let ((resuming (-session-id session)))
    (-run session
          (futur-bind (-futur-call #'-start session)
                      (lambda (_)
                        (unless (eq (-session-status session) 'dead)
                          (setf (-session-status session) 'ready)
                          (-notice session (if resuming
                                               "Session resumed."
                                             "Session started."))
                          (-refresh session)
                          (-next-prompt session))
                        nil))
          "Starting the session"
          (lambda (_)
            (setf (-session-status session) 'dead)
            (-shutdown session)
            (-refresh session)))))

(defun -submit (session text)
  "Send the prompt TEXT to SESSION, or queue it if the agent is busy."
  (unless (-live-p session)
    (user-error "The session has terminated"))
  (setf (-session-queue session)
        (append (-session-queue session) (list text)))
  (-next-prompt session))

(defun -next-prompt (session)
  "Start a prompt turn of SESSION with a queued prompt, if possible."
  (when (and (eq (-session-status session) 'ready)
             (-session-queue session))
    (let ((text (pop (-session-queue session))))
      (setf (-session-status session) 'busy
            (-session-updated session) (current-time))
      (-refresh session)
      (let ((turn (-futur-call #'-prompt session text)))
        (setf (-session-turn session) turn)
        (-run session
              (futur-bind turn
                          (lambda (reason)
                            (-end-turn session turn reason)
                            nil)
                          (lambda (err)
                            (-end-turn session turn nil err)
                            nil))
              "Ending the prompt turn")))))

(defun -end-turn (session turn reason &optional err)
  "Clean up after the prompt TURN of SESSION ended.
REASON is the stop reason, or nil if the turn failed with ERR."
  (when (eq turn (-session-turn session))
    (setf (-session-turn session) nil
          (-session-updated session) (current-time))
    (when (eq (-session-status session) 'busy)
      (setf (-session-status session) 'ready))
    (unwind-protect
        (-with-session session
          (-finalize-last-block)
          (-cancel-permissions)
          (remhash 'plan -blocks)
          (cond
           (err (-notice session (format "Prompt turn failed: %s"
                                         (-error-message err))
                         'egent-error))
           ((equal reason "end_turn"))
           ((equal reason "cancelled") (-notice session "Cancelled."))
           (t (-notice session
                       (format "Prompt turn ended: %s"
                               (string-replace "_" " " (format "%s" reason)))
                       'egent-error))))
      (-refresh session)
      (-next-prompt session))))

;;; Files

;; Agents may ask to read and write files through the client, so that
;; they see what is in Emacs buffers rather than on disk.

(defun -read-text-file (file &optional line limit)
  "Return the contents of FILE, as shown in Emacs if it is visited.
If LINE is non-nil, start at that line (counting from 1).  If LIMIT is
non-nil, return at most that many lines."
  (with-temp-buffer
    (if-let* ((buffer (find-buffer-visiting file)))
        (insert (with-current-buffer buffer
                  (save-restriction
                    (widen)
                    (buffer-substring-no-properties (point-min) (point-max)))))
      (insert-file-contents file))
    (when (and line (> line 1))
      (goto-char (point-min))
      (forward-line (1- line))
      (delete-region (point-min) (point)))
    (when limit
      (goto-char (point-min))
      (forward-line limit)
      (delete-region (point) (point-max)))
    (buffer-string)))

(defun -write-text-file (file content)
  "Write CONTENT to FILE and update any buffer visiting it.
Signal an error if the visiting buffer has unsaved changes."
  (let ((buffer (find-buffer-visiting file)))
    (when (and buffer (buffer-modified-p buffer))
      (signal 'egent-error
              (list (format "%s has unsaved changes in Emacs" file))))
    (make-directory (file-name-directory (expand-file-name file)) t)
    (let ((coding-system-for-write 'utf-8))
      (write-region content nil file nil 'silent))
    (when buffer
      (with-current-buffer buffer
        (revert-buffer t t t)))))

;;; Major mode

(defun -prompt-string ()
  "Return the prompt, with the properties of a comint prompt."
  (propertize -prompt
              'egent-prompt t
              'field 'output
              'read-only t
              'rear-nonsticky t
              'front-sticky '(read-only)))

(defun -update-prompt ()
  "Compute the prompt of the current buffer and replace the current one."
  (setq -prompt (-expand egent-prompt-format (-format-spec -session)))
  (setq-local comint-prompt-regexp (concat "^" (regexp-quote -prompt))
              paragraph-start comint-prompt-regexp)
  (when-let* ((proc (get-buffer-process (current-buffer)))
              (start (marker-position -output)))
    (let ((inhibit-read-only t))
      (save-excursion
        (delete-region start (process-mark proc))
        (goto-char start)
        (insert (-prompt-string))
        (-freeze-faces start (point))
        (set-marker -output start)
        (set-marker (process-mark proc) (point))))))

(defun -insert-prompt ()
  "Insert a new prompt at the end of the buffer.
Text before it becomes part of the history; new blocks are inserted
right before the prompt."
  (let ((inhibit-read-only t)
        (proc (get-buffer-process (current-buffer))))
    (save-excursion
      (goto-char (point-max))
      (let ((start (point)))
        (insert (-prompt-string))
        (-freeze-faces start (point))
        (set-marker -output start)
        (set-marker (process-mark proc) (point))))))

(defun -send-input (_proc input)
  "Send INPUT, typed at the prompt, to the current session.
This is the `comint-input-sender' of `egent-mode'."
  (let ((inhibit-read-only t))
    ;; Comint has inserted a newline after the input; make that a
    ;; blank line before the new prompt.
    (save-excursion
      (goto-char (point-max))
      (insert (propertize "\n" 'field 'output))))
  (-insert-prompt)
  (goto-char (point-max))
  (unless (string-blank-p input)
    (-submit -session (string-trim-right input))))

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

(defun -complete-command ()
  "Complete the name of a slash command of the agent at the prompt.
This is a member of `completion-at-point-functions'."
  (when-let* ((session -session)
              (commands (-session-commands session))
              (pmark (process-mark (get-buffer-process (current-buffer))))
              ((eq (char-after pmark) ?/))
              (end (save-excursion
                     (goto-char pmark)
                     (skip-chars-forward "^ \t\n")
                     (point)))
              ((<= (1+ pmark) (point) end)))
    (list (1+ pmark) end (mapcar #'car commands)
          :annotation-function
          (lambda (name)
            (when-let* ((description (cdr (assoc name commands))))
              (concat "  " description)))
          :exclusive 'no)))

(defun -mode-line-process ()
  "Return the status shown in the mode line of a session buffer."
  (when -session
    (let ((queued (length (-session-queue -session))))
      (concat
       (pcase (-session-status -session)
         ('starting ":Starting")
         ('busy (if -permissions ":Permission" ":Working"))
         ('dead ":Terminated"))
       (when (plusp queued) (format "[%s queued]" queued))))))

(defun -option (session category)
  "Return the config option of SESSION in CATEGORY, a string, if any."
  (seq-find (lambda (o) (equal (plist-get o :category) category))
            (-session-options session)))

(defun -option-value-name (option)
  "Return the display name of the current value of OPTION."
  (let ((value (plist-get option :value)))
    (or (cdr (assoc value (plist-get option :choices)))
        (format "%s" value))))

(defun -format-tokens (n)
  "Format the token count N briefly."
  (cond ((>= n 1000000) (format "%sM" (/ (round n 100000) 10.0)))
        ((>= n 1000) (format "%sk" (round n 1000)))
        (t (format "%s" n))))

(defun -header-line ()
  "Return the header line of a session buffer."
  (when-let* ((session -session))
    (let* ((mode (-session-mode session))
           (model (-option session "model"))
           (usage (-session-usage session))
           (used (plist-get usage :used))
           (size (plist-get usage :size))
           (cost (plist-get usage :cost)))
      (string-join
       (delq nil
             (list
              (propertize (symbol-name (-session-provider session)) 'face 'bold)
              (-session-title session)
              (when mode
                (concat "mode: " (or (cadr (assoc mode (-session-modes session)))
                                     mode)))
              (when model (concat "model: " (-option-value-name model)))
              (when (and used size)
                (format "context: %s/%s" (-format-tokens used) (-format-tokens size)))
              (when cost
                (format "cost: %.2f %s" (car cost) (cdr cost)))))
       " · "))))

(defvar-keymap egent-mode-map
  :doc "Keymap for `egent-mode'."
  "S-<return>" #'newline
  "C-c C-c" #'egent-cancel
  "C-c C-a" #'egent-answer
  "C-c C-s" #'egent-set-option
  "C-c C-k" #'egent-quit)

(define-derived-mode egent-mode comint-mode "Egent"
  "Major mode for conversing with a coding agent.
Type a prompt after the prompt string and press \\<egent-mode-map>\\[comint-send-input] to send it.
Prompts sent while the agent is working are queued.
\\{egent-mode-map}"
  :interactive nil
  (setq-local comint-use-prompt-regexp nil
              comint-prompt-read-only t
              comint-process-echoes nil
              comint-input-sender #'-send-input
              comint-get-old-input #'-old-input
              comint-input-ring-size 200
              comint-input-ignoredups t
              mode-line-process '(:eval (-mode-line-process))
              header-line-format '(:eval (-header-line)))
  (setq -output (point-min-marker)
        -blocks (make-hash-table :test #'equal)
        -last-block nil
        -permissions nil)
  (set-marker-insertion-type -output t)
  (add-to-invisibility-spec '(egent-hidden . t))
  (add-hook 'kill-buffer-hook #'-kill-buffer-hook nil t)
  (add-hook 'completion-at-point-functions #'-complete-command nil t)
  (visual-line-mode 1)
  ;; As in ielm, a process provides the process mark and the
  ;; machinery behind `comint-send-input'.  The actual communication
  ;; happens elsewhere.
  (unless (get-buffer-process (current-buffer))
    (make-pipe-process :name "egent" :buffer (current-buffer)
                       :noquery t :filter #'ignore))
  ;; This inserts the prompt.
  (-update-prompt)
  (goto-char (point-max)))

(defun -kill-buffer-hook ()
  "Terminate the session of the buffer being killed."
  (when -session
    (-cancel-permissions)
    (setf (-session-status -session) 'dead)
    (-shutdown -session)
    (run-at-time 0 nil #'-refresh-session-lists)))

;;; Commands

(defun -provider-available-p (provider)
  "Return non-nil if the program of PROVIDER exists.
PROVIDER is an element of `egent-providers'."
  (let ((command (plist-get (cdr provider) :command)))
    (or (not command) (executable-find (car command)))))

(defun -providers ()
  "Return the providers of the current context.
These are the elements of `egent-providers' named by
`egent-current-provider', or all of them if it names none."
  (or (delq nil (mapcar (lambda (name) (assq name egent-providers))
                        (ensure-list egent-current-provider)))
      egent-providers
      (user-error "No providers; see `egent-providers'")))

(defun -provider (&optional select)
  "Return the name of the provider of the current context.
This is the first of `egent--providers'.  If SELECT is non-nil, ask for
one of all `egent-providers' instead."
  (if (not select)
      (car (car (-providers)))
    (let ((default (symbol-name (car (car (-providers))))))
      (intern (completing-read (format-prompt "Provider" default)
                               (mapcar (lambda (provider)
                                         (symbol-name (car provider)))
                                       egent-providers)
                               nil t nil nil default)))))

(defun -project-directory ()
  "Return the current project's root, or `default-directory'."
  (if-let* ((project (project-current)))
      (project-root project)
    default-directory))

(defun -session-buffers (&optional providers directory)
  "Return the live session buffers, most recently used first.
If PROVIDERS, a list of provider names, or DIRECTORY are non-nil, return
only those of these providers or whose directory contains DIRECTORY."
  (seq-filter
   (lambda (buffer)
     (when-let* ((session (buffer-local-value '-session buffer)))
       (and (-live-p session)
            (or (not providers) (memq (-session-provider session) providers))
            (or (not directory)
                (file-in-directory-p directory (-session-directory session))))))
   (buffer-list)))

;;;###autoload
(defun egent (provider directory &optional new)
  "Show a session with PROVIDER working in DIRECTORY, starting one if needed.
Interactively, use the provider given by `egent-current-provider' and
the current project's root as DIRECTORY.  With a prefix argument, ask
for the provider.  With two prefix arguments, or if NEW is non-nil,
always start a new session; interactively, also ask for the directory."
  (interactive
   (let ((new (>= (prefix-numeric-value current-prefix-arg) 16)))
     (list (-provider current-prefix-arg)
           (if new
               (read-directory-name "Directory: " (-project-directory) nil t)
             (-project-directory))
           new)))
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         (existing (and (not new)
                        (seq-find (lambda (buffer)
                                    (equal (-session-directory
                                            (buffer-local-value '-session buffer))
                                           directory))
                                  (-session-buffers (list provider) directory)))))
    (pop-to-buffer (or existing (-new-session provider directory)))))

(defun -new-session (provider directory &optional id title)
  "Start a session with PROVIDER in DIRECTORY and return its buffer.
If ID is non-nil, resume the stored session with that id; TITLE is its
title, if known.  The new buffer inherits `egent-current-provider'."
  (let* ((config (or (cdr (assq provider egent-providers))
                     (error "Unknown provider: %s" provider)))
         (backend (or (plist-get config :type)
                      (error "Provider %s has no :type" provider)))
         (current egent-current-provider)
         (buffer (generate-new-buffer
                  (-expand egent-buffer-name
                           (-format-spec nil provider directory title)))))
    (with-current-buffer buffer
      (setq default-directory directory)
      (egent-mode)
      (setq egent-current-provider current)
      (setq -session (-make-session backend
                                    :provider provider
                                    :config config
                                    :buffer buffer
                                    :directory directory))
      (setf (-session-id -session) id
            (-session-title -session) title
            (-session-updated -session) (current-time))
      (-update-prompt)
      (-notice -session (format "%s %s in %s…"
                                (if id "Resuming" "Starting")
                                provider (abbreviate-file-name directory)))
      (-start-session -session))
    buffer))

(defun -format-spec (session &optional provider directory title)
  "Return the `format-spec' alist of SESSION, for buffer names and prompts.
If SESSION is nil, use PROVIDER, DIRECTORY and TITLE instead."
  (when session
    (setq provider (-session-provider session)
          directory (-session-directory session)
          title (-session-title session)))
  `((?p . ,(if provider (symbol-name provider) ""))
    (?d . ,(if directory
               (file-name-nondirectory (directory-file-name directory))
             ""))
    (?t . ,(or title "(untitled)"))))

(defun -expand (template spec)
  "Expand TEMPLATE, a string for `format-spec' or a function, with SPEC."
  (if (functionp template)
      (funcall template spec)
    (format-spec template spec)))

(defun -update-names (session)
  "Update the buffer name and prompt of SESSION, after a title change."
  (let ((buffer (-session-buffer session)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((name (-expand egent-buffer-name (-format-spec session))))
          ;; Keep a name made unique from NAME, such as NAME<2>.
          (unless (string-match-p "\\`\\(?:<[0-9]+>\\)?\\'"
                                  (string-remove-prefix name (buffer-name)))
            (rename-buffer name t)))
        (-update-prompt)))))

(defun -current-session ()
  "Return the session of the current buffer, or signal an error."
  (or -session
      (when-let* ((buffer (car (-session-buffers (mapcar #'car (-providers))
                                                 default-directory))))
        (buffer-local-value '-session buffer))
      (user-error "No session here")))

(defun egent-cancel ()
  "Cancel the current prompt turn and discard queued prompts."
  (interactive nil egent-mode)
  (let ((session (-current-session)))
    (when-let* ((queue (-session-queue session)))
      (setf (-session-queue session) nil)
      (message "Discarded %s queued prompt%s" (length queue)
               (if (length= queue 1) "" "s")))
    (if (not (-session-turn session))
        (message "No prompt turn to cancel")
      (-with-session session (-cancel-permissions))
      (-cancel session))
    (-refresh session)))

(defun egent-answer ()
  "Answer the oldest pending permission request of the current session."
  (interactive nil egent-mode)
  (let* ((block (or (car -permissions)
                    (user-error "No pending permission request")))
         (data (-block-data block))
         (options (plist-get data :options))
         (names (mapcar (lambda (o) (plist-get o :name)) options))
         (name (completing-read (format "%s: " (plist-get data :title))
                                names nil t)))
    (-resolve-permission
     block
     (plist-get (seq-find (lambda (o) (equal (plist-get o :name) name)) options)
                :id))))

(defun egent-set-option (option value)
  "Set the config OPTION of the current session to VALUE.
OPTION is an option id, or the symbol `mode' to choose the mode.
Interactively, ask for both."
  (interactive
   (let* ((session (-current-session))
          (options (append
                    (when (-session-modes session) '(("Mode" . mode)))
                    (mapcar (lambda (o) (cons (plist-get o :name) (plist-get o :id)))
                            (-session-options session))))
          (option (cdr (assoc (completing-read "Option: " options nil t) options)))
          (choices (if (eq option 'mode)
                       (mapcar (lambda (m) (cons (cadr m) (car m)))
                               (-session-modes session))
                     (let ((o (seq-find (lambda (o) (equal (plist-get o :id) option))
                                        (-session-options session))))
                       (if (equal (plist-get o :type) "boolean")
                           '(("on" . t) ("off" . :false))
                         (mapcar (lambda (c) (cons (cdr c) (car c)))
                                 (plist-get o :choices)))))))
     (list option
           (cdr (assoc (completing-read "Value: " choices nil t) choices)))))
  (let ((session (-current-session)))
    (-run session
          (futur-bind (if (eq option 'mode)
                          (-futur-call #'-set-mode session value)
                        (-futur-call #'-set-option session option value))
                      (lambda (_) (-refresh session) nil))
          "Setting the option")))

(defun egent-set-model (value)
  "Set the model of the current session to VALUE."
  (interactive
   (let* ((option (or (-option (-current-session) "model")
                      (user-error "This agent offers no choice of model")))
          (choices (mapcar (lambda (c) (cons (cdr c) (car c)))
                           (plist-get option :choices))))
     (list (cdr (assoc (completing-read "Model: " choices nil t) choices)))))
  (let ((session (-current-session)))
    (egent-set-option (plist-get (-option session "model") :id) value)))

(defun egent-set-mode (mode-id)
  "Switch the current session to the mode with MODE-ID."
  (interactive
   (let ((modes (mapcar (lambda (m) (cons (cadr m) (car m)))
                        (or (-session-modes (-current-session))
                            (user-error "This agent has no modes")))))
     (list (cdr (assoc (completing-read "Mode: " modes nil t) modes)))))
  (egent-set-option 'mode mode-id))

(defun egent-quit ()
  "Terminate the current session, keeping its buffer."
  (interactive nil egent-mode)
  (let ((session (-current-session)))
    (when (-live-p session)
      (-with-session session (-cancel-permissions))
      (setf (-session-status session) 'dead)
      (-shutdown session)
      (-notice session "Session terminated.")
      (-refresh session))))

;;;###autoload
(defun egent-pop-to-session ()
  "Pop to the session associated with the current buffer.
This is the most recently used session whose directory contains the
current directory."
  (interactive)
  (pop-to-buffer (-session-buffer (-current-session))))

;;;###autoload
(defun egent-send-region (start end)
  "Send the region between START and END as a prompt.
The prompt goes to the session associated with the current buffer, as
in `egent-pop-to-session'."
  (interactive "r")
  (let ((session (-current-session))
        (text (buffer-substring-no-properties start end)))
    (-with-session session
      (-insert-block 'user (list :text text)))
    (-submit session text)))

;;; Session list

;; The session list shows the open sessions and the sessions stored by
;; the providers, which can be resumed from there.

(defvar-local -list-directory nil
  "Directory whose stored sessions the session list shows, or nil for all.")

(defvar-local -stored nil
  "Alist (PROVIDER . SESSIONS) of the stored sessions in the session list.
SESSIONS is a list of plists, as returned by `egent--list-sessions'.")

(defvar-local -pending 0
  "Number of providers whose stored sessions are being listed.")

(defun -session-state (session)
  "Return a short description of the state of SESSION."
  (pcase (-session-status session)
    ('starting "starting")
    ('ready "idle")
    ('busy (if (-with-session session -permissions) "permission" "working"))
    ('dead "terminated")))

(defun -format-time (time)
  "Format TIME, a Lisp time, briefly, or return \"\" if nil.
The result has a property `egent-time' with TIME as a float, for sorting."
  (if (not time)
      ""
    (propertize (format-time-string
                 (if (time-less-p (time-subtract nil (* 20 3600)) time) "%R" "%F")
                 time)
                'egent-time (float-time time))))

(defun -parse-time (string)
  "Return the Lisp time of the ISO 8601 time STRING, or nil."
  (when string
    (ignore-errors (encode-time (iso8601-parse string)))))

(defun -session-list-time< (a b)
  "Return non-nil if the session list entry A was updated before B."
  (let ((time (lambda (entry)
                (or (get-text-property 0 'egent-time (aref (cadr entry) 1)) 0))))
    (< (funcall time a) (funcall time b))))

(defun -open-session-entry (buffer)
  "Return the session list entry of the session of BUFFER.
Its id is (PROVIDER . ID), like the entry of the stored session, so that
it keeps its place when the session is resumed, or BUFFER if the session
has no id yet."
  (let* ((session (buffer-local-value '-session buffer))
         (state (-session-state session))
         (provider (-session-provider session)))
    (list (if-let* ((id (-session-id session))) (cons provider id) buffer)
          (vector
           (propertize state 'face
                       (pcase state
                         ("permission" 'egent-permission)
                         ("working" 'egent-activity)
                         ("terminated" 'shadow)
                         (_ 'default)))
           (-format-time (-session-updated session))
           (symbol-name provider)
           (truncate-string-to-width (or (-session-title session) "") 40 nil nil t)
           (abbreviate-file-name (-session-directory session))))))

(defun -stored-session-entry (provider stored)
  "Return the session list entry of STORED, a stored session of PROVIDER."
  (list (cons provider (plist-get stored :id))
        (vector (propertize "stored" 'face 'shadow)
                (-format-time (-parse-time (plist-get stored :updated)))
                (symbol-name provider)
                (truncate-string-to-width (or (plist-get stored :title) "") 40
                                          nil nil t)
                (if-let* ((directory (plist-get stored :directory)))
                    (abbreviate-file-name directory)
                  ""))))

(defun -session-list-entries ()
  "Return the entries of the session list, for `tabulated-list-entries'."
  (let* ((providers (mapcar #'car (-providers)))
         (open (seq-filter
                (lambda (buffer)
                  (when-let* ((session (buffer-local-value '-session buffer)))
                    (memq (-session-provider session) providers)))
                (buffer-list)))
         (ids (mapcar (lambda (buffer)
                        (let ((session (buffer-local-value '-session buffer)))
                          (cons (-session-provider session) (-session-id session))))
                      open)))
    (append
     (mapcar #'-open-session-entry open)
     (mapcan (pcase-lambda (`(,provider . ,sessions))
               (mapcan (lambda (stored)
                         (unless (member (cons provider (plist-get stored :id)) ids)
                           (list (-stored-session-entry provider stored))))
                       sessions))
             -stored))))

(defun -list-stored-sessions ()
  "Ask the current providers for their stored sessions, for the session list.
Update the list as the answers come in."
  (let ((buffer (current-buffer))
        (directory -list-directory))
    (setq -stored nil
          -pending 0)
    (dolist (provider (seq-filter #'-provider-available-p (-providers)))
      (let* ((name (car provider))
             (backend (plist-get (cdr provider) :type))
             (default-directory (or directory default-directory)))
        (when (require (intern (format "egent-%s" backend)) nil t)
          (incf -pending)
          (futur-bind
           (-futur-call #'-list-sessions backend name directory)
           (lambda (sessions)
             (-update-stored-sessions buffer name sessions))
           (lambda (err)
             (-log "Listing the sessions of %s failed: %s"
                   name (-error-message err))
             (-update-stored-sessions buffer name nil))))))
    (force-mode-line-update)))

(defun -update-stored-sessions (buffer provider sessions)
  "Show the stored SESSIONS of PROVIDER in the session list BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (decf -pending)
      (when sessions
        (push (cons provider sessions) -stored))
      (-session-list-print)
      (force-mode-line-update)))
  nil)

(defun -session-list-entry-buffer (id)
  "Return the buffer of the open session whose session list entry is ID.
Return nil if the session is not open."
  (pcase id
    ((pred bufferp) (and (buffer-live-p id) id))
    (`(,provider . ,session-id)
     (seq-find (lambda (buffer)
                 (when-let* ((session (buffer-local-value '-session buffer)))
                   (and (eq (-session-provider session) provider)
                        (equal (-session-id session) session-id))))
               (buffer-list)))))

(defun -session-list-buffer-at-point ()
  "Return the buffer of the session at point, opening it if needed.
If the session at point is stored, resume it in a new buffer."
  (let ((id (or (tabulated-list-get-id) (user-error "No session here"))))
    (or (-session-list-entry-buffer id)
        (pcase id
          ((pred bufferp)
           (-session-list-print)
           (user-error "The session buffer has been killed"))
          (`(,provider . ,session-id)
           (let ((stored (seq-find (lambda (stored)
                                     (equal (plist-get stored :id) session-id))
                                   (alist-get provider -stored))))
             (-new-session provider
                           (file-name-as-directory
                            (or (plist-get stored :directory)
                                -list-directory
                                default-directory))
                           session-id
                           (plist-get stored :title))))))))

(defun egent-session-list-visit ()
  "Show the session at point, resuming it if it is stored."
  (interactive nil egent-session-list-mode)
  (pop-to-buffer (-session-list-buffer-at-point)))

(defun egent-session-list-display ()
  "Show the session at point in another window, without selecting it."
  (interactive nil egent-session-list-mode)
  (display-buffer (-session-list-buffer-at-point) t))

(defun -session-list-open-buffer ()
  "Return the buffer of the open session at point, or signal an error."
  (or (-session-list-entry-buffer (tabulated-list-get-id))
      (user-error "No open session here")))

(defun egent-session-list-quit-session ()
  "Terminate the session at point, keeping its buffer."
  (interactive nil egent-session-list-mode)
  (with-current-buffer (-session-list-open-buffer)
    (egent-quit)))

(defun egent-session-list-kill-buffer ()
  "Kill the buffer of the session at point, terminating the session."
  (interactive nil egent-session-list-mode)
  (kill-buffer (-session-list-open-buffer))
  (-session-list-print))

(defvar-keymap egent-session-list-mode-map
  :doc "Keymap for `egent-session-list-mode'."
  "RET" #'egent-session-list-visit
  "o" #'egent-session-list-display
  "C-o" #'egent-session-list-display
  "k" #'egent-session-list-quit-session
  "D" #'egent-session-list-kill-buffer)

(define-derived-mode egent-session-list-mode tabulated-list-mode
  "Egent Sessions"
  "Major mode for listing Egent sessions.
The list shows the open sessions and the sessions stored by the
providers, most recently updated first.
\\{egent-session-list-mode-map}"
  :interactive nil
  (setq tabulated-list-format [("State" 10 t)
                               ("Updated" 10 -session-list-time<)
                               ("Provider" 10 t)
                               ("Title" 40 t)
                               ("Directory" 0 t)]
        tabulated-list-sort-key '("Updated" . t)
        tabulated-list-entries #'-session-list-entries
        tabulated-list-padding 1
        mode-line-process '(:eval (when (plusp -pending) ":Loading")))
  (add-hook 'tabulated-list-revert-hook #'-list-stored-sessions nil t)
  (tabulated-list-init-header))

(defun -session-list-print ()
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

(defun -refresh-session-lists ()
  "Update the displayed session lists."
  (dolist (buffer (seq-uniq (mapcar #'window-buffer (window-list-1 nil 'nomini t))))
    (with-current-buffer buffer
      (when (derived-mode-p 'egent-session-list-mode)
        (-session-list-print)))))

;;;###autoload
(defun egent-list-sessions (&optional all)
  "List the open sessions and the sessions stored by the providers.
Show the sessions of the providers given by `egent-current-provider'.
Show the stored sessions of the current project, or of all directories
if ALL is non-nil, interactively with a prefix argument.  In the list,
\\<egent-session-list-mode-map>\\[egent-session-list-visit] shows a session, resuming it if it is stored."
  (interactive "P")
  (let ((directory (unless all (-project-directory)))
        (current egent-current-provider)
        (buffer (get-buffer-create "*Egent Sessions*")))
    (with-current-buffer buffer
      (egent-session-list-mode)
      (setq egent-current-provider current
            default-directory (or directory default-directory)
            -list-directory directory)
      (-list-stored-sessions)
      (-session-list-print))
    (pop-to-buffer buffer)))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent--"))
;; End:

(provide 'egent)
;;; egent.el ends here
