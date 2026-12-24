;;; egent-claude.el --- Interface to coding agents: Claude Code backend -*- lexical-binding: t; -*-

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

;; A Egent backend that talks to Claude Code directly, without the
;; Agent Client Protocol in between.  It starts the `claude' program in
;; its streaming mode (`--input-format stream-json --output-format
;; stream-json'), which is the protocol the Claude Agent SDK uses: both
;; sides exchange one JSON object per line.  Besides messages, there
;; are control requests, in both directions.  Egent sends requests to
;; set the model or the permission mode, to interrupt a turn, etc.;
;; Claude Code sends requests to ask permission for tool calls
;; (`--permission-prompt-tool stdio').
;;
;; The Claude Agent SDK for Python (the package `claude-agent-sdk') is a
;; dependency: it provides the program for Claude Code, and the
;; functions to list saved sessions and to read their history.  Egent
;; runs three short Python scripts: one lists sessions, one reads a
;; session, and one replaces itself with Claude Code, so that Emacs
;; talks to it directly.  Install the SDK for the Python that runs them,
;; for example with `pip install claude-agent-sdk', or use a command that
;; does so, as in `("uv" "run" "--with" "claude-agent-sdk" "python" "-P")'.
;; Everything runs through the wrapper (see `egent-command-wrapper'),
;; which is also the way to set environment variables, as in `("env"
;; "CLAUDE_CONFIG_DIR=/path")' if Claude Code keeps its state elsewhere
;; than in ~/.claude.
;;
;; Configure a provider in `egent-providers' with `:backend claude'.
;; The following properties are recognized, besides `:options'
;; (see `egent-providers'):
;;
;;   :python-command  A command to run Python with access to the Claude
;;                    SDK.  The default is "python".
;;   :claude-command  The command to run Claude Code.  The default is
;;                    nil, which means to use the binary bundled in
;;                    the Python SDK.
;;   :wrapper  An override for `egent-command-wrapper', which see.
;;
;; The modes of a session are Claude Code's permission modes.  There is
;; a config option for the model.  Saved sessions can be resumed and
;; listed.

;;; Code:

(require 'egent)
(require 'text-property-search)

(defgroup egent-claude nil
  "Egent backend for Claude Code."
  :group 'egent
  :prefix "egent-claude-")

;; The modes are those of the Agent SDK's `PermissionMode', and the
;; conditions under which to offer them are those of claude-agent-acp
;; (`buildAvailableModes' in its session-mode.js).
(defconst -modes
  '(("default" "Default" "Ask before running tools")
    ("acceptEdits" "Accept edits" "Edit files without asking")
    ("plan" "Plan" "Plan without making changes")
    ("auto" "Auto" "Claude handles permission decisions")
    ("bypassPermissions" "Bypass permissions" "Accept all permissions")
    ("dontAsk" "Don't ask" "Deny everything that would need approval"))
  "The permission modes Claude Code has, as (ID NAME DESCRIPTION).")

(defcustom egent-claude-allow-bypass-permissions nil
  "Whether sessions can switch to the mode that bypasses all permission checks.
If non-nil, Claude Code starts with `--allow-dangerously-skip-permissions',
which only makes the mode `bypassPermissions' available, and Egent
offers it among the modes.  It is not the initial mode.  Claude Code
refuses to bypass permissions as the root user, unless it runs in a
sandbox (the environment variable IS_SANDBOX is set).  Providers can
override this with the `:allow-bypass' property."
  :type 'boolean)

(defcustom egent-claude-steering-style 'next
  "How Claude Code takes in steering messages.
A steering message is a prompt sent with `egent-send-immediately' while
the agent is working.  The value can be:

next: Claude Code gives the message to the model after the current step,
  as between two tool calls.  If the model ends its reply without
  another step, the message starts a new turn right away.

now: Claude Code stops the model in the middle of its reply, or after
  the running tool call, and starts over with the message."
  :type '(choice (const :tag "After the current step" next)
                 (const :tag "Interrupt the reply and send right away" now)))

(defun -allow-bypass-p (session)
  "Return non-nil if SESSION can switch to the mode `bypassPermissions'."
  (let ((config (cdr (egent--session-provider session))))
    (and (if (plist-member config :allow-bypass)
             (plist-get config :allow-bypass)
           egent-claude-allow-bypass-permissions)
         t)))

(cl-defstruct (-session
               (:include egent--session)
               (:constructor -session-create)
               (:copier nil))
  "A session with a Claude Code process."
  (process nil :documentation "The Claude Code process.")
  (requests (make-hash-table :test #'equal) :documentation "\
Hash table from ids of control requests we sent to futurs of the response.")
  (waiting nil :documentation "\
List of UUIDs of the user messages of the current turn that Claude Code
didn't take in yet.")
  (permissions (make-hash-table :test #'equal) :documentation "\
Hash table from ids of control requests from Claude Code asking for
permission to futurs of the user's answer.")
  (tools (make-hash-table :test #'equal) :documentation "\
Hash table from tool call ids to plists with keys :name, :input and
:content, as known so far.")
  (streamed (make-hash-table :test #'equal) :documentation "\
Hash table of the ids of messages whose text was streamed.")
  (streaming nil :documentation "\
Id (as the API gives it) of the message being streamed, if it is one of
the main agent.")
  (mode nil :documentation "Id of the current permission mode.")
  (model nil :documentation "Value of the current model.")
  (thinking-display nil :documentation "\
The current thinking display, one of the strings \"summarized\",
\"highlights\" and \"omitted\", or nil if none was requested.")
  (usage-tokens nil :documentation "Tokens in the context after the last request.")
  (context-window nil :documentation "Size of the context window of the model.")
  (models nil :documentation "The models Claude Code reported, as in its initialize response.")
  (title-attempts 10 :documentation "\
Number of attempts left to generate a title, or -1 while one is running.")
  (cancelling nil :documentation "Non-nil if the current turn is being interrupted.")
  (turn-futur nil :documentation "Futur to deliver the result of the current turn to."))

;;;###autoload
(defun egent-claude-run-cli-command (provider command)
  "Run the Claude Code command COMMAND, as in `claude COMMAND', in a buffer.
PROVIDER is the name of a provider that uses the `claude' backend.
The command is started as the sessions of the provider are, with its
wrapper, so it acts on the same account and state.
Interactively, pick the provider, unless there is only one, and read
COMMAND, for example \"auth status\", \"auth login\" or \"mcp list\"."
  (interactive
   (let* ((providers (mapcar #'car (seq-filter
                                   (lambda (provider)
                                     (eq (plist-get (cdr provider) :backend)
                                         'claude))
                                   egent-providers)))
         (provider (pcase providers
                     ('nil (user-error "No provider uses the Claude backend"))
                     (`(,only) only)
                     (_ (intern (completing-read "Provider: " providers nil t))))))
     (list provider
           (read-string (format "Run Claude CLI for `%s': " provider)))))
  (let* ((config (cdr (assq provider egent-providers)))
         (line (-claude-command config (split-string-and-unquote command)))
         (buffer (get-buffer-create
                  (generate-new-buffer-name
                   (format "*claude %s: %s*" provider command)))))
    (apply #'make-comint-in-buffer (format "claude %s" provider) buffer
           (car line) nil (cdr line))
    (pop-to-buffer buffer)))

;;; Sending

(defun -send (session object)
  "Send OBJECT, as JSON on a line, to the process of SESSION."
  (let ((proc (-session-process session)))
    (unless (process-live-p proc)
      (error "Claude Code is not running"))
    (let ((line (json-serialize object)))
      (egent--log-debug "send %s: %s" (egent--session-id session) line)
      (process-send-string proc line)
      (process-send-string proc "\n"))))

(defun -control (session subtype &rest fields)
  "Send a control request with SUBTYPE and FIELDS to Claude Code.
FIELDS is a plist whose keys are keywords that name the other
properties of the request.  Return a futur of the response."
  (futur-new
   (lambda (futur)
     (condition-case err
         (let ((id (-uuid)))
           (puthash id futur (-session-requests session))
           (-send session
                  `((type . "control_request")
                    (request_id . ,id)
                    (request . ((subtype . ,subtype)
                                ,@(let (alist)
                                    (while fields
                                      (push (cons (intern (substring (symbol-name (pop fields)) 1))
                                                  (pop fields))
                                            alist))
                                    (nreverse alist)))))))
       (t (futur-deliver-failure futur err)))
     nil)))

(defun -respond (session id response)
  "Answer the control request ID from Claude Code with RESPONSE.
RESPONSE is an alist, or the string describing an error."
  (condition-case err
      (-send session
             `((type . "control_response")
               (response . ,(if (stringp response)
                                `((subtype . "error")
                                  (request_id . ,id)
                                  (error . ,response))
                              `((subtype . "success")
                                (request_id . ,id)
                                (response . ,response))))))
    (t (egent--log-error "Could not respond to request %s: %S" id err))))

;;; Helpers

(defun -uuid ()
  "Return a random UUID, a string."
  (format "%08x-%04x-4%03x-%04x-%012x"
          (random #x100000000)
          (random #x10000)
          (random #x1000)
          (logior #x8000 (random #x4000))
          (random #x1000000000000)))

(defun -text (content)
  "Return the text of CONTENT, a string or a sequence of content blocks."
  (if (stringp content)
      content
    (mapconcat (lambda (block)
                 (let-alist block
                   (pcase .type
                     ("text" .text)
                     ;; Egent doesn't display images.
                     ("image" "[image]")
                     (_ ""))))
               content "\n")))

(defun -display-filename (session filename)
  "Return FILENAME, relative to the directory of SESSION if inside it."
  (if (and (stringp filename) (file-name-absolute-p filename))
      (let ((relative (file-relative-name filename (egent--session-directory session))))
        (if (or (equal relative "..") (string-prefix-p "../" relative))
            (abbreviate-file-name filename)
          relative))
    filename))

;;; Tool calls

(defun -tool-kind (name)
  "Return the kind, a string, of the tool NAME."
  (pcase name
    ("Read" "read")
    ((or "Edit" "MultiEdit" "Write" "NotebookEdit") "edit")
    ((or "Grep" "Glob") "search")
    ("Bash" "execute")
    ((or "WebFetch" "WebSearch") "fetch")
    ((or "Task" "Agent") "think")
    (_ "other")))

(defun -tool-title (session name input)
  "Return a title for a call of the tool NAME with INPUT in SESSION."
  (let-alist input
    (pcase name
      ("Bash" (let ((lines (split-string (or .command "") "\n" t)))
                (concat (or (car lines) "Bash") (and (cdr lines) " ..."))))
      ((or "Read" "Edit" "MultiEdit" "Write")
       (format "%s %s" name (-display-filename session .file_path)))
      ("NotebookEdit" (format "NotebookEdit %s" (-display-filename session .notebook_path)))
      ("Glob" (format "Glob %s" .pattern))
      ("Grep" (format "Grep %s" .pattern))
      ("WebFetch" (format "Fetch %s" .url))
      ("WebSearch" (format "Search %s" .query))
      ((or "Task" "Agent") (or .description "Agent"))
      ("ExitPlanMode" "Exit plan mode")
      ("AskUserQuestion" "Ask a question")
      ((rx bos "mcp__" (let server (+ (not "_"))) "__" (let tool (+ anychar)))
       (format "%s: %s" server tool))
      (_ name))))

(defconst -patch-source-limit (* 1024 1024)
  "Size in bytes above which a file is not read to show what a Write replaces.
This is `MAX_PATCH_FILE_BYTES' in claude-agent-acp.")

(defun -patch-source (filename)
  "Return the text a Write to FILENAME replaces, for showing a diff.
This is \"\" if FILENAME does not exist, and nil if it is not a regular file
or is larger than `egent-claude--patch-source-limit'.  A truncated
text would make a misleading diff, so there is none.  This follows
`readPatchSource' of claude-agent-acp."
  (if-let* ((attributes (file-attributes filename)))
      (and (null (file-attribute-type attributes))
           (<= (file-attribute-size attributes) -patch-source-limit)
           (ignore-errors
             (with-temp-buffer
               (insert-file-contents filename)
               (buffer-string))))
    ""))

(defun -tool-input-content (name input)
  "Return the content items describing the call of tool NAME with INPUT."
  (let-alist input
    (pcase name
      ("Edit"
       (list (list :type 'diff :path .file_path
                   :old .old_string :new .new_string)))
      ("MultiEdit"
       (mapcar (lambda (edit)
                 (list :type 'diff :path .file_path
                       :old (alist-get 'old_string edit)
                       :new (alist-get 'new_string edit)))
               .edits))
      ("Write"
       (if-let* ((old (-patch-source .file_path)))
           (list (list :type 'diff :path .file_path :old old :new .content))
         (list (list :type 'markdown
                     :text (format "Overwrites the existing file `%s`.  Its current content is not shown."
                                   .file_path)))))
      ("ExitPlanMode"
       (when .plan (list (list :type 'markdown :text .plan))))
      ((or "Task" "Agent")
       (when .prompt (list (list :type 'markdown :text .prompt)))))))

(defun -tool-files (name input)
  "Return the files that a call of the tool NAME with INPUT affects."
  (when (equal (-tool-kind name) "edit")
    (let-alist input
      (delq nil (list (or .file_path .notebook_path))))))

(defun -show-tool-use (session id name input)
  "Show the call ID of the tool NAME with INPUT in SESSION."
  (let ((content (-tool-input-content name input)))
    (puthash id (list :name name :input input :content content
                      :title (-tool-title session name input))
             (-session-tools session))
    (egent--update-tool-call session id
                             `((title . ,(-tool-title session name input))
                               (kind . ,(-tool-kind name))
                               (status . "in_progress")
                               (files . ,(-tool-files name input))
                               (content . ,content)))))

(defun -plan-status (status)
  "Return the ACP-style plan entry status for the todo STATUS."
  (pcase status
    ("in_progress" "in_progress")
    ("completed" "completed")
    (_ "pending")))

(defun -handle-tool-use (session block)
  "Handle a tool_use content BLOCK of a message in SESSION."
  (let-alist block
    (pcase .name
      ("TodoWrite"
       (egent--update-plan session
                           (mapcar (lambda (todo)
                                     (let-alist todo
                                       (list :content (if (equal .status "in_progress")
                                                          (or .activeForm .content)
                                                        .content)
                                             :status (-plan-status .status))))
                                   .input.todos)))
      (_ (-show-tool-use session .id .name .input)))))

(defun -handle-tool-result (session block result)
  "Handle a tool_result content BLOCK in SESSION.
RESULT is the structured result of the tool, if known."
  (ignore result)
  (let-alist block
    (when-let* ((tool (gethash .tool_use_id (-session-tools session))))
      (let* ((name (plist-get tool :name))
             (kind (-tool-kind name))
             (text (string-trim (-text .content)))
             (failed (and .is_error t))
             (output (and (not (string-empty-p text))
                          (or failed (not (member kind '("edit" "read"))))
                          (list (if failed
                                    (list :type 'text :text text
                                          :face 'error)
                                  (list :type (if (equal kind "think") 'markdown 'text)
                                        :text text))))))
        (egent--update-tool-call session .tool_use_id
                                 `((title . ,(plist-get tool :title))
                                   (kind . ,kind)
                                   (status . ,(if failed "failed" "completed"))
                                   (files . ,(-tool-files name (plist-get tool :input)))
                                   (content . ,(append (plist-get tool :content)
                                                       output))))))))

;;; Messages

(defun -handle-content-block (session message-id key index block)
  "Handle BLOCK, a content block of the complete message MESSAGE-ID in SESSION.
KEY identifies the frame or transcript entry, UUID is the id of the
transcript entry, if known, and INDEX is the position of the block in
it."
  (let-alist block
    (pcase .type
      ("text"
       (unless (or (gethash message-id (-session-streamed session))
                   (string-empty-p (string-trim .text)))
         (egent--update-message session (cons key index) 'message .text t)))
      ("thinking"
       (unless (or (gethash message-id (-session-streamed session))
                   (string-empty-p (string-trim .thinking)))
         (egent--update-message session (cons key index) 'thought .thinking t)))
      ("tool_use" (-handle-tool-use session block)))))

(defun -handle-assistant (session frame)
  "Handle FRAME, a complete assistant message in SESSION."
  (let-alist frame
    ;; A transcript has one entry per content block, all with the id of
    ;; their message, so entries are told apart by their uuid.
    (let ((id (or .message.id .uuid))
          (key (or .uuid .message.id))
          (index 0))
      (mapc (lambda (block)
              ;; Sub-agents talk to the main agent, not to us.
              (when (or (null .parent_tool_use_id)
                        (equal (alist-get 'type block) "tool_use"))
                (-handle-content-block session id key index block))
              (incf index))
            .message.content)
      (when (and .message.usage (null .parent_tool_use_id))
        (-note-usage session .message.usage)))))

(defun -handle-user (session frame)
  "Handle FRAME, a user message in SESSION.
These carry the results of tool calls."
  (let-alist frame
    (when (vectorp .message.content)
      (mapc (lambda (block)
              (when (equal (alist-get 'type block) "tool_result")
                (-handle-tool-result session block
                                     (or .tool_use_result .toolUseResult))))
            .message.content))))

(defun -note-usage (session usage)
  "Record USAGE, the token usage of a request in SESSION."
  (let-alist usage
    (setf (-session-usage-tokens session)
          (+ (or .input_tokens 0) (or .cache_read_input_tokens 0)
             (or .cache_creation_input_tokens 0) (or .output_tokens 0)))))

(defun -show-usage (session &optional cost)
  "Update the usage information of SESSION, with COST in dollars if non-nil."
  (setf (-session-token-usage session)
        (when-let* ((tokens (-session-usage-tokens session))
                    (window (-session-context-window session)))
          (cons tokens window))
        (-session-token-cost session)
        (when cost (cons cost "USD")))
  (egent--refresh-menus session))

(defun -streamed-id (session index)
  "Return the id of the streamed content block INDEX of SESSION.
The id, like those of complete messages, is (MESSAGE . INDEX), but
MESSAGE is the id of the API message, since the transcript entry is not
known yet."
  (cons (-session-streaming session) index))

(defun -handle-stream-event (session frame)
  "Handle FRAME, a streaming event of a message in SESSION."
  (let-alist frame
    (let ((parent .parent_tool_use_id))
      (pcase .event.type
        ("message_start"
         (puthash .event.message.id t (-session-streamed session))
         (when (null parent)
           (setf (-session-streaming session) .event.message.id))
         (when (and .event.message.usage (null parent))
           (-note-usage session .event.message.usage)))
        ("content_block_delta"
         (when (null parent)
           (let ((id (-streamed-id session .event.index)))
             (let-alist .event.delta
               (pcase .type
                 ("text_delta"
                  (when .text
                    (egent--insert-chunk session 'message .text id)))
                 ("thinking_delta"
                  (unless (string-empty-p (or .thinking ""))
                    (egent--insert-chunk session 'thought .thinking id))))))))))))

;;; System messages

(defun -handle-system (session frame)
  "Handle FRAME, a system message of SESSION."
  (let-alist frame
    (pcase .subtype
      ;; Claude Code announces the model it uses at the start of a turn;
      ;; "initialize" does not say.  Once known, the model changes only by
      ;; our request, which `-set-option' records.
      ("init"
       (when (and .model (null (-session-model session)))
         (setf (-session-model session) .model)
         (-refresh-modes session)))
      ("status"
       (when .permissionMode
         (setf (-session-mode session) .permissionMode)
         (egent--refresh-menus session)))
      ("session_title_changed"
       (when .title (egent--update-title session .title)))
      ("compact_boundary"
       (egent--notice session "Conversation compacted."))
      ("api_retry"
       (egent--notice session (format "API request failed, retrying (%s)"
                                      (or .error "unknown error"))
                      'egent-error)))))

;;; Turns

;; A turn of Egent can span several turns of Claude Code, each ending
;; with a result message.  A steering message joins the running turn of
;; Claude Code if that has a tool call left, and otherwise starts the next
;; one.  The `command_lifecycle' messages, which Claude Code sends for each
;; user message that has a uuid, tell which: a result ends our turn if
;; Claude Code took in all its user messages, and so no other turn of
;; Claude Code follows for them.

(defun -handle-lifecycle (session frame)
  "Handle FRAME, a message about the fate of a user message of SESSION."
  (let-alist frame
    (unless (equal .state "queued")
      (setf (-session-waiting session)
            (delete .command_uuid (-session-waiting session))))))

(defun -finish-turn (session frame)
  "Complete the current turn of SESSION as FRAME, a result message, says.
Unless Claude Code is still to take in user messages of the turn, which
it does in a turn of its own that ends with another result."
  (let-alist frame
    (when-let* ((window (alist-get 'contextWindow (cdar .modelUsage))))
      (setf (-session-context-window session) window))
    (-show-usage session .total_cost_usd)
    (when-let* (((null (-session-waiting session)))
                (futur (-session-turn-futur session)))
      (setf (-session-turn-futur session) nil)
      (let ((cancelling (-session-cancelling session)))
        (setf (-session-cancelling session) nil)
        (pcase .subtype
          ((guard (and cancelling (or .is_error (equal .subtype "error_during_execution"))))
           (futur-deliver-value futur "cancelled"))
          ("success"
           (if .is_error
               (futur-deliver-failure futur (list 'error (or .result "Unknown error")))
             (futur-deliver-value futur (or .stop_reason "end_turn"))))
          ("error_max_turns" (futur-deliver-value futur "max_turn_requests"))
          (_ (futur-deliver-failure
              futur (list 'error (if .errors
                                     (mapconcat #'identity .errors "; ")
                                   (format "%s" .subtype)))))))
      (-generate-title session))))

;;; Permissions

(defun -suggestion-name (suggestions)
  "Return a name for the option that accepts the permission SUGGESTIONS."
  (let ((first (seq-first suggestions)))
    (let-alist first
      (pcase .type
        ("setMode" (format "Allow, and switch to mode %s" .mode))
        ("addRules"
         (format "Always allow %s"
                 (mapconcat (lambda (rule)
                              (let-alist rule
                                (if .ruleContent
                                    (format "%s(%s)" .toolName .ruleContent)
                                  .toolName)))
                            .rules ", ")))
        (_ "Always allow")))))

(defun -permission-allow (session id suggestions answer)
  "Answer the permission request ID for a tool call in SESSION.
SUGGESTIONS are the permission updates Claude Code proposed.  ANSWER
is the id of the option the user chose, or nil if cancelled."
  (pcase answer
    ("allow" (-respond session id '((behavior . "allow"))))
    ("allow_always"
     (-respond session id `((behavior . "allow")
                            (updatedPermissions . ,suggestions))))
    ('nil (setf (-session-cancelling session) t)
          (-respond session id '((behavior . "deny")
                                 (message . "The user cancelled this request.")
                                 (interrupt . t))))
    (_ (-respond session id '((behavior . "deny")
                              (message . "The user denied this tool call."))))))

;; JSON false parses as nil, which would be serialized as an empty object.
(defun -restore-booleans (questions)
  "Return QUESTIONS, a list of AskUserQuestion questions, ready to send back.
Make explicit the boolean `multiSelect' flag of each question."
  (vconcat (mapcar (lambda (question)
                     (let ((question (copy-alist question)))
                       (setf (alist-get 'multiSelect question)
                             (if (alist-get 'multiSelect question) t :false))
                       question))
                   questions)))

(defun -ask-questions (session id request)
  "Ask the user the questions of the AskUserQuestion tool call REQUEST.
ID is the id of the control request."
  (futur-let*
      ((questions (append (alist-get 'questions (alist-get 'input request))
                          nil))
       (answers
        <- (named-let ask ((questions questions) (answers nil))
             (if (null questions)
                 (futur-done (nreverse answers))
               (let-alist (car questions)
                 (futur-let* ((answer
                               <- (egent--with-session-buffer session
                                    (egent--register-elicitation
                                     (egent--insert-question-block
                                      `((id question ,id . ,(length answers))
                                        (name . ,.header)
                                        (description . ,.question)
                                        (options
                                         . ,(mapcar (lambda (o)
                                                      (let-alist o
                                                        `((name . ,.label)
                                                          (description . ,.description))))
                                                    .options))
                                        (multiple . ,.multiSelect)))))))
                   (if (null answer)
                       :cancelled
                     (ask (cdr questions)
                          ;; Claude Code takes the options of a
                          ;; multiple choice joined by commas.
                          (cons (cons (intern .question)
                                      (if (listp answer)
                                          (string-join answer ", ")
                                        answer))
                                answers)))))))))
    (if (eq answers :cancelled)
        (progn
          (setf (-session-cancelling session) t)
          (-respond session id '((behavior . "deny")
                                 (message . "The user declined to answer.")
                                 (interrupt . t))))
      (-respond session id
                `((behavior . "allow")
                  (updatedInput . ((questions . ,(-restore-booleans questions))
                                   (answers . ,answers))))))
    nil))

(defun -handle-permission-request (session id request)
  "Handle the control request ID, REQUEST, asking permission for a tool call."
  (let-alist request
    (unless (gethash .tool_use_id (-session-tools session))
      (-show-tool-use session .tool_use_id .tool_name .input))
    (if (equal .tool_name "AskUserQuestion")
        (-ask-questions session id request)
      (futur-let*
          ((title (or (plist-get (gethash .tool_use_id (-session-tools session))
                                 :title)
                      .tool_name))
           (suggestions .permission_suggestions)
           ;; The options as (ID . NAME).
           (options (append
                     (list '("allow" . "Allow"))
                     (when (and suggestions (> (length suggestions) 0)
                                (not .suppress_always_allow_rule))
                       (list (cons "allow_always" (-suggestion-name suggestions))))
                     (list '("deny" . "Deny"))))
           (futur (egent--with-session-buffer session
                    (egent--register-elicitation
                     (egent--insert-permission-block
                      `((id permission . ,id)
                        (description . ,title)
                        (options . ,(mapcar (lambda (o) `((name . ,(cdr o))))
                                            options))
                        (tool-call . ,.tool_use_id))))))
           (_ (puthash id futur (-session-permissions session)))
           (name <- futur))
        (remhash id (-session-permissions session))
        (-permission-allow session id suggestions
                           (car (rassoc name options)))
        nil))))

;;; Incoming frames

(defun -handle-control-request (session frame)
  "Handle FRAME, a control request from Claude Code in SESSION."
  (let-alist frame
    (pcase .request.subtype
      ("can_use_tool"
       (-handle-permission-request session .request_id .request))
      (_ (-respond session .request_id
                   (format "Unsupported request: %s" .request.subtype))))))

(defun -handle-control-response (session frame)
  "Handle FRAME, a response to a control request of SESSION."
  (let-alist frame
    (when-let* ((futur (gethash .response.request_id (-session-requests session))))
      (remhash .response.request_id (-session-requests session))
      (if (equal .response.subtype "success")
          (futur-deliver-value futur .response.response)
        (futur-deliver-failure
         futur (list 'error (format "%s" (or .response.error "Request failed"))))))))

(defun -handle-frame (session frame)
  "Handle FRAME, a message from Claude Code in SESSION."
  (let-alist frame
    ;; Every message carries the id of the session, which can change, for
    ;; instance with /clear.
    (when (and (stringp .session_id)
               (not (equal .session_id (egent--session-id session))))
      (setf (egent--session-id session) .session_id)
      (egent--refresh-menus session))
    (pcase .type
      ("stream_event" (-handle-stream-event session frame))
      ("assistant" (-handle-assistant session frame))
      ("user" (-handle-user session frame))
      ("system" (-handle-system session frame))
      ("result" (-finish-turn session frame))
      ("command_lifecycle" (-handle-lifecycle session frame))
      ("control_request" (-handle-control-request session frame))
      ("control_response" (-handle-control-response session frame))
      ("control_cancel_request"
       (when-let* ((futur (gethash .request_id (-session-permissions session))))
         (futur-deliver-value futur nil)))
      ((or "rate_limit_event" "keep_alive" "tool_progress" "streamlined_text"))
      (_ (egent--log-warning "Unhandled message: %S" frame)))))

(defun -process-filter (session proc output)
  "Handle OUTPUT of the process PROC of SESSION, which may end mid-line.
OUTPUT is added to the buffer of the process, which holds the text of
the line being received.  Complete lines that start with a brace are
JSON messages, which are handled.  The other lines, from the standard
error of the process, are logged.  Either way, they are removed from the
buffer."
  (when (buffer-live-p (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      (goto-char (point-max))
      (insert output)
      (goto-char (point-min))
      (while-let ((end (pos-eol))
                  (_ (char-after end)))
        (if (not (eq (char-after (point-min)) ?\{))
            (egent--log-info "stderr %s: %s"
              (egent--session-id session)
              (buffer-substring-no-properties (point-min) end))
          (egent--log-debug "recv %s: %s"
            (egent--session-id session)
            (buffer-substring-no-properties (point-min) end))
          (condition-case err
              (-handle-frame session (json-parse-buffer :object-type 'alist
                                                        :null-object nil
                                                        :false-object nil))
            (t (egent--log-error "Error handling a message: %S" err)
               (egent--notice session
                              (format "Error handling a message from the agent: %s"
                                      (error-message-string err))
                              'egent-error))))
        (delete-region (point-min) (1+ end))))))

;;; Python scripts

;; Saved sessions are read with the Agent SDK, which knows where Claude
;; Code keeps them and how to rebuild a conversation from a transcript
;; (the tree of entries linked by `parentUuid', compactions, parallel
;; tool calls, and so on): `list_sessions' and `get_session_messages' of
;; claude-agent-sdk.  Three short scripts, run with the provider's
;; wrapper, do that and start Claude Code.

(defconst -list-script "\
import dataclasses, json, sys
from claude_agent_sdk import list_sessions
sessions = list_sessions(sys.argv[1] if len(sys.argv) > 1 else None)
json.dump([dataclasses.asdict(session) for session in sessions], sys.stdout)
"
  "Python script that prints, as JSON, the saved sessions in directory argv[1].
Without it, it prints all sessions.  Sessions in the git worktrees of the
directory are included.")

(defconst -replay-script "\
import dataclasses, json, sys
from claude_agent_sdk import get_session_messages
messages = get_session_messages(sys.argv[1])
json.dump([dataclasses.asdict(message) for message in messages], sys.stdout)
"
  "Python script that prints, as JSON, the messages of the saved session argv[1].")

(defconst -fork-script "\
import json, sys
from claude_agent_sdk import fork_session, get_session_info, get_session_messages
session, point = sys.argv[1], sys.argv[2]
info = get_session_info(session)
if info is None:
    sys.exit('Cannot find session ' + session)
if point.startswith('msg_'):
    # An API message id.  A message has an entry per content block.
    uuids = [m.uuid for m in get_session_messages(session)
             if m.message.get('id') == point]
    if not uuids:
        sys.exit('Cannot find the message to fork at in the saved session')
    point = uuids[-1]
result = fork_session(session, None, point or None)
json.dump({'id': result.session_id, 'directory': info.cwd}, sys.stdout)
"
  "Python script that forks the saved session argv[1], printing the new id as JSON.
Argv[2] identifies the last message to keep: the uuid of a transcript
entry, the id of an API message (starting with \"msg_\") or empty to
copy the whole session.  The SDK finds the session in any project.
Claude Code titles the fork after the original, with \"(fork)\" appended.")

(defconst -repl-script "\
import importlib.util, os, shutil, sys
spec = importlib.util.find_spec('claude_agent_sdk')
name = 'claude.exe' if os.name == 'nt' else 'claude'
bundled = spec and os.path.join(os.path.dirname(spec.origin), '_bundled', name)
executable = bundled if bundled and os.path.isfile(bundled) else shutil.which('claude')
if not executable:
    sys.exit('Cannot find Claude Code: install claude-agent-sdk')
os.execv(executable, [executable] + sys.argv[1:])
"
  "Python script that replaces itself with Claude Code.
Its arguments are those of the program.")

;;; Process

(defun -python-command (config script args)
  "Return the command line to run the Python SCRIPT.
CONFIG is a provider's property list.  The command is its
`:python-command', and `-P' keeps Python from looking for modules in
the current directory.  ARGS are the arguments for the script."
  (egent--expand-command
   (plist-get config :wrapper)
   (or (plist-get config :python-command) "python")
   `("-Pc" ,script ,@args)))

(defun -claude-command (config args)
  "Return the command line to run Claude Code with ARGS.
CONFIG is a provider's property list.  Without a `:claude-command', it
starts the program that comes with the SDK, with `-repl-script'."
  (if-let* ((command (plist-get config :claude-command)))
      (egent--expand-command (plist-get config :wrapper) command args)
    (-python-command config -repl-script args)))

(defun -run (command)
  "Run COMMAND, a list of strings.
Return a futur of the output of the command, a string, which includes its
standard error."
  ;; The process starts later, from a timer, when these may have changed.
  (let ((environment process-environment)
        (directory temporary-file-directory))
    (futur-new
     (lambda (futur)
       ;; Futur runs continuations in a thread, and a process belongs to
       ;; the thread that made it, so nobody else could read its output.
       ;; A timer runs in the main thread.
       (run-at-time
        0 nil
        (lambda ()
          (let ((buffer (generate-new-buffer " *egent-claude-run*"))
                (process-environment environment)
                (default-directory directory))
            (condition-case err
                (make-process
                 :name "egent-claude-run"
                 :buffer buffer
                 :command command
                 :connection-type 'pipe
                 :coding 'utf-8-unix
                 :noquery t
                 :sentinel (lambda (proc event)
                             (unless (process-live-p proc)
                               (with-current-buffer buffer
                                 (if (zerop (process-exit-status proc))
                                     (futur-deliver-value futur (buffer-string))
                                   (futur-deliver-failure
                                    futur
                                    (list 'error (format "%s: %s" (string-trim event)
                                                         (string-trim (buffer-string)))))))
                               (kill-buffer buffer))))
              (t (kill-buffer buffer)
                 (futur-deliver-failure futur err))))))
       nil))))

(defun -start-process (session)
  "Start the Claude Code process of SESSION."
  (let* ((config (cdr (egent--session-provider session)))
         (command (-claude-command
                   config
                   (append
                    (list "--print"
                          "--input-format" "stream-json"
                          "--output-format" "stream-json"
                          "--verbose"
                          "--include-partial-messages"
                          "--permission-prompt-tool" "stdio")
                    (when (-allow-bypass-p session)
                      (list "--allow-dangerously-skip-permissions"))
                    ;; A new session has no id: Claude Code makes one up when
                    ;; the first message arrives and `-handle-frame' picks it
                    ;; up.
                    (when-let* ((id (egent--session-id session)))
                      (list "--resume" id)))))
         (buffer (generate-new-buffer " *egent-claude*"))
         (default-directory (egent--session-directory session)))
    (egent--log-info "Starting %S" command)
    (with-current-buffer buffer
      (setq-local buffer-undo-list t))
    (setf (-session-process session)
          ;; Standard error is mixed into the output.
          (make-process :name "egent-claude"
                        :buffer buffer
                        :command command
                        :connection-type 'pipe
                        :coding 'utf-8-unix
                        :noquery t
                        :filter (lambda (proc output)
                                  (-process-filter session proc output))
                        :sentinel (lambda (proc event)
                                    (unless (process-live-p proc)
                                      (unwind-protect
                                          (-on-exit session event)
                                        (when-let* ((buffer (process-buffer proc)))
                                          (kill-buffer buffer)))))))
    ;; Sessions can start in a thread, as when futur runs the
    ;; continuation of a fork, but the main thread must read the output.
    (set-process-thread (-session-process session) nil)))

(defun -on-exit (session event)
  "Report that the process of SESSION ended, with the sentinel EVENT.
If the session is already dead, it was closed on purpose, and nobody
is told about requests that were still pending."
  (let ((stderr (when-let* ((buffer (process-buffer (-session-process session)))
                            ((buffer-live-p buffer)))
                  (with-current-buffer buffer
                    (string-trim (buffer-substring-no-properties
                                  (max (point-min) (- (point-max) 1000))
                                  (point-max)))))))
    (let ((closed (eq (egent--session-status session) 'dead)))
      (when-let* ((futur (-session-turn-futur session)))
        (setf (-session-turn-futur session) nil
              (-session-waiting session) nil)
        (unless closed
          (futur-deliver-failure futur (list 'error "Claude Code terminated"))))
      (unless closed
        (maphash (lambda (_ futur)
                   (futur-deliver-failure futur (list 'error "Claude Code terminated")))
                 (-session-requests session)))
      (clrhash (-session-requests session)))
    (egent--on-exit session (if (string-empty-p (or stderr ""))
                                event
                              (concat (string-trim event) ": " stderr)))))

;;; Session state

(defun -generate-title (session)
  "Ask Claude Code for a title for SESSION, unless it has one.
Claude Code stores the title in the saved session.  It doesn't always
generate one by itself, and may fail to, so we try again after every turn
as long as there is no title, up to the number of attempts in the slot
`title-attempts'.  Claude Code titles the text it is given as the
description, so we pass it the latest prompts."
  (when (and (not (egent--session-title session))
             (plusp (-session-title-attempts session)))
    (futur-let*
        ((prompts (egent--with-session-buffer session
                    ;; Collect up to 10 previous prompts, truncated to
                    ;; up to 500 characters.
                    (save-excursion
                      (let* ((proc (get-buffer-process (current-buffer)))
                             (pmark (process-mark proc))
                             (prompts nil))
                        (goto-char pmark)
                        (while-let (((length< prompts 10))
                                    (match (text-property-search-backward
                                            'egent-prompt t t)))
                          ;; The prompt at the end is the one being typed.
                          (unless (>= (prop-match-end match) pmark)
                            (let* ((start (prop-match-end match))
                                   (end (next-single-property-change
                                         start 'field nil pmark))
                                   (text (string-trim
                                          (buffer-substring-no-properties
                                           start (min end (+ start 500))))))
                              (unless (string-empty-p text)
                                (push text prompts)))))
                        prompts))))
         (left (prog1 (1- (-session-title-attempts session))
                 (setf (-session-title-attempts session) -1)))
         (response <- (-control session "generate_session_title"
                                :description (string-join prompts "\n\n")
                                :persist t)))
      :on-error (lambda (err)
                  (setf (-session-title-attempts session) left)
                  (egent--log-error "Generating the title failed: %s"
                    (error-message-string err)))
      (setf (-session-title-attempts session) left)
      (when-let* ((title (alist-get 'title response)))
        (egent--update-title session title)))))

(defun -model-info (session value)
  "Return what Claude Code reported about the model VALUE in SESSION, or nil."
  (car (any (lambda (m)
              (let-alist m (or (equal .value value) (equal .resolvedModel value))))
            (-session-models session))))

(defun -available-modes (session)
  "Return the permission modes SESSION can switch to, as (ID NAME DESCRIPTION).
Auto mode needs a model that supports it, as the `supportsAutoMode'
property of the model says.  If the current model is not known, assume
it does.  The mode in the provider configuration is always included."
  (let ((model (-model-info session (or (-session-model session)
                                        "default")))
        (configured (cdr (assoc "mode"
                                (plist-get (cdr (egent--session-provider session))
                                           :options)))))
    (append
     (seq-filter (lambda (mode)
                   (pcase (car mode)
                     ("auto" (or (null model) (alist-get 'supportsAutoMode model)))
                     ("bypassPermissions" (-allow-bypass-p session))
                     (_ t)))
                 -modes)
     (when (and configured (not (assoc configured -modes)))
       (list (list configured configured nil))))))

(defun -refresh-modes (session)
  "Update the modes SESSION offers, after the model changed.
If the current mode is no longer available, switch to the fallback."
  (egent--refresh-menus session)
  (let ((modes (-available-modes session)))
    (when (and (-session-mode session)
               (not (assoc (-session-mode session) modes)))
      ;; The mode to switch to when the model changes to one without auto
      ;; mode, the closest one that still approves edits on its own.
      (futur-bind (-set-option session "mode" "acceptEdits")
                  #'ignore
                  (lambda (err)
                    (egent--report-failure session "Switching to another mode" err))))))

(defun -configure (session)
  "Apply the initial :options of SESSION's provider configuration.
Return a futur that completes when done."
  (egent--session-set-options
   session
   (plist-get (cdr (egent--session-provider session)) :options)))

(cl-defmethod egent--session-start ((session -session))
  (let ((resuming (and (egent--session-id session) t)))
    (-start-process session)
    (futur-let*
        ((init <- (-control session "initialize"))
         (_ (setf (-session-models session)
                  (append (alist-get 'models init) nil)))
         (_ (setf (-session-commands session)
                  (mapcar (lambda (c)
                            (let-alist c
                              `(,.name (annotation
                                        . ,(unless (length= .argumentHint 0)
                                             .argumentHint))
                                       (description . ,.description))))
                          (alist-get 'commands init))))
         (_ (setf (-session-mode session)
                  (alist-get 'current_permission_mode init)))
         (_ (egent--refresh-menus session))
         (_ <- (and resuming (-replay session)))
         (_ <- (-configure session)))
      t)))

;;; Saved sessions

(defun -run-script (config script &rest args)
  "Run the Python SCRIPT, with ARGS, as in `-python-command'.
Return a futur of the output, parsed as JSON."
  (futur-let* ((output <- (-run (-python-command config script args))))
    (json-parse-string output :object-type 'alist :null-object nil
                       :false-object nil)))

(defun -replay-user (session entry)
  "Show the user message of ENTRY, from a transcript, in SESSION."
  (let-alist entry
    (let ((content .message.content))
      (cond
       (.isCompactSummary
        (egent--notice session "Conversation compacted."))
       ((stringp content)
        (let ((text (string-trim content)))
          (unless (or (string-empty-p text)
                      (string-prefix-p "<local-command" text)
                      (string-prefix-p "[Request interrupted" text))
            (egent--update-message session .uuid 'user
                                   (if (string-match
                                        (rx "<command-name>" (group (* nonl))
                                            "</command-name>" (* anything)
                                            (? "<command-args>" (group (* nonl))
                                               "</command-args>"))
                                        text)
                                       (string-trim (concat (match-string 1 text) " "
                                                            (or (match-string 2 text) "")))
                                     text)
                                   t))))
       (t
        (mapc (lambda (block)
                (let-alist block
                  (pcase .type
                    ("text"
                     (unless (or (string-empty-p (string-trim .text))
                                 (string-prefix-p "[Request interrupted" .text))
                       (egent--update-message session .uuid 'user .text t)))
                    ("tool_result"
                     (-handle-tool-result session block nil)))))
              content))))))

(defun -replay (session)
  "Show the history of SESSION from the transcript Claude Code saved.
Return a futur that completes when done."
  (futur-let* ((messages <- (-run-script (cdr (egent--session-provider session))
                                         -replay-script
                                         (egent--session-id session))))
    (if (length> messages 0)
        (mapc (lambda (message)
                (pcase (alist-get 'type message)
                  ("user" (-replay-user session message))
                  ("assistant" (-handle-assistant session message))))
              messages)
      (egent--notice session "Could not find the saved history of this session."
                     'egent-error))
    nil))

(cl-defmethod egent--list-sessions ((_ (eql 'claude)) provider directory)
  "List the sessions Claude Code saved in DIRECTORY, or all if nil.
The most recently updated session comes first."
  (futur-let* ((sessions <- (apply #'-run-script (cdr provider)
                                   -list-script
                                   (and directory
                                        (list (directory-file-name
                                               (expand-file-name directory)))))))
    (delq nil
          (mapcar (lambda (info)
                    (let-alist info
                      (when .cwd
                        `((id . ,.session_id)
                          (title . ,.summary)
                          (directory . ,.cwd)
                          (updated . ,(format-time-string
                                       "%FT%T%z" (/ .last_modified 1000.0)))))))
                  sessions))))

(cl-defmethod egent--fork-session ((_ (eql 'claude)) provider session-id fork-point)
  "Fork SESSION-ID, saved by PROVIDER.
If FORK-POINT, a marker, is non-nil, the fork ends with the last message
before it.  That is the last block of a message of the user or the agent
that has an id, which is that of a transcript entry or of an API message,
see `-fork-script'.  Prompts typed in Emacs are not blocks, so a prompt
that hasn't been answered yet doesn't count.  The value of the futur is
an alist with the keys `id' and `directory', the directory of the
original."
  (let ((message-id
         (when fork-point
           (with-current-buffer (marker-buffer fork-point)
             (let ((block (or (get-text-property fork-point 'egent-block)
                              (egent--block-before (marker-position fork-point)))))
               (while (and block
                           (not (and (memq (car block)
                                           '(user message))
                                     (alist-get 'id block))))
                 (setq block (egent--block-before (alist-get 'position block))))
               (pcase (and block (alist-get 'id block))
                 ((or `(user . ,(and (pred stringp) id))
                      `(message ,(and (pred stringp) id) . ,_))
                  id)
                 (_ (user-error
                     "There is no message to fork at before this point"))))))))
    (-run-script (cdr provider)
                 -fork-script session-id (or message-id ""))))

;;; Backend protocol

(defun -send-user-message (session text &optional priority)
  "Send TEXT to Claude Code as a user message of the current turn of SESSION.
PRIORITY, if non-nil, is the priority of the message, a string.  The
message gets a uuid, and the turn lasts at least until Claude Code takes
it in, see `-handle-lifecycle'."
  (let ((uuid (-uuid))
        (prio (pcase priority
                ('next '((priority . "next")))
                ('now '((priority . "now"))))))
    (push uuid (-session-waiting session))
    (condition-case err
        (-send session `((type . "user") (uuid . ,uuid) ,@prio
                         (message (role . "user") (content . ,text))))
      (t (setf (-session-waiting session)
               (delete uuid (-session-waiting session)))
         (signal (car err) (cdr err))))))

(cl-defmethod egent--session-send-message ((session -session) text)
  (if (egent--session-turn session)
      (-send-user-message session text egent-claude-steering-style)
    (futur-new
     (lambda (futur)
       (setf (-session-turn-futur session) futur
             (-session-cancelling session) nil
             (-session-waiting session) nil)
       (condition-case err
           (-send-user-message session text)
         (t (setf (-session-turn-futur session) nil)
            (futur-deliver-failure futur err)))
       nil))))

(cl-defmethod egent--session-cancel ((session -session))
  (when (-session-turn-futur session)
    (setf (-session-cancelling session) t)
    ;; Also discard the steering messages Claude Code didn't take in yet,
    ;; which would otherwise start a new turn.
    (futur-bind (-control session "interrupt" :cancel_queued t)
                #'ignore
                (lambda (err)
                  (egent--report-failure session "Interrupting" err)))))

(defun -set-option (session option-id value)
  "Set the option OPTION-ID of SESSION to VALUE.  Return a futur."
  (pcase option-id
    ("mode"
     (futur-let* ((_ <- (-control session "set_permission_mode" :mode value)))
       (setf (-session-mode session) value)
       (egent--refresh-menus session)))
    ("model"
     (futur-let* ((_ <- (-control session "set_model" :model value)))
       (setf (-session-model session) value)
       (-refresh-modes session)))
    ("thinking-display"
     (setf (-session-thinking-display session) value)
     (-control session "set_max_thinking_tokens"
               :max_thinking_tokens :null
               :thinking_display value))
    (_ (futur-failed (list 'error (format "Unknown option: %s" option-id))))))

(cl-defmethod egent--session-get-options ((session -session))
  (let ((model (-session-model session)))
    `(("model" (name . "Model")
       (description . "The model to use")
       (value . ,model)
       (options
        . ,(append
            (mapcar (lambda (m)
                      (let-alist m
                        `(,.value (name . ,(or .displayName .value))
                                  (description . ,.description))))
                    (-session-models session))
            ;; The current model might not be among the reported ones.
            (unless (or (null model)
                        (any (lambda (m) (equal (alist-get 'value m) model))
                             (-session-models session)))
              `((,model (name . ,model)))))))
      ("thinking-display" (name . "Thinking display")
       (description . "How Claude Code reports the model's thinking")
       (value . ,(-session-thinking-display session))
       (options . (("summarized" (name . "Summaries"))
                   ("highlights" (name . "Highlights"))
                   ("omitted" (name . "Omitted")))))
      ("mode" (name . "Permission mode")
       (description . "When Claude Code asks for permission")
       (value . ,(-session-mode session))
       (options
        . ,(mapcar (pcase-lambda (`(,id ,name ,description))
                     `(,id (name . ,name) (description . ,description)))
                   (-available-modes session)))))))

(cl-defmethod egent--session-set-options ((session -session) options)
  (named-let set ((options options))
    (pcase options
      (`((,id . ,value) . ,rest)
       (futur-let* ((_ <- (-set-option session id value)))
         (set rest))))))

(cl-defmethod egent--session-rename ((session -session) title)
  (futur-let* ((_ <- (-control session "rename_session" :title title)))
    (egent--update-title session title)))

(cl-defmethod egent--session-close ((session -session))
  (when-let* ((proc (-session-process session)))
    (when (process-live-p proc)
      (kill-process proc)
      (while (accept-process-output proc)))))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent-claude--"))
;; End:

(provide 'egent-claude)
;;; egent-claude.el ends here
