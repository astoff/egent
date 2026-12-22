;;; egent-acp.el --- Interface to coding agents: ACP backend -*- lexical-binding: t; -*-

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

;; A Egent backend for agents speaking the Agent Client Protocol
;; (https://agentclientprotocol.com).  Agents are configured in
;; `egent-providers' with `:backend acp' and the `:command' that
;; starts them.

;;; Code:

(require 'egent)

(defconst -protocol-version 1
  "The ACP protocol version Egent speaks.")

(cl-defstruct (-session
               (:include egent--session)
               (:constructor -session-create)
               (:copier nil))
  "A session with an ACP agent."
  (process nil :documentation "The agent process.")
  (requests (make-hash-table :test #'equal) :documentation "\
Hash table from ids of requests we sent to futurs of the response.")
  (request-count 0 :documentation "Number of requests sent.")
  (capabilities nil :documentation "The agent's capabilities.")
  (config-options nil :documentation "\
The agent's config options, a list of alists as sent in `configOptions'.")
  (auth-status nil :documentation "\
The params of the latest `auth/status_update' notification, as sent.")
  (tool-calls (make-hash-table :test #'equal) :documentation "\
Hash table from tool call ids to alists with their accumulated state.")
  (chunk nil :documentation "\
The message the latest chunks belong to, as a list (KIND ID CHUNKS), or
nil if the next chunk starts a message.  CHUNKS is the list of the
chunks so far, latest first, but only while starting, cf.
`egent-acp--add-chunk'."))

;;; JSON-RPC

(defun -send (session object)
  "Send OBJECT, as JSON on a line, to the process of SESSION."
  (let ((proc (-session-process session)))
    (let ((line (json-serialize `((jsonrpc . "2.0") ,@object))))
      (egent--log-debug "send %s: %s" (egent--session-id session) line)
      (process-send-string proc line)
      (process-send-string proc "\n"))))

(defun -error-message (err)
  "Return a message describing ERR, a JSON-RPC error object."
  (let-alist err
    (let ((details (pcase .data
                     ((pred stringp) .data)
                     ((pred consp) (or (alist-get 'message .data)
                                       (alist-get 'details .data))))))
      (concat (or .message "Unknown error")
              (and (stringp details) (not (equal details .message))
                   (concat ": " details))))))

(defun -request (session method params)
  "Send the request METHOD with PARAMS, an alist, to the agent of SESSION.
Return a futur of the result."
  (futur-new
   (lambda (futur)
     (let ((id (incf (-session-request-count session))))
       (condition-case err
           (progn
             (puthash id futur (-session-requests session))
             (-send session `((id . ,id) (method . ,method) (params . ,params))))
         (t (remhash id (-session-requests session))
            (futur-deliver-failure futur err))))
     nil)))

(defun -notify (session method params)
  "Send the notification METHOD with PARAMS, an alist, to the agent of SESSION."
  (-send session `((method . ,method) (params . ,params))))

(defun -respond (session id &optional result error)
  "Respond to the agent's request ID in SESSION with RESULT or ERROR.
ERROR is an alist with `code' and `message'."
  (condition-case err
      (-send session `((id . ,id)
                       ,@(if error
                             `((error . ,error))
                           `((result . ,result)))))
    (t (egent--log-error "Could not respond to request %s: %S" id err))))

(defun -handle-frame (session frame)
  "Handle FRAME, a JSON-RPC message that the agent of SESSION sent."
  (let-alist frame
    (cond
     ((and .method (assq 'id frame))
      (egent--with-session-buffer session
        (-handle-request session frame)))
     (.method
      (egent--with-session-buffer session
        (-handle-notification session frame)))
     ((assq 'id frame)
      (if-let* ((futur (gethash .id (-session-requests session))))
          (progn
            (remhash .id (-session-requests session))
            (if .error
                (futur-deliver-failure futur (list 'error (-error-message .error)))
              (futur-deliver-value futur .result)))
        (egent--log-warning "Response to an unknown request: %S" frame)))
     (t (egent--log-warning "Unrecognized message: %S" frame)))))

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

(defun -start-process (session command)
  "Start the agent COMMAND, a list of strings, as the process of SESSION."
  (let ((buffer (generate-new-buffer " *egent-acp*")))
    (egent--log-info "Starting %S" command)
    (with-current-buffer buffer
      (setq-local buffer-undo-list t))
    (setf (-session-process session)
          ;; Standard error is mixed into the output.
          (make-process :name "egent-acp"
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
    (unless (eq (egent--session-status session) 'dead)
      (maphash (lambda (_ futur)
                 (futur-deliver-failure futur (list 'error "The agent terminated")))
               (-session-requests session)))
    (clrhash (-session-requests session))
    (egent--on-exit session (if (string-empty-p (or stderr ""))
                                event
                              (concat (string-trim event) ": " stderr)))))

(defun -initialize-params ()
  "Return the params of the initialize request."
  `((protocolVersion . ,-protocol-version)
    (clientInfo . ((name . "egent") (title . "Egent") (version . "0")))
    (clientCapabilities . ((fs . ((readTextFile . t) (writeTextFile . t)))))))

(defun -session-supports-p (session capability)
  "Return non-nil if the agent of SESSION has the session CAPABILITY.
CAPABILITY is a symbol, a key of `sessionCapabilities'.  A capability
without parameters is an empty object, which parses as nil, so this
tests for the presence of the key."
  ;; We parse JSON mapping empty objects, null and false all to the
  ;; Lisp value nil.  In ACP, a key whose value is `{}' is a flag, as
  ;; in the capability `sessionCapabilities.list', so capabilities are
  ;; tested for with `assq'.
  (assq capability (alist-get 'sessionCapabilities
                              (-session-capabilities session))))

;;; Session state

(defun -update-session-state (session result)
  "Update SESSION from RESULT, the response to a new or loaded session.
The deprecated `modes' are ignored, since agents repeat them among the
`configOptions'."
  (when-let* ((options (alist-get 'configOptions result)))
    (setf (-session-config-options session) (append options nil))
    (egent--refresh-session-menus session)))

(defun -content-text (content)
  "Return the text of an ACP content block CONTENT."
  (let-alist content
    (pcase .type
      ("text" .text)
      ("resource_link" (format "[%s](%s)" (or .title .name .uri) .uri))
      ("resource" (or .resource.text (format "[%s]" .resource.uri)))
      (_ (format "[%s]" .type)))))

;;; Tool calls

(defun -tool-call-content (state)
  "Return the details to show of the tool call with STATE.
The result is a list of items, as in `egent--update-tool-call'."
  (let ((items nil))
    (seq-doseq (item (alist-get 'content state))
      (let-alist item
        (pcase .type
          ("content"
           (push (list :type 'markdown :text (-content-text .content))
                 items))
          ("diff"
           (push (list :type 'diff :path .path :old .oldText :new .newText)
                 items))
          ("terminal"
           (when-let* ((output (alist-get 'egent-terminal-output state)))
             (push (list :type 'text :text output) items))))))
    (nreverse items)))

(defun -update-tool-call (session update)
  "Merge UPDATE, an ACP tool call or tool call update, into SESSION's state.
Then show the tool call.  Return the tool call id."
  (let* ((id (alist-get 'toolCallId update))
         (calls (-session-tool-calls session))
         (state (gethash id calls)))
    (dolist (entry update)
      (pcase entry
        (`(,(or 'sessionUpdate 'toolCallId) . ,_))
        (`(_meta . ,meta)
         ;; Some agents, such as pi-acp, stream terminal output this way.
         (when-let* ((data (let-alist meta .terminal_output.data)))
           (setf (alist-get 'egent-terminal-output state)
                 (concat (alist-get 'egent-terminal-output state) data))))
        (`(,key . ,value)
         (when value
           (setf (alist-get key state) value)))))
    (puthash id state calls)
    (let-alist state
      (egent--update-tool-call session id
                               `((title . ,.title)
                                 (kind . ,.kind)
                                 (status . ,.status)
                                 (files . ,(-tool-call-files state))
                                 (content . ,(-tool-call-content state)))))
    id))

(defun -tool-call-files (state)
  "Return the files affected by the tool call with STATE."
  (let ((files nil))
    (seq-doseq (location (alist-get 'locations state))
      (when-let* ((path (alist-get 'path location)))
        (push path files)))
    (seq-doseq (item (alist-get 'content state))
      (when-let* (((equal (alist-get 'type item) "diff"))
                  (path (alist-get 'path item)))
        (push path files)))
    (delete-dups files)))

;;; Incoming messages

(defun -end-message (session)
  "End the message the latest chunks of SESSION belong to, if any.
While starting, when the agent replays a saved session, this shows the
message, which was accumulated."
  (when-let* ((chunk (-session-chunk session)))
    (setf (-session-chunk session) nil)
    (when (eq (egent--session-status session) 'starting)
      (pcase-let ((`(,kind ,id ,chunks) chunk))
        (egent--update-message session id kind
                               (string-join (nreverse chunks)) t)))))

(defun -add-chunk (session kind text message-id)
  "Handle TEXT, a chunk of a message of KIND, in SESSION.
KIND is `message', `thought' or `user'.  MESSAGE-ID is the id the agent
gave to the message, or nil.  A chunk continues the previous message if
it is of the same kind and does not have another id.  While starting,
which is when the agent replays a saved session, messages are shown
whole, once they end.  Otherwise, they are shown as
they come."
  (let ((chunk (-session-chunk session)))
    (unless (and chunk
                 (eq (car chunk) kind)
                 (or (null message-id) (equal message-id (cadr chunk))))
      (-end-message session)
      (setq chunk (list kind
                        (or message-id (random cl-most-positive-float))
                        nil))
      (setf (-session-chunk session) chunk))
    (if (eq (egent--session-status session) 'starting)
        (push text (nth 2 chunk))
      (egent--insert-chunk session kind text (cadr chunk)))))

(defun -handle-update (session update)
  "Handle UPDATE, the update of a session/update notification for SESSION."
  (let-alist update
    (unless (member .sessionUpdate '("agent_message_chunk"
                                     "agent_thought_chunk"
                                     "user_message_chunk"))
      (-end-message session))
    (pcase .sessionUpdate
      ("agent_message_chunk"
       (-add-chunk session 'message (-content-text .content) .messageId))
      ("agent_thought_chunk"
       (-add-chunk session 'thought (-content-text .content) .messageId))
      ("user_message_chunk"
       (-add-chunk session 'user (-content-text .content) .messageId))
      ((or "tool_call" "tool_call_update")
       (-update-tool-call session update))
      ("plan"
       (egent--update-plan session
                     (mapcar (lambda (e)
                               (let-alist e
                                 (list :content .content :status .status
                                       :priority .priority)))
                             .entries)))
      ("available_commands_update"
       (setf (-session-commands session)
             (mapcar (lambda (c)
                       (let-alist c
                         `(,.name (annotation . ,.input.hint)
                                  (description . ,.description))))
                     .availableCommands))
       (egent--refresh-session-menus session))
      ("config_option_update"
       (setf (-session-config-options session) (append .configOptions nil))
       (egent--refresh-session-menus session))
      ("usage_update"
       (setf (-session-token-usage session)
             (when (and .used .size) (cons .used .size))
             (-session-token-cost session)
             (when .cost (cons .cost.amount .cost.currency)))
       (egent--refresh-session-menus session))
      ("session_info_update"
       (when .title (egent--update-title session .title)))
      (_ (egent--log-warning "Unhandled session update: %S" update)))))

(defun -handle-notification (session notification)
  "Handle an incoming NOTIFICATION from the agent of SESSION."
  (let-alist notification
    ;; Agents may send updates before the response that tells us the
    ;; session id.  Each process serves one session, so accept those.
    (pcase .method
      ((and "session/update"
            (guard (member (egent--session-id session) (list nil .params.sessionId))))
       (-handle-update session .params.update))
      ("auth/status_update"
       (setf (-session-auth-status session) .params))
      ;; claude-agent-acp's interim version of the above, with the same
      ;; information.
      ("_auth/status_update")
      (_ (egent--log-warning "Unhandled notification: %S" notification)))))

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
      (error "%s has unsaved changes in Emacs" file))
    (make-directory (file-name-directory (expand-file-name file)) t)
    (let ((coding-system-for-write 'utf-8))
      (write-region content nil file nil 'silent))
    (when buffer
      (with-current-buffer buffer
        (revert-buffer t t t)))))

(defun -handle-request (session request)
  "Handle an incoming REQUEST from the agent of SESSION."
  (let-alist request
    (pcase .method
      ("session/request_permission"
       (futur-let*
           ((id .id)
            (tool-call-id (-update-tool-call session .params.toolCall))
            (title (or (alist-get 'title
                                  (gethash tool-call-id
                                           (-session-tool-calls session)))
                       "Tool call"))
            (block (egent--insert-permission-block
                    `((id permission . ,id)
                      (description . ,title)
                      (options . ,(mapcar (lambda (o)
                                            `((name . ,(alist-get 'name o))))
                                          .params.options))
                      (tool-call . ,tool-call-id))))
            (name <- (egent--register-elicitation block)))
         (let ((option (and name
                            (seq-find (lambda (o)
                                        (equal (alist-get 'name o) name))
                                      .params.options))))
           (-respond session id
                     `((outcome . ,(if option
                                       `((outcome . "selected")
                                         (optionId . ,(alist-get 'optionId option)))
                                     '((outcome . "cancelled")))))))
         nil))
      ("fs/read_text_file"
       (condition-case err
           (-respond session .id
                         `((content . ,(-read-text-file .params.path
                                                        .params.line
                                                        .params.limit))))
         (t (-respond session .id nil
                      `((code . -32002)
                        (message . ,(error-message-string err)))))))
      ("fs/write_text_file"
       (condition-case err
           (progn (-write-text-file .params.path .params.content)
                  (-respond session .id nil))
         (t (-respond session .id nil
                      `((code . -32603)
                        (message . ,(error-message-string err)))))))
      (_
       (-respond session .id nil
                     `((code . -32601)
                       (message . ,(format "Method not found: %s" .method))))))))

;;; Backend protocol

(defun -provider-command (provider)
  "Return the command line to start the agent of PROVIDER.
PROVIDER is an element of `egent-providers', (NAME . PLIST)."
  (let ((config (cdr provider)))
    (egent--expand-command (plist-get config :wrapper)
                           (or (plist-get config :command)
                               (user-error "Provider %s has no :command"
                                           (car provider)))
                           nil)))

(defun -configure (session)
  "Apply the initial :options of SESSION's provider configuration.
Return a futur that completes when done."
  (egent--session-set-options
   session
   (plist-get (cdr (egent--session-provider session)) :options)))

(defun -set-title (session title)
  "Tell the agent of SESSION that its title is TITLE, a string.
Return a futur of the response.  Signal a `user-error' if the agent
doesn't support setting titles."
  (unless (-session-supports-p session 'title)
    (user-error "This agent can't set session titles"))
  (-request session "session/set_title"
            `((sessionId . ,(egent--session-id session))
              (title . ,title))))

(cl-defmethod egent--session-start ((session -session))
  (let ((default-directory (egent--session-directory session))
        (title (-session-title session)))
    (-start-process session (-provider-command (egent--session-provider session)))
    (let ((initialized (-request session "initialize" (-initialize-params))))
      (futur-let* ((init <- initialized)
                   (_ (setf (-session-capabilities session)
                            (alist-get 'agentCapabilities init)))
                   (resuming (and (egent--session-id session) t))
                   (new <- (if resuming
                               (-load session)
                             (-request
                              session "session/new"
                              `((cwd . ,(directory-file-name
                                       (expand-file-name
                                        (egent--session-directory session))))
                                (mcpServers . [])))))
                   (_ (unless (egent--session-id session)
                        (setf (egent--session-id session)
                              (alist-get 'sessionId new))))
                   (_ (-update-session-state session new))
                   (_ <- (and (not resuming) title
                              (-session-supports-p session 'title)
                              (egent--session-rename session title)))
                   (_ <- (-configure session)))
        t))))

(defun -load (session)
  "Load the saved session of SESSION, whose id is set.
The agent replays the history of the session as updates.  Return a
futur of the response."
  (unless (eq (alist-get 'loadSession (-session-capabilities session)) t)
    (error "The agent can't load sessions"))
  (futur-let* ((result <- (-request
                           session
                           "session/load"
                           `((sessionId . ,(egent--session-id session))
                             (cwd . ,(directory-file-name
                                 (expand-file-name
                                  (egent--session-directory session))))
                             (mcpServers . [])))))
    (-end-message session)
    result))

(cl-defmethod egent--list-sessions ((_ (eql 'acp)) provider directory)
  (futur-let*
      (;; A session that is not shown anywhere, for the connection.
       (session (-session-create :provider provider))
       (_ (-start-process session (-provider-command provider)))
       (init <- (-request session "initialize" (-initialize-params)))
       (_ (setf (-session-capabilities session)
                (alist-get 'agentCapabilities init)))
       (sessions nil)
       (_ <- (when (-session-supports-p session 'list)
               (named-let recur ((cursor nil))
                 (futur-let*
                  ((result <- (-request
                               session "session/list"
                               (append
                                (when directory
                                  `((cwd . ,(directory-file-name
                                             (expand-file-name directory)))))
                                (when cursor
                                  `((cursor . ,cursor)))))))
                  (cl-callf nconc sessions
                    (mapcar (lambda (s)
                              (let-alist s
                                `((id . ,.sessionId) (title . ,.title)
                                        (directory . ,.cwd)
                                        (updated . ,.updatedAt))))
                            (alist-get 'sessions result)))
                  (when-let* ((next (alist-get 'nextCursor result)))
                    (recur next)))))))
    :on-error (lambda (err)
                (egent--session-close session)
                (futur-failed err))
    (egent--session-close session)
    sessions))

(cl-defmethod egent--fork-session ((_ (eql 'acp)) provider session-id fork-point)
  "Fork SESSION-ID, saved by PROVIDER.
The value is an alist with keys `id' and `directory'.  ACP can only
duplicate sessions, so FORK-POINT must be nil, and the agent must have
the capability `session.fork'.  The agent doesn't say how it titles the
fork.  The request needs the directory of the original, which the
agent lists for the session."
  (when fork-point
    (user-error "ACP agents can only duplicate sessions, not fork them at a message"))
  (futur-let*
      (;; A session that is not shown anywhere, for the connection.
       (session (-session-create :provider provider))
       (sessions <- (egent--list-sessions 'acp provider nil))
       (directory (or (alist-get 'directory
                                 (seq-find (lambda (saved)
                                             (equal (alist-get 'id saved)
                                                    session-id))
                                           sessions))
                      (user-error "Cannot find the directory of session %s"
                                  session-id)))
       (_ (-start-process session (-provider-command provider)))
       (init <- (-request session "initialize" (-initialize-params)))
       (_ (setf (-session-capabilities session)
                (alist-get 'agentCapabilities init)))
       (result <- (if (-session-supports-p session 'fork)
                      (-request session "session/fork"
                                `((sessionId . ,session-id)
                                  (cwd . ,(directory-file-name
                                           (expand-file-name directory)))
                                  (mcpServers . [])))
                    (futur-failed
                     '(user-error "This agent can't fork sessions")))))
    :on-error (lambda (err)
                (egent--session-close session)
                (futur-failed err))
    (egent--session-close session)
    `((id . ,(alist-get 'sessionId result))
      (directory . ,directory))))

(cl-defmethod egent--session-send-message ((session -session) text)
  (when (egent--session-turn session)
    (user-error "This backend does not support steering"))
  (-end-message session)
  (futur-let* ((result <- (-request
                           session "session/prompt"
                           `((sessionId . ,(egent--session-id session))
                             (prompt . [((type . "text") (text . ,text))])))))
    (-end-message session)
    (alist-get 'stopReason result)))

(cl-defmethod egent--session-cancel ((session -session))
  (-notify session "session/cancel"
           `((sessionId . ,(egent--session-id session)))))

(cl-defmethod egent--session-rename ((session -session) title)
  (futur-let* ((_ <- (-set-title session title)))
    (egent--update-title session title)))

(defun -option-id (option)
  "Return the id Egent uses for the config OPTION.
Options in the categories mode, model and thought level get the
special ids \"mode\", \"model\" and \"effort\"."
  (pcase (alist-get 'category option)
    ("mode" "mode")
    ("model" "model")
    ("thought_level" "effort")
    (_ (alist-get 'id option))))

(defun -find-option (session id)
  "Return the config option of SESSION with Egent id or ACP id ID."
  (car (any (lambda (o) (member id (list (-option-id o) (alist-get 'id o))))
            (-session-config-options session))))

(defun -setting-value (option value)
  "Return VALUE, a value id of the config OPTION, as the agent expects it."
  (if (and (equal (alist-get 'type option) "boolean") (stringp value))
      (if (equal value "true") t :false)
    value))

(cl-defmethod egent--session-get-options ((session -session))
  (mapcar
   (lambda (option)
     (let-alist option
       (let ((boolean (equal .type "boolean")))
         `(,(-option-id option) (name . ,.name)
                (description . ,.description)
                (value . ,(if boolean
                              (if .currentValue "true" "false")
                            .currentValue))
                (options
                 . ,(if boolean
                        '(("true" (name . "on"))
                          ("false" (name . "off")))
                      (-setting-choices .options)))))))
   (-session-config-options session)))

(defun -setting-choices (options)
  "Return the values of a config option as in `egent--session-get-options'.
OPTIONS is a list of values, or of groups of values."
  (mapcan (lambda (o)
            (let-alist o
              (if .group
                  (-setting-choices .options)
                `((,.value (name . ,(or .name .value))
                           (description . ,.description))))))
          options))

(cl-defmethod egent--session-set-options ((session -session) options)
  (named-let set ((options options))
    (pcase options
      (`((,id . ,value) . ,rest)
       (let ((option (or (-find-option session id)
                         (error "Unknown option: %s" id))))
         (futur-let* ((result <- (-request
                                  session "session/set_config_option"
                                  `((sessionId . ,(egent--session-id session))
                                    (configId . ,(alist-get 'id option))
                                    (value . ,(-setting-value option value))))))
           (when-let* ((options (alist-get 'configOptions result)))
             (setf (-session-config-options session) (append options nil))
             (egent--refresh-session-menus session))
           (set rest)))))))

(cl-defmethod egent--session-close ((session -session))
  ;; Dead means closed on purpose, see `-on-exit'.  Don't wait for the
  ;; process: this may run in a futur continuation, which is not in the
  ;; thread that owns the process.
  (setf (egent--session-status session) 'dead)
  (when-let* ((proc (-session-process session)))
    (when (process-live-p proc)
      (kill-process proc))))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent-acp--"))
;; End:

(provide 'egent-acp)
;;; egent-acp.el ends here
