;;; egent-acp.el --- Interface to coding agents: ACP backend -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Augusto Stoffel

;; Author: Augusto Stoffel <arstoffel@gmail.com>
;; Keywords: tools, comm
;; Package-Requires: ((emacs "31.1") (futur "2.1") (acp "0.20.3"))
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
;; (https://agentclientprotocol.com), built on acp.el.  Agents are
;; configured in `egent-providers' with `:backend acp' and the
;; `:command' that starts them.

;;; Code:

(require 'acp)
(require 'egent)

(defconst -protocol-version 1
  "The ACP protocol version Egent speaks.")

(cl-defstruct (-session
               (:include egent--session)
               (:constructor -session-create)
               (:copier nil))
  "A session with an ACP agent."
  (client nil :documentation "The acp.el client.")
  (capabilities nil :documentation "The agent's capabilities.")
  (config-options nil :documentation "\
The agent's config options, a list of alists as sent in `configOptions'.")
  (auth-status nil :documentation "\
The params of the latest `auth/status_update' notification, as sent.")
  (tool-calls (make-hash-table :test #'equal) :documentation "\
Hash table from tool call ids to alists with their accumulated state."))

;;;###autoload
(defun -backend (action &rest args)
  "Perform ACTION with ARGS for the ACP backend.
See `egent--backend-call'."
  (pcase action
    ('create-session (apply #'-session-create args))
    ('list-sessions (apply #'-list-sessions args))
    (_ (error "Unknown backend action: %s" action))))

;;;###autoload
(put 'acp 'egent-backend #'-backend)

;;; Requests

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

(defun -request (session request)
  "Send REQUEST, as made by the acp.el constructors, to the agent of SESSION.
Return a futur of the result."
  (-client-request (-session-client session) request (egent--session-id session)))

(defun -client-request (client request label)
  "Send REQUEST, as made by the acp.el constructors, with acp.el CLIENT.
LABEL identifies the session in the log.  Return a futur of the result."
  (futur-new
   (lambda (futur)
     (condition-case err
         (progn
           (egent--log-debug "send %s: %S" label request)
           (acp-send-request
            :client client
            :request request
            :on-success (lambda (result)
                          (egent--log-debug "recv %s: %S" label result)
                          (futur-deliver-value futur result))
            :on-failure (lambda (error)
                          (egent--log-debug "recv %s: %S" label error)
                          (futur-deliver-failure
                           futur (list 'error (-error-message error))))))
       (t (futur-deliver-failure futur err)))
     nil)))

(defun -respond (session id &optional result error)
  "Respond to the agent's request ID in SESSION with RESULT or ERROR."
  (condition-case err
      (let ((response `((:request-id . ,id)
                        ,@(if error
                              `((:error . ,error))
                            `((:result . ,result))))))
        (egent--log-debug "send %s: %S" (egent--session-id session) response)
        (acp-send-response :client (-session-client session) :response response))
    (t (egent--log-error "Could not respond to request %s: %S" id err))))

;;; Session state

(defun -update-session-state (session result)
  "Update SESSION from RESULT, the response to a new or loaded session.
The deprecated `modes' are ignored, since agents repeat them among the
`configOptions'."
  (when-let* ((options (alist-get 'configOptions result)))
    (setf (-session-config-options session) (append options nil))))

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
         (state (gethash id calls))
         (body-changed (null state)))
    (dolist (entry update)
      (pcase entry
        (`(,(or 'sessionUpdate 'toolCallId) . ,_))
        (`(_meta . ,meta)
         ;; Some agents, such as pi-acp, stream terminal output this way.
         (when-let* ((data (map-nested-elt meta '(terminal_output data))))
           (setf (alist-get 'egent-terminal-output state)
                 (concat (alist-get 'egent-terminal-output state) data))
           (setq body-changed t)))
        (`(,key . ,value)
         (when value
           (setf (alist-get key state) value)
           (when (eq key 'content) (setq body-changed t))))))
    (puthash id state calls)
    (let-alist state
      (egent--update-tool-call session id
                               `((title . ,.title)
                                 (kind . ,.kind)
                                 (status . ,.status)
                                 (files . ,(-tool-call-files state))
                                 (content . ,(when body-changed
                                               (-tool-call-content state))))))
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

(defun -handle-update (session update)
  "Handle UPDATE, the update of a session/update notification for SESSION."
  (let-alist update
    (pcase .sessionUpdate
      ("agent_message_chunk"
       (egent--insert-chunk session 'message (-content-text .content)))
      ("agent_thought_chunk"
       (egent--insert-chunk session 'thought (-content-text .content)))
      ("user_message_chunk"
       (egent--insert-chunk session 'user (-content-text .content)))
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
       (egent--update-info session
                     :commands (mapcar (lambda (c)
                                         (let-alist c
                                           `(,.name (annotation . ,.input.hint)
                                                    (description . ,.description))))
                                       .availableCommands)))
      ("config_option_update"
       (setf (-session-config-options session) (append .configOptions nil)))
      ("usage_update"
       (egent--update-info session
                     :usage (list :used .used :size .size
                                  :cost (when .cost
                                          (cons .cost.amount .cost.currency)))))
      ("session_info_update"
       (when .title (egent--update-info session :title .title)))
      (_ (egent--log-warning "Unhandled session update: %S" update)))))

(defun -handle-notification (session notification)
  "Handle an incoming NOTIFICATION from the agent of SESSION."
  (let-alist notification
    ;; Agents may send updates before the response that tells us the
    ;; session id.  Each client serves one session, so accept those.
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

(defun -handle-request (session request)
  "Handle an incoming REQUEST from the agent of SESSION."
  (let-alist request
    (pcase .method
      ("session/request_permission"
       (let* ((id .id)
              (tool-call-id (-update-tool-call session .params.toolCall))
              (title (or (alist-get 'title
                                    (gethash tool-call-id
                                             (-session-tool-calls session)))
                         "Tool call")))
         (futur-bind (egent--request-permission
                      session
                      `((description . ,title)
                        (options . ,(mapcar (lambda (o) `((name . ,(alist-get 'name o))))
                                            .params.options)))
                      tool-call-id)
                     (lambda (name)
                       (let ((option (and name
                                          (seq-find (lambda (o)
                                                      (equal (alist-get 'name o) name))
                                                    .params.options))))
                         (-respond session id
                                   `((outcome . ,(if option
                                                     `((outcome . "selected")
                                                       (optionId . ,(alist-get 'optionId option)))
                                                   '((outcome . "cancelled")))))))
                       nil))))
      ("fs/read_text_file"
       (condition-case err
           (-respond session .id
                         `((content . ,(egent--read-text-file .params.path
                                                        .params.line
                                                        .params.limit))))
         (t (-respond session .id nil
                      (acp-make-error :code -32002
                                      :message (error-message-string err))))))
      ("fs/write_text_file"
       (condition-case err
           (progn (egent--write-text-file .params.path .params.content)
                  (-respond session .id nil))
         (t (-respond session .id nil
                      (acp-make-error :code -32603
                                      :message (error-message-string err))))))
      (_
       (-respond session .id nil
                     (acp-make-error :code -32601
                                     :message (format "Method not found: %s"
                                                      .method)))))))

;;; Backend protocol

(defmacro -with-error-report (session &rest body)
  "Run BODY, reporting errors in the buffer of SESSION."
  (declare (indent 1) (debug t))
  (let ((err (gensym "err")))
    `(condition-case-unless-debug ,err
         (progn ,@body)
       (t
        (egent--log-error "Error handling a message: %S" ,err)
        (egent--notice ,session (format "Error handling a message from the agent: %s"
                                  (error-message-string ,err))
                 'egent-error)))))

(defun -provider-command (provider)
  "Return the command line to start the agent of PROVIDER.
PROVIDER is an element of `egent-providers', (NAME . PLIST)."
  (let ((config (cdr provider)))
    (egent--expand-command (plist-get config :wrapper)
                           (or (plist-get config :command)
                               (user-error "Provider %s has no :command"
                                           (car provider)))
                           nil)))

(defun -make-client (session)
  "Create the acp.el client of SESSION and subscribe to its messages."
  (let* ((command (-provider-command (egent--session-provider session)))
         (buffer (egent--session-buffer session))
         (client (acp-make-client :command (car command)
                                  :command-params (cdr command)
                                  :context-buffer buffer)))
    (acp-subscribe-to-notifications
     :client client :buffer buffer
     :on-notification (lambda (n)
                        (egent--log-debug "recv %s: %S" (egent--session-id session) n)
                        (-with-error-report session
                          (-handle-notification session n))))
    (acp-subscribe-to-requests
     :client client :buffer buffer
     :on-request (lambda (r)
                   (egent--log-debug "recv %s: %S" (egent--session-id session) r)
                   (-with-error-report session
                     (-handle-request session r))))
    (acp-subscribe-to-errors
     :client client :buffer buffer
     :on-error (lambda (e) (egent--log-info "stderr %s: %s"
                                            (egent--session-id session)
                                            (string-trim-right
                                             (or (alist-get 'message e) "")))))
    client))

(defun -watch-process (session)
  "Report the termination of the agent process of SESSION."
  (when-let* ((process (map-elt (-session-client session) :process)))
    (add-function :after (process-sentinel process)
                  (lambda (proc event)
                    (unless (process-live-p proc)
                      (egent--on-exit session event))))))

(defun -configure (session)
  "Apply the initial :mode and :options of SESSION's provider configuration.
Return a futur that completes when done."
  (let* ((config (cdr (egent--session-provider session)))
         (mode (plist-get config :mode)))
    (egent--session-set-options
     session
     (append (when mode (list (cons "mode" mode)))
             (plist-get config :options)))))

;; acp.el has no constructor for this request.
(defun -set-title (session title)
  "Tell the agent of SESSION that its title is TITLE, a string.
Return a futur of the response.  Signal a `user-error' if the agent
doesn't support setting titles."
  (unless (let-alist (-session-capabilities session)
            (assq 'title .sessionCapabilities))
    (user-error "This agent can't set session titles"))
  (-request session
            `((:method . "session/set_title")
              (:params . ((sessionId . ,(egent--session-id session))
                          (title . ,title))))))

(cl-defmethod egent--session-start ((session -session))
  (let ((default-directory (egent--session-directory session))
        (title (egent--session-title session)))
    (setf (-session-client session) (-make-client session))
    (let ((initialized (-request
                        session
                        (acp-make-initialize-request
                         :protocol-version -protocol-version
                         :client-info '((name . "egent")
                                        (title . "Egent")
                                        (version . "0"))
                         :read-text-file-capability t
                         :write-text-file-capability t))))
      ;; The process exists once the first request is sent.
      (-watch-process session)
      (futur-let* ((init <- initialized)
                   (_ (setf (-session-capabilities session)
                            (alist-get 'agentCapabilities init)))
                   (resuming (and (egent--session-id session) t))
                   (new <- (if resuming
                               (-load session)
                             (-request
                              session
                              (acp-make-session-new-request
                               :cwd (egent--session-directory session)))))
                   (_ (unless (egent--session-id session)
                        (setf (egent--session-id session)
                              (alist-get 'sessionId new))))
                   (_ (-update-session-state session new))
                   (_ <- (if (and (not resuming) title
                                  (let-alist (-session-capabilities session)
                                    (assq 'title .sessionCapabilities)))
                             (egent--session-rename session title)
                           (futur-done nil)))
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
                           (acp-make-session-load-request
                            :session-id (egent--session-id session)
                            :cwd (egent--session-directory session)))))
    (egent--with-session-buffer session (egent--finalize-last-block))
    result))

;;;###autoload
(defun -list-sessions (provider directory)
  "Return a futur of the sessions saved by PROVIDER in DIRECTORY."
  (let* ((command (-provider-command (assq provider egent-providers)))
         (client (acp-make-client :command (car command)
                                  :command-params (cdr command))))
    (futur-bind
     (futur-let* ((init <- (-client-request
                            client
                            (acp-make-initialize-request
                             :protocol-version -protocol-version
                             :client-info '((name . "egent")
                                            (title . "Egent")
                                            (version . "0")))
                            provider)))
       ;; The capability is an empty object, which parses as nil.
       (if (not (assq 'list (alist-get 'sessionCapabilities
                                       (alist-get 'agentCapabilities init))))
           nil
         (named-let page ((cursor nil) (sessions nil))
           (futur-let* ((result <- (-client-request
                                    client
                                    (acp-make-session-list-request
                                     :cwd directory :cursor cursor)
                                    provider))
                        (sessions
                         (append sessions
                                 (mapcar (lambda (s)
                                           (let-alist s
                                             (list :id .sessionId :title .title
                                                   :directory .cwd
                                                   :updated .updatedAt)))
                                         (alist-get 'sessions result)))))
             (if-let* ((next (alist-get 'nextCursor result)))
                 (page next sessions)
               sessions)))))
     (lambda (sessions)
       (acp-shutdown :client client)
       sessions)
     (lambda (err)
       (acp-shutdown :client client)
       (futur-failed err)))))

(cl-defmethod egent--session-send-message ((session -session) text)
  (futur-let* ((result <- (-request
                           session
                           (acp-make-session-prompt-request
                            :session-id (egent--session-id session)
                            :prompt `(((type . "text") (text . ,text)))))))
    (alist-get 'stopReason result)))

(cl-defmethod egent--session-cancel ((session -session))
  (let ((notification (acp-make-session-cancel-notification
                       :session-id (egent--session-id session))))
    (egent--log-debug "send %s: %S" (egent--session-id session) notification)
    (acp-send-notification :client (-session-client session)
                           :notification notification)))

(cl-defmethod egent--session-rename ((session -session) title)
  (futur-let* ((_ <- (-set-title session title)))
    (egent--update-info session :title title)))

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
  (seq-find (lambda (o) (member id (list (-option-id o) (alist-get 'id o))))
            (-session-config-options session)))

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
                              (if (eq .currentValue :false) "false" "true")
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
  (let ((futur (futur-done nil)))
    (pcase-dolist (`(,id . ,value) options)
      (setq futur
            (futur-bind
             futur
             (lambda (_)
               (let ((option (or (-find-option session id)
                                 (error "Unknown option: %s" id))))
                 (futur-let* ((result <- (-request
                                          session
                                          (acp-make-session-set-config-option-request
                                           :session-id (egent--session-id session)
                                           :config-id (alist-get 'id option)
                                           :value (-setting-value option value)))))
                   (when-let* ((options (alist-get 'configOptions result)))
                     (setf (-session-config-options session)
                           (append options nil)))))))))
    futur))

(cl-defmethod egent--session-close ((session -session))
  (when-let* ((client (-session-client session)))
    (acp-shutdown :client client)))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent-acp--"))
;; End:

(provide 'egent-acp)
;;; egent-acp.el ends here
