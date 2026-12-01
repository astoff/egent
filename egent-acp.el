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

(defconst -acp-protocol-version 1
  "The ACP protocol version Egent speaks.")

(cl-defstruct (-acp-session
               (:include -session)
               (:constructor -acp-session-create)
               (:copier nil))
  "A session with an ACP agent."
  (client nil :documentation "The acp.el client.")
  (capabilities nil :documentation "The agent's capabilities.")
  (auth-status nil :documentation "\
The params of the latest `auth/status_update' notification, as sent.")
  (tool-calls (make-hash-table :test #'equal) :documentation "\
Hash table from tool call ids to alists with their accumulated state."))

;;;###autoload
(defun -acp-backend (action &rest args)
  "Perform ACTION with ARGS for the ACP backend.
See `egent--backend-call'."
  (pcase action
    ('create-session (apply #'-acp-session-create args))
    ('list-sessions (apply #'-acp-list-sessions args))
    (_ (error "Unknown backend action: %s" action))))

;;;###autoload
(put 'acp 'egent-backend #'-acp-backend)

;;; Requests

(defun -acp-error-message (err)
  "Return a message describing ERR, a JSON-RPC error object."
  (let-alist err
    (let ((details (pcase .data
                     ((pred stringp) .data)
                     ((pred consp) (or (alist-get 'message .data)
                                       (alist-get 'details .data))))))
      (concat (or .message "Unknown error")
              (and (stringp details) (not (equal details .message))
                   (concat ": " details))))))

(defun -acp-request (session request)
  "Send REQUEST, as made by the acp.el constructors, to the agent of SESSION.
Return a futur of the result."
  (-acp-client-request (-acp-session-client session) request))

(defun -acp-client-request (client request)
  "Send REQUEST, as made by the acp.el constructors, with acp.el CLIENT.
Return a futur of the result."
  (futur-new
   (lambda (futur)
     (condition-case err
         (acp-send-request
          :client client
          :request request
          :on-success (lambda (result) (futur-deliver-value futur result))
          :on-failure (lambda (error)
                        (futur-deliver-failure
                         futur (list 'error (-acp-error-message error)))))
       (error (futur-deliver-failure futur err)))
     nil)))

(defun -acp-respond (session id &optional result error)
  "Respond to the agent's request ID in SESSION with RESULT or ERROR."
  (condition-case err
      (acp-send-response :client (-acp-session-client session)
                         :response `((:request-id . ,id)
                                     ,@(if error
                                           `((:error . ,error))
                                         `((:result . ,result)))))
    (error (-log "Could not respond to request %s: %S" id err))))

;;; Session state

(defun -acp-parse-modes (modes)
  "Convert the ACP MODES object to the format of `egent--session'."
  (let-alist modes
    (list :modes (mapcar (lambda (m)
                           (let-alist m (list .id .name .description)))
                         .availableModes)
          :mode .currentModeId)))

(defun -acp-parse-options (options)
  "Convert the list of ACP config OPTIONS to the format of `egent--session'."
  (mapcar (lambda (o)
            (let-alist o
              (list :id .id :name .name :category .category :type .type
                    :value .currentValue
                    :choices (-acp-option-choices .options))))
          options))

(defun -acp-option-choices (options)
  "Return the values of a config option as (VALUE . NAME) pairs.
OPTIONS is a list of values, or of groups of values."
  (mapcan (lambda (o)
            (let-alist o
              (if .group
                  (-acp-option-choices .options)
                (list (cons .value (or .name .value))))))
          options))

(defun -acp-update-session-state (session result)
  "Update SESSION from RESULT, the response to a new or loaded session."
  (let-alist result
    (apply #'-update-info session
           (append (when .modes (-acp-parse-modes .modes))
                   (when .configOptions
                     (list :options (-acp-parse-options .configOptions)))))))

(defun -acp-content-text (content)
  "Return the text of an ACP content block CONTENT."
  (let-alist content
    (pcase .type
      ("text" .text)
      ("resource_link" (format "[%s](%s)" (or .title .name .uri) .uri))
      ("resource" (or .resource.text (format "[%s]" .resource.uri)))
      (_ (format "[%s]" .type)))))

;;; Tool calls

(defun -acp-diff-string (path old new)
  "Return a diff of PATH from OLD to NEW, strings, fontified as in Diff mode.
OLD is nil for a new file."
  (require 'diff-mode)
  (let ((label (cond ((null path) "file")
                     ((file-in-directory-p path default-directory)
                      (file-relative-name path))
                     (t (abbreviate-file-name path)))))
    (with-temp-buffer
      (if (not (executable-find "diff"))
          (insert (or new ""))
        (let ((old-file (make-temp-file "egent-old"))
              (new-file (make-temp-file "egent-new")))
          (unwind-protect
              (let ((coding-system-for-write 'utf-8))
                (write-region (or old "") nil old-file nil 'silent)
                (write-region (or new "") nil new-file nil 'silent)
                (call-process "diff" nil t nil "-u"
                            "--label" (if old label "/dev/null")
                            "--label" label
                              old-file new-file))
            (delete-file old-file)
            (delete-file new-file))))
      (goto-char (point-min))
      (while (not (eobp))
        (let ((face (pcase (char-after)
                      (?+ (if (looking-at-p "\\+\\+\\+ ") 'diff-header 'diff-added))
                      (?- (if (looking-at-p "--- ") 'diff-header 'diff-removed))
                      (?@ 'diff-hunk-header))))
          (when face
            (put-text-property (point) (line-end-position) 'face face)))
        (forward-line 1))
      (string-trim-right (buffer-string)))))

(defun -acp-tool-call-body (state)
  "Return the details to show of the tool call with STATE."
  (let ((parts nil))
    (seq-doseq (item (alist-get 'content state))
      (let-alist item
        (pcase .type
          ("content" (push (-render-markdown (-acp-content-text .content)) parts))
          ("diff" (push (-acp-diff-string .path .oldText .newText) parts))
          ("terminal"
           (when-let* ((output (alist-get 'egent-terminal-output state)))
             (push (string-trim-right output) parts))))))
    (string-join (nreverse (delete "" parts)) "\n")))

(defun -acp-update-tool-call (session update)
  "Merge UPDATE, an ACP tool call or tool call update, into SESSION's state.
Then show the tool call.  Return the tool call id."
  (let* ((id (alist-get 'toolCallId update))
         (calls (-acp-session-tool-calls session))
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
      (-update-tool-call session id
                         :title .title
                         :kind .kind
                         :status .status
                         :files (-acp-tool-call-files state)
                         :body (when body-changed
                                 (-acp-tool-call-body state))))
    id))

(defun -acp-tool-call-files (state)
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

(defun -acp-handle-update (session update)
  "Handle UPDATE, the update of a session/update notification for SESSION."
  (let-alist update
    (pcase .sessionUpdate
      ("agent_message_chunk"
       (-insert-chunk session 'message (-acp-content-text .content)))
      ("agent_thought_chunk"
       (-insert-chunk session 'thought (-acp-content-text .content)))
      ("user_message_chunk"
       (-insert-chunk session 'user (-acp-content-text .content)))
      ((or "tool_call" "tool_call_update")
       (-acp-update-tool-call session update))
      ("plan"
       (-update-plan session
                     (mapcar (lambda (e)
                               (let-alist e
                                 (list :content .content :status .status
                                       :priority .priority)))
                             .entries)))
      ("available_commands_update"
       (-update-info session
                     :commands (mapcar (lambda (c)
                                         (let-alist c
                                           `(,.name (annotation . ,.input.hint)
                                                    (description . ,.description))))
                                       .availableCommands)))
      ("current_mode_update"
       (-update-info session :mode .currentModeId))
      ("config_option_update"
       (-update-info session :options (-acp-parse-options .configOptions)))
      ("usage_update"
       (-update-info session
                     :usage (list :used .used :size .size
                                  :cost (when .cost
                                          (cons .cost.amount .cost.currency)))))
      ("session_info_update"
       (when .title (-update-info session :title .title)))
      (_ (-log "Unhandled session update: %S" update)))))

(defun -acp-handle-notification (session notification)
  "Handle an incoming NOTIFICATION from the agent of SESSION."
  (let-alist notification
    ;; Agents may send updates before the response that tells us the
    ;; session id.  Each client serves one session, so accept those.
    (pcase .method
      ((and "session/update"
            (guard (member (-session-id session) (list nil .params.sessionId))))
       (-acp-handle-update session .params.update))
      ("auth/status_update"
       (setf (-acp-session-auth-status session) .params))
      (_ (-log "Unhandled notification: %S" notification)))))

(defun -acp-permission-options (options)
  "Convert the ACP permission OPTIONS for `egent--request-permission'."
  (mapcar (lambda (o)
            (let-alist o (list :id .optionId :name .name :kind .kind)))
          options))

(defun -acp-handle-request (session request)
  "Handle an incoming REQUEST from the agent of SESSION."
  (let-alist request
    (pcase .method
      ("session/request_permission"
       (let* ((id .id)
              (tool-call-id (-acp-update-tool-call session .params.toolCall))
              (title (or (alist-get 'title
                                    (gethash tool-call-id
                                             (-acp-session-tool-calls session)))
                         "Tool call")))
         (futur-bind (-request-permission session title
                                          (-acp-permission-options .params.options)
                                          tool-call-id)
                     (lambda (option-id)
                       (-acp-respond session id
                                     `((outcome . ,(if option-id
                                                       `((outcome . "selected")
                                                         (optionId . ,option-id))
                                                     '((outcome . "cancelled"))))))
                       nil))))
      ("fs/read_text_file"
       (condition-case err
           (-acp-respond session .id
                         `((content . ,(-read-text-file .params.path
                                                        .params.line
                                                        .params.limit))))
         (error (-acp-respond session .id nil
                              (acp-make-error :code -32002
                                              :message (error-message-string err))))))
      ("fs/write_text_file"
       (condition-case err
           (progn (-write-text-file .params.path .params.content)
                  (-acp-respond session .id nil))
         (error (-acp-respond session .id nil
                              (acp-make-error :code -32603
                                              :message (error-message-string err))))))
      (_
       (-acp-respond session .id nil
                     (acp-make-error :code -32601
                                     :message (format "Method not found: %s"
                                                      .method)))))))

;;; Backend protocol

(defmacro -acp-with-error-report (session &rest body)
  "Run BODY, reporting errors in the buffer of SESSION."
  (declare (indent 1) (debug t))
  (let ((err (gensym "err")))
    `(condition-case-unless-debug ,err
         (progn ,@body)
       (error
        (-log "Error handling a message: %S" ,err)
        (-notice ,session (format "Error handling a message from the agent: %s"
                                  (error-message-string ,err))
                 'egent-error)))))

(defun -acp-make-client (session)
  "Create the acp.el client of SESSION and subscribe to its messages."
  (let* ((config (cdr (-session-provider session)))
         (command (or (plist-get config :command)
                      (user-error "Provider %s has no :command"
                                  (car (-session-provider session)))))
         (buffer (-session-buffer session))
         (client (acp-make-client :command (car command)
                                  :command-params (cdr command)
                                  :environment-variables (plist-get config :environment)
                                  :context-buffer buffer)))
    (acp-subscribe-to-notifications
     :client client :buffer buffer
     :on-notification (lambda (n)
                        (-acp-with-error-report session
                          (-acp-handle-notification session n))))
    (acp-subscribe-to-requests
     :client client :buffer buffer
     :on-request (lambda (r)
                   (-acp-with-error-report session
                     (-acp-handle-request session r))))
    (acp-subscribe-to-errors
     :client client :buffer buffer
     :on-error (lambda (e) (-log "%s stderr: %s" (car (-session-provider session))
                                 (string-trim-right (or (alist-get 'message e) "")))))
    client))

(defun -acp-watch-process (session)
  "Report the termination of the agent process of SESSION."
  (when-let* ((process (map-elt (-acp-session-client session) :process)))
    (add-function :after (process-sentinel process)
                  (lambda (proc event)
                    (unless (process-live-p proc)
                      (-on-exit session event))))))

(defun -acp-configure (session)
  "Apply the initial :mode and :options of SESSION's provider configuration.
Return a futur that completes when done."
  (let* ((config (cdr (-session-provider session)))
         (mode (plist-get config :mode))
         (futur (if (and mode (not (equal mode (-session-mode session))))
                    (-session-set-mode session mode)
                  (futur-done nil))))
    (dolist (option (plist-get config :options))
      (setq futur (futur-bind futur
                              (lambda (_)
                                (-session-set-option session (car option) (cdr option))))))
    futur))

(cl-defmethod -session-start ((session -acp-session))
  (let ((default-directory (-session-directory session)))
    (setf (-acp-session-client session) (-acp-make-client session))
    (let ((initialized (-acp-request
                        session
                        (acp-make-initialize-request
                         :protocol-version -acp-protocol-version
                         :client-info '((name . "egent")
                                        (title . "Egent")
                                        (version . "0"))
                         :read-text-file-capability t
                         :write-text-file-capability t))))
      ;; The process exists once the first request is sent.
      (-acp-watch-process session)
      (futur-let* ((init <- initialized)
                   (_ (setf (-acp-session-capabilities session)
                            (alist-get 'agentCapabilities init)))
                   (new <- (if (-session-id session)
                               (-acp-load session)
                             (-acp-request
                              session
                              (acp-make-session-new-request
                               :cwd (-session-directory session)))))
                   (_ (unless (-session-id session)
                        (setf (-session-id session)
                              (alist-get 'sessionId new))))
                   (_ (-acp-update-session-state session new))
                   (_ <- (-acp-configure session)))
        t))))

(defun -acp-load (session)
  "Load the saved session of SESSION, whose id is set.
The agent replays the history of the session as updates.  Return a
futur of the response."
  (unless (eq (alist-get 'loadSession (-acp-session-capabilities session)) t)
    (error "The agent can't load sessions"))
  (futur-let* ((result <- (-acp-request
                           session
                           (acp-make-session-load-request
                            :session-id (-session-id session)
                            :cwd (-session-directory session)))))
    (-with-session session (-finalize-last-block))
    result))

;;;###autoload
(defun -acp-list-sessions (provider directory)
  "Return a futur of the sessions saved by PROVIDER in DIRECTORY."
  (let* ((config (cdr (assq provider egent-providers)))
         (command (plist-get config :command))
         (client (acp-make-client :command (car command)
                                  :command-params (cdr command)
                                  :environment-variables
                                  (plist-get config :environment))))
    (futur-bind
     (futur-let* ((init <- (-acp-client-request
                            client
                            (acp-make-initialize-request
                             :protocol-version -acp-protocol-version
                             :client-info '((name . "egent")
                                            (title . "Egent")
                                            (version . "0"))))))
       ;; The capability is an empty object, which parses as nil.
       (if (not (assq 'list (alist-get 'sessionCapabilities
                                       (alist-get 'agentCapabilities init))))
           nil
         (named-let page ((cursor nil) (sessions nil))
           (futur-let* ((result <- (-acp-client-request
                                    client
                                    (acp-make-session-list-request
                                     :cwd directory :cursor cursor)))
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

(cl-defmethod -session-prompt ((session -acp-session) text)
  (futur-let* ((result <- (-acp-request
                           session
                           (acp-make-session-prompt-request
                            :session-id (-session-id session)
                            :prompt `(((type . "text") (text . ,text)))))))
    (alist-get 'stopReason result)))

(cl-defmethod -session-cancel ((session -acp-session))
  (acp-send-notification
   :client (-acp-session-client session)
   :notification (acp-make-session-cancel-notification
                  :session-id (-session-id session))))

(cl-defmethod -session-set-mode ((session -acp-session) mode-id)
  (if (-session-modes session)
      (futur-let* ((_ <- (-acp-request session
                                       (acp-make-session-set-mode-request
                                        :session-id (-session-id session)
                                        :mode-id mode-id))))
        (-update-info session :mode mode-id))
    ;; Some agents offer modes as a config option instead.
    (let ((option (or (-option session "mode")
                      (error "This agent has no modes"))))
      (-session-set-option session (plist-get option :id) mode-id))))

(cl-defmethod -session-set-option ((session -acp-session) option-id value)
  (futur-let* ((result <- (-acp-request session
                                        (acp-make-session-set-config-option-request
                                         :session-id (-session-id session)
                                         :config-id option-id
                                         :value value))))
    (when-let* ((options (alist-get 'configOptions result)))
      (-update-info session :options (-acp-parse-options options)))))

(cl-defmethod -session-close ((session -acp-session))
  (when-let* ((client (-acp-session-client session)))
    (acp-shutdown :client client)))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent--"))
;; End:

(provide 'egent-acp)
;;; egent-acp.el ends here
