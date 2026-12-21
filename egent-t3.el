;;; egent-t3.el --- Interface to coding agents: T3 backend -*- lexical-binding: t; -*-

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

;; A Egent backend for T3 Code.  A session is a T3 thread, driven
;; through the MCP endpoint of the server, `egent-t3-url'.  The first
;; connection asks to approve Emacs in a web browser.
;;
;; Configure a provider in `egent-providers' with `:backend t3'.  The
;; following properties are recognized, besides `:options'
;; (see `egent-providers'):
;;
;;   :provider  the provider instance id, such as "claudeAgent"
;;
;; The modes of a session are T3's interaction modes, and its config
;; options are the provider, the model, the model's options and the
;; runtime mode.  The modes and the runtime mode can only be chosen
;; before the first prompt, which creates the thread.
;;
;; `egent-list-sessions' lists the threads of the server, which can
;; be opened in a session from there.
;;
;; The server offers no streaming: the thread is polled while a
;; prompt turn is in progress, and less often otherwise.  Tool use
;; approvals cannot be given over MCP, so approve them in the web UI.

;;; Code:

(require 'egent)
(require 'url)

(defgroup egent-t3 nil
  "Egent backend for T3 Code."
  :group 'egent
  :prefix "egent-t3-")

(defcustom egent-t3-url "http://localhost:3773/mcp"
  "URL of the MCP endpoint of the T3 Code server."
  :type 'string)

(defcustom egent-t3-state-file (locate-user-emacs-file "egent-t3.eld")
  "File to save the OAuth client registration and access token in.
If nil, keep them in memory only."
  :type '(choice file (const :tag "Don't save" nil)))

(defcustom egent-t3-oauth-scopes '("orchestration:read" "orchestration:operate")
  "OAuth scopes to request when authorizing Emacs."
  :type '(repeat string))

(defcustom egent-t3-poll-interval 1
  "Seconds to wait between checks of a thread during a prompt turn."
  :type 'number)

(defcustom egent-t3-idle-poll-interval 5
  "Seconds between checks of an idle thread for activity from elsewhere.
If nil, don't check idle threads."
  :type '(choice number (const :tag "Never" nil)))

(defcustom egent-t3-create-projects t
  "Whether to register a T3 project for directories not in any project.
If nil, starting a session outside of a T3 project fails."
  :type 'boolean)

(defconst -runtime-modes
  '(("approval-required" . "Approval required")
    ("auto-accept-edits" . "Accept edits")
    ("auto" . "Auto")
    ("full-access" . "Full access"))
  "T3's runtime modes and their names.")

(defconst -interaction-modes
  '(("default" "Default" nil)
    ("plan" "Plan" "Propose a plan before making changes"))
  "T3's interaction modes, as in the `modes' slot of `egent--session'.")

(defconst -item-labels
  '(("command_execution" . "Command")
    ("file_change" . "File change")
    ("file_search" . "File search")
    ("web_search" . "Web search")
    ("dynamic_tool" . "Tool")
    ("todo_list" . "Todo")
    ("proposed_plan" . "Plan")
    ("subagent" . "Subagent"))
  "Labels of the timeline items shown as tool calls.")

(cl-defstruct (-session
               (:include egent--session)
               (:constructor -session-create)
               (:copier nil))
  "A session backed by a T3 thread."
  (project-id nil :documentation "Id of the project of the thread.")
  (interaction-mode nil :documentation "\
Id of the interaction mode, or nil for the default.")
  (capabilities nil :documentation "The server's orchestrator capabilities.")
  (instance nil :documentation "The selected provider instance id.")
  (model nil :documentation "The selected model id.")
  (model-options nil :documentation "\
Alist (ID . VALUE) of the model options set explicitly.")
  (runtime-mode nil :documentation "The runtime mode, or nil for the default.")
  (position -1 :documentation "\
Timeline position up to which all items are displayed in final form.")
  (items (make-hash-table :test #'equal) :documentation "\
Hash table from ids of displayed items to their last displayed state.")
  (sent nil :documentation "\
Texts of prompts sent from Emacs whose user messages are not yet seen.")
  (latest-run nil :documentation "Id of the latest run seen.")
  (run nil :documentation "Id of the run of the current prompt turn, if known.")
  (polling nil :documentation "Non-nil while the thread is being read.")
  (timer nil :documentation "Timer of the idle polling."))

;;;###autoload
(defun -backend (action &rest args)
  "Perform ACTION with ARGS for the T3 backend.
See `egent--backend-call'."
  (pcase action
    ('create-session (apply #'-session-create args))
    ('list-sessions (apply #'-list-sessions args))
    ('fork-session (apply #'-fork-session args))
    (_ (error "Unknown backend action: %s" action))))

;;;###autoload
(put 't3 'egent-backend #'-backend)

;;; Persistent state

(defvar -state nil
  "Alist mapping endpoint URLs to plists of saved data.
The keys of the plists are `:oauth-metadata', `:client-id' and `:token'.")

(defvar -current nil
  "The current connection, as a cons (URL . FUTUR), or nil.
FUTUR is a futur of a `-connection'.")

(defun -state-get (prop)
  "Get PROP of the saved state for `egent-t3-url'."
  (when (and (not -state) egent-t3-state-file
             (file-readable-p egent-t3-state-file))
    (setq -state (with-temp-buffer
                      (insert-file-contents egent-t3-state-file)
                      (read (current-buffer)))))
  (plist-get (cdr (assoc egent-t3-url -state)) prop))

(defun -state-put (prop value)
  "Set PROP of the saved state for `egent-t3-url' to VALUE, and save it."
  (setf (alist-get egent-t3-url -state nil nil #'equal)
        (plist-put (cdr (assoc egent-t3-url -state))
                   prop value))
  (when egent-t3-state-file
    (with-file-modes #o600
      (with-temp-file egent-t3-state-file
        (let ((print-length nil) (print-level nil))
          (prin1 -state (current-buffer)))))))

;;; HTTP

(defvar url-http-end-of-headers)
(defvar url-http-response-status)

(defun -http (method url &optional headers data accept)
  "Make an HTTP request with METHOD to URL, sending HEADERS and DATA.
HEADERS is an alist and DATA a unibyte string or nil.  ACCEPT is the
Accept header, by default \"application/json\".  Return a futur of a
list (STATUS HEADERS BODY), where HEADERS is the header part of the
response and BODY the decoded body, both strings.  The request is made
from the main thread, which must own the network processes."
  (futur-new
   (lambda (futur)
     (run-at-time
      0 nil
      (lambda ()
        (condition-case err
            (let ((url-request-method method)
                  (url-request-extra-headers headers)
                  (url-request-data data)
                  (url-mime-accept-string (or accept "application/json")))
              (url-retrieve
               url
               (lambda (status)
                 (let ((end (bound-and-true-p url-http-end-of-headers)))
                   (if (not (and end url-http-response-status))
                       (futur-deliver-failure
                        futur (list 'error
                                    (format "Could not connect to %s: %s" url
                                            (plist-get status :error))))
                     (futur-deliver-value
                      futur
                      (list url-http-response-status
                            (buffer-substring-no-properties (point-min) end)
                            (decode-coding-string
                             (buffer-substring-no-properties (1+ end) (point-max))
                             'utf-8)))))
                 (kill-buffer))
               nil t t))
          (t (futur-deliver-failure futur err)))))
     nil)))

(defun -json-parse (string)
  "Parse the JSON STRING, with objects as alists and false as :false."
  (json-parse-string string
                     :object-type 'alist
                     :null-object nil))

(defun -json-encode (object)
  "Return OBJECT as JSON, in a unibyte string."
  (encode-coding-string
   (json-serialize object :null-object nil)
   'utf-8))

(defun -http-json (method url &optional body)
  "Make an HTTP request with METHOD to URL and return a futur of its JSON.
BODY, if non-nil, is sent as JSON."
  (futur-let* ((response <- (-http method url
                                   (when body
                                     '(("Content-Type" . "application/json")))
                                   (when body (-json-encode body)))))
    (pcase-let ((`(,status ,_ ,text) response))
      (unless (<= 200 status 299)
        (error "%s %s failed with HTTP status %s: %s"
               method url status (string-trim text)))
      (-json-parse text))))

;;; OAuth

;; Authorization uses OAuth 2.0 with dynamic client registration and
;; PKCE, as advertised by the server.  The first connection opens a
;; browser to approve Emacs; the resulting token is saved in
;; `egent-t3-state-file'.

(defvar egent-t3-login-timeout 120
  "Seconds to wait for the approval of Emacs in the web browser.")

(defun -well-known-url (url suffix)
  "Return the RFC 8615 well-known URL with SUFFIX for resource URL."
  (let ((parsed (url-generic-parse-url url)))
    (setf (url-filename parsed)
          (concat "/.well-known/" suffix
                  (string-trim-right (car (url-path-and-query parsed)) "/")))
    (url-recreate-url parsed)))

(defun -oauth-client ()
  "Return a futur of the OAuth client for `egent-t3-url'.
This is the server's authorization metadata plus a `client-id'.  The
client is discovered as in RFC 9728 and registered as in RFC 7591, if
not done before."
  (futur-let* ((metadata
                <- (or (when-let* ((metadata (-state-get :oauth-metadata)))
                         (futur-done metadata))
                       (futur-let* ((resource
                                     <- (-http-json
                                         "GET" (-well-known-url
                                                egent-t3-url
                                                "oauth-protected-resource")))
                                    (issuer (seq-first (alist-get 'authorization_servers resource)))
                                    (metadata
                                     <- (-http-json
                                         "GET" (-well-known-url
                                                issuer "oauth-authorization-server"))))
                         (-state-put :oauth-metadata metadata)
                         metadata)))
               (client-id
                <- (or (when-let* ((id (-state-get :client-id)))
                         (futur-done id))
                       (futur-let* ((client
                                     <- (-http-json
                                         "POST" (alist-get 'registration_endpoint metadata)
                                         '((client_name . "Emacs")
                                           (redirect_uris . ["http://127.0.0.1/"])
                                           (grant_types . ["authorization_code"])
                                           (response_types . ["code"])
                                           (token_endpoint_auth_method . "none")))))
                         (-state-put :client-id (alist-get 'client_id client))
                         (alist-get 'client_id client)))))
    (cons (cons 'client-id client-id) metadata)))

(defun -oauth-http-response (message)
  "Return an HTTP response with MESSAGE as body."
  (format
   "HTTP/1.1 200 OK\r\nContent-Length: %s\r\nContent-Type: text/plain\r\n\r\n%s"
   (string-bytes message) message))

(defun -authorization-code (client verifier)
  "Let the user approve CLIENT in a web browser.
VERIFIER is the PKCE code verifier.  Return a futur of a cons (CODE
. REDIRECT-URI)."
  (futur-new
   (lambda (futur)
     (run-at-time
      0 nil
      (lambda ()
        (let* ((pending t)
               (buffer (generate-new-buffer " *egent-t3-oauth*"))
               (state (format "%09x" (random most-positive-fixnum)))
               (redirect nil)
               (server nil)
               (timer nil)
               (finish (lambda (code &optional error)
                         (when pending
                           (setq pending nil)
                           (cancel-timer timer)
                           (delete-process server)
                           (kill-buffer buffer)
                           (if code
                               (futur-deliver-value futur (cons code redirect))
                             (futur-deliver-failure
                              futur (list 'error
                                          (format "Authorization failed: %s"
                                                  error))))))))
          (setq server
                (make-network-process
                 :name "egent-t3-oauth" :buffer buffer
                 :host "127.0.0.1" :service 0 :server t :noquery t
                 :filter
                 (lambda (proc string)
                   (with-current-buffer buffer
                     (goto-char (point-max))
                     (insert string)
                     (goto-char (point-min))
                     (when (looking-at "^GET /\\?\\([^ ]*\\) HTTP/1.1\r\n")
                       (let ((response (url-parse-query-string
                                        (match-string-no-properties 1))))
                         (process-send-string
                          proc (-oauth-http-response
                                "Done.  You can close this page."))
                         (process-send-eof proc)
                         (cond
                          ((assoc-string 'error response)
                           (funcall finish nil (cadr (assoc-string 'error response))))
                          ((not (equal state (cadr (assoc-string 'state response))))
                           (funcall finish nil "state parameter doesn't match"))
                          (t (funcall finish (cadr (assoc-string 'code response)))))))))
                 :sentinel
                 (lambda (proc status)
                   ;; Client connections inherit this sentinel; a browser
                   ;; may open and close some without sending a request.
                   (unless (or (process-live-p proc)
                               (not (process-contact proc :server)))
                     (funcall finish nil (string-trim status)))))
                redirect (format "http://127.0.0.1:%s/"
                                 (cadr (process-contact server)))
                timer (run-with-timer egent-t3-login-timeout nil
                                      finish nil "timed out"))
          (message "Please approve Emacs in your web browser")
          (browse-url
           (concat (alist-get 'authorization_endpoint client) "?"
                   (url-build-query-string
                    `((response_type code)
                      (client_id ,(alist-get 'client-id client))
                      (redirect_uri ,redirect)
                      (state ,state)
                      (scope ,(string-join egent-t3-oauth-scopes " "))
                      (code_challenge_method S256)
                      (code_challenge
                       ,(base64url-encode-string
                         (secure-hash 'sha256 verifier nil nil t) t)))))))))
     nil)))

(defun -login (client)
  "Obtain an access token for CLIENT, with the user's approval.
Return a futur of the token, an alist."
  (let ((verifier (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (dotimes (_ 96) (insert (random 256)))
                    (base64url-encode-region (point-min) (point-max) t)
                    (buffer-string))))
    (futur-let* ((authorization <- (-authorization-code client verifier))
                 (response
                  <- (-http
                      "POST" (alist-get 'token_endpoint client)
                      '(("Content-Type" . "application/x-www-form-urlencoded"))
                      (url-build-query-string
                       `((grant_type authorization_code)
                         (code ,(car authorization))
                         (client_id ,(alist-get 'client-id client))
                         (redirect_uri ,(cdr authorization))
                         (code_verifier ,verifier)))))
                 (token (ignore-errors (-json-parse (nth 2 response)))))
      (unless (alist-get 'access_token token)
        (error "Getting a token failed: %s"
               (or (alist-get 'error_description token)
                   (alist-get 'error token)
                   (string-trim (nth 2 response)))))
      (setf (alist-get 'timestamp token) (time-convert nil 'integer))
      token)))

(defun -token-valid-p (token)
  "Return non-nil if TOKEN, an alist, is a valid access token."
  (and (alist-get 'access_token token)
       (if-let* ((delta (alist-get 'expires_in token)))
           (time-less-p nil (+ (alist-get 'timestamp token) delta))
         t)))

(defun -ensure-token ()
  "Return a futur of a valid access token for `egent-t3-url'.
Log in if necessary."
  (let ((token (-state-get :token)))
    (if (-token-valid-p token)
        (futur-done token)
      (futur-let* ((client <- (-oauth-client))
                   (token <- (-login client)))
        (-state-put :token token)
        token))))

;;;###autoload
(defun egent-t3-forget-authorization ()
  "Forget the saved OAuth client and token for `egent-t3-url'.
The next connection registers Emacs again and asks for approval."
  (interactive)
  (dolist (prop '(:token :client-id :oauth-metadata))
    (-state-put prop nil))
  (setq -current nil))

;;; MCP over Streamable HTTP

;; The server speaks MCP's "Streamable HTTP" transport: each JSON-RPC
;; message is POSTed to `egent-t3-url', and the reply comes back
;; either as a JSON body or as a stream of server-sent events.

(defconst -protocol-version "2025-06-18"
  "The MCP protocol version requested by Egent.")

(define-error 'egent-t3-http-error "HTTP error")

(cl-defstruct (-connection (:constructor -connection-create)
                              (:copier nil))
  "A connection to an MCP endpoint."
  url token session-id protocol-version (next-id 0))


(defun -request-headers (conn)
  "Return the HTTP headers of a message to CONN.
Their strings are unibyte, as `url-http-create-request' requires of
the entire request when its body is not ASCII."
  (mapcar (pcase-lambda (`(,name . ,value))
            (cons (encode-coding-string name 'us-ascii)
                  (encode-coding-string value 'us-ascii)))
          `(("Content-Type" . "application/json")
            ("Authorization" . ,(concat "Bearer " (alist-get 'access_token (-connection-token conn))))
            ,@(when-let* ((id (-connection-session-id conn)))
                `(("Mcp-Session-Id" . ,id)))
            ,@(when-let* ((version (-connection-protocol-version conn)))
                `(("MCP-Protocol-Version" . ,version))))))

(defun -parse-messages (headers body)
  "Return the JSON-RPC messages in an HTTP response with HEADERS and BODY."
  (cond
   ((string-blank-p body) nil)
   ((string-match-p "^content-type: *text/event-stream" (downcase headers))
    (mapcan (lambda (event)
              (when-let* ((data (mapcan (lambda (line)
                                          (when (string-match "\\`data: ?" line)
                                            (list (substring line (match-end 0)))))
                                        (split-string event "\n"))))
                (-parse-messages "" (string-join data "\n"))))
            (split-string (string-replace "\r" "" body) "\n\n" t)))
   (t (let ((value (-json-parse body)))
        (if (vectorp value) (append value nil) (list value))))))

(defun -post (conn message)
  "Send MESSAGE, a JSON-RPC message, to CONN.
Return a futur of the list of messages in the response."
  (futur-let* ((response <- (-http "POST" (-connection-url conn)
                                      (-request-headers conn)
                                      (-json-encode message)
                                      "application/json, text/event-stream")))
    (pcase-let ((`(,status ,headers ,body) response))
      (unless (<= 200 status 299)
        (signal 'egent-t3-http-error
                (list (format "HTTP %s: %s" status (string-trim body)) status)))
      (when-let* ((id (with-temp-buffer
                        (insert headers)
                        (mail-fetch-field "mcp-session-id"))))
        (setf (-connection-session-id conn) id))
      (-parse-messages headers body))))

(defun -request (conn method params)
  "Send the JSON-RPC request METHOD with PARAMS to CONN.
Return a futur of the result."
  (let ((id (incf (-connection-next-id conn))))
    (futur-let*
        ((messages <- (-post conn `((jsonrpc . "2.0") (id . ,id)
                                    (method . ,method) (params . ,params))))
         (reply (car (any (lambda (m) (equal (alist-get 'id m) id)) messages))))
      (cond
       ((not reply) (error "No response from the server"))
       ((alist-get 'error reply)
        (signal 'error (list (alist-get 'message (alist-get 'error reply)))))
       (t (alist-get 'result reply))))))

(defun -connect ()
  "Return a futur of a connection to `egent-t3-url'."
  (futur-let* ((token <- (-ensure-token))
               (conn (-connection-create :url egent-t3-url :token token))
               (result <- (-request
                           conn "initialize"
                           `((protocolVersion . ,-protocol-version)
                             (capabilities . ,(make-hash-table))
                             (clientInfo . ((name . "egent") (version . "0")))))))
    (setf (-connection-protocol-version conn) (alist-get 'protocolVersion result))
    (futur-let* ((_ <- (-post conn '((jsonrpc . "2.0")
                                        (method . "notifications/initialized")))))
      conn)))

(defun -get-connection ()
  "Return a futur of the current connection, connecting if needed."
  (let ((url egent-t3-url))
    (unless (and -current (equal (car -current) url))
      (let ((futur (futur-bind (-connect)
                               #'identity
                               (lambda (err)
                                 ;; Try again next time.
                                 (setq -current nil)
                                 (futur-failed err)))))
        (setq -current (cons url futur))))
    (cdr -current)))

(defun -tool-result (result)
  "Return the value of a tools/call RESULT, or signal an error."
  (let ((text (seq-some (lambda (c) (alist-get 'text c))
                        (alist-get 'content result))))
    (cond
     ((eq (alist-get 'isError result) t)
      (let ((failure (ignore-errors (-json-parse text))))
        (signal 'error
                (list (or (and (listp failure) (alist-get 'message failure))
                          text "Tool call failed")))))
     ((alist-get 'structuredContent result))
     (text (condition-case nil
               (-json-parse text)
             (json-parse-error text))))))

(defun -call (name &optional arguments retried)
  "Call the T3 MCP tool NAME with ARGUMENTS, an alist.
Return a futur of the result.  If the server rejects the token or the
MCP session, connect again and retry once, unless RETRIED."
  (futur-let*
      ((conn <- (-get-connection))
       (result <- (-request conn "tools/call"
                            `((name . ,name)
                              ,@(when arguments
                                  `((arguments . ,arguments)))))))
    :on-error (lambda (err)
                (pcase err
                  ((and `(egent-t3-http-error ,_ ,status)
                        (guard (and (not retried)
                                    (memql status '(401 403 404)))))
                   (when (memql status '(401 403))
                     (-state-put :token nil))
                   (setq -current nil)
                   (-call name arguments t))
                  (_ (futur-failed err))))
    (-tool-result result)))

;;; Config options

(defun -providers (session)
  "Return the providers of SESSION's server that can be used."
  (seq-filter (lambda (p)
                (and (alist-get 'models p)
                     (seq-empty-p (alist-get 'constraints p))))
              (alist-get 'providers (-session-capabilities session))))

(defun -instance-spec (session)
  "Return the description of the selected provider instance of SESSION."
  (car (any (lambda (p) (equal (alist-get 'providerInstanceId p)
                               (-session-instance session)))
            (-providers session))))

(defun -model-spec (session)
  "Return the description of the selected model of SESSION, if known."
  (seq-find (lambda (m) (equal (alist-get 'id m) (-session-model session)))
            (alist-get 'models (-instance-spec session))))

(defun -option-name (id)
  "Return a readable name for the model option ID, such as \"fastMode\"."
  (let* ((case-fold-search nil)
         (words (downcase (replace-regexp-in-string
                           "\\([a-z]\\)\\([A-Z]\\)" "\\1 \\2" id))))
    (concat (upcase (substring words 0 1)) (substring words 1))))

(defun -value-name (value)
  "Return a readable name for an option VALUE."
  (cond ((eq value t) "on")
        ((eq value :false) "off")
        (t (format "%s" value))))

(defun -model-selection (session)
  "Return the model selection of SESSION, for the MCP tools."
  `((instanceId . ,(-session-instance session))
    (model . ,(-session-model session))
    ,@(when-let* ((options (-session-model-options session)))
        `((options . ,(vconcat (mapcar (lambda (cell)
                                         `((id . ,(car cell))
                                           (value . ,(cdr cell))))
                                       options)))))))

(defun -select-model (session model)
  "Select MODEL in SESSION, dropping the options it doesn't support."
  (setf (-session-model session) model)
  (let ((specs (alist-get 'options (-model-spec session))))
    (setf (-session-model-options session)
          (seq-filter
           (lambda (cell)
             (when-let* ((spec (seq-find (lambda (o)
                                           (equal (alist-get 'id o) (car cell)))
                                         specs)))
               (seq-contains-p (alist-get 'values spec) (cdr cell))))
           (-session-model-options session)))))

(defun -apply-option (session id value)
  "Set the option ID of SESSION to VALUE, locally."
  (pcase id
    ("provider"
     (unless (equal value (-session-instance session))
       (setf (-session-instance session) value
             (-session-model-options session) nil)
       (-select-model session (alist-get 'id (seq-first (alist-get 'models (-instance-spec session)))))))
    ("model" (-select-model session value))
    ("runtimeMode"
     (when (egent--session-id session)
       (error "The runtime mode can't change after the first prompt"))
     (setf (-session-runtime-mode session)
           (unless (equal value "default") value)))
    (_ (setf (alist-get id (-session-model-options session) nil nil #'equal)
             value))))

(defun -configure (session)
  "Apply the model selection of SESSION to its thread, if any.
Return a futur."
  (if-let* ((id (egent--session-id session)))
      (-call "t3_thread_configure"
                `((threadId . ,id)
                  (modelSelection . ,(-model-selection session))))
    (futur-done nil)))

;;; Timeline items

(defun -item-state (item)
  "Return the part of ITEM that determines how it is displayed."
  (list (alist-get 'status item) (alist-get 'title item)
        (alist-get 'text item)))

(defun -final-p (item)
  "Return non-nil if timeline ITEM will not change any more."
  (not (member (alist-get 'status item) '("pending" "running" "waiting"))))

(defun -tool-status (status)
  "Translate a T3 item STATUS into an ACP tool call status."
  (pcase status
    ("pending" "pending")
    ((or "running" "waiting") "in_progress")
    ("completed" "completed")
    (_ "failed")))

(defun -tool-title (item)
  "Return the title of ITEM, a timeline item shown as a tool call."
  (let* ((type (alist-get 'type item))
         (label (or (cdr (assoc type -item-labels)) type))
         (title (alist-get 'title item))
         (tool (and (equal type "dynamic_tool")
                    (string-match "\"toolName\": *\"\\([^\"]+\\)\""
                                  (or (alist-get 'text item) ""))
                    (match-string 1 (alist-get 'text item)))))
    (cond (tool tool)
          ((and title (not (string-empty-p title))
                (not (string-equal-ignore-case title label)))
           (concat label ": " title))
          (t label))))

(defun -visited-files (session)
  "Return the files visited in buffers that belong to SESSION's directory."
  (let ((directory (egent--session-directory session)))
    (seq-filter (lambda (file) (file-in-directory-p file directory))
                (delq nil (mapcar #'buffer-file-name (buffer-list))))))

(defun -show-item (session item)
  "Display timeline ITEM in SESSION's buffer, or update it."
  (let ((id (alist-get 'itemId item))
        (text (string-trim-right (or (alist-get 'text item) "")))
        (final (-final-p item)))
    (when (eq (alist-get 'textTruncated item) t)
      (setq text (concat text "\n[…]")))
    (pcase (alist-get 'type item)
      ("user_message"
       (if (member text (-session-sent session))
           (setf (-session-sent session)
                 (remove text (-session-sent session)))
         (egent--update-message session id 'user text t)))
      ("assistant_message" (egent--update-message session id 'message text final))
      ("reasoning" (egent--update-message session id 'thought text final))
      ("checkpoint")                    ; nothing to show
      ("system_notice" (egent--notice session text))
      ("error" (egent--notice session text 'egent-error))
      ("approval_request"
       (when (equal (alist-get 'status item) "waiting")
         (egent--notice session
                  (concat (or (alist-get 'title item) "Approval requested")
                          (if (string-empty-p text) "" (concat "\n" text))
                          "\nApprove or deny it in the T3 web UI.")
                  'egent-question)))
      ("user_input_request"
       (when (equal (alist-get 'status item) "waiting")
         (futur-bind (-answer-questions session)
                     #'ignore
                     (lambda (err)
                       (egent--report-failure session "Answering questions" err)))))
      (type
       (egent--update-tool-call session id
                                `((title . ,(-tool-title item))
                                  (kind . ,type)
                                  (status . ,(-tool-status (alist-get 'status item)))
                                  (content . (( :type text :text ,text
                                                :face 'egent-activity)))
                                  (files . ,(and final (-visited-files session)))))))))

(defun -show-items (session items)
  "Display the timeline ITEMS of SESSION that are new or changed.
Advance the position of SESSION past the items in final form."
  (let ((settled t))
    (seq-doseq (item items)
      (let ((id (alist-get 'itemId item))
            (state (-item-state item)))
        (unless (equal state (gethash id (-session-items session)))
          (puthash id state (-session-items session))
          (-show-item session item))
        (if (and settled (-final-p item))
            (setf (-session-position session) (alist-get 'position item))
          (setq settled nil))))))

(defun -pump (session)
  "Read the new items of SESSION's thread and display them.
Return a futur of the thread's last read state, an alist with keys
`thread' and `recentRuns', as returned by `t3_thread_read'."
  (named-let page ()
    (futur-let* ((value <- (-call "t3_thread_read"
                                     `((threadId . ,(egent--session-id session))
                                       (view . "activity") (limit . 100)
                                       (maxCharsPerItem . 20000)
                                       (afterPosition
                                        . ,(-session-position session)))))
                 (items (alist-get 'items value)))
      (egent--with-session-buffer session
        (-show-items session items))
      (let ((title (alist-get 'title (alist-get 'thread value))))
        (egent--update-title session title))
      (if (and (eq (alist-get 'hasMore value) t)
               ;; Make sure there is progress.
               (seq-find #'-final-p items))
          (page)
        value))))

;;; Questions

(defun -ask (session question)
  "Ask QUESTION, an alist from `t3_pending_request', in SESSION's buffer.
Return a futur of the answer."
  (let ((multiple (eq (alist-get 'multiSelect question) t)))
    (futur-let* ((answer <- (egent--ask-question
                             session
                             `((name . ,(alist-get 'header question))
                               (description . ,(alist-get 'question question))
                               (options
                                . ,(mapcar (lambda (o)
                                             `((name . ,(alist-get 'label o))
                                               (description . ,(alist-get 'description o))))
                                           (alist-get 'options question)))
                               (multiple . ,multiple)))))
      (unless answer
        (error "Question not answered"))
      (if multiple (vconcat answer) answer))))

(defun -answer-questions (session)
  "Ask the pending questions of SESSION's thread and send the answers.
Return a futur."
  (futur-let*
      ((thread (egent--session-id session))
       (pending <- (-call "t3_pending_request"
                          `((action . "list") (threadId . ,thread)))))
    (named-let next ((ids (append (alist-get 'requestIds pending) nil)))
      (when ids
        (futur-let*
            ((request <- (-call "t3_pending_request"
                                `((action . "read") (threadId . ,thread)
                                  (requestId . ,(car ids)))))
             (answers (make-hash-table :test #'equal))
             (_ <- (named-let ask ((questions (append (alist-get 'questions request)
                                                      nil)))
                     (when questions
                       (futur-let* ((answer <- (-ask session
                                                     (car questions))))
                         (puthash (alist-get 'id (car questions))
                                  answer answers)
                         (ask (cdr questions))))))
             (_ <- (-call "t3_pending_request"
                          `((action . "respond") (threadId . ,thread)
                            (requestId . ,(car ids))
                            (answers . ,answers)))))
          (next (cdr ids)))))))

;;; Polling

(defun -active-p (status)
  "Return non-nil if the thread STATUS means that a run is in progress."
  (member status '("preparing" "queued" "starting" "running" "waiting")))

(defun -run-status (session value)
  "Return the status of the run of SESSION's prompt turn, given VALUE.
VALUE is as returned by `t3_thread_read'.  Return nil if the run is
not known yet."
  (let* ((thread (alist-get 'thread value))
         (latest (alist-get 'latestRunId thread)))
    (unless (-session-run session)
      ;; The run is the first one after those known before the prompt.
      (unless (equal latest (-session-latest-run session))
        (setf (-session-run session) latest)))
    (when-let* ((run (-session-run session)))
      (alist-get 'status (seq-find (lambda (r) (equal (alist-get 'runId r) run))
                                   (alist-get 'recentRuns value))))))

(defun -follow (session)
  "Poll SESSION's thread until the run of the current prompt turn ends.
Return a futur of the stop reason."
  (futur-let* ((value <- (-pump session))
               (status (-run-status session value)))
    (pcase status
      ((or "completed" "settled") "end_turn")
      ((or "interrupted" "cancelled") "cancelled")
      ("failed" (error "The run failed"))
      ((and (pred stringp) (pred (not -active-p))) status)
      (_
       (futur-let* ((_ <- (-call "t3_thread_wait"
                                    `((threadId . ,(egent--session-id session))
                                      ,@(when-let* ((run (-session-run
                                                          session)))
                                          `((runId . ,run)))
                                      (timeoutMs
                                       . ,(round (* 1000 egent-t3-poll-interval)))))))
         (-follow session))))))

(defun -tick (session)
  "Check the idle SESSION for activity from elsewhere."
  (setf (-session-timer session) nil)
  (when (egent--session-live-p session)
    (if (or (not (eq (egent--session-status session) 'ready))
            (-session-polling session)
            (not (egent--session-id session)))
        (-schedule session)
      (setf (-session-polling session) t)
      (futur-let* ((_ <- (-pump session)))
        :on-error (lambda (err)
                    (setf (-session-polling session) nil)
                    (egent--log-error "T3 polling failed: %s" (error-message-string err))
                    (-schedule session)
                    nil)
        (setf (-session-polling session) nil)
        (-schedule session)
        nil))))

(defun -schedule (session)
  "Check SESSION for activity from elsewhere later."
  (when-let* ((delay egent-t3-idle-poll-interval))
    (unless (-session-timer session)
      (setf (-session-timer session)
            (run-at-time delay nil #'-tick session)))))

;;; Projects

(defun -projects ()
  "Return a futur of the list of live projects of the server."
  (futur-let* ((value <- (-call "t3_project_list" '((limit . 100)))))
    (seq-remove (lambda (p) (or (alist-get 'archivedAt p)
                                (alist-get 'deletedAt p)))
                (alist-get 'projects value))))

(defun -project-of (directory projects)
  "Return the innermost project among PROJECTS containing DIRECTORY."
  (car (seq-sort-by
        (lambda (p) (length (alist-get 'workspaceRoot p)))
        #'>
        (seq-filter (lambda (p)
                      (and (alist-get 'workspaceRoot p)
                           (file-in-directory-p directory
                                                (alist-get 'workspaceRoot p))))
                    projects))))

(defun -find-project (directory)
  "Return a futur of the id of the T3 project for DIRECTORY.
This is the innermost project containing DIRECTORY.  If there is none,
register one, if `egent-t3-create-projects' allows."
  (futur-let* ((projects <- (-projects))
               (project (-project-of directory projects)))
    (cond
     (project (alist-get 'id project))
     ((not egent-t3-create-projects)
      (error "No T3 project contains %s" (abbreviate-file-name directory)))
     (t
      (futur-let* ((created <- (-call
                                "t3_project_create"
                                `((title . ,(file-name-nondirectory
                                             (directory-file-name directory)))
                                  (workspaceRoot . ,(directory-file-name
                                                     (expand-file-name directory)))))))
        (or (alist-get 'id created)
            (alist-get 'projectId created)
            (alist-get 'id (alist-get 'project created))))))))

(defun -project-threads (project-id)
  "Return a futur of the threads of the project with PROJECT-ID.
If PROJECT-ID is nil, return the threads of all projects."
  (named-let page ((cursor 0) (threads nil))
    (futur-let* ((value <- (-call "t3_thread_list"
                                     `(,@(if project-id
                                             `((projectId . ,project-id))
                                           '((allProjects . t)))
                                       (cursor . ,cursor) (limit . 100))))
                 (threads (append threads (alist-get 'threads value) nil)))
      (if-let* ((next (alist-get 'nextCursor value)))
          (page next threads)
        threads))))

;;;###autoload
(defun -list-sessions (_provider directory)
  "Return a futur of the threads in DIRECTORY, or of all threads if nil."
  ;; The directory of a thread is the workspace root of its project, so
  ;; the threads in DIRECTORY are those of the projects inside it.
  (futur-let* ((projects <- (-projects))
               (threads <-
                (if (not directory)
                    (-project-threads nil)
                  (named-let each ((todo (seq-filter
                                          (lambda (p)
                                            (and (alist-get 'workspaceRoot p)
                                                 (file-in-directory-p
                                                  (alist-get 'workspaceRoot p)
                                                  directory)))
                                          projects))
                                   (threads nil))
                    (if (not todo)
                        (futur-done threads)
                      (futur-let* ((more <- (-project-threads
                                             (alist-get 'id (car todo)))))
                        (each (cdr todo) (append threads more))))))))
    (mapcar (lambda (thread)
              `((id . ,(alist-get 'threadId thread))
                (title . ,(alist-get 'title thread))
                (directory
                 . ,(alist-get 'workspaceRoot (car (any (lambda (p)
                                                          (equal (alist-get 'id p)
                                                                 (alist-get 'projectId thread)))
                                                        projects))))
                (updated . ,(alist-get 'updatedAt thread))))
            threads)))
;;;###autoload
(defun -fork-session (_provider thread fork-point)
  "Return a futur of a copy of THREAD, an alist with keys `id' and `directory'.
T3 forks threads at runs, not at messages, so FORK-POINT must be nil.
The copy is in the project of the original.  The server gives the new
thread its title."
  (when fork-point
    (user-error "T3 can only duplicate threads, not fork them at a message"))
  (futur-let* ((result <- (-call "t3_thread_transfer"
                                 `((action . "fork") (threadId . ,thread))))
               (id (alist-get 'targetThreadId result))
               (value <- (-call "t3_thread_read"
                                `((threadId . ,id) (view . "activity")
                                  (limit . 1))))
               (projects <- (-projects)))
    `((id . ,id)
      (directory
       . ,(alist-get 'workspaceRoot
                     (seq-find (lambda (p)
                                 (equal (alist-get 'id p)
                                        (alist-get 'projectId
                                                   (alist-get 'thread value))))
                               projects))))))

(defun -initial-selection (session)
  "Choose the provider and model of SESSION from its config and the defaults."
  (let* ((config (cdr (egent--session-provider session)))
         (caps (-session-capabilities session))
         (providers (-providers session))
         (find (lambda (id)
                 (car (any (lambda (p) (equal (alist-get 'providerInstanceId p) id))
                           providers))))
         (instance (or (plist-get config :provider)
                       (and (funcall find (alist-get 'inheritedProviderInstanceId caps))
                            (alist-get 'inheritedProviderInstanceId caps))
                       (alist-get 'providerInstanceId (car providers))
                       (error "The server has no usable provider"))))
    (setf (-session-instance session) instance)
    (-select-model session
                   (or (and (equal instance (alist-get 'inheritedProviderInstanceId caps))
                            (alist-get 'inheritedModel caps))
                       (alist-get 'id (seq-first (alist-get 'models (funcall find instance))))))))

(defun -load-thread (session)
  "Load the existing thread of SESSION: its settings and timeline.
Return a futur."
  (let ((id (egent--session-id session)))
    (futur-let* ((config <- (-call "t3_thread_configure" `((threadId . ,id))))
                 (selection (alist-get 'modelSelection config)))
      (setf (-session-instance session) (alist-get 'instanceId selection)
            (-session-model session) (alist-get 'model selection)
            (-session-model-options session)
            (mapcar (lambda (o) (cons (alist-get 'id o) (alist-get 'value o)))
                    (alist-get 'options selection))
            (-session-runtime-mode session) (alist-get 'runtimeMode config))
      (setf (-session-interaction-mode session) nil)
      (egent--refresh-session-menus session)
      (futur-let* ((value <- (-pump session)))
        (setf (-session-latest-run session)
              (alist-get 'latestRunId (alist-get 'thread value)))
        nil))))

(cl-defmethod egent--session-start ((session -session))
  (futur-let* ((caps <- (-call "orchestrator_capabilities")))
    (setf (-session-capabilities session) caps)
    (if (egent--session-id session)
        (futur-let* ((_ <- (-load-thread session)))
          (-schedule session)
          nil)
      (futur-let* ((project <- (-find-project (egent--session-directory session))))
        (setf (-session-project-id session) project)
        (-initial-selection session)
        (let ((config (cdr (egent--session-provider session))))
          (pcase-dolist (`(,id . ,value) (plist-get config :options))
            (if (equal id "mode")
                (setf (-session-interaction-mode session) value)
              (-apply-option session id value)))
          (egent--refresh-session-menus session))
        nil))))

(defun -launch (session text)
  "Create the thread of SESSION with TEXT as first prompt.
Return a futur."
  (futur-let*
      ((result <- (-call
                   "t3_thread_launch"
                   `((title . "New thread")
                     (generateTitle . t)
                     (projectId . ,(-session-project-id session))
                     (message . ,text)
                     (modelSelection . ,(-model-selection session))
                     (interactionMode
                      . ,(or (-session-interaction-mode session) "default"))
                     ,@(when-let* ((mode (-session-runtime-mode
                                          session)))
                         `((runtimeMode . ,mode)))))))
    (setf (egent--session-id session) (alist-get 'threadId result)
          (-session-run session) (alist-get 'runId result))
    ;; The modes can't change from now on.
    (setf (-session-interaction-mode session) nil)
    (egent--refresh-session-menus session)
    nil))

(cl-defmethod egent--session-send-message ((session -session) text)
  (when (egent--session-turn session)
    (user-error "This backend does not support steering"))
  (setf (-session-run session) nil)
  (push text (-session-sent session))
  (futur-let* ((_ <- (if (egent--session-id session)
                         (futur-let* ((result <- (-call
                                                  "t3_thread_send"
                                                  `((threadId . ,(egent--session-id session))
                                                    (message . ,text)
                                                    (mode . "queue")))))
                           (setf (-session-run session)
                                 (alist-get 'runId result))
                           nil)
                       (-launch session text)))
               (reason <- (-follow session)))
    (setf (-session-latest-run session) (-session-run session))
    (-schedule session)
    reason))

(cl-defmethod egent--session-cancel ((session -session))
  (when-let* ((thread (egent--session-id session)))
    (futur-let*
        ((_ <- (-call "t3_thread_interrupt"
                      `((threadId . ,thread)
                        ,@(when-let* ((run (-session-run session)))
                            `((runId . ,run)))))))
      :on-error (lambda (err)
                  (egent--report-failure session "Cancelling" err))
      nil)))

(defun -value-id (value)
  "Return the value id, a string, for the model option VALUE."
  (cond ((eq value t) "true")
        ((eq value :false) "false")
        (t (format "%s" value))))

(cl-defmethod egent--session-get-options ((session -session))
  (let ((setting (lambda (id name value choices &optional description)
                   `(,id (name . ,name) (description . ,description)
                         (value . ,value) (options . ,choices))))
        (started (egent--session-id session)))
    (append
     (when (cdr (-providers session))
       (list (funcall setting "provider" "Provider" (-session-instance session)
                      (mapcar (lambda (p)
                                `(,(alist-get 'providerInstanceId p)
                                  (name . ,(or (alist-get 'displayName p)
                                               (alist-get 'providerInstanceId p)))))
                              (-providers session)))))
     (list (funcall setting "model" "Model" (-session-model session)
                    (mapcar (lambda (m)
                              `(,(alist-get 'id m)
                                (name . ,(or (alist-get 'label m) (alist-get 'id m)))))
                            (alist-get 'models (-instance-spec session)))))
     (mapcar (lambda (o)
               (let ((id (alist-get 'id o)))
                 (funcall setting id (-option-name id)
                          (-value-id (if-let* ((cell (assoc id (-session-model-options session))))
                                         (cdr cell)
                                       (or (alist-get 'default o)
                                           (seq-first (alist-get 'values o)))))
                          (mapcar (lambda (v) `(,(-value-id v) (name . ,(-value-name v))))
                                  (alist-get 'values o)))))
             (alist-get 'options (-model-spec session)))
     ;; These can't change once the thread exists.
     (unless started
       (list (funcall setting "runtimeMode" "Runtime mode"
                      (or (-session-runtime-mode session) "default")
                      (cons '("default" (name . "Server default"))
                            (let ((available (alist-get 'runtimeModes
                                                        (-instance-spec session))))
                              (mapcan
                               (lambda (m)
                                 (when (or (seq-empty-p available)
                                           (seq-contains-p available (car m)))
                                   (list `(,(car m) (name . ,(cdr m))))))
                               -runtime-modes))))
             (funcall setting "mode" "Interaction mode"
                      (or (-session-interaction-mode session) "default")
                      (mapcar (pcase-lambda (`(,id ,name ,description))
                                `(,id (name . ,name) (description . ,description)))
                              -interaction-modes)))))))

(cl-defmethod egent--session-set-options ((session -session) options)
  (condition-case err
      (let ((specs (alist-get 'options (-model-spec session))))
        (pcase-dolist (`(,id . ,value) options)
          (pcase id
            ("mode" (when (egent--session-id session)
                      (error "The mode can't change after the first prompt"))
                    (setf (-session-interaction-mode session) value))
            (_ (-apply-option
                session id
                ;; Model options have JSON values; recover them from the id.
                (if-let* ((spec (seq-find (lambda (o) (equal (alist-get 'id o) id))
                                          specs)))
                    (seq-find (lambda (v) (equal (-value-id v) value))
                              (alist-get 'values spec)
                              value)
                  value)))))
        (futur-let* ((_ <- (-configure session)))
          (egent--refresh-session-menus session)
          nil))
    (t (futur-failed err))))

(cl-defmethod egent--session-close ((session -session))
  ;; The thread lives on in the server; just stop watching it.
  (when-let* ((timer (-session-timer session)))
    (cancel-timer timer)
    (setf (-session-timer session) nil)))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent-t3--"))
;; End:

(provide 'egent-t3)
;;; egent-t3.el ends here
