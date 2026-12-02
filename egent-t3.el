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
;; following properties are recognized, besides `:mode' and
;; `:options' (see `egent-providers'):
;;
;;   :provider  the provider instance id, such as "claudeAgent"
;;   :model     the model id, such as "claude-haiku-5-5"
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
(require 'url-http)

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

(defconst -t3-runtime-modes
  '(("approval-required" . "Approval required")
    ("auto-accept-edits" . "Accept edits")
    ("auto" . "Auto")
    ("full-access" . "Full access"))
  "T3's runtime modes and their names.")

(defconst -t3-interaction-modes
  '(("default" "Default" nil)
    ("plan" "Plan" "Propose a plan before making changes"))
  "T3's interaction modes, as in the `modes' slot of `egent--session'.")

(defconst -t3-item-labels
  '(("command_execution" . "Command")
    ("file_change" . "File change")
    ("file_search" . "File search")
    ("web_search" . "Web search")
    ("dynamic_tool" . "Tool")
    ("todo_list" . "Todo")
    ("proposed_plan" . "Plan")
    ("subagent" . "Subagent"))
  "Labels of the timeline items shown as tool calls.")

(cl-defstruct (-t3-session
               (:include -session)
               (:constructor -t3-session-create)
               (:copier nil))
  "A session backed by a T3 thread."
  (project-id nil :documentation "Id of the project of the thread.")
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
(defun -t3-backend (action &rest args)
  "Perform ACTION with ARGS for the T3 backend.
See `egent--backend-call'."
  (pcase action
    ('create-session (apply #'-t3-session-create args))
    ('list-sessions (apply #'-t3-list-sessions args))
    (_ (error "Unknown backend action: %s" action))))

;;;###autoload
(put 't3 'egent-backend #'-t3-backend)

;;; Persistent state

(defvar -t3-state nil
  "Alist mapping endpoint URLs to plists of saved data.
The keys of the plists are `:oauth-metadata', `:client-id' and `:token'.")

(defvar -t3-current nil
  "The current connection, as a cons (URL . FUTUR), or nil.
FUTUR is a futur of a `egent--t3-connection'.")

(defun -t3-state-get (prop)
  "Get PROP of the saved state for `egent-t3-url'."
  (when (and (not -t3-state) egent-t3-state-file
             (file-readable-p egent-t3-state-file))
    (setq -t3-state (with-temp-buffer
                      (insert-file-contents egent-t3-state-file)
                      (read (current-buffer)))))
  (plist-get (alist-get egent-t3-url -t3-state nil nil #'equal) prop))

(defun -t3-state-put (prop value)
  "Set PROP of the saved state for `egent-t3-url' to VALUE, and save it."
  (setf (alist-get egent-t3-url -t3-state nil nil #'equal)
        (plist-put (alist-get egent-t3-url -t3-state nil nil #'equal)
                   prop value))
  (when egent-t3-state-file
    (with-file-modes #o600
      (with-temp-file egent-t3-state-file
        (let ((print-length nil) (print-level nil))
          (prin1 -t3-state (current-buffer)))))))

;;; HTTP

(defvar url-http-end-of-headers)
(defvar url-http-response-status)

(defun -t3-http (method url &optional headers data accept)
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
          (error (futur-deliver-failure futur err)))))
     nil)))

(defun -t3-json-parse (string)
  "Parse the JSON STRING, with objects as plists."
  (json-parse-string string :object-type 'plist
                     :null-object nil :false-object :json-false))

(defun -t3-json-encode (object)
  "Return OBJECT as JSON, in a unibyte string."
  (encode-coding-string
   (json-serialize object :null-object nil :false-object :json-false)
   'utf-8))

(defun -t3-http-json (method url &optional body)
  "Make an HTTP request with METHOD to URL and return a futur of its JSON.
BODY, if non-nil, is sent as JSON."
  (futur-let* ((response <- (-t3-http method url
                                      (when body
                                        '(("Content-Type" . "application/json")))
                                      (when body (-t3-json-encode body)))))
    (pcase-let ((`(,status ,_ ,text) response))
      (unless (<= 200 status 299)
        (error "%s %s failed with HTTP status %s: %s"
               method url status (string-trim text)))
      (-t3-json-parse text))))

;;; OAuth

;; Authorization uses OAuth 2.0 with dynamic client registration and
;; PKCE, as advertised by the server.  The first connection opens a
;; browser to approve Emacs; the resulting token is saved in
;; `egent-t3-state-file'.

(defvar egent-t3-login-timeout 120
  "Seconds to wait for the approval of Emacs in the web browser.")

(defun -t3-well-known-url (url suffix)
  "Return the RFC 8615 well-known URL with SUFFIX for resource URL."
  (let ((parsed (url-generic-parse-url url)))
    (setf (url-filename parsed)
          (concat "/.well-known/" suffix
                  (string-trim-right (car (url-path-and-query parsed)) "/")))
    (url-recreate-url parsed)))

(defun -t3-oauth-client ()
  "Return a futur of the OAuth client for `egent-t3-url'.
This is the server's authorization metadata plus a `:client-id'.  The
client is discovered as in RFC 9728 and registered as in RFC 7591, if
not done before."
  (futur-let* ((metadata
                <- (or (when-let* ((metadata (-t3-state-get :oauth-metadata)))
                         (futur-done metadata))
                       (futur-let* ((resource
                                     <- (-t3-http-json
                                         "GET" (-t3-well-known-url
                                                egent-t3-url
                                                "oauth-protected-resource")))
                                    (issuer (seq-first (plist-get resource
                                                                  :authorization_servers)))
                                    (metadata
                                     <- (-t3-http-json
                                         "GET" (-t3-well-known-url
                                                issuer "oauth-authorization-server"))))
                         (-t3-state-put :oauth-metadata metadata)
                         metadata)))
               (client-id
                <- (or (when-let* ((id (-t3-state-get :client-id)))
                         (futur-done id))
                       (futur-let* ((client
                                     <- (-t3-http-json
                                         "POST" (plist-get metadata :registration_endpoint)
                                         '(:client_name "Emacs"
                                           :redirect_uris ["http://127.0.0.1/"]
                                           :grant_types ["authorization_code"]
                                           :response_types ["code"]
                                           :token_endpoint_auth_method "none"))))
                         (-t3-state-put :client-id (plist-get client :client_id))
                         (plist-get client :client_id)))))
    (append (list :client-id client-id) metadata)))

(defun -t3-oauth-http-response (message)
  "Return an HTTP response with MESSAGE as body."
  (format
   "HTTP/1.1 200 OK\r\nContent-Length: %s\r\nContent-Type: text/plain\r\n\r\n%s"
   (string-bytes message) message))

(defun -t3-authorization-code (client verifier)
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
                          proc (-t3-oauth-http-response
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
           (concat (plist-get client :authorization_endpoint) "?"
                   (url-build-query-string
                    `((response_type code)
                      (client_id ,(plist-get client :client-id))
                      (redirect_uri ,redirect)
                      (state ,state)
                      (scope ,(string-join egent-t3-oauth-scopes " "))
                      (code_challenge_method S256)
                      (code_challenge
                       ,(base64url-encode-string
                         (secure-hash 'sha256 verifier nil nil t) t)))))))))
     nil)))

(defun -t3-login (client)
  "Obtain an access token for CLIENT, with the user's approval.
Return a futur of the token, a plist."
  (let ((verifier (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (dotimes (_ 96) (insert (random 256)))
                    (base64url-encode-region (point-min) (point-max) t)
                    (buffer-string))))
    (futur-let* ((authorization <- (-t3-authorization-code client verifier))
                 (response
                  <- (-t3-http
                      "POST" (plist-get client :token_endpoint)
                      '(("Content-Type" . "application/x-www-form-urlencoded"))
                      (url-build-query-string
                       `((grant_type authorization_code)
                         (code ,(car authorization))
                         (client_id ,(plist-get client :client-id))
                         (redirect_uri ,(cdr authorization))
                         (code_verifier ,verifier)))))
                 (token (ignore-errors (-t3-json-parse (nth 2 response)))))
      (unless (plist-get token :access_token)
        (error "Getting a token failed: %s"
               (or (plist-get token :error_description)
                   (plist-get token :error)
                   (string-trim (nth 2 response)))))
      (setf (plist-get token 'timestamp) (time-convert nil 'integer))
      token)))

(defun -t3-token-valid-p (token)
  "Return non-nil if TOKEN, a plist, is a valid access token."
  (and (plist-get token :access_token)
       (if-let* ((delta (plist-get token :expires_in)))
           (time-less-p nil (+ (plist-get token 'timestamp) delta))
         t)))

(defun -t3-ensure-token ()
  "Return a futur of a valid access token for `egent-t3-url'.
Log in if necessary."
  (let ((token (-t3-state-get :token)))
    (if (-t3-token-valid-p token)
        (futur-done token)
      (futur-let* ((client <- (-t3-oauth-client))
                   (token <- (-t3-login client)))
        (-t3-state-put :token token)
        token))))

;;;###autoload
(defun egent-t3-forget-authorization ()
  "Forget the saved OAuth client and token for `egent-t3-url'.
The next connection registers Emacs again and asks for approval."
  (interactive)
  (dolist (prop '(:token :client-id :oauth-metadata))
    (-t3-state-put prop nil))
  (setq -t3-current nil))

;;; MCP over Streamable HTTP

;; The server speaks MCP's "Streamable HTTP" transport: each JSON-RPC
;; message is POSTed to `egent-t3-url', and the reply comes back
;; either as a JSON body or as a stream of server-sent events.

(defconst -t3-protocol-version "2025-06-18"
  "The MCP protocol version requested by Egent.")

(define-error 'egent-t3-http-error "HTTP error")

(cl-defstruct (-t3-connection (:constructor -t3-connection-create)
                              (:copier nil))
  "A connection to an MCP endpoint."
  url token session-id protocol-version (next-id 0))


(defun -t3-request-headers (conn)
  "Return the HTTP headers of a message to CONN.
Their strings are unibyte, as `url-http-create-request' requires of
the entire request when its body is not ASCII."
  (mapcar (pcase-lambda (`(,name . ,value))
            (cons (encode-coding-string name 'us-ascii)
                  (encode-coding-string value 'us-ascii)))
          `(("Content-Type" . "application/json")
            ("Authorization" . ,(concat "Bearer " (plist-get (-t3-connection-token conn)
                                                             :access_token)))
            ,@(when-let* ((id (-t3-connection-session-id conn)))
                `(("Mcp-Session-Id" . ,id)))
            ,@(when-let* ((version (-t3-connection-protocol-version conn)))
                `(("MCP-Protocol-Version" . ,version))))))

(defun -t3-parse-messages (headers body)
  "Return the JSON-RPC messages in an HTTP response with HEADERS and BODY."
  (cond
   ((string-blank-p body) nil)
   ((string-match-p "^content-type: *text/event-stream" (downcase headers))
    (mapcan (lambda (event)
              (when-let* ((data (mapcan (lambda (line)
                                          (when (string-match "\\`data: ?" line)
                                            (list (substring line (match-end 0)))))
                                        (split-string event "\n"))))
                (-t3-parse-messages "" (string-join data "\n"))))
            (split-string (string-replace "\r" "" body) "\n\n" t)))
   (t (let ((value (-t3-json-parse body)))
        (if (vectorp value) (append value nil) (list value))))))

(defun -t3-post (conn message)
  "Send MESSAGE, a JSON-RPC message, to CONN.
Return a futur of the list of messages in the response."
  (futur-let* ((response <- (-t3-http "POST" (-t3-connection-url conn)
                                      (-t3-request-headers conn)
                                      (-t3-json-encode message)
                                      "application/json, text/event-stream")))
    (pcase-let ((`(,status ,headers ,body) response))
      (unless (<= 200 status 299)
        (signal 'egent-t3-http-error
                (list (format "HTTP %s: %s" status (string-trim body)) status)))
      (when-let* ((id (with-temp-buffer
                        (insert headers)
                        (mail-fetch-field "mcp-session-id"))))
        (setf (-t3-connection-session-id conn) id))
      (-t3-parse-messages headers body))))

(defun -t3-request (conn method params)
  "Send the JSON-RPC request METHOD with PARAMS to CONN.
Return a futur of the result."
  (let ((id (incf (-t3-connection-next-id conn))))
    (futur-let* ((messages <- (-t3-post conn `(:jsonrpc "2.0" :id ,id
                                               :method ,method :params ,params)))
                 (reply (seq-find (lambda (m) (equal (plist-get m :id) id))
                                  messages)))
      (cond
       ((not reply) (error "No response from the server"))
       ((plist-get reply :error)
        (signal 'error (list (plist-get (plist-get reply :error) :message))))
       (t (plist-get reply :result))))))

(defun -t3-connect ()
  "Return a futur of a connection to `egent-t3-url'."
  (futur-let* ((token <- (-t3-ensure-token))
               (conn (-t3-connection-create :url egent-t3-url :token token))
               (result <- (-t3-request
                           conn "initialize"
                           `(:protocolVersion ,-t3-protocol-version
                             :capabilities ,(make-hash-table)
                             :clientInfo (:name "egent" :version "0")))))
    (setf (-t3-connection-protocol-version conn) (plist-get result :protocolVersion))
    (futur-let* ((_ <- (-t3-post conn '(:jsonrpc "2.0"
                                        :method "notifications/initialized"))))
      conn)))

(defun -t3-get-connection ()
  "Return a futur of the current connection, connecting if needed."
  (let ((url egent-t3-url))
    (unless (and -t3-current (equal (car -t3-current) url))
      (let ((futur (futur-bind (-t3-connect)
                               #'identity
                               (lambda (err)
                                 ;; Try again next time.
                                 (setq -t3-current nil)
                                 (futur-failed err)))))
        (setq -t3-current (cons url futur))))
    (cdr -t3-current)))

(defun -t3-tool-result (result)
  "Return the value of a tools/call RESULT, or signal an error."
  (let ((text (seq-some (lambda (c) (plist-get c :text))
                        (plist-get result :content))))
    (cond
     ((eq (plist-get result :isError) t)
      (let ((failure (ignore-errors (-t3-json-parse text))))
        (signal 'error
                (list (or (and (listp failure) (plist-get failure :message))
                          text "Tool call failed")))))
     ((plist-get result :structuredContent))
     (text (condition-case nil
               (-t3-json-parse text)
             (json-parse-error text))))))

(defun -t3-call (name &optional arguments retried)
  "Call the T3 MCP tool NAME with ARGUMENTS, a plist.
Return a futur of the result.  If the server rejects the token or the
MCP session, connect again and retry once, unless RETRIED."
  (futur-bind
   (futur-let* ((conn <- (-t3-get-connection))
                (result <- (-t3-request conn "tools/call"
                                        `(:name ,name
                                          ,@(when arguments
                                              `(:arguments ,arguments))))))
     (-t3-tool-result result))
   #'identity
   (lambda (err)
     (pcase err
       ((and `(egent-t3-http-error ,_ ,status)
             (guard (and (not retried) (memql status '(401 403 404)))))
        (when (memql status '(401 403))
          (-t3-state-put :token nil))
        (setq -t3-current nil)
        (-t3-call name arguments t))
       (_ (futur-failed err))))))

;;; Utilities

(defun -t3-list (value)
  "Return VALUE, a parsed JSON array or nil, as a list."
  (append value nil))

(defun -t3-false-p (value)
  "Return non-nil if VALUE is a parsed JSON false."
  (memq value '(:json-false :false)))

;;; Config options

(defun -t3-providers (session)
  "Return the providers of SESSION's server that can be used."
  (seq-filter (lambda (p)
                (and (plist-get p :models)
                     (seq-empty-p (plist-get p :constraints))))
              (plist-get (-t3-session-capabilities session) :providers)))

(defun -t3-instance-spec (session)
  "Return the description of the selected provider instance of SESSION."
  (seq-find (lambda (p) (equal (plist-get p :providerInstanceId)
                               (-t3-session-instance session)))
            (-t3-providers session)))

(defun -t3-model-spec (session)
  "Return the description of the selected model of SESSION, if known."
  (seq-find (lambda (m) (equal (plist-get m :id) (-t3-session-model session)))
            (plist-get (-t3-instance-spec session) :models)))

(defun -t3-option-name (id)
  "Return a readable name for the model option ID, such as \"fastMode\"."
  (let* ((case-fold-search nil)
         (words (downcase (replace-regexp-in-string
                           "\\([a-z]\\)\\([A-Z]\\)" "\\1 \\2" id))))
    (concat (upcase (substring words 0 1)) (substring words 1))))

(defun -t3-value-name (value)
  "Return a readable name for an option VALUE."
  (cond ((eq value t) "on")
        ((-t3-false-p value) "off")
        (t (format "%s" value))))

(defun -t3-config-options (session)
  "Return the config options of SESSION, as in `egent--session'."
  (let ((select (lambda (id name category value choices)
                  (list :id id :name name :category category :type "select"
                        :value value :choices choices))))
    (append
     (when (cdr (-t3-providers session))
       (list (funcall select "provider" "Provider" "provider"
                      (-t3-session-instance session)
                      (mapcar (lambda (p)
                                (cons (plist-get p :providerInstanceId)
                                      (or (plist-get p :displayName)
                                          (plist-get p :providerInstanceId))))
                              (-t3-providers session)))))
     (list (funcall select "model" "Model" "model" (-t3-session-model session)
                    (mapcar (lambda (m)
                              (cons (plist-get m :id)
                                    (or (plist-get m :label) (plist-get m :id))))
                            (plist-get (-t3-instance-spec session) :models))))
     (mapcar (lambda (o)
               (let* ((id (plist-get o :id))
                      (cell (assoc id (-t3-session-model-options session))))
                 (funcall select id (-t3-option-name id) nil
                          (if cell (cdr cell)
                            (or (plist-get o :default)
                                (seq-first (plist-get o :values))))
                          (mapcar (lambda (v) (cons v (-t3-value-name v)))
                                  (plist-get o :values)))))
             (plist-get (-t3-model-spec session) :options))
     (unless (-session-id session)
       (list (funcall select "runtimeMode" "Runtime mode" "permissions"
                      (or (-t3-session-runtime-mode session) "default")
                      (cons '("default" . "Server default")
                            (seq-filter
                             (lambda (m)
                               (member (car m)
                                       (or (-t3-list
                                            (plist-get (-t3-instance-spec session)
                                                       :runtimeModes))
                                           (mapcar #'car -t3-runtime-modes))))
                             -t3-runtime-modes))))))))

(defun -t3-update-options (session)
  "Report the config options of SESSION to the frontend."
  (-update-info session :options (-t3-config-options session)))

(defun -t3-model-selection (session)
  "Return the model selection of SESSION, for the MCP tools."
  `(:instanceId ,(-t3-session-instance session)
    :model ,(-t3-session-model session)
    ,@(when-let* ((options (-t3-session-model-options session)))
        `(:options ,(vconcat (mapcar (lambda (cell)
                                       (list :id (car cell) :value (cdr cell)))
                                     options))))))

(defun -t3-select-model (session model)
  "Select MODEL in SESSION, dropping the options it doesn't support."
  (setf (-t3-session-model session) model)
  (let ((specs (plist-get (-t3-model-spec session) :options)))
    (setf (-t3-session-model-options session)
          (seq-filter
           (lambda (cell)
             (when-let* ((spec (seq-find (lambda (o)
                                           (equal (plist-get o :id) (car cell)))
                                         specs)))
               (member (cdr cell) (-t3-list (plist-get spec :values)))))
           (-t3-session-model-options session)))))

(defun -t3-apply-option (session id value)
  "Set the option ID of SESSION to VALUE, locally."
  (pcase id
    ("provider"
     (unless (equal value (-t3-session-instance session))
       (setf (-t3-session-instance session) value
             (-t3-session-model-options session) nil)
       (-t3-select-model session (plist-get (seq-first (plist-get (-t3-instance-spec session)
                                                                  :models))
                                            :id))))
    ("model" (-t3-select-model session value))
    ("runtimeMode"
     (when (-session-id session)
       (error "The runtime mode can't change after the first prompt"))
     (setf (-t3-session-runtime-mode session)
           (unless (equal value "default") value)))
    (_ (setf (alist-get id (-t3-session-model-options session) nil nil #'equal)
             value))))

(defun -t3-configure (session)
  "Apply the model selection of SESSION to its thread, if any.
Return a futur."
  (if-let* ((id (-session-id session)))
      (-t3-call "t3_thread_configure"
                `(:threadId ,id :modelSelection ,(-t3-model-selection session)))
    (futur-done nil)))

;;; Timeline items

(defun -t3-item-state (item)
  "Return the part of ITEM that determines how it is displayed."
  (list (plist-get item :status) (plist-get item :title)
        (plist-get item :text)))

(defun -t3-final-p (item)
  "Return non-nil if timeline ITEM will not change any more."
  (not (member (plist-get item :status) '("pending" "running" "waiting"))))

(defun -t3-tool-status (status)
  "Translate a T3 item STATUS into an ACP tool call status."
  (pcase status
    ("pending" "pending")
    ((or "running" "waiting") "in_progress")
    ("completed" "completed")
    (_ "failed")))

(defun -t3-tool-title (item)
  "Return the title of ITEM, a timeline item shown as a tool call."
  (let* ((type (plist-get item :type))
         (label (or (cdr (assoc type -t3-item-labels)) type))
         (title (plist-get item :title))
         (tool (and (equal type "dynamic_tool")
                    (string-match "\"toolName\": *\"\\([^\"]+\\)\""
                                  (or (plist-get item :text) ""))
                    (match-string 1 (plist-get item :text)))))
    (cond (tool tool)
          ((and title (not (string-empty-p title))
                (not (string-equal-ignore-case title label)))
           (concat label ": " title))
          (t label))))

(defun -t3-visited-files (session)
  "Return the files visited in buffers that belong to SESSION's directory."
  (let ((directory (-session-directory session)))
    (seq-filter (lambda (file) (file-in-directory-p file directory))
                (delq nil (mapcar #'buffer-file-name (buffer-list))))))

(defun -t3-show-item (session item)
  "Display timeline ITEM in SESSION's buffer, or update it."
  (let ((id (plist-get item :itemId))
        (text (string-trim-right (or (plist-get item :text) "")))
        (final (-t3-final-p item)))
    (when (eq (plist-get item :textTruncated) t)
      (setq text (concat text "\n[…]")))
    (pcase (plist-get item :type)
      ("user_message"
       (if (member text (-t3-session-sent session))
           (setf (-t3-session-sent session)
                 (remove text (-t3-session-sent session)))
         (-update-message session id 'user text t)))
      ("assistant_message" (-update-message session id 'message text final))
      ("reasoning" (-update-message session id 'thought text final))
      ("checkpoint")                    ; nothing to show
      ("system_notice" (-notice session text))
      ("error" (-notice session text 'egent-error))
      ("approval_request"
       (when (equal (plist-get item :status) "waiting")
         (-notice session
                  (concat (or (plist-get item :title) "Approval requested")
                          (if (string-empty-p text) "" (concat "\n" text))
                          "\nApprove or deny it in the T3 web UI.")
                  'egent-permission)))
      ("user_input_request"
       (when (equal (plist-get item :status) "waiting")
         (-report-failure session (-t3-answer-questions session)
                          "Answering questions")))
      (type
       (-update-tool-call session id
                          :title (-t3-tool-title item)
                          :kind type
                          :status (-t3-tool-status (plist-get item :status))
                          :content `(( :type text :text ,text
                                       :face 'egent-activity))
                          :files (and final (-t3-visited-files session)))))))

(defun -t3-show-items (session items)
  "Display the timeline ITEMS of SESSION that are new or changed.
Advance the position of SESSION past the items in final form."
  (let ((settled t))
    (dolist (item items)
      (let ((id (plist-get item :itemId))
            (state (-t3-item-state item)))
        (unless (equal state (gethash id (-t3-session-items session)))
          (puthash id state (-t3-session-items session))
          (-t3-show-item session item))
        (if (and settled (-t3-final-p item))
            (setf (-t3-session-position session) (plist-get item :position))
          (setq settled nil))))))

(defun -t3-pump (session)
  "Read the new items of SESSION's thread and display them.
Return a futur of the thread's last read state, a plist with keys
:thread and :recentRuns, as returned by `t3_thread_read'."
  (named-let page ()
    (futur-let* ((value <- (-t3-call "t3_thread_read"
                                     `(:threadId ,(-session-id session)
                                       :view "activity" :limit 100
                                       :maxCharsPerItem 20000
                                       :afterPosition
                                       ,(-t3-session-position session))))
                 (items (-t3-list (plist-get value :items))))
      (-with-session session
        (-t3-show-items session items))
      (let ((title (plist-get (plist-get value :thread) :title)))
        (unless (equal title (-session-title session))
          (-update-info session :title title)))
      (if (and (eq (plist-get value :hasMore) t)
               ;; Make sure there is progress.
               (seq-find #'-t3-final-p items))
          (page)
        value))))

;;; Questions

(defun -t3-ask (session question)
  "Ask QUESTION, a plist from `t3_pending_request', in SESSION's buffer.
Return a futur of the answer."
  (let* ((options (-t3-list (plist-get question :options)))
         (multiple (eq (plist-get question :multiSelect) t)))
    (futur-let* ((label <- (-request-permission
                            session
                            (format "%s: %s" (plist-get question :header)
                                    (plist-get question :question))
                            (mapcar (lambda (o)
                                      (list :id (plist-get o :label)
                                            :name (plist-get o :label)))
                                    options))))
      (unless label
        (error "Question not answered"))
      (if multiple (vector label) label))))

(defun -t3-answer-questions (session)
  "Ask the pending questions of SESSION's thread and send the answers.
Return a futur."
  (let ((thread (-session-id session)))
    (futur-let* ((pending <- (-t3-call "t3_pending_request"
                                       `(:action "list" :threadId ,thread))))
      (named-let next ((ids (-t3-list (plist-get pending :requestIds))))
        (when ids
          (futur-let* ((request <- (-t3-call "t3_pending_request"
                                             `(:action "read" :threadId ,thread
                                               :requestId ,(car ids))))
                       (answers (make-hash-table :test #'equal))
                       (_ <- (named-let ask ((questions (-t3-list
                                                         (plist-get request
                                                                    :questions))))
                               (when questions
                                 (futur-let* ((answer <- (-t3-ask session
                                                                  (car questions))))
                                   (puthash (plist-get (car questions) :id)
                                            answer answers)
                                   (ask (cdr questions))))))
                       (_ <- (-t3-call "t3_pending_request"
                                       `(:action "respond" :threadId ,thread
                                         :requestId ,(car ids)
                                         :answers ,answers))))
            (next (cdr ids))))))))

;;; Polling

(defun -t3-active-p (status)
  "Return non-nil if the thread STATUS means that a run is in progress."
  (member status '("preparing" "queued" "starting" "running" "waiting")))

(defun -t3-run-status (session value)
  "Return the status of the run of SESSION's prompt turn, given VALUE.
VALUE is as returned by `t3_thread_read'.  Return nil if the run is
not known yet."
  (let* ((thread (plist-get value :thread))
         (latest (plist-get thread :latestRunId)))
    (unless (-t3-session-run session)
      ;; The run is the first one after those known before the prompt.
      (unless (equal latest (-t3-session-latest-run session))
        (setf (-t3-session-run session) latest)))
    (when-let* ((run (-t3-session-run session)))
      (plist-get (seq-find (lambda (r) (equal (plist-get r :runId) run))
                           (plist-get value :recentRuns))
                 :status))))

(defun -t3-follow (session)
  "Poll SESSION's thread until the run of the current prompt turn ends.
Return a futur of the stop reason."
  (futur-let* ((value <- (-t3-pump session))
               (status (-t3-run-status session value)))
    (pcase status
      ((or "completed" "settled") "end_turn")
      ((or "interrupted" "cancelled") "cancelled")
      ("failed" (error "The run failed"))
      ((and (pred stringp) (pred (not -t3-active-p))) status)
      (_
       (futur-let* ((_ <- (-t3-call "t3_thread_wait"
                                    `(:threadId ,(-session-id session)
                                      ,@(when-let* ((run (-t3-session-run
                                                          session)))
                                          `(:runId ,run))
                                      :timeoutMs ,(round (* 1000 egent-t3-poll-interval))))))
         (-t3-follow session))))))

(defun -t3-tick (session)
  "Check the idle SESSION for activity from elsewhere."
  (setf (-t3-session-timer session) nil)
  (when (-session-live-p session)
    (if (or (not (eq (-session-status session) 'ready))
            (-t3-session-polling session)
            (not (-session-id session)))
        (-t3-schedule session)
      (setf (-t3-session-polling session) t)
      (futur-bind (-t3-pump session)
                  (lambda (_)
                    (setf (-t3-session-polling session) nil)
                    (-t3-schedule session)
                    nil)
                  (lambda (err)
                    (setf (-t3-session-polling session) nil)
                    (-log "T3 polling failed: %s" (error-message-string err))
                    (-t3-schedule session)
                    nil)))))

(defun -t3-schedule (session)
  "Check SESSION for activity from elsewhere later."
  (when-let* ((delay egent-t3-idle-poll-interval))
    (unless (-t3-session-timer session)
      (setf (-t3-session-timer session)
            (run-at-time delay nil #'-t3-tick session)))))

;;; Projects

(defun -t3-projects ()
  "Return a futur of the list of live projects of the server."
  (futur-let* ((value <- (-t3-call "t3_project_list" '(:limit 100))))
    (seq-remove (lambda (p) (or (plist-get p :archivedAt)
                                (plist-get p :deletedAt)))
                (-t3-list (plist-get value :projects)))))

(defun -t3-project-of (directory projects)
  "Return the innermost project among PROJECTS containing DIRECTORY."
  (car (seq-sort-by
        (lambda (p) (length (plist-get p :workspaceRoot)))
        #'>
        (seq-filter (lambda (p)
                      (and (plist-get p :workspaceRoot)
                           (file-in-directory-p directory
                                                (plist-get p :workspaceRoot))))
                    projects))))

(defun -t3-find-project (directory)
  "Return a futur of the id of the T3 project for DIRECTORY.
This is the innermost project containing DIRECTORY.  If there is none,
register one, if `egent-t3-create-projects' allows."
  (futur-let* ((projects <- (-t3-projects))
               (project (-t3-project-of directory projects)))
    (cond
     (project (plist-get project :id))
     ((not egent-t3-create-projects)
      (error "No T3 project contains %s" (abbreviate-file-name directory)))
     (t
      (futur-let* ((created <- (-t3-call
                                "t3_project_create"
                                `(:title ,(file-name-nondirectory
                                           (directory-file-name directory))
                                  :workspaceRoot ,(directory-file-name
                                                   (expand-file-name directory))))))
        (or (plist-get created :id)
            (plist-get created :projectId)
            (plist-get (plist-get created :project) :id)))))))

(defun -t3-project-threads (project-id)
  "Return a futur of the threads of the project with PROJECT-ID.
If PROJECT-ID is nil, return the threads of all projects."
  (named-let page ((cursor 0) (threads nil))
    (futur-let* ((value <- (-t3-call "t3_thread_list"
                                     `(,@(if project-id
                                             `(:projectId ,project-id)
                                           '(:allProjects t))
                                       :cursor ,cursor :limit 100)))
                 (threads (append threads (-t3-list (plist-get value :threads)))))
      (if-let* ((next (plist-get value :nextCursor)))
          (page next threads)
        threads))))

;;;###autoload
(defun -t3-list-sessions (_provider directory)
  "Return a futur of the threads in DIRECTORY, or of all threads if nil."
  ;; The directory of a thread is the workspace root of its project, so
  ;; the threads in DIRECTORY are those of the projects inside it.
  (futur-let* ((projects <- (-t3-projects))
               (threads <-
                (if (not directory)
                    (-t3-project-threads nil)
                  (named-let each ((todo (seq-filter
                                          (lambda (p)
                                            (and (plist-get p :workspaceRoot)
                                                 (file-in-directory-p
                                                  (plist-get p :workspaceRoot)
                                                  directory)))
                                          projects))
                                   (threads nil))
                    (if (not todo)
                        (futur-done threads)
                      (futur-let* ((more <- (-t3-project-threads
                                             (plist-get (car todo) :id))))
                        (each (cdr todo) (append threads more))))))))
    (mapcar (lambda (thread)
              (list :id (plist-get thread :threadId)
                    :title (plist-get thread :title)
                    :directory
                    (plist-get (seq-find (lambda (p)
                                           (equal (plist-get p :id)
                                                  (plist-get thread :projectId)))
                                         projects)
                               :workspaceRoot)
                    :updated (plist-get thread :updatedAt)))
            threads)))
(defun -t3-initial-selection (session)
  "Choose the provider and model of SESSION from its config and the defaults."
  (let* ((config (cdr (-session-provider session)))
         (caps (-t3-session-capabilities session))
         (providers (-t3-providers session))
         (find (lambda (id)
                 (seq-find (lambda (p) (equal (plist-get p :providerInstanceId) id))
                           providers)))
         (instance (or (plist-get config :provider)
                       (and (funcall find (plist-get caps :inheritedProviderInstanceId))
                            (plist-get caps :inheritedProviderInstanceId))
                       (plist-get (car providers) :providerInstanceId)
                       (error "The server has no usable provider"))))
    (setf (-t3-session-instance session) instance)
    (-t3-select-model session
                      (or (plist-get config :model)
                          (and (equal instance (plist-get caps :inheritedProviderInstanceId))
                               (plist-get caps :inheritedModel))
                          (plist-get (seq-first (plist-get (funcall find instance)
                                                           :models))
                                     :id)))))

(defun -t3-load-thread (session)
  "Load the existing thread of SESSION: its settings and timeline.
Return a futur."
  (let ((id (-session-id session)))
    (futur-let* ((config <- (-t3-call "t3_thread_configure" `(:threadId ,id)))
                 (selection (plist-get config :modelSelection)))
      (setf (-t3-session-instance session) (plist-get selection :instanceId)
            (-t3-session-model session) (plist-get selection :model)
            (-t3-session-model-options session)
            (mapcar (lambda (o) (cons (plist-get o :id) (plist-get o :value)))
                    (plist-get selection :options))
            (-t3-session-runtime-mode session) (plist-get config :runtimeMode))
      (-update-info session
                    :modes nil
                    :mode nil
                    :options (-t3-config-options session))
      (futur-let* ((value <- (-t3-pump session)))
        (setf (-t3-session-latest-run session)
              (plist-get (plist-get value :thread) :latestRunId))
        nil))))

(cl-defmethod -session-start ((session -t3-session))
  (futur-let* ((caps <- (-t3-call "orchestrator_capabilities")))
    (setf (-t3-session-capabilities session) caps)
    (if (-session-id session)
        (futur-let* ((_ <- (-t3-load-thread session)))
          (-t3-schedule session)
          nil)
      (futur-let* ((project <- (-t3-find-project (-session-directory session))))
        (setf (-t3-session-project-id session) project)
        (-t3-initial-selection session)
        (let ((config (cdr (-session-provider session))))
          (pcase-dolist (`(,id . ,value) (plist-get config :options))
            (-t3-apply-option session id value))
          (-update-info session
                        :modes -t3-interaction-modes
                        :mode (or (plist-get config :mode) "default")
                        :options (-t3-config-options session)))
        nil))))

(defun -t3-launch (session text)
  "Create the thread of SESSION with TEXT as first prompt.
Return a futur."
  (futur-let* ((result <- (-t3-call
                           "t3_thread_launch"
                           `(:title "New thread"
                             :generateTitle t
                             :projectId ,(-t3-session-project-id session)
                             :message ,text
                             :modelSelection ,(-t3-model-selection session)
                             :interactionMode ,(or (-session-mode session) "default")
                             ,@(when-let* ((mode (-t3-session-runtime-mode
                                                  session)))
                                 `(:runtimeMode ,mode))))))
    (setf (-session-id session) (plist-get result :threadId)
          (-t3-session-run session) (plist-get result :runId))
    ;; The modes can't change from now on.
    (-update-info session
                  :modes nil
                  :mode nil
                  :options (-t3-config-options session))
    nil))

(cl-defmethod -session-prompt ((session -t3-session) text)
  (setf (-t3-session-run session) nil)
  (push text (-t3-session-sent session))
  (futur-let* ((_ <- (if (-session-id session)
                         (futur-let* ((result <- (-t3-call
                                                  "t3_thread_send"
                                                  `(:threadId ,(-session-id session)
                                                    :message ,text
                                                    :mode "queue"))))
                           (setf (-t3-session-run session)
                                 (plist-get result :runId))
                           nil)
                       (-t3-launch session text)))
               (reason <- (-t3-follow session)))
    (setf (-t3-session-latest-run session) (-t3-session-run session))
    (-t3-schedule session)
    reason))

(cl-defmethod -session-cancel ((session -t3-session))
  (when-let* ((thread (-session-id session)))
    (-report-failure session
                     (-t3-call "t3_thread_interrupt"
                               `(:threadId ,thread
                                 ,@(when-let* ((run (-t3-session-run session)))
                                     `(:runId ,run))))
                     "Cancelling")))

(cl-defmethod -session-set-mode ((session -t3-session) mode-id)
  (if (-session-id session)
      (futur-failed
       (list 'error "The mode can't change after the first prompt"))
    (-update-info session :mode mode-id)
    (futur-done nil)))

(cl-defmethod -session-set-option ((session -t3-session) option-id value)
  (condition-case err
      (progn
        (-t3-apply-option session option-id value)
        (futur-let* ((_ <- (-t3-configure session)))
          (-t3-update-options session)
          nil))
    (error (futur-failed err))))

(cl-defmethod -session-close ((session -t3-session))
  ;; The thread lives on in the server; just stop watching it.
  (when-let* ((timer (-t3-session-timer session)))
    (cancel-timer timer)
    (setf (-t3-session-timer session) nil)))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent--"))
;; End:

(provide 'egent-t3)
;;; egent-t3.el ends here
