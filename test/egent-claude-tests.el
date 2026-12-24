;;; egent-claude-tests.el --- Tests for the Claude Code backend of Egent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Augusto Stoffel

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; These tests run Egent against fake-claude.py, a scripted stand-in for
;; `claude' in its stream-json mode.  They need Python with the package
;; claude-agent-sdk, which the backend uses to start Claude Code and to
;; read saved sessions; otherwise the tests are skipped.

;;; Code:

(require 'egent-tests)
(require 'egent-claude)

(defconst -claude-script
  (expand-file-name "fake-claude.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defconst -sdk-p
  (eq 0 (ignore-errors
          (call-process "python" nil nil nil "-P" "-c" "import claude_agent_sdk")))
  "Whether the Python SDK is installed, which the backend needs.")

(defun -fake-properties (&optional config-directory wrapper)
  "Return the provider properties to use the fake Claude Code.
CONFIG-DIRECTORY is where the SDK finds saved sessions, and WRAPPER a
command to put in front of that, as for `:wrapper'."
  `(:claude-command (,-claude-script)
    :wrapper ,(append wrapper
                      (when config-directory
                        (list "env" (format "CLAUDE_CONFIG_DIR=%s"
                                            config-directory))))))

(defmacro -with-claude-session (&rest body)
  "Run BODY in the buffer of a new session with the fake Claude Code."
  (declare (indent 0) (debug t))
  `(let* ((egent-logging-level 3)
          (_ (when (get-buffer "*egent-log*") (kill-buffer "*egent-log*")))
          (egent-providers `((fake :backend claude ,@(-fake-properties))))
          (buffer (egent--new-session 'fake temporary-file-directory))
          (-session (buffer-local-value 'egent--session buffer)))
     (unwind-protect
         (with-current-buffer buffer
           (-wait (lambda () (eq (egent--session-status -session) 'ready)))
           ,@body)
       (let ((kill-buffer-query-functions nil))
         (kill-buffer buffer)))))

(defun -stderr ()
  "Return what the fake Claude Code wrote to its standard error, as logged."
  (with-current-buffer "*egent-log*"
    (buffer-string)))

(defun -answer (name)
  "Answer the pending permission request with the option called NAME."
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) name)))
    (egent-answer)))

(ert-deftest egent-claude-start ()
  (-with-claude-session
    (let ((header (-header-line)))
      (should (string-match-p "mode: Default" header))
      ;; Claude Code only tells the model with the first message.
      (should-not (string-match-p "model:" header)))
    ;; The same goes for the id of a new session.
    (should (null (egent--session-id -session)))
    (-send "hello")
    (should (string-match-p "model: fake-model-1" (-header-line)))
    (should (equal (egent--session-id -session) "fake-claude-session"))
    (should (equal (mapcar #'car (egent--session-commands -session))
                   '("compact" "review")))
    (should (equal (alist-get 'annotation (cdr (assoc "compact" (egent--session-commands -session))))
                   "<focus>"))
    (should (null (alist-get 'annotation (cdr (assoc "review" (egent--session-commands -session))))))))

(ert-deftest egent-claude-message-and-thought ()
  (-with-claude-session
    (-send "hello")
    (should (string-match-p "Hello \\*world\\*" (-visible-text)))
    (should (string-suffix-p "\nLet me think."
                             (-block-text (-block-of-type 'thought))))
    (should (equal (-block-text (-block-of-type 'message))
                   "Hello *world*"))
    (should (equal (egent--session-token-usage -session) '(15 . 200000)))
    (should (equal (egent--session-token-cost -session) '(0.25 . "USD")))
    (should (string-match-p "cost: 0.25 USD" (-header-line)))))

(ert-deftest egent-claude-fork-point ()
  (-with-claude-session
    (-send "hello")
    ;; Streamed messages have the id the API gave them.
    (should (equal (alist-get 'id (-block-of-type 'message))
                   '(message "msg_1" . 1)))
    (let* ((script-args nil)
           (fork-point
            (lambda (marker)
              (cl-letf (((symbol-function 'egent-claude--run-script)
                         (lambda (_config _script &rest args)
                           (setq script-args args)
                           (futur-done nil))))
                (egent--fork-session 'claude (assq 'fake egent-providers) "sid" marker)
                (cadr script-args))))
           (end (copy-marker egent--output-marker))
           (start (save-excursion (goto-char (point-min))
                                  (let ((case-fold-search nil))
                                    (search-forward "Hello"))
                                  (point-marker))))
      (setf (alist-get 'fake egent-providers) '(:backend claude))
      ;; After the message, or inside it, the fork point is its message.
      (should (equal (funcall fork-point end) "msg_1"))
      (should (equal (funcall fork-point start) "msg_1"))
      (should (equal (funcall fork-point nil) ""))
      ;; Replayed messages are told apart by their transcript entries.
      (egent--update-message -session "uuid-a" 'user "Question" t)
      (egent--update-message -session '("uuid-b" . 0) 'message "Answer" t)
      (should (equal (funcall fork-point (copy-marker egent--output-marker))
                     "uuid-b"))
      (should-error (funcall fork-point (copy-marker (point-min)))
                    :type 'user-error))))

(ert-deftest egent-claude-generate-title ()
  "Claude Code is asked to title the latest prompts, until it succeeds."
  (-with-claude-session
    (should-not (egent--session-title -session))
    ;; The first attempt, after this prompt, fails.
    (-send (make-string 600 ?x))
    (-wait (lambda () (eql 9 (egent-claude--session-title-attempts -session))))
    (should-not (egent--session-title -session))
    (-send "second prompt")
    (-wait (lambda () (egent--session-title -session)))
    (should (equal (egent--session-title -session) "Generated title"))
    (should (string-match-p "title-persist=True" (-stderr)))
    ;; Each prompt is cut to 500 characters.
    (should (string-match-p "description=x\\{500\\}$" (-stderr)))
    (should (string-match-p "stderr [^\n]*: second prompt" (-stderr)))
    (should (string-match-p "Generated title" (-header-line)))))

(ert-deftest egent-claude-permission-allow ()
  (-with-claude-session
    (-send "tool" t)
    (-wait (lambda () egent--pending-elicitations))
    (let ((text (-visible-text)))
      (should (string-match-p "Permission request: Edit egent-fake/file.txt" text))
      (should (string-match-p "^-one$" text))
      (should (string-match-p "^\\+two$" text)))
    (-answer "Allow")
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "^[^\n]*> Allow$" text))
      (should (string-match-p "✓ Edit" text))
      (should (string-match-p "Edited\\." text)))
    (should (string-match-p "\"behavior\": \"allow\"" (-stderr)))
    (should-not (string-match-p "updatedPermissions" (-stderr)))))

(ert-deftest egent-claude-permission-always ()
  (-with-claude-session
    (-send "tool" t)
    (-wait (lambda () egent--pending-elicitations))
    ;; Long button labels are truncated.
    (should (string-match-p "\\[Allow, and switch t…\\]" (-visible-text)))
    (-answer "Allow, and switch to mode acceptEdits")
    (-wait #'-idle-p)
    (should (string-match-p "updatedPermissions.*acceptEdits" (-stderr)))))

(ert-deftest egent-claude-permission-deny ()
  (-with-claude-session
    (-send "tool" t)
    (-wait (lambda () egent--pending-elicitations))
    (-answer "Deny")
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "✗ Edit" text))
      (should (string-match-p "Denied\\." text)))))

(ert-deftest egent-claude-permission-cancel ()
  (-with-claude-session
    (-send "tool" t)
    (-wait (lambda () egent--pending-elicitations))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "Cancelled\\." text))
      (should-not (string-match-p "Prompt turn failed" text)))))

(ert-deftest egent-claude-cancel ()
  (-with-claude-session
    (-send "slow" t)
    (-wait (lambda () (string-match-p "Working" (-visible-text))))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)
    (should (string-match-p "Cancelled\\." (-visible-text)))))

(ert-deftest egent-claude-close-while-busy ()
  (-with-claude-session
    (-send "slow" t)
    (-wait (lambda () (string-match-p "Working" (-visible-text))))
    (let* ((proc (egent-claude--session-process -session))
           (buffer (process-buffer proc)))
      (setf (egent--session-status -session) 'dead)
      (egent--session-close -session)
      (should-not (process-live-p proc))
      (-wait (lambda () (not (buffer-live-p buffer)))))
    (should-not (string-match-p "Prompt turn failed\\|terminated" (-visible-text)))))

(ert-deftest egent-claude-failure ()
  (-with-claude-session
    (-send "fail")
    (should (string-match-p "Prompt turn failed: Boom" (-visible-text)))
    (should (eq (egent--session-status -session) 'ready))))

(ert-deftest egent-claude-ask-question ()
  (-with-claude-session
    (-send "ask" t)
    (-wait (lambda () egent--pending-elicitations))
    (should (string-match-p "Question (Pick): Which\\?" (-visible-text)))
    (should (equal (egent--mode-line-process) ":Question"))
    (-answer "Blue")
    (-wait #'-idle-p)
    (should (string-match-p "You chose Blue" (-visible-text)))
    ;; The boolean flag of the question must stay a boolean.
    (should (string-match-p "\"multiSelect\": false" (-stderr)))))

(ert-deftest egent-claude-model-from-init ()
  (-with-claude-session
    ;; "initialize" does not report the model, so it is unknown at first.
    (should-not (egent-claude--session-model -session))
    (-send "hello")
    ;; The model announced at the start of the first turn is taken.
    (should (equal (egent-claude--session-model -session) "fake-model-1"))
    ;; A model we chose ourselves is not overwritten by later turns.
    (futur-blocking-wait-to-get-result
     (egent--session-set-options -session '(("model" . "haiku"))) 5)
    (-send "hello")
    (should (equal (egent-claude--session-model -session) "haiku"))))

(ert-deftest egent-claude-set-mode-option-title ()
  (-with-claude-session
    (futur-blocking-wait-to-get-result (egent--session-set-options -session '(("mode" . "plan"))) 5)
    (should (equal (egent-claude--session-mode -session) "plan"))
    (should (string-match-p "mode: Plan" (-header-line)))
    (futur-blocking-wait-to-get-result
     (egent--session-set-options -session '(("model" . "haiku"))) 5)
    (should (equal (egent-claude--session-model -session) "haiku"))
    (should (string-match-p "model: Haiku" (-header-line)))
    (should (string-match-p "model=haiku" (-stderr)))
    (futur-blocking-wait-to-get-result
     (egent--session-rename -session "A new title") 5)
    (should (equal (egent--session-title -session) "A new title"))))

(ert-deftest egent-claude-modes-and-thinking ()
  (let* ((egent-logging-level 3)
         (_ (when (get-buffer "*egent-log*") (kill-buffer "*egent-log*")))
         (egent-providers
          `((fake :backend claude
                  :options (("thinking-display" . "summarized"))
                  ,@(-fake-properties))))
         (buffer (egent--new-session 'fake temporary-file-directory))
         (-session (buffer-local-value 'egent--session buffer)))
    (unwind-protect
        (with-current-buffer buffer
          (-wait (lambda () (eq (egent--session-status -session) 'ready)))
          (let ((modes (mapcar #'car (egent-claude--available-modes -session))))
            (should (member "auto" modes))
            (should-not (member "bypassPermissions" modes))
            (should (equal (seq-take modes 3) '("default" "acceptEdits" "plan"))))
          ;; The thinking display is requested through the provider options.
          (should (string-match-p "thinking=summarized tokens=None" (-stderr)))
          ;; A model without auto mode takes the mode away, and leaves it.
          (futur-blocking-wait-to-get-result (egent--session-set-options -session '(("mode" . "auto"))) 5)
          (futur-blocking-wait-to-get-result
           (egent--session-set-options -session '(("model" . "legacy"))) 5)
          (should-not (assoc "auto" (egent-claude--available-modes -session)))
          (-wait (lambda () (equal (egent-claude--session-mode -session) "acceptEdits")))
          (futur-blocking-wait-to-get-result
           (egent--session-set-options -session '(("model" . "haiku"))) 5)
          (should (assoc "auto" (egent-claude--available-modes -session))))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buffer)))))

(ert-deftest egent-claude-allow-bypass ()
  (let* ((egent-providers `((fake :backend claude :allow-bypass t
                                  ,@(-fake-properties))))
         (buffer (egent--new-session 'fake temporary-file-directory))
         (-session (buffer-local-value 'egent--session buffer)))
    (unwind-protect
        (with-current-buffer buffer
          (-wait (lambda () (eq (egent--session-status -session) 'ready)))
          (should (assoc "bypassPermissions" (egent-claude--available-modes -session)))
          (should (member "--allow-dangerously-skip-permissions"
                          (process-command (egent-claude--session-process -session)))))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buffer)))))

(ert-deftest egent-claude-thinking-display-default ()
  ;; Without a "thinking-display" option, no request is sent.
  (-with-claude-session
    (should-not (string-match-p "thinking=" (-stderr)))
    (should-not (egent-claude--session-thinking-display -session))))

(defun -steer (text)
  "Type TEXT at the prompt and send it right away, as a steering message."
  (goto-char (point-max))
  (insert text)
  (egent-send-immediately))

(ert-deftest egent-claude-steer ()
  (-with-claude-session
    (-send "slow" t)
    (-wait (lambda () (string-match-p "Working" (buffer-string))))
    (-steer "now")
    ;; The text is sent right away, to join the turn, and is not queued.
    (-wait (lambda () (string-match-p "steered=now priority=next uuid=True"
                                      (-stderr))))
    (should-not (egent--session-queue -session))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)))

(ert-deftest egent-claude-steer-joins-turn ()
  (-with-claude-session
    (-send "work" t)
    (-wait (lambda () (string-match-p "Working" (buffer-string))))
    (-send "after" t)
    (-steer "this")
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "Steered: this\\(.\\|\n\\)*You said: after" text))
      (should-not (string-match-p "Prompt turn ended" text)))
    ;; The queued prompt waited for the end of the turn.
    (should-not (string-match-p "steered=after" (-stderr)))))

(ert-deftest egent-claude-steer-next-turn ()
  "A steering message that misses the turn of Claude Code starts the next.
The turn lasts until that one ends."
  (-with-claude-session
    (-send "late" t)
    (-wait (lambda () (string-match-p "Working" (buffer-string))))
    (-send "after" t)
    (-steer "this")
    ;; After the first result, which reports the cost, the turn goes on.
    (-wait (lambda () (egent--session-token-cost -session)))
    (should (egent--session-turn -session))
    (should (equal (mapcar #'cdr (egent--session-queue -session)) '("after")))
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "You said: this\\(.\\|\n\\)*You said: after" text))
      (should-not (string-match-p "Prompt turn ended" text)))
    (should-not (string-match-p "steered=after" (-stderr)))))

(ert-deftest egent-claude-steer-now ()
  "With the steering style `now', the message goes with priority \"now\".
Claude Code then ends its turn and starts a new one with the message,
as the fake one does with the prompt \"late\"."
  (let ((egent-claude-steering-style 'now))
    (-with-claude-session
      (-send "late" t)
      (-wait (lambda () (string-match-p "Working" (buffer-string))))
      (-steer "this")
      (-wait #'-idle-p)
      (should (string-match-p "steered=this priority=now uuid=True" (-stderr)))
      (let ((text (-visible-text)))
        (should (string-match-p "You said: this" text))
        (should-not (string-match-p "Prompt turn ended" text))))))

(ert-deftest egent-claude-cancel-steering ()
  "Cancelling a turn discards the steering messages Claude Code holds."
  (-with-claude-session
    (-send "slow" t)
    (-wait (lambda () (string-match-p "Working" (buffer-string))))
    (-steer "this")
    (-wait (lambda () (string-match-p "steered=this" (-stderr))))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)
    ;; The fake Claude Code would start the next turn after 0.3 seconds.
    (accept-process-output nil 0.6)
    (let ((text (-visible-text)))
      (should (string-match-p "Cancelled\\." text))
      (should-not (string-match-p "You said: this" text)))
    (should (eq (egent--session-status -session) 'ready))))

(ert-deftest egent-claude-steer-queue ()
  (-with-claude-session
    (-send "slow" t)
    (-wait (lambda () (string-match-p "Working" (buffer-string))))
    (-send "one" t)
    (-send "two" t)
    (should (= 2 (length (egent--session-queue -session))))
    ;; With point on a prompt, send only that one.
    (goto-char (car (nth 1 (egent--session-queue -session))))
    (egent-clear-queue t)
    (-wait (lambda () (string-match-p "steered=two" (-stderr))))
    (should-not (string-match-p "steered=one" (-stderr)))
    (should (equal (mapcar #'cdr (egent--session-queue -session)) '("one")))
    ;; At the prompt, send the rest.
    (goto-char (point-max))
    (egent-clear-queue t)
    (-wait (lambda () (string-match-p "steered=one" (-stderr))))
    (should-not (egent--session-queue -session))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)))

(ert-deftest egent-claude-queue ()
  (-with-claude-session
    (-send "one" t)
    (-send "two" t)
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "You said: one" text))
      (should (string-match-p "You said: two" text)))))

(ert-deftest egent-claude-agent-exit ()
  (-with-claude-session
    (-send "die" t)
    (-wait (lambda () (eq (egent--session-status -session) 'dead)))
    (let ((text (-visible-text)))
      (should (string-match-p "Agent terminated" text))
      (should (string-match-p "fatal: dying" (-stderr))))))

(ert-deftest egent-claude-missing-command ()
  (let* ((egent-providers '((nope :backend claude
                                  :claude-command ("egent-no-such-program-xyz"))))
         (buffer (egent--new-session 'nope temporary-file-directory)))
    (unwind-protect
        (with-current-buffer buffer
          (-wait (lambda () (eq (egent--session-status
                                 (buffer-local-value 'egent--session buffer))
                                'dead)))
          (should (string-match-p "egent-no-such-program-xyz" (-visible-text))))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buffer)))))

(defconst -saved-id "11111111-1111-4111-8111-111111111111"
  "Id of the saved session in the tests.  The SDK insists on UUIDs.")

(defun -write-transcript (dir id cwd entries)
  "Write a transcript of session ID in CWD with ENTRIES below config DIR."
  (let* ((project (replace-regexp-in-string "[^[:alnum:]]" "-" (directory-file-name cwd)))
         (file (expand-file-name (format "projects/%s/%s.jsonl" project id) dir)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (dolist (entry (cons `((type . "user") (uuid . "u0") (sessionId . ,id)
                             (timestamp . "2026-01-01T10:00:00.000Z")
                             (cwd . ,(directory-file-name cwd))
                             (message . ((role . "user") (content . "first question"))))
                           entries))
        (insert (json-serialize entry) "\n")))
    file))

(defun -saved-session (dir id cwd)
  "Write a transcript of session ID in CWD, below config DIR, with a tool call."
  (-write-transcript
   dir id cwd
   `(((type . "custom-title") (customTitle . "Chosen title") (sessionId . ,id))
     ((type . "assistant") (uuid . "a1") (parentUuid . "u0") (sessionId . ,id)
      (timestamp . "2026-01-01T10:00:01.000Z")
      (message . ((id . "m1") (role . "assistant")
                  (content . [((type . "text") (text . "An answer"))
                              ((type . "tool_use") (id . "tu1") (name . "Bash")
                               (input . ((command . "ls"))))]))))
     ((type . "user") (uuid . "u1") (parentUuid . "a1") (sessionId . ,id)
      (timestamp . "2026-01-01T10:00:02.000Z")
      (message . ((role . "user")
                  (content . [((type . "tool_result") (tool_use_id . "tu1")
                               (content . "file-a"))])))))))

(ert-deftest egent-claude-list-and-resume ()
  (skip-unless -sdk-p)
  (let* ((dir (make-temp-file "egent-claude-config" t))
         (cwd (file-name-as-directory (expand-file-name temporary-file-directory))))
      (unwind-protect
        (progn
          (-saved-session dir -saved-id cwd)
          (-write-transcript dir "22222222-2222-4222-8222-222222222222" "/some/other/dir" nil)
          (let ((egent-providers `((fake :backend claude ,@(-fake-properties dir)))))
            (let ((sessions (futur-blocking-wait-to-get-result
                             (egent--provider-sessions 'fake cwd) 10)))
              (should (equal (mapcar (lambda (s) (alist-get 'id s)) sessions)
                             (list -saved-id)))
              (should (equal (alist-get 'title (car sessions)) "Chosen title")))
            (should (= 2 (length (futur-blocking-wait-to-get-result
                                  (egent--provider-sessions 'fake nil) 10))))
            (let* ((buffer (egent--new-session 'fake cwd -saved-id))
                   (-session (buffer-local-value 'egent--session buffer)))
              (unwind-protect
                  (with-current-buffer buffer
                    (-wait (lambda () (eq (egent--session-status -session) 'ready)))
                    (let ((text (-visible-text)))
                      (should (string-match-p "first question" text))
                      (should (string-match-p "An answer" text))
                      (should (string-match-p "✓ ls" text)))
                    (should (equal (egent--session-id -session) -saved-id)))
                (let ((kill-buffer-query-functions nil))
                  (kill-buffer buffer))))))
      (delete-directory dir t))))

(ert-deftest egent-claude-exec-command ()
  "Everything runs through `:wrapper', including finding sessions."
  (skip-unless -sdk-p)
  (let* ((dir (make-temp-file "egent-claude-config" t))
         (log (expand-file-name "exec.log" dir))
         (cwd (file-name-as-directory (expand-file-name temporary-file-directory))))
      (unwind-protect
        (progn
          (-saved-session dir -saved-id cwd)
          (let ((egent-providers
                 `((fake :backend claude
                         ,@(-fake-properties
                            dir `("sh" "-c" "echo \"$1\" >> \"$0\"; exec \"$@\""
                                  ,log))))))
            (should (equal (mapcar (lambda (s) (alist-get 'id s))
                                   (futur-blocking-wait-to-get-result
                                    (egent--provider-sessions 'fake cwd) 10))
                           (list -saved-id)))
            (let* ((buffer (egent--new-session 'fake cwd -saved-id))
                   (-session (buffer-local-value 'egent--session buffer)))
              (unwind-protect
                  (with-current-buffer buffer
                    (-wait (lambda () (eq (egent--session-status -session) 'ready))))
                (let ((kill-buffer-query-functions nil))
                  (kill-buffer buffer)))))
          (let ((calls (with-temp-buffer
                         (insert-file-contents log)
                         (split-string (buffer-string) "\n" t))))
            ;; Listing, starting Claude Code, and reading the transcript.
            (should (equal calls '("env" "env" "env")))))
      (delete-directory dir t))))

(ert-deftest egent-claude-run-cli-command ()
  ;; The command runs as sessions do, with the provider's `:claude-command',
  ;; and wrapper, in a buffer.
  (let* ((egent-providers '((fake :backend claude
                                  :claude-command ("sh" "-c" "echo \"$0 $1 $FOO\"")
                                  :wrapper ("env" "FOO=bar"))))
         (buffer (egent-claude-run-cli-command 'fake "auth \"two words\"")))
    (unwind-protect
        (with-current-buffer buffer
          (-wait (lambda () (not (process-live-p (get-buffer-process buffer)))))
          (should (string-match-p "^auth two words bar$" (buffer-string))))
      (kill-buffer buffer))))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent-tests--"))
;; End:

(provide 'egent-claude-tests)
;;; egent-claude-tests.el ends here
