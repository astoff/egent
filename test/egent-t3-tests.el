;;; egent-t3-tests.el --- Tests for the T3 backend of Egent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Augusto Stoffel

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; These tests replace `egent-t3--call' by a scripted fake server.  The
;; timeline of a run unfolds over successive reads of the thread, and
;; depends on the first word of the prompt:
;;
;;   ask    ask a question, then report the answer
;;   fail   fail the run
;;   slow   keep running until interrupted
;;   other  think, use a tool and answer "Hello *world*"

;;; Code:

(require 'egent-tests)
(require 'egent-t3)

;; Set globally, since futur continuations don't see `let' bindings.
(setq egent-t3-idle-poll-interval nil)

(defvar -t3-items nil
  "Items of the fake thread, in order.")

(defvar -t3-runs nil
  "Runs of the fake thread, an alist (ID . STATUS), newest first.")

(defvar -t3-script nil
  "Functions to call on the next reads of the fake thread, one per read.")

(defvar -t3-calls nil
  "Tool calls received by the fake server, newest first.")

(defvar -t3-answers nil
  "Answers received by the fake server.")

(defun -t3-item (type status text &optional id)
  "Add or update an item of TYPE with STATUS and TEXT and return it.
If ID is an existing item id, update that item."
  (if-let* ((item (and id (seq-find (lambda (i) (equal (alist-get 'itemId i) id))
                                    -t3-items))))
      (progn (setf (alist-get 'status item) status)
             (setf (alist-get 'text item) text))
    (let ((item `((itemId . ,(or id (format "item-%s" (length -t3-items))))
                  (position . ,(length -t3-items))
                  (type . ,type) (status . ,status) (text . ,text)
                  (title) (textTruncated . :false))))
      (setq -t3-items (append -t3-items (list item)))
      item)))

(defun -t3-set-run-status (status)
  "Set the status of the latest run to STATUS."
  (setcdr (car -t3-runs) status))

(defun -t3-start-run (text)
  "Start a run for the prompt TEXT and return its id."
  (let ((run (format "run-%s" (length -t3-runs)))
        (command (car (split-string text))))
    (push (cons run "running") -t3-runs)
    (-t3-item "user_message" "completed" text)
    (setq -t3-script
          (pcase command
            ("ask"
             (list (lambda () (-t3-item "user_input_request" "waiting"
                                        "[]" "question"))))
            ("fail"
             (list (lambda () (-t3-set-run-status "failed"))))
            ("slow"
             (list (lambda () (-t3-item "assistant_message" "running"
                                        "Working" (concat "slow" run)))))
            (_
             (list (lambda ()
                     (-t3-item "reasoning" "completed" "Let me think.")
                     (-t3-item "dynamic_tool" "running"
                               "{\"toolName\": \"Read\"}" (concat "tool" run)))
                   (lambda ()
                     (-t3-item "dynamic_tool" "completed"
                               "{\"toolName\": \"Read\", \"output\": \"ok\"}" (concat "tool" run))
                     (-t3-item "assistant_message" "running" "Hello" (concat "answer" run)))
                   (lambda ()
                     (-t3-item "assistant_message" "completed" "Hello *world*"
                               (concat "answer" run))
                     (-t3-set-run-status "completed"))))))
    run))

(defun -t3-read (args)
  "Answer a `t3_thread_read' call with ARGS."
  (when-let* ((step (pop -t3-script)))
    (funcall step))
  (let ((after (alist-get 'afterPosition args)))
    `((thread . ((threadId . "thread-1") (title . "Fake thread")
                 (status . ,(if (equal (cdar -t3-runs) "running") "running" "idle"))
                 (latestRunId . ,(caar -t3-runs))))
      (recentRuns . ,(vconcat (mapcar (lambda (r) `((runId . ,(car r)) (status . ,(cdr r))))
                                      -t3-runs)))
      (items . ,(vconcat (mapcar #'copy-alist
                                 (seq-filter (lambda (i) (> (alist-get 'position i) after))
                                             -t3-items))))
      (hasMore . :false))))

(defconst -t3-capabilities
  '((inheritedProviderInstanceId . "claudeAgent")
    (inheritedModel . "claude-opus-5-5")
    (providers . [((providerInstanceId . "claudeAgent") (displayName . "Claude")
                   (models . [((id . "claude-opus-5-5") (label . "Opus")
                               (options . [((id . "effort") (values . ["low" "high"])
                                            (default . "high"))]))
                              ((id . "claude-haiku-5-5") (label . "Haiku"))])
                   (constraints . []))
                  ((providerInstanceId . "off") (models . [((id . "x"))])
                   (constraints . ["Disabled"]))]))
  "Capabilities of the fake server.")

(defun -t3-fake-call (name args)
  "Answer the call of tool NAME with ARGS, or signal an error."
  (push (cons name args) -t3-calls)
  (pcase name
    ("orchestrator_capabilities" -t3-capabilities)
    ("t3_thread_list"
     '((threads . [((threadId . "thread-old") (projectId . "project-1")
                    (title . "Old thread") (updatedAt . "2026-11-27T10:00:00Z"))])))
    ("t3_project_list"
     `((projects . [((id . "project-1") (title . "tmp")
                     (workspaceRoot . ,(directory-file-name temporary-file-directory)))])))
    ("t3_thread_launch"
     `((threadId . "thread-1") (runId . ,(-t3-start-run (alist-get 'message args)))))
    ("t3_thread_send"
     `((runId . ,(-t3-start-run (alist-get 'message args)))))
    ("t3_thread_read" (-t3-read args))
    ("t3_thread_wait" '((status . "running")))
    ("t3_thread_interrupt"
     (-t3-set-run-status "interrupted")
     '((status . "interrupted")))
    ("t3_thread_configure" '((ok . t)))
    ("t3_pending_request"
     (pcase (alist-get 'action args)
       ("list" '((requestIds . ["request-1"])))
       ("read" '((questions . [((id . "q1") (header . "Color") (question . "Which?")
                                (options . [((label . "Red")) ((label . "Blue"))]))])))
       ("respond"
        (setq -t3-answers (alist-get 'answers args))
        (-t3-item "user_input_request" "completed" "[]" "question")
        (-t3-item "assistant_message" "completed"
                  (concat "You chose " (gethash "q1" -t3-answers)))
        (-t3-set-run-status "completed")
        '((ok . t)))))
    (_ (error "T3: Unknown tool %s" name))))

(defmacro -with-t3-session (&rest body)
  "Run BODY in the buffer of a new session with the fake T3 server."
  (declare (indent 0) (debug t))
  `(let ((egent-providers '((t3 :backend t3)))
         (-t3-items nil)
         (-t3-runs nil)
         (-t3-script nil)
         (-t3-calls nil)
         (-t3-answers nil))
     (cl-letf (((symbol-function 'egent-t3--call)
                (lambda (name &optional args _retried)
                  (futur-new
                   (lambda (futur)
                     (run-at-time
                      0 nil
                      (lambda ()
                        (condition-case err
                            (futur-deliver-value futur (-t3-fake-call name args))
                          (error (futur-deliver-failure futur err)))))
                     nil)))))
       (let* ((buffer (egent--new-session 't3 temporary-file-directory))
              (-session (buffer-local-value 'egent--session buffer)))
         (unwind-protect
             (with-current-buffer buffer
               (-wait (lambda () (eq (egent--session-status -session) 'ready)))
               ,@body)
           (let ((kill-buffer-query-functions nil))
             (kill-buffer buffer)))))))

(ert-deftest egent-t3-start ()
  (-with-t3-session
    (let ((header (-header-line)))
      (should (string-match-p "mode: Default" header))
      (should (string-match-p "model: Opus" header)))
    (should (equal (egent-t3--session-project-id -session) "project-1"))
    ;; Disabled providers are not offered.
    (should-not (assoc "provider" (egent--session-get-options -session)))))

(ert-deftest egent-t3-prompt ()
  (-with-t3-session
    (futur-blocking-wait-to-get-result (egent--session-set-options -session '(("mode" . "plan"))) 5)
    (-send "hello")
    (let ((launch (alist-get "t3_thread_launch" -t3-calls nil nil #'equal)))
      (should (equal (alist-get 'message launch) "hello"))
      (should (equal (alist-get 'interactionMode launch) "plan"))
      (should (equal (alist-get 'model (alist-get 'modelSelection launch))
                     "claude-opus-5-5")))
    (let ((text (-visible-text)))
      ;; The prompt is shown once.
      (should (= 1 (how-many "^t3> hello$" (point-min) (point-max))))
      (should (string-match-p "Thinking" text))
      (should (string-match-p "✓ Read" text))
      (should (string-match-p "^Hello \\*world\\*$" text))
      (should (string-match-p "Fake thread" (-header-line))))
    ;; The mode can't change any more.
    (should-not (assoc "mode" (egent--session-get-options -session)))
    ;; A second prompt goes to the same thread.
    (-send "again")
    (should (equal (alist-get 'threadId
                              (alist-get "t3_thread_send" -t3-calls nil nil #'equal))
                   "thread-1"))
    (should (= 2 (how-many "^Hello \\*world\\*$" (point-min) (point-max))))))

(ert-deftest egent-t3-model ()
  (-with-t3-session
    (futur-blocking-wait-to-get-result (egent--session-set-options -session '(("effort" . "low"))) 5)
    (-wait (lambda () (equal (alist-get "effort"
                                        (egent-t3--session-model-options -session)
                                        nil nil #'equal)
                             "low")))
    (futur-blocking-wait-to-get-result
     (egent--session-set-options -session '(("model" . "claude-haiku-5-5"))) 5)
    (-wait (lambda () (string-match-p "model: Haiku" (-header-line))))
    ;; Haiku has no effort option.
    (should-not (egent-t3--session-model-options -session))
    (-send "hello")
    (should (equal (alist-get 'model
                              (alist-get 'modelSelection
                                         (alist-get "t3_thread_launch" -t3-calls
                                                    nil nil #'equal)))
                   "claude-haiku-5-5"))
    ;; Now the thread exists and is configured on the server.
    (futur-blocking-wait-to-get-result
     (egent--session-set-options -session '(("model" . "claude-opus-5-5"))) 5)
    (-wait (lambda () (assoc "t3_thread_configure" -t3-calls)))))

(ert-deftest egent-t3-question ()
  (-with-t3-session
    (-send "ask" t)
    (-wait (lambda () egent--pending-elicitations))
    (should (string-match-p "Question (Color): Which?" (-visible-text)))
    (egent-tests--send "Blue" t)
    (-wait #'-idle-p)
    (should (string-match-p "You chose Blue" (-visible-text)))))

(ert-deftest egent-t3-failure ()
  (-with-t3-session
    (-send "fail")
    (should (string-match-p "Prompt turn failed: The run failed" (-visible-text)))))

(ert-deftest egent-t3-cancel ()
  (-with-t3-session
    (-send "slow" t)
    (-wait (lambda () (string-match-p "Working" (buffer-string))))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)
    (should (string-match-p "^Cancelled\\.$" (-visible-text)))))

(ert-deftest egent-t3-resume ()
  (-with-t3-session
    ;; Make the thread of this session exist, then resume it elsewhere.
    (-send "hello")
    (should (equal (egent--session-id -session) "thread-1"))
    (let ((saved (futur-blocking-wait-to-get-result
                   (egent--provider-sessions 't3 temporary-file-directory))))
      (should (equal (alist-get 'title (car saved)) "Old thread"))
      (should (equal (alist-get 'directory (car saved))
                     (directory-file-name temporary-file-directory))))
    ;; The directory of a thread is the root of its project: threads are
    ;; listed for a directory only if their project is inside it.
    (let ((list-in (lambda (directory)
                     (setq -t3-calls nil)
                     (cons (length (futur-blocking-wait-to-get-result
                                    (egent--provider-sessions 't3 directory)))
                           (alist-get "t3_thread_list" -t3-calls nil nil #'equal)))))
      (should (equal (funcall list-in "/") '(1 (projectId . "project-1") (cursor . 0) (limit . 100))))
      (should (equal (funcall list-in temporary-file-directory)
                     '(1 (projectId . "project-1") (cursor . 0) (limit . 100))))
      (should (equal (funcall list-in (expand-file-name "sub/" temporary-file-directory))
                     '(0)))
      (should (equal (funcall list-in nil) '(1 (allProjects . t) (cursor . 0) (limit . 100)))))
    (let ((buffer (egent--new-session 't3 temporary-file-directory
                                        "thread-1" "Resumed")))
      (unwind-protect
          (with-current-buffer buffer
            (-wait (lambda () (eq (egent--session-status egent--session)
                                  'ready)))
            (let ((text (-visible-text)))
              ;; The history is shown, including the user's prompt.
              (should (string-match-p "^t3> hello$" text))
              (should (string-match-p "^Hello \\*world\\*$" text))))
        (kill-buffer buffer)))))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent-tests--"))
;; End:

(provide 'egent-t3-tests)
;;; egent-t3-tests.el ends here
