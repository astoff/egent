;;; egent-tests.el --- Tests for Egent  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Augusto Stoffel

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; These tests run Egent against fake-acp-agent.py, a scripted ACP
;; agent.  Run them with:
;;
;;   emacs --batch -L . -L test -l egent-tests -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'egent)
(require 'egent-acp)

(defconst -agent-script
  (expand-file-name "fake-acp-agent.py"
                    (file-name-directory (or load-file-name buffer-file-name))))

(defvar -session nil
  "The session under test.")

;; Set globally: parts of the rendering happen in futur continuations,
;; which don't see `let' bindings.
(setq egent-render-markdown nil)

(defun -wait (predicate &optional timeout)
  "Wait until PREDICATE returns non-nil, or fail after TIMEOUT seconds."
  (let ((end (+ (float-time) (or timeout 10))))
    (while (and (not (funcall predicate)) (< (float-time) end))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(defun -idle-p ()
  "Return non-nil if the session under test is not working."
  (and (not (egent--session-turn -session))
       (not (egent--session-queue -session))
       (memq (egent--session-status -session) '(ready dead))))

(defun -set-title (session title)
  "Make the fake agent report TITLE as the title of SESSION."
  (egent--update-title session title))

(defmacro -with-session (&rest body)
  "Run BODY in the buffer of a new session with the fake agent."
  (declare (indent 0) (debug t))
  `(let* ((egent-providers `((fake :backend acp
                              :command ("python3" ,-agent-script))))
          (buffer (egent--new-session 'fake temporary-file-directory))
          (-session (buffer-local-value 'egent--session buffer)))
     (unwind-protect
         (with-current-buffer buffer
           (-wait (lambda () (eq (egent--session-status -session) 'ready)))
           ,@body)
       (let ((kill-buffer-query-functions nil))
         (kill-buffer buffer)))))

(defun -send (text &optional no-wait)
  "Type TEXT at the prompt and send it.
Unless NO-WAIT, wait for the agent to finish."
  (goto-char (point-max))
  (insert text)
  (comint-send-input)
  (unless no-wait (-wait #'-idle-p)))

(defun -visible-text ()
  "Return the visible text of the current buffer."
  (let ((pos (point-min))
        (parts nil))
    (while (< pos (point-max))
      (let ((next (next-single-char-property-change pos 'invisible)))
        (unless (invisible-p pos)
          (push (buffer-substring-no-properties pos next) parts))
        (setq pos next)))
    (apply #'concat (nreverse parts))))

(defun -format-mode-line (format)
  "Return the text of the mode line construct FORMAT.
This handles the constructs of `egent--header-line-format', since
`format-mode-line' returns the empty string in batch mode."
  (pcase format
    ((pred stringp) format)
    ('nil "")
    (`(:eval ,form) (-format-mode-line (eval form t)))
    (`(:propertize ,elt . ,_) (-format-mode-line elt))
    ((and (pred symbolp) (pred boundp)) (-format-mode-line (symbol-value format)))
    (`(,(and (pred symbolp) symbol) ,then . ,else)
     (-format-mode-line (if (symbol-value symbol) then (car else))))
    ((pred consp) (mapconcat #'-format-mode-line format))
    (_ "")))

(defun -header-line ()
  "Return the text of the header line of the current buffer."
  (-format-mode-line header-line-format))

(defun -block-text (block)
  "Return the text of BLOCK in the current buffer, without properties."
  (buffer-substring-no-properties (alist-get 'position block)
                                  (egent--block-end block)))

(defun -block-of-type (type)
  "Return the last block of TYPE in the current buffer."
  (let ((pos (point-max))
        (found nil))
    (while (and (not found) (> pos (point-min)))
      (setq pos (previous-single-property-change pos 'egent-block nil (point-min)))
      (let ((block (get-text-property pos 'egent-block)))
        (when (and block (eq (car block) type))
          (setq found block))))
    found))

(ert-deftest egent-start ()
  (-with-session
    (let ((text (-visible-text))
          (header (-header-line)))
      (should (string-match-p "Starting fake in" text))
      (should (string-match-p "Banner" text))
      (should (string-match-p "Session started\\." text))
      (should (string-match-p "mode: Ask" header))
      (should (string-match-p "model: Fast" header))
      ;; The prompt comes last.
      (should (string-suffix-p "\nfake> " (buffer-string)))
      (should (equal (egent-acp--session-auth-status -session)
                     '((state . "authenticated")
                       (accounts . [((label . "Fake account")
                                     (active . t))])))))))

(ert-deftest egent-message-and-thought ()
  (-with-session
    (-send "hello")
    (let ((text (-visible-text)))
      (should (string-match-p "^fake> hello$" text))
      (should (string-match-p "Thinking" text))
      (should-not (string-match-p "Let me think\\." text))
      (should (string-match-p "^Hello \\*world\\*$" text))
      (should (string-match-p "cost: 0\\.50 USD" (-header-line))))
    ;; Expand the thought.
    (egent-toggle-block (-block-of-type 'thought))
    (should (string-match-p "Let me think\\." (-visible-text)))
    ;; Blocks are separated by blank lines and the prompt is last.
    (should (string-match-p "Hello \\*world\\*\n\nfake> \\'" (buffer-string)))))

(ert-deftest egent-permission-allow ()
  (-with-session
    (-send "tool" t)
    (-wait (lambda () egent--pending-elicitations))
    (should (equal (egent--mode-line-process) ":Permission"))
    (let ((text (-visible-text)))
      (should (string-match-p "Permission request: Edit file.txt" text))
      ;; The tool call of the request is expanded, showing the diff.
      (should (string-match-p "^-one$" text))
      (should (string-match-p "^\\+two$" text))
      (should (string-match-p "⏸ Edit" text)))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Allow")))
      (egent-answer))
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "^[^\n]*> Allow$" text))
      (should (string-match-p "✓ Edit file.txt" text))
      (should (string-match-p "✓ Edit" text))
      (should (string-match-p "Choice: yes" text)))))

(ert-deftest egent-permission-button ()
  (-with-session
    (-send "tool" t)
    (-wait (lambda () egent--pending-elicitations))
    (goto-char (point-min))
    (search-forward "[Reject]")
    (push-button (1- (point)))
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "^[^\n]*> Reject$" text))
      (should (string-match-p "✗ Edit file.txt" text))
      (should (string-match-p "Choice: no" text))
      ;; The buttons stay, but don't answer again.
      (should (string-match-p "\\[Allow\\] \\[Reject\\]" text))
      (goto-char (point-min))
      (search-forward "[Allow]")
      (should-error (push-button (1- (point))) :type 'user-error))))

(ert-deftest egent-permission-cancel ()
  (-with-session
    (-send "tool" t)
    (-wait (lambda () egent--pending-elicitations))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "Choice: cancelled" text))
      (should (string-match-p "^Cancelled\\.$" text)))))

;; The fake agent does not ask questions, so ask them directly.
(defconst -question-options
  '(((name . "Red") (description . "A warm color")) ((name . "Blue"))))

(defun -ask (session description &optional options name multiple)
  "Ask a question in SESSION, return the futur of the answer.
DESCRIPTION is the question, OPTIONS the alists of the suggested answers,
NAME a short label for the question; if MULTIPLE, several can be chosen."
  (egent--with-session-buffer session
    (egent--register-elicitation
     (egent--insert-question-block
      `((id question . ,(gensym)) (description . ,description) (name . ,name)
        (options . ,options) (multiple . ,multiple))))))

(ert-deftest egent-question-layout ()
  (-with-session
    (let ((futur (-ask -session "Which?" -question-options "Color")))
      (should (string-match-p
               (concat "Question (Color): Which\\?\n"
                       "[■●-] Red  A warm color\n[■●-] Blue\n[■●-] Something else\n"
                       "Enter one option, .* completes\\.")
               (-visible-text)))
      ;; The comment is in the shadow face, and stays when answered.
      (goto-char (point-min))
      (search-forward "Enter one")
      (should (eq (get-text-property (match-beginning 0) 'face) 'shadow))
      (-send "Blue" t)
      (should (equal (futur-blocking-wait-to-get-result futur 5) "Blue"))
      (let ((text (-visible-text)))
        (should (string-match-p "[■●-] Red  A warm color\n[■●-] Blue\n[■●-] Something else" text))
        (should (string-match-p "Enter one option" text))))
    ;; A question without options takes just text.
    (let ((futur (-ask -session "Why?" nil)))
      (should (string-match-p "Question: Why\\?\nEnter one option" (-visible-text)))
      (-send "Because" t)
      (should (equal (futur-blocking-wait-to-get-result futur 5) "Because")))
    (let ((futur (-ask -session "Which?" -question-options nil t)))
      (should (string-match-p "Enter one or more comma-separated options, .* completes\\."
                              (-visible-text)))
      (-send "Red, Blue" t)
      (should (equal (futur-blocking-wait-to-get-result futur 5) '("Red" "Blue"))))))

(ert-deftest egent-question-other ()
  (-with-session
    (let ((futur (-ask -session "Which?" -question-options)))
      (should (string-match-p "Question: Which\\?" (-visible-text)))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Green")))
        (egent-answer))
      (should (equal (futur-blocking-wait-to-get-result futur 5) "Green"))
      (should (string-match-p "^[^\n]*> Green$" (-visible-text))))))

(ert-deftest egent-question-cancel ()
  (-with-session
    (let ((futur (-ask -session "Which?" -question-options)))
      (egent--cancel-elicitations)
      (should (null (futur-blocking-wait-to-get-result futur 5)))
      (should-not egent--pending-elicitations))))

(ert-deftest egent-permission-typed-answer ()
  (-with-session
    (-send "tool" t)
    (-wait (lambda () egent--pending-elicitations))
    ;; Input that is not an option is refused.
    (-send "more" t)
    (should (string-match-p "^Answer one of: Allow, Reject$" (-visible-text)))
    (should egent--pending-elicitations)
    (should (null (egent--session-queue -session)))
    ;; The name of an option answers, ignoring case.
    (-send "allow")
    (let ((text (-visible-text)))
      (should-not (string-match-p "→" text))
      (should (string-match-p "Choice: yes" text)))
    (should (null (egent--session-queue -session)))))

(ert-deftest egent-question-typed-answer ()
  (-with-session
    (let ((futur (-ask -session "Which?" -question-options)))
      (-send "Green" t)
      (should (equal (futur-blocking-wait-to-get-result futur 5) "Green"))
      (should-not (string-match-p "→" (-visible-text)))
      ;; The answer is not a prompt.
      (should (null (egent--session-queue -session))))
    (let ((futur (-ask -session "Which?" -question-options nil t)))
      (-send "Red, Green" t)
      (should (equal (futur-blocking-wait-to-get-result futur 5) '("Red" "Green"))))))

(ert-deftest egent-cancel ()
  (-with-session
    (-send "slow" t)
    (-wait (lambda () (string-match-p "Working\\.\\.\\." (buffer-string))))
    (should (equal (egent--mode-line-process) ":Working"))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)
    (should (string-match-p "^Cancelled\\.$" (-visible-text)))
    (should (equal (egent--mode-line-process) ""))))

(ert-deftest egent-failure ()
  (-with-session
    (-send "fail")
    (should (string-match-p "Prompt turn failed: Something broke" (-visible-text)))
    ;; The session is still usable.
    (-send "again")
    (should (string-match-p "Echo: again" (-visible-text)))))

(ert-deftest egent-queue ()
  (-with-session
    (-send "first" t)
    (-send "second" t)
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should (string-match-p "Echo: first\\(.\\|\n\\)*Echo: second" text)))))

(defun -slow ()
  "Start a turn that lasts until it is interrupted."
  (-send "slow" t)
  (-wait (lambda () (string-match-p "Working\\.\\.\\." (buffer-string)))))

(defun -cancelled-input-p (position)
  "Return non-nil if the input at POSITION shows as removed from the queue."
  (let ((face (get-text-property position 'face)))
    (memq 'egent-cancelled-input (ensure-list face))))

(defun -input-face-p (face position)
  "Return non-nil if FACE is applied to the text at POSITION."
  (memq face (ensure-list (get-text-property position 'face))))

(ert-deftest egent-queued-input-face ()
  (-with-session
    (-slow)
    (-send "one" t)
    (-send "two" t)
    (let ((m1 (car (nth 0 (egent--session-queue -session))))
          (m2 (car (nth 1 (egent--session-queue -session)))))
      (should (-input-face-p 'egent-queued-input m1))
      (should (-input-face-p 'egent-queued-input (+ m1 2)))
      (should-not (-input-face-p 'egent-queued-input (+ m1 3)))
      (should (-input-face-p 'egent-queued-input m2))
      ;; Discarded: queued face replaced by the cancelled one.
      (goto-char m1)
      (egent-clear-queue)
      (should-not (-input-face-p 'egent-queued-input m1))
      (should (-cancelled-input-p m1))
      ;; Sent: the face is gone.
      (egent--session-cancel -session)
      (-wait #'-idle-p)
      (should-not (-input-face-p 'egent-queued-input m2)))))

(ert-deftest egent-queued-entries ()
  (-with-session
    (-slow)
    (-send "one" t)
    (-send "two" t)
    (should (equal (mapcar #'cdr (egent--session-queue -session)) '("one" "two")))
    (pcase-let ((`((,m1 . ,_) (,m2 . ,_)) (egent--session-queue -session)))
      (should (equal (buffer-substring-no-properties m1 (+ m1 3)) "one"))
      (should (equal (buffer-substring-no-properties m2 (+ m2 3)) "two"))
      ;; Anywhere in the input finds the entry, but not elsewhere.
      (goto-char m2)
      (should (eq (egent--queued-entry-at-point)
                  (cadr (egent--session-queue -session))))
      (goto-char (+ m1 2))
      (should (eq (egent--queued-entry-at-point)
                  (car (egent--session-queue -session))))
      (goto-char (point-max))
      (should-not (egent--queued-entry-at-point)))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)))

(ert-deftest egent-clear-queue-entry ()
  (-with-session
    (-slow)
    (-send "one" t)
    (-send "two" t)
    (let ((m1 (car (nth 0 (egent--session-queue -session))))
          (m2 (car (nth 1 (egent--session-queue -session)))))
      (goto-char (1+ m1))
      (egent-clear-queue)
      (should (equal (mapcar #'cdr (egent--session-queue -session)) '("two")))
      (should (-cancelled-input-p m1))
      (should-not (-cancelled-input-p m2)))
    ;; The other prompt still runs.
    (egent--session-cancel -session)
    (-wait #'-idle-p)
    (let ((text (-visible-text)))
      (should-not (string-match-p "Echo: one" text))
      (should (string-match-p "Echo: two" text)))))

(ert-deftest egent-clear-queue-all ()
  (-with-session
    (-slow)
    (-send "one" t)
    (-send "two" t)
    (let ((m1 (car (nth 0 (egent--session-queue -session))))
          (m2 (car (nth 1 (egent--session-queue -session)))))
      (goto-char (point-max))
      (egent-clear-queue)
      (should-not (egent--session-queue -session))
      (should (-cancelled-input-p m1))
      (should (-cancelled-input-p m2)))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)
    (should-not (string-match-p "Echo:" (-visible-text)))))

(ert-deftest egent-clear-queue-elsewhere ()
  (-with-session
    (-slow)
    (-send "one" t)
    (goto-char (point-min))
    (should-error (egent-clear-queue) :type 'user-error)
    (should (equal (mapcar #'cdr (egent--session-queue -session)) '("one")))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)))

(ert-deftest egent-interrupt-discards-queue ()
  (-with-session
    (-slow)
    (-send "one" t)
    (let ((m (car (car (egent--session-queue -session)))))
      (comint-interrupt-subjob)
      (-wait #'-idle-p)
      (should (-cancelled-input-p m))
      (goto-char m)
      (should-not (egent--queued-entry-at-point)))))

(ert-deftest egent-steering-unsupported ()
  (-with-session
    (-slow)
    ;; ACP does not support steering, so this signals an error and
    ;; sends nothing.
    (goto-char (point-max))
    (insert "now")
    (should-error (egent-send-immediately) :type 'user-error)
    (should-not (egent--session-queue -session))
    ;; Same with queued prompts.
    (-send "one" t)
    (goto-char (point-max))
    (should-error (egent-clear-queue t) :type 'user-error)
    (should (equal (mapcar #'cdr (egent--session-queue -session)) '("one")))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)
    (should-not (string-match-p "Echo:" (-visible-text)))))

(ert-deftest egent-send-immediately-idle ()
  (-with-session
    ;; Nothing to steer, so this is a normal prompt.
    (goto-char (point-max))
    (insert "now")
    (egent-send-immediately)
    (-wait #'-idle-p)
    (should (string-match-p "Echo: now" (-visible-text)))))

(ert-deftest egent-send-immediately-option ()
  (-with-session
    (-slow)
    (let ((egent-send-immediately t))
      (goto-char (point-max))
      (insert "now")
      (should-error (comint-send-input) :type 'user-error))
    (should-not (egent--session-queue -session))
    (comint-interrupt-subjob)
    (-wait #'-idle-p)))

(ert-deftest egent-options ()
  (-with-session
    (futur-blocking-wait-to-get-result (egent--session-set-options -session '(("model" . "smart"))) 5)
    (-wait (lambda () (string-match-p "model: Smart" (-header-line))))
    (futur-blocking-wait-to-get-result (egent--session-set-options -session '(("mode" . "code"))) 5)
    (-wait (lambda () (string-match-p "mode: Code" (-header-line))))))

(ert-deftest egent-initial-config ()
  (let* ((egent-providers `((fake :backend acp
                             :command ("python3" ,-agent-script)
                             :options (("mode" . "code")
                                       ("model" . "smart")))))
         (buffer (egent--new-session 'fake temporary-file-directory))
         (-session (buffer-local-value 'egent--session buffer)))
    (unwind-protect
        (with-current-buffer buffer
          (-wait (lambda () (eq (egent--session-status -session) 'ready)))
          (should (string-match-p "mode: Code" (-header-line)))
          (should (string-match-p "model: Smart" (-header-line))))
      (kill-buffer buffer))))

(ert-deftest egent-read-file ()
  (let* ((file (make-temp-file "egent-test" nil ".txt" "on disk\n"))
         (visiting (find-file-noselect file)))
    (unwind-protect
        (progn
          (with-current-buffer visiting
            (erase-buffer)
            (insert "in buffer\n"))
          (-with-session
            (-send (concat "read " file))
            (should (string-match-p "Read: in buffer" (-visible-text)))
            (-send "read /nonexistent/file")
            (should (string-match-p "Read: error:" (-visible-text)))))
      (with-current-buffer visiting (set-buffer-modified-p nil))
      (kill-buffer visiting)
      (delete-file file))))

(ert-deftest egent-write-file ()
  (let* ((file (make-temp-file "egent-test" nil ".txt" "old\n"))
         (visiting (find-file-noselect file)))
    (unwind-protect
        (-with-session
          (-send (concat "write " file))
          (should (string-match-p "Write: ok" (-visible-text)))
          (should (equal (with-current-buffer visiting (buffer-string))
                         "written\n"))
          ;; Unsaved changes are not overwritten.
          (with-current-buffer visiting (insert "edit"))
          (-send (concat "write " file))
          (should (string-match-p "Write: error" (-visible-text))))
      (with-current-buffer visiting (set-buffer-modified-p nil))
      (kill-buffer visiting)
      (delete-file file))))

(ert-deftest egent-revert-touched-files ()
  (let* ((file (make-temp-file "egent-test" nil ".txt" "old\n"))
         (visiting (find-file-noselect file)))
    (unwind-protect
        (-with-session
          ;; Make sure the modification time changes.
          (set-file-times file (time-subtract nil 10))
          (with-current-buffer visiting (revert-buffer t t t))
          (-send (concat "touch " file))
          (should (equal (with-current-buffer visiting (buffer-string))
                         "touched\n")))
      (kill-buffer visiting)
      (delete-file file))))

(ert-deftest egent-agent-exit ()
  (-with-session
    (-send "die")
    (should (eq (egent--session-status -session) 'dead))
    (should (string-match-p "Agent terminated" (-visible-text)))
    (should (equal (egent--mode-line-process) ":Terminated"))
    (should-error (-send "hello") :type 'user-error)))

(ert-deftest egent-missing-command ()
  (let* ((egent-providers '((nope :backend acp
                             :command ("egent-no-such-agent"))))
         (buffer (egent--new-session 'nope temporary-file-directory))
         (-session (buffer-local-value 'egent--session buffer)))
    (unwind-protect
        (with-current-buffer buffer
          (-wait (lambda () (eq (egent--session-status -session) 'dead)))
          (should (string-match-p "Starting the session failed" (-visible-text))))
      (kill-buffer buffer))))

(ert-deftest egent-buffer-name ()
  (let ((egent-buffer-name "*%p %d: %t*")
        (egent-prompt-format (lambda (session)
                               (propertize (concat (or (egent--session-title session)
                                                       "(untitled)")
                                                   "> ")
                                           'face 'bold))))
    (-with-session
      (should (equal (buffer-name)
                     (format "*fake %s: (untitled)*"
                             (file-name-nondirectory
                              (directory-file-name temporary-file-directory)))))
      (should (string-suffix-p "\n(untitled)> " (buffer-string)))
      (-send "hello")
      (-set-title -session "Some title")
      (should (string-suffix-p ": Some title*" (buffer-name)))
      ;; The current prompt changes, with its face; old ones don't.
      (should (string-suffix-p "\nSome title> " (buffer-string)))
      (should (= 1 (how-many "^Some title> " (point-min) (point-max))))
      (should (eq (get-text-property (- (point-max) 2) 'face) 'bold))
      (should (string-match-p "^(untitled)> hello$" (-visible-text)))
      ;; Typing goes after the new prompt, and RET on an old prompt
      ;; line takes its input.
      (goto-char (point-max))
      (insert "draft")
      (should (string-suffix-p "Some title> draft" (buffer-string)))
      (delete-region (- (point-max) 5) (point-max))
      (goto-char (point-min))
      (re-search-forward "^(untitled)> hello$")
      (should (equal (egent--old-input) "hello"))
      ;; A name made unique, such as NAME<3>, is kept when NAME doesn't
      ;; change, even if NAME is free.
      (let* ((egent-buffer-name "*%p*")
             (name "*fake*<3>"))
        (rename-buffer name)
        (-set-title -session "Other title")
        (should (equal (buffer-name) name))))))

(ert-deftest egent-default-provider ()
  (let ((egent-providers '((a :backend acp) (b :backend acp)))
        (asked nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _)
                 (push collection asked)
                 (car (last collection)))))
      (with-temp-buffer
        (should (equal (egent--providers) egent-providers))
        ;; With several providers, ask.
        (should (eq (egent--read-provider) 'b))
        (should (equal asked '(("a" "b"))))
        (setq asked nil)
        ;; With exactly one, don't.
        (setq egent-default-provider 'a)
        (should (equal (egent--providers) '((a :backend acp))))
        (should (eq (egent--read-provider) 'a))
        (setq egent-default-provider '(nope b a))
        (should (equal (egent--providers) '((b :backend acp) (a :backend acp))))
        (should (eq (egent--read-provider) 'a))
        (should (equal asked '(("b" "a"))))
        (setq egent-default-provider 'nope)
        (should (equal (egent--providers) egent-providers)))))
  (should (safe-local-variable-p 'egent-default-provider '(a b)))
  (should-not (safe-local-variable-p 'egent-default-provider '(a "b"))))

(ert-deftest egent-set-current-provider ()
  ;; A new session buffer has the provider of its session as the
  ;; current provider, whatever it is in the calling buffer.
  (let ((egent-providers `((fake :backend acp
                            :command ("python3" ,-agent-script))
                           (other :backend acp))))
    (with-temp-buffer
      (setq egent-default-provider '(other fake))
      (let ((buffer (egent--new-session 'fake temporary-file-directory)))
        (unwind-protect
            (with-current-buffer buffer
              (should (local-variable-p 'egent-default-provider))
              (should (eq egent-default-provider 'fake))
              (let ((-session egent--session))
                (-wait (lambda () (eq (egent--session-status -session) 'ready)))))
          (kill-buffer buffer))))))

(ert-deftest egent-session-interactive ()
  ;; The prompts are: the provider, unless there is only one; the
  ;; directory, with a prefix argument; always the session.
  (let ((egent-providers `((fake :backend acp
                            :command ("python3" ,-agent-script))
                           (other :backend acp)))
        (prompts nil)
        (root (file-name-as-directory temporary-file-directory)))
    (cl-letf (((symbol-function 'read-directory-name)
               (lambda (prompt &rest _)
                 (push (string-remove-suffix ": " prompt) prompts)
                 root))
              ((symbol-function 'completing-read)
               (lambda (prompt &rest _)
                 (push (car (split-string prompt " (\\|:")) prompts)
                 (if (string-prefix-p "Provider" prompt) "fake" "")))
              ((symbol-function 'egent--saved-sessions) (lambda (&rest _) nil)))
      (let (args)
        (dolist (case '((nil (egent-default-provider . nil)
                             ("Provider" "Session (empty for a new one)"))
                        (4 (egent-default-provider . nil)
                           ("Provider" "Directory" "Session (empty for a new one)"))
                        (nil (egent-default-provider . fake)
                             ("Session (empty for a new one)"))
                        (4 (egent-default-provider . fake)
                           ("Directory" "Session (empty for a new one)"))))
          (pcase-let ((`(,prefix (_ . ,current) ,expected) case))
            (setq prompts nil)
            (with-temp-buffer
              (setq-local egent-default-provider current)
              (setq-local default-directory root)
              (let ((current-prefix-arg prefix))
                (setq args (cadr (interactive-form #'egent-find-session)))
                (setq args (eval args t))))
            (should (equal (reverse prompts)
                           (mapcar (lambda (p) (car (split-string p " (\\|:")))
                                   expected)))
            (should (eq (car args) 'fake))
            (should (equal (cadr args) root))
            (should (equal (caddr args) ""))))))))

(ert-deftest egent-find-session-open ()
  ;; Finding a session that is already open shows its buffer, rather
  ;; than resuming it in a new one.
  (-with-session
    (let* ((buffer (current-buffer))
           (id (egent--session-id -session))
           (count (length (buffer-list))))
      (should id)
      (cl-letf (((symbol-function 'egent--saved-sessions)
                 (lambda (&rest _) `(((id . ,id) (title . "Open one"))))))
        (save-window-excursion
          (should (eq (egent-find-session 'fake temporary-file-directory id)
                      buffer))
          (should (eq (egent-find-session 'fake temporary-file-directory
                                          "Open one")
                      buffer))
          (should (= (length (buffer-list)) count)))))))

(ert-deftest egent-completion-answers ()
  (-with-session
    (let ((futur (-ask -session "Which?" -question-options)))
      (goto-char (point-max))
      (insert "Bl")
      (pcase-let ((`(,start ,end ,table) (egent--completion-at-point)))
        (should (equal (buffer-substring start end) "Bl"))
        (should (equal (all-completions "" table) '("Red" "Blue"))))
      (completion-at-point)
      (should (string-suffix-p "fake> Blue" (buffer-string)))
      (egent--cancel-elicitations)
      (futur-blocking-wait-to-get-result futur 5))
    ;; With several answers, the one at point is completed.
    (let ((futur (-ask -session "Which?" -question-options nil t)))
      (goto-char (point-max))
      (insert "Red, B")
      (pcase-let ((`(,start ,end ,_) (egent--completion-at-point)))
        (should (equal (buffer-substring start end) "B")))
      (egent--cancel-elicitations)
      (futur-blocking-wait-to-get-result futur 5))
    ;; Without a pending request, plain words have no completion.
    (goto-char (point-max))
    (should-not (egent--completion-at-point))))

(ert-deftest egent-completion-at-point ()
  (-with-session
    (should (equal (egent--session-commands -session)
                   '(("compact" (annotation . "focus")
                      (description . "Compact the context"))
                     ("clear" (annotation)
                      (description . "Start over")))))
    (goto-char (point-max))
    (insert "/comp")
    (pcase-let* ((`(,start ,end ,table) (egent--completion-at-point))
                 (metadata (completion-metadata "" table nil))
                 (annotate (completion-metadata-get metadata 'annotation-function))
                 (doc-buffer (completion-metadata-get metadata 'company-doc-buffer)))
      (should (equal (buffer-substring start end) "comp"))
      ;; The annotation is the input hint, the documentation the description.
      (should (equal (funcall annotate "compact") " focus"))
      (should-not (funcall annotate "clear"))
      (with-current-buffer (funcall doc-buffer "compact")
        (should (equal (buffer-string) "Compact the context"))))
    (completion-at-point)
    (should (string-suffix-p "fake> /compact" (buffer-string)))
    ;; Not a command if the input doesn't start with a slash.
    (should-not (progn (insert " /cl") (egent--completion-at-point)))
    ;; A word starting with @ completes to files, anywhere in the input.
    (let ((file (make-temp-file "egent-capf")))
      (unwind-protect
          (progn
            (insert " @" (substring (file-name-nondirectory file) 0 -2))
            (completion-at-point)
            (should (string-suffix-p (concat " @" (file-name-nondirectory file))
                                     (buffer-string))))
        (delete-file file)))))

(defun -abbreviated-prompts ()
  "Return the abbreviated prompts of the buffer, as (HIDDEN-TEXT . DISPLAY)."
  (let (result)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (eq (overlay-get ov 'category) 'egent--abbreviate-prompt)
        (push (cons (buffer-substring-no-properties (overlay-start ov)
                                                    (overlay-end ov))
                    (overlay-get ov 'display))
              result)))
    (sort result (lambda (a b) (string< (car a) (car b))))))

(ert-deftest egent-abbreviate-prompts ()
  ;; A long prompt is abbreviated once sent, and can be expanded again.
  ;; The same goes for the prompts of a replayed session.  Lines are
  ;; screen lines.  The hidden text starts at the end of the last line to
  ;; keep, and the note is displayed on a line of its own.
  (save-window-excursion
    (let ((egent-abbreviate-prompts '(3 . 2))
          (egent-collapse-activity nil)
          (buffer (generate-new-buffer " *egent-abbreviate*")))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (egent-session-mode)
            (let ((session (egent-acp--session-create :buffer buffer)))
              (setq-local egent--session session)
              (egent--update-prompt)
              ;; Short prompts stay as they are.
              (-send "one\ntwo\nthree" t)
              (should-not (-abbreviated-prompts))
              ;; Long ones are abbreviated, to the lines to keep and a note.
              (-send "one\ntwo\nthree\nfour\nfive" t)
              (should (equal (-abbreviated-prompts)
                             '(("\nthree\nfour\nfive" . "[4 more lines]"))))
              ;; So are those that wrap.
              (let ((long (mapconcat #'identity
                                     (make-list 40 "wordy") " ")))
                (-send long t)
                (should (= (length (-abbreviated-prompts)) 2))
                (should (string-match-p
                         "\\`\\[[0-9]+ more lines\\]\\'"
                         (cdr (car (last (-abbreviated-prompts)))))))
              ;; Expanding shows the whole prompt.
              (goto-char (overlay-start (car (overlays-in (point-min) (point-max)))))
              (let ((ov (car (overlays-in (point-min) (point-max)))))
                (goto-char (overlay-start ov))
                (should (eq (lookup-key (get-char-property (point) 'keymap)
                                        (kbd "RET"))
                            #'egent--expand-prompt))
                (egent--expand-prompt nil))
              (should (= (length (-abbreviated-prompts)) 1))
              ;; Prompts that are blocks.
              (egent--update-message session "u" 'user "a\nb\nc\nd\ne\nf" t)
              (should (member '("\nc\nd\ne\nf" . "[5 more lines]")
                              (-abbreviated-prompts)))))
        (kill-buffer buffer)))))

(ert-deftest egent-abbreviate-prompts-disabled ()
  (let ((egent-abbreviate-prompts nil))
    (with-temp-buffer
      (egent-session-mode)
      (setq-local egent--session (egent-acp--session-create :buffer (current-buffer)))
      (egent--update-prompt)
      (-send "1\n2\n3\n4\n5\n6\n7\n8\n9" t)
      (should-not (-abbreviated-prompts)))))

(ert-deftest egent-yank-removes-text-properties ()
  ;; Yanked text, say from an agent message, loses `face' and
  ;; `font-lock-face', so that it does not look like the output.  Other
  ;; properties are kept, except for those that `yank-excluded-properties'
  ;; removes everywhere.
  (with-temp-buffer
    (egent-session-mode)
    (goto-char (point-max))
    (let ((start (point)))
      (insert-for-yank (propertize "yanked" 'face 'bold 'font-lock-face 'bold
                                   'egent-block 'x))
      (should (equal (buffer-substring-no-properties start (point)) "yanked"))
      (should-not (get-text-property start 'face))
      (should-not (get-text-property start 'font-lock-face))
      (should (eq (get-text-property start 'egent-block) 'x)))))

(ert-deftest egent-yank-has-no-buttons ()
  ;; Buttons are overlays, so they don't come along when text is copied.
  (with-temp-buffer
    (egent-session-mode)
    (let ((session (egent-acp--session-create :buffer (current-buffer))))
      (egent--update-tool-call session "c1" '((title . "Read") (status . "completed")))
      (let* ((start (alist-get 'position (gethash '(tool . "c1") egent--blocks)))
             (string (buffer-substring start (+ start 6))))
        (should (button-at start))
        (goto-char (point-max))
        (let ((yanked (point)))
          (insert-for-yank string)
          (should-not (button-at yanked))
          (dolist (property '(button display category face))
            (should-not (get-text-property yanked property))))))))

(ert-deftest egent-list-sessions ()
  ;; The list is printed in futur continuations, which don't see `let'
  ;; bindings, so set the global value too.
  (let ((saved egent-providers))
    (setq egent-providers `((fake :backend acp
                             :command ("python3" ,-agent-script))))
    (unwind-protect
        (-test-list-sessions)
      (setq egent-providers saved))))

(ert-deftest egent-session-menu-update-keeps-old-entries ()
  ;; Reverting does not clear the list: the sessions of a provider are
  ;; replaced when its answer arrives, and kept if listing fails.
  (let ((egent-providers '((fake :backend acp :command ("true")))))
    (with-temp-buffer
      (egent-session-menu-mode)
      (setq egent--saved-sessions '((fake ((id . "a"))) (gone ((id . "x")))))
      ;; Listing never finishes, so nothing changes behind our back.
      (cl-letf (((symbol-function 'egent--provider-sessions)
                 (lambda (&rest _) (futur-new #'ignore))))
        (egent--list-saved-sessions))
      ;; Providers that are no longer configured are dropped.
      (should (equal egent--saved-sessions '((fake ((id . "a"))))))
      (egent--update-saved-sessions (current-buffer) 'fake nil t)
      (should (equal egent--saved-sessions '((fake ((id . "a"))))))
      (egent--update-saved-sessions (current-buffer) 'fake '(((id . "b"))))
      (should (equal egent--saved-sessions '((fake ((id . "b"))))))
      (egent--update-saved-sessions (current-buffer) 'fake nil)
      (should-not egent--saved-sessions))))

(defun -test-list-sessions ()
  "Body of the `egent-list-sessions' test."
  (-with-session
    (let ((session-buffer (current-buffer)))
      (egent-list-sessions)
      (unwind-protect
          (with-current-buffer "*Egent Sessions*"
            (-wait (lambda () (zerop egent--session-menu-pending)))
            (goto-char (point-min))
            ;; The open session comes first, being the most recent.
            (should (string-match-p "^ idle +[0-9:]+ .* fake +/"
                                    (buffer-substring (pos-bol) (pos-eol))))
            (should (equal (tabulated-list-get-id)
                           (cons 'fake (egent--session-id
                                        (buffer-local-value 'egent--session
                                                            session-buffer)))))
            ;; Then the saved one.
            (forward-line 1)
            (should (string-match-p "^ inactive +2026-11-27 +Old session +fake "
                                    (buffer-substring (pos-bol) (pos-eol))))
            ;; Resume it.
            (egent-session-menu-visit)
            (let ((-session egent--session))
              (unwind-protect
                  (progn
                    (should-not (eq (current-buffer) session-buffer))
                    (-wait (lambda () (eq (egent--session-status -session) 'ready)))
                    (let ((text (-visible-text)))
                      (should (string-match-p "Resuming fake" text))
                      (should (string-match-p "^fake> old prompt$" text))
                      (should (string-match-p "^old answer$" text))
                      (should (string-match-p "Session resumed\\." text)))
                    (should (equal (egent--session-id -session) "stored-1"))
                    (-send "hello")
                    (should (string-match-p "Hello \\*world\\*" (-visible-text)))
                    ;; Make the first session the most recent one.
                    (sleep-for 0.01)
                    (with-current-buffer session-buffer
                      (let ((-session egent--session))
                        (-send "again")))
                    ;; In the list, point follows the resumed session,
                    ;; which is now open and second.
                    (with-current-buffer "*Egent Sessions*"
                      (egent--session-menu-print)
                      (should (equal (tabulated-list-get-id) '(fake . "stored-1")))
                      (should (= (line-number-at-pos) 2))
                      (should (string-match-p "^ idle "
                                              (buffer-substring (pos-bol) (pos-eol))))))
                (kill-buffer))))
        (kill-buffer "*Egent Sessions*")))))

(ert-deftest egent-session-name ()
  ;; Futur continuations don't see `let' bindings, so set the global
  ;; value too.
  (let ((saved egent-providers))
    (setq egent-providers `((fake :backend acp
                             :command ("python3" ,-agent-script))))
    (unwind-protect
        (pcase-dolist (`(,name ,id ,title)
                       '(("Old session" "stored-1" "Old session")
                         ("stored-1" "stored-1" "Old session")
                         ("New one" nil "New one")
                         ("" nil nil)
                         (nil nil nil)))
          (let* ((buffer (save-window-excursion
                           (egent-find-session 'fake temporary-file-directory name)))
                 (-session (buffer-local-value 'egent--session buffer)))
            (unwind-protect
                (progn
                  (should (equal (egent--session-title -session) title))
                  (-wait (lambda () (eq (egent--session-status -session) 'ready)))
                  (if id
                      (should (equal (egent--session-id -session) id))
                    (should-not (equal (egent--session-id -session) "stored-1"))))
              (kill-buffer buffer))))
      (setq egent-providers saved
            egent--saved-sessions-cache nil))))

(ert-deftest egent-list-sessions-buffer ()
  ;; The three cases of `egent-list-sessions': everything; everything of
  ;; the current providers; one directory, with the providers of its
  ;; dir-locals.
  (let* ((egent-providers '((a :backend acp) (b :backend acp) (c :backend acp)))
         (root (file-name-as-directory (make-temp-file "egent-list" t)))
         (inside (file-name-as-directory (expand-file-name "sub" root)))
         (outside (file-name-as-directory (make-temp-file "egent-other" t)))
         (buffers nil))
    (make-directory inside)
    (with-temp-file (expand-file-name ".dir-locals.el" root)
      (prin1 '((nil . ((egent-default-provider . (b c))))) (current-buffer)))
    (cl-letf (((symbol-function 'egent--list-saved-sessions) #'ignore))
      (save-window-excursion
        (unwind-protect
            (progn
              ;; Open sessions: one in the directory, one outside, and
              ;; one of another provider.
              (dolist (spec `((b ,inside) (b ,outside) (a ,inside)))
                (pcase-let ((`(,provider ,directory) spec))
                  (with-current-buffer (generate-new-buffer " *egent-open*")
                    (push (current-buffer) buffers)
                    (egent-session-mode)
                    (setq default-directory directory
                          egent--session
                          (egent-acp--session-create
                           :buffer (current-buffer) :provider (list provider)
                           :id (symbol-name provider))))))
              ;; 1. Everything.
              (with-temp-buffer
                (egent-list-sessions)
                (push (get-buffer "*Egent Sessions*") buffers)
                (with-current-buffer "*Egent Sessions*"
                  (should (equal default-directory (expand-file-name "~/")))
                  (should-not list-buffers-directory)
                  (should-not egent-default-provider)
                  (should-not list-buffers-directory)
                  (should (= (length (egent--session-menu-entries)) 3))))
              ;; 2. All directories, but only the default providers.
              (let ((saved (default-value 'egent-default-provider)))
                (unwind-protect
                    (progn
                      (setq-default egent-default-provider '(b a))
                      (egent-list-sessions)
                      (push (get-buffer "*Egent Sessions*") buffers)
                      (with-current-buffer "*Egent Sessions*"
                        (should (equal default-directory (expand-file-name "~/")))
                        (should-not list-buffers-directory)
                        (should (equal egent-default-provider '(b a)))
                        (should (= (length (egent--session-menu-entries)) 3)))
                      (setq-default egent-default-provider 'a)
                      (egent-list-sessions)
                      (with-current-buffer "*Egent Sessions*"
                        (should (equal (mapcar #'car (egent--session-menu-entries))
                                       '((a . "a"))))))
                  (setq-default egent-default-provider saved)))
              ;; 3. A directory, and the providers of its dir-locals,
              ;; whatever the default value says.
              (with-temp-buffer
                (egent-list-sessions root)
                (let ((name (format "*Egent Sessions: %s*"
                                    (file-name-nondirectory
                                     (directory-file-name root)))))
                  (push (get-buffer name) buffers)
                  (with-current-buffer name
                    (should (equal default-directory root))
                    (should (equal list-buffers-directory root))
                    (should (equal egent-default-provider '(b c)))
                    ;; Only the open session of provider b inside ROOT.
                    (let ((entries (egent--session-menu-entries)))
                      (should (= (length entries) 1))
                      (should (equal (car (car entries)) '(b . "b"))))))))
          (dolist (dir (list root outside))
            (delete-directory dir t))
          (mapc #'kill-buffer (delq nil buffers)))))))

(ert-deftest egent-session-menu-revert-follows-providers ()
  ;; Changing the buffer-local providers of a session list and
  ;; reverting it lists the sessions of the new providers.
  ;; Futur continuations don't see `let' bindings, so set the global
  ;; value.
  (let ((saved egent-providers)
        (buffers nil))
    (setq egent-providers '((a :backend acp) (b :backend acp)))
    (cl-letf (((symbol-function 'egent--provider-sessions)
               (lambda (&rest _) (futur-done nil))))
      (save-window-excursion
        (unwind-protect
            (progn
              (dolist (provider '(a b))
                (with-current-buffer (generate-new-buffer " *egent-open*")
                  (push (current-buffer) buffers)
                  (egent-session-mode)
                  (setq egent--session
                        (egent-acp--session-create
                         :buffer (current-buffer) :provider (list provider)
                         :id (symbol-name provider)))))
              (with-temp-buffer
                (egent-list-sessions)
                (push (get-buffer "*Egent Sessions*") buffers))
              (with-current-buffer "*Egent Sessions*"
                (-wait (lambda () (zerop egent--session-menu-pending)))
                (should (equal (sort (mapcar #'car (egent--session-menu-entries))
                                     :key #'car)
                               '((a . "a") (b . "b"))))
                (setq-local egent-default-provider 'b)
                (revert-buffer)
                (-wait (lambda () (zerop egent--session-menu-pending)))
                (should (equal (mapcar #'car (egent--session-menu-entries))
                               '((b . "b"))))
                (setq-local egent-default-provider '(a b))
                (revert-buffer)
                (-wait (lambda () (zerop egent--session-menu-pending)))
                (should (equal (sort (mapcar #'car (egent--session-menu-entries))
                                     :key #'car)
                               '((a . "a") (b . "b"))))))
          (setq egent-providers saved)
          (mapc #'kill-buffer (delq nil buffers)))))))

(ert-deftest egent-list-sessions-project-and-prefix ()
  ;; A project object, and the interactive prefix arguments.
  (let* ((egent-providers '((a :backend acp)))
         (root (file-name-as-directory (make-temp-file "egent-proj" t)))
         (other (file-name-as-directory (make-temp-file "egent-other" t)))
         (name (file-name-nondirectory (directory-file-name root)))
         (buffers nil))
    (cl-letf (((symbol-function 'egent--list-saved-sessions) #'ignore)
              ((symbol-function 'project-current)
               (lambda (&rest _) (cons 'transient root)))
              ((symbol-function 'read-directory-name)
               (lambda (&rest _) other)))
      (save-window-excursion
        (unwind-protect
            (progn
              ;; A project object.
              (egent-list-sessions (cons 'transient root))
              (push (get-buffer (format "*Egent Sessions: %s*" name)) buffers)
              (with-current-buffer (car buffers)
                (should (equal default-directory root))
                (should (equal list-buffers-directory root)))
              ;; No prefix: the current project.
              (kill-buffer (pop buffers))
              (call-interactively #'egent-list-sessions)
              (push (get-buffer (format "*Egent Sessions: %s*" name)) buffers)
              (with-current-buffer (car buffers)
                (should (equal list-buffers-directory root)))
              ;; One prefix argument: ask for a directory.
              (let ((current-prefix-arg '(4)))
                (call-interactively #'egent-list-sessions))
              (let ((buffer (get-buffer
                             (format "*Egent Sessions: %s*"
                                     (file-name-nondirectory
                                      (directory-file-name other))))))
                (push buffer buffers)
                (with-current-buffer buffer
                  (should (equal list-buffers-directory other))))
              ;; Two prefix arguments: everything.
              (let ((current-prefix-arg '(16)))
                (call-interactively #'egent-list-sessions))
              (push (get-buffer "*Egent Sessions*") buffers)
              (with-current-buffer "*Egent Sessions*"
                (should-not list-buffers-directory)))
          (dolist (dir (list root other))
            (delete-directory dir t))
          (mapc #'kill-buffer (delq nil buffers)))))))

(ert-deftest egent-session-point ()
  ;; Point is at the end of the buffer when a session buffer is created,
  ;; while the history of a resumed session is replayed and after that,
  ;; also in the window.
  (let ((saved egent-providers))
    (setq egent-providers `((fake :backend acp
                             :command ("python3" ,-agent-script))))
    (unwind-protect
        (save-window-excursion
          (dolist (id '(nil "stored-1"))
            (let* ((buffer (egent--new-session 'fake temporary-file-directory
                                               id (and id "Old session")))
                   (-session (buffer-local-value 'egent--session buffer)))
              (unwind-protect
                  (progn
                    (should (= (with-current-buffer buffer (point))
                               (with-current-buffer buffer (point-max))))
                    (pop-to-buffer buffer)
                    (should (= (window-point) (point-max)))
                    (-wait (lambda () (eq (egent--session-status -session) 'ready)))
                    (should (= (point) (point-max)))
                    (should (= (window-point) (point-max)))
                    ;; Also in a window that is not selected, when the
                    ;; prompt changes.
                    (let ((window (display-buffer
                                   buffer '(display-buffer-pop-up-window))))
                      (set-window-point window (point-max))
                      (with-current-buffer buffer
                        (-set-title -session "Other title"))
                      (should (= (window-point window) (point-max)))))
                (let ((kill-buffer-query-functions nil))
                  (kill-buffer buffer))))))
      (setq egent-providers saved
            egent--saved-sessions-cache nil))))

(ert-deftest egent-scroll-to-bottom ()
  ;; With point at the end of the buffer, the window scrolls to show it
  ;; on its last line when output arrives, as in comint.
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *egent-scroll*")))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (egent-session-mode)
            (add-hook 'egent-output-hook #'egent--scroll-to-bottom-maybe nil t)
            (setq default-directory temporary-file-directory)
            (let* ((window (selected-window))
                   (session (egent-acp--session-create
                             :buffer buffer :provider (list 'fake)))
                   (row (lambda ()
                          (count-screen-lines (window-start window) (point) t window)))
                   (height (window-body-height window)))
              (setq-local egent--session session)
              (egent--update-prompt)
              (goto-char (point-max))
              (dotimes (i (* 3 height))
                (egent--notice session (format "Line %d" i))
                (should (= (point) (point-max)))
                (should (<= (funcall row) height)))
              (should (> (window-start window) (point-min)))
              (should (= (funcall row) (- height scroll-margin)))
              ;; Point somewhere else: the window doesn't scroll.
              (goto-char (point-min))
              (set-window-start window (point-min))
              (egent--notice session "One more")
              (should (= (window-start window) (point-min)))))
        (kill-buffer buffer)))))

(ert-deftest egent-collapsed-label ()
  ;; Collapsed tool calls show their title up to the first line break or
  ;; `fill-column', expanded ones all of it.
  (dolist (title (list (concat (make-string 40 ?x) "more")
                       (concat (make-string 10 ?x) "\nmore")))
    (with-temp-buffer
      (egent-session-mode)
      (setq fill-column 30)
      (let ((egent-collapse-activity t)
            (session (egent-acp--session-create :buffer (current-buffer))))
        (egent--update-tool-call session "c1" `((title . ,title) (status . "completed")))
        (let ((block (gethash '(tool . "c1") egent--blocks)))
          (should (egent--block-hidden-p block))
          (should (string-search title (buffer-string)))
          (should-not (string-search "more" (-visible-text)))
          (should (string-search "xxxxxxxxxx" (-visible-text)))
          (egent-toggle-block block)
          (should (string-search title (-visible-text))))))))

(ert-deftest egent-toggle-changes-icon-in-place ()
  (with-temp-buffer
    (egent-session-mode)
    (let ((egent-collapse-activity nil)
          (session (egent-acp--session-create :buffer (current-buffer))))
      (egent--update-tool-call session "c1" '((title . "Read") (status . "completed")))
      (let* ((block (gethash '(tool . "c1") egent--blocks))
             (start (alist-get 'position block))
             (text (buffer-string))
             (button (button-at start))
             (open (button-get button 'display)))
        (should-not (egent--block-hidden-p block))
        (egent-toggle-block block)
        (should (egent--block-hidden-p block))
        (should-not (equal open (button-get button 'display)))
        (should (equal text (buffer-string)))
        (egent-toggle-block block)
        (should-not (egent--block-hidden-p block))
        (should (equal open (button-get button 'display)))
        ;; The button does it too.
        (goto-char start)
        (push-button)
        (should (egent--block-hidden-p block))))))

(ert-deftest egent-redisplay-keeps-one-button ()
  (with-temp-buffer
    (egent-session-mode)
    (let ((egent-collapse-activity t)
          (session (egent-acp--session-create :buffer (current-buffer))))
      (egent--update-tool-call session "c1" '((title . "Read") (status . "pending")))
      (let ((block (gethash '(tool . "c1") egent--blocks)))
        (dotimes (_ 3)
          (egent--update-tool-call session "c1" '((status . "completed"))))
        (should (= (length (seq-filter (lambda (ov) (overlay-get ov 'button))
                                       (overlays-in (point-min) (point-max))))
                   1))
        ;; Redisplaying keeps the block collapsed.
        (should (egent--block-hidden-p block))))))

(ert-deftest egent-block-prefix ()
  ;; The first line of a block has only a `wrap-prefix', the others also
  ;; a `line-prefix'.
  (with-temp-buffer
    (egent-session-mode)
    (let ((egent-collapse-activity nil)
          (session (egent-acp--session-create :buffer (current-buffer))))
      (egent--update-tool-call session "c1"
                               '((title . "Run\nscript")
                                 (status . "completed")
                                 (content . ((:type text :text "out")))))
      (goto-char (point-min))
      (search-forward "Run")
      (should (equal (get-text-property (point) 'wrap-prefix) egent--block-prefix))
      (should-not (get-text-property (pos-bol) 'line-prefix))
      (dolist (text '("script" "out"))
        (search-forward text)
        (should (equal (get-text-property (pos-bol) 'line-prefix)
                       egent--block-prefix))
        (should (equal (get-text-property (pos-bol) 'wrap-prefix)
                       egent--block-prefix))))))

(ert-deftest egent-collapse-activity ()
  (dolist (setting '(nil t butlast))
    (with-temp-buffer
      (egent-session-mode)
      (let* ((egent-collapse-activity setting)
             (session (egent-acp--session-create :buffer (current-buffer)))
             (hidden (lambda (key) (egent--block-hidden-p
                                    (gethash key egent--blocks)))))
        (egent--update-message session "t1" 'thought "Hmm" t)
        (egent--update-tool-call session "c1" '((title . "Read") (status . "completed")))
        (should (eq (funcall hidden '(thought . "t1")) (and setting t)))
        (should (eq (funcall hidden '(tool . "c1")) (eq setting t)))
        (egent--update-message session "m1" 'message "Done" t)
        (should (eq (funcall hidden '(tool . "c1")) (and setting t)))))))

(ert-deftest egent-fork-session ()
  (let (call buffer)
    (cl-defmethod egent--fork-session ((_ (eql 'egent-tests-fork)) provider &rest args)
      (setq call (cons (car provider) args))
      (futur-done '((id . "new") (directory . "/orig"))))
    ;; Pretend the library of the fake backend is loaded.  Continuations
    ;; run without our dynamic bindings, so we can't bind `features'.
    (provide 'egent-egent-tests-fork)
    (let ((egent-providers '((fake :backend egent-tests-fork))))
      (cl-letf (((symbol-function 'egent--new-session)
                 (lambda (provider directory id title)
                   (setq buffer (list provider directory id title)))))
        ;; A saved session is copied.
        (futur-blocking-wait-to-get-result
         (egent-fork-session '(fake . "old") t))
        (should (equal call '(fake "old" nil)))
        ;; The new session is where the original is.
        (should (equal buffer '(fake "/orig/" "new" nil)))
        ;; A marker in a session buffer designates the session and the
        ;; point to fork at, unless it is at the prompt.
        (with-temp-buffer
          (egent-session-mode)
          (let ((session (egent-acp--session-create
                          :provider (car egent-providers) :id "open"
                          :buffer (current-buffer))))
            (setq egent--session session)
            (egent--update-message session "m" 'message "Hello" t)
            (let ((inside (copy-marker (point-min)))
                  (prompt (copy-marker (point-max))))
              (futur-blocking-wait-to-get-result
               (egent-fork-session inside t))
              (should (equal call (list 'fake "open" inside)))
              (futur-blocking-wait-to-get-result
               (egent-fork-session prompt t))
              (should (equal call '(fake "open" nil))))
            ;; Keep the buffer's process from reporting to a dead session.
            (setq egent--session nil)))))))

(ert-deftest egent-undo-keeps-output ()
  ;; Output arriving while the user edits the prompt is not undone.
  (with-temp-buffer
    (egent-session-mode)
    (let ((session (egent-acp--session-create :buffer (current-buffer))))
      (buffer-enable-undo)
      ;; A stand-in for the prompt, so that typed text is after the
      ;; output marker.
      (insert "> ")
      (set-marker egent--output-marker (point-min))
      (undo-boundary)
      (insert "first")
      (undo-boundary)
      (egent--insert-chunk session 'message "Hello " "m")
      (goto-char (point-max))
      (insert " second")
      (undo-boundary)
      (egent--insert-chunk session 'message "world" "m")
      (let ((block (egent--block-before egent--output-marker))
            (typed (lambda ()
                     (buffer-substring-no-properties
                      (marker-position egent--output-marker) (point-max)))))
        (should (string-suffix-p "first second" (funcall typed)))
        (undo)
        (should (string-suffix-p "first" (funcall typed)))
        (undo-boundary)
        (let ((last-command 'undo))
          (undo))
        (should-not (string-search "first" (funcall typed)))
        (should (equal (buffer-substring-no-properties
                        (alist-get 'position block) (egent--block-end block))
                       "Hello world"))))))

(ert-deftest egent-new-prompt-resets-undo ()
  ;; Undo does not reach the text of earlier prompts.
  (-with-session
    (goto-char (point-max))
    (insert "hello")
    (should buffer-undo-list)
    (comint-send-input)
    (should-not buffer-undo-list)))

(ert-deftest egent-list-buffers-directory ()
  (-with-session
    (should (equal list-buffers-directory default-directory))
    (should (equal default-directory
                   (file-name-as-directory temporary-file-directory)))))

(ert-deftest egent-output-without-undo ()
  ;; Output works in buffers where undo is disabled.
  (with-temp-buffer
    (egent-session-mode)
    (let ((session (egent-acp--session-create :buffer (current-buffer))))
      (buffer-disable-undo)
      (egent--insert-chunk session 'message "Hello" "m")
      (should (eq buffer-undo-list t))
      (should (string-search "Hello" (buffer-string))))))

(defun -markdown-available-p ()
  "Return non-nil if Markdown can be rendered."
  (and (treesit-available-p)
       (treesit-language-available-p 'markdown)
       (treesit-language-available-p 'markdown-inline)))

(ert-deftest egent-render-markdown ()
  ;; Markdown is rendered by fontification, which hides markup, and
  ;; only where it is displayed.
  (skip-unless (-markdown-available-p))
  (let ((egent-render-markdown t)
        (egent-collapse-activity nil))
    (with-temp-buffer
      (egent-session-mode)
      (let ((session (egent-acp--session-create :buffer (current-buffer))))
        (egent--update-message session "m" 'message
                               "some **bold** text\n\n---\nnot metadata: really\n" t)
        (let* ((block (egent--block-before egent--output-marker))
               (start (alist-get 'position block)))
          (should-not (invisible-p (+ start 5)))
          (jit-lock-fontify-now start (+ start 8))
          (should (invisible-p (+ start 5)))
          (should (get-text-property (+ start 8) 'face))
          (should (equal (-visible-text)
                         "some bold text\n\n---\nnot metadata: really\n\n\n"))
          ;; The work buffer is an indirect buffer that persists.
          (should (eq (buffer-base-buffer egent--markdown-buffer)
                      (current-buffer)))
          (let ((work egent--markdown-buffer))
            (jit-lock-refontify)
            (jit-lock-fontify-now)
            (should (eq egent--markdown-buffer work))))))))

(defun -rendering-of (block)
  "Return the characters of BLOCK with the properties of their rendering."
  (let (result)
    (dolist (pos (number-sequence (alist-get 'position block)
                                  (1- (egent--block-end block))))
      (push (list (char-after pos)
                  (and (get-text-property pos 'invisible) t)
                  (get-text-property pos 'face)
                  (get-text-property pos 'display))
            result))
    (nreverse result)))

(defun -redisplay ()
  "Do what redisplay does for fontification in the current buffer."
  (jit-lock-fontify-now))

(ert-deftest egent-render-markdown-streaming ()
  ;; Messages are rendered as they stream in, and the result is the same
  ;; as rendering the final text at once, including when the text ends
  ;; without a newline.
  (skip-unless (-markdown-available-p))
  (let ((egent-render-markdown t)
        (egent-collapse-activity nil))
    (dolist (case '(("Hi **bold** and `code`\n\n- a\n- *b*\n\n# Title"
                     "Hi bold and code\n\n- a\n- b\n\nTitle")
                    ;; Hidden fence lines leave no blank lines.
                    ("Intro\n\n```\n(foo 1)\n```"
                     "Intro\n\n(foo 1)\n")
                    ;; The opening delimiter is hidden only once the
                    ;; closing one arrives, on a later line.
                    ("A **bold that\nspans lines** here"
                     "A bold that\nspans lines here")
                    ;; A line with only "-" makes the previous line a
                    ;; heading, until the list item arrives.
                    ("Intro:\n- a\n- b"
                     "Intro:\n- a\n- b")
                    ;; A closing delimiter at the end of a line.
                    ("- **Title:**\n  - It follows.\n- Other"
                     "- Title:\n  - It follows.\n- Other")
                    ;; A trailing delimiter that has no closing one yet
                    ;; must not change the rendering of earlier text.
                    ("**Bold** one\n- **Item.** Text\n\n**R"
                     "Bold one\n- Item. Text\n\n**R")))
      (let ((text (car case))
            streamed whole)
        (with-temp-buffer
          (egent-session-mode)
          (let ((session (egent-acp--session-create :buffer (current-buffer))))
            (dotimes (i (length text))
              (egent--insert-chunk session 'message (substring text i (1+ i)) "m")
              (-redisplay))
            (let ((block (egent--block-before egent--output-marker)))
              (setq streamed (-rendering-of block))
              (save-restriction
                (narrow-to-region (alist-get 'position block)
                                  (egent--block-end block))
                (should (equal (-visible-text)
                               (cadr case)))))))
        (with-temp-buffer
          (egent-session-mode)
          (let ((session (egent-acp--session-create :buffer (current-buffer))))
            (egent--update-message session "m" 'message text t)
            (jit-lock-fontify-now)
            (setq whole (-rendering-of (egent--block-before egent--output-marker)))))
        (should (equal streamed whole))))))

(ert-deftest egent-render-markdown-disabled ()
  (let ((egent-render-markdown nil))
    (with-temp-buffer
      (egent-session-mode)
      (let ((session (egent-acp--session-create :buffer (current-buffer))))
        (egent--update-message session "m" 'message "a **b**" t)
        (jit-lock-fontify-now)
        (should (equal (-visible-text) "a **b**\n\n"))
        (should (eq egent--markdown-buffer (quote none)))))))

(ert-deftest egent-tool-content ()
  (skip-unless (executable-find "diff"))
  (let ((egent-render-markdown nil)
        (egent-collapse-activity nil))
    (with-temp-buffer
      (egent-session-mode)
      (let ((session (egent-acp--session-create :buffer (current-buffer))))
        (egent--update-tool-call
         session "c1"
         `((title . "Edit") (status . "completed")
           (content . ((:type markdown :text "some *text*\n\n")
                       (:type text :text "output\n" :face shadow)
                       (:type diff :path "f.txt" :old "a\n" :new "b\n")
                       (:type text :text "")))))
        (let ((text (-visible-text)))
          (should (string-match-p
                   "Edit\nsome \\*text\\*\noutput\n--- f.txt\n\\+\\+\\+ f.txt\n@@ -1 \\+1 @@\n-a\n\\+b\n\n"
                   text)))
        (goto-char (point-min))
        (search-forward "output")
        (should (eq (get-text-property (1- (point)) 'face) 'shadow))
        (search-forward "+b")
        (should (eq (get-text-property (1- (point)) 'face) 'diff-added))
        (search-backward "@@")
        (should (eq (get-text-property (point) 'face) 'diff-hunk-header))))))

(ert-deftest egent-collapse-keeps-markup-hidden ()
  ;; Expanding a block must not reveal markup hidden by the renderer.
  (skip-unless (-markdown-available-p))
  (let ((egent-render-markdown t)
        (egent-collapse-activity nil))
    (with-temp-buffer
      (egent-session-mode)
      (let* ((session (egent-acp--session-create :buffer (current-buffer)))
             (title "Run a long title that will not fit in the first line"))
        (egent--update-tool-call
         session "c1"
         `((title . ,title) (status . "completed")
           (content . ((:type markdown :text "a **bold** word\nsecond **line**")))))
        (jit-lock-fontify-now)
        (let ((block (gethash '(tool . "c1") egent--blocks)))
          (should (string-search "a bold word" (-visible-text)))
          (egent-toggle-block block)
          (should-not (string-search "bold" (-visible-text)))
          (egent-toggle-block block)
          (should (string-search "a bold word\nsecond line" (-visible-text)))
          (should-not (string-search "**" (-visible-text))))))))

(ert-deftest egent-collapsed-block-rendered-later ()
  ;; Rendering the details of a collapsed block, which happens when it
  ;; is displayed, must not reveal them.
  (skip-unless (-markdown-available-p))
  (let ((egent-render-markdown t)
        (egent-collapse-activity t))
    (with-temp-buffer
      (egent-session-mode)
      (let ((session (egent-acp--session-create :buffer (current-buffer))))
        (egent--update-tool-call
         session "c1"
         `((title . "Read docs") (status . "completed")
           (content . ((:type markdown :text
                              "<tag>WebFetch</tag>\n\n[a note] and **bold**\n"))))
         )
        (should-not (string-search "WebFetch" (-visible-text)))
        (jit-lock-fontify-now)
        (should-not (string-search "WebFetch" (-visible-text)))
        (should-not (string-search "bold" (-visible-text)))))))

(defun -separator-after (block)
  "Return the visible text of the separator after BLOCK."
  (let ((separator "")
        (end (egent--block-end block)))
    (dotimes (i 2)
      (unless (invisible-p (+ end i))
        (setq separator (concat separator (buffer-substring-no-properties
                                           (+ end i) (+ end i 1))))))
    separator))

(ert-deftest egent-collapsed-block-keeps-one-blank-line ()
  ;; One blank line follows a block, whether or not its details were
  ;; rendered.  The renderer hides the line break after a closing code
  ;; fence, which must not be the one after the block.
  (skip-unless (-markdown-available-p))
  (let ((egent-render-markdown t)
        (egent-collapse-activity t))
    (with-temp-buffer
      (egent-session-mode)
      (let ((session (egent-acp--session-create :buffer (current-buffer))))
        (dolist (case '(("a" "plain") ("b" "```console\nX\n```") ("c" nil)))
          (egent--update-tool-call
           session (car case)
           `((title . ,(format "Tool %s" (car case))) (status . "completed")
             (content . ,(and (cadr case)
                              (list (list :type 'markdown :text (cadr case))))))))
        (egent--insert-chunk session 'message "after" "m2")
        (dolist (rendered '(nil t))
          (when rendered (jit-lock-fontify-now))
          (dolist (id '("a" "b" "c"))
            (should (equal (-separator-after (gethash (cons 'tool id) egent--blocks))
                           "\n\n"))))
        ;; Expanded too, and the line break after the closing fence,
        ;; which the renderer hides, adds no blank line of its own.
        (let ((block (gethash '(tool . "b") egent--blocks)))
          (egent-toggle-block block)
          (jit-lock-fontify-now)
          (should (equal (-separator-after block) "\n\n"))
          (should (invisible-p (1- (egent--block-end block)))))))))

(ert-deftest egent-render-markdown-code-block-background ()
  ;; The background of code blocks comes from an overlay in the Markdown
  ;; buffer, which must end up as a face in the session buffer.
  (skip-unless (-markdown-available-p))
  (let ((egent-render-markdown t)
        (egent-collapse-activity nil))
    (with-temp-buffer
      (egent-session-mode)
      (let ((session (egent-acp--session-create :buffer (current-buffer))))
        (egent--update-message session "m" 'message
                               "Before\n\n```sh\nls -l\n```\n\nAfter" t)
        (jit-lock-fontify-now)
        (let ((start (alist-get 'position (egent--block-before egent--output-marker))))
          (goto-char start)
          (search-forward "ls -l")
          (should (memq 'markdown-ts-code-block-markup-hidden
                        (ensure-list (get-text-property (match-beginning 0) 'face))))
          (goto-char start)
          (search-forward "Before")
          (should-not (memq 'markdown-ts-code-block-markup-hidden
                            (ensure-list (get-text-property (match-beginning 0) 'face))))
          (search-forward "After")
          (should-not (memq 'markdown-ts-code-block-markup-hidden
                            (ensure-list (get-text-property (match-beginning 0) 'face)))))))))

(ert-deftest egent-render-markdown-code-block-syntax ()
  ;; Code in a fenced block is fontified natively, as a language without
  ;; and as one with a tree-sitter mode, while it streams in.
  (skip-unless (-markdown-available-p))
  (dolist (case '(("elisp" "(defun foo () \"bar\")" font-lock-keyword-face)
                  ("python" "def foo(): return \"bar\"" font-lock-keyword-face)))
    (skip-unless (or (equal (car case) "elisp")
                     (treesit-language-available-p 'python)))
    (let ((egent-render-markdown t)
          (egent-collapse-activity nil)
          (text (format "Intro\n\n```%s\n%s\n```" (car case) (cadr case))))
      (with-temp-buffer
        (egent-session-mode)
        (let ((session (egent-acp--session-create :buffer (current-buffer))))
          (dotimes (i (length text))
            (egent--insert-chunk session 'message (substring text i (1+ i)) "m")
            (-redisplay))
          (goto-char (point-min))
          (search-forward (cadr case))
          (let ((faces (delete-dups
                        (mapcan (lambda (pos)
                                  (copy-sequence
                                   (ensure-list (get-text-property pos 'face))))
                                (number-sequence (match-beginning 0)
                                                 (1- (match-end 0)))))))
            (should (memq (nth 2 case) faces))
            (should (memq 'markdown-ts-code-block-markup-hidden faces)))
          (should-not (string-search "```" (-visible-text))))))))

(ert-deftest egent-render-markdown-after-other-text ()
  ;; The Markdown buffer is narrowed to the text last rendered, which
  ;; must not keep the grammar from seeing the line break after the
  ;; next text, or it misparses the closing fence at the very end.
  (skip-unless (-markdown-available-p))
  (let ((egent-render-markdown t)
        (egent-collapse-activity nil))
    (with-temp-buffer
      (egent-session-mode)
      (let ((session (egent-acp--session-create :buffer (current-buffer))))
        (egent--update-message session "m1" 'message "Hello there." t)
        (jit-lock-fontify-now)
        (egent--update-message session "m2" 'message
                               "Intro\n\n```sh\necho hi\n```" t)
        (jit-lock-fontify-now)
        (should (invisible-p (1- (egent--block-end (egent--block-before egent--output-marker)))))))))

(ert-deftest egent-render-markdown-parses-only-the-message ()
  ;; Regression test for slow streaming.  `font-lock-fontify-region'
  ;; widens the buffer unless `font-lock-dont-widen' is set, so each
  ;; fontification parsed the whole session as a single Markdown
  ;; document: the cost grew with the session instead of the message,
  ;; and an unclosed fence in an earlier block blanked later messages.
  ;; (The parsers cannot reuse their trees for the inline grammar, so
  ;; the amount of text parsed is what decides the cost.)
  (skip-unless (-markdown-available-p))
  (let ((egent-render-markdown t)
        (egent-collapse-activity nil)
        (sizes nil))
    (with-temp-buffer
      (egent-session-mode)
      (let ((session (egent-acp--session-create :buffer (current-buffer))))
        (egent--update-message session "m0" 'message
                               "An unclosed fence:\n\n```\nfoo\n" t)
        (dotimes (i 50)
          (egent--update-message session (format "h%d" i) 'message
                                 (format "Earlier **message** %d, long enough to count.\n" i)
                                 t))
        (jit-lock-fontify-now)
        (egent--update-message session "m" 'message "Later **bold** text" t)
        (let ((block (egent--block-before egent--output-marker)))
          (advice-add 'treesit-font-lock-fontify-region :before
                      (lambda (&rest _)
                        (push (- (point-max) (point-min)) sizes))
                      '((name . egent-test-size)))
          (unwind-protect
              (progn
                (jit-lock-fontify-now (alist-get 'position block)
                                      (egent--block-end block))
                (should sizes)
                ;; Only the message (and its line break) is parsed.
                (should (<= (apply #'max sizes)
                            (- (egent--block-end block)
                               (alist-get 'position block)
                               -2)))
                ;; And the earlier fence does not affect it.
                (should (invisible-p (+ (alist-get 'position block) 6))))
            (advice-remove 'treesit-font-lock-fontify-region 'egent-test-size)))))))

(ert-deftest egent-render-markdown-forgets-inline-ranges ()
  ;; Regression test for slow streaming.  The inline parser parses all
  ;; its ranges again when any of them changes, so its cost grows with
  ;; the number of ranges it keeps.  Those of text fontified earlier
  ;; must be dropped when fontifying the end of a growing message.
  (skip-unless (-markdown-available-p))
  (let ((egent-render-markdown t)
        (egent-collapse-activity nil))
    (with-temp-buffer
      (egent-session-mode)
      (let ((session (egent-acp--session-create :buffer (current-buffer))))
        (egent--insert-chunk session 'message
                             (apply #'concat (make-list 40 "Some **bold** text.\n\n"))
                             "m")
        (jit-lock-fontify-now)
        (let ((end (point-max)))
          (egent--insert-chunk session 'message "More text" "m")
          (jit-lock-fontify-now (- end 5) (point-max)))
        (with-current-buffer egent--markdown-buffer
          (should (<= (length (treesit-parser-included-ranges
                               (treesit-parser-create 'markdown-inline)))
                      3)))))))

(ert-deftest egent-saved-session-table ()
  (let* ((table (egent--saved-session-table
                 'fake '(((id . "a") (title . "First") (directory . "/tmp/x/")
                    (updated . "2026-01-02T03:04:05Z"))
                   ((id . "b"))
                   ((id . "c") (title . "Newer")
                    (updated . "2026-02-01T00:00:00Z")))))
         (metadata (completion-metadata "" table nil))
         (annotate (completion-metadata-get metadata 'annotation-function))
         (annotation (funcall annotate "First")))
    (should (equal (all-completions "" table) '("Newer" "First" "b")))
    (should (eq (completion-metadata-get metadata 'category) 'egent-session))
    (should (string-match-p "/tmp/x/\\'" annotation))
    (should (string-match-p "\\` +fake +.*2026-01-02" annotation))
    ;; The annotation starts with a space up to the column after the
    ;; longest candidate, at least 20.
    (should (equal (get-text-property 0 'display annotation)
                   '(space :align-to (+ left 20))))
    (should (equal (substring-no-properties
                    (egent--truncate-left "~/abcdefghij/klmnop/" 12))
                   "…hij/klmnop/"))
    (should (equal (egent--truncate-left "~/short/" 12) "~/short/"))
    ;; Without time and directory, only the provider is left.
    (should (equal (string-trim (substring-no-properties (funcall annotate "b")))
                   "fake"))))

;; Local Variables:
;; read-symbol-shorthands: (("-" . "egent-tests--"))
;; End:

(provide 'egent-tests)

(ert-deftest egent-session-settings-menu ()
  (-with-session
    (let* ((model (lambda ()
                    (alist-get 'value
                               (cdr (assoc "model"
                                           (egent--session-get-options -session))))))
           (children (cl-letf (((symbol-function 'transient-scope)
                                (lambda (&rest _) -session)))
                       (egent--settings-children nil)))
           (spec (car (any (lambda (c) (equal (plist-get (cdr c) :key) "m"))
                           children)))
           (obj (apply #'make-instance spec))
           (before (funcall model))
           messages)
      (should (equal (sort (mapcar (lambda (c) (plist-get (cdr c) :key))
                                   children))
                     '("m" "p")))
      (should (eq (car spec) 'egent--transient-setting-toggle))
      (should (equal (oref obj current) before))
      (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) -session))
                ((symbol-function 'transient-suffix-object) (lambda () obj))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (call-interactively (plist-get (cdr spec) :command))
        (-wait (lambda () messages)))
      (should (string-match-p "\\`Model set to `.*'\\'" (car messages)))
      (should-not (equal (funcall model) before)))))

;;; egent-tests.el ends here
