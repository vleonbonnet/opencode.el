;;; drover-usage-test.el --- Tests of what agents cost  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; A trimmed copy of drover's test/drover-usage-test.el, for the tests of
;; opencode-edits-test.el: its calls of macros that only drover's files
;; declare, here and in drover-test-helpers.el, which those tests never
;; load.  The last test comes from drover's test/drover-core-test.el.

;;; Code:

(require 'drover-test-helpers)

(defconst drover-usage-test-prices
  '(("opus" :input 5 :output 25 :cache-read 0.5 :cache-write 6.25 :cache-write-1h 10)
    ("gpt" :input 1 :output 8 :cache-read 0.1 :cache-write 0))
  "Prices of the tests, dollars per million tokens.")

(defmacro drover-usage-test-with (&rest body)
  "Run BODY with the usage's sources fresh, over the fixtures' homes.
`home' is the homes' directory.  Every harness is priced, at
`drover-usage-test-prices', but OpenCode's GitHub Copilot, included;
OpenCode's catalog prices nothing."
  (declare (indent 0) (debug t))
  `(drover-test-with-homes
     (drover-test-with-backend nil
       (let ((drover-usage--started nil)
             (drover-usage--starting nil)
             (drover-usage--claude-index nil)
             (drover-usage--codex-index nil)
             (drover-usage--oc nil)
             (drover-usage--facts nil)
             (drover-usage--generation 0)
             (drover-usage--changed nil)
             (drover-usage--notify-timer nil)
             (drover-usage--remote (make-hash-table :test #'equal))
             (drover-usage--logins (make-hash-table :test #'equal))
             (drover-usage--opencode-logins (make-hash-table :test #'equal))
             (drover-usage--logins-timer nil)
             (drover-usage--catalog nil)
             (drover-usage-changed-hook nil)
             (drover-usage-filter nil)
             (drover-usage-period 'all)
             (drover-usage-group-by 'project)
             (drover-usage-breakdown 'model)
             (drover-usage-sort-by 'cost)
             (drover-usage-prices drover-usage-test-prices)
             (drover-usage-billing '((opencode "\\`github-copilot" included) (nil nil priced)))
             (drover-list-usage-function #'drover-usage-session-text)
             (kill-emacs-hook nil))
         (cl-letf (((symbol-function 'drover-usage--opencode-catalog) #'ignore)
                   ((symbol-function 'drover-usage--remote-hosts) #'ignore))
           (unwind-protect
               (progn ,@body)
             (drover-usage-stop)
             (dolist (timer (list drover-usage--notify-timer drover-usage--logins-timer))
               (when (timerp timer)
                 (cancel-timer timer)))))))))

(ert-deftest drover-usage-test-claude-code ()
  "Claude Code's replies are counted once each, subagents with their conversation, priced."
  (drover-usage-test-with
    (let ((now (float-time)))
      (drover-usage-test-claude now)
      (drover-usage-scan)
      ;; A: msg_1 as told last, msg_2, and its subagent's msg_3.
      (drover-usage-test-check (drover-usage-test-totals 'claude-code drover-usage-test-a)
                               '(16 109 3100 310) (/ (+ 2925 3775 342.5) 1e6))
      ;; Its subagent alone, as the claude-code backend names it.
      (drover-usage-test-check (drover-usage-test-sum
                                (drover-usage-session-totals
                                 (drover-session-create :backend 'claude-code
                                                        :id (concat drover-usage-test-a "/agent-x")
                                                        :engine 'claude-code)))
                               '(1 9 100 10) 342.5e-6)
      ;; B: its copy of msg_1 counts for A, which recorded it first.
      (drover-usage-test-check (drover-usage-test-totals 'claude-code drover-usage-test-b)
                               '(2 4 0 0) 110e-6)
      (let ((total (drover-usage-totals 'today)))
        (drover-usage-test-check (drover-usage-test-sum total) '(18 113 3100 310)
                                 (/ (+ 2925 3775 342.5 110) 1e6))))))

(ert-deftest drover-usage-test-claude-code-appended ()
  "Replies appended are read as they come, the file read on from where it was, in pieces."
  (drover-usage-test-with
    (let* ((now (float-time))
           (file (drover-usage-test-claude now))
           (directory (expand-file-name "work/alpha/" home))
           (drover-usage-read-chunk 300))
      (drover-usage-scan)
      (should (= (plist-get (drover-transcript-lookup drover-usage--claude-index file) :offset)
                 (file-attribute-size (file-attributes file))))
      ;; The same message told again, then a new one.
      (drover-fixture-claude-append
       file
       (drover-usage-test-reply drover-usage-test-a directory (- now 20) "msg_2"
                                '(:input 5 :hour 200 :read 2000 :output 31))
       (drover-usage-test-reply drover-usage-test-a directory (- now 10) "msg_5"
                                '(:input 100 :read 0 :output 1000)))
      (let ((reads 0))
        (cl-letf* ((read (symbol-function 'drover-usage--claude-read))
                   ((symbol-function 'drover-usage--claude-read)
                    (lambda (&rest arguments) (cl-incf reads) (apply read arguments))))
          (drover-usage-scan))
        ;; Two records of about 900 bytes, 300 at a time, from where it ended.
        (should (<= 2 reads 4)))
      ;; msg_2 as told last, over the end of the file; msg_5 new.
      (drover-usage-test-check (drover-usage-test-totals 'claude-code drover-usage-test-a)
                               '(116 1110 3100 310)
                               (/ (+ 2925 3800 25500 342.5) 1e6)))))

(ert-deftest drover-usage-test-claude-code-kept ()
  "What was read is kept between Emacs sessions, and only what changed is read again."
  (drover-usage-test-with
    (let ((now (float-time)))
      (drover-usage-test-claude now)
      (drover-usage-scan)
      (drover-usage-stop)
      (setq drover-usage--facts nil)
      (let ((reads 0))
        (cl-letf* ((read (symbol-function 'drover-usage--claude-read))
                   ((symbol-function 'drover-usage--claude-read)
                    (lambda (&rest arguments) (cl-incf reads) (apply read arguments))))
          (drover-usage-scan))
        (should (= reads 0)))
      (drover-usage-test-check (drover-usage-test-totals 'claude-code drover-usage-test-a)
                               '(16 109 3100 310) (/ (+ 2925 3775 342.5) 1e6)))))

(ert-deftest drover-test-attention-sessions ()
  (drover-test-with-backend (list (drover-test-session "idle")
                                  (drover-test-session "done" :status 'done :since 2.0)
                                  (drover-test-session "waiting" :status 'waiting :since 3.0))
    (should (equal (drover-test-ids (drover-attention-sessions)) '("waiting" "done")))))

(provide 'drover-usage-test)
;;; drover-usage-test.el ends here
