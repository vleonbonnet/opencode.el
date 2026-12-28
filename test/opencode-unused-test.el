;;; opencode-unused-test.el --- Tests of closing buffers no longer used  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Recorded sessions are opened without display, then their registry
;; entries aged: a buffer closes once its session is old enough, and
;; stays for each reason it has to.

;;; Code:

(require 'opencode-test-helpers)

(defun opencode-test-unused-age (buffer days)
  "Have everything BUFFER's session did be DAYS old."
  (let ((entry (opencode-state-get (buffer-local-value 'opencode-session-id buffer)))
        (time (- (float-time) (* 86400 days))))
    (should entry)
    (dolist (key '(:created :updated :started :idle :viewed :activity))
      (plist-put entry key time))))

(defmacro opencode-test-with-unused (days &rest body)
  "Run BODY with `buffer', a session's not used for DAYS days, and timers held."
  (declare (indent 1) (debug t))
  `(opencode-test-with-server
     (opencode-test-with-held-timers
       (let* ((opencode-close-unused-after 30)
              (opencode--unused-timer nil)
              (buffer (opencode-test-open (opencode-test-scenario "text"))))
         (opencode-test-reconnect)
         (opencode-test-run-until-loaded)
         (opencode-test-unused-age buffer ,days)
         ,@body))))

(defun opencode-test-run-until-loaded ()
  "Run the timers held, but those of this module, until the registry is loaded."
  (let ((rounds 0))
    (while (and (not (opencode-state-loaded-p)) (< (cl-incf rounds) 20))
      (setq opencode-test-timers
            (seq-remove (lambda (timer) (eq (timer--function timer) #'opencode--close-unused-buffers))
                        opencode-test-timers))
      (opencode-test-run-timers))
    (should (opencode-state-loaded-p))))

(ert-deftest opencode-test-unused-closes ()
  "The buffer of a session not used for the days set closes, and nothing asks."
  (opencode-test-with-unused 31
    (let ((id (buffer-local-value 'opencode-session-id buffer)))
      (with-current-buffer buffer
        (add-hook 'kill-buffer-query-functions (lambda () (ert-fail "Asked")) nil t))
      (opencode--close-unused-buffers)
      (should-not (buffer-live-p buffer))
      (should-not (gethash id opencode-session-buffers))
      ;; The session is there still, and opens again.
      (should (opencode-state-get id))
      (should (buffer-live-p (opencode-test-open id))))))

(ert-deftest opencode-test-unused-keeps ()
  "A buffer stays for each reason it has to, and closes without it."
  (dolist (reason
           (list
            (cons "used lately" (lambda (buffer) (opencode-test-unused-age buffer 29)))
            (cons "never closing" (lambda (_) (setq opencode-close-unused-after nil)))
            (cons "looked at lately"
                  (lambda (buffer)
                    (with-current-buffer buffer
                      (setq buffer-display-time (time-subtract nil (* 86400 2))))))
            (cons "shown" (lambda (buffer) (set-window-buffer (selected-window) buffer)
                            (with-current-buffer buffer
                              (setq buffer-display-time (time-subtract nil (* 86400 40))))))
            (cons "text typed" (lambda (buffer)
                                 (with-current-buffer buffer
                                   (goto-char (point-max))
                                   (insert "not sent"))))
            (cons "text typed out of the narrowing"
                  (lambda (buffer)
                    (with-current-buffer buffer
                      (goto-char (point-max))
                      (insert "not sent")
                      (narrow-to-region (point-min) (1+ (point-min))))))
            (cons "running" (lambda (buffer)
                              (plist-put (opencode-state-get (buffer-local-value 'opencode-session-id buffer))
                                         :running t)))
            (cons "waiting" (lambda (buffer)
                              (plist-put (opencode-state-get (buffer-local-value 'opencode-session-id buffer))
                                         :requests '((:kind question :id "frm_1" :time 0)))))
            (cons "loading" (lambda (buffer)
                              (with-current-buffer buffer (setq opencode--holding t))))
            (cons "service lost" (lambda (_) (setq opencode-state--stream 'gone)))))
    (ert-info ((car reason) :prefix "Reason: ")
      (save-window-excursion
        (opencode-test-with-unused 40
          (should (opencode--unused-days buffer))
          (funcall (cdr reason) buffer)
          (opencode--close-unused-buffers)
          (should (buffer-live-p buffer)))))))

(ert-deftest opencode-test-unused-one-at-a-time ()
  "Several buffers close from a timer each, one used meanwhile staying."
  (opencode-test-with-unused 31
    (let* ((others (mapcar (lambda (scenario)
                             (opencode-test-open (opencode-test-scenario scenario)))
                           '("shell" "reasoning")))
           (buffers (cons buffer others)))
      (opencode-test-run-until-loaded)
      (dolist (other others) (opencode-test-unused-age other 31))
      (setq opencode-test-timers nil)
      (opencode--close-unused-buffers)
      (should (= (seq-count #'buffer-live-p buffers) 2))
      (should (timerp opencode--unused-timer))
      (let ((used (seq-find #'buffer-live-p buffers)))
        (opencode-test-unused-age used 0)
        (dotimes (_ 2)
          (let ((timer opencode--unused-timer))
            (apply (timer--function timer) (timer--args timer))))
        (should (equal (seq-filter #'buffer-live-p buffers) (list used))))
      ;; The next search is due.
      (should-not (timer--args opencode--unused-timer)))))

(ert-deftest opencode-test-unused-close-failing ()
  "The next search is due even when a buffer cannot close."
  (opencode-test-with-unused 31
    (let ((fail t))
      (with-current-buffer buffer
        (add-hook 'kill-buffer-hook (lambda () (when fail (error "No"))) nil t))
      (unwind-protect
          (progn
            (opencode--close-unused-buffers)
            (should (buffer-live-p buffer))
            (should (timerp opencode--unused-timer))
            (should-not (timer--args opencode--unused-timer)))
        (setq fail nil)))))

(ert-deftest opencode-test-unused-watched-once ()
  "The first session buffer starts the timer, and the others leave it."
  (opencode-test-with-unused 0
    (let ((timer opencode--unused-timer))
      (should (timerp timer))
      (opencode-test-open (opencode-test-scenario "shell"))
      (should (eq opencode--unused-timer timer)))))

(provide 'opencode-unused-test)
;;; opencode-unused-test.el ends here
