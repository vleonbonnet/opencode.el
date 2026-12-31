;;; opencode-busy-test.el --- Tests of deadlines and slices while Emacs is busy  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Emacs runs the timers due before it reads its processes and sockets.
;; An answer that came while it was busy counts, whatever deadline
;; passed meanwhile, and a long work in slices lets it read.

;;; Code:

(require 'opencode-test-server)

(defun opencode-test-stay-busy (seconds)
  "Work for SECONDS without reading anything."
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end))))

(defmacro opencode-test-with-output (heard &rest body)
  "Run BODY with a process that writes at once, whose filter sets the variable HEARD."
  (declare (indent 1) (debug t))
  `(let ((writer (make-process :name "opencode-test" :command '("printf" "x") :noquery t
                               :connection-type 'pipe :sentinel #'ignore
                               :filter (lambda (_ _) (setq ,heard t)))))
     (unwind-protect (progn (opencode-test-stay-busy 0.3) ,@body)
       (delete-process writer))))

(ert-deftest opencode-test-slices-let-emacs-read ()
  "What a process wrote is read before the next slice of a long work, which gets its arguments."
  (let ((heard nil)
        (slices nil))
    (opencode-test-with-output heard
      (let ((timer (opencode-run-slice (lambda (&rest arguments) (push (cons heard arguments) slices)) 1 2)))
        (should-not heard)
        ;; As the event loop runs it, before it reads anything.
        (timer-event-handler timer)
        (should (equal slices '((t 1 2))))))))

(ert-deftest opencode-test-deadline-while-busy ()
  "An answer that came in time cancels a deadline that passed before Emacs read it."
  (let ((answered nil)
        (failed nil)
        (timer nil))
    (setq timer (opencode-run-at-deadline 0.2 (lambda (text) (push text failed)) "late"))
    (opencode-test-with-output answered
      (opencode-test-wait-for (lambda () answered) 5)
      (should-not failed)
      (cancel-timer timer)
      (accept-process-output nil 0.6)
      (should-not failed))))

(ert-deftest opencode-test-deadline-without-answer ()
  "Without an answer, a deadline comes once, after its time and that of reading an answer."
  (let ((start (float-time))
        (failed nil))
    (opencode-run-at-deadline 0.2 (lambda () (push (- (float-time) start) failed)))
    (opencode-test-wait-for (lambda () failed) 5)
    (should (>= (car failed) 0.4))
    (accept-process-output nil 0.5)
    (should (length= failed 1))))

(ert-deftest opencode-test-connection-opened-while-busy ()
  "A request whose connection opened while Emacs was busy is sent, not failed."
  (opencode-test-with-service
    (let ((result nil))
      (opencode-transport-request 'get (format "http://127.0.0.1:%d/api/agent" (opencode-test-service-port opencode-test-service))
                                  :connect-timeout 0.2
                                  :then (lambda (_) (setq result 'answered))
                                  :else (lambda (failure)
                                          (setq result (if (opencode-transport-failure-status failure)
                                                           'answered
                                                         (opencode-transport-failure-message failure)))))
      (opencode-test-stay-busy 0.5)
      (opencode-test-wait-for (lambda () result) 5)
      (should (eq result 'answered)))))

(provide 'opencode-busy-test)
;;; opencode-busy-test.el ends here
