;;; opencode-desktop-test.el --- Tests of desktop saving and restoring  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'opencode-test-server)
(require 'desktop)

(defvar opencode-test-service-callbacks nil
  "(CALLBACK . ERRBACK) pairs waiting for the service, newest first.")

(defmacro opencode-test-with-desktop-queue (&rest body)
  "Run BODY with a restore queue of its own, emptied afterwards.
BODY may push the placeholders it makes on `placeholders', which are
killed afterwards."
  (declare (indent 0) (debug t))
  `(let ((opencode--desktop-queue nil)
         (opencode--desktop-restoring nil)
         (opencode--desktop-next-timer nil)
         (placeholders nil))
     (unwind-protect (progn ,@body)
       (dolist (buffer placeholders)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer (opencode--desktop-stop))
           (kill-buffer buffer)))
       (when (timerp opencode--desktop-next-timer)
         (cancel-timer opencode--desktop-next-timer)))))

(defmacro opencode-test-with-desktop (&rest body)
  "Run BODY with the recorded sessions served and the service held until answered."
  (declare (indent 0) (debug t))
  `(opencode-test-with-server
     (let ((opencode-test-service-callbacks nil))
       (cl-letf (((symbol-function 'opencode-service-ensure)
                  (lambda (callback &optional errback)
                    (push (cons callback errback) opencode-test-service-callbacks))))
         (opencode-test-with-desktop-queue ,@body)))))

(defun opencode-test-service-ready ()
  "Answer every waiting service request as ready."
  (let ((waiting (reverse opencode-test-service-callbacks)))
    (setq opencode-test-service-callbacks nil)
    (dolist (pair waiting) (funcall (car pair) '(:url "http://test")))))

(defun opencode-test-desktop-entry (id &optional point)
  "Return a desktop entry of recorded session ID at POINT."
  (list :version 1 :session-id id :directory opencode-test-workspace :point (or point 1)))

(ert-deftest opencode-test-desktop-entry-of-session ()
  "A session buffer saves its ID, directory and point."
  (opencode-test-with-desktop
    (let ((id (opencode-test-scenario "text")))
      (with-current-buffer (opencode-test-open id)
        (goto-char 5)
        (should (desktop-save-buffer-p nil (buffer-name) major-mode))
        (should (equal (funcall desktop-save-buffer nil)
                       (list :version 1 :session-id id :directory default-directory :point 5)))))))

(ert-deftest opencode-test-desktop-restore-in-place ()
  "Restoring returns a placeholder at once and fills that buffer with the session."
  (opencode-test-with-desktop
    (let* ((id (opencode-test-scenario "text"))
           (entry (opencode-test-desktop-entry id 20))
           (buffer (opencode-desktop-restore nil "*OpenCode: text*" entry)))
      (push buffer placeholders)
      (with-current-buffer buffer
        (should (derived-mode-p 'opencode-desktop-pending-mode))
        (should (equal (funcall desktop-save-buffer nil) entry))
        (should (string-match-p "Waiting for the OpenCode service" (buffer-string))))
      ;; Restoring the same entry again finds the placeholder.
      (should (eq (opencode-desktop-restore nil "other" entry) buffer))
      (opencode-test-service-ready)
      (with-current-buffer buffer
        (should (derived-mode-p 'opencode-session-mode))
        (should (eq (gethash id opencode-session-buffers) buffer))
        (should (equal (buffer-name) "*OpenCode: text*"))
        (should (string-match-p "hello fixture" (buffer-string)))
        (should-not buffer-read-only)
        (should (= (point) 20))
        (should-not opencode--desktop-data)
        (should-not opencode--desktop-attempt)
        (should (equal (plist-get (funcall desktop-save-buffer nil) :session-id) id)))
      (should (eq (opencode-desktop-restore nil "again" entry) buffer)))))

(ert-deftest opencode-test-desktop-deleted-session ()
  "A deleted session leaves a placeholder that is still saved and can retry."
  (opencode-test-with-desktop
    (let* ((entry (opencode-test-desktop-entry (opencode-test-scenario "delete")))
           (buffer (opencode-desktop-restore nil "*deleted*" entry)))
      (push buffer placeholders)
      (opencode-test-service-ready)
      (with-current-buffer buffer
        (should (derived-mode-p 'opencode-desktop-pending-mode))
        (should (string-match-p "no longer exists" (buffer-string)))
        (should (equal (funcall desktop-save-buffer nil) entry))
        (should-not opencode--desktop-attempt)
        (opencode-desktop-retry)
        (should opencode--desktop-attempt)
        (should (= (length opencode-test-service-callbacks) 1))))))

(ert-deftest opencode-test-desktop-service-unavailable ()
  "A service that cannot start is reported in the placeholder."
  (opencode-test-with-desktop
    (let ((buffer (opencode-desktop-restore nil "*offline*"
                                            (opencode-test-desktop-entry (opencode-test-scenario "text")))))
      (push buffer placeholders)
      (funcall (cdr (pop opencode-test-service-callbacks)) "OpenCode did not start")
      (with-current-buffer buffer
        (should (derived-mode-p 'opencode-desktop-pending-mode))
        (should (string-match-p "OpenCode did not start" (buffer-string)))))))

(ert-deftest opencode-test-desktop-deadline-after-service ()
  "Waiting for the service, as while it imports the earlier sessions, uses none of the restore deadline."
  (opencode-test-with-desktop
    (let* ((opencode-desktop-restore-timeout 0.2)
           (buffer (opencode-desktop-restore nil "*slow service*"
                                             (opencode-test-desktop-entry (opencode-test-scenario "text")))))
      (push buffer placeholders)
      (accept-process-output nil 0.5)
      (with-current-buffer buffer
        (should-not (string-match-p "Timed out" (buffer-string)))
        (should opencode--desktop-attempt)
        (should-not opencode--desktop-timer))
      (opencode-test-service-ready)
      (with-current-buffer buffer
        (should (derived-mode-p 'opencode-session-mode))
        (should-not opencode--desktop-timer)))))

(ert-deftest opencode-test-desktop-late-answers-ignored ()
  "Answers to an abandoned attempt do nothing."
  (opencode-test-with-desktop
    (let ((buffer (opencode-desktop-restore nil "*late*"
                                            (opencode-test-desktop-entry (opencode-test-scenario "text")))))
      (push buffer placeholders)
      (let ((old (pop opencode-test-service-callbacks)))
        (with-current-buffer buffer (opencode-desktop-retry))
        (setq opencode-test-requests nil)
        (funcall (car old) '(:url "http://test"))
        (should-not opencode-test-requests)
        (funcall (cdr old) "stale failure")
        (with-current-buffer buffer
          (should-not (string-match-p "stale failure" (buffer-string)))
          (should opencode--desktop-attempt))))))

(ert-deftest opencode-test-desktop-history-failure ()
  "A failed transcript load turns the buffer back into a placeholder."
  (opencode-test-with-desktop
    (let* ((id (opencode-test-scenario "text"))
           (opencode-test-routes (cons (list 'get "/message\\'" (lambda (_) '(:error 500 "Database busy")))
                                       opencode-test-routes))
           (buffer (opencode-desktop-restore nil "*history*" (opencode-test-desktop-entry id))))
      (push buffer placeholders)
      (opencode-test-service-ready)
      (with-current-buffer buffer
        (should (derived-mode-p 'opencode-desktop-pending-mode))
        (should-not (get-buffer-process buffer))
        (should-not (gethash id opencode-session-buffers))
        (should (string-match-p "Database busy" (buffer-string)))
        (should (equal (plist-get (funcall desktop-save-buffer nil) :session-id) id))))))

(defun opencode-test-wait-restored ()
  "Wait until this buffer's restore ends."
  (let ((end (+ (float-time) 10)))
    (while (and opencode--desktop-attempt (< (float-time) end))
      (accept-process-output nil 0.05))))

(ert-deftest opencode-test-desktop-failure-stops-replay ()
  "A restore that fails while its transcript is written writes no more of it."
  (opencode-test-with-desktop
    (let* ((opencode-replay-slice 1e-9)
           (rendered 0)
           (replay (symbol-function 'opencode-replay-message))
           (messages nil)
           (buffer (opencode-desktop-restore nil "*stopped*"
                                             (opencode-test-desktop-entry (opencode-test-scenario "text")))))
      (push buffer placeholders)
      (cl-letf (((symbol-function 'opencode-replay-message)
                 (lambda (message) (cl-incf rendered) (funcall replay message)))
                ((symbol-function 'message)
                 (lambda (format &rest arguments) (push (apply #'format-message format arguments) messages))))
        (opencode-test-service-ready)
        (with-current-buffer buffer
          (should (derived-mode-p 'opencode-session-mode))
          (should (= rendered 1))
          (opencode--desktop-fail "Gave up")
          (let ((text (buffer-string)))
            (accept-process-output nil 0.3)
            (should (equal (buffer-string) text)))
          (should (derived-mode-p 'opencode-desktop-pending-mode)))
        (should (= rendered 1))
        (should-not (seq-filter (lambda (text) (string-search "cannot render" text)) messages))
        ;; Tried again, it is written whole.
        (with-current-buffer buffer
          (opencode-desktop-retry t)
          (opencode-test-service-ready)
          (opencode-test-wait-restored)
          (should (derived-mode-p 'opencode-session-mode))
          (should-not opencode--desktop-data))
        (should (> rendered 2))))))

(ert-deftest opencode-test-desktop-writing-is-no-stall ()
  "A transcript that takes longer to write than the deadline is still restored."
  (opencode-test-with-desktop
    (let* ((opencode-replay-slice 1e-9)
           (opencode-desktop-restore-timeout 0.1)
           (replay (symbol-function 'opencode-replay-message))
           (start nil)
           (buffer (opencode-desktop-restore nil "*slow to write*"
                                             (opencode-test-desktop-entry (opencode-test-scenario "text")))))
      (push buffer placeholders)
      (cl-letf (((symbol-function 'opencode-replay-message)
                 (lambda (message)
                   (let ((end (+ (float-time) 0.3))) (while (< (float-time) end)))
                   (funcall replay message))))
        (setq start (float-time))
        (opencode-test-service-ready)
        (with-current-buffer buffer
          (opencode-test-wait-restored)
          (should (> (- (float-time) start) 0.3))
          (should (derived-mode-p 'opencode-session-mode))
          (should-not opencode--desktop-data))))))

(ert-deftest opencode-test-desktop-superseded ()
  "A placeholder whose session was opened meanwhile gives way to that buffer."
  (opencode-test-with-desktop
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-desktop-restore nil "*superseded*" (opencode-test-desktop-entry id)))
           (open (opencode-test-open id)))
      (opencode-test-service-ready)
      (should-not (buffer-live-p buffer))
      (should (eq (gethash id opencode-session-buffers) open)))))

(ert-deftest opencode-test-desktop-restore-in-remote-buffer ()
  "Restoring finds the local session's buffer, a remote service's buffer current.
The desktop restores the local service's sessions only, whatever buffer
it restores from."
  (opencode-test-with-desktop
    (let* ((id (opencode-test-scenario "text"))
           (open (opencode-test-open id))
           (remote (opencode-svc--make :name "elsewhere" :remote t)))
      (unwind-protect
          (with-temp-buffer
            (setq opencode--buffer-service remote)
            (should (eq (opencode-desktop-restore nil "*restored*" (opencode-test-desktop-entry id)) open))
            (should-not (get-buffer "*restored*"))
            (should-not opencode-test-service-callbacks))
        (opencode--service-reset remote)))))

(ert-deftest opencode-test-desktop-restored-windows-follow ()
  "Windows that showed a placeholder show the end of the restored session, its margins, and follow it."
  (opencode-test-with-desktop
    (let ((id (opencode-test-scenario "text"))
          (other (get-buffer-create "*desktop elsewhere*")))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (set-window-buffer (selected-window) other)
            (let ((buffer (opencode-desktop-restore nil "*OpenCode: restored*" (opencode-test-desktop-entry id 3)))
                  (window (split-window nil nil 'below)))
              (push buffer placeholders)
              (set-window-buffer window buffer)
              (opencode-test-service-ready)
              (with-current-buffer buffer
                (should (derived-mode-p 'opencode-session-mode))
                (should (= (window-point window) (point-max)))
                (should (eql (car (window-margins window)) left-margin-width))
                (opencode-test-turn id "started")
                (opencode-test-answer id "msg_restored" "Written after the restore.")
                (opencode-test-turn id "succeeded")
                (should (= (window-point window) (point-max))))))
        (kill-buffer other)))))

(ert-deftest opencode-test-desktop-point-following-output ()
  "A point saved at the end of the transcript returns to its end, wherever the session moved it."
  (opencode-test-with-desktop
    (let ((id (opencode-test-scenario "shell")))
      (with-current-buffer (opencode-test-open id)
        (goto-char (point-max))
        (should (plist-get (funcall desktop-save-buffer nil) :follow))
        (goto-char (point-min))
        (should-not (plist-member (funcall desktop-save-buffer nil) :follow))
        (kill-buffer))
      (let ((buffer (opencode-desktop-restore nil "*OpenCode: grown*"
                                              (append (opencode-test-desktop-entry id 10) '(:follow t)))))
        (push buffer placeholders)
        (opencode-test-service-ready)
        (with-current-buffer buffer
          (should (> (point-max) 10))
          (should (= (point) (point-max))))))))

(ert-deftest opencode-test-desktop-entry-validated ()
  "Malformed entries are rejected before any buffer is made."
  (dolist (entry (list '(:version 2 :session-id "ses_a" :directory "/tmp/")
                       '(:version 1 :session-id "bad id" :directory "/tmp/")
                       '(:version 1 :session-id "ses_a" :directory "/ssh:host:/tmp/")))
    (should-error (opencode-desktop-restore nil "x" entry))))

(ert-deftest opencode-test-desktop-handlers ()
  "Desktop restores session buffers and placeholders through the package."
  (dolist (mode '(opencode-session-mode opencode-desktop-pending-mode))
    (should (eq (alist-get mode desktop-buffer-mode-handlers) #'opencode-desktop-restore))))

(ert-deftest opencode-test-desktop-file-round-trip ()
  "An entry read back from a desktop file restores through `desktop-create-buffer'."
  (opencode-test-with-desktop
    (let* ((id (opencode-test-scenario "text"))
           (entry (read (prin1-to-string (opencode-test-desktop-entry id 3))))
           (buffer (cl-progv '(desktop-buffer-ok-count desktop-buffer-fail-count desktop-first-buffer)
                       '(0 0 nil)
                     (desktop-create-buffer 208 nil "*from desktop*" 'opencode-session-mode nil
                                            3 '(nil nil) nil entry))))
      (push buffer placeholders)
      (should (eq (buffer-local-value 'major-mode buffer) 'opencode-desktop-pending-mode))
      (opencode-test-service-ready)
      (should (eq (buffer-local-value 'major-mode buffer) 'opencode-session-mode)))))

;;;; Many restores, over sockets

;; The desktop restores every saved session buffer at once, and Emacs
;; fills them on its one thread.  These tests stand for that with the
;; fake service of `opencode-test-server.el' answering one session's
;; info at a time, each answer DELAY seconds after the previous one, so
;; that restores begun together wait for each other.

(defconst opencode-test-desktop-delay 0.2
  "Seconds the fake service takes to answer each session's info.")

(defvar opencode-test-desktop-stalling nil
  "Non-nil while the stalled session's info is never answered.
Once the test ends, the request sent again when its connection closes
is answered, so that nothing is left in flight for the next test.")

(defun opencode-test-desktop-ids (count)
  "Return COUNT session IDs of the restore tests."
  (mapcar (lambda (n) (format "ses_queue%d" n)) (number-sequence 1 count)))

(defun opencode-test-desktop-info (id)
  "Return the info of session ID of the restore tests."
  `((id . ,id) (title . ,id) (agent . "build")
    (time (created . 1792531215759) (updated . 1792531215759))
    (location (directory . ,(directory-file-name opencode-test-workspace)))))

(defun opencode-test-desktop-routes (ids &optional stalled)
  "Return routes serving sessions IDS, their infos one at a time.
Each info is answered `opencode-test-desktop-delay' seconds after the
previous one; that of STALLED, an ID, never while
`opencode-test-desktop-stalling'."
  (let ((free-at (list 0.0)))
    (append
     (mapcan
      (lambda (id)
        (list (cons (concat "/api/session/" id)
                    (lambda (request)
                      (unless (and (equal id stalled) opencode-test-desktop-stalling)
                        (let ((at (+ (max (float-time) (car free-at)) opencode-test-desktop-delay)))
                          (setcar free-at at)
                          (run-at-time (- at (float-time)) nil
                                       #'opencode-test--respond (plist-get request :connection) 200
                                       (json-serialize `((data . ,(opencode-test-desktop-info id)))))))
                      '(hang)))
              (cons (concat "/api/session/" id "/message")
                    (lambda (_) '(200 . ((data . [])))))
              (cons (concat "/api/session/" id "/permission")
                    (lambda (_) '(200 . ((data . [])))))
              (cons (concat "/api/session/" id "/form")
                    (lambda (_) '(200 . ((data . [])))))))
      ids)
     ;; The registry holds them all, so that it fetches none of them.
     (list (cons "/api/session"
                 (lambda (_) `(200 . ((data . ,(vconcat (mapcar #'opencode-test-desktop-info ids)))))))
           (cons "/api/session/active" (lambda (_) '(200 . ((data . nil))))))
     (mapcar (lambda (path) (cons path (lambda (_) '(200 . ((data . []))))))
             (list "/api/agent" "/api/model" "/api/provider" "/api/command")))))

(defmacro opencode-test-with-desktop-service (routes &rest body)
  "Run BODY with the fake service serving ROUTES and a restore queue of its own."
  (declare (indent 1) (debug t))
  `(let ((opencode-test-desktop-stalling t))
     (opencode-test-with-service
       (setf (opencode-test-service-routes opencode-test-service) ,routes)
       (opencode-test-with-fresh-catalogs
         (let ((opencode-session-buffers (make-hash-table :test #'equal))
               (opencode-notify-os-function #'ignore))
           (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) (ert-fail "Unexpected display"))))
             (unwind-protect (opencode-test-with-desktop-queue ,@body)
               (setq opencode-test-desktop-stalling nil))))))))

(defun opencode-test-desktop-restore-all (ids)
  "Restore the buffers of sessions IDS as the desktop does; return them."
  (mapcar (lambda (id) (opencode-desktop-restore nil (concat "*OpenCode: " id "*")
                                                 (opencode-test-desktop-entry id)))
          ids))

(defun opencode-test-desktop-restored-p (buffer)
  "Return non-nil when BUFFER was restored as its session's buffer."
  (and (buffer-live-p buffer)
       (eq (buffer-local-value 'major-mode buffer) 'opencode-session-mode)
       (not (buffer-local-value 'opencode--desktop-data buffer))))

(defun opencode-test-desktop-timed-out-p (buffer)
  "Return non-nil when BUFFER is a placeholder that timed out."
  (and (buffer-live-p buffer)
       (eq (buffer-local-value 'major-mode buffer) 'opencode-desktop-pending-mode)
       (with-current-buffer buffer
         (string-match-p "Timed out restoring the session" (buffer-string)))))

(defun opencode-test-desktop-settled-p (buffers)
  "Return non-nil once none of BUFFERS is waiting or restoring."
  (seq-every-p (lambda (buffer)
                 (not (and (buffer-live-p buffer) (buffer-local-value 'opencode--desktop-attempt buffer))))
               buffers))

(defun opencode-test-desktop-info-order (ids)
  "Return the IDS whose info the fake service was asked, in the order first asked."
  (seq-uniq
   (seq-keep (lambda (request)
               (let ((path (car (split-string (plist-get request :path) "?"))))
                 (seq-find (lambda (id) (equal path (concat "/api/session/" id))) ids)))
             (reverse (opencode-test-service-requests opencode-test-service)))))

(ert-deftest opencode-test-desktop-many-restores-wait-their-turn ()
  "Buffers waiting for earlier ones to restore do not time out.
Eight restores of 0.2 s each take 1.6 s, past a deadline of 0.7 s
that each of them alone meets."
  (opencode-test-with-desktop-service (opencode-test-desktop-routes (opencode-test-desktop-ids 8))
    (let* ((opencode-desktop-restore-timeout 0.7)
           (buffers (opencode-test-desktop-restore-all (opencode-test-desktop-ids 8))))
      (setq placeholders buffers)
      (opencode-test-wait-for (lambda () (opencode-test-desktop-settled-p buffers)) 20)
      (should-not (seq-filter #'opencode-test-desktop-timed-out-p buffers))
      (should (seq-every-p #'opencode-test-desktop-restored-p buffers))
      ;; One at a time, in the desktop's order.
      (should (equal (opencode-test-desktop-info-order (opencode-test-desktop-ids 8))
                     (opencode-test-desktop-ids 8)))
      (should-not opencode--desktop-queue)
      (should-not opencode--desktop-restoring))))

(ert-deftest opencode-test-desktop-stalled-restore-times-out ()
  "A restore that stalls times out, and the buffers after it then restore."
  (let ((ids (opencode-test-desktop-ids 5)))
    (opencode-test-with-desktop-service (opencode-test-desktop-routes ids (nth 1 ids))
      (let* ((opencode-desktop-restore-timeout 0.7)
             (buffers (opencode-test-desktop-restore-all ids)))
        (setq placeholders buffers)
        (opencode-test-wait-for (lambda () (opencode-test-desktop-settled-p buffers)) 20)
        (should (opencode-test-desktop-timed-out-p (nth 1 buffers)))
        (dolist (buffer (cons (car buffers) (nthcdr 2 buffers)))
          (should (opencode-test-desktop-restored-p buffer)))))))

(ert-deftest opencode-test-desktop-manual-retry-beside-queue ()
  "Retrying a queued placeholder by hand restores it at once, beside the queue.
It then leaves the queue: the queue's turn never restores it again."
  (let ((ids (opencode-test-desktop-ids 3)))
    (opencode-test-with-desktop-service (opencode-test-desktop-routes ids (car ids))
      (let* ((opencode-desktop-restore-timeout 1.5)
             (buffers (opencode-test-desktop-restore-all ids))
             (start (float-time)))
        (setq placeholders buffers)
        (opencode-test-wait-for (lambda () (opencode-test-requests-on (concat "/api/session/" (car ids)))))
        (with-current-buffer (nth 2 buffers)
          (should (string-match-p "before it to restore" (buffer-string)))
          (call-interactively #'opencode-desktop-retry))
        (should-not (memq (nth 2 buffers) opencode--desktop-queue))
        (opencode-test-wait-for (lambda () (opencode-test-desktop-restored-p (nth 2 buffers))))
        ;; Well before the stalled restore ahead of it times out.
        (should (< (- (float-time) start) 1))
        (should (memq (nth 1 buffers) opencode--desktop-queue))
        (should (eq opencode--desktop-restoring (car buffers)))
        (opencode-test-wait-for (lambda () (opencode-test-desktop-settled-p buffers)) 20)
        (should (opencode-test-desktop-timed-out-p (car buffers)))
        (should (opencode-test-desktop-restored-p (nth 1 buffers)))
        (should (length= (opencode-test-requests-on (concat "/api/session/" (nth 2 ids))) 1))
        ;; Retrying the one that timed out restores it too.
        (setf (opencode-test-service-routes opencode-test-service) (opencode-test-desktop-routes ids))
        (with-current-buffer (car buffers) (call-interactively #'opencode-desktop-retry))
        (opencode-test-wait-for (lambda () (opencode-test-desktop-restored-p (car buffers))))))))

(ert-deftest opencode-test-desktop-killed-placeholders-leave-queue ()
  "Killing placeholders, the restoring one or queued ones, does not stall the others.
The one restoring stalls, and the others restore within their deadline."
  (let ((ids (opencode-test-desktop-ids 6)))
    (opencode-test-with-desktop-service (opencode-test-desktop-routes ids (car ids))
      (let* ((opencode-desktop-restore-timeout 0.7)
             (buffers (opencode-test-desktop-restore-all ids)))
        (setq placeholders buffers)
        (opencode-test-wait-for (lambda () (opencode-test-requests-on (concat "/api/session/" (car ids)))))
        (kill-buffer (nth 2 buffers))
        (kill-buffer (car buffers))
        (should-not (memq (nth 2 buffers) opencode--desktop-queue))
        (opencode-test-wait-for (lambda () (opencode-test-desktop-settled-p buffers)) 20)
        (dolist (buffer (list (nth 1 buffers) (nth 3 buffers) (nth 4 buffers) (nth 5 buffers)))
          (should (opencode-test-desktop-restored-p buffer)))
        (should-not (opencode-test-requests-on (concat "/api/session/" (nth 2 ids))))
        (should-not opencode--desktop-queue)))))

(ert-deftest opencode-test-desktop-shown-placeholder-first ()
  "A placeholder shown in a window restores before those queued ahead of it."
  (let ((ids (opencode-test-desktop-ids 4)))
    (opencode-test-with-desktop-service (opencode-test-desktop-routes ids)
      (save-window-excursion
        (let ((buffers (opencode-test-desktop-restore-all ids)))
          (setq placeholders buffers)
          (set-window-buffer (selected-window) (nth 3 buffers))
          (opencode-test-wait-for (lambda () (opencode-test-desktop-settled-p buffers)) 20)
          (should (seq-every-p #'opencode-test-desktop-restored-p buffers))
          (should (equal (opencode-test-desktop-info-order ids)
                         (list (nth 0 ids) (nth 3 ids) (nth 1 ids) (nth 2 ids)))))))))

(provide 'opencode-desktop-test)
;;; opencode-desktop-test.el ends here
