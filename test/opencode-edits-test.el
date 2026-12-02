;;; opencode-edits-test.el --- Tests of edit processing  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'opencode-test-helpers)

(defvar opencode-test-edits nil
  "Calls of the recording edit hook, newest first.")

(defun opencode-test-record-edit (file ranges)
  "Record an edit of FILE with RANGES."
  (push (cons (file-name-nondirectory file) ranges) opencode-test-edits))

(defun opencode-test-indent-edited (text ranges)
  "Return TEXT after indenting it as an edited .el file with RANGES."
  (let ((file (make-temp-file "opencode-indent" nil ".el" text)))
    (unwind-protect
        (progn
          (opencode-indent-edited-file file ranges)
          (with-temp-buffer
            (insert-file-contents file)
            (buffer-string)))
      (delete-file file))))

(ert-deftest opencode-test-indent-edited-forms ()
  "Only the top-level forms the ranges overlap are reindented."
  (let ((text "(when a\n(b))\n(when c\n(d)\n(e))\n"))
    (should (equal (opencode-test-indent-edited text '((4 . 4)))
                   "(when a\n(b))\n(when c\n  (d)\n  (e))\n"))
    (should (equal (opencode-test-indent-edited text '((2)))
                   "(when a\n  (b))\n(when c\n(d)\n(e))\n"))
    (should (equal (opencode-test-indent-edited text nil)
                   "(when a\n  (b))\n(when c\n  (d)\n  (e))\n"))))

(ert-deftest opencode-test-indent-leaves-org-to-its-indenter ()
  "Org files are only reindented by `opencode-org-indent-function'."
  (let ((file (make-temp-file "opencode-indent" nil ".org"
                              "#+begin_src elisp\n(when a\n(b))\n#+end_src\n"))
        (seen nil))
    (unwind-protect
        (progn
          (opencode-indent-edited-file file '((2 . 3)))
          (with-temp-buffer
            (insert-file-contents file)
            (should (string-match-p "^(b))" (buffer-string))))
          (let ((opencode-org-indent-function (lambda (regions) (setq seen regions))))
            (opencode-indent-edited-file file '((2 . 3))))
          (should (= (length seen) 1)))
      (delete-file file))))

(ert-deftest opencode-test-tool-edited-files ()
  "Edited files and line ranges come from the tool's diffs, writes from its input."
  (let ((patch (concat "Index: C:\\w\\notes.txt\n===\n--- C:\\w\\notes.txt\n+++ C:\\w\\notes.txt\n"
                       "@@ -1,3 +1,4 @@\n alpha\n beta\n-gamma\n+gamma\n+bye\n")))
    (should (equal (opencode-tool-edited-files
                    "patch" nil `((files ((file . "notes.txt") (patch . ,patch) (status . "modified"))
                                         ((file . "gone.txt") (patch . "") (status . "deleted")))))
                   '(("notes.txt" (3 . 4)))))
    (should (equal (opencode-tool-edited-files "write" '((path . "new.txt") (content . "x")) nil)
                   '(("new.txt"))))
    (should-not (opencode-tool-edited-files "read" '((path . "notes.txt")) nil))))

(ert-deftest opencode-test-shell-changes-checked-not-formatted ()
  "The files a live shell call reports changing wait for the turn's checks, unformatted."
  (opencode-test-with-server
   (let* ((file (make-temp-file "opencode-shell" nil ".txt" "two\n"))
          (opencode-test-edits nil)
          (opencode-file-edited-functions (list #'opencode-test-record-edit)))
     (unwind-protect
         (with-current-buffer (opencode-test-open-empty (opencode-test-scenario "shell"))
           (let ((opencode-session-status 'busy))
             (opencode-tool-start "call_sed" "shell" '((command . "sed -i s/one/two/ x.txt")) "running")
             (opencode-tool-update "call_sed" :status "completed"
                                   :metadata `((status . "completed")
                                               (files ((file . ,file) (status . "modified")
                                                       (patch . "@@ -1 +1 @@\n-one\n+two\n"))
                                                      ((file . "gone.txt") (status . "deleted") (patch . "")))))
             (should (equal opencode--files-edited-this-turn (list file)))
             (should-not opencode-test-edits)))
       (delete-file file)))))

(ert-deftest opencode-test-edited-file-recorded-once ()
  "A file two tool calls spell differently is recorded, and so checked, once."
  (opencode-test-with-server
   (let* ((file (make-temp-file "opencode-twice" nil ".txt" "two\n"))
          (other (concat (file-name-directory file) "./" (file-name-nondirectory file)))
          (opencode-file-edited-functions nil))
     (unwind-protect
         (with-current-buffer (opencode-test-open-empty (opencode-test-scenario "shell"))
           (let ((opencode-session-status 'busy))
             (dolist (call `(("call_a" . ,file) ("call_b" . ,other)))
               (opencode-tool-start (car call) "shell" '((command . "sed -i s/one/two/ x.txt")) "running")
               (opencode-tool-update (car call) :status "completed"
                                     :metadata `((status . "completed")
                                                 (files ((file . ,(cdr call)) (status . "modified")
                                                         (patch . "@@ -1 +1 @@\n-one\n+two\n"))))))
             (should (equal opencode--files-edited-this-turn (list (expand-file-name file))))))
       (delete-file file)))))

(ert-deftest opencode-test-live-edits-run-hooks ()
  "A live turn's edits run the per-file hooks, then the finished hooks report back."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "edit-tools"))
           (buffer (opencode-test-open-empty id))
           (opencode-test-edits nil)
           (finished nil)
           (opencode-file-edited-functions (list #'opencode-test-record-edit))
           (opencode-files-finished-editing-functions
            (list (lambda (files)
                    (setq finished (mapcar #'file-name-nondirectory files))
                    (opencode-report-diagnostic "- notes.txt:4: warning: trailing word")))))
      (opencode-test-dispatch (opencode-test-events id))
      ;; Appending to the CRLF notes.txt adds line 4 alone: the patch keeps the file's line ends.
      (should (equal (reverse opencode-test-edits)
                     '(("hello.txt" (1 . 1)) ("hello.txt" (1 . 1)) ("notes.txt" (4 . 4)))))
      (should (equal finished '("hello.txt" "notes.txt")))
      (with-current-buffer buffer
        (should-not opencode--files-edited-this-turn))
      (let ((request (seq-find (lambda (request) (string-suffix-p "/synthetic" (plist-get request :path)))
                               opencode-test-requests)))
        (should request)
        (should (eq (alist-get 'resume (plist-get request :body)) t))
        (should (string-match-p "trailing word" (alist-get 'text (plist-get request :body))))))))

(ert-deftest opencode-test-replayed-edits-run-nothing ()
  "Opening a session never processes the files its history edited."
  (opencode-test-with-server
    (let ((opencode-test-edits nil)
          (opencode-file-edited-functions (list #'opencode-test-record-edit)))
      (with-current-buffer (opencode-test-open (opencode-test-scenario "edit-tools"))
        (should-not opencode-test-edits)
        (should-not opencode--files-edited-this-turn)))))

(ert-deftest opencode-test-finished-editing-queue ()
  "Runs wait for an asynchronous function; an interrupted turn keeps its files."
  (opencode-test-with-server
    (let* ((first (opencode-test-open (opencode-test-scenario "text")))
           (second (opencode-test-open (opencode-test-scenario "shell")))
           (calls nil)
           (opencode--finished-editing-current nil)
           (opencode--finished-editing-queue nil)
           (opencode-files-finished-editing-functions
            (list (lambda (files) (push (cons (current-buffer) files) calls) :opencode-async))))
      (with-current-buffer first
        (setq opencode--files-edited-this-turn '("/a"))
        (opencode--edits-turn-ended 'interrupted)
        (should (equal opencode--files-edited-this-turn '("/a")))
        (should-not calls)
        (opencode--edits-turn-ended 'succeeded))
      (with-current-buffer second
        (setq opencode--files-edited-this-turn '("/b"))
        (opencode--edits-turn-ended 'failed))
      ;; The second run waits for the first one's asynchronous function.
      (should (equal calls (list (cons first '("/a")))))
      (opencode-hook-finished)
      (should (equal (car calls) (cons second '("/b"))))
      (opencode-hook-finished)
      (should-not opencode--finished-editing-current))))

(ert-deftest opencode-test-finished-editing-for-buffer-service ()
  "Finished-editing functions run for their buffer's service, whatever resumes them.
An asynchronous function ends from what it waited for, such as a
process sentinel, which may run during a wait of another service's: the
next function still runs for the service of the turn's buffer."
  (let* ((remote (opencode-svc--make :name "elsewhere" :remote t :files t))
         (buffer (generate-new-buffer " *opencode-test-session*"))
         (services nil)
         (opencode--finished-editing-current nil)
         (opencode--finished-editing-queue nil)
         (opencode-files-finished-editing-functions
          (list (lambda (_) (push (opencode-current-service) services) :opencode-async)
                (lambda (_) (push (opencode-current-service) services)))))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq opencode--buffer-service remote
                  opencode--files-edited-this-turn '("/a"))
            (opencode--edits-turn-ended 'succeeded))
          (should (equal services (list remote)))
          (opencode-with-service nil
            (opencode-hook-finished))
          (should (equal services (list remote remote)))
          (should-not opencode--finished-editing-current))
      (kill-buffer buffer)
      (opencode--service-reset remote))))

(ert-deftest opencode-test-visit-edited-file ()
  "Stale buffers are reread without asking; buffers with unsaved edits are skipped."
  (let ((file (make-temp-file "opencode-visit" nil ".txt" "one\n")))
    (unwind-protect
        (let ((buffer (find-file-noselect file)))
          (unwind-protect
              (progn
                (with-temp-file file (insert "two\n"))
                (with-current-buffer buffer (set-visited-file-modtime '(0 0)))
                (should (eq (opencode-visit-edited-file file) buffer))
                (with-current-buffer buffer
                  (should (equal (buffer-string) "two\n"))
                  (insert "mine")
                  (should-not (opencode-visit-edited-file file))))
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (kill-buffer buffer))
          ;; A buffer opened for processing is killed afterwards.
          (let ((owned (opencode-visit-edited-file file)))
            (should (buffer-local-value 'opencode--edit-owned-buffer owned))
            (opencode-release-edited-file owned)
            (should-not (buffer-live-p owned))))
      (delete-file file))))

(ert-deftest opencode-test-save-refuses-changed-file ()
  "A file changed on disk again is reread, never overwritten."
  (let ((file (make-temp-file "opencode-save" nil ".txt" "one\n")))
    (unwind-protect
        (let ((buffer (find-file-noselect file)))
          (unwind-protect
              (with-current-buffer buffer
                (insert "zero\n")
                (with-temp-file file (insert "other\n"))
                (set-file-times file (time-add nil 10))
                (should-not (let ((inhibit-message t)) (opencode-save-edited-file file)))
                (should (equal (buffer-string) "other\n")))
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (kill-buffer buffer))
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal (buffer-string) "other\n"))))
      (delete-file file))))

(ert-deftest opencode-test-flycheck-report ()
  "Errors and warnings are listed relative to the session directory."
  (let ((errors (list (list :file "/w/a.el" :line 3 :column 5 :level 'error :message "boom")
                      (list :file "/w/a.el" :line 9 :level 'info :message "fyi")
                      (list :file nil :line nil :level 'warning :message "hmm"))))
    (cl-letf (((symbol-function 'flycheck-error-level) (lambda (err) (plist-get err :level)))
              ((symbol-function 'flycheck-error-filename) (lambda (err) (plist-get err :file)))
              ((symbol-function 'flycheck-error-line) (lambda (err) (plist-get err :line)))
              ((symbol-function 'flycheck-error-column) (lambda (err) (plist-get err :column)))
              ((symbol-function 'flycheck-error-format-message-and-id)
               (lambda (err &rest _) (plist-get err :message))))
      (should (equal (opencode--flycheck-report "/w/b.el" "/w/" errors)
                     "- a.el:3:5: error: boom\n- b.el:1: warning: hmm"))
      (should-not (opencode--flycheck-report "/w/b.el" "/w/" (list (cadr errors)))))))

(ert-deftest opencode-test-session-roots ()
  "Opening and killing session buffers reports their directories."
  (opencode-test-with-server
    (let ((reports nil)
          (pending nil)
          (opencode--session-roots-timer nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat function) (push function pending) 'timer))
                ((symbol-function 'timerp) (lambda (object) (eq object 'timer))))
        (cl-flet ((run-pending ()
                    (while pending (funcall (pop pending)))))
          (let ((opencode-session-roots-functions (list (lambda (roots) (push roots reports)))))
            (let ((buffer (opencode-test-open (opencode-test-scenario "text"))))
              (run-pending)
              (should (equal (car reports) (list (opencode-normalize-directory opencode-test-workspace))))
              (kill-buffer buffer)
              (run-pending)
              (should-not (car reports)))))))))

;;;; Never asking

(defvar opencode-test-risky-applied nil
  "Set by the risky directory-local `eval' of `opencode-test-with-risky-project'.")

(defvar opencode-test-asked nil
  "Questions asked while processing files, newest first.")

(defmacro opencode-test-with-risky-project (file &rest body)
  "Run BODY with FILE bound to a Lisp file of a project with risky local variables.
Its .dir-locals.el sets a safe variable and evaluates a form, which is
risky.  Any question asked is recorded in `opencode-test-asked', as
batch Emacs never asks: confirming local variables, reading a
character, a yes or no, unless interaction is inhibited."
  (declare (indent 1) (debug t))
  `(let* ((root (file-name-as-directory (make-temp-file "opencode-risky-" t)))
          (,file (expand-file-name "edited.el" root))
          (opencode-test-risky-applied nil)
          (opencode-test-asked nil))
     (with-temp-file (expand-file-name ".dir-locals.el" root)
       (prin1 '((nil . ((fill-column . 61) (eval . (setq opencode-test-risky-applied t)))))
              (current-buffer)))
     (with-temp-file ,file
       (insert "(defun edited ()\n'x)\n"))
     (unwind-protect
         (cl-flet ((ask (kind)
                     (lambda (&rest _)
                       (if inhibit-interaction
                           (signal 'inhibited-interaction nil)
                         (push kind opencode-test-asked)
                         nil))))
           (cl-letf (((symbol-function 'hack-local-variables-confirm) (ask 'local-variables))
                     ((symbol-function 'read-char-from-minibuffer) (ask 'read-char))
                     ((symbol-function 'y-or-n-p) (ask 'y-or-n))
                     ((symbol-function 'yes-or-no-p) (ask 'yes-or-no)))
             ,@body))
       (when-let* ((buffer (find-buffer-visiting ,file)))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory root t))))

(ert-deftest opencode-test-visit-edited-file-never-asks ()
  "Visiting a file to process it applies safe local variables only and asks nothing.
A risky directory-local variable is left out without asking whether to
apply it, and a mode hook asking signals instead of waiting for an
answer."
  (opencode-test-with-risky-project file
    (let ((buffer (opencode-visit-edited-file file)))
      (should buffer)
      (with-current-buffer buffer
        (should (derived-mode-p 'emacs-lisp-mode))
        (should (= fill-column 61)))
      (opencode-release-edited-file buffer))
    (should-not opencode-test-asked)
    (should-not opencode-test-risky-applied)
    (let ((emacs-lisp-mode-hook (list (lambda () (y-or-n-p "Set this buffer up? ")))))
      (opencode-release-edited-file (opencode-visit-edited-file file)))
    (should-not opencode-test-asked)
    (should-not opencode-test-risky-applied)))

(ert-deftest opencode-test-live-edit-processing-never-asks ()
  "A live turn's edit of a file under risky local variables is processed without asking."
  (opencode-test-with-risky-project file
    (opencode-test-with-server
      (let* ((id (opencode-test-scenario "edit-tools"))
             (buffer (opencode-test-open-empty id))
             (base `((sessionID . ,id) (assistantMessageID . "msg_risky_a") (id . "call_risky"))))
        (opencode-test-turn id "started")
        (opencode-test-dispatch
         `(((type . "session.step.started") (data (sessionID . ,id) (assistantMessageID . "msg_risky_a")))
           ((type . "session.tool.input.started") (data ,@base (name . "write")))
           ((type . "session.tool.called") (data ,@base (input (path . ,file) (content . "x"))))
           ((type . "session.tool.success") (data ,@base (content ((type . "text") (text . "Wrote it.")))))))
        (with-current-buffer buffer
          (should (equal opencode--files-edited-this-turn (list file))))
        ;; Reindented by the default hooks, and saved.
        (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                       "(defun edited ()\n  'x)\n"))
        (should-not (find-buffer-visiting file))))
    (should-not opencode-test-asked)
    (should-not opencode-test-risky-applied)))

(ert-deftest opencode-test-replay-runs-no-edit-hooks ()
  "A transcript written while a turn runs processes none of the files it edited."
  (opencode-test-with-risky-project file
    (opencode-test-with-server
      (let ((opencode-test-edits nil)
            (opencode-file-edited-functions (list #'opencode-test-record-edit))
            (buffer (opencode-test-open-empty (opencode-test-scenario "edit-tools"))))
        (opencode-test-turn (opencode-test-scenario "edit-tools") "started")
        (with-current-buffer buffer
          (should (eq opencode-session-status 'busy))
          (opencode-replay-messages
           `(((id . "msg_risky_r") (type . "assistant") (time (created . 1) (completed . 2))
              (content ((type . "tool") (id . "call_risky_r") (name . "write")
                        (state (status . "completed") (input (path . ,file) (content . "x"))
                               (content ((type . "text") (text . "Wrote it.")))))))))
          (should (opencode-block "call_risky_r"))
          (should-not opencode--files-edited-this-turn))
        (should-not opencode-test-edits)
        (should-not (find-buffer-visiting file))))
    (should-not opencode-test-asked)))

(provide 'opencode-edits-test)
;;; opencode-edits-test.el ends here
