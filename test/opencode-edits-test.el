;;; opencode-edits-test.el --- Tests of edit processing  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'opencode-test-helpers)
(require 'opencode-test-server)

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

;;;; Indentation rules of the project

(defun opencode-test-file-text (file)
  "Return the text of FILE, carriage returns included."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents file))
    (buffer-string)))

(defun opencode-test-write (file text)
  "Write TEXT to FILE, making its directory."
  (make-directory (file-name-directory file) t)
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert text))))

(defun opencode-test-indent-fixture (name)
  "Return the text of NAME in the fixtures of the indentation rules."
  (opencode-test-file-text
   (expand-file-name (concat "fixtures/indent-rules/" name) opencode-test-directory)))

(defun opencode-test-flatten-form (text start)
  "Return TEXT with the top-level form beginning with START unindented.
The lines of the form lose their indentation, but those starting in a
string.  The value is (TEXT . LINE), LINE a line in the middle of the
form."
  (with-temp-buffer
    (insert text)
    (delay-mode-hooks (emacs-lisp-mode))
    (goto-char (point-min))
    (search-forward (concat "\n" start))
    (let* ((beg (1+ (match-beginning 0)))
           (end (copy-marker (progn (goto-char beg) (forward-sexp) (point))))
           (line (/ (+ (line-number-at-pos beg) (line-number-at-pos end)) 2)))
      (goto-char beg)
      (while (and (zerop (forward-line 1)) (< (point) end))
        (unless (nth 3 (syntax-ppss))
          (delete-horizontal-space)))
      (cons (buffer-string) line))))

(defmacro opencode-test-with-lisp-project (root files &rest body)
  "Run BODY with ROOT bound to the directory of a new Git project of FILES.
FILES is an alist of (NAME . TEXT), NAME relative to ROOT.  The
indentation rules cached before are hidden from BODY, and Lisp is
indented with spaces, as the fixtures are."
  (declare (indent 2) (debug t))
  `(let ((,root (file-name-as-directory (make-temp-file "opencode-indent-rules-" t)))
         (opencode--indent-file-rules (make-hash-table :test #'equal))
         (opencode--indent-projects (make-hash-table :test #'equal))
         (indent-tabs-mode nil))
     (unwind-protect
         (progn
           (pcase-dolist (`(,name . ,text) ,files)
             (opencode-test-write (expand-file-name name ,root) text))
           (let ((default-directory ,root))
             (should (zerop (process-file "git" nil nil nil "init" "--quiet"))))
           ,@body)
       (delete-directory ,root t))))

(ert-deftest opencode-test-indent-rules-read ()
  "Rules are read from declarations, never evaluated, and reading interns nothing.
Declarations in comments and strings, of rules that are no rule, and in
forms that do not read are left out; the last of a name's wins, and the
buffer's shorthands apply."
  (with-temp-buffer
    (insert ";;; scan.el --- Rules  -*- lexical-binding: t; -*-\n"
            "(defmacro opencode-test-scan-one (x &rest body)\n  \"Doc.\"\n"
            "  (declare (indent 1) (debug t))\n  `(list ,x ,@body))\n"
            "(defun opencode-test-scan-two (&rest body)\n  (declare (indent defun))\n  body)\n"
            "(cl-defmacro opencode-test-scan-three (&rest body)\n  (declare (indent 'defun))\n  body)\n"
            "(put 'opencode-test-scan-four 'lisp-indent-function 2)\n"
            "(function-put #'opencode-test-scan-five 'lisp-indent-function"
            " #'opencode-test-scan-indenter)\n"
            "(defmacro opencode-test-scan-six (&rest body)\n"
            "  (declare (indent (lambda (&rest _) 0)))\n  body)\n"
            "(defmacro opencode-test-scan-seven (&rest body)\n  (declare (indent nil))\n  body)\n"
            "(put opencode-test-scan-variable 'lisp-indent-function 1)\n"
            ";; (defmacro opencode-test-scan-comment (&rest body) (declare (indent 1)) body)\n"
            "(defun opencode-test-scan-string ()\n"
            "  \"(defmacro opencode-test-scan-in-string (&rest body) (declare (indent 1)) body)\")\n"
            "(defmacro opencode-test-scan-one (x y &rest body)\n"
            "  (declare (indent 2))\n  `(list ,x ,y ,@body))\n"
            "(defmacro ts-with (&rest body)\n  (declare (indent 0))\n  body)\n"
            "(defmacro opencode-test-scan-broken (&rest body)\n  (declare (indent 1)\n"
            ";; Local Variables:\n"
            ";; read-symbol-shorthands: ((\"ts-\" . \"opencode-test-scan-short-\"))\n"
            ";; End:\n")
    (delay-mode-hooks (emacs-lisp-mode))
    (should (equal (opencode--indent-scan)
                   '(("opencode-test-scan-one" . 2)
                     ("opencode-test-scan-two" . defun)
                     ("opencode-test-scan-three" . defun)
                     ("opencode-test-scan-four" . 2)
                     ("opencode-test-scan-five" . "opencode-test-scan-indenter")
                     ("opencode-test-scan-short-with" . 0))))
    (dolist (name '("opencode-test-scan-one" "opencode-test-scan-two" "opencode-test-scan-four"
                    "opencode-test-scan-five" "opencode-test-scan-indenter" "opencode-test-scan-six"
                    "opencode-test-scan-variable" "opencode-test-scan-comment"
                    "opencode-test-scan-in-string" "opencode-test-scan-short-with" "ts-with"
                    "opencode-test-scan-broken"))
      (should-not (intern-soft name)))))

(ert-deftest opencode-test-indent-rules-unusable ()
  "A rule naming no function of this Emacs is left out, and a name with a rule keeps it.
Outside a project, only the edited file's declarations count."
  (let ((directory (file-name-as-directory (make-temp-file "opencode-indent-alone-" t)))
        (project-find-functions nil))
    (unwind-protect
        (let ((file (expand-file-name "alone.el" directory))
              (declarations
               (concat "(defmacro opencode-test-alone-mine (x &rest body)\n"
                       "  (declare (indent 1))\n  body)\n"
                       "(defmacro opencode-test-alone-unknown (&rest body)\n"
                       "  (declare (indent opencode-test-alone-no-indenter))\n  body)\n"
                       "(defmacro opencode-test-alone-known (&rest body)\n"
                       "  (declare (indent ignore))\n  body)\n"
                       "(put 'when 'lisp-indent-function 3)\n")))
          (with-temp-buffer
            (insert declarations)
            (delay-mode-hooks (emacs-lisp-mode))
            (let ((default-directory directory))
              (should (equal (opencode--indent-overrides)
                             '((opencode-test-alone-mine . 1) (opencode-test-alone-known . ignore))))))
          (opencode-test-write file (concat declarations
                                            "(opencode-test-alone-mine x\n(y))\n"
                                            "(opencode-test-alone-unknown\n(y))\n"
                                            "(when a\n(b))\n"))
          (opencode-indent-edited-file file nil)
          (should (equal (opencode-test-file-text file)
                         (concat declarations
                                 "(opencode-test-alone-mine x\n  (y))\n"
                                 "(opencode-test-alone-unknown\n (y))\n"
                                 "(when a\n  (b))\n")))
          (should (eql (function-get 'when 'lisp-indent-function) 1))
          (should-not (intern-soft "opencode-test-alone-no-indenter"))
          (should-not (intern-soft "opencode-test-alone-unknown")))
      (delete-directory directory t))))

(ert-deftest opencode-test-indent-project-rules ()
  "An edited form is reindented by the rules of macros its project declares.
The fixture is a trimmed copy of drover's tests, whose macros are
declared in the edited file and in another file of its project, and
were never loaded.  Only the edited form changes, and neither a symbol
property nor an override of the buffer outlives the indenting."
  (skip-unless (executable-find "git"))
  (let* ((usage (opencode-test-indent-fixture "drover-usage-test.el"))
         (names '("drover-test-with-backend" "drover-test-with-homes" "drover-usage-test-with"))
         (plists (lambda ()
                   (mapcar (lambda (name)
                             (when-let* ((symbol (intern-soft name)))
                               (symbol-plist symbol)))
                           names)))
         (before (funcall plists)))
    (dolist (name names)
      (should-not (fboundp (intern-soft name))))
    (opencode-test-with-lisp-project root
        `(("test/drover-test-helpers.el" . ,(opencode-test-indent-fixture "drover-test-helpers.el"))
          ("test/drover-usage-test.el" . ,usage))
      (let ((file (expand-file-name "test/drover-usage-test.el" root)))
        ;; Written whole, the file is left as it is.
        (opencode-indent-edited-file file nil)
        (should (equal (opencode-test-file-text file) usage))
        (dolist (start '("(defmacro drover-usage-test-with"
                         "(ert-deftest drover-usage-test-claude-code-appended"
                         "(ert-deftest drover-test-attention-sessions"))
          (pcase-let ((`(,flat . ,line) (opencode-test-flatten-form usage start)))
            (should-not (equal flat usage))
            (opencode-test-write file flat)
            (opencode-indent-edited-file file (list (cons line line)))
            (should (equal (opencode-test-file-text file) usage))))
        ;; Without the rules, the body of a call is indented as its arguments.
        (pcase-let ((`(,flat . ,line) (opencode-test-flatten-form
                                       usage "(ert-deftest drover-usage-test-claude-code-appended")))
          (opencode-test-write file flat)
          (let ((opencode-indent-project-rules nil))
            (opencode-indent-edited-file file (list (cons line line))))
          (should-not (equal (opencode-test-file-text file) usage)))))
    (should (equal (funcall plists) before))
    (should-not (default-value 'lisp-indent-local-overrides))))

(ert-deftest opencode-test-indent-rules-cached ()
  "A project's files are read once, then only when they change or appear.
The rules of a file that is gone are forgotten."
  (skip-unless (executable-find "git"))
  (opencode-test-with-lisp-project root
      '(("a.el" . "(defmacro opencode-test-cache-a (x &rest body)\n  (declare (indent 1))\n  `(list ,x ,@body))\n")
        ("b.el" . "(opencode-test-cache-a x\n(y))\n"))
    (let ((a (expand-file-name "a.el" root))
          (b (expand-file-name "b.el" root))
          (c (expand-file-name "c.el" root))
          (reads nil))
      (cl-letf* ((read-file (symbol-function 'opencode--indent-read-file))
                 ((symbol-function 'opencode--indent-read-file)
                  (lambda (file)
                    (push (file-name-nondirectory file) reads)
                    (funcall read-file file))))
        (cl-flet ((indent ()
                    (setq reads nil)
                    (opencode-indent-edited-file b nil)
                    (list (sort reads #'string<) (opencode-test-file-text b))))
          (should (equal (indent) '(("a.el" "b.el") "(opencode-test-cache-a x\n  (y))\n")))
          ;; Indenting saved b.el.
          (should (equal (car (indent)) '("b.el")))
          (should (equal (car (indent)) nil))
          (opencode-test-write a (string-replace "(indent 1)" "(indent 2)" (opencode-test-file-text a)))
          (set-file-times a (time-add nil 10))
          (should (equal (indent) '(("a.el") "(opencode-test-cache-a x\n    (y))\n")))
          (opencode-test-write c "(defmacro opencode-test-cache-c (&rest body)\n  (declare (indent 0))\n  `(progn ,@body))\n")
          (opencode-test-write b "(opencode-test-cache-c\n(y))\n")
          (should (equal (indent) '(("b.el" "c.el") "(opencode-test-cache-c\n  (y))\n")))
          (delete-file c)
          (opencode-test-write b "(opencode-test-cache-c\n(y))\n")
          (should (equal (indent) '(("b.el") "(opencode-test-cache-c\n (y))\n")))
          (should-not (gethash c opencode--indent-file-rules)))))))

(ert-deftest opencode-test-indent-rules-yield ()
  "The buffer's own overrides win over the project's rules and are kept.
A transient project, a mere directory, lends no rules."
  (skip-unless (executable-find "git"))
  (opencode-test-with-lisp-project root
      '(("a.el" . "(defmacro opencode-test-yield-a (x &rest body)\n  (declare (indent 1))\n  `(list ,x ,@body))\n")
        ("b.el" . "(opencode-test-yield-a x\n(y))\n"))
    (let* ((b (expand-file-name "b.el" root))
           (buffer (find-file-noselect b)))
      (unwind-protect
          (with-current-buffer buffer
            (setq-local lisp-indent-local-overrides '((opencode-test-yield-a . 2)))
            (opencode-indent-edited-file b nil)
            (should (equal (buffer-string) "(opencode-test-yield-a x\n    (y))\n"))
            (should (equal lisp-indent-local-overrides '((opencode-test-yield-a . 2))))
            (kill-local-variable 'lisp-indent-local-overrides)
            (opencode-test-write b "(opencode-test-yield-a x\n(y))\n")
            (opencode-indent-edited-file b nil)
            (should (equal (buffer-string) "(opencode-test-yield-a x\n  (y))\n"))
            (should-not (local-variable-p 'lisp-indent-local-overrides))
            (opencode-test-write b "(opencode-test-yield-a x\n(y))\n")
            (let ((project-find-functions (list (lambda (directory) (cons 'transient directory)))))
              (opencode-indent-edited-file b nil))
            (should (equal (buffer-string)
                           (concat "(opencode-test-yield-a x\n" (make-string 23 ?\s) "(y))\n"))))
        (kill-buffer buffer)))))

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

(defvar opencode-test-edit-questions nil
  "Questions asked while processing files, newest first.")

(defmacro opencode-test-with-risky-project (file &rest body)
  "Run BODY with FILE bound to a Lisp file of a project with risky local variables.
Its .dir-locals.el sets a safe variable and evaluates a form, which is
risky.  Any question asked is recorded in `opencode-test-edit-questions', as
batch Emacs never asks: confirming local variables, reading a
character, a yes or no, unless interaction is inhibited."
  (declare (indent 1) (debug t))
  `(let* ((root (file-name-as-directory (make-temp-file "opencode-risky-" t)))
          (,file (expand-file-name "edited.el" root))
          (opencode-test-risky-applied nil)
          (opencode-test-edit-questions nil))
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
                         (push kind opencode-test-edit-questions)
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
    (should-not opencode-test-edit-questions)
    (should-not opencode-test-risky-applied)
    (let ((emacs-lisp-mode-hook (list (lambda () (y-or-n-p "Set this buffer up? ")))))
      (opencode-release-edited-file (opencode-visit-edited-file file)))
    (should-not opencode-test-edit-questions)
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
    (should-not opencode-test-edit-questions)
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
    (should-not opencode-test-edit-questions)))

;;;; Prettier

(defvar opencode-test-prettier-directory nil
  "The directory of `opencode-test-with-prettier', holding its packages and stubs.")

(defun opencode-test-prettier-stub ()
  "Return the stub Prettier of `opencode-test-with-prettier'."
  (expand-file-name "stub/prettier" opencode-test-prettier-directory))

(defun opencode-test-prettier-write-stubs ()
  "Write the stub Prettier and the stub npx running it, which log their calls."
  (let ((log (shell-quote-argument (expand-file-name "calls.log" opencode-test-prettier-directory)))
        (npx (expand-file-name "bin/npx" opencode-test-prettier-directory)))
    (opencode-test-write
     (opencode-test-prettier-stub)
     (concat "#!/bin/sh\n"
             "export LC_ALL=C\n"
             "echo \"prettier $*\" >> " log "\n"
             "sleep \"${OPENCODE_TEST_PRETTIER_SLEEP:-0.02}\"\n"
             "case \"$1\" in\n"
             "  --find-config-path)\n"
             "    if [ -e .prettierrc ]; then echo .prettierrc;"
             " else echo '[error] Can not find configure file' >&2; exit 1; fi ;;\n"
             "  --file-info)\n"
             "    case \"$2\" in\n"
             "      *ignored*) echo '{ \"ignored\": true, \"inferredParser\": null }' ;;\n"
             "      *.el) echo '{ \"ignored\": false, \"inferredParser\": null }' ;;\n"
             "      *) echo '{ \"ignored\": false, \"inferredParser\": \"babel\" }' ;;\n"
             "    esac ;;\n"
             "  *)\n"
             "    if [ -n \"$OPENCODE_TEST_PRETTIER_HANG\" ]; then exec sleep 60; fi\n"
             "    echo \"[warn] $1 is formatted\" >&2\n"
             "    tr '[:lower:]' '[:upper:]' < \"$1\" | tr -d '\\r' ;;\n"
             "esac\n"))
    (opencode-test-write
     npx (concat "#!/bin/sh\n"
                 "echo \"npx $*\" >> " log "\n"
                 "shift 2\n"
                 "exec " (shell-quote-argument (opencode-test-prettier-stub)) " \"$@\"\n"))
    (set-file-modes (opencode-test-prettier-stub) #o755)
    (set-file-modes npx #o755)))

(defun opencode-test-prettier-package (name &rest options)
  "Make the Node package NAME for `opencode-test-with-prettier' and return its root.
With `:config' in OPTIONS, it has a Prettier configuration; with
`:prettier', the stub Prettier as its node_modules/.bin/prettier."
  (let ((root (file-name-as-directory (expand-file-name name opencode-test-prettier-directory))))
    (opencode-test-write (expand-file-name "package.json" root) "{}\n")
    (when (memq :config options)
      (opencode-test-write (expand-file-name ".prettierrc" root) "{}\n"))
    (when (memq :prettier options)
      (let ((binary (expand-file-name "node_modules/.bin/prettier" root)))
        (make-directory (file-name-directory binary) t)
        (copy-file (opencode-test-prettier-stub) binary)
        (set-file-modes binary #o755)))
    root))

(defun opencode-test-prettier-calls ()
  "Return the calls of the stub Prettier and npx, oldest first.
File names are relative to the directory of `opencode-test-with-prettier'."
  (let ((log (expand-file-name "calls.log" opencode-test-prettier-directory)))
    (when (file-exists-p log)
      (split-string (string-replace opencode-test-prettier-directory "" (opencode-test-file-text log))
                    "\n" t))))

(defun opencode-test-prettier-wait (&rest files)
  "Wait until Prettier no longer formats FILES."
  (opencode-test-wait-for (lambda () (not (opencode--prettier-formatting-p files)))))

(defun opencode-test-prettier-wait-for-call (call &optional times)
  "Wait until the stub Prettier was called as CALL, a line of its log, TIMES times.
TIMES is 1 by default."
  (opencode-test-wait-for (lambda () (>= (seq-count (lambda (line) (equal line call))
                                                    (opencode-test-prettier-calls))
                                         (or times 1)))))

(defun opencode-test-prettier-cleanup ()
  "Stop the Prettier jobs left, then delete the directory of `opencode-test-with-prettier'."
  (let ((deadline (+ (float-time) 5)))
    (while (and (opencode--prettier-formatting-p (hash-table-keys opencode--prettier-jobs))
                (< (float-time) deadline))
      (accept-process-output nil 0.05)))
  (dolist (process (process-list))
    (when (string-prefix-p "opencode-prettier" (process-name process))
      (delete-process process)))
  (dolist (buffer (buffer-list))
    (when (and (buffer-file-name buffer)
               (string-prefix-p opencode-test-prettier-directory (buffer-file-name buffer)))
      (with-current-buffer buffer
        (set-buffer-modified-p nil))
      (kill-buffer buffer)))
  (delete-directory opencode-test-prettier-directory t))

(defmacro opencode-test-with-prettier (&rest body)
  "Run BODY with a stub Prettier, in a directory for Node packages.
`opencode-test-prettier-package' makes the packages.  The stub, which a
package gets as node_modules/.bin/prettier and the stub npx on
`exec-path' runs, logs each call, then sleeps 0.02 s, or
OPENCODE_TEST_PRETTIER_SLEEP seconds.  It formats a file by upper-casing
it and dropping its carriage returns, writes a warning on its error
output, and never answers when OPENCODE_TEST_PRETTIER_HANG is set.  Its
--file-info infers no parser for Lisp files, and ignores files whose
name has ignored in it."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (and (not (memq system-type '(windows-nt ms-dos))) (executable-find "sh")))
     (let* ((opencode-test-prettier-directory
             (file-name-as-directory (file-truename (make-temp-file "opencode-prettier-" t))))
            (exec-path (cons (expand-file-name "bin" opencode-test-prettier-directory) exec-path))
            (opencode--prettier-projects (make-hash-table :test #'equal))
            (opencode--prettier-config-waiters (make-hash-table :test #'equal))
            (opencode--prettier-jobs (make-hash-table :test #'equal)))
       (unwind-protect
           (progn
             (opencode-test-prettier-write-stubs)
             ,@body)
         (opencode-test-prettier-cleanup)))))

(ert-deftest opencode-test-prettier-runs-in-background ()
  "A live edit in a Prettier project returns long before Prettier ends.
Each call of the stub Prettier takes 0.3 s, and a first edit makes
three, yet the edit's event is handled in under 50 ms.  The package's
own Prettier formats the file afterwards, its warnings kept out of the
text."
  (opencode-test-with-prettier
    (with-environment-variables (("OPENCODE_TEST_PRETTIER_SLEEP" "0.3"))
      (let ((file (expand-file-name "src/app.js" (opencode-test-prettier-package "app" :config :prettier))))
        (opencode-test-write file "let x = 1\n")
        (opencode-test-with-server
          (let* ((id (opencode-test-scenario "edit-tools"))
                 (buffer (opencode-test-open-empty id))
                 (base `((sessionID . ,id) (assistantMessageID . "msg_prettier_a") (id . "call_prettier"))))
            (opencode-test-turn id "started")
            (opencode-test-dispatch
             `(((type . "session.step.started") (data (sessionID . ,id) (assistantMessageID . "msg_prettier_a")))
               ((type . "session.tool.input.started") (data ,@base (name . "write")))
               ((type . "session.tool.called") (data ,@base (input (path . ,file) (content . "let x = 1\n"))))))
            (let ((start (float-time)))
              (opencode-test-dispatch
               `(((type . "session.tool.success") (data ,@base (content ((type . "text") (text . "Wrote it.")))))))
              (should (< (- (float-time) start) 0.05)))
            (with-current-buffer buffer
              (should (equal opencode--files-edited-this-turn (list file))))
            (should (opencode--prettier-formatting-p (list file)))
            (should (equal (opencode-test-file-text file) "let x = 1\n"))
            (opencode-test-prettier-wait file)
            (should (equal (opencode-test-file-text file) "LET X = 1\n"))
            (should (equal (opencode-test-prettier-calls)
                           '("prettier --find-config-path app/src/app.js"
                             "prettier --file-info app/src/app.js"
                             "prettier app/src/app.js")))
            (should-not (find-buffer-visiting file))))))))

(ert-deftest opencode-test-prettier-keeps-later-changes ()
  "Prettier's output is dropped when the file or its buffer changed while it ran.
An edit made in the buffer stays, unsaved, and the file as it was; a
file written meanwhile keeps what was written.  Each call of the stub
Prettier takes 0.3 s, so that the changes come while it runs."
  (opencode-test-with-prettier
    (with-environment-variables (("OPENCODE_TEST_PRETTIER_SLEEP" "0.3"))
      (let ((file (expand-file-name "app.js" (opencode-test-prettier-package "app" :config :prettier))))
        (opencode-test-write file "one\n")
        (let ((buffer (find-file-noselect file)))
          (opencode-format-edited-file file '((1 . 1)))
          (opencode-test-prettier-wait-for-call "prettier app/app.js")
          (with-current-buffer buffer
            (goto-char (point-max))
            (insert "mine\n"))
          (opencode-test-prettier-wait file)
          (with-current-buffer buffer
            (should (equal (buffer-string) "one\nmine\n"))
            (should (buffer-modified-p))
            (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (should (equal (opencode-test-file-text file) "one\n"))
        (opencode-format-edited-file file '((1 . 1)))
        (opencode-test-prettier-wait-for-call "prettier app/app.js" 2)
        (opencode-test-write file "two\n")
        (opencode-test-prettier-wait file)
        (should (equal (opencode-test-file-text file) "two\n"))))))

(ert-deftest opencode-test-prettier-runs-again-after-an-edit ()
  "An edit made while Prettier formats its file has Prettier run again.
The job asks --file-info once and formats the newer text.  Each call of
the stub Prettier takes 0.3 s, so that the edit comes while it runs."
  (opencode-test-with-prettier
    (with-environment-variables (("OPENCODE_TEST_PRETTIER_SLEEP" "0.3"))
      (let ((file (expand-file-name "app.js" (opencode-test-prettier-package "app" :config :prettier))))
        (opencode-test-write file "one\n")
        (opencode-format-edited-file file '((1 . 1)))
        (opencode-test-prettier-wait-for-call "prettier app/app.js")
        (opencode-test-write file "one\ntwo\n")
        (opencode-format-edited-file file '((2 . 2)))
        (opencode-test-prettier-wait file)
        (should (equal (opencode-test-file-text file) "ONE\nTWO\n"))
        (should (equal (opencode-test-prettier-calls)
                       '("prettier --find-config-path app/app.js"
                         "prettier --file-info app/app.js"
                         "prettier app/app.js"
                         "prettier app/app.js")))))))

(ert-deftest opencode-test-prettier-fallbacks ()
  "Emacs indents what Prettier does not format, and leaves what it ignores.
A file Prettier has no parser for is indented, as is a file of a
package without a Prettier configuration; a file Prettier ignores is
left as the agent wrote it."
  (opencode-test-with-prettier
    (let* ((app (opencode-test-prettier-package "app" :config :prettier))
           (plain (opencode-test-prettier-package "plain"))
           (parserless (expand-file-name "notes.el" app))
           (ignored (expand-file-name "ignored.el" app))
           (unconfigured (expand-file-name "notes.el" plain))
           (files (list parserless ignored unconfigured)))
      (dolist (file files)
        (opencode-test-write file "(when a\n(b))\n"))
      (dolist (file files)
        (opencode-format-edited-file file '((2 . 2))))
      (apply #'opencode-test-prettier-wait files)
      (should (equal (opencode-test-file-text parserless) "(when a\n  (b))\n"))
      (should (equal (opencode-test-file-text ignored) "(when a\n(b))\n"))
      (should (equal (opencode-test-file-text unconfigured) "(when a\n  (b))\n"))
      ;; Without its own Prettier, the package without a configuration asked npx.
      (should (equal (sort (opencode-test-prettier-calls) #'string<)
                     '("npx --no-install prettier --find-config-path plain/notes.el"
                       "prettier --file-info app/ignored.el"
                       "prettier --file-info app/notes.el"
                       "prettier --find-config-path app/notes.el"
                       "prettier --find-config-path plain/notes.el"))))))

(ert-deftest opencode-test-prettier-through-npx ()
  "A package without its own Prettier runs npx --no-install prettier."
  (opencode-test-with-prettier
    (let ((file (expand-file-name "app.js" (opencode-test-prettier-package "app" :config))))
      (opencode-test-write file "x\n")
      (opencode-format-edited-file file nil)
      (opencode-test-prettier-wait file)
      (should (equal (opencode-test-file-text file) "X\n"))
      (should (equal (seq-filter (lambda (call) (string-prefix-p "npx" call)) (opencode-test-prettier-calls))
                     '("npx --no-install prettier --find-config-path app/app.js"
                       "npx --no-install prettier --file-info app/app.js"
                       "npx --no-install prettier app/app.js"))))))

(ert-deftest opencode-test-prettier-keeps-encoding-and-line-ends ()
  "Prettier's output is read as UTF-8, and the file keeps its line ends."
  (opencode-test-with-prettier
    (let ((file (expand-file-name "app.js" (opencode-test-prettier-package "app" :config :prettier))))
      (opencode-test-write file "café\r\nbar\r\n")
      (opencode-format-edited-file file nil)
      (opencode-test-prettier-wait file)
      (should (equal (opencode-test-file-text file) "CAFé\r\nBAR\r\n")))))

(ert-deftest opencode-test-prettier-killed-after-timeout ()
  "A Prettier that never answers is killed, and its file left alone."
  (opencode-test-with-prettier
    (let ((file (expand-file-name "app.js" (opencode-test-prettier-package "app" :config :prettier)))
          (opencode--prettier-timeout 1)
          (messages-start (with-current-buffer (messages-buffer) (point-max)))
          process)
      (opencode-test-write file "x\n")
      (with-environment-variables (("OPENCODE_TEST_PRETTIER_HANG" "1"))
        (opencode-format-edited-file file nil)
        (opencode-test-prettier-wait-for-call "prettier app/app.js"))
      (setq process (seq-find (lambda (process) (equal (process-name process) "opencode-prettier"))
                              (process-list)))
      (should process)
      (opencode-test-prettier-wait file)
      (should-not (process-live-p process))
      (should-not (seq-find (lambda (process) (string-prefix-p "opencode-prettier" (process-name process)))
                            (process-list)))
      (should (equal (opencode-test-file-text file) "x\n"))
      (should (string-match-p "Prettier failed on .*app\\.js: no answer after 1 seconds"
                              (with-current-buffer (messages-buffer)
                                (buffer-substring messages-start (point-max))))))))

(ert-deftest opencode-test-prettier-turn-checks-wait ()
  "The end-of-turn checks of a file wait until Prettier formatted it."
  (opencode-test-with-prettier
    (let* ((file (expand-file-name "app.js" (opencode-test-prettier-package "app" :config :prettier)))
           (buffer (generate-new-buffer " *opencode-test-session*"))
           (seen nil)
           (opencode--finished-editing-current nil)
           (opencode--finished-editing-queue nil)
           (opencode-files-finished-editing-functions
            (list (lambda (files) (push (opencode-test-file-text (car files)) seen)))))
      (unwind-protect
          (progn
            (opencode-test-write file "x\n")
            (opencode-format-edited-file file nil)
            (with-current-buffer buffer
              (setq opencode--files-edited-this-turn (list file))
              (opencode--edits-turn-ended 'succeeded))
            (should-not seen)
            (opencode-test-wait-for (lambda () seen))
            (should (equal seen '("X\n")))
            (should-not opencode--finished-editing-current))
        (kill-buffer buffer)))))

(provide 'opencode-edits-test)
;;; opencode-edits-test.el ends here
