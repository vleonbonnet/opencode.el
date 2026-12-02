;;; opencode-edits.el --- Processing the files the agent edits  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Scott Zimmermann
;; Copyright (C) 2026  Valentin Leon

;; Author: Scott Zimmermann <sczi@disroot.org>
;;         Valentin Leon <valentin@leon.click>
;; Keywords: internal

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

;; When an edit, write or patch tool call of a live turn succeeds, each
;; file it changed goes through `opencode-file-edited-functions' with the
;; line ranges the edit left, read from the diff the tool reports; a
;; write reports none and counts as the whole file.  This happens before
;; the agent's next step, so formatting lands before its later commands
;; read the file, except Prettier's, which runs in the background.  By
;; default, Lisp files with unbalanced parentheses are fixed with
;; parinfer, Node projects with a local Prettier configuration have
;; their files formatted by that Prettier, in background processes that
;; Emacs never waits for, and other files are reindented by Emacs where
;; the edit touched them: the top-level forms in Lisp, the regions given
;; to `opencode-org-indent-function' in Org, the edited lines elsewhere.
;; Indentation-sensitive modes are left alone.
;; Emacs Lisp is reindented with the rules its project declares, such as
;; a macro's (declare (indent 1)), for the names this Emacs has no rule
;; for: the edited file and the other Emacs Lisp files of its project
;; are read, never loaded, and their rules apply through
;; `lisp-indent-local-overrides' only while the buffer is reindented.
;; Transcripts loaded from the server never run these hooks, so a reloaded
;; or forked session does not reformat files edited long ago.  The files
;; a shell command changed, as the service reports them, are only checked
;; at the end of the turn: what a command writes, a formatter's output
;; among others, is left as it wrote it.
;;
;; When the turn ends, and Prettier has formatted its files,
;; `opencode-files-finished-editing-functions' run with every file it
;; edited, one after another; by default Flycheck checks them.  Their
;; reports reach the agent as one synthetic message, which starts a turn
;; to fix them.  An interrupted turn keeps its files for the end of the
;; next one.
;;
;; The server writes files behind Emacs, and the file notification may
;; not have reached auto-revert yet, so `find-file-noselect' would ask
;; whether to reread a stale buffer.  Processing never asks: it visits
;; files noninteractively, rereads only unmodified buffers, skips a file
;; with unsaved Emacs edits, and refuses to save over a file that changed
;; again.  It runs from events, so it never asks anything else either:
;; a file visited gets only its safe local variables, and a question a
;; mode hook would ask is an error (see `opencode-without-asking').
;; Buffers opened only for processing are killed afterwards.
;; `opencode-session-roots-functions' reports the directories sessions
;; work in, for configuring such rereads elsewhere.

;;; Code:

(require 'opencode-blocks)
(require 'opencode-common)
(require 'opencode-diff-parser)
(require 'opencode-http)
(require 'opencode-session)

(defcustom opencode-file-edited-functions '(opencode-fix-parens opencode-format-edited-file)
  "Functions run after the agent edits a file during a live turn.
Each receives FILE, the absolute name of the edited file, and RANGES,
the (START-LINE . END-LINE) line ranges the edit left in it, or nil
when the whole file was written.  A deletion-only range has no END-LINE."
  :type 'hook
  :group 'opencode)

(defcustom opencode-files-finished-editing-functions '(opencode-flycheck-edited-files)
  "Functions run with the files a turn edited, once the turn ends.
Each receives the list of absolute file names, in the session buffer.
A function that finishes asynchronously returns `:opencode-async' and
calls `opencode-hook-finished' when done.  `opencode-report-diagnostic'
passes a report back; the reports of all functions reach the agent as
one synthetic message."
  :type 'hook
  :group 'opencode)

(defcustom opencode-org-indent-function nil
  "Function reindenting the regions an edit touched in an Org buffer, or nil.
Called with a list of (BEG . END) regions.  Org's own src-block
indentation round-trips blocks through an edit buffer and shifts string
literals, so Org files are left alone unless this names an indenter that
preserves them."
  :type '(choice (const :tag "Leave Org files alone" nil) function)
  :group 'opencode)

(defcustom opencode-prettier t
  "When non-nil, edits in Node projects with a local Prettier configuration use it.
The package's own node_modules/.bin/prettier formats the file, else
npx --no-install prettier, in background processes that Emacs never
waits for.  Files Prettier ignores are left alone, those it has no
parser for are indented by Emacs, as are the files of other projects."
  :type 'boolean
  :group 'opencode)

(defcustom opencode-indent-project-rules t
  "When non-nil, edited Emacs Lisp is reindented with its project's rules.
The rules are the indentation the project's Emacs Lisp files declare,
such as a macro's (declare (indent 1)).  They apply to the names this
Emacs knows no rule for, such as the macros of a project it has not
loaded.  The files are read, never loaded or evaluated."
  :type 'boolean
  :group 'opencode)

(defcustom opencode-indent-sensitive-modes
  '(python-base-mode haskell-mode haskell-ts-mode fsharp-mode fsharp-ts-mode
    yaml-mode yaml-ts-mode nim-mode nim-ts-mode makefile-mode)
  "Major modes whose files are never reindented after an edit."
  :type '(repeat symbol)
  :group 'opencode)

(defcustom opencode-session-roots-functions nil
  "Abnormal hook run with the directories of the live session buffers.
It runs whenever a session buffer opens or is killed."
  :type 'hook
  :group 'opencode)

;;;; Visiting edited files

(defvar-local opencode--edit-conflict-notified nil
  "Non-nil after reporting that this buffer's unsaved edits blocked processing.")

(defvar-local opencode--edit-owned-buffer nil
  "Non-nil when this buffer was opened only to process an agent edit.")

(defmacro opencode-without-asking (&rest body)
  "Run BODY, which processes files in the background, so that it never asks.
Visiting a file applies its local variables and runs its mode's hooks:
only safe local variables apply, and anything asking a question, such
as a directory-local variable that is risky, a hook prompting or a lock,
signals `inhibited-interaction' instead.  The echo area is left alone."
  (declare (indent 0) (debug t))
  `(let ((enable-local-variables (and enable-local-variables :safe))
         (inhibit-interaction t)
         (inhibit-message t))
     ,@body))

(defun opencode-visit-edited-file (file)
  "Return an unmodified buffer visiting FILE, or nil when it has unsaved edits.
A stale buffer is reread without asking.  Visiting never asks
anything: see `opencode-without-asking'."
  (when (and (stringp file) (file-regular-p file) (file-readable-p file))
    (setq file (expand-file-name file))
    (condition-case err
        (let* ((existing (find-buffer-visiting file))
               (buffer (or existing (opencode-without-asking (find-file-noselect file t)))))
          (with-current-buffer buffer
            (unless existing
              (setq opencode--edit-owned-buffer t))
            (if (buffer-modified-p)
                (progn
                  (unless opencode--edit-conflict-notified
                    (setq opencode--edit-conflict-notified t)
                    (message "OpenCode left %s alone: it has unsaved Emacs edits"
                             (abbreviate-file-name file)))
                  nil)
              (setq opencode--edit-conflict-notified nil)
              (unless (verify-visited-file-modtime buffer)
                (opencode-without-asking
                  (revert-buffer t t t)))
              buffer)))
      ((file-error inhibited-interaction)
       (message "OpenCode left %s alone: %s" (abbreviate-file-name file) (error-message-string err))
       nil))))

(defun opencode-release-edited-file (buffer)
  "Kill BUFFER if it was opened only for processing and stays unmodified and hidden."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and opencode--edit-owned-buffer
                 (not (buffer-modified-p))
                 (not (get-buffer-window buffer t)))
        (setq opencode--edit-owned-buffer nil)
        (kill-buffer buffer)))))

(declare-function userlock--check-content-unchanged "userlock" (filename))

(defun opencode--refuse-interactive-save (file)
  "Signal that saving FILE would need to ask the user."
  (signal 'file-supersession (list "Refusing to ask while processing" file)))

(defun opencode-save-edited-file (file)
  "Save the current buffer, visiting FILE, without asking anything.
Return non-nil when saved.  A file that changed on disk again is not
overwritten: the buffer is reread instead."
  ;; userlock.el provides no feature.
  (unless (fboundp 'userlock--check-content-unchanged)
    (load "userlock" nil t))
  (condition-case err
      (progn
        (unless (or (verify-visited-file-modtime)
                    (ignore-errors (userlock--check-content-unchanged file)))
          (signal 'file-supersession (list "Refusing to overwrite changed file" file)))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (opencode--refuse-interactive-save file)))
                  ((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (opencode--refuse-interactive-save file)))
                  ((symbol-function 'userlock--ask-user-about-supersession-threat)
                   (lambda (filename)
                     (unless (ignore-errors (userlock--check-content-unchanged filename))
                       (signal 'file-supersession (list "Refusing to overwrite changed file" filename)))))
                  ((symbol-function 'ask-user-about-lock)
                   (lambda (filename _owner) (signal 'file-locked (list filename nil)))))
          (save-buffer))
        t)
    ((file-error user-error)
     (message "OpenCode did not save %s: %s" (abbreviate-file-name file) (error-message-string err))
     (let ((inhibit-message t))
       (ignore-errors (revert-buffer t t t)))
     nil)))

;;;; Parentheses

(declare-function parinfer-rust--set-default-state "parinfer-rust-mode")
(declare-function parinfer-rust--execute "parinfer-rust-mode")
(defvar parinfer-rust--mode)
(defvar flycheck-checkers)

(defun opencode-fix-parens (file &optional _ranges)
  "Balance the parentheses of edited Lisp FILE with parinfer, when installed."
  (when (and (string-match-p "\\.\\(?:el\\|lisp\\)\\'" file)
             (require 'parinfer-rust-mode nil t))
    (when-let* ((buffer (opencode-visit-edited-file file)))
      (unwind-protect
          (with-current-buffer buffer
            (condition-case nil
                (check-parens)
              (error
               (let ((flycheck-checkers (delq 'parinfer-rust
                                              (copy-sequence (bound-and-true-p flycheck-checkers)))))
                 (parinfer-rust--set-default-state)
                 (let ((parinfer-rust--mode "indent"))
                   (parinfer-rust--execute)))
               (opencode-save-edited-file file))))
        (opencode-release-edited-file buffer)))))

;;;; Indentation rules of the project

(defconst opencode--indent-definers
  '("defmacro" "cl-defmacro" "defun" "cl-defun" "defsubst" "cl-defsubst"
    "define-inline" "cl-defgeneric" "iter-defun" "cl-iter-defun")
  "Names of the definitions whose `declare' form can give an indentation rule.")

(defconst opencode--indent-declaration-regexp
  "(declare\\_>\\|\\_<lisp-indent-function\\_>"
  "Regexp matching text inside a form that can declare an indentation rule.")

(defvar opencode--indent-file-rules (make-hash-table :test #'equal)
  "Emacs Lisp files mapped to (STAMP . RULES).
RULES, an alist of (NAME . RULE), are the indentation rules the file
declared when its modification time and size were STAMP.")

(defvar opencode--indent-projects (make-hash-table :test #'equal)
  "Project roots mapped to (STAMPS . RULES).
RULES, a hash table of names and rules, merge the rules of the
project's Emacs Lisp files when their names and stamps were STAMPS.")

(defun opencode--indent-name (object)
  "Return the name of OBJECT when it is a symbol other than nil, else nil."
  (and object (symbolp object) (symbol-name object)))

(defun opencode--indent-unquote (form)
  "Return what FORM quotes when it is (quote X) or (function X), else nil."
  (and (consp form)
       (member (opencode--indent-name (car form)) '("quote" "function"))
       (consp (cdr form))
       (null (cddr form))
       (cadr form)))

(defun opencode--indent-rule (value)
  "Return the indentation rule VALUE, read from a declaration, gives, or nil.
A rule is a number, `defun', or the name of a function, a string."
  (cond ((integerp value) value)
        ((not (opencode--indent-name value)) nil)
        ((member (symbol-name value) '("" "nil")) nil)
        ((equal (symbol-name value) "defun") 'defun)
        (t (symbol-name value))))

(defun opencode--indent-form-rule (form)
  "Return (NAME . RULE) for the indentation rule FORM declares, or nil.
FORM is a definition with a `declare' form, or a `put' or `function-put'
of the property named by symbol `lisp-indent-function'.  It was read
with a symbol table of its own, so its symbols are compared by name."
  (when (proper-list-p form)
    (let ((head (opencode--indent-name (car form)))
          (name nil)
          (rule nil))
      (cond
       ((member head opencode--indent-definers)
        (setq name (opencode--indent-name (nth 1 form)))
        (dolist (declare (take 3 (nthcdr 3 form)))
          (when (and (proper-list-p declare)
                     (equal (opencode--indent-name (car declare)) "declare"))
            (dolist (spec (cdr declare))
              (when (and (proper-list-p spec)
                         (length= spec 2)
                         (equal (opencode--indent-name (car spec)) "indent"))
                (setq rule (opencode--indent-rule (or (opencode--indent-unquote (cadr spec))
                                                      (cadr spec)))))))))
       ((and (member head '("put" "function-put"))
             (length= form 4)
             (equal (opencode--indent-name (opencode--indent-unquote (nth 2 form)))
                    "lisp-indent-function"))
        (setq name (opencode--indent-name (opencode--indent-unquote (nth 1 form)))
              rule (let ((value (nth 3 form)))
                     (if (integerp value)
                         value
                       (opencode--indent-rule (opencode--indent-unquote value)))))))
      (and name rule
           (not (member name '("" "nil" "t")))
           (cons name rule)))))

(defun opencode--indent-scan ()
  "Return the indentation rules the current Emacs Lisp buffer declares.
The value is an alist of (NAME . RULE), each name once, with the rule
of its last declaration.  The forms are read with a symbol table of
their own and never evaluated, so reading them interns nothing.  The
buffer's symbol shorthands apply."
  (save-excursion
    (without-restriction
      (goto-char (point-min))
      (let ((read-symbol-shorthands
             (and (search-forward "read-symbol-shorthands" nil t)
                  (ignore-error user-error (hack-read-symbol-shorthands))))
            (symbols (obarray-make))
            (rules nil))
        (goto-char (point-min))
        (while (re-search-forward opencode--indent-declaration-regexp nil t)
          (let* ((state (save-excursion (syntax-ppss (match-beginning 0))))
                 (start (nth 1 state)))
            (when (and start (not (nth 8 state)))
              (when-let* ((form (save-excursion
                                  (goto-char start)
                                  ;; A form that does not read declares nothing.
                                  (condition-case nil
                                      (let ((obarray symbols))
                                        (read (current-buffer)))
                                    (error nil))))
                          (rule (opencode--indent-form-rule form)))
                (setf (alist-get (car rule) rules nil nil #'equal) (cdr rule))))))
        (nreverse rules)))))

(defun opencode--indent-file-stamp (file)
  "Return the modification time and size of FILE, or nil unless it is a regular file."
  (let ((attributes (file-attributes file)))
    (when (stringp (file-attribute-type attributes))
      (setq attributes (file-attributes (file-chase-links file))))
    (and attributes
         (null (file-attribute-type attributes))
         (cons (file-attribute-modification-time attributes)
               (file-attribute-size attributes)))))

(defun opencode--indent-read-file (file)
  "Return the indentation rules Emacs Lisp FILE declares, as `opencode--indent-scan'."
  (with-temp-buffer
    (insert-file-contents file)
    (delay-mode-hooks (emacs-lisp-mode))
    (opencode--indent-scan)))

(defun opencode--indent-file-rules (file stamp)
  "Return the indentation rules of FILE, whose stamp is STAMP.
FILE is read again only when STAMP differs from the one its rules were
read at.  A file that cannot be read declares nothing."
  (let ((cached (gethash file opencode--indent-file-rules)))
    (if (and cached (equal (car cached) stamp))
        (cdr cached)
      (condition-case nil
          (let ((rules (opencode--indent-read-file file)))
            (puthash file (cons stamp rules) opencode--indent-file-rules)
            rules)
        (file-error
         (remhash file opencode--indent-file-rules)
         nil)))))

(defun opencode--indent-project-rules (project)
  "Return the indentation rules of PROJECT's Emacs Lisp files, a hash table.
A name declared in several files takes the rule of the file
`project-files' lists first.  Only the files whose modification time or
size changed are read again."
  (let* ((root (project-root project))
         (stamps (mapcan (lambda (file)
                           (and (string-suffix-p ".el" file)
                                (list (cons file (opencode--indent-file-stamp file)))))
                         (project-files project)))
         (cached (gethash root opencode--indent-projects)))
    (if (and cached (equal (car cached) stamps))
        (cdr cached)
      (let ((rules (make-hash-table :test #'equal))
            (files (make-hash-table :test #'equal)))
        (pcase-dolist (`(,file . ,stamp) stamps)
          (puthash file t files)
          (when stamp
            (pcase-dolist (`(,name . ,rule) (opencode--indent-file-rules file stamp))
              (unless (gethash name rules)
                (puthash name rule rules)))))
        (pcase-dolist (`(,file . ,_) (car cached))
          (unless (gethash file files)
            (remhash file opencode--indent-file-rules)))
        (puthash root (cons stamps rules) opencode--indent-projects)
        rules))))

(defun opencode--indent-overrides ()
  "Return the project's indentation rules for the current Emacs Lisp buffer.
The value holds entries of `lisp-indent-local-overrides', for the names
this Emacs knows no rule for.  The buffer's own declarations win over
those of the other files of its project.  A transient project, a mere
directory, adds none: listing its files would walk the whole tree.  A
rule naming a function this Emacs does not define is left out.  Each
name given a rule is interned, as the indenter finds names with
`intern-soft'; no symbol property changes."
  (let* ((project (project-current nil default-directory))
         (shared (and project
                      (not (eq (car-safe project) 'transient))
                      (opencode--indent-project-rules project)))
         (own (opencode--indent-scan))
         (seen (make-hash-table :test #'equal))
         (overrides nil)
         ;; The names are whole: no shorthand of this buffer applies.
         (read-symbol-shorthands nil))
    (cl-flet ((add (name rule)
                (unless (gethash name seen)
                  (puthash name t seen)
                  (when-let* ((rule (if (stringp rule)
                                        (let ((function (intern-soft rule)))
                                          (and function (fboundp function) function))
                                      rule)))
                    (let ((symbol (intern name)))
                      (unless (or (function-get symbol 'lisp-indent-function)
                                  (get symbol 'lisp-indent-hook))
                        (push (cons symbol rule) overrides)))))))
      (pcase-dolist (`(,name . ,rule) own)
        (add name rule))
      (when shared
        (maphash #'add shared)))
    (nreverse overrides)))

(defun opencode--call-with-indent-rules (function)
  "Call FUNCTION with the current buffer's project indentation rules in force.
In an Emacs Lisp buffer, when `opencode-indent-project-rules' is
non-nil, the rules of `opencode--indent-overrides' follow the entries
of `lisp-indent-local-overrides' while FUNCTION runs.  The variable is
restored afterwards."
  (let ((overrides (and opencode-indent-project-rules
                        (derived-mode-p 'emacs-lisp-mode)
                        (opencode--indent-overrides))))
    (if (null overrides)
        (funcall function)
      (let ((local (local-variable-p 'lisp-indent-local-overrides))
            (old lisp-indent-local-overrides))
        (unwind-protect
            (progn
              (setq-local lisp-indent-local-overrides (append old overrides))
              (funcall function))
          (if local
              (setq-local lisp-indent-local-overrides old)
            (kill-local-variable 'lisp-indent-local-overrides)))))))

;;;; Indentation

(defun opencode--range-regions (ranges)
  "Return the (BEG . END) regions of the current buffer covering line RANGES.
A deletion-only range, with no end line, covers its start line."
  (save-excursion
    (save-restriction
      (widen)
      (mapcar (lambda (range)
                (let* ((start (max 1 (car range)))
                       (end (max start (or (cdr range) start))))
                  (goto-char (point-min))
                  (forward-line (1- start))
                  (cons (point)
                        (progn (forward-line (- end start)) (line-end-position)))))
              ranges))))

(defun opencode--lisp-form-region (region)
  "Grow REGION, a (BEG . END) pair, over the top-level forms it overlaps."
  (save-excursion
    (cons (let ((open (nth 9 (syntax-ppss (car region)))))
            (goto-char (if open (car open) (car region)))
            (line-beginning-position))
          (let ((open (nth 9 (syntax-ppss (cdr region)))))
            (goto-char (cdr region))
            (when open
              (goto-char (car open))
              (condition-case nil
                  (forward-sexp 1)
                (scan-error (goto-char (point-max)))))
            (line-end-position)))))

(defun opencode-indent-edited-file (file ranges)
  "Reindent what an edit touched in FILE.
RANGES are the edit's line ranges; nil, for a whole-file write, means the
whole file.  Org files go to `opencode-org-indent-function', Lisp files
reindent the top-level forms the ranges overlap, and others the lines."
  (when-let* ((buffer (opencode-visit-edited-file file)))
    (unwind-protect
        (with-current-buffer buffer
          (unless (derived-mode-p opencode-indent-sensitive-modes)
            (let ((inhibit-message t)
                  (regions (if ranges
                               (opencode--range-regions ranges)
                             (list (cons (point-min) (point-max))))))
              (if (derived-mode-p 'org-mode)
                  (when opencode-org-indent-function
                    (funcall opencode-org-indent-function regions))
                (when (derived-mode-p 'lisp-data-mode)
                  (setq regions (mapcar #'opencode--lisp-form-region regions)))
                (opencode--call-with-indent-rules
                 (lambda ()
                   (dolist (region (mapcar (lambda (region)
                                             (cons (copy-marker (car region))
                                                   (copy-marker (cdr region) t)))
                                           regions))
                     (indent-region (car region) (cdr region))
                     (set-marker (car region) nil)
                     (set-marker (cdr region) nil))))))
            (when (buffer-modified-p)
              (message "OpenCode indented %s" (abbreviate-file-name file))
              (opencode-save-edited-file file))))
      (opencode-release-edited-file buffer))))

;;;; Prettier

;; Prettier runs in background processes, never while Emacs waits: a
;; synchronous npx took about half a second per call, three calls for
;; a package's first edit.  Each edited file has a job, whose steps run
;; one process at a time: the configuration lookup, once per package,
;; then --file-info, then the formatting.  An edit made while its
;; file's job runs joins the job, which runs once more.

(defvar opencode--prettier-projects (make-hash-table :test #'equal)
  "Node package roots mapped to t when their Prettier has a configuration, else nil.")

(defvar opencode--prettier-config-waiters (make-hash-table :test #'equal)
  "Node package roots whose Prettier configuration is being looked up.
Each maps to the jobs waiting for the answer, newest first.")

(defvar opencode--prettier-jobs (make-hash-table :test #'equal)
  "Absolute names of the files being formatted, mapped to their jobs.")

(defvar opencode--prettier-timeout 30
  "Seconds after which a Prettier process is killed, its children with it.")

(cl-defstruct (opencode--prettier-job (:constructor opencode--prettier-job-make)
                                      (:copier nil))
  "The formatting of an edited file in a Node package."
  (file nil :documentation "The file's absolute name.")
  (root nil :documentation "The root of its Node package.")
  (service nil :documentation "The service whose session made the latest edit.")
  (pending nil :documentation "Non-nil while edits wait to be formatted.")
  (ranges nil :documentation "The line ranges of the edits waiting, `all' for the whole file.")
  (action nil :documentation "`format', `indent' or `ignore', once --file-info answered.")
  (busy nil :documentation "Non-nil while the job waits for a process."))

(defun opencode--prettier-package-root (file)
  "Return the root of FILE's Node package, or nil when FILE is in none."
  (when-let* ((root (locate-dominating-file file "package.json")))
    (file-name-as-directory (file-truename root))))

(defun opencode--prettier-command (root)
  "Return the command running the Prettier of package ROOT, or nil when none can.
That is the nearest node_modules/.bin/prettier at or above ROOT, else
npx --no-install prettier."
  (let* ((name (concat "node_modules/.bin/"
                       (if (memq system-type '(windows-nt ms-dos)) "prettier.cmd" "prettier")))
         (directory (locate-dominating-file
                     root (lambda (directory)
                            (file-executable-p (expand-file-name name directory))))))
    (if directory
        (list (expand-file-name name directory))
      (when-let* ((npx (executable-find "npx")))
        (list npx "--no-install" "prettier")))))

(defun opencode--prettier-call (root arguments callback)
  "Run the Prettier of package ROOT with ARGUMENTS in a background process.
Return the process, or nil when no Prettier can run.  Once the process
ended, CALLBACK receives its exit status, nil when it was killed after
`opencode--prettier-timeout' seconds, its output, a unibyte string, and
its error output."
  (when-let* ((command (opencode--prettier-command root)))
    (let* ((default-directory root)
           (output (generate-new-buffer " *opencode-prettier*" t))
           (errors (make-pipe-process :name "opencode-prettier-errors" :noquery t :coding 'utf-8
                                      :buffer (generate-new-buffer " *opencode-prettier-errors*" t)
                                      :sentinel #'ignore))
           (open 2)
           (finished nil)
           process timer)
      (cl-labels ((finish (status)
                    (unless finished
                      (setq finished t)
                      (when timer
                        (cancel-timer timer))
                      (let ((text (with-current-buffer output (buffer-string)))
                            (error-text (with-current-buffer (process-buffer errors)
                                          (string-trim (buffer-string)))))
                        (when process
                          (delete-process process))
                        (delete-process errors)
                        (kill-buffer (process-buffer errors))
                        (kill-buffer output)
                        (funcall callback status text error-text))))
                  (closed (stream _event)
                    ;; Its output is complete once both its pipes closed.
                    (unless (process-live-p stream)
                      (when (zerop (cl-decf open))
                        (finish (and (eq (process-status process) 'exit)
                                     (process-exit-status process)))))))
        (set-process-sentinel errors #'closed)
        (with-current-buffer output
          (set-buffer-multibyte nil))
        (condition-case err
            (setq process (make-process :name "opencode-prettier" :buffer output :stderr errors
                                        :command (append command arguments)
                                        :connection-type 'pipe :coding 'binary :noquery t
                                        :sentinel #'closed))
          (error
           (setq finished t)
           (delete-process errors)
           (kill-buffer (process-buffer errors))
           (kill-buffer output)
           (message "OpenCode could not run Prettier: %s" (error-message-string err))))
        (when process
          (process-send-eof process)
          (setq timer (run-at-time opencode--prettier-timeout nil #'finish nil))
          process)))))

(defun opencode--prettier-file-state (file)
  "Return the modification time, size and bytes of FILE, or nil when unreadable."
  (when-let* ((attributes (file-attributes file)))
    (condition-case nil
        (list (file-attribute-modification-time attributes)
              (file-attribute-size attributes)
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally file)
                (buffer-string)))
      (file-error nil))))

(defun opencode--prettier-action (status output)
  "Return what to do with a file, from Prettier's --file-info exit STATUS and OUTPUT.
That is `format' when Prettier formats the file, `ignore' when it
ignores it, and `indent' otherwise."
  (let ((info (and (eql status 0)
                   (ignore-errors
                     (json-parse-string (decode-coding-string output 'utf-8)
                                        :object-type 'plist :false-object nil :null-object nil)))))
    (cond ((not (listp info)) 'indent)
          ((plist-get info :ignored) 'ignore)
          ((plist-get info :inferredParser) 'format)
          (t 'indent))))

(defun opencode--prettier-coding (coding)
  "Return the coding system reading Prettier's output into a buffer saved with CODING.
Prettier reads and writes UTF-8 only, so nil when CODING is another.
The buffer keeps its line ends, as when Emacs indents it."
  (pcase (coding-system-type coding)
    ('utf-8 coding)
    ('undecided (coding-system-change-text-conversion coding 'utf-8))))

(defun opencode--prettier-apply (file before status output errors)
  "Put OUTPUT, what Prettier made of FILE when it held BEFORE, in FILE.
STATUS and ERRORS are the exit status and the error output of Prettier.
BEFORE is the state of FILE `opencode--prettier-file-state' read before
Prettier started; OUTPUT is dropped unless FILE still holds it, and
unless the buffer of FILE has no unsaved edits."
  (cond ((not (eql status 0))
         (message "OpenCode: Prettier failed on %s: %s" (abbreviate-file-name file)
                  (cond ((not status) (format "no answer after %s seconds" opencode--prettier-timeout))
                        ((string-empty-p errors) (format "exit status %d" status))
                        (t (car (split-string errors "\n"))))))
        ((not (equal (opencode--prettier-file-state file) before)))
        ((equal output (nth 2 before)))
        (t
         (when-let* ((buffer (opencode-visit-edited-file file)))
           (unwind-protect
               (with-current-buffer buffer
                 (if-let* ((coding (opencode--prettier-coding buffer-file-coding-system)))
                     (let ((formatted (decode-coding-string output coding)))
                       (without-restriction
                         (unless (string= formatted (buffer-substring-no-properties (point-min) (point-max)))
                           (let ((inhibit-read-only t))
                             (save-excursion
                               (erase-buffer)
                               (insert formatted)))
                           (opencode-save-edited-file file))))
                   (message "OpenCode left %s alone: Prettier reads only UTF-8, and it is %s"
                            (abbreviate-file-name file) buffer-file-coding-system)))
             (opencode-release-edited-file buffer))))))

(defun opencode--prettier-take (job)
  "Return the line ranges of the edits waiting in JOB, nil for the whole file.
They no longer wait."
  (let ((ranges (opencode--prettier-job-ranges job)))
    (setf (opencode--prettier-job-ranges job) nil
          (opencode--prettier-job-pending job) nil)
    (unless (eq ranges 'all)
      ranges)))

(defun opencode--prettier-indent (job)
  "Indent what the edits waiting in JOB touched, as in a file without Prettier."
  (opencode-indent-edited-file (opencode--prettier-job-file job) (opencode--prettier-take job)))

(defun opencode--prettier-find-config (job)
  "Look up whether the Prettier of the package of JOB has a configuration.
The jobs of a package wait for one lookup."
  (let ((root (opencode--prettier-job-root job)))
    (cond ((gethash root opencode--prettier-config-waiters)
           (push job (gethash root opencode--prettier-config-waiters))
           (setf (opencode--prettier-job-busy job) t))
          ((opencode--prettier-call root (list "--find-config-path" (opencode--prettier-job-file job))
                                    (lambda (status output _errors)
                                      (opencode--prettier-config-found
                                       root (and (eql status 0)
                                                 (not (string-empty-p (string-trim output)))))))
           (puthash root (list job) opencode--prettier-config-waiters)
           (setf (opencode--prettier-job-busy job) t))
          (t
           (puthash root nil opencode--prettier-projects)))))

(defun opencode--prettier-config-found (root found)
  "Record whether the Prettier of package ROOT has a configuration, FOUND.
Then resume the jobs waiting for the answer."
  (puthash root found opencode--prettier-projects)
  (let ((jobs (gethash root opencode--prettier-config-waiters)))
    (remhash root opencode--prettier-config-waiters)
    (dolist (job (reverse jobs))
      (opencode--prettier-resume job #'ignore))))

(defun opencode--prettier-file-info (job)
  "Ask the Prettier of the package of JOB whether it formats the file of JOB."
  (if (opencode--prettier-call (opencode--prettier-job-root job)
                               (list "--file-info" (opencode--prettier-job-file job))
                               (lambda (status output _errors)
                                 (opencode--prettier-resume
                                  job (lambda ()
                                        (setf (opencode--prettier-job-action job)
                                              (opencode--prettier-action status output))))))
      (setf (opencode--prettier-job-busy job) t)
    (setf (opencode--prettier-job-action job) 'indent)))

(defun opencode--prettier-format (job)
  "Format the file of JOB with the Prettier of its package.
Prettier reads the file itself: sending a buffer through a pipe would
hold Emacs until Prettier read all but the pipe's last 64 KB."
  (let* ((file (opencode--prettier-job-file job))
         (ranges (opencode--prettier-take job))
         (before (opencode--prettier-file-state file)))
    (cond ((not before))
          ((opencode--prettier-call (opencode--prettier-job-root job) (list file)
                                    (lambda (status output errors)
                                      (opencode--prettier-resume job #'opencode--prettier-apply
                                                                 file before status output errors)))
           (setf (opencode--prettier-job-busy job) t))
          (t
           (opencode-indent-edited-file file ranges)))))

(defun opencode--prettier-step (job)
  "Take the next step of JOB, which has edits waiting and no process running."
  (pcase (gethash (opencode--prettier-job-root job) opencode--prettier-projects 'unknown)
    ('unknown (opencode--prettier-find-config job))
    ('nil (opencode--prettier-indent job))
    (_ (pcase (opencode--prettier-job-action job)
         ('nil (opencode--prettier-file-info job))
         ('format (opencode--prettier-format job))
         ('ignore (opencode--prettier-take job))
         (_ (opencode--prettier-indent job))))))

(defun opencode--prettier-end (job)
  "Forget JOB, then start the end-of-turn checks that waited for it."
  (let ((file (opencode--prettier-job-file job)))
    (when (eq (gethash file opencode--prettier-jobs) job)
      (remhash file opencode--prettier-jobs)
      (opencode--finished-editing-start))))

(defun opencode--prettier-advance (job)
  "Take the steps of JOB until it waits for a process or has nothing left to do.
A job with nothing left to do, or whose step failed, ends."
  (let ((stepped nil))
    (unwind-protect
        (progn
          (while (and (opencode--prettier-job-pending job) (not (opencode--prettier-job-busy job)))
            (opencode--prettier-step job))
          (setq stepped t))
      (unless (and stepped (opencode--prettier-job-busy job))
        (opencode--prettier-end job)))))

(defun opencode--prettier-resume (job function &rest arguments)
  "Continue JOB once the process it waited for ended.
Call FUNCTION with ARGUMENTS, then take the next steps of JOB.  This
runs from process sentinels and timers, for the service of JOB."
  (opencode-with-service (opencode--prettier-job-service job)
    (opencode-without-asking
      (with-demoted-errors "OpenCode: formatting an edited file failed: %S"
        (setf (opencode--prettier-job-busy job) nil)
        (condition-case err
            (apply function arguments)
          (error
           (opencode--prettier-end job)
           (signal (car err) (cdr err))))
        (opencode--prettier-advance job)))))

(defun opencode--prettier-enqueue (file root ranges)
  "Have the Prettier of package ROOT format FILE after an edit of line RANGES.
An edit made while the job of FILE runs joins it: the job takes its
next steps once its process ended."
  (let ((job (gethash file opencode--prettier-jobs))
        (new nil))
    (unless job
      (setq job (opencode--prettier-job-make :file file :root root)
            new t)
      (puthash file job opencode--prettier-jobs))
    (setf (opencode--prettier-job-service job) (opencode-current-service)
          (opencode--prettier-job-ranges job) (if (or (null ranges)
                                                      (eq (opencode--prettier-job-ranges job) 'all))
                                                  'all
                                                (append (opencode--prettier-job-ranges job) ranges))
          (opencode--prettier-job-pending job) t)
    (when new
      (opencode--prettier-advance job))))

(defun opencode--prettier-formatting-p (files)
  "Return non-nil when Prettier formats one of FILES."
  (seq-some (lambda (file) (gethash (expand-file-name file) opencode--prettier-jobs)) files))

(defun opencode-format-edited-file (file ranges)
  "Format FILE after an edit of line RANGES: with Prettier, else by indenting.
In a Node package whose Prettier has a configuration, Prettier formats
FILE in the background, Emacs indents it when Prettier has no parser for
it, and it is left alone when Prettier ignores it.  Elsewhere, Emacs
indents it."
  (when (file-exists-p file)
    (setq file (expand-file-name file))
    (if-let* ((root (and opencode-prettier
                         (not (file-remote-p file))
                         (opencode--prettier-package-root file))))
        (opencode--prettier-enqueue file root ranges)
      (opencode-indent-edited-file file ranges))))

;;;; Recording edits

(defvar-local opencode--files-edited-this-turn nil
  "Absolute names of the files the current turn edited, newest first.")

(defun opencode-tool-edited-files (tool input metadata)
  "Return (FILE . RANGES) for each file a finished TOOL call changed.
INPUT and METADATA are the call's; FILE is relative to the session.
A shell command's are the files the service reports it changed."
  (pcase tool
    ((or "edit" "patch" "shell")
     (seq-keep (lambda (entry)
                 (let-alist entry
                   (unless (equal .status "deleted")
                     (cons .file (and (stringp .patch)
                                      (mapcan #'cdr (opencode-diff->source-line-ranges .patch)))))))
               (alist-get 'files metadata)))
    ("write"
     (when-let* ((path (alist-get 'path input)))
       (list (list path))))))

(defun opencode--edits-tool-finished (overlay)
  "Run the edit hooks for the files the finished tool call of OVERLAY changed.
Only a live turn's calls count: a replayed transcript's never do; and
only the local files' sessions: another host's files are not here.  A
shell command's files are only checked when the turn ends: what it
wrote, a formatter's output among others, is not reformatted."
  (let ((data (opencode-block-data overlay)))
    (when (and (opencode-service-files-p)
               (equal (plist-get data :status) "completed")
               (eq opencode-session-status 'busy)
               (not opencode--replaying))
      (dolist (entry (opencode-tool-edited-files (plist-get data :tool) (plist-get data :input)
                                                 (plist-get data :metadata)))
        (when-let* ((file (opencode-resolve-file-reference (car entry))))
          (cl-pushnew file opencode--files-edited-this-turn :test #'equal)
          (dolist (function (unless (equal (plist-get data :tool) "shell") opencode-file-edited-functions))
            (with-demoted-errors "OpenCode: an edit hook failed: %S"
              (opencode-without-asking
                (funcall function file (cdr entry))))))))))

(add-hook 'opencode-blocks-finished-functions #'opencode--edits-tool-finished)

;;;; After the turn

(defvar opencode--finished-editing-current nil
  "Plist of the finished-editing run in progress, or nil.")

(defvar opencode--finished-editing-queue nil
  "Finished-editing runs waiting for the current one, oldest first.")

(defun opencode-report-diagnostic (report)
  "Pass REPORT, a string, back from the running finished-editing function."
  (unless opencode--finished-editing-current
    (error "`opencode-report-diagnostic' called outside a finished-editing function"))
  (when (and report (not (string-empty-p report)))
    (push report (plist-get opencode--finished-editing-current :reports))))

(defun opencode-hook-finished ()
  "Mark the running asynchronous finished-editing function as done."
  (let ((run opencode--finished-editing-current))
    (unless (and run (plist-get run :active))
      (error "`opencode-hook-finished' called without a running finished-editing function"))
    (plist-put run :active nil)
    (opencode--finished-editing-next)))

(defun opencode--finished-editing-start ()
  "Start the next queued finished-editing run unless one is in progress.
A run waits while Prettier formats one of its files, so that its checks
read the formatted text."
  (when (and (null opencode--finished-editing-current) opencode--finished-editing-queue
             (not (opencode--prettier-formatting-p
                   (plist-get (car opencode--finished-editing-queue) :files))))
    (setq opencode--finished-editing-current (pop opencode--finished-editing-queue))
    (opencode--finished-editing-next)))

(defun opencode--finished-editing-done (run)
  "Send the reports of finished RUN to its session, then start the next run."
  (let ((reports (reverse (plist-get run :reports)))
        (buffer (plist-get run :buffer)))
    (setq opencode--finished-editing-current nil)
    (when (and reports (buffer-live-p buffer))
      (with-current-buffer buffer
        (opencode-request
         'post (format "/api/session/%s/synthetic" opencode-session-id)
         :body `((text . ,(concat "Diagnostics were reported after editing files. "
                                  "Please fix any problems caused by your changes.\n\n"
                                  (string-join reports "\n\n")))
                 (description . "Diagnostics after editing")
                 (delivery . "queue")
                 (resume . t))))))
  (opencode--finished-editing-start))

(defun opencode--finished-editing-next ()
  "Run the next function of the current finished-editing run.
It runs in the run's session buffer, for that buffer's service: an
asynchronous function calls `opencode-hook-finished' from whatever it
waited for, such as a process sentinel."
  (let* ((run opencode--finished-editing-current)
         (buffer (plist-get run :buffer)))
    (if (not (buffer-live-p buffer))
        (progn (setq opencode--finished-editing-current nil)
               (opencode--finished-editing-start))
      (with-current-buffer buffer
        (opencode-with-service opencode--buffer-service
          (if-let* ((function (pop (plist-get run :functions))))
              (let ((result (condition-case err
                                (progn (plist-put run :active function)
                                       (opencode-without-asking
                                         (funcall function (plist-get run :files))))
                              (error
                               (message "OpenCode: %s failed: %s" function (error-message-string err))
                               nil))))
                (unless (eq result :opencode-async)
                  (when (and (eq opencode--finished-editing-current run)
                             (eq (plist-get run :active) function))
                    (plist-put run :active nil)
                    (opencode--finished-editing-next))))
            (opencode--finished-editing-done run)))))))

(defun opencode--edits-turn-ended (outcome)
  "Run the finished-editing functions over the files a turn with OUTCOME edited.
An interrupted turn keeps them for the next turn."
  (when (and opencode--files-edited-this-turn (not (eq outcome 'interrupted)))
    (let ((files (reverse opencode--files-edited-this-turn)))
      (setq opencode--files-edited-this-turn nil)
      (when opencode-files-finished-editing-functions
        (setq opencode--finished-editing-queue
              (append opencode--finished-editing-queue
                      (list (list :buffer (current-buffer) :files files
                                  :functions (copy-sequence opencode-files-finished-editing-functions)
                                  :reports nil :active nil))))
        (opencode--finished-editing-start)))))

(add-hook 'opencode-turn-ended-functions #'opencode--edits-turn-ended)

;;;; Flycheck

(declare-function flycheck-buffer "flycheck")
(declare-function flycheck-mode "flycheck" (&optional arg))
(declare-function flycheck-running-p "flycheck")
(declare-function flycheck-stop "flycheck")
(declare-function flycheck-error-column "flycheck" (err))
(declare-function flycheck-error-filename "flycheck" (err))
(declare-function flycheck-error-format-message-and-id "flycheck" (err &optional include-snippet))
(declare-function flycheck-error-level "flycheck" (err))
(declare-function flycheck-error-line "flycheck" (err))
(defvar flycheck-current-errors)
(defvar flycheck-mode)

(defun opencode--flycheck-report (file directory errors)
  "Return the errors and warnings of ERRORS in FILE, relative to DIRECTORY."
  (when-let* ((relevant (seq-filter (lambda (err) (memq (flycheck-error-level err) '(error warning)))
                                    errors)))
    (mapconcat (lambda (err)
                 (format "- %s:%d%s: %s: %s"
                         (file-relative-name (or (flycheck-error-filename err) file) directory)
                         (or (flycheck-error-line err) 1)
                         (if-let* ((column (flycheck-error-column err))) (format ":%d" column) "")
                         (flycheck-error-level err)
                         (flycheck-error-format-message-and-id err)))
               relevant "\n")))

(defun opencode--flycheck-file (file directory finish)
  "Check FILE with Flycheck, then call FINISH with its report or nil.
DIRECTORY shortens the file names in the report."
  (if-let* ((buffer (opencode-visit-edited-file file)))
      (with-current-buffer buffer
        (let ((was-enabled flycheck-mode)
              (done nil)
              after status)
          (cl-flet ((complete (report)
                      (unless done
                        (setq done t)
                        (remove-hook 'flycheck-after-syntax-check-hook after t)
                        (remove-hook 'flycheck-status-changed-functions status t)
                        (unless was-enabled (flycheck-mode -1))
                        ;; Killing the buffer now would break Flycheck's own cleanup.
                        (run-at-time 0 nil #'opencode-release-edited-file buffer)
                        (funcall finish report))))
            (setq after (lambda ()
                          (complete (opencode--flycheck-report file directory flycheck-current-errors)))
                  status (lambda (state)
                           (when (memq state '(no-checker errored interrupted suspicious))
                             (complete (unless (eq state 'no-checker)
                                         (format "- %s: warning: Flycheck ended with status `%s'"
                                                 (file-relative-name file directory) state))))))
            (unless flycheck-mode (flycheck-mode 1))
            (when (flycheck-running-p) (flycheck-stop))
            (add-hook 'flycheck-after-syntax-check-hook after nil t)
            (add-hook 'flycheck-status-changed-functions status nil t)
            (flycheck-buffer))))
    (funcall finish nil)))

(defun opencode-flycheck-edited-files (files)
  "Check FILES with Flycheck and report their errors and warnings."
  (when (and files (require 'flycheck nil t))
    (let ((directory default-directory)
          (remaining (length files)))
      (dolist (file files)
        (opencode--flycheck-file file directory
                                 (lambda (report)
                                   (when report (opencode-report-diagnostic report))
                                   (when (zerop (cl-decf remaining))
                                     (opencode-hook-finished)))))
      :opencode-async)))

;;;; Session roots

(defun opencode-session-roots ()
  "Return the directories of the live session buffers of this host's files."
  (delete-dups
   (seq-keep (lambda (buffer)
               (with-current-buffer buffer
                 (and (derived-mode-p 'opencode-session-mode)
                      (opencode-service-files-p (or opencode--buffer-service opencode--local-service))
                      default-directory)))
             (buffer-list))))

(defvar opencode--session-roots-timer nil
  "Timer reporting the session roots once buffer changes settle.")

(defun opencode--session-roots-changed ()
  "Report the session roots once the current command finishes."
  (when opencode-session-roots-functions
    (unless (timerp opencode--session-roots-timer)
      (setq opencode--session-roots-timer
            (run-at-time 0 nil (lambda ()
                                 (setq opencode--session-roots-timer nil)
                                 (run-hook-with-args 'opencode-session-roots-functions
                                                     (opencode-session-roots))))))))

(defun opencode--session-roots-setup ()
  "Report the session roots now and when this session buffer is killed."
  (add-hook 'kill-buffer-hook #'opencode--session-roots-changed nil t)
  (opencode--session-roots-changed))

(add-hook 'opencode-session-mode-hook #'opencode--session-roots-setup)

(provide 'opencode-edits)
;;; opencode-edits.el ends here
