;;; opencode-common.el --- Shared definitions for opencode.el  -*- lexical-binding: t; -*-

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

;; Customization groups, faces and small helpers shared by every module.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'project)
(require 'subr-x)

(declare-function w32-read-registry "w32fns.c" (root key name))

(defgroup opencode nil
  "Emacs client for the OpenCode 2 server."
  :group 'applications
  :prefix "opencode-")

(defgroup opencode-faces nil
  "Faces of the OpenCode client."
  :group 'opencode)

;;;; Faces

(defface opencode-request-margin-highlight
  '((t :inherit outline-1 :height reset))
  "Margin of user requests."
  :group 'opencode-faces)

(defface opencode-reasoning-margin-highlight
  '((t :inherit outline-2 :height reset))
  "Margin of reasoning blocks."
  :group 'opencode-faces)

(defface opencode-tool-margin-highlight
  '((t :inherit outline-5 :height reset))
  "Margin of tool call blocks."
  :group 'opencode-faces)

(defface opencode-tool-running-margin
  '((t :inherit outline-8 :height reset))
  "Margin and summary box of running tool calls."
  :group 'opencode-faces)

(defface opencode-attention
  '((t :inherit warning))
  "Anything waiting on the user: permissions, questions, withheld progress updates."
  :group 'opencode-faces)

(defface opencode-prompt
  '((t :inherit default))
  "Text typed at the session prompt."
  :group 'opencode-faces)

(defface opencode-notice
  '((t :inherit shadow))
  "Transcript notices such as agent switches and instruction updates."
  :group 'opencode-faces)

(defface opencode-progress-update
  '((t :inherit opencode-notice :slant italic))
  "Label heading a progress update, of which the transcript shows a summary.
Dimmed as a notice is, and slanted as the summary of where a session
stands is: it tells about the text under it, and the conversation
itself does not hold it."
  :group 'opencode-faces)

(defface opencode-disclosure
  '((t :family "JuliaMono"))
  "Font of the collapsible block arrows, independent of their status color.
The arrows are absent from many programming fonts; naming a font that has
them avoids an expensive fallback search on every redisplay."
  :group 'opencode-faces)

;;;; Services

;; Emacs may talk to several OpenCode services: the local one, which
;; it finds and starts, and remote ones, registered by name with
;; `opencode-service-register', such as another host's reached through
;; a tunnel.  What a module keeps per service, its registry, event
;; stream, catalogs, session buffers, is declared with
;; `opencode-defvar-service' and read with `opencode-sv'.  The local
;; service keeps it in the variables themselves, as before services
;; existed, so that code and tests reading them see the local
;; service's; a remote service keeps it in a table of its own.  Which
;; service code works for is `opencode-current-service': the one bound
;; by `opencode-with-service', which every timer, callback and event
;; handler run for a service binds, else the current buffer's, which
;; session buffers of remote services set, else the local service.

(cl-defstruct (opencode-svc (:constructor opencode-svc--make)
                            (:copier nil))
  "An OpenCode service Emacs talks to.
Its state lives apart (`opencode--service-states'), so that the object
prints in proportion to itself wherever it goes."
  (name nil :documentation "Its name: \"local\", or the name it was registered under.")
  (label nil :documentation "How buffers and messages name it, or nil for the local service.")
  (remote nil :documentation "Non-nil for a service registered by name, which Emacs never starts.")
  (connect nil :documentation "Function of (CALLBACK ERRBACK) calling CALLBACK with a connection plist.")
  (files nil :documentation "Non-nil when the files its sessions name are this host's files.")
  (closed nil :documentation "Non-nil once unregistered, until registered again."))

(defvar opencode--local-service
  (opencode-svc--make :name "local" :files t)
  "The local service, which Emacs finds through its registration and starts.")

(defvar opencode--services (make-hash-table :test #'equal)
  "The remote services, by name, registered or closed since.")

(defvar opencode--service-states (make-hash-table :test #'equal)
  "The state of each remote service, by name: a hash table of variables.")

(defvar opencode--service-variables nil
  "Variables kept per service, as (SYMBOL . INIT), INIT making a fresh value.")

(defvar opencode--service nil
  "The service bound for the code running, or nil; see `opencode-current-service'.")

(defvar-local opencode--buffer-service nil
  "The remote service of this session buffer, or nil for the local service.")
(put 'opencode--buffer-service 'permanent-local t)

(defmacro opencode-defvar-service (symbol value &optional docstring)
  "Define SYMBOL as a variable kept per service, VALUE the initial value of each.
DOCSTRING documents it.  The variable holds the local service's value;
`opencode-sv' reads the current service's."
  (declare (indent defun) (doc-string 3))
  `(progn
     (defvar ,symbol ,value ,docstring)
     (setf (alist-get ',symbol opencode--service-variables) (lambda () ,value))
     ',symbol))

(defun opencode-current-service ()
  "Return the service the running code works for.
That is the service `opencode-with-service' bound, else the current
buffer's when it is a session buffer of a remote service, else the
local service."
  (or opencode--service opencode--buffer-service opencode--local-service))

(defsubst opencode--remote-service ()
  "Return the current service when it is remote, else nil."
  (let ((service (or opencode--service opencode--buffer-service)))
    (and service (opencode-svc-remote service) service)))

(defun opencode-service-remote-p (&optional service)
  "Return non-nil when SERVICE, the current service by default, is remote."
  (opencode-svc-remote (or service (opencode-current-service))))

(defun opencode-service-label (&optional service)
  "Return how views name SERVICE, the current one by default.
Nil for the local service, which views name nowhere."
  (let ((service (or service (opencode-current-service))))
    (and (opencode-svc-remote service)
         (or (opencode-svc-label service) (opencode-svc-name service)))))

(defun opencode-service-get (name)
  "Return the service called NAME, \"local\" or a registered one, or nil."
  (if (member name '(nil "local"))
      opencode--local-service
    (gethash name opencode--services)))

(defun opencode-services ()
  "Return the services: the local one, then the remote ones registered."
  (cons opencode--local-service
        (seq-remove #'opencode-svc-closed (hash-table-values opencode--services))))

(defun opencode-service-files-p (&optional service)
  "Return non-nil when the files SERVICE's sessions name are this host's.
SERVICE is the current one by default.  The files of a remote service
are its host's, unless it was registered saying otherwise: Emacs
neither visits nor processes them."
  (opencode-svc-files (or service (opencode-current-service))))

(defmacro opencode-with-service (service &rest body)
  "Run BODY for SERVICE, a service object, or nil for the local service.
Timers, callbacks and event handlers run for a service bind it so,
whatever buffer is current when they run."
  (declare (indent 1) (debug t))
  `(let ((opencode--service (or ,service opencode--local-service)))
     ,@body))

(defun opencode-call-with-service (service function &rest arguments)
  "Call FUNCTION with ARGUMENTS for SERVICE.
SERVICE is a service object, or nil for the local one.  For packages
compiled without `opencode-with-service'."
  (opencode-with-service service
    (apply function arguments)))

(defun opencode--service-state (service)
  "Return the table of the variables of remote SERVICE, made on first use."
  (let ((name (opencode-svc-name service)))
    (or (gethash name opencode--service-states)
        (puthash name (make-hash-table :test #'eq) opencode--service-states))))

(defun opencode--sv (symbol)
  "Return the current service's value of SYMBOL, a variable kept per service."
  (if-let* ((service (opencode--remote-service)))
      (let* ((state (opencode--service-state service))
             (value (gethash symbol state 'opencode--unset)))
        (if (eq value 'opencode--unset)
            (puthash symbol (funcall (or (alist-get symbol opencode--service-variables)
                                         (error "%s is not kept per service" symbol)))
                     state)
          value))
    (symbol-value symbol)))

(defun opencode--sv-set (symbol value)
  "Set the current service's value of SYMBOL, kept per service, to VALUE."
  (if-let* ((service (opencode--remote-service)))
      (puthash symbol value (opencode--service-state service))
    (set symbol value)))

(gv-define-simple-setter opencode--sv opencode--sv-set)

(defmacro opencode-sv (symbol)
  "Return the current service's value of SYMBOL, a variable kept per service.
A place: `setf', `push' and `cl-incf' set it."
  `(opencode--sv ',symbol))

(defun opencode--timer-arguments ()
  "Return the arguments telling a timer's function the current service.
Nil for the local service, whose functions take none, as before
services existed; the remote service otherwise.  Functions run by such
timers take it as their last optional argument and bind it."
  (when-let* ((service (opencode--remote-service)))
    (list service)))

(defun opencode--service-reset (service)
  "Forget the state of remote SERVICE, for one registered anew under its name."
  (remhash (opencode-svc-name service) opencode--service-states))

;;;; Shared state

(opencode-defvar-service opencode-session-buffers (make-hash-table :test #'equal)
  "Session IDs mapped to their live session buffers.")

(defvar opencode-session-buffer-functions nil
  "Functions called with a session ID after its buffer registration changes.
They run in the session buffer, after it is registered or unregistered.")

(defvar-local opencode-session-id nil
  "ID of the session shown in this buffer.")

(defvar opencode-alerted-sessions nil
  "Session infos that went idle while not displayed, newest first.")

(defvar opencode-last-session-buffer nil
  "Session buffer most recently selected.")

(defmacro opencode-with-session-buffer (session-id &rest body)
  "Run BODY in the live session buffer of SESSION-ID, if any."
  (declare (indent 1) (debug t))
  (let ((buffer (make-symbol "buffer")))
    `(when-let* ((,buffer (gethash ,session-id (opencode-sv opencode-session-buffers)))
                 ((buffer-live-p ,buffer)))
       (with-current-buffer ,buffer
         ,@body))))

;;;; Key hints

(defcustom opencode-command-keys-function nil
  "Function returning the keys that run a command, for hints, or nil.
It is called with the command, a symbol, in the buffer the hint is
about, and returns the keys as a string in `key-description' form, such
as \"C-\\=' A\", or nil when it binds none.  opencode.el binds few keys
of its own and leaves its commands to packages such as drover, which
set this so that hints name their keys, as in \"OpenCode question
pending; C-\\=' A answers it\".  When this is nil or returns nil,
`substitute-command-keys' finds the keys in the current keymaps, or,
when none runs the command, gives \\[execute-extended-command] followed
by its name."
  :type '(choice (const :tag "Keymaps only" nil) function)
  :group 'opencode)

(defun opencode-command-keys (command &optional keymap)
  "Return the keys that run COMMAND, as a string for a hint to the user.
`opencode-command-keys-function' is asked first; else the keys come from
KEYMAP, a variable holding a keymap, when given, or from the current
buffer's keymaps, as `substitute-command-keys' finds them, which gives
\\[execute-extended-command] followed by its name when no key runs it.
Every hint naming a command goes through here."
  (let ((keys (and opencode-command-keys-function
                   (funcall opencode-command-keys-function command))))
    (if (and (stringp keys) (not (string-empty-p keys)))
        (if (get-text-property 0 'face keys)
            keys
          (propertize keys 'face 'help-key-binding))
      (substitute-command-keys
       (format "%s\\[%s]" (if keymap (format "\\<%s>" keymap) "") command)))))

;;;; Helpers

(defun opencode--upcase-drive (name)
  "Return file NAME with a Windows drive letter upcased."
  (if (and (memq system-type '(windows-nt ms-dos))
           (string-match-p "\\`[a-z]:" name))
      (concat (upcase (substring name 0 1)) (substring name 1))
    name))

(defvar opencode--network-drives nil
  "Cons (TIME . DRIVES) of the network drives read at TIME.
See `opencode--network-drives'.")

(defun opencode--network-drives ()
  "Return the user's mapped network drives as ((SHARE . ROOT) ...).
SHARE is a share's UNC name as a directory, //HOST/SHARE/, and ROOT the
root of the drive mapped to it, such as Z:/.  Windows keeps the
mappings in the registry, read at most once a minute.  A drive is not
probed: a disconnected share would stall the request, and neither of
its names reaches it until it reconnects."
  (unless (and opencode--network-drives
               (< (- (float-time) (car opencode--network-drives)) 60))
    (setq opencode--network-drives
          (cons (float-time)
                (and (fboundp 'w32-read-registry)
                     (seq-keep (lambda (letter)
                                 (when-let* ((remote (ignore-errors
                                                       (w32-read-registry
                                                        'HKCU (format "Network\\%c" letter) "RemotePath")))
                                             ((stringp remote)))
                                   (cons (file-name-as-directory (string-replace "\\" "/" remote))
                                         (format "%c:/" letter))))
                               (number-sequence ?A ?Z))))))
  (cdr opencode--network-drives))

(defun opencode--mapped-drive-name (name)
  "Return directory NAME through the drive its network share is mapped to, if any."
  (or (and (memq system-type '(windows-nt ms-dos))
           (string-prefix-p "//" name)
           (seq-some (lambda (drive)
                       (when (string-prefix-p (car drive) name t)
                         (concat (cdr drive) (substring name (length (car drive))))))
                     (opencode--network-drives)))
      name))

(defvar opencode--directory-names (make-hash-table :test #'equal)
  "Directory names mapped to (TIME . NORMALIZED), as last resolved.
Absolute names are keyed as given, relative ones once expanded.")

(defconst opencode--directory-name-ttl 5
  "Seconds a directory name resolved by `opencode-normalize-directory' is reused.
Lists of thousands of sessions name a few directories, several times
per session at every redisplay, and resolving the symbolic links of one
costs a file system call per component.  A link changed meanwhile is
seen once this passes.")

(defvar-local opencode-session-location nil
  "The directory of this buffer's session, as its remote service spells it.
Nil in the session buffers of the local service, whose
`default-directory' is their session's directory; a remote service's
directories are its host's, so its session buffers are in this host's
home and keep their session's here.")

(defun opencode-location ()
  "Return the directory requests made here are scoped to, or nil.
For the local service, `default-directory'.  For a remote one, the
directory of the current buffer's session when it is one of that
service's session buffers, else nil: this host's directories mean
nothing to another host's service."
  (if-let* ((service (opencode--remote-service)))
      (and (eq opencode--buffer-service service) opencode-session-location)
    default-directory))

(defun opencode--remote-directory (directory)
  "Return DIRECTORY, a remote service's, as a directory name as it spells it.
Nothing is resolved: the directory is that service's host's.
Backslashes become slashes and a drive letter is upcased, as OpenCode
spells directories on Windows."
  (let ((name (string-replace "\\" "/" directory)))
    (when (string-match-p "\\`[a-z]:" name)
      (setq name (concat (upcase (substring name 0 1)) (substring name 1))))
    (if (string-suffix-p "/" name) name (concat name "/"))))

(defun opencode-normalize-directory (directory)
  "Return DIRECTORY as a canonical absolute directory name.
Symbolic links are resolved, so one project reached through two paths
maps to one location.  On Windows a network share is named by the drive
mapped to it, as a link to the drive resolves, and the drive letter is
upcased, as the server spells it: it keys locations by the exact string
it receives.  A name resolved in the last `opencode--directory-name-ttl'
seconds is not resolved again.  For a remote service, the directory is
its host's, only spelled as that service spells it (see
`opencode--remote-directory')."
  (if (opencode--remote-service)
      (opencode--remote-directory directory)
    (opencode--normalize-local-directory directory)))

(defun opencode--normalize-local-directory (directory)
  "Return local DIRECTORY normalized, as `opencode-normalize-directory' says."
  (let* ((name (if (file-name-absolute-p directory) directory (expand-file-name directory)))
         (now (float-time))
         (known (gethash name opencode--directory-names)))
    (if (and known (< (abs (- now (car known))) opencode--directory-name-ttl))
        (cdr known)
      (let ((normalized (opencode--upcase-drive
                         (opencode--mapped-drive-name
                          (file-name-as-directory (file-truename (expand-file-name name)))))))
        ;; Directories visited once would otherwise accumulate.
        (when (> (hash-table-count opencode--directory-names) 1000)
          (clrhash opencode--directory-names))
        (puthash name (cons now normalized) opencode--directory-names)
        normalized))))

(defun opencode-directory-name (directory)
  "Return DIRECTORY as the server names it: normalized, with no trailing slash.
On Windows `directory-file-name' lowercases the drive letter again, so
it is upcased after it; otherwise one directory would be two locations."
  (if (opencode--remote-service)
      (let ((name (opencode--remote-directory directory)))
        (if (string-match-p "\\`\\(?:[A-Z]:\\)?/\\'" name) name (substring name 0 -1)))
    (opencode--upcase-drive (directory-file-name (opencode-normalize-directory directory)))))

(defun opencode-same-directory-p (a b)
  "Return non-nil when directory names A and B name the same directory."
  (and a b
       (string= (directory-file-name (opencode-normalize-directory a))
                (directory-file-name (opencode-normalize-directory b)))))

(defvar-local opencode--project-cache nil
  "Hash table of project roots by directory, for this buffer.
File references are resolved on every streamed chunk; walking the
parents of a directory each time to find its project was measurable.")

(defun opencode-project-directory (&optional directory)
  "Return the project root of DIRECTORY, else DIRECTORY itself.
A remote service's directory is its own root: its host's files are not here."
  (if (opencode--remote-service)
      (opencode-normalize-directory (or directory (opencode-location) "/"))
    (opencode--local-project-directory directory)))

(defun opencode--local-project-directory (directory)
  "Return the project root of local DIRECTORY, else DIRECTORY itself."
  (let* ((directory (or directory default-directory))
         (cache (or opencode--project-cache
                    (setq opencode--project-cache (make-hash-table :test #'equal)))))
    (or (gethash directory cache)
        (puthash directory
                 (let ((default-directory directory))
                   (opencode-normalize-directory
                    (if-let* ((project (project-current)))
                        (project-root project)
                      default-directory)))
                 cache))))

(defvar opencode--project-keys (make-hash-table :test #'equal)
  "Directories mapped to (TIME . KEY), their project keys as last read.")

(defun opencode--native-file-name (file)
  "Return FILE as Emacs names it on this system.
On Windows, MSYS's /c/... is c:/..., as MSYS2's Git writes the files
naming a linked worktree's Git directory."
  (if (and (eq system-type 'windows-nt)
           (string-match "\\`/\\([a-zA-Z]\\)\\(/\\|\\'\\)" file))
      (concat (match-string 1 file) ":/" (substring file (match-end 0)))
    file))

(defun opencode--git-main-checkout (directory)
  "Return the main checkout of the Git repository of DIRECTORY, or nil.
It is read from the files Git keeps, without running Git: a linked
worktree's .git file names its Git directory, whose commondir names the
repository's.  A repository whose common directory is not a checkout's
.git, as a bare one or a submodule's, is named by that directory."
  (when-let* ((root (locate-dominating-file directory ".git"))
              (dotgit (expand-file-name ".git" root)))
    (if (file-directory-p dotgit)
        (file-name-as-directory (expand-file-name root))
      (when-let* ((gitdir (with-temp-buffer
                            (insert-file-contents dotgit nil 0 4096)
                            (when (re-search-forward "^gitdir: *\\(.+?\\) *$" nil t)
                              (expand-file-name (opencode--native-file-name (match-string 1)) root))))
                  (common (directory-file-name
                           (let ((file (expand-file-name "commondir" gitdir)))
                             (if (file-readable-p file)
                                 (with-temp-buffer
                                   (insert-file-contents file nil 0 4096)
                                   (expand-file-name (opencode--native-file-name (string-trim (buffer-string)))
                                                     gitdir))
                               gitdir)))))
        (file-name-as-directory
         (if (equal (file-name-nondirectory common) ".git") (file-name-directory common) common))))))

(defun opencode-project-key (&optional directory)
  "Return the key of the project of DIRECTORY, by which choices made there are kept.
DIRECTORY defaults to the current location.  For the local service, it
is the main checkout of DIRECTORY's Git repository, normalized, which
the repository's linked worktrees share; outside Git, its project root
\(see `opencode-project-directory').  For a remote service, its name and
DIRECTORY as it spells it: its host's files are not here.  A key read in
the last `opencode--directory-name-ttl' seconds is not read again."
  (if-let* ((service (opencode--remote-service)))
      (concat (opencode-svc-name service) ":"
              (opencode-normalize-directory (or directory (opencode-location) "/")))
    (let* ((directory (opencode-normalize-directory (or directory default-directory)))
           (now (float-time))
           (known (gethash directory opencode--project-keys)))
      (if (and known (< (abs (- now (car known))) opencode--directory-name-ttl))
          (cdr known)
        (let ((key (opencode-normalize-directory
                    (or (ignore-errors (opencode--git-main-checkout directory))
                        (opencode--local-project-directory directory)))))
          (when (> (hash-table-count opencode--project-keys) 1000)
            (clrhash opencode--project-keys))
          (puthash directory (cons now key) opencode--project-keys)
          key)))))

(defun opencode-time-seconds (milliseconds)
  "Return epoch MILLISECONDS as a float number of seconds, or nil."
  (and (numberp milliseconds) (/ milliseconds 1000.0)))

(defun opencode-time-ago (milliseconds)
  "Return the seconds elapsed since epoch MILLISECONDS, or nil."
  (when-let* ((seconds (opencode-time-seconds milliseconds)))
    (- (float-time) seconds)))

(defun opencode-context-size (tokens)
  "Return the context size TOKENS report, or nil when they report no usage.
TOKENS is a token usage alist, as an assistant message or the end of a
step has it.  The context is everything the next request sends again:
the prompt, read from the cache, written to it or not, and the answer,
reasoning included."
  (when tokens
    (let-alist tokens
      (let ((total (+ (or .input 0) (or .output 0) (or .reasoning 0)
                      (or .cache.read 0) (or .cache.write 0))))
        (and (> total 0) total)))))

(defun opencode-format-time-ago (seconds)
  "Format SECONDS as a human readable duration, or \"-\" when nil."
  (declare (obsolete opencode-format-duration "2.1.0"))
  (if seconds (seconds-to-string seconds) "-"))

(defun opencode-annotated-completion (prompt candidates)
  "Read one of CANDIDATES with PROMPT and return its value.
CANDIDATES is a list of (NAME VALUE ANNOTATION SORT-KEY PREFIX); all but
NAME and VALUE are optional.  ANNOTATION follows NAME, aligned with the
other annotations, and PREFIX, such as an icon, precedes it; neither is
matched against the input.  Candidates with a SORT-KEY are presented in
ascending key order.  A NAME given more than once is followed by <2>,
<3> and so on after its first occurrence, in that order, so that every
candidate can be chosen."
  (if (null candidates)
      (progn (message "%sNo completion candidates" prompt) nil)
    (let* ((sorted (seq-some #'cadddr candidates))
           (candidates (if sorted
                           (sort candidates :key (lambda (candidate)
                                                   (or (nth 3 candidate) most-positive-fixnum)))
                         candidates))
           (seen (make-hash-table :test #'equal))
           (names (mapcar (lambda (candidate)
                            (let* ((name (car candidate))
                                   (count (cl-incf (gethash name seen 0))))
                              (if (= count 1) name (format "%s<%d>" name count))))
                          candidates))
           (width (seq-max (mapcar #'string-width names)))
           ;; Keyed by name: completion styles may return copies of the strings.
           (values (make-hash-table :test #'equal))
           (affixes (make-hash-table :test #'equal))
           (keys (make-hash-table :test #'equal)))
      (cl-loop for name in names
               for (_ value annotation sort-key prefix) in candidates
               do (puthash name value values)
               (puthash name sort-key keys)
               (puthash name
                        (list (or prefix "")
                              (let ((suffix (concat (make-string (+ 4 (- width (string-width name))) ?\s)
                                                    (or annotation ""))))
                                (add-face-text-property 0 (length suffix) 'completions-annotations t suffix)
                                suffix))
                        affixes))
      (let ((completion-extra-properties
             `(:affixation-function
               ,(lambda (strings)
                  (mapcar (lambda (string) (cons string (gethash string affixes '("" ""))))
                          strings))
               :display-sort-function
               ,(when sorted
                  (lambda (strings)
                    (sort strings :key (lambda (string)
                                         (or (gethash string keys) most-positive-fixnum))))))))
        (gethash (completing-read prompt names nil t) values)))))

(defun opencode-buffer-active-p (buffer)
  "Return non-nil when BUFFER is shown in the selected window of a focused frame."
  (and buffer
       (eq buffer (window-buffer (selected-window)))
       (frame-focus-state (window-frame (selected-window)))))

(defvar opencode--display-paths (make-hash-table :test #'equal)
  "Cache of `opencode-relative-path-for-display', keyed by (ROOT . FILE).
Comparing true names stats every directory of both, and a transcript
names the same files again and again.")

(defun opencode-relative-path-for-display (file)
  "Return FILE relative to the current project root when inside it.
For a remote service, FILE is its host's: it is made relative to its
session's directory as a string, without the file system."
  (cond
   ((null file) nil)
   ((opencode--remote-service)
    (let ((root (opencode-project-directory))
          (name (string-replace "\\" "/" file)))
      (if (and (stringp root) (string-prefix-p root name (string-match-p "\\`[A-Z]:" root))
               (> (length name) (length root)))
          (substring name (length root))
        file)))
   (t
    (let* ((root (opencode-project-directory))
           (key (cons root file)))
      (or (gethash key opencode--display-paths)
          (progn
            ;; Bounded: a long-lived Emacs sees many files.
            (when (> (hash-table-count opencode--display-paths) 4096)
              (clrhash opencode--display-paths))
            (puthash key
                     (if (and (file-name-absolute-p file) (file-in-directory-p file root))
                         (file-relative-name file root)
                       file)
                     opencode--display-paths)))))))

(defun opencode-resolve-file-reference (file)
  "Return the absolute name of existing regular FILE, else nil.
Relative names are tried against the project root and `default-directory'.
The name is as `expand-file-name' spells it, so that a file has one name
however FILE spelled it: Windows names come with either slash and either
case of the drive letter.
A remote service's files are its host's: none resolves here."
  (when (and (stringp file) (not (string-empty-p file)) (opencode-service-files-p))
    (seq-find (lambda (candidate)
                (and candidate (file-regular-p candidate)))
              (delete-dups
               (list (and (file-name-absolute-p file) (expand-file-name file))
                     (expand-file-name file (opencode-project-directory))
                     (expand-file-name file default-directory))))))

(defun opencode-terminal-text (text)
  "Return TEXT as a terminal leaves it on screen.
CRLF line ends, which Windows programs print, become LF, and a carriage
return within a line, as in a progress display, writes over that line
from its start."
  (if (not (string-search "\r" text))
      text
    (mapconcat (lambda (line)
                 (let ((shown ""))
                   (dolist (segment (split-string line "\r"))
                     (setq shown (concat segment (when (> (length shown) (length segment))
                                                   (substring shown (length segment))))))
                   shown))
               (split-string (replace-regexp-in-string "\r+\n" "\n" text) "\n")
               "\n")))

(defun opencode-fenced-block (text language)
  "Return TEXT in a LANGUAGE fence longer than any backtick run in TEXT.
TEXT is shown as a terminal would show it; see `opencode-terminal-text'."
  (let ((text (opencode-terminal-text text))
        (length 3)
        (start 0))
    (while (string-match "`+" text start)
      (setq length (max length (1+ (- (match-end 0) (match-beginning 0))))
            start (match-end 0)))
    (let ((fence (make-string length ?`)))
      (concat fence (or language "") "\n" text
              (unless (string-suffix-p "\n" text) "\n")
              fence))))

(defun opencode-content-text (content)
  "Join the text items of tool or message CONTENT, a list of content alists."
  (let ((texts (delq nil (mapcar (lambda (item)
                                   (when (equal (alist-get 'type item) "text")
                                     (alist-get 'text item)))
                                 content))))
    (when texts (string-join texts "\n"))))

(defvar opencode--id-last-time 0
  "Millisecond timestamp of the last generated identifier.")

(defvar opencode--id-counter 0
  "Identifiers generated within `opencode--id-last-time'.")

(defun opencode-generate-id (prefix)
  "Return a new ascending OpenCode identifier starting with PREFIX.
Same layout as the server's: 12 hex digits of millisecond time times
4096 plus a per-millisecond counter, then 14 random base62 characters.
Generating message IDs locally lets a client recognize the echo of its
own prompts on the event stream."
  (let ((now (truncate (* 1000 (float-time)))))
    (if (= now opencode--id-last-time)
        (cl-incf opencode--id-counter)
      (setq opencode--id-last-time now
            opencode--id-counter 1))
    (let ((chars "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"))
      (concat prefix
              ;; The server keeps the low 48 bits.
              (format "%012x" (logand (+ (* now 4096) opencode--id-counter) #xFFFFFFFFFFFF))
              (apply #'string
                     (cl-loop repeat 14 collect (aref chars (random 62))))))))

(defun opencode-identifier-time (id &optional now)
  "Return the creation time, in float seconds, of ascending identifier ID, or nil.
ID has the layout `opencode-generate-id' describes, as the service's
permission and form IDs do.  Its 48 bits wrap every 2^36 milliseconds,
about 795 days, so the time is the one closest to NOW, the current
time by default.  Session IDs descend and do not qualify."
  (when (and (stringp id)
             (string-match "\\`[a-z]+_\\([0-9a-f]\\{12\\}\\)[0-9A-Za-z]\\{14\\}\\'" id))
    (let* ((value (string-to-number (match-string 1 id) 16))
           (period (ash 1 48))
           (now (* 4096 (truncate (* 1000 (or now (float-time))))))
           (candidate (+ (* (/ now period) period) value)))
      (cond ((> (- candidate now) (/ period 2)) (cl-decf candidate period))
            ((> (- now candidate) (/ period 2)) (cl-incf candidate period)))
      (/ (/ candidate 4096) 1000.0))))

(provide 'opencode-common)
;;; opencode-common.el ends here
