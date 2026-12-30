;;; opencode-permission.el --- Permission requests  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  nineluj
;; Copyright (C) 2026  Valentin Leon

;; Author: nineluj <code@nineluj.com>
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

;; A permission request names the tool call that asked, so it marks that
;; call's block in the attention face, with why it asks: the message of
;; the plugin that asked, else the rule asking and the resource it
;; matched, else the readable action.  Expanding it shows the asking rules
;; first, then the operation and its context.  A call a code mode program
;; makes asks from the program's block, whose child block for that call
;; then waits, showing the call as its tool would show it called directly.
;; The transient holds a one-line command or action, why it asks, and its
;; controls.
;; A request whose block has not arrived yet prints a fallback line that
;; the block replaces.  The transient
;; accepts once (o), always (a, showing the patterns saved), rejects (n),
;; rejects with feedback and continues (f),
;; or hands the task off to another primary agent (h): the session
;; switches agent, a synthetic message tells the model, and the pending
;; call is accepted once, so the turn continues with its context intact.
;;
;; A shell command and its execution details are literal text, not
;; Markdown.

;;; Code:

(require 'opencode-blocks)
(require 'opencode-changes)
(require 'opencode-common)
(require 'opencode-events)
(require 'opencode-http)
(require 'opencode-requests)
(require 'opencode-session)
(require 'transient)

(defvar-local opencode-pending-permissions nil
  "Permission requests of this session awaiting an answer, oldest first.
Each is a plist (:id :action :resources :save :metadata :source :reasons
:message :title :prompt :why :input :marker), :input being that of the
asking call once known (see `opencode-permission-call-input'), :why the
line saying why it asks (see `opencode-permission-why').")

(defvar opencode-permission-replied-functions nil
  "Functions called once the service took an answer to a permission given here.
Each receives the request, a plist of `opencode-pending-permissions',
the decision, `once', `always' or `reject', and the message sent with
it, or nil.  It runs in the session's buffer.  Answers given in other
clients are not reported.")

(defvar opencode--active-permission nil
  "Plist (:buffer :id) of the permission shown or suspended in the transient.")

;;;; Titles

(defun opencode--permission-path (path)
  "Return PATH for display: relative inside the session directory, else abbreviated.
A remote service's path is its host's, made relative as a string."
  (when (and path (not (string-empty-p path)) (not (opencode-service-files-p)))
    (setq path (let ((relative (opencode-relative-path-for-display path)))
                 (if (equal relative "") "." relative))))
  (when (and path (not (string-empty-p path)) (opencode-service-files-p))
    (let* ((expanded (expand-file-name path))
           (relative (file-relative-name expanded default-directory)))
      (if (string-prefix-p ".." relative)
          (abbreviate-file-name expanded)
        (if (string= relative "") "." relative)))))

(defun opencode-permission-command-summary (command)
  "Return COMMAND's first line, with an ellipsis when more lines follow."
  (let ((lines (split-string (string-trim command) "\n")))
    (if (cdr lines)
        (concat (string-trim-right (car lines)) " …")
      (car lines))))

(defun opencode--permission-nested-p (action tool)
  "Return non-nil when a request for ACTION from a call of TOOL is for another call.
A code mode program asks, from its execute call, for each call it makes,
under that call's tool name."
  (and (equal tool "execute") (not (equal action "execute"))))

(defun opencode--permission-program-input (data action)
  "Return the input of the last running call of tool ACTION in the program of block DATA."
  (alist-get 'input (seq-find (lambda (call)
                                (and (equal (alist-get 'status call) "running")
                                     (equal (opencode-execute-call-name (alist-get 'tool call)) action)))
                              (reverse (opencode-execute-calls (plist-get data :metadata))))))

(defun opencode-permission-call-input (action metadata data)
  "Return the input of the call asking for ACTION with METADATA, nil when unknown.
DATA is that of the asking block, nil when it is not shown.  A call made
by a code mode program has its own input, not that of the program's
block: an MCP tool sends it in METADATA, and the program's block lists
it among its calls."
  (if (and data (not (opencode--permission-nested-p action (plist-get data :tool))))
      (plist-get data :input)
    (or (alist-get 'input metadata)
        (and data (opencode--permission-program-input data action)))))

(defun opencode--permission-input (action metadata source)
  "Return the input of the call named by SOURCE asking for ACTION with METADATA."
  (opencode-permission-call-input action metadata
                                  (when-let* ((id (alist-get 'id source))
                                              (overlay (opencode-block id)))
                                    (opencode-block-data overlay))))

(defun opencode-permission-title (action resources metadata input)
  "Return the title of a permission request for ACTION on RESOURCES.
METADATA comes with the request; INPUT is the asking tool call's input."
  (let ((first (car resources)))
    (let-alist metadata
      (pcase action
        ("shell"
         (format "Run %s" (opencode-permission-command-summary
                           (or .command (alist-get 'command input) (string-join resources " ")))))
        ("edit" (format "Edit %s" (opencode--permission-path (or (alist-get 'path input) first ""))))
        ("read" (format "Read %s" (opencode--permission-path (or (alist-get 'path input) first ""))))
        ((or "glob" "grep") (format "%s %S" (capitalize action) (or (alist-get 'pattern input) first "")))
        ("webfetch" (format "Fetch %s" (or (alist-get 'url input) first "")))
        ("websearch" (format "Web search %S" (or (alist-get 'query input) first "")))
        ("subagent" (format "Run the %s subagent" (or (alist-get 'agent input) first "?")))
        ("external_directory"
         (format "Access the external directory %s"
                 (opencode--permission-path
                  (or .parentDir .path
                      (and first (if (string-match-p "\\*" first) (file-name-directory first) first))))))
        ("doom_loop" "Continue after repeated failures")
        (_ (or (opencode--permission-headline metadata)
               (opencode-call-tool-function opencode-tool-summary-functions action input)
               (format "Call %s%s" action
                       (if (and resources (not (equal resources '("*"))))
                           (format " on %s" (string-join resources ", "))
                         ""))))))))

(defun opencode--permission-headline (metadata)
  "Return the short authorization question supplied with METADATA."
  (let ((text (or (alist-get 'approvalTitle metadata) (alist-get 'reynard metadata))))
    (and (stringp text) (string-prefix-p "Authorize " text)
         (car (split-string text "\n")))))

(defun opencode--permission-prompt (permission input)
  "Return the one-line command or action of PERMISSION with tool INPUT."
  (opencode-permission-command-summary
   (or (alist-get 'command (plist-get permission :metadata))
       (alist-get 'command input)
       (and (equal (plist-get permission :action) "shell")
            (string-join (plist-get permission :resources) " "))
       (plist-get permission :title))))

;;;; Reasons

(defun opencode--reason-line (text needle)
  "Return the numbered line of TEXT holding NEEDLE, or nil."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (when (search-forward needle nil t)
        (format "line %d: %s" (line-number-at-pos)
                (truncate-string-to-width
                 (string-trim (buffer-substring (line-beginning-position) (line-end-position)))
                 120 nil nil "…"))))))

(defun opencode--reason-resource (resource rule &optional spelling)
  "Return the lines showing RESOURCE, which RULE asks for.
SPELLING is the other spelling of RESOURCE that RULE matched, such as
the command without its directory or the script a runner runs; it is
shown under RESOURCE.  When the longest literal part of RULE's wildcard
pattern lies past the first line of what RULE matched, the line holding
it is shown with its number, which locates the match inside a long
script."
  (let* ((matched (or spelling resource))
         (summary (opencode-permission-command-summary resource))
         (as (when spelling (opencode-permission-command-summary spelling)))
         (needle (car (seq-sort-by #'length #'>
                                   (split-string (or (alist-get 'resource rule) "") "[*?]" t))))
         (line (and needle (not (string-search needle (or as summary)))
                    (opencode--reason-line matched needle))))
    (concat "\n    " summary
            (when as (concat "\n      " (propertize (concat "as: " as) 'face 'shadow)))
            (when line (concat "\n      " (propertize line 'face 'shadow))))))

(defun opencode--reasons-groups (reasons)
  "Return REASONS grouped by the rule asking for them, in the order asked.
Each group is (RULE . SHOWN), RULE nil for resources no rule allows and
SHOWN its reasons, less one whose resource another of the group
contains, such as a command without its redirections."
  (let (groups)
    (dolist (reason reasons)
      (push reason (alist-get (alist-get 'rule reason) groups nil nil #'equal)))
    (mapcar (lambda (group)
              (let* ((members (reverse (cdr group)))
                     (resources (mapcar (lambda (reason) (alist-get 'resource reason)) members)))
                (cons (car group)
                      (seq-remove (lambda (reason)
                                    (let ((resource (alist-get 'resource reason)))
                                      (seq-some (lambda (other)
                                                  (and (not (equal other resource))
                                                       (string-search resource other)))
                                                resources)))
                                  members))))
            (reverse groups))))

(defun opencode-permission-why (permission)
  "Return one line saying why PERMISSION asks, and for what, or nil.
The message a plugin gave with its decision comes first, as it says
what it asks for.  Otherwise each rule asking names the first resource
it matched, and how many others; a resource of \"*\", which an MCP
tool's rules never narrow, stands for the request's title.  Nil when
neither says."
  (let ((message (plist-get permission :message)))
    (cond
     ((and message (equal message (opencode--permission-headline (plist-get permission :metadata)))) nil)
     ((and (stringp message) (not (string-empty-p (string-trim message))))
      (opencode-permission-command-summary message))
     (t (when-let* ((groups (opencode--reasons-groups (plist-get permission :reasons))))
          (mapconcat
           (lambda (group)
             (let* ((rule (car group))
                    (shown (cdr group))
                    (resource (alist-get 'resource (car shown))))
               (format "%s: %s%s"
                       (if rule (format "rule \"%s\"" (alist-get 'resource rule)) "no rule allows")
                       (if (equal resource "*")
                           (or (plist-get permission :title) resource)
                         (opencode-permission-command-summary resource))
                       (if (cdr shown) (format " (+%d)" (length (cdr shown))) ""))))
           groups "; "))))))

(defun opencode-permission-reasons-text (reasons &optional command)
  "Return the text explaining why a request with REASONS asks, or nil.
Resources are grouped by the rule asking for them; one contained in
another of its group, such as a command without its redirections, is
left out, and so is \"*\", the resource of a call its rules never
narrow, such as an MCP tool's.  COMMAND, when it is the only resource,
is already shown."
  (when reasons
    (concat
     "\n\nApproval required"
     (mapconcat
      (lambda (group)
        (let ((rule (car group))
              (shown (seq-remove (lambda (reason) (equal (alist-get 'resource reason) "*")) (cdr group))))
          (concat "\n  "
                  (if rule
                      (format "%s rule \"%s\""
                              (alist-get 'action rule) (alist-get 'resource rule))
                    "no rule allows it")
                  (unless (or (null shown)
                              (and (length= reasons 1)
                                   (not (alist-get 'spelling (car reasons)))
                                   command
                                   (equal (string-trim command)
                                          (string-trim (alist-get 'resource (car reasons))))))
                    (concat ":"
                            (mapconcat (lambda (reason)
                                         (opencode--reason-resource (alist-get 'resource reason) rule
                                                                    (alist-get 'spelling reason)))
                                       shown ""))))))
      (opencode--reasons-groups reasons) ""))))

(defconst opencode--permission-host-actions
  '("shell" "read" "edit" "glob" "grep" "external_directory")
  "Permission actions acting on the files or processes of the service's host.
Their expansion names the directory and, for a remote service, the host;
other tools, such as an MCP server's, run elsewhere.")

(defun opencode--permission-display (permission tool input &optional nested)
  "Return the expanded operation and context of PERMISSION for TOOL with INPUT.
NESTED non-nil says a code mode program makes the call: its child block,
whose line names it, shows this under it."
  (let* ((metadata (plist-get permission :metadata))
         (command (or (alist-get 'command metadata) (alist-get 'command input)))
         (directory (or (alist-get 'cwd metadata) (alist-get 'workdir input)
                        (opencode-location) default-directory))
         (reasons (opencode-permission-reasons-text (plist-get permission :reasons) command))
         (message (plist-get permission :message))
         (message (and (stringp message) (not (string-empty-p (string-trim message))) (string-trim message))))
    (string-trim
     (concat
      (unless (opencode--permission-headline metadata)
        (opencode-fontify-as
         (concat (cond (reasons (string-trim-left reasons "\n+"))
                       (message "Approval required")
                       (t (concat "Approval required\n  " (plist-get permission :action))))
                 (when message (concat "\n  " message))
                 "\n\n")
         'verbatim))
      (cond
       ((and (equal tool "shell") command)
        (concat (opencode-shell-command-display command)
                (when-let* ((changes (opencode-shell-predicted-changes command)))
                  (concat "\n\n" changes))))
       (nested (opencode-execute-call-display tool input (plist-get permission :resources)))
       (t (opencode-format-tool-call tool input)))
      (opencode-fontify-as
       (concat (when (member (plist-get permission :action) opencode--permission-host-actions)
                 (concat "\n\nDirectory  " (if (opencode-service-files-p)
                                               (abbreviate-file-name (expand-file-name directory)) directory)
                         (unless (opencode-service-files-p) (concat "\nHost       " (opencode-service-label)))))
               (when (eq (alist-get 'background input) t) "\nExecution  Background")
               (when-let* ((shell (alist-get 'shell metadata))) (concat "\nShell      " shell))
               (when-let* ((timeout (or (alist-get 'timeout metadata) (alist-get 'timeout input)))
                           ((numberp timeout)))
                 (format "\nTimeout    %s" (if (zerop timeout) "Unlimited" (format "%s ms" timeout)))))
       'verbatim))
     "\n+" "\n+")))

;;;; Queue

(defun opencode--permission-find (id)
  "Return the queued permission ID of this buffer."
  (seq-find (lambda (permission) (equal (plist-get permission :id) id))
            opencode-pending-permissions))

(defun opencode--permission-block (permission)
  "Return the block of the tool call that asked PERMISSION, if rendered."
  (when-let* ((id (alist-get 'id (plist-get permission :source))))
    (opencode-block id)))

(defun opencode--permission-mark-block (permission)
  "Mark PERMISSION's tool block as waiting; return the block.
The expanded block holds the details; the transient stays compact.  A
call made by a code mode program shows as its child block, under the
program's, which names the call's tool (:waiting-action) and input."
  (when-let* ((overlay (opencode--permission-block permission)))
    (let* ((data (opencode-block-data overlay))
           (action (plist-get permission :action))
           (tool (plist-get data :tool))
           (nested (opencode--permission-nested-p action tool))
           (input (opencode-permission-call-input action (plist-get permission :metadata) data)))
      (plist-put permission :input input)
      (plist-put permission :title
                 (opencode-permission-title action (plist-get permission :resources)
                                            (plist-get permission :metadata) input))
      (plist-put permission :prompt (opencode--permission-prompt permission input))
      (plist-put permission :why (opencode-permission-why permission))
      (opencode-block-update overlay :waiting t :waiting-kind 'permission
                             :waiting-summary (or (plist-get permission :why) (plist-get permission :title))
                             :waiting-description nil
                             :waiting-action (and nested action) :waiting-input (and nested input)
                             :permission-display (if nested
                                                     (opencode--permission-display permission action input t)
                                                   (opencode--permission-display permission tool input))))
    (overlay-put overlay 'help-echo
                 (format "Permission pending: %s%s.  %s responds."
                         (plist-get permission :title)
                         (if-let* ((why (plist-get permission :why))) (concat ", " why) "")
                         (opencode-command-keys 'opencode-respond)))
    (unless (plist-get permission :shown)
      (plist-put permission :shown t)
      (opencode--permission-open overlay))
    overlay))

(defun opencode--permission-open (overlay)
  "Expand block OVERLAY, which a permission marks, to show the request.
A code mode program's block opens the child waiting on it.  What was
collapsed and is opened here is noted on OVERLAY, to be collapsed again
once the request is answered (`opencode--permission-close')."
  (opencode-call-preserving-viewport
   (overlay-buffer overlay)
   (lambda ()
     (unless (overlay-get overlay 'opencode-expanded)
       (opencode-expand-block overlay)
       (overlay-put overlay 'opencode-permission-opened t))
     (when-let* (((opencode-execute-container-p (opencode-block-data overlay)))
                 (child (seq-find (lambda (child) (plist-get (opencode-block-data child) :waiting))
                                  (overlay-get overlay 'opencode-children)))
                 ((not (overlay-get child 'opencode-expanded))))
       (opencode-expand-block child)
       (overlay-put overlay 'opencode-permission-opened-child (overlay-get child 'opencode-child-key))))))

(defun opencode--permission-close (overlay)
  "Collapse what `opencode--permission-open' opened of block OVERLAY.
Its waiting child, noted by key, is dropped from the children the
program's block draws open, which its redraw then shows collapsed; the
block itself collapses once redrawn."
  (when-let* ((key (overlay-get overlay 'opencode-permission-opened-child)))
    (overlay-put overlay 'opencode-permission-opened-child nil)
    (overlay-put overlay 'opencode-open-children
                 (remq key (overlay-get overlay 'opencode-open-children))))
  (lambda ()
    (when (overlay-get overlay 'opencode-permission-opened)
      (overlay-put overlay 'opencode-permission-opened nil)
      (opencode-call-preserving-viewport (overlay-buffer overlay)
                                         (lambda () (opencode-collapse-block overlay))))))

(defun opencode--permission-clear-block (permission)
  "Clear the waiting mark of PERMISSION's tool block, and close what it opened.
A reply that fails puts PERMISSION back, to be shown open again."
  (plist-put permission :shown nil)
  (when-let* ((overlay (opencode--permission-block permission)))
    (when (eq (plist-get (opencode-block-data overlay) :waiting-kind) 'permission)
      (let ((collapse (opencode--permission-close overlay)))
        (opencode-block-update overlay :waiting nil :waiting-kind nil :waiting-description nil
                               :waiting-summary nil :waiting-action nil :waiting-input nil
                               :permission-display nil)
        (overlay-put overlay 'help-echo nil)
        (funcall collapse)))))

(defun opencode--permission-fallback (permission)
  "Write PERMISSION's fallback line, for a request whose block is not shown."
  (when (get-buffer-process (current-buffer))
    (opencode-call-preserving-viewport
     (current-buffer)
     (lambda ()
       (opencode-before-prompt
         (opencode-open-block 'notice)
         (opencode-output (opencode-fontify-as
                           (propertize (concat "? " (plist-get permission :title))
                                       'font-lock-face 'opencode-attention)
                           'verbatim))
         (plist-put permission :marker (copy-marker (opencode-pmark)))
         (opencode-output "\n"))))))

(defun opencode--permission-remove-fallback (permission)
  "Delete PERMISSION's fallback line when it is still exactly as written."
  (let ((marker (plist-get permission :marker))
        (text (concat "? " (plist-get permission :title))))
    (when (and (markerp marker) (eq (marker-buffer marker) (current-buffer)))
      (let ((start (- marker (length text)))
            (end (min (point-max) (1+ marker))))
        (when (and (>= start (point-min))
                   (equal (buffer-substring-no-properties start marker) text))
          (let ((inhibit-read-only t))
            (delete-region start end))))
      (set-marker marker nil)
      (plist-put permission :marker nil))))

(defun opencode--permission-label (permission label face)
  "Append LABEL in FACE to PERMISSION's fallback line, if it has one."
  (when-let* ((marker (plist-get permission :marker))
              ((marker-buffer marker)))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char marker)
        (insert (propertize label 'face face 'font-lock-face face))))
    (set-marker marker nil)))

(defun opencode-permission-queue (request)
  "Queue permission REQUEST, an alist from the server, in this session buffer."
  (let-alist request
    (unless (opencode--permission-find .id)
      (let* ((input (opencode--permission-input .action .metadata .source))
             (permission (list :id .id :action .action :resources .resources :save .save
                               :metadata .metadata :source .source :reasons .reasons :message .message
                               :title (opencode-permission-title .action .resources .metadata input)
                               :prompt nil :input input)))
        (plist-put permission :prompt (opencode--permission-prompt permission input))
        (plist-put permission :why (opencode-permission-why permission))
        (setq opencode-pending-permissions (append opencode-pending-permissions (list permission)))
        (unless (opencode--permission-mark-block permission)
          (opencode--permission-fallback permission))
        (force-mode-line-update)
        (opencode-request-state-changed)
        (if (opencode-buffer-active-p (current-buffer))
            (message "OpenCode permission pending; %s answers it"
                     (opencode-command-keys 'opencode-respond))
          (opencode-notify-session "OpenCode permission request" (plist-get permission :title)
                                   'permission .id)
          (opencode-alert-session))))))

(defun opencode--permission-attach (overlay)
  "Attach a queued permission to newly inserted tool block OVERLAY."
  (let ((id (plist-get (opencode-block-data overlay) :key)))
    (when-let* ((permission (seq-find (lambda (permission)
                                        (equal (alist-get 'id (plist-get permission :source)) id))
                                      opencode-pending-permissions)))
      (opencode--permission-remove-fallback permission)
      (opencode--permission-mark-block permission))))

(defvar opencode--permission-transient-state)

(defun opencode-refresh-tool-blocks (&rest tools)
  "Redraw the blocks of calls to TOOLS in every session buffer.
For a package whose descriptions of these calls, through
`opencode-tool-summary-functions' and `opencode-tool-display-functions',
changed since they were drawn, such as once data it looked up arrived.
A code mode program's block counts when the program calls one of TOOLS,
or one of them asks a permission it waits on.  A pending permission of
such a call gets its title, prompt and expansion anew, and an open
permission menu its heading."
  (let (menu)
    (dolist (service (opencode-services))
      (opencode-with-service service
        (dolist (buffer (hash-table-values (opencode-sv opencode-session-buffers)))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (dolist (overlay (opencode-tool-blocks))
                (let ((permission (seq-find (lambda (permission)
                                              (eq (opencode--permission-block permission) overlay))
                                            opencode-pending-permissions)))
                  (when (or (opencode-block-calls-p (opencode-block-data overlay) tools)
                            (and permission (member (plist-get permission :action) tools)))
                    (if permission
                        (progn (opencode--permission-mark-block permission)
                               (when (eq permission (plist-get opencode--permission-transient-state :permission))
                                 (setq menu t)))
                      (opencode-refresh-block overlay))))))))))
    (when (and menu (bound-and-true-p transient--prefix)
               (eq (oref transient--prefix command) 'opencode-permission-transient)
               (fboundp 'transient--redisplay))
      (transient--redisplay))))

(defun opencode--permission-forget (permission &optional label face)
  "Drop PERMISSION from the queue, labelling its fallback LABEL in FACE."
  (opencode-dismiss-notifications 'permission (plist-get permission :id))
  (setq opencode-pending-permissions (delq permission opencode-pending-permissions))
  (opencode--permission-clear-block permission)
  ;; Another request of the same call still waits.
  (when-let* ((call (alist-get 'id (plist-get permission :source)))
              (other (seq-find (lambda (other) (equal (alist-get 'id (plist-get other :source)) call))
                               opencode-pending-permissions)))
    (opencode--permission-mark-block other))
  (when label (opencode--permission-label permission label face))
  (when (and (equal (plist-get opencode--active-permission :id) (plist-get permission :id))
             (eq (plist-get opencode--active-permission :buffer) (current-buffer)))
    (opencode--permission-close-transient))
  (force-mode-line-update)
  (opencode-request-state-changed))

;;;; Replying

(defun opencode--permission-replied-run (buffer permission decision message)
  "Run `opencode-permission-replied-functions' in BUFFER for PERMISSION.
DECISION and MESSAGE are the answer the service took."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (with-demoted-errors "OpenCode permission reply hook failed: %S"
        (run-hook-with-args 'opencode-permission-replied-functions permission decision message)))))

(defun opencode-permission-reply (permission decision &optional message)
  "Answer PERMISSION with DECISION, `once', `always' or `reject', and MESSAGE."
  (let ((buffer (current-buffer)))
    (opencode--permission-forget
     permission
     (pcase decision
       ('once " [accepted]") ('always " [accepted always]") (_ " [rejected]"))
     (if (eq decision 'reject) 'error 'success))
    ;; A plain rejection ends the agent's step: the turn is not handed back.
    (when (or message (not (eq decision 'reject)))
      (opencode-handed-back 'permission))
    (opencode-request
     'post (format "/api/session/%s/permission/%s/reply" opencode-session-id (plist-get permission :id))
     :body `((decision . ,(symbol-name decision)) ,@(when message `((message . ,message))))
     :then (lambda (_) (opencode--permission-replied-run buffer permission decision message))
     :else (lambda (error)
             (unless (eql (opencode-error-status error) 404)
               (with-current-buffer buffer
                 (setq opencode-pending-permissions
                       (cons permission opencode-pending-permissions))
                 (opencode--permission-mark-block permission)
                 (force-mode-line-update))
               (message "OpenCode permission reply failed (%s); %s retries"
                        (opencode-error-describe error)
                        (opencode-command-keys 'opencode-respond)))))))

;;;; Hand-off

(defun opencode--handoff-agents ()
  "Return the other primary agents, the build agent first."
  (let ((agents (seq-remove (lambda (agent) (equal (alist-get 'id agent) opencode-session-agent))
                            (opencode-primary-agents))))
    (append (seq-filter (lambda (agent) (equal (alist-get 'id agent) "build")) agents)
            (seq-remove (lambda (agent) (equal (alist-get 'id agent) "build")) agents))))

(defun opencode-permission-hand-off (permission agent)
  "Continue the turn with AGENT, then accept PERMISSION once."
  (let ((buffer (current-buffer))
        (session opencode-session-id))
    (opencode--permission-forget permission (format " [handed off to %s]" agent) 'success)
    (opencode-handed-back 'permission)
    (cl-flet ((fail (error)
                (with-current-buffer buffer
                  (setq opencode-pending-permissions (cons permission opencode-pending-permissions))
                  (opencode--permission-mark-block permission)
                  (message "Hand-off failed (%s); the permission is still pending"
                           (opencode-error-describe error)))))
      (opencode-switch-agent
       agent
       :else #'fail
       :then (lambda ()
               (opencode-request
                'post (format "/api/session/%s/synthetic" session)
                :body `((text . ,(format "The user approved handing off the current task to the %s agent.  Continue the task from the preceding research and complete the requested work." agent))
                        (description . ,(format "Handed off to %s" agent))
                        (delivery . "steer"))
                :else #'fail
                :then (lambda (_)
                        (opencode-request
                         'post (format "/api/session/%s/permission/%s/reply" session (plist-get permission :id))
                         :body '((decision . "once"))
                         :then (lambda (_) (opencode--permission-replied-run buffer permission 'once nil)))
                        (message "Handed off to %s; the current tool continues" agent))))))))

;;;; Transient

(defvar opencode--permission-transient-state nil
  "Plist (:buffer :permission) the permission transient acts on.")

(defun opencode--permission-transient-act (function &rest arguments)
  "Call FUNCTION with the transient's permission and ARGUMENTS in its buffer."
  (let* ((state opencode--permission-transient-state)
         (buffer (plist-get state :buffer)))
    (setq opencode--active-permission nil
          opencode--permission-transient-state nil)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (apply function (plist-get state :permission) arguments)))))

(transient-define-suffix opencode-permission-accept ()
  "Accept the request once."
  :transient nil
  (interactive)
  (opencode--permission-transient-act #'opencode-permission-reply 'once))

(transient-define-suffix opencode-permission-accept-always ()
  "Accept the request and save its patterns."
  :transient nil
  :description (lambda ()
                 (let* ((permission (plist-get opencode--permission-transient-state :permission))
                        (scope (alist-get 'approvalScope (plist-get permission :metadata))))
                   (format "Accept always (%s)"
                           (or (and (stringp scope) scope)
                               (string-join (or (plist-get permission :save) '("this request")) ", ")))))
  (interactive)
  (opencode--permission-transient-act #'opencode-permission-reply 'always))

(transient-define-suffix opencode-permission-reject ()
  "Reject the request and stop the session's current execution."
  :transient nil
  (interactive)
  (opencode--permission-transient-act #'opencode-permission-reply 'reject))

(transient-define-suffix opencode-permission-reject-with-feedback (feedback)
  "Reject the request and let the assistant continue using FEEDBACK."
  :transient nil
  (interactive (list (read-string "Reject and continue with feedback: ")))
  (let ((message (string-trim feedback)))
    (when (string-empty-p message)
      (user-error "Feedback is empty; use Reject to stop instead"))
    (opencode--permission-transient-act #'opencode-permission-reply 'reject message)))

(transient-define-suffix opencode-permission-hand-off-suffix ()
  "Hand the task off to another primary agent."
  :transient nil
  (interactive)
  (let* ((buffer (plist-get opencode--permission-transient-state :buffer))
         (agents (with-current-buffer buffer
                   (opencode-catalog-wait 'agent)
                   (opencode--handoff-agents)))
         (names (mapcar (lambda (agent) (alist-get 'id agent)) agents)))
    (unless names (user-error "No other primary agent"))
    (let ((agent (completing-read (format-prompt "Hand off to" (car names)) names nil t nil nil (car names))))
      (opencode--permission-transient-act #'opencode-permission-hand-off agent))))

(defun opencode--permission-description ()
  "Return the heading of the permission transient.
Its first line is the command or action, the next why it asks."
  (let* ((permission (plist-get opencode--permission-transient-state :permission))
         (heading (propertize (or (plist-get permission :prompt) (plist-get permission :title) "Permission")
                              'face 'transient-heading)))
    (if-let* ((why (plist-get permission :why)))
        (concat heading "\n" (propertize "Why: " 'face 'transient-heading) why)
      heading)))

(transient-define-prefix opencode-permission-transient ()
  "Answer an OpenCode permission request."
  [:description opencode--permission-description
                [("o" "Accept once" opencode-permission-accept)
                 ("n" "Reject and stop" opencode-permission-reject)
                 ("h" "Hand off to another agent" opencode-permission-hand-off-suffix)]
                [("a" opencode-permission-accept-always)
                 ("f" "Reject with feedback" opencode-permission-reject-with-feedback)]])

(opencode-install-hidden-navigation 'opencode-permission-transient opencode-transient-scroll-suffixes)

(defun opencode--permission-on-exit ()
  "Keep a dismissed request pending; only a suspended one stays active.
The exit of another transient whose suffix opened this one, such as
drover's menu, comes once this one is shown, and does not count."
  (unless (opencode-transient-displayed-p 'opencode-permission-transient)
    (remove-hook 'transient-exit-hook #'opencode--permission-on-exit)
    (if (opencode-transient-suspended-p 'opencode-permission-transient)
        (message "OpenCode permission suspended; %s resumes it" (opencode-command-keys 'opencode-respond))
      (when opencode--active-permission
        (setq opencode--active-permission nil)
        (message "OpenCode permission deferred; %s resumes it" (opencode-command-keys 'opencode-respond))))))

(defun opencode--permission-close-transient ()
  "Close the permission transient because its request was resolved elsewhere."
  (setq opencode--active-permission nil
        opencode--permission-transient-state nil)
  (cond
   ((opencode-transient-displayed-p 'opencode-permission-transient)
    (transient--emergency-exit))
   ((opencode-transient-suspended-p 'opencode-permission-transient)
    (pop transient--stack))))

(defun opencode-respond-permission (&optional permission)
  "Open the transient of PERMISSION, else the oldest pending one.
A transient suspended from this buffer is resumed instead.  Opened in
place (see `opencode-respond-session'), it always shows its menu."
  (interactive)
  (opencode--with-transient-menu opencode--answering-in-place
    (cond
     ((and (opencode-transient-suspended-p 'opencode-permission-transient)
           (eq (plist-get opencode--active-permission :buffer) (current-buffer))
           (or (null permission)
               (equal (plist-get permission :id) (plist-get opencode--active-permission :id))))
      (add-hook 'transient-exit-hook #'opencode--permission-on-exit)
      (transient-resume))
     ((bound-and-true-p transient--prefix)
      (user-error "Finish or suspend the active transient first"))
     (t
      (let ((permission (or permission (car opencode-pending-permissions)
                            (user-error "No pending OpenCode permission"))))
        (when (opencode-transient-suspended-p 'opencode-permission-transient)
          (pop transient--stack))
        (setq opencode--active-permission (list :buffer (current-buffer) :id (plist-get permission :id))
              opencode--permission-transient-state
              (list :buffer (current-buffer) :permission permission))
        (add-hook 'transient-exit-hook #'opencode--permission-on-exit)
        (call-interactively #'opencode-permission-transient))))))

(defun opencode--permission-at-point ()
  "Return the queued permission of the tool block at point, if any."
  (when-let* ((overlay (opencode-block-at (point)))
              ((eq (plist-get (opencode-block-data overlay) :waiting-kind) 'permission)))
    (let ((id (plist-get (opencode-block-data overlay) :key)))
      (seq-find (lambda (permission) (equal (alist-get 'id (plist-get permission :source)) id))
                opencode-pending-permissions))))

(defun opencode-permission-dismiss (session-id id message)
  "Reject permission request ID of session SESSION-ID, telling the agent MESSAGE.
The session's buffer, when it knows the request, rejects it as when
rejected there with a correction; otherwise the rejection goes straight
to the service, from the current buffer."
  (unless (opencode-with-session-buffer session-id
            (when-let* ((permission (seq-find (lambda (permission) (equal (plist-get permission :id) id))
                                              opencode-pending-permissions)))
              (opencode-permission-reply permission 'reject message)
              t))
    (opencode-request 'post (format "/api/session/%s/permission/%s/reply" session-id id)
                      :body `((decision . "reject") (message . ,message))
                      :else (lambda (error)
                              (unless (eql (opencode-error-status error) 404)
                                (message "OpenCode permission rejection failed (%s)"
                                         (opencode-error-describe error)))))))

(defun opencode--permission-provider ()
  "Describe this buffer's pending permissions for `opencode-respond'."
  (list :kind 'permission
        :pending opencode-pending-permissions
        :at-point (when-let* ((permission (opencode--permission-at-point)))
                    (lambda () (opencode-respond-permission permission)))
        :respond #'opencode-respond-permission
        :dismiss #'opencode-permission-dismiss
        :sync (lambda (callback) (opencode-permission-sync nil callback))))

(add-to-list 'opencode-request-providers #'opencode--permission-provider)
(add-hook 'opencode-blocks-attach-functions #'opencode--permission-attach)

;;;; Events and synchronization

(defun opencode--permission-asked (event)
  "Queue the permission request of EVENT in its session's buffer.
A session without a buffer gets one in the background, so the request has
somewhere to wait."
  (let* ((request (alist-get 'data event))
         (session (alist-get 'sessionID request)))
    (if-let* ((buffer (gethash session (opencode-sv opencode-session-buffers)))
              ((buffer-live-p buffer)))
        (with-current-buffer buffer (opencode-permission-queue request))
      (opencode-session-open-by-id
       session :no-display t
       :callback (lambda (_info) (opencode-permission-queue request))))))

(defun opencode--permission-replied (event)
  "Forget the permission EVENT says was answered, by any client."
  (let ((data (alist-get 'data event)))
    (opencode-with-session-buffer (alist-get 'sessionID data)
      (when-let* ((permission (opencode--permission-find (alist-get 'requestID data))))
        (pcase-let ((`(,label . ,face) (opencode--permission-replied-label data)))
          (opencode--permission-forget permission label face))))))

(defun opencode--permission-replied-label (data)
  "Return (LABEL . FACE) telling the reply of DATA, a permission.replied event's.
Its `cause' says what gave the reply: the user's own answer, a reply
to another request, a plugin, or nothing, the service rejecting a
request nobody answered.  A service before the cause gives none, the
user's answer."
  (let ((reply (alist-get 'reply data)))
    (pcase (alist-get 'cause data)
      ("closed" '(" [cancelled: OpenCode stopped]" . shadow))
      ("deleted" '(" [cancelled: session deleted]" . shadow))
      ("moved" '(" [cancelled: session moved]" . shadow))
      ("batch" '(" [rejected with another request]" . error))
      ("saved" '(" [accepted by an always reply]" . success))
      ("plugin" (pcase reply
                  ("reject" '(" [rejected by a plugin]" . error))
                  (_ '(" [accepted by a plugin]" . success))))
      (_ (pcase reply
           ("reject" '(" [rejected]" . error))
           ("always" '(" [accepted always]" . success))
           (_ '(" [accepted]" . success)))))))

(defun opencode-permission-sync (&optional _info callback)
  "Reconcile this buffer's permission queue with the server's pending requests.
A request the server no longer has is reported lost, unless its call is
a question's, which asks again (see `opencode-lost-request-fate'); one
asked while no stream listened is queued.  A session whose directory is
gone has none.
CALLBACK, when given, is called with no argument in this buffer
afterwards, even when the request failed."
  (if (not opencode-session-id)
      (when callback (funcall callback))
    (let ((known (copy-sequence opencode-pending-permissions)))
      (cl-flet ((reconcile (requests &optional gone)
                  (let ((ids (mapcar (lambda (request) (alist-get 'id request)) requests)))
                    (dolist (permission known)
                      (when (and (memq permission opencode-pending-permissions)
                                 (not (member (plist-get permission :id) ids)))
                        (pcase (opencode-lost-request-fate (alist-get 'id (plist-get permission :source)) gone)
                          ('lost
                           (opencode--permission-forget permission " [lost]" 'error)
                           (opencode-output-notice
                            (format "The OpenCode service no longer has the permission request “%s”."
                                    (plist-get permission :title))
                            'opencode-attention))
                          (fate
                           (opencode--permission-forget permission " [cancelled: OpenCode stopped]" 'shadow)
                           (when (eq fate 'suspended)
                             (opencode-suspended-request-notice (plist-get permission :title)))))))
                    (mapc #'opencode-permission-queue requests))))
        (opencode-request
         'get (format "/api/session/%s/permission" opencode-session-id)
         :then (lambda (response)
                 (reconcile (opencode-request-data response))
                 (when callback (funcall callback)))
         :else (lambda (error)
                 (if (opencode-location-not-found-p error)
                     (reconcile nil t)
                   (message "OpenCode permission sync failed: %s" (opencode-error-describe error)))
                 (when callback (funcall callback))))))))

(opencode-events-register "permission.asked" #'opencode--permission-asked)
(opencode-events-register "permission.replied" #'opencode--permission-replied)
(add-hook 'opencode-session-resync-functions #'opencode-permission-sync)
(add-hook 'opencode-session-replayed-hook #'opencode-permission-sync)

(provide 'opencode-permission)
;;; opencode-permission.el ends here
