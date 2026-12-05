;;; opencode-session-test.el --- Tests of session rendering  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'opencode-test-helpers)

(ert-deftest opencode-test-replay-every-scenario ()
  "Every recorded session replays without error and ends at an input prompt."
  (opencode-test-with-server
    (dolist (scenario opencode-test-scenarios)
      (let* ((id (opencode-test-scenario scenario))
             (buffer (opencode-test-open id)))
        (with-current-buffer buffer
          (should (eq opencode-session-status 'idle))
          (should (opencode-prompt-shown-p))
          (should (equal opencode-session-id id)))))))

(ert-deftest opencode-test-replay-text ()
  "A plain answer is rendered after its prompt."
  (opencode-test-with-server
    (let ((text (opencode-test-text (opencode-test-open (opencode-test-scenario "text")))))
      (should (string-match-p "Reply with exactly the words: hello fixture" text))
      (should (string-match-p "hello fixture" text)))))

(ert-deftest opencode-test-session-reads-left-to-right ()
  "Session paragraphs read left to right, brackets unpaired across scripts.
Redisplay then neither looks for each paragraph's direction nor pairs
brackets, in windows laid out whole at every frame of an animated mode
line.  A buffer of an earlier version gets them as this one loads."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open (opencode-test-scenario "text"))
      (should (eq bidi-paragraph-direction 'left-to-right))
      (should (eq bidi-inhibit-bpa t))
      (should bidi-display-reordering)
      (kill-local-variable 'bidi-paragraph-direction)
      (kill-local-variable 'bidi-inhibit-bpa)
      (load "opencode-session" nil t)
      (should (eq bidi-paragraph-direction 'left-to-right))
      (should (eq bidi-inhibit-bpa t)))))

(ert-deftest opencode-test-replay-slices-for-buffer-service ()
  "A transcript's slices render for its buffer's service, whatever their timers run within.
A timer may run during a wait of another service's, such as a request
of a remote service's waited for while the local one's buffer catches
up."
  (let ((remote (opencode-svc--make :name "elsewhere" :remote t))
        (opencode-replay-slice 1e-9))
    (unwind-protect
        (pcase-dolist (`(,own ,other) (list (list remote nil) (list nil remote)))
          (let ((rendered nil)
                (done nil))
            (with-temp-buffer
              (setq opencode--buffer-service own)
              (cl-letf (((symbol-function 'opencode-replay-message)
                         (lambda (message) (push (cons message (opencode-current-service)) rendered))))
                (opencode-test-with-held-timers
                  (opencode-replay-messages '(a b c) (lambda () (setq done (opencode-current-service))))
                  (should (= (opencode-with-service other (opencode-test-run-timers)) 2)))))
            (let ((service (or own opencode--local-service)))
              (should (equal (reverse rendered) (list (cons 'a service) (cons 'b service) (cons 'c service))))
              (should (eq done service)))))
      (opencode--service-reset remote))))

(ert-deftest opencode-test-replay-tools ()
  "Tool calls become collapsed summaries with their v2 names."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open (opencode-test-scenario "shell"))
      (let ((tools (mapcar (lambda (overlay) (plist-get (opencode-block-data overlay) :tool))
                           (opencode-tool-blocks))))
        (should (member "shell" tools))
        (should (seq-every-p (lambda (overlay)
                               (member (plist-get (opencode-block-data overlay) :status)
                                       '("completed" "error")))
                             (opencode-tool-blocks))))
      (should (string-match-p "git status --short" (opencode-test-text (current-buffer)))))))

(ert-deftest opencode-test-expand-rejected-patch ()
  "A rejected patch expands with relative header paths and its feedback intact."
  (opencode-test-with-server
   (with-current-buffer (opencode-test-open-empty (opencode-test-scenario "edit-tools"))
     (let* ((outside (expand-file-name "permission-feedback-check/AGENTS.md" temporary-file-directory))
            (body (concat "*** Add File: %s\n+permission test\n"
                          "*** Update File: %s\n*** Move to: %s\n@@\n-old\n+new\n"
                          "*** Delete File: %s\n*** Add File: %s\n+outside\n"))
            (patch (concat "*** Begin Patch\n"
                           (format body (expand-file-name "AGENTS.md" default-directory)
                                   (expand-file-name "notes.txt" default-directory)
                                   (expand-file-name "renamed notes.txt" default-directory)
                                   (expand-file-name "hello.txt" default-directory) outside)
                           "*** End Patch\n"))
            (input `((patchText . ,patch)))
            (block (opencode-tool-start "rejected-patch" "patch" input "running"))
            (expected (concat "patch:\n```diff\n"
                              (format body "AGENTS.md" "notes.txt" "renamed notes.txt" "hello.txt" outside)
                              "```\n\nRejected: test feedback\n")))
       (opencode-tool-update "rejected-patch" :status "error"
                             :error '((type . "permission.rejected") (message . "test feedback")))
       (dotimes (_ 2)
         (opencode-expand-block block)
         (let ((content (overlay-get block 'opencode-content-overlay)))
           (should (overlayp content))
           (should (equal (buffer-substring-no-properties (overlay-start content) (overlay-end content))
                          expected)))
         (opencode-collapse-block block))
       (should (equal (alist-get 'patchText (plist-get (opencode-block-data block) :input)) patch))))))

(ert-deftest opencode-test-live-matches-replay ()
  "Streaming a scenario's events renders what replaying its messages renders."
  (dolist (scenario '("text" "shell" "edit-tools" "reasoning"))
    (opencode-test-with-server
      (let* ((id (opencode-test-scenario scenario))
             (replayed (opencode-test-text (opencode-test-open id))))
        (kill-buffer (gethash id opencode-session-buffers))
        (let ((live (opencode-test-open-empty id)))
          (opencode-test-dispatch (opencode-test-events id))
          (should (equal (opencode-test-text live) replayed)))))))

(ert-deftest opencode-test-live-context-matches-replay ()
  "Streaming a scenario's events leaves the context size replaying its messages finds.
A step interrupted after the provider answered reports its usage at its
failure, which its message keeps."
  (dolist (scenario opencode-test-scenarios)
    (opencode-test-with-server
      (let* ((id (opencode-test-scenario scenario))
             (replayed (buffer-local-value 'opencode-session-tokens (opencode-test-open id))))
        (kill-buffer (gethash id opencode-session-buffers))
        (let ((live (opencode-test-open-empty id)))
          (opencode-test-dispatch (opencode-test-events id))
          (should (equal (list scenario (buffer-local-value 'opencode-session-tokens live))
                         (list scenario replayed))))))))

(defun opencode-test-label-boxes (buffer)
  "Return the box colors of BUFFER's tool block labels, in buffer order."
  (with-current-buffer buffer
    (mapcar (lambda (overlay)
              (let ((start (overlay-start overlay)))
                (seq-some (lambda (position)
                            (let ((face (get-text-property position 'font-lock-face)))
                              (and (consp face) (plist-get (plist-get face :box) :color))))
                          (number-sequence start (save-excursion (goto-char start) (1- (line-end-position)))))))
            (sort (opencode-tool-blocks) :key #'overlay-start))))

(ert-deftest opencode-test-live-tool-colors-match-replay ()
  "Finished live tool blocks take the colors replayed ones are drawn in, labels included."
  (let ((running (face-attribute 'opencode-tool-running-margin :foreground))
        (finished (face-attribute 'opencode-tool-margin-highlight :foreground)))
    (unwind-protect
        (progn
          (set-face-attribute 'opencode-tool-running-margin nil :foreground "blue")
          (set-face-attribute 'opencode-tool-margin-highlight nil :foreground "green")
          (dolist (scenario '("read-tools" "shell" "edit-tools"))
            (opencode-test-with-server
              (let* ((id (opencode-test-scenario scenario))
                     (replayed (opencode-test-label-boxes (opencode-test-open id))))
                (kill-buffer (gethash id opencode-session-buffers))
                (let ((live (opencode-test-open-empty id)))
                  (opencode-test-dispatch (opencode-test-events id))
                  (should (member "green" replayed))
                  (should-not (member "blue" replayed))
                  (should (equal (opencode-test-label-boxes live) replayed)))))))
      (set-face-attribute 'opencode-tool-running-margin nil :foreground running)
      (set-face-attribute 'opencode-tool-margin-highlight nil :foreground finished))))

;; The shell scenario runs one command in the background; the service posts its completion as a synthetic message.
(defun opencode-test-shell-messages (function)
  "Return the shell scenario's messages, its synthetic ones passed through FUNCTION."
  (mapcan (lambda (message)
            (if (equal (alist-get 'type message) "synthetic")
                (funcall function message)
              (list message)))
          (alist-get 'data (opencode-test-fixture
                            (format "messages-%s.json" (opencode-test-scenario "shell"))))))

(defun opencode-test-open-shell-with (messages)
  "Open the shell scenario's session, its transcript being MESSAGES."
  (let ((opencode-test-routes
         (cons (list 'get "/message\\'" (lambda (_) `((data . ,messages) (cursor)))) opencode-test-routes)))
    (opencode-test-open (opencode-test-scenario "shell"))))

(ert-deftest opencode-test-background-shell-completion ()
  "A call that moved its command to the background says so; the completion is a shell block, replayed or live."
  (let* ((completion (seq-find (lambda (message) (equal (alist-get 'type message) "synthetic"))
                               (opencode-test-shell-messages #'list)))
         (key (alist-get 'id completion))
         (command (alist-get 'description completion)))
    (should (equal (alist-get 'source (alist-get 'metadata completion)) "shell"))
    (dolist (live '(nil t))
      (opencode-test-with-server
       (let* ((id (opencode-test-scenario "shell"))
              (buffer (if live (opencode-test-open-empty id) (opencode-test-open id))))
         (when live (opencode-test-dispatch (opencode-test-events id)))
         (with-current-buffer buffer
           (let* ((calls (seq-filter (lambda (overlay)
                                       (equal (alist-get 'shellID (plist-get (opencode-block-data overlay) :metadata))
                                              (alist-get 'shellID (alist-get 'metadata completion))))
                                     (opencode-tool-blocks)))
                  (call (seq-find (lambda (overlay) (not (eq overlay (opencode-block key)))) calls))
                  (block (opencode-block key))
                  (data (opencode-block-data block)))
             (should call)
             (should (string-suffix-p (concat command " · finished in the background") (opencode-test-summary-text call)))
             (should (equal (plist-get data :type) 'tool))
             (should (equal (plist-get data :tool) "shell"))
             (should (equal (plist-get data :status) "completed"))
             (should (equal (string-trim (plist-get data :output)) "background-done"))
             (should (eq (opencode-block-face data) 'opencode-tool-margin-highlight))
             (should (string-suffix-p (concat command " · finished in the background")
                                      (opencode-test-summary-text block)))
             (should (string-match-p "\\`\\$ sleep 3 && echo background-done\n# in the background\n"
                                     (opencode--expanded-content block)))
             (should-not (string-match-p "<shell" (opencode--expanded-content block))))))))))

(ert-deftest opencode-test-background-completion-failures ()
  "A background command that failed or was cancelled shows in the error face, with its reason."
  (pcase-dolist (`(,state ,text ,note ,reason)
                 '(("error" "Command failed" "failed in the background" "Failed: Command failed")
                   ("cancelled" "Cancelled" "cancelled in the background" "Interrupted")))
    (opencode-test-with-server
      (let* ((key nil)
             (messages
              (opencode-test-shell-messages
               (lambda (message)
                 (let-alist message
                   (setq key .id)
                   (list `((id . ,.id) (type . "synthetic") (time . ,.time) (description . ,.description)
                           (text . ,(format "<shell id=\"%s\" state=\"%s\" command=\"%s\">\n%s\n</shell>"
                                            .metadata.jobID state .description text))
                           (metadata (source . "shell") (shellID . ,.metadata.shellID)
                                     (jobID . ,.metadata.jobID) (state . ,state))))))))
             (buffer (opencode-test-open-shell-with messages)))
        (with-current-buffer buffer
          (let* ((block (opencode-block key))
                 (data (opencode-block-data block)))
            (should (equal (plist-get data :status) "error"))
            (should (eq (opencode-block-face data) 'error))
            (should (string-suffix-p note (opencode-test-summary-text block)))
            (should (string-suffix-p reason (opencode--expanded-content block)))))))))

(ert-deftest opencode-test-background-command-outcomes ()
  "A completed background command that exited non-zero, was killed or timed out shows in the error face."
  (pcase-dolist (`(,extra ,note ,face)
                 '((((exit . 0)) "finished in the background" opencode-tool-margin-highlight)
                   (((exit . 255)) "exited with code 255 in the background" error)
                   (((signal . "SIGKILL")) "killed by SIGKILL in the background" error)
                   (((timeout . t)) "timed out in the background" error)))
    (opencode-test-with-server
      (let* ((key nil)
             (messages (opencode-test-shell-messages
                        (lambda (message)
                          (setq key (alist-get 'id message))
                          (let ((metadata (append extra (assq-delete-all
                                                         'exit (copy-alist (alist-get 'metadata message))))))
                            (list (cons (cons 'metadata metadata) (assq-delete-all 'metadata (copy-alist message))))))))
             (buffer (opencode-test-open-shell-with messages)))
        (with-current-buffer buffer
          (let* ((block (opencode-block key))
                 (data (opencode-block-data block)))
            (should (equal (plist-get data :status) "completed"))
            (should (equal (string-trim (plist-get data :output)) "background-done"))
            (should (eq (opencode-block-face data) face))
            (should (string-suffix-p note (opencode-test-summary-text block)))))))))

(ert-deftest opencode-test-background-subagent-completion ()
  "A background subagent's completion is a subagent block holding its answer and opening its session."
  (opencode-test-with-server
    (let* ((completion
            '((id . "msg_test_background_subagent") (type . "synthetic") (time (created . 1))
              (description . "Survey the fixtures")
              (text . "<subagent sessionID=\"ses_test_child\" state=\"completed\" description=\"Survey the fixtures\">\nThree fixtures.\n</subagent>")
              (metadata (source . "subagent") (childID . "ses_test_child") (agent . "explore")
                        (state . "completed"))))
           (buffer (opencode-test-open-shell-with
                    (opencode-test-shell-messages (lambda (message) (list message completion)))))
           opened)
      (with-current-buffer buffer
        (let* ((block (opencode-block "msg_test_background_subagent"))
               (data (opencode-block-data block)))
          (should (equal (plist-get data :tool) "subagent"))
          (should (equal (plist-get data :session-id) "ses_test_child"))
          (should (equal (plist-get data :output) "Three fixtures."))
          (should (string-suffix-p "Explore: Survey the fixtures · finished in the background"
                                   (opencode-test-summary-text block)))
          (cl-letf (((symbol-function 'opencode-session-open-by-id) (lambda (id &rest _) (setq opened id))))
            (goto-char (overlay-start block))
            (opencode-open-link-at-point))
          (should (equal opened "ses_test_child")))))))

(ert-deftest opencode-test-background-completion-unwrapped ()
  "A completion whose text lacks the wrapper the service writes shows all of its text."
  (opencode-test-with-server
    (let* ((key nil)
           (messages (opencode-test-shell-messages
                      (lambda (message)
                        (setq key (alist-get 'id message))
                        (list (cons '(text . "background-done, unwrapped")
                                    (assq-delete-all 'text (copy-alist message)))))))
           (buffer (opencode-test-open-shell-with messages)))
      (with-current-buffer buffer
        (should (equal (plist-get (opencode-block-data (opencode-block key)) :output)
                       "background-done, unwrapped"))))))

(ert-deftest opencode-test-background-note ()
  "Only a shell or subagent call that left its job running is marked as in the background."
  (should (equal (opencode-tool-background-note
                  '(:tool "subagent" :status "completed" :metadata ((sessionID . "ses_x") (status . "running"))))
                 "in the background"))
  (should-not (opencode-tool-background-note
               '(:tool "subagent" :status "completed" :metadata ((sessionID . "ses_x") (status . "completed")))))
  (should-not (opencode-tool-background-note
               '(:tool "shell" :status "running" :metadata ((status . "running")))))
  (should-not (opencode-tool-background-note
               '(:tool "slack_post" :status "completed" :metadata ((status . "running"))))))

(ert-deftest opencode-test-other-synthetic-messages-stay-notices ()
  "Synthetic messages that are no background job's completion, or whose text is not one, stay notices."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open (opencode-test-scenario "switch"))
      (should-not (opencode-tool-blocks))
      (should (string-match-p "synthetic message" (opencode-test-text (current-buffer))))))
  (opencode-test-with-server
    (let* ((key nil)
           (messages (opencode-test-shell-messages
                      (lambda (message)
                        (setq key (alist-get 'id message))
                        ;; A user's shell command, whose own shell block is drawn already.
                        (list (cons '(text . "The following shell command was executed by the user:\n<shell>")
                                    (assq-delete-all 'description (assq-delete-all 'text (copy-alist message))))))))
           (buffer (opencode-test-open-shell-with messages)))
      (with-current-buffer buffer
        (should (eq (plist-get (opencode-block-data (opencode-block key)) :type) 'notice))))))

;; Reasoning parts of one step as the service stores them: a progress
;; update it marks, one whose signature alone tells it, as stored before
;; the service marked them, the same two withheld, and withheld thinking.
;; Anthropic's signature names the kind of its block in its decoded header.
(defconst opencode-test-progress-reasoning
  `(((text . "Checking the build first.") (progress . t))
    ((text . "Narrated for the user.") (native (signature . ,(opencode-test-signature "narration"))))
    ((text . "") (progress . t))
    ((text . "") (native (signature . ,(opencode-test-signature "narration"))))
    ((text . "") (native (signature . ,(opencode-test-signature "thinking")))))
  "Reasoning parts of one step: two progress updates, then three withheld blocks.")

(defun opencode-test-progress-message (id)
  "Return finished assistant message ID holding `opencode-test-progress-reasoning'."
  (apply #'opencode-test-step id (mapcar (lambda (part) (cons '(type . "reasoning") part))
                                         opencode-test-progress-reasoning)))

(defun opencode-test-dispatch-progress (session message)
  "Stream `opencode-test-progress-reasoning' as assistant MESSAGE of SESSION.
As the service streams them, only the end of a block tells its kind."
  (opencode-test-dispatch
   (cl-loop for part in opencode-test-progress-reasoning
            for ordinal from 0
            for base = `((sessionID . ,session) (assistantMessageID . ,message) (ordinal . ,ordinal))
            append `(((type . "session.reasoning.started") (data ,@base))
                     ,@(unless (string-empty-p (alist-get 'text part))
                         `(((type . "session.reasoning.delta") (data ,@base (delta . ,(alist-get 'text part))))))
                     ((type . "session.reasoning.ended") (data ,@base ,@part))))))

(defun opencode-test-progress-shown (buffer message)
  "Return how BUFFER shows the parts of `opencode-test-progress-reasoning' in MESSAGE.
For each, t when it shows as prose, else the kind its block names."
  (with-current-buffer buffer
    (cl-loop for ordinal below (length opencode-test-progress-reasoning)
             for block = (opencode-block (opencode-reasoning-key message ordinal))
             collect (or (overlay-get block 'opencode-progress-update)
                         (plist-get (opencode-block-data block) :hidden-kind)))))

(defun opencode-test-check-progress (buffer message)
  "Check how BUFFER shows the progress updates of MESSAGE, and those withheld."
  (should (equal (opencode-test-progress-shown buffer message)
                 '(t t "progress update" "progress update" "thinking")))
  (with-current-buffer buffer
    (let ((text (opencode-test-text buffer))
          (label (substring-no-properties (opencode-progress-update-label))))
      (should (equal label (concat opencode-progress-update-icon
                                   " progress update · summary; only the agent has the full note\n")))
      ;; Each one shows under its label.
      (dolist (prose '("Checking the build first." "Narrated for the user."))
        (should (string-search (concat label prose) text))
        (let ((at (opencode-test-find prose)))
          ;; The label is verbatim in its face, the text Markdown, both its message's.
          (should (equal (opencode-fontify-kinds (- at (length label))) '(verbatim)))
          (should (eq (get-text-property (- at (length label)) 'font-lock-face) 'opencode-progress-update))
          (should-not (opencode-fontify-kinds at))
          (should (equal (opencode-message-at at) message))
          (should (equal (opencode-message-at (- at (length label))) message))))
      ;; The latest one is where the latest answer starts, its label first.
      (should (= opencode-last-response-start (- (opencode-test-find "Narrated for the user.") (length label))))
      ;; Withheld, a progress update is a block saying so, in the attention face.
      (dolist (ordinal '(2 3))
        (let* ((block (opencode-block (opencode-reasoning-key message ordinal)))
               (summary (opencode-test-summary-text block)))
          (should (string-match-p "progress update +hidden\\'" summary))
          (should (eq (get-text-property (+ (overlay-start block) (string-search "hidden" summary))
                                         'font-lock-face)
                      'opencode-attention))))
      (should-not (string-search "narration" text)))))

(ert-deftest opencode-test-progress-updates ()
  "A progress update shows as prose under its label, live as replayed, from its mark or signature.
Withheld, it shows as a block of its kind, as withheld thinking does."
  (opencode-test-with-transcript (list (opencode-test-progress-message "msg_progress"))
    (let* ((id (opencode-test-session))
           (replayed (opencode-test-open id)))
      (opencode-test-check-progress replayed "msg_progress")
      (let ((text (opencode-test-text replayed)))
        (kill-buffer replayed)
        (let ((live (opencode-test-open-empty id)))
          (opencode-test-turn id "started")
          (opencode-test-dispatch-progress id "msg_progress")
          (opencode-test-turn id "succeeded")
          (opencode-test-check-progress live "msg_progress")
          (should (equal (opencode-test-text live) text)))))))

(ert-deftest opencode-test-progress-updates-grouped ()
  "Once a later prompt is written, a group counts the progress updates withheld by their name."
  (opencode-test-with-transcript (list (opencode-test-prompt "msg_progress_p1" "Check the build.")
                                       (opencode-test-progress-message "msg_progress")
                                       (opencode-test-idle "msg_progress_i1")
                                       (opencode-test-prompt "msg_progress_p2" "Go on."))
    (with-current-buffer (opencode-test-open (opencode-test-session))
      (let ((groups (seq-filter #'opencode-group-p (overlays-in (point-min) (point-max)))))
        (should (length= groups 1))
        (should (string-suffix-p "3 blocks  2 progress update · 1 thinking"
                                 (opencode-test-summary-text (car groups))))))))

(ert-deftest opencode-test-progress-updates-upgraded ()
  "Loaded over a version that called them narration, the progress updates shown are named anew."
  (opencode-test-with-transcript (list (opencode-test-progress-message "msg_progress"))
    (with-current-buffer (opencode-test-open (opencode-test-session))
      (let ((prose (opencode-block (opencode-reasoning-key "msg_progress" 0)))
            (withheld (opencode-block (opencode-reasoning-key "msg_progress" 2))))
        ;; As that version left them.
        (overlay-put prose 'opencode-progress-update nil)
        (overlay-put prose 'opencode-narration t)
        (overlay-put withheld 'opencode-data (plist-put (opencode-block-data withheld) :hidden-kind "narration"))
        (opencode-replace-summary withheld (opencode-block-summary withheld))
        (should (string-search "narration" (opencode-test-summary-text withheld)))
        (opencode-blocks-upgrade)
        (should (overlay-get prose 'opencode-progress-update))
        (should (string-match-p "progress update +hidden\\'" (opencode-test-summary-text withheld)))
        ;; Relabelling dropped thinking leaves the prose alone.
        (opencode-reasoning-mark-dropped (opencode-reasoning-key "msg_progress" 0) '((reason . "test")))
        (should (overlay-get prose 'opencode-progress-update))))))

(ert-deftest opencode-test-own-prompt-not-echoed ()
  "A prompt sent from Emacs is not rendered again when the server echoes it."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty id)))
      (with-current-buffer buffer
        (let ((inbox (opencode-session-send "hello")))
          (should (equal (plist-get (car opencode-test-requests) :path)
                         (format "/api/session/%s/prompt" id)))
          (should (equal (alist-get 'id (plist-get (car opencode-test-requests) :body)) inbox))
          (let ((before (opencode-test-text buffer)))
            (opencode-test-dispatch
             `(((type . "session.inbox.enqueued")
                (data (sessionID . ,id) (inboxID . ,inbox)
                      (item (type . "user") (delivery . "steer") (payload (text . "hello")))))))
            (should (equal (opencode-test-text buffer) before))))))))

(ert-deftest opencode-test-foreign-prompt-rendered ()
  "A prompt sent by another client appears in the transcript."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-dispatch
       `(((type . "session.inbox.enqueued")
          (data (sessionID . ,id) (inboxID . "msg_foreign")
                (item (type . "user") (delivery . "queue") (payload (text . "from the TUI")))))))
      ;; Shown where it enters the conversation, as replay places it.
      (should-not (string-match-p "from the TUI" (opencode-test-text buffer)))
      (opencode-test-dispatch
       `(((type . "session.inbox.delivered") (data (sessionID . ,id) (inboxID . "msg_foreign")))))
      (should (string-match-p "from the TUI" (opencode-test-text buffer))))))

(ert-deftest opencode-test-shown-prompt-rendered-on-delivery ()
  "A prompt sent with :show appears once the server delivers it, consenting if asked."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty id)))
      (with-current-buffer buffer
        (let ((inbox (opencode-session-send "scheduled check" :show t :accept-thinking-loss t)))
          (should (equal (alist-get 'metadata (plist-get (car opencode-test-requests) :body))
                         '((thinkingLoss . "accept"))))
          (opencode-test-dispatch
           `(((type . "session.inbox.enqueued")
              (data (sessionID . ,id) (inboxID . ,inbox)
                    (item (type . "user") (delivery . "steer") (payload (text . "scheduled check")))))
             ((type . "session.inbox.delivered") (data (sessionID . ,id) (inboxID . ,inbox)))))
          (should (string-match-p "scheduled check" (opencode-test-text buffer))))))))

(defconst opencode-test-pinned-model '((id . "claude-opus-5-5") (providerID . "anthropic") (variant . "high"))
  "The model `opencode-test-agent-routes' has the plan agent pin.")

(defun opencode-test-agent-routes (&optional agents)
  "Return the routes with AGENTS as the agent catalog.
By default: build first, as the service lists its default agent, then a
subagent, a hidden agent, plan pinning `opencode-test-pinned-model' and
an agent of mode `all'."
  (cons (list 'get "\\`/api/agent\\'"
              (lambda (_)
                `((data . ,(or agents
                               `(((id . "build") (mode . "primary"))
                                 ((id . "general") (mode . "subagent"))
                                 ((id . "title") (mode . "primary") (hidden . t))
                                 ((id . "plan") (mode . "primary") (model . ,opencode-test-pinned-model))
                                 ((id . "review") (mode . "all"))))))))
        opencode-test-routes))

(ert-deftest opencode-test-selectable-agents ()
  "Sessions can run every agent the service can select, the default first."
  (opencode-test-with-server
    (let ((opencode-test-routes (opencode-test-agent-routes)))
      (opencode-catalog-fetch 'agent #'ignore opencode-test-workspace)
      (should (equal (mapcar (lambda (agent) (alist-get 'id agent))
                             (opencode-primary-agents opencode-test-workspace))
                     '("build" "plan" "review")))
      (should (equal (opencode-default-agent opencode-test-workspace) "build")))))

(ert-deftest opencode-test-catalog-failure-callback ()
  "A failed catalog fetch reaches its ELSE, and is reported only to callers without one."
  (opencode-test-with-server
    (let ((opencode-test-routes (cons (list 'get "\\`/api/agent\\'" (lambda (_) '(:error 500 "boom")))
                                      opencode-test-routes))
          (reported nil)
          (failure nil))
      (cl-letf (((symbol-function 'opencode-report-error) (lambda (text) (push text reported))))
        (opencode-catalog-fetch 'agent (lambda (_) (ert-fail "Fetched")) opencode-test-workspace
                                (lambda (error) (setq failure error)))
        (should (eql (opencode-error-status failure) 500))
        (should-not reported)
        (opencode-catalog-fetch 'agent (lambda (_) (ert-fail "Fetched")) opencode-test-workspace)
        (should (string-match-p "boom" (car reported)))))))

(ert-deftest opencode-test-create-model-precedence ()
  "A new session runs the explicit model, else its agent's pin, else the last pick."
  (opencode-test-with-server
    (let* ((info (alist-get 'data (opencode-test-fixture
                                   (format "session-%s.json" (opencode-test-scenario "text")))))
           (opencode-test-routes
            (cons (list 'post "\\`/api/session\\'" (lambda (_) `((data . ,info))))
                  (opencode-test-agent-routes)))
           (opencode-last-model '((id . "gpt-6-luna") (providerID . "openai")))
           (explicit '((id . "gpt-6-sol") (providerID . "openai"))))
      (cl-flet ((created-model (&rest arguments)
                  (setq opencode-test-requests nil)
                  (apply #'opencode-session-create :directory opencode-test-workspace :no-display t arguments)
                  (kill-buffer (gethash (alist-get 'id info) opencode-session-buffers))
                  (alist-get 'model (car (opencode-test-requests-to 'post "/api/session")))))
        (should (equal (created-model :agent "plan") opencode-test-pinned-model))
        (should (equal (created-model :agent "review") '((id . "gpt-6-luna") (providerID . "openai"))))
        ;; Without an agent, the default agent's pin decides.
        (should (equal (created-model) '((id . "gpt-6-luna") (providerID . "openai"))))
        ;; A model given is chosen: new sessions start on it from then on.
        (should (equal (created-model :agent "plan" :model explicit) explicit))
        (should (equal opencode-last-model explicit))
        (should (equal (created-model :agent "review") explicit))
        (let ((opencode-test-routes
               (opencode-test-agent-routes
                `(((id . "plan") (mode . "primary") (model . ,opencode-test-pinned-model))
                  ((id . "build") (mode . "primary"))))))
          (clrhash opencode--catalogs)
          (should (equal (created-model) opencode-test-pinned-model)))))))

(ert-deftest opencode-test-create-skips-unavailable-last-model ()
  "A last pick the model catalog lacks, its provider down, leaves the model to the service.
The pick is kept, to apply again once the catalog has it; a catalog that
cannot be fetched proves nothing."
  (opencode-test-with-server
    (let* ((info (alist-get 'data (opencode-test-fixture
                                   (format "session-%s.json" (opencode-test-scenario "text")))))
           (gone '((id . "claude-opus-5-5") (providerID . "ai-gateway-anthropic")))
           (opencode-last-model gone)
           (opencode-test-routes
            (cons (list 'post "\\`/api/session\\'" (lambda (_) `((data . ,info))))
                  (opencode-test-agent-routes))))
      (cl-flet ((created-body ()
                  (setq opencode-test-requests nil)
                  (opencode-session-create :directory opencode-test-workspace :agent "review"
                                           :no-display t)
                  (kill-buffer (gethash (alist-get 'id info) opencode-session-buffers))
                  (car (opencode-test-requests-to 'post "/api/session"))))
        (should-not (assq 'model (created-body)))
        (should (opencode-model-unavailable-p gone opencode-test-workspace))
        (should (equal opencode-last-model gone))
        (clrhash opencode--catalogs)
        (let ((opencode-test-routes
               (cons (list 'get "\\`/api/model\\'" (lambda (_) '(:error 500 "Broken")))
                     opencode-test-routes)))
          (should (equal (alist-get 'model (created-body)) gone)))))))

(ert-deftest opencode-test-send-keeps-last-model ()
  "Sending a prompt chooses no model: new sessions keep starting on the last pick.
Prompts of a session running another model, as a reply in an older
session or a scheduled prompt, leave `opencode-last-model' alone; a
switch of model changes it."
  (opencode-test-with-server
   (let ((picked '((id . "gpt-6-luna") (providerID . "openai")))
         (other '((id . "claude-opus-5-5") (providerID . "ai-gateway-anthropic") (variant . "high"))))
     (let ((opencode-last-model picked))
       (with-current-buffer (opencode-test-open-empty (opencode-test-scenario "text"))
         (setq opencode-session-model other)
         (opencode-session-send "hello")
         (opencode-session-send "scheduled check" :show t :accept-thinking-loss t)
         (should (equal opencode-last-model picked))
         (opencode-switch-model '((id . "gpt-6-sol") (providerID . "openai")) :then #'ignore)
         (should (equal opencode-last-model '((id . "gpt-6-sol") (providerID . "openai"))))
         ;; The switch is the pick of the session's project too.
         (should (equal opencode-project-picks
                        (list (cons (opencode-project-key (opencode-location))
                                    '((id . "gpt-6-sol") (providerID . "openai")))))))))))

(ert-deftest opencode-test-project-key ()
  "Linked worktrees share their main checkout's key; a folder outside Git keys itself.
The files Git keeps are read, without running Git."
  (let* ((root (file-name-as-directory (make-temp-file "opencode-projects-" t)))
         (main (file-name-as-directory (expand-file-name "main" root)))
         (worktree (file-name-as-directory (expand-file-name "feature" root)))
         (plain (file-name-as-directory (expand-file-name "plain" root)))
         (opencode--project-keys (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git/worktrees/feature" main) t)
          (make-directory (expand-file-name "src/deep" main) t)
          (make-directory (expand-file-name "lib" worktree) t)
          (make-directory plain t)
          (with-temp-file (expand-file-name ".git" worktree)
            (insert "gitdir: " (expand-file-name ".git/worktrees/feature" main) "\n"))
          (with-temp-file (expand-file-name ".git/worktrees/feature/commondir" main)
            (insert "../..\n"))
          (let ((key (opencode-normalize-directory main)))
            (should (equal (opencode-project-key main) key))
            (should (equal (opencode-project-key (expand-file-name "src/deep" main)) key))
            (should (equal (opencode-project-key worktree) key))
            (should (equal (opencode-project-key (expand-file-name "lib" worktree)) key)))
          (should (equal (opencode-project-key plain) (opencode-normalize-directory plain))))
      (delete-directory root t))))

(defconst opencode-test-shared-models
  '(((id . "claude-opus-5.5") (providerID . "github-copilot")
     (variants . [((id . "high")) ((id . "max"))]))
    ((id . "claude-opus-5-5") (providerID . "prodsec-gateway")
     (variants . [((id . "high"))]))
    ((id . "gpt-6-sol") (providerID . "github-copilot")
     (variants . [((id . "low")) ((id . "high"))]))
    ((id . "gpt-6-sol") (providerID . "secateur-gateway")
     (variants . [((id . "low")) ((id . "high")) ((id . "xhigh"))]))
    ((id . "glm-6") (providerID . "secateur-gateway")))
  "Model catalog of `opencode-test-project-provider': models several providers serve.")

(ert-deftest opencode-test-project-provider ()
  "A project's new sessions run the model chosen last, served by the project's provider.
Failing that provider's offering of the model, the project's own pick
applies, else the model chosen last; one the catalog lacks is skipped."
  (opencode-test-with-server
   (let* ((root (file-name-as-directory (make-temp-file "opencode-projects-" t)))
          (drover (file-name-as-directory (expand-file-name "drover" root)))
          (aegis (file-name-as-directory (expand-file-name "aegis" root)))
          (other (file-name-as-directory (expand-file-name "other" root)))
          (opencode--project-keys (make-hash-table :test #'equal))
          (opencode-last-model nil)
          (opencode-model-identity-function
           (lambda (model) (string-replace "." "-" (alist-get 'id model))))
          (catalog opencode-test-shared-models)
          (opencode-test-routes
           (cons (list 'get "\\`/api/model\\'" (lambda (_) `((data . ,(vconcat catalog)))))
                 opencode-test-routes)))
     (unwind-protect
         (cl-flet ((fetch ()
                     (clrhash opencode--catalogs)
                     (dolist (directory (list drover aegis other))
                       (opencode-catalog-fetch 'model #'ignore directory))))
           (dolist (directory (list drover aegis other))
             (make-directory directory t))
           (fetch)
           (should-not (opencode-last-pick drover))
           (opencode-record-pick '((id . "claude-opus-5.5") (providerID . "github-copilot") (variant . "max"))
                                 drover)
           (opencode-record-pick '((id . "claude-opus-5-5") (providerID . "prodsec-gateway") (variant . "high"))
                                 aegis)
           (should (equal opencode-last-model
                          '((id . "claude-opus-5-5") (providerID . "prodsec-gateway") (variant . "high"))))
           ;; The model chosen last, spelt as Copilot spells it, with the effort it offers.
           (should (equal (opencode-last-pick drover)
                          '((id . "claude-opus-5.5") (providerID . "github-copilot") (variant . "high"))))
           (should (equal (opencode-last-pick aegis) opencode-last-model))
           (should (equal (opencode-last-pick other) opencode-last-model))
           ;; The effort Copilot lacks gives its default.
           (opencode-record-pick '((id . "gpt-6-sol") (providerID . "secateur-gateway") (variant . "xhigh"))
                                 aegis)
           (should (equal (opencode-last-pick drover) '((id . "gpt-6-sol") (providerID . "github-copilot"))))
           ;; A model Copilot does not serve: Drover's own pick.
           (opencode-record-pick '((id . "glm-6") (providerID . "secateur-gateway")) aegis)
           (should (equal (opencode-last-pick drover)
                          '((id . "claude-opus-5.5") (providerID . "github-copilot") (variant . "max"))))
           ;; Before the catalog is fetched, nothing tells Copilot serves it.
           (opencode-record-pick '((id . "gpt-6-sol") (providerID . "secateur-gateway")) aegis)
           (clrhash opencode--catalogs)
           (should (equal (opencode-last-pick drover)
                          '((id . "claude-opus-5.5") (providerID . "github-copilot") (variant . "max"))))
           ;; Copilot down: the model chosen last, on its own provider.
           (setq catalog (seq-remove (lambda (model) (equal (alist-get 'providerID model) "github-copilot"))
                                     opencode-test-shared-models))
           (fetch)
           (should (equal (opencode-last-pick drover) '((id . "gpt-6-sol") (providerID . "secateur-gateway"))))
           ;; Every pick gone: the service decides.
           (setq catalog '(((id . "big-pickle") (providerID . "opencode"))))
           (fetch)
           (should-not (opencode-last-pick drover))
           (should (equal (mapcar #'car opencode-project-picks)
                          (list (opencode-project-key aegis) (opencode-project-key drover)))))
       (delete-directory root t)))))

(ert-deftest opencode-test-last-pick-served-elsewhere ()
  "A pick the catalog lacks gives way to the same model elsewhere, else to an older pick.
The providers chosen last serve it first, with the pick's variant when
they offer it.  The picks stay, to apply again once the catalog lists
them; before it is fetched, nothing proves them unavailable."
  (opencode-test-with-server
    (let* ((root (file-name-as-directory (make-temp-file "opencode-projects-" t)))
           (secateur (file-name-as-directory (expand-file-name "secateur" root)))
           (drover (file-name-as-directory (expand-file-name "drover" root)))
           (other (file-name-as-directory (expand-file-name "other" root)))
           (opencode--project-keys (make-hash-table :test #'equal))
           (opencode-last-model nil)
           (opencode-model-identity-function
            (lambda (model) (string-replace "." "-" (alist-get 'id model))))
           (opencode-test-routes
            (cons (list 'get "\\`/api/model\\'" (lambda (_) `((data . ,(vconcat opencode-test-shared-models)))))
                  opencode-test-routes))
           (gone '((id . "claude-opus-5-5") (providerID . "secateur-gateway-anthropic") (variant . "high")))
           (older '((id . "gpt-6-sol") (providerID . "github-copilot")))
           (unserved '((id . "claude-mythos-5") (providerID . "secateur-gateway-anthropic"))))
      (unwind-protect
          (progn
            (dolist (directory (list secateur drover other))
              (make-directory directory t)
              (opencode-catalog-fetch 'model #'ignore directory))
            (opencode-record-pick older other)
            (opencode-record-pick gone secateur)
            ;; Copilot, chosen in another project, serves the model, at the effort chosen.
            (should (equal (opencode--resolve-last-pick secateur)
                           (list :wanted gone
                                 :model '((id . "claude-opus-5.5") (providerID . "github-copilot")
                                          (variant . "high")))))
            ;; The ProdSec gateway, chosen since, comes first.
            (opencode-record-pick '((id . "glm-6") (providerID . "prodsec-gateway")) drover)
            (should (equal (opencode--resolve-last-pick secateur)
                           (list :wanted gone
                                 :model '((id . "claude-opus-5-5") (providerID . "prodsec-gateway")
                                          (variant . "high")))))
            ;; A model nobody serves: the newest pick the catalog lists.
            (opencode-record-pick unserved secateur)
            (should (equal (opencode--resolve-last-pick secateur) (list :wanted unserved :model older)))
            (should (equal (opencode-last-pick secateur) older))
            (should (equal opencode-last-model unserved))
            (should (equal (mapcar #'cdr opencode-project-picks)
                           (list unserved '((id . "glm-6") (providerID . "prodsec-gateway")) older)))
            ;; Before the catalog is fetched, the pick applies.
            (clrhash opencode--catalogs)
            (should (equal (opencode--resolve-last-pick secateur) (list :wanted unserved :model unserved)))
            ;; No model ever chosen: the service decides, as it always did.
            (let ((opencode-last-model nil)
                  (opencode-project-picks nil))
              (should (equal (opencode--resolve-last-pick secateur) '(:wanted nil :model nil)))))
        (delete-directory root t)))))

(ert-deftest opencode-test-create-tells-fallback ()
  "A session not running the model chosen last tells which model it runs instead.
The echo area says so, and the buffer keeps the note.  The model the
service chooses is named as the service names its default.  A session
on the model chosen last, a model given or an agent's pin tells
nothing."
  (opencode-test-with-server
    (let* ((info (alist-get 'data (opencode-test-fixture
                                   (format "session-%s.json" (opencode-test-scenario "text")))))
           (gone '((id . "claude-opus-5-5") (providerID . "secateur-gateway-anthropic") (variant . "high")))
           (opencode-last-model gone)
           (opencode-model-identity-function
            (lambda (model) (string-replace "." "-" (alist-get 'id model))))
           (copilot '((id . "claude-opus-5.5") (providerID . "github-copilot") (name . "Claude Opus 5.5")
                      (variants . [((id . "high")) ((id . "max"))])))
           (pickle '((id . "big-pickle") (providerID . "opencode") (name . "Big Pickle")))
           (catalog (list copilot pickle))
           (opencode-test-routes
            (append (list (list 'post "\\`/api/session\\'" (lambda (_) `((data . ,info))))
                          (list 'get "\\`/api/model\\'" (lambda (_) `((data . ,(vconcat catalog)))))
                          (list 'get "\\`/api/model/default\\'" (lambda (_) `((data . ,pickle))))
                          (list 'get "\\`/api/provider\\'"
                                (lambda (_) '((data . [((id . "github-copilot") (name . "GitHub Copilot"))
                                                       ((id . "opencode") (name . "OpenCode"))])))))
                    (opencode-test-agent-routes)))
           (where (abbreviate-file-name (opencode-normalize-directory opencode-test-workspace)))
           (messages nil)
           (note nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest arguments)
                   (when format (push (apply #'format-message format arguments) messages))
                   nil)))
        (cl-flet ((created-model (&rest arguments)
                    (setq opencode-test-requests nil messages nil note nil)
                    (clrhash opencode--catalogs)
                    (apply #'opencode-session-create :directory opencode-test-workspace :no-display t
                           :callback (lambda (_) (setq note opencode-session-start-note))
                           arguments)
                    (kill-buffer (gethash (alist-get 'id info) opencode-session-buffers))
                    (alist-get 'model (car (opencode-test-requests-to 'post "/api/session")))))
          (should (equal (created-model :agent "review")
                         '((id . "claude-opus-5.5") (providerID . "github-copilot") (variant . "high"))))
          (should (equal note (format "claude-opus-5-5 (high) by secateur-gateway-anthropic, the model chosen last, is not available in %s: the session runs Claude Opus 5.5 (high) by GitHub Copilot"
                                      where)))
          (should (equal messages (list (concat "OpenCode: " note))))
          ;; Nothing chosen lately is available: the service's default runs.
          (setq catalog (list pickle))
          (should-not (created-model :agent "review"))
          (should (equal note (format "claude-opus-5-5 (high) by secateur-gateway-anthropic, the model chosen last, is not available in %s, nor is any model chosen lately: the session runs the service's default, Big Pickle by OpenCode"
                                      where)))
          (should (equal messages (list (concat "OpenCode: " note))))
          ;; An agent's pin, or a model given, is no fallback.
          (should (equal (created-model :agent "plan") opencode-test-pinned-model))
          (should-not note)
          (should (equal (created-model :agent "review" :pick nil
                                        :model '((id . "claude-opus-5.5") (providerID . "github-copilot")))
                         '((id . "claude-opus-5.5") (providerID . "github-copilot"))))
          (should-not messages)
          ;; The model chosen last, available.
          (setq opencode-last-model '((id . "big-pickle") (providerID . "opencode")))
          (should (equal (created-model :agent "review") opencode-last-model))
          (should-not note)
          (should-not messages))))))

(ert-deftest opencode-test-create-records-project-pick ()
  "A session created on a model makes it its project's pick, unless told not to choose it."
  (opencode-test-with-server
   (let* ((info (alist-get 'data (opencode-test-fixture
                                  (format "session-%s.json" (opencode-test-scenario "text")))))
          (opencode-test-routes
           (cons (list 'post "\\`/api/session\\'" (lambda (_) `((data . ,info))))
                 (opencode-test-agent-routes)))
          (picked '((id . "gpt-6-luna") (providerID . "openai")))
          (opencode-last-model picked)
          (explicit '((id . "gpt-6-sol") (providerID . "openai"))))
     (cl-flet ((create (&rest arguments)
                 (apply #'opencode-session-create :directory opencode-test-workspace :no-display t arguments)
                 (kill-buffer (gethash (alist-get 'id info) opencode-session-buffers))))
       (create :model explicit :pick nil)
       (should (equal opencode-last-model picked))
       (should-not opencode-project-picks)
       (create :model explicit)
       (should (equal opencode-last-model explicit))
       (should (equal opencode-project-picks
                      (list (cons (opencode-project-key opencode-test-workspace) explicit))))))))

(ert-deftest opencode-test-create-capital-drive ()
  "A session is created in its directory spelled with a capital drive letter."
  (skip-unless (memq system-type '(windows-nt ms-dos)))
  (opencode-test-with-server
    (let* ((info (alist-get 'data (opencode-test-fixture
                                   (format "session-%s.json" (opencode-test-scenario "text")))))
           (opencode-test-routes
            (cons (list 'post "\\`/api/session\\'" (lambda (_) `((data . ,info))))
                  (opencode-test-agent-routes))))
      (opencode-session-create :directory (opencode-test-lowercase-drive opencode-test-workspace)
                               :no-display t)
      (kill-buffer (gethash (alist-get 'id info) opencode-session-buffers))
      (should (opencode-test-capital-drive-p
               (alist-get 'directory
                          (alist-get 'location (car (opencode-test-requests-to 'post "/api/session")))))))))

(ert-deftest opencode-test-switch-agent-follows-pin ()
  "Switching to an agent that pins a model switches to that model, then calls back."
  (opencode-test-with-server
    (let ((opencode-test-routes (opencode-test-agent-routes))
          (opencode-last-model nil)
          (done nil))
      (with-current-buffer (opencode-test-open (opencode-test-scenario "text"))
        (setq opencode-test-requests nil)
        (opencode-switch-agent "plan" :then (lambda () (setq done (current-buffer))))
        (should (eq done (current-buffer)))
        (should (equal (opencode-test-requests-to 'post "/agent") '(((agent . "plan")))))
        (should (equal (opencode-test-requests-to 'post "/model") `(((model . ,opencode-test-pinned-model)))))
        (should (equal opencode-session-agent "plan"))
        (should (equal opencode-session-model opencode-test-pinned-model))
        (should (equal opencode-last-model opencode-test-pinned-model))
        ;; An agent without a pin keeps the session's model.
        (setq opencode-test-requests nil done nil)
        (opencode-switch-agent "review" :then (lambda () (setq done t)))
        (should done)
        (should-not (opencode-test-requests-to 'post "/model"))
        ;; An explicit model replaces the pin rather than following it.
        (let ((explicit '((id . "gpt-6-sol") (providerID . "openai"))))
          (setq opencode-test-requests nil)
          (opencode-switch-agent "plan" :model explicit)
          (should (equal (opencode-test-requests-to 'post "/model") `(((model . ,explicit)))))
          (should (equal opencode-session-model explicit)))))))

(ert-deftest opencode-test-switch-agent-refuses-unknown ()
  "An agent the session cannot run is refused before the service, which would select it."
  (opencode-test-with-server
    (let ((opencode-test-routes (opencode-test-agent-routes))
          (failure nil))
      (with-current-buffer (opencode-test-open (opencode-test-scenario "text"))
        (setq opencode-test-requests nil)
        (dolist (agent '("general" "title" "nope"))
          (setq failure nil)
          (opencode-switch-agent agent :then (lambda () (ert-fail "Switched"))
                                 :else (lambda (error) (setq failure error)))
          (should (string-match-p (format "cannot run as agent %s" agent) (opencode-error-describe failure))))
        (should-not (opencode-test-requests-to 'post "/agent"))))))

(ert-deftest opencode-test-switch-model-same-skips ()
  "Selecting the model and variant a session runs sends nothing, and calls back."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open (opencode-test-scenario "text"))
      (let ((done nil)
            (same (copy-tree opencode-session-model)))
        (setq opencode-test-requests nil)
        (opencode-switch-model same :then (lambda () (setq done t)))
        (should done)
        (should-not (opencode-test-requests-to 'post "/model"))
        (opencode-switch-model (assq-delete-all 'variant same) :then #'ignore)
        (should (opencode-test-requests-to 'post "/model"))))))

(ert-deftest opencode-test-open-connects-events ()
  "Opening a session opens the event stream it follows."
  (opencode-test-with-server
    (let ((connects 0))
      (cl-letf (((symbol-function 'opencode-events-connect) (lambda (&rest _) (cl-incf connects))))
        (opencode-test-open (opencode-test-scenario "text"))
        (should (> connects 0))))))

(ert-deftest opencode-test-prompts-ask-for-stale-thinking ()
  "Prompts and commands ask the server to refuse stale thinking unless they consent."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-empty (opencode-test-scenario "text"))
      (opencode-session-send "plain")
      (should (equal (alist-get 'metadata (plist-get (car opencode-test-requests) :body))
                     '((thinkingLoss . "ask"))))
      (opencode-session-send "tagged" :metadata '((source . "scheduler")))
      (should (equal (alist-get 'metadata (plist-get (car opencode-test-requests) :body))
                     '((thinkingLoss . "ask") (source . "scheduler"))))
      (opencode-session-command "review" "HEAD" :accept-thinking-loss t)
      ;; A command's prompt tells the command, for every client showing it.
      (should (equal (alist-get 'metadata (plist-get (car opencode-test-requests) :body))
                     '((thinkingLoss . "accept") (emacsCommand . "/review HEAD")))))))

(ert-deftest opencode-test-transcript-pages ()
  "A transcript spread over pages replays whole; later pages ask by cursor alone."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "shell"))
           (whole (opencode-test-text (opencode-test-open id)))
           (messages (alist-get 'data (opencode-test-fixture (format "messages-%s.json" id))))
           (half (/ (length messages) 2))
           (opencode-test-routes
            (cons (list 'get "/message\\'"
                        (lambda (request)
                          (pcase (alist-get 'cursor (plist-get request :query))
                            ('nil `((data . ,(seq-take messages half)) (cursor (next . "c1"))))
                            ("c1" `((data . ,(seq-drop messages half)) (cursor (next . "c2"))))
                            (_ '((data) (cursor (next . "c3")))))))
                  opencode-test-routes)))
      (should (> half 0))
      (kill-buffer (gethash id opencode-session-buffers))
      (setq opencode-test-requests nil)
      (should (equal (opencode-test-text (opencode-test-open id)) whole))
      (let ((pages (seq-filter (lambda (request) (string-suffix-p "/message" (plist-get request :path)))
                               (reverse opencode-test-requests))))
        (should (= (length pages) 3))
        (should (assq 'order (plist-get (car pages) :query)))
        (dolist (page (cdr pages))
          (should-not (opencode-test-cursor-with-order-p page)))))))

(ert-deftest opencode-test-session-command-requests ()
  "Each session command asks the service with the route and body it documents."
  (opencode-test-with-server
    (let* ((other (alist-get 'data (opencode-test-fixture
                                    (format "session-%s.json" (opencode-test-scenario "shell")))))
           (opencode-test-routes
            (append (list (list 'post "/fork\\'" (lambda (_) `((data . ,other))))
                          (list 'post "/interrupt\\'" (lambda (_) '((interrupted . t)))))
                    opencode-test-routes)))
      (with-current-buffer (opencode-test-open (opencode-test-scenario "text"))
        (let ((id opencode-session-id)
              (prompt (text-property-any (point-min) (opencode-pmark) 'opencode-prompt t)))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Renamed"))
                    ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                    ((symbol-function 'switch-to-buffer) #'ignore))
            (setq opencode-test-requests nil)
            (opencode-interrupt)
            (opencode-rename-session)
            (opencode-compact-session)
            (goto-char prompt)
            (opencode-fork-session)
            (opencode-revert-to-point)
            (opencode-revert-clear)
            (opencode-delete-session))
          (should (equal (mapcar (lambda (request)
                                   (list (plist-get request :method)
                                         (string-remove-prefix (concat "/api/session/" id)
                                                               (plist-get request :path))))
                                 (seq-filter (lambda (request)
                                               (string-prefix-p (concat "/api/session/" id)
                                                                (plist-get request :path)))
                                             (reverse opencode-test-requests)))
                         '((post "/interrupt") (patch "") (post "/compact") (post "/fork")
                           (post "/revert/stage") (delete "/revert") (delete ""))))
          (should (equal (plist-get (seq-find (lambda (request) (eq (plist-get request :method) 'patch))
                                              opencode-test-requests)
                                    :body)
                         '((title . "Renamed"))))
          (should (alist-get 'before (plist-get (seq-find (lambda (request)
                                                            (string-suffix-p "/fork" (plist-get request :path)))
                                                          opencode-test-requests)
                                                :body))))))))

(ert-deftest opencode-test-session-actions-without-buffer ()
  "Sessions are renamed, compacted, forked and deleted by ID, without a buffer."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (fork (alist-get 'data (opencode-test-fixture
                                   (format "session-%s.json" (opencode-test-scenario "shell")))))
           (opencode-test-routes (cons (list 'post "/fork\\'" (lambda (_) `((data . ,fork))))
                                       opencode-test-routes))
           (shown nil))
      (puthash id (list :id id :title "Registered title" :directory opencode-test-workspace)
               opencode-state--sessions)
      (cl-letf (((symbol-function 'switch-to-buffer) (lambda (buffer &rest _) (setq shown buffer)))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "Asked")))
                ((symbol-function 'read-string)
                 (lambda (_prompt initial &rest _) (should (equal initial "Registered title")) "Read title")))
        (with-temp-buffer
          (opencode-rename-session id "New title")
          (opencode-rename-session id)
          (opencode-session-compact id)
          (opencode-session-fork id)
          (opencode-session-fork id "msg_cut")
          (opencode-session-delete id)))
      (should (equal (mapcar (lambda (request)
                               (list (plist-get request :method)
                                     (string-remove-prefix (concat "/api/session/" id) (plist-get request :path))
                                     (let ((body (plist-get request :body)))
                                       (if (hash-table-p body) 'empty body))))
                             (seq-filter (lambda (request)
                                           (string-prefix-p (concat "/api/session/" id) (plist-get request :path)))
                                         (reverse opencode-test-requests)))
                     '((patch "" ((title . "New title")))
                       (patch "" ((title . "Read title")))
                       (post "/compact" empty)
                       (post "/fork" empty)
                       (post "/fork" ((before . "msg_cut")))
                       (delete "" nil))))
      ;; The fork is shown in the selected window.
      (should (eq shown (gethash (alist-get 'id fork) opencode-session-buffers))))))

(ert-deftest opencode-test-delete-session-confirms ()
  "Deleting asks first, naming the session, then kills its buffer."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-test-open id))
           (answer nil)
           (asked nil))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (setq asked prompt) answer)))
        (with-current-buffer buffer
          (setq opencode-test-requests nil)
          (opencode-delete-session)
          (should (string-match-p (regexp-quote (opencode-test-session-title id)) asked))
          (should-not opencode-test-requests)
          (setq answer t)
          (opencode-delete-session)))
      (should (equal (mapcar (lambda (request) (list (plist-get request :method) (plist-get request :path)))
                             opencode-test-requests)
                     `((delete ,(concat "/api/session/" id)))))
      (should-not (buffer-live-p buffer)))))

(ert-deftest opencode-test-boundary-drops-tool-steps ()
  "A fork or revert at a prompt cuts before its answer's first step, tool calls included."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "read-tools"))
           (messages (alist-get 'data (opencode-test-fixture (format "messages-%s.json" id))))
           (user (seq-position messages "user" (lambda (message type) (equal (alist-get 'type message) type))))
           (answer (alist-get 'id (nth (1+ user) messages))))
      (with-current-buffer (opencode-test-open id)
        (should (equal (alist-get 'type (nth (1+ user) messages)) "assistant"))
        (should (opencode-tool-blocks))
        (let ((prompt (text-property-any (point-min) (opencode-pmark) 'opencode-prompt t)))
          (should (equal (opencode--message-boundary prompt) answer)))
        ;; Within the answer, the cut keeps it: the next prompt starts what is dropped.
        (let ((block (car (sort (opencode-tool-blocks) :key #'overlay-start))))
          (should (equal (opencode-message-at (overlay-start block)) answer)))))))

(ert-deftest opencode-test-pickers-wait-for-catalogs ()
  "Commands that prompt with a catalog fetch it first, then ask."
  (opencode-test-with-server
    (let ((opencode-test-routes (opencode-test-agent-routes)))
      (with-current-buffer (opencode-test-open (opencode-test-scenario "text"))
        (let ((offered nil))
          (cl-letf (((symbol-function 'opencode-annotated-completion)
                     (lambda (_prompt entries) (setq offered (mapcar #'car entries)) nil)))
            (clrhash opencode--catalogs)
            (goto-char (opencode-pmark))
            (opencode-insert-slash-command)
            (should offered)
            (setq offered nil)
            (clrhash opencode--catalogs)
            ;; More than two agents to choose from are offered.
            (opencode-select-agent)
            (should (equal offered '("build" "plan" "review")))))))))

(ert-deftest opencode-test-report-error ()
  "Errors of asynchronous callbacks are reported like a command's, never exiting Emacs."
  (let ((calls nil))
    (let ((command-error-function (lambda (&rest arguments) (push arguments calls))))
      ;; Batch Emacs has no frame to show it in.
      (opencode-report-error "first")
      (should-not calls)
      (with-current-buffer "*Messages*"
        (should (string-match-p "^first$" (buffer-string))))
      (let ((noninteractive nil))
        (cl-letf (((symbol-function 'frame-initial-p) #'ignore))
          (opencode-report-error "second")))
      (should (equal calls '(((user-error "second") "" nil)))))))

(ert-deftest opencode-test-open-missing-session ()
  "Opening a session the server does not know reaches the error callback."
  (opencode-test-with-server
    (let (failure)
      (opencode-session-open-by-id "ses_missing" :no-display t
                                   :callback (lambda (_) (ert-fail "Opened"))
                                   :else (lambda (error) (setq failure error)))
      (should (eql (opencode-error-status failure) 404)))))

(ert-deftest opencode-test-generated-ids-ascend ()
  "Generated message IDs have the server's layout and sort by creation."
  (let ((first (opencode-generate-id "msg_"))
        (second (opencode-generate-id "msg_")))
    (should (string-match-p "\\`msg_[0-9a-f]\\{12\\}[0-9A-Za-z]\\{14\\}\\'" first))
    (should (string< first second))))

(ert-deftest opencode-test-icons-are-glyphs ()
  "Every tool and status icon is one Nerd Font glyph."
  (dolist (tool '("read" "write" "edit" "patch" "shell" "grep" "glob" "websearch" "webfetch"
                  "question" "skill" "execute" "subagent" "slack_send_message"))
    (should (= (length (opencode-tool-icon tool)) 1)))
  (should (= (length (opencode-tool-icon "subagent" '((agent . "explore")))) 1))
  (should (= (length (opencode-pending-prompt-icon)) 1))
  (dolist (entry opencode-provider-icons)
    (should (= (length (cdr entry)) 1))))

(ert-deftest opencode-test-tool-display-functions ()
  "A tool's display function shows its calls in full, or defers to the default with nil."
  (let ((opencode-tool-display-functions
         `(("slack_post" . ,(lambda (input) (and (alist-get 'text input) (concat "To C1: " (alist-get 'text input))))))))
    (should (equal (opencode-format-tool-call "slack_post" '((channel . "C1") (text . "hi")))
                   "To C1: hi"))
    (should (equal (opencode-format-tool-call "slack_post" '((channel . "C1") (ts . "1")))
                   "slack_post [channel=C1, ts=1]"))
    (should (equal (opencode-format-tool-call "websearch" '((query . "x")))
                   "websearch \"x\"")))
  (let ((opencode-tool-display-functions `(("slack_post" . ,(lambda (_) (error "No cache"))))))
    (should (equal (opencode-format-tool-call "slack_post" '((channel . "C1") (ts . "1")))
                   "slack_post [channel=C1, ts=1]"))))

(ert-deftest opencode-test-edit-call-shows-diff ()
  "An edit call displays the diff from its old text to its new one."
  (should (equal (opencode-format-tool-call "edit" '((path . "notes.txt") (oldString . "a\nb") (newString . "a\nc")))
                 (concat "edit notes.txt:\n"
                         (opencode-fenced-block "@@ -1,2 +1,2 @@\n a\n-b\n+c\n" "diff")))))

(ert-deftest opencode-test-execute-describes-its-calls ()
  "A code mode program is described by the calls it made, by its first line before the first."
  (let* ((opencode-tool-summary-functions
          `(("slack_post" . ,(lambda (input) (format "Post in %s" (alist-get 'channel input))))
            ("slack_health" . ,(lambda (_) "Check the connection"))))
         (input '((code . "const e = 1;\nreturn await tools.slack.post({channel: \"C1\"})")))
         (post '((tool . "slack.post") (status . "completed") (input (channel . "C1"))))
         (eval '((tool . "anvil-eval.emacs-eval-read") (status . "error") (input (expression . "(+ 1 2)")))))
    (cl-flet ((summary (metadata &rest data)
                (substring-no-properties
                 (opencode-tool-collapsed-summary
                  (append data (list :type 'tool :tool "execute" :input input
                                     :status "completed" :metadata metadata))))))
      (should (string-suffix-p " const e = 1;" (summary nil)))
      (should (string-suffix-p " Post in C1" (summary `((toolCalls ,post)))))
      (should (string-suffix-p " anvil-eval.emacs-eval-read (+ 1 2) · 1 failed"
                               (summary `((toolCalls ,eval)))))
      (should (string-suffix-p " 3 calls · 2 slack.post · 1 anvil-eval.emacs-eval-read · 1 failed"
                               (summary `((toolCalls ,post ,eval ,post)))))
      (should (string-suffix-p " …" (summary `((toolCalls ,post)) :status "streaming")))
      ;; A program that throws ends its call as a success.
      (should (string-search "\uf057 Post in C1" (summary `((toolCalls ,post) (error . t)))))
      (should (eq (opencode-block-face `(:type tool :tool "execute" :status "completed"
                                               :metadata ((toolCalls ,post) (error . t))))
                  'error))
      (should (string-suffix-p " Post in C1" (summary `((toolCalls ,post)) :error '((message . "boom"))))))
    (should (opencode-block-calls-p `(:tool "execute" :metadata ((toolCalls ,post))) '("slack_post")))
    ;; A call without arguments is described by its tool's function too.
    (should (string-suffix-p " slack.health  Check the connection"
                             (substring-no-properties
                              (opencode-child-summary '(:type tool :child 0 :tool "slack_health"
                                                              :path "slack.health" :status "completed")))))
    (should (opencode-block-calls-p '(:tool "slack_post") '("slack_post")))
    (should-not (opencode-block-calls-p `(:tool "execute" :metadata ((toolCalls ,eval))) '("slack_post")))
    (should (equal (substring-no-properties
                    (opencode-execute-input-lines
                     '((ids "a" "b") (opts (deep . t)) (n . 3) (none) (body . "line 1\nline 2\n"))))
                   (concat "ids: [\"a\",\"b\"]\nopts: {\"deep\":true}\nn: 3\nnone: null\n"
                           "body:\n  line 1\n  line 2")))
    (should-not (opencode-execute-input-lines nil '("*")))
    (should (equal (opencode-execute-input-lines nil '("a" "b")) "resources: a, b"))))

(ert-deftest opencode-test-execute-shows-its-calls ()
  "A code mode program's block holds its calls as child blocks, drawn as their tools draw them, then the program."
  (opencode-test-with-server
   (let* ((session (opencode-test-scenario "text"))
          (buffer (opencode-test-open-empty session))
          (base `((sessionID . ,session) (assistantMessageID . "msg_code") (id . "call_code")))
          (code "return await tools.slack.post({channel: \"C1\", text: \"hi\"})")
          (call-input '((channel . "C1") (text . "hi")))
          (opencode-tool-summary-functions
           `(("slack_post" . ,(lambda (input) (format "Post in %s — %s" (alist-get 'channel input)
                                                      (alist-get 'text input))))))
          (opencode-tool-display-functions
           `(("slack_post" . ,(lambda (input)
                                (opencode-fontify-as (format "To  %s\nText  %s" (alist-get 'channel input)
                                                             (alist-get 'text input))
                                                     'verbatim))))))
     (opencode-test-turn session "started")
     (opencode-test-dispatch
      `(((type . "session.tool.input.started") (data ,@base (name . "execute")))
        ((type . "session.tool.called") (data ,@base (input (code . ,code))))))
     (with-current-buffer buffer
       (let ((block (opencode-block "call_code")))
         ;; Live, the program's block is open, its program alone so far.
         (should (overlay-get block 'opencode-expanded))
         (should (equal (opencode-test-children block) '(program)))
         (should (string-suffix-p code (opencode-test-summary-text block)))
         (opencode-test-dispatch
          `(((type . "session.tool.progress")
             (data ,@base (metadata (toolCalls ((tool . "slack.post") (status . "running")
                                                (input ,@call-input))))))))
         (should (string-suffix-p "Post in C1 — hi" (opencode-test-summary-text block)))
         (should (equal (opencode-test-children block) '(0 program)))
         (let ((post (car (overlay-get block 'opencode-children))))
           (should (string-suffix-p " slack.post  Post in C1 — hi" (opencode-test-summary-text post)))
           (should (equal (overlay-get post 'before-string)
                          (concat "  " (opencode-disclosure-string nil 'opencode-tool-running-margin))))
           (should (eq (opencode-block-face (opencode-block-data post)) 'opencode-tool-running-margin))
           (opencode-expand-block post))
         (opencode-test-dispatch
          `(((type . "session.tool.success")
             (data ,@base (content ((type . "text") (text . "ok")))
                   (metadata (toolCalls ((tool . "slack.post") (status . "completed") (input ,@call-input))
                                        ((tool . "fetch") (status . "error")
                                         (input (method . "GET") (url . "https://example.com")))))))))
         (should (string-suffix-p "2 calls · 1 slack.post · 1 fetch · 1 failed" (opencode-test-summary-text block)))
         (should (eq (opencode-block-face (opencode-block-data block)) 'opencode-tool-margin-highlight))
         (should (equal (opencode-test-children block) '(0 1 program)))
         (pcase-let ((`(,post ,fetch ,program) (overlay-get block 'opencode-children)))
           ;; The call expanded while it ran stays so as the block is drawn again.
           (should (overlay-get post 'opencode-expanded))
           (should (string-search "slack.post  Post in C1 — hi\nTo  C1\nText  hi\n"
                                  (opencode-test-text buffer)))
           (should (eq (opencode-block-face (opencode-block-data fetch)) 'error))
           (should (string-suffix-p " fetch  \uf057 GET https://example.com" (opencode-test-summary-text fetch)))
           (should (string-suffix-p " program  return await tools.slack.post({channel: \"C1\", text: \"hi\"})"
                                    (opencode-test-summary-text program)))
           (opencode-expand-block program)
           (should (string-suffix-p (concat "```javascript\n" code "\n```\n```text\nok\n```")
                                    (substring-no-properties (opencode--expanded-content program))))
           (should (= (opencode--block-end block) (opencode--block-end program)))
           ;; A point in a child stays in it as the block is drawn again.
           (goto-char (+ (overlay-start program) 5)))
         (opencode-block-update block :output "ok again")
         (let ((program (nth 2 (overlay-get block 'opencode-children))))
           (should (overlay-get program 'opencode-expanded))
           (should (= (point) (+ (overlay-start program) 5)))
           (should (string-search "ok again" (opencode-test-text buffer))))
         ;; A program that throws ends its call as a success, which fails it.
         (opencode-block-update block :metadata '((toolCalls) (error . t)))
         (should (eq (opencode-block-face (opencode-block-data block)) 'error))
         (should (eq (opencode-block-face (opencode-block-data (car (overlay-get block 'opencode-children))))
                     'error))
         (should (string-search "1 failed" (opencode-group-summary (list block))))
         (opencode-collapse-block block)
         (should-not (overlay-get block 'opencode-children))
         (should-not (seq-some (lambda (overlay) (overlay-get overlay 'opencode-parent))
                               (overlays-in (point-min) (point-max))))
         (opencode-expand-block block)
         (should (overlay-get (car (overlay-get block 'opencode-children)) 'opencode-expanded)))))))

(ert-deftest opencode-test-fit-flush-fits-what-windows-show ()
  "Summaries written while redisplay is inhibited are fitted where windows show them.
A transcript written whole changes thousands: those far from what a
window shows, or will once redisplayed, are fitted when scrolled to."
  (opencode-test-with-server
    (let ((buffer (opencode-test-open-empty (opencode-test-scenario "shell")))
          (overlays nil))
      (with-current-buffer buffer
        (let ((inhibit-redisplay t))
          (dotimes (index 300)
            (opencode-open-block 'tool)
            (push (opencode-tool-start (format "call_fit_%d" index) "shell" '((command . "make check")) "completed")
                  overlays)))
        (setq overlays (nreverse overlays))
        (save-window-excursion
          (delete-other-windows)
          (set-window-buffer (selected-window) buffer)
          (set-window-start (selected-window) (point-min))
          (set-window-point (selected-window) (point-min))
          (opencode--fit-flush buffer)
          (should (overlay-get (car overlays) 'opencode-fit-state))
          (should-not (overlay-get (car (last overlays)) 'opencode-fit-state))
          (opencode--fit-visible (selected-window) (overlay-start (car (last overlays))))
          (should (overlay-get (car (last overlays)) 'opencode-fit-state))
          ;; What a window following output brings into view is fitted.
          (set-window-point (selected-window) (point-max))
          (let ((inhibit-redisplay t))
            (opencode-block-update (car (last overlays)) :status "error" :error '((message . "failed"))))
          (should-not (overlay-get (car (last overlays)) 'opencode-fit-state))
          (opencode--fit-flush buffer)
          (should (overlay-get (car (last overlays)) 'opencode-fit-state)))))))

(provide 'opencode-session-test)
;;; opencode-session-test.el ends here
