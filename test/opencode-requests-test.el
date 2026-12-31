;;; opencode-requests-test.el --- Tests of permissions and questions  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Code:

(require 'opencode-test-helpers)

;; Named apart from `opencode-test-capturing-messages' of the pending
;; tests, which returns BODY's value: run with every test file loaded, as
;; `make contract' runs them, a test here used that one.
(defmacro opencode-test-messages-shown (&rest body)
  "Run BODY and return the messages it showed, oldest first."
  (declare (indent 0) (debug t))
  `(let ((messages nil))
     (cl-letf (((symbol-function 'message)
                (lambda (format &rest arguments)
                  (when format (push (apply #'format-message format arguments) messages)))))
       ,@body)
     (nreverse messages)))

(ert-deftest opencode-test-permission-marks-its-tool ()
  "A permission marks its tool with why it asks; its expansion starts with the asking rule."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "permission"))
           (buffer (opencode-test-open-empty id))
           (rest (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")))
      (with-current-buffer buffer
        (should (= (length opencode-pending-permissions) 1))
        (let* ((permission (car opencode-pending-permissions))
               (overlay (opencode--permission-block permission)))
          (should (equal (plist-get permission :title) "Run rm junk.txt"))
          (should overlay)
          (should (eq (plist-get (opencode-block-data overlay) :waiting-kind) 'permission))
          (should (equal (plist-get permission :why) "rule \"rm *\": rm junk.txt"))
          (should (string-search "rule \"rm *\": rm junk.txt"
                                 (buffer-substring (overlay-start overlay) (overlay-end overlay))))
          (opencode-expand-block overlay)
          (should (string-prefix-p "Approval required\n  shell rule \"rm *\"\n\n$ rm junk.txt"
                                   (substring-no-properties (opencode--expanded-content overlay))))
          (should (opencode-pending-request-p))
          ;; Answered in another client.
          (opencode-test-dispatch-until rest "permission.replied")
          (should-not opencode-pending-permissions)
          (should-not (plist-get (opencode-block-data overlay) :waiting)))))))

;;;; Requests of a session whose directory is gone

(defun opencode-test-sync-answered (sync path answer)
  "Run SYNC in this buffer with requests to PATH answered ANSWER.
Return the messages shown, and signal unless SYNC called its callback once."
  (let* ((called 0)
         (opencode-test-routes (cons (list 'get path (lambda (_) answer)) opencode-test-routes))
         (messages (opencode-test-messages-shown
                     (funcall sync nil (lambda () (cl-incf called))))))
    (should (= called 1))
    messages))

(defconst opencode-test-location-gone
  '(:error 404 "Location not found: /tmp/gone" "LocationNotFoundError")
  "Answer of the service to a request of a session whose directory is gone.")

(ert-deftest opencode-test-permission-sync-location-gone ()
  "A session whose directory is gone has no pending permission: one shown is lost, quietly.
Any other failure is reported and keeps it."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "permission"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")
      (with-current-buffer buffer
        (should (length= opencode-pending-permissions 1))
        (should (string-prefix-p "OpenCode permission sync failed: "
                                 (car (opencode-test-sync-answered #'opencode-permission-sync "/permission\\'"
                                                                   '(:error 400 "Refused")))))
        (should (length= opencode-pending-permissions 1))
        (should-not (opencode-test-sync-answered #'opencode-permission-sync "/permission\\'"
                                                 opencode-test-location-gone))
        (should-not opencode-pending-permissions)
        (should (string-search "no longer has the permission request “Run rm junk.txt”" (buffer-string)))
        (should-not (opencode-test-sync-answered #'opencode-permission-sync "/permission\\'"
                                                 opencode-test-location-gone))))))

(ert-deftest opencode-test-form-sync-location-gone ()
  "A session whose directory is gone has no pending form: one shown is lost, quietly.
Any other failure is reported and keeps it."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id)))
      (with-current-buffer buffer
        (opencode-form-queue (opencode-test-five-questions id))
        (should (length= opencode-pending-forms 1))
        (should (string-prefix-p "OpenCode question sync failed: "
                                 (car (opencode-test-sync-answered #'opencode-form-sync "/form\\'"
                                                                   '(:error 400 "Refused")))))
        (should (length= opencode-pending-forms 1))
        (should-not (opencode-test-sync-answered #'opencode-form-sync "/form\\'"
                                                 opencode-test-location-gone))
        (should-not opencode-pending-forms)
        (should (string-search "no longer has the question" (buffer-string)))
        (should-not (opencode-test-sync-answered #'opencode-form-sync "/form\\'"
                                                 opencode-test-location-gone))))))

;;;; Questions asked again after the service stopped

(defun opencode-test-asked-again (form id)
  "Return FORM as the restarted service asks its question again, under ID."
  (let ((again (copy-tree form)))
    (setf (alist-get 'id again) id)
    again))

(defun opencode-test-form-event (type form)
  "Dispatch the event TYPE of FORM, such as \"created\"."
  (opencode-test-dispatch
   `(((type . ,(concat "form." type))
      (data ,@(if (equal type "created")
                  `((form . ,form))
                `((id . ,(alist-get 'id form)) (sessionID . ,(alist-get 'sessionID form)))))))))

(defun opencode-test-question-ended (form type)
  "Dispatch the end TYPE, \"success\" or \"failed\", of the call asking FORM."
  (let ((tool (alist-get 'tool (alist-get 'metadata form))))
    (opencode-test-dispatch
     `(((type . ,(concat "session.tool." type))
        (data (sessionID . ,(alist-get 'sessionID form)) (assistantMessageID . ,(alist-get 'messageID tool))
              (id . ,(alist-get 'id tool))
              ,@(if (equal type "success")
                    '((content ((type . "text") (text . "Answered."))) (metadata (answers ("Blue") ("Plum"))))
                  '((error (type . "aborted") (message . "The user dismissed this question"))))))))))

(defmacro opencode-test-asking (&rest body)
  "Run BODY in a session buffer whose question waits, partly answered.
`entry' is its queue entry, `form' its form, `again' the form asking it
again and `overlay' its block."
  (declare (indent 0) (debug t))
  `(opencode-test-with-server
     (with-current-buffer (opencode-test-open-waiting "question" "form.created")
       (let* ((entry (car opencode-pending-forms))
              (form (plist-get entry :form))
              (again (opencode-test-asked-again form "frm_again"))
              (overlay (opencode--form-block entry)))
         (aset (plist-get entry :answers) 0 (cons (vector nil t) nil))
         (plist-put entry :index 1)
         (cl-flet ((waiting () (plist-get (opencode-block-data overlay) :waiting))
                   (sync (&rest forms)
                     (opencode-test-sync-answered #'opencode-form-sync "/form\\'" `((data ,@forms))))
                   (told (text) (string-search text (buffer-string)))
                   (replies (id) (opencode-test-requests-to 'post (format "/form/%s/reply" id))))
           (ignore #'waiting #'sync #'told #'replies again overlay)
           ,@body)))))

(defun opencode-test-check-asked-again (entry overlay notifications)
  "Check that ENTRY, alone in the queue, asks again as \"frm_again\" where it was left.
Its block OVERLAY waits, nothing told the question lost, and the user,
who had NOTIFICATIONS, got no other."
  (should (equal opencode-pending-forms (list entry)))
  (should (equal (opencode-open-forms) (list entry)))
  (should (equal (plist-get entry :id) "frm_again"))
  (should (equal (alist-get 'id (plist-get entry :form)) "frm_again"))
  (should (equal (aref (plist-get entry :answers) 0) '([nil t])))
  (should (eql (plist-get entry :index) 1))
  (should (plist-get (opencode-block-data overlay) :waiting))
  (should-not (string-search "no longer has the question" (buffer-string)))
  (should-not (string-search "Question: Questions" (buffer-string)))
  (should (equal opencode-test-notifications notifications))
  (should-not opencode-test-dismissed-notifications))

(ert-deftest opencode-test-question-asked-again-before-sync ()
  "A question asked again before the queue is reconciled takes its entry's place, told lost by nothing."
  (opencode-test-asking
    (let ((notifications opencode-test-notifications))
      (should notifications)
      (opencode-test-form-event "created" again)
      (should-not (sync again))
      (opencode-test-check-asked-again entry overlay notifications)
      ;; The late list of a request sent before changes nothing.
      (should-not (sync again))
      (opencode-test-check-asked-again entry overlay notifications)
      (aset (plist-get entry :answers) 1 (cons (vector nil nil t) nil))
      (opencode-form-send entry)
      (should (equal (replies "frm_again") '(((answer (q0 . "Blue") (q1 . ["Plum"]))))))
      (should-not opencode-pending-forms)
      ;; The notification of the question first asked goes with it.
      (should (equal opencode-test-dismissed-notifications notifications)))))

(ert-deftest opencode-test-question-asked-again-during-sync ()
  "A question asked again while the service answers, or found in its answer, keeps its entry."
  (dolist (event '(t nil))
    (opencode-test-asking
      (let ((notifications opencode-test-notifications)
            (opencode-test-deferred nil)
            (opencode-test-routes (cons (list 'get "/form\\'" (lambda (_) (cons :defer (lambda () `((data ,again))))))
                                        opencode-test-routes)))
        (opencode-form-sync)
        (when event (opencode-test-form-event "created" again))
        (should (opencode-test-release))
        (opencode-test-check-asked-again entry overlay notifications)))))

(ert-deftest opencode-test-question-not-asked-again-yet ()
  "A question the restarted service has not asked again yet waits unanswerable, told lost by nothing.
So it does while the session is not listed as running, its turn left unfinished."
  (dolist (listed '(t nil))
    (opencode-test-asking
      (let ((notifications opencode-test-notifications))
        (unless listed
          (setq opencode-session-status 'idle)
          (setf (alist-get 'time opencode-session-info) '((created . 1) (idle . 5) (busy . 6))))
        (should-not (sync))
        (should-not (opencode-open-forms))
        (should-not (opencode-pending-request-p))
        (should-not (waiting))
        (should-error (opencode-respond) :type 'user-error)
        (should-not (told "asks again"))
        ;; Another sync finds nothing either.
        (should-not (sync))
        (opencode-test-form-event "created" again)
        (opencode-test-check-asked-again entry overlay notifications)))))

(ert-deftest opencode-test-question-cancelled-by-stopping-service ()
  "A stopping service cancels a question's form, not the question; a user's dismissal ends both."
  (opencode-test-asking
    (let ((notifications opencode-test-notifications))
      (opencode-test-form-event "cancelled" form)
      (should-not (opencode-open-forms))
      (should-not (waiting))
      (opencode-test-form-event "created" again)
      (opencode-test-check-asked-again entry overlay notifications)
      (opencode-test-form-event "cancelled" again)
      (opencode-test-question-ended again "failed")
      (should-not opencode-pending-forms)
      (should-not (waiting))
      (should (equal opencode-test-dismissed-notifications notifications))
      (should-not (told "no longer has the question")))))

(ert-deftest opencode-test-question-reply-lost-by-stopping-service ()
  "A reply the service lost, or given before it asks again, goes to the question asked again, once."
  (pcase-dolist (`(,unasked ,cancel) '((nil nil) (t nil) (nil "Go on.") (t "Go on.")))
    (opencode-test-asking
      (let* ((handed nil)
             (opencode-handed-back-functions (list (lambda (kind) (push kind handed))))
             (opencode-test-routes
              (append (list (list t (format "/form/%s\\(/reply\\)?\\'" (alist-get 'id form))
                                  (lambda (_) '(:error 404 "Form not found" "FormNotFoundError"))))
                      opencode-test-routes)))
        (when unasked (sync))
        (should (equal (opencode-test-messages-shown (opencode-form-send entry cancel))
                       '("OpenCode gets your reply once it asks the question again")))
        (should (equal opencode-pending-forms (list entry)))
        (should-not (opencode-open-forms))
        (setq opencode-test-requests nil)
        (opencode-test-form-event "created" again)
        (if cancel
            (let ((request (car opencode-test-requests)))
              (should (eq (plist-get request :method) 'delete))
              (should (string-suffix-p "/form/frm_again" (plist-get request :path)))
              (should (equal (plist-get request :query) '((message . "Go on.")))))
          (should (equal (replies "frm_again") '(((answer (q0 . "Blue")))))))
        (should (equal handed (unless cancel '(question))))
        (should-not opencode-pending-forms)
        (should-not (told "no longer has the question"))))))

(ert-deftest opencode-test-question-reply-in-flight-when-asked-again ()
  "A reply still unanswered when its question is asked again is sent to it; its own failure tells nothing."
  (opencode-test-asking
    (let ((opencode-test-deferred nil)
          (opencode-test-routes
           (cons (list 'post (format "/form/%s/reply\\'" (alist-get 'id form))
                       (lambda (_) '(:defer . (lambda () '(:error 500 "Stopped")))))
                 opencode-test-routes)))
      (opencode-form-send entry)
      (opencode-test-form-event "created" again)
      (should (equal (replies "frm_again") '(((answer (q0 . "Blue"))))))
      (should-not (opencode-test-messages-shown (should (opencode-test-release))))
      (should-not opencode-pending-forms))))

(ert-deftest opencode-test-question-changed-when-asked-again ()
  "A question asked again with other options starts over, a reply to the former one never sent."
  (opencode-test-asking
    (setf (alist-get 'options (car (alist-get 'fields again)))
          '(((value . "Green") (label . "Green")) ((value . "Black") (label . "Black"))))
    (sync)
    (opencode-form-send entry)
    (opencode-test-form-event "created" again)
    (should-not (replies "frm_again"))
    (should (equal (opencode-open-forms) (list entry)))
    (should (equal (plist-get entry :answers) [nil nil]))
    (should (eql (plist-get entry :index) 0))
    (should (waiting))))

(ert-deftest opencode-test-question-turn-not-resumed ()
  "A question whose turn the service gave up on comes back after a prompt, which the transcript says once.
It gave up before the buffer caught up, or after."
  (dolist (before '(t nil))
    (opencode-test-asking
      (let ((notifications opencode-test-notifications))
        (when before
          (setq opencode-session-status 'idle)
          (setf (alist-get 'time opencode-session-info) '((created . 1) (idle . 6) (busy . 5))))
        (sync)
        (unless before
          (should-not (told "Send a message"))
          (opencode-test-dispatch
           `(((type . "session.execution.failed") (id . "evt_exhausted")
              (data (sessionID . ,opencode-session-id)
                    (error (type . "aborted") (message . "Execution was interrupted repeatedly")))))))
        (should (= 1 (how-many "OpenCode stopped before you answered “Color, Fruits”\\.  Send a message"
                               (point-min) (point-max))))
        (should-not (told "no longer has the question"))
        (setq opencode-test-notifications notifications)
        (opencode-test-turn opencode-session-id "started")
        (setq opencode-test-dismissed-notifications nil)
        (opencode-test-form-event "created" again)
        (opencode-test-check-asked-again entry overlay notifications)))))

(ert-deftest opencode-test-question-answered-after-its-step-ended ()
  "A stopping service ends the step asking a question; the answer given later still ends its call."
  (opencode-test-asking
    (let ((message (alist-get 'messageID (alist-get 'tool (alist-get 'metadata form)))))
      (opencode-test-dispatch
       `(((type . "session.step.ended") (data (sessionID . ,opencode-session-id) (assistantMessageID . ,message)))))
      (opencode-test-form-event "created" again)
      (should (waiting))
      (should (member message opencode--open-messages))
      (opencode-form-send entry)
      (opencode-test-question-ended again "success")
      (should (equal (plist-get (opencode-block-data overlay) :status) "completed"))
      (should (string-search "Blue" (opencode-test-summary overlay)))
      (should-not (member message opencode--open-messages)))))

(ert-deftest opencode-test-question-permission-asked-again ()
  "A question waiting on its own permission asks it again too; another tool's permission is lost."
  (dolist (tool '("question" "shell"))
    (opencode-test-with-server
      (let* ((id (opencode-test-scenario "text"))
             (request (lambda (permission)
                        `((id . ,permission) (sessionID . ,id) (action . ,tool) (resources "*")
                          (source (type . "tool") (messageID . "msg_ask") (id . "call_ask"))))))
        (with-current-buffer (opencode-test-open-empty id)
          (opencode-test-turn id "started")
          (opencode-tool-start "call_ask" tool nil "running")
          (opencode-permission-queue (funcall request "per_old"))
          (let ((overlay (opencode-block "call_ask")))
            ;; Asked again before the queue is reconciled, the block keeps its mark.
            (when (equal tool "question")
              (opencode-permission-queue (funcall request "per_new")))
            (opencode-test-sync-answered #'opencode-permission-sync "/permission\\'"
                                         `((data ,@(when (equal tool "question") (list (funcall request "per_new"))))))
            (if (equal tool "question")
                (progn
                  (should (equal (mapcar (lambda (permission) (plist-get permission :id)) opencode-pending-permissions)
                                 '("per_new")))
                  (should (plist-get (opencode-block-data overlay) :waiting))
                  (should-not (string-search "no longer has" (buffer-string))))
              (should-not opencode-pending-permissions)
              (should-not (plist-get (opencode-block-data overlay) :waiting))
              (should (string-search "no longer has the permission request" (buffer-string))))))))))

(ert-deftest opencode-test-permission-summary-shows-action ()
  "A block waiting on a permission uses the readable action as its summary."
  (should (string-match-p "Run rm junk.txt"
                          (opencode-tool-collapsed-summary
                           '(:type tool :tool "shell" :input ((command . "rm junk.txt"))
                                   :waiting t :waiting-kind permission
                                   :waiting-summary "Run rm junk.txt")))))

(ert-deftest opencode-test-permission-details ()
  "The command comes from the service; the expansion has why and context, the form the command and why."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty id))
           (command "rm junk.txt build.log")
           (request `((id . "per_details") (sessionID . ,id) (action . "shell")
                      (resources ,command) (save "rm *")
                      (source (type . "tool") (messageID . "msg_details") (id . "call_details"))
                      (reasons ((resource . ,command) (rule (action . "shell") (resource . "rm *") (effect . "ask"))))
                      (metadata (command . ,command) (cwd . ,opencode-test-workspace) (shell . "bash") (timeout . 0)))))
      (with-current-buffer buffer
        (opencode-tool-start "call_details" "shell" '((command . "rm build.log") (timeout . 1000) (background . t)) "running")
        (opencode-permission-queue request)
        (let* ((permission (car opencode-pending-permissions))
               (block (opencode--permission-block permission))
               (opencode--permission-transient-state (list :buffer buffer :permission permission)))
          (should (equal (plist-get permission :title) (concat "Run " command)))
          (should (equal (substring-no-properties (opencode--permission-description))
                         (concat command "\nWhy: rule \"rm *\": " command)))
          (opencode-expand-block block)
          (let ((text (substring-no-properties (opencode--expanded-content block))))
            (should (string-prefix-p (concat "Approval required\n  shell rule \"rm *\"\n\n$ " command) text))
            (should (string-search "Directory  " text))
            (should (string-search "Execution  Background" text))
            (should (string-search "Shell      bash" text))
            (should (string-suffix-p "Timeout    Unlimited" text))
            (should (= 2 (length (split-string text (regexp-quote command))))))
          (opencode-permission-reply permission 'once)
          (should-not (plist-get (opencode-block-data block) :waiting-summary))
          (should-not (plist-get (opencode-block-data block) :permission-display)))))))

(ert-deftest opencode-test-permission-opens-its-block ()
  "A pending permission opens its block, or a program's waiting child, and closes what it opened once answered."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty id))
           (request (lambda (permission call action)
                      `((id . ,permission) (sessionID . ,id) (action . ,action) (resources "*")
                        (source (type . "tool") (messageID . "msg_open") (id . ,call))
                        (metadata (input (channel . "C1") (text . "hi")))))))
      (with-current-buffer buffer
        ;; A direct call: collapsed, opened while it waits, collapsed once answered.
        (opencode-tool-start "call_direct" "slack_post" '((channel . "C1") (text . "hi")) "running")
        (let ((block (opencode-block "call_direct")))
          (should-not (overlay-get block 'opencode-expanded))
          (opencode-permission-queue (funcall request "per_direct" "call_direct" "slack_post"))
          (should (overlay-get block 'opencode-expanded))
          (should (string-prefix-p "Approval required" (substring-no-properties (opencode--expanded-content block))))
          ;; A redraw while it waits does not open it again once the user closed it.
          (opencode-collapse-block block)
          (opencode-refresh-tool-blocks "slack_post")
          (should-not (overlay-get block 'opencode-expanded))
          (opencode-expand-block block)
          (opencode-permission-reply (car opencode-pending-permissions) 'once)
          (should-not (overlay-get block 'opencode-expanded)))
        ;; A block open before the request stays open after it.
        (opencode-tool-start "call_open" "slack_post" '((channel . "C1") (text . "hi")) "running")
        (let ((block (opencode-block "call_open")))
          (opencode-expand-block block)
          (opencode-permission-queue (funcall request "per_open" "call_open" "slack_post"))
          (opencode-permission-reply (car opencode-pending-permissions) 'once)
          (should (overlay-get block 'opencode-expanded)))
        ;; A program's call: the child waiting opens, and closes once answered.
        (opencode-tool-start "call_program" "execute" '((code . "return await tools.slack.post({})")) "running")
        (opencode-tool-update "call_program" :metadata '((toolCalls ((tool . "slack.post") (status . "running")
                                                                     (input (channel . "C1") (text . "hi"))))))
        (let ((block (opencode-block "call_program")))
          (cl-flet ((call () (car (overlay-get block 'opencode-children))))
            (should-not (overlay-get (call) 'opencode-expanded))
            (opencode-permission-queue (funcall request "per_program" "call_program" "slack_post"))
            (should (overlay-get (call) 'opencode-expanded))
            (let ((permission (car opencode-pending-permissions)))
              ;; A reply the service refuses puts the request back, open again.
              (let ((opencode-test-routes
                     (cons (list 'post "/permission/[^/]+/reply\\'" (lambda (_) (list :error 500 "refused")))
                           opencode-test-routes)))
                (opencode-permission-reply permission 'once))
              (should (memq permission opencode-pending-permissions))
              (should (overlay-get (call) 'opencode-expanded))
              (opencode-permission-reply permission 'once))
            (should-not (overlay-get (call) 'opencode-expanded))
            (should (overlay-get block 'opencode-expanded))))))))

(ert-deftest opencode-test-permission-one-line-authorization ()
  "Use the supplied headline once and keep the script in the expanded call."
  (let* ((text "Authorize reading claim dates on Claims (example.com)")
         (meta `((reynard . ,text)))
         (input '((expression . "document.title")))
         (permission (list :action "reynard_act" :message text :metadata meta)))
    (should (equal text (opencode-permission-title "reynard_act" '("*") meta input)))
    (should-not (opencode-permission-why permission))
    (let ((details (opencode--permission-display permission "reynard_act" input t)))
      (should (string-search "document.title" details))
      (should-not (string-search text details)))))

(ert-deftest opencode-test-permission-before-tool-keeps-full-command ()
  "A request received before its tool gets a compact prompt and later a complete expansion."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-empty (opencode-test-scenario "text"))
      (let* ((command "echo $$\nprintf '%s' '**literal**'")
             (request `((id . "per_late") (action . "shell") (resources "echo $$")
                        (source (type . "tool") (id . "call_late")))))
        (opencode-permission-queue request)
        (opencode-tool-start "call_late" "shell" `((command . ,command)) "running")
        (let* ((permission (car opencode-pending-permissions))
               (opencode--permission-transient-state (list :permission permission)))
          (should (equal (opencode--permission-description) "echo $$ …"))
          (should (string-search command (opencode--expanded-content (opencode-block "call_late")))))))))

(ert-deftest opencode-test-permission-remote-context ()
  "A remote request displays the execution directory as that host spells it."
  (cl-letf (((symbol-function 'opencode-service-files-p) (lambda () nil))
            ((symbol-function 'opencode-service-label) (lambda () "remote-host")))
    (let ((text (opencode--permission-display
                 '(:action "shell" :metadata ((cwd . "/srv/project") (command . "pwd")))
                 "shell" '((command . "pwd")))))
      (should (string-search "Directory  /srv/project\nHost       remote-host" text)))))

(ert-deftest opencode-test-permission-mcp-tool ()
  "An MCP call's permission uses the tool's own summary and display, without host context."
  (should (equal (opencode-permission-title "slack_post" '("*") nil '((channel . "C1")))
                 "Call slack_post"))
  (should (equal (opencode-permission-title "slack_post" '("C1") nil nil)
                 "Call slack_post on C1"))
  (let ((opencode-tool-summary-functions `(("slack_post" . ,(lambda (_) (error "No cache"))))))
    (should (equal (opencode-permission-title "slack_post" '("*") nil nil) "Call slack_post")))
  (opencode-test-with-server
   (let* ((id (opencode-test-scenario "text"))
          (buffer (opencode-test-open-empty id))
          (target "#general")
          (opencode-tool-summary-functions
           `(("slack_post" . ,(lambda (input) (format "Post in %s — %s" target (alist-get 'text input))))))
          (opencode-tool-display-functions
           `(("slack_post" . ,(lambda (input)
                                (opencode-fontify-as (format "To  %s\nText  %s" target (alist-get 'text input))
                                                     'verbatim)))))
          (request `((id . "per_mcp") (sessionID . ,id) (action . "slack_post")
                     (resources "*") (save "*")
                     (source (type . "tool") (messageID . "msg_mcp") (id . "call_mcp"))
                     (reasons ((resource . "*") (rule (action . "slack_post") (resource . "*") (effect . "ask")))))))
     (with-current-buffer buffer
       (opencode-tool-start "call_mcp" "slack_post" '((channel . "C1") (text . "hi $5")) "running")
       (opencode-permission-queue request)
       (let* ((permission (car opencode-pending-permissions))
              (block (opencode--permission-block permission))
              (opencode--permission-transient-state (list :buffer buffer :permission permission)))
         (should (equal (plist-get permission :title) "Post in #general — hi $5"))
         (should (equal (opencode-test-heading-line (opencode--permission-description)) "Post in #general — hi $5"))
         ;; A rule's "*" resource stands for the title.
         (should (equal (plist-get permission :why) "rule \"*\": Post in #general — hi $5"))
         (should (string-search "rule \"*\": Post in #general" (overlay-get block 'opencode-summary)))
         (let ((text (substring-no-properties (opencode--expanded-content block))))
           (should (string-prefix-p "Approval required\n  slack_post rule \"*\"\n\nTo  #general\nText  hi $5" text))
           (should-not (string-search "Directory" text))
           (should-not (string-search "Host" text)))
         ;; The data the descriptions read arrives later.
         (setq target "#general thread")
         (opencode-refresh-tool-blocks "slack_post")
         (should (equal (plist-get permission :title) "Post in #general thread — hi $5"))
         (should (equal (substring-no-properties (opencode--permission-description))
                        "Post in #general thread — hi $5\nWhy: rule \"*\": Post in #general thread — hi $5"))
         (should (string-search "Post in #general thread" (overlay-get block 'opencode-summary)))
         (should (string-search "\n\nTo  #general thread" (opencode--expanded-content block)))
         (opencode-permission-reply permission 'once)
         (setq target "#random")
         (opencode-refresh-tool-blocks "slack_post")
         (should (string-search "Post in #random" (overlay-get block 'opencode-summary))))))))

(ert-deftest opencode-test-permission-code-mode-call ()
  "A code mode program's call asks as itself, with its own input, its child block waiting."
  (opencode-test-with-server
   (let* ((id (opencode-test-scenario "text"))
          (buffer (opencode-test-open-empty id))
          (target "#general")
          (code "return await tools.slack.post({channel: \"C1\", text: \"hi\"})")
          (call-input '((channel . "C1") (text . "hi")))
          (opencode-tool-summary-functions
           `(("slack_post" . ,(lambda (input) (format "Post in %s — %s" target (alist-get 'text input))))))
          (opencode-tool-display-functions
           `(("slack_post" . ,(lambda (input)
                                (opencode-fontify-as (format "To  %s\nText  %s" target (alist-get 'text input))
                                                     'verbatim)))))
          (request `((id . "per_code") (sessionID . ,id) (action . "slack_post")
                     (resources "*") (save "*")
                     (source (type . "tool") (messageID . "msg_code") (id . "call_code"))
                     (metadata (input ,@call-input))
                     (reasons ((resource . "*") (rule (action . "slack_post") (resource . "*") (effect . "ask")))))))
     (with-current-buffer buffer
       ;; The request names the execute call, whose input is the program.
       (opencode-tool-start "call_code" "execute" `((code . ,code)) "running")
       (opencode-tool-update "call_code" :metadata `((toolCalls ((tool . "slack.post") (status . "running")
                                                                 (input ,@call-input)))))
       (opencode-permission-queue request)
       (let* ((permission (car opencode-pending-permissions))
              (block (opencode--permission-block permission))
              (opencode--permission-transient-state (list :buffer buffer :permission permission)))
         (cl-flet ((call () (car (overlay-get block 'opencode-children))))
           (should (equal (plist-get permission :title) "Post in #general — hi"))
           (should (equal (plist-get permission :input) call-input))
           (should (equal (opencode-test-heading-line (opencode--permission-description)) "Post in #general — hi"))
           (should (string-search "Post in #general — hi" (overlay-get block 'opencode-summary)))
           ;; The call's child waits, and shows the request under it.
           (should (eq (opencode-block-face (opencode-block-data (call))) 'opencode-attention))
           (should (string-suffix-p (concat (substring-no-properties (opencode-pending-prompt-icon))
                                            " rule \"*\": Post in #general — hi")
                                    (opencode-test-summary-text (call))))
           (let ((text (substring-no-properties (opencode--expanded-content (call)))))
             (should (string-prefix-p "Approval required\n  slack_post rule \"*\"\n\nTo  #general\nText  hi" text))
             (should-not (string-search "Directory" text)))
           (goto-char (overlay-start (call)))
           (should (eq (opencode--permission-at-point) permission))
           (setq target "#general thread")
           (opencode-refresh-tool-blocks "slack_post")
           (should (equal (plist-get permission :title) "Post in #general thread — hi"))
           (should (string-search "\n\nTo  #general thread" (opencode--expanded-content (call))))
           (opencode-permission-reply permission 'once)
           (should-not (plist-get (opencode-block-data block) :permission-display))
           (should-not (plist-get (opencode-block-data (call)) :waiting))
           (should (string-search "Post in #general thread — hi" (overlay-get block 'opencode-summary)))
           ;; A request for a call not listed yet has a child of its own.
           (opencode-permission-queue
            `((id . "per_edit") (sessionID . ,id) (action . "edit") (resources "worktree")
              (source (type . "tool") (messageID . "msg_code") (id . "call_code"))))
           (should (equal (opencode-test-children block) '(0 request program)))
           (let ((request (nth 1 (overlay-get block 'opencode-children))))
             (should (string-search " edit " (opencode-test-summary-text request)))
             (should (string-search "Edit worktree" (opencode-test-summary-text request))))))))))

(ert-deftest opencode-test-permission-code-mode-call-input ()
  "A code mode call is described by its listed input when the request carries none, else by what it asks."
  (should (equal (opencode-permission-call-input
                  "opencode_read_mcp_resource" '((server . "s") (uri . "u"))
                  '(:tool "execute" :input ((code . "x"))
                          :metadata ((toolCalls ((tool . "opencode.read_mcp_resource") (status . "completed")
                                                 (input (server . "old")))
                                                ((tool . "opencode.read_mcp_resource") (status . "running")
                                                 (input (server . "s") (uri . "u")))))))
                 '((server . "s") (uri . "u"))))
  (should-not (opencode-permission-call-input "edit" nil '(:tool "execute" :input ((code . "x")))))
  ;; A direct call's input is its block's; without a block, only an MCP tool's request has it.
  (should (equal (opencode-permission-call-input "slack_post" '((input (text . "a"))) '(:tool "slack_post" :input ((text . "b"))))
                 '((text . "b"))))
  (should (equal (opencode-permission-call-input "slack_post" '((input (text . "a"))) nil) '((text . "a"))))
  (should (equal (substring-no-properties
                  (opencode--permission-display '(:action "opencode_read_mcp_resource" :resources ("s:u"))
                                                "opencode_read_mcp_resource" '((server . "s") (uri . "u")) t))
                 "Approval required\n  opencode_read_mcp_resource\n\nserver: s\nuri: u"))
  (should (equal (substring-no-properties
                  (opencode--permission-display '(:action "opencode_list_mcp_resources" :resources ("*"))
                                                "opencode_list_mcp_resources" nil t))
                 "Approval required\n  opencode_list_mcp_resources")))

(ert-deftest opencode-test-permission-replied-functions ()
  "Packages hear of an answer once the service took it, never of one it refused."
  (opencode-test-with-server
   (let* ((id (opencode-test-scenario "permission"))
          (buffer (opencode-test-open-empty id))
          (heard nil)
          (opencode-permission-replied-functions
           (list (lambda (permission decision message)
                   (push (list (plist-get permission :id) decision message (current-buffer)) heard))))
          (status nil)
          (opencode-test-routes
           (cons (list 'post "/permission/[^/]+/reply\\'"
                       (lambda (_) (if status (list :error status "refused") '((ok . t)))))
                 opencode-test-routes)))
     (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")
     (with-current-buffer buffer
       (let ((permission (car opencode-pending-permissions)))
         (setq status 500)
         (opencode-permission-reply permission 'reject "Not that one.")
         (should-not heard)
         (should (equal opencode-pending-permissions (list permission)))
         (setq status nil)
         (opencode-permission-reply permission 'reject "Not that one.")
         (should (equal heard (list (list (plist-get permission :id) 'reject "Not that one." buffer)))))))))

(ert-deftest opencode-test-permission-replied-cause ()
  "A request's line tells who answered it: the user, another reply, a plugin, or nobody."
  (opencode-test-with-server
    (let* ((session (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty session)))
      (opencode-test-turn session "started")
      (opencode-test-answer session "msg_cause_asking" "About to clean up.")
      (pcase-dolist (`(,file ,reply ,cause ,label)
                     '(("a.txt" "reject" nil "[rejected]")
                       ("b.txt" "reject" "user" "[rejected]")
                       ("c.txt" "reject" "closed" "[cancelled: OpenCode stopped]")
                       ("d.txt" "reject" "deleted" "[cancelled: session deleted]")
                       ("e.txt" "reject" "batch" "[rejected with another request]")
                       ("f.txt" "always" "saved" "[accepted by an always reply]")
                       ("g.txt" "once" "plugin" "[accepted by a plugin]")))
        (let ((id (concat "per_" file)))
          (opencode-test-dispatch
           `(((type . "permission.asked")
              (data (id . ,id) (sessionID . ,session) (action . "shell") (resources ,(concat "rm " file))
                    (source (type . "tool") (messageID . "msg_cause_asking") (id . ,(concat "call_" file)))))))
          (opencode-test-dispatch
           `(((type . "permission.replied")
              (data (sessionID . ,session) (requestID . ,id) (reply . ,reply) ,@(and cause `((cause . ,cause))))))))
        (should (string-search (format "? Run rm %s %s" file label) (opencode-test-text buffer)))))))

(ert-deftest opencode-test-permission-reply-request ()
  "Answering sends the decision to the session's reply route."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "permission"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")
      (with-current-buffer buffer
        (let ((permission (car opencode-pending-permissions)))
          (opencode-permission-reply permission 'reject "Not that one.")
          (let ((request (car opencode-test-requests)))
            (should (equal (plist-get request :path)
                           (format "/api/session/%s/permission/%s/reply" id (plist-get permission :id))))
            (should (equal (plist-get request :body)
                           '((decision . "reject") (message . "Not that one.")))))
          (should-not opencode-pending-permissions))))))

(ert-deftest opencode-test-permission-reply-hands-back ()
  "Answers the agent goes on with hand its turn back; a plain rejection does not."
  (opencode-test-with-server
   (let* ((id (opencode-test-scenario "permission"))
          (buffer (opencode-test-open-empty id))
          (handed nil)
          (opencode-handed-back-functions
           (list (lambda (kind) (push (list kind (current-buffer)) handed)))))
     (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")
     (with-current-buffer buffer
       (let ((permission (car opencode-pending-permissions)))
         (opencode-permission-reply permission 'reject)
         (should-not handed)
         (opencode-permission-reply permission 'reject "Not that one.")
         (should (equal handed (list (list 'permission buffer))))
         (setq handed nil)
         (opencode-permission-reply permission 'once)
         (should (equal handed (list (list 'permission buffer)))))))))

(ert-deftest opencode-test-permission-reasons ()
  "Reasons are grouped by rule; a long resource shows the line its rule matched."
  (let ((script "python3 - <<'EOF'\nimport os\nmode = 'kanopy-oidc'\nEOF")
        (oidc '((action . "shell") (resource . "*kanopy-oidc*") (effect . "ask")))
        (dynamic '((action . "shell") (resource . "\"$*") (effect . "ask"))))
    (should-not (opencode-permission-reasons-text nil))
    (should (equal (substring-no-properties
                    (opencode-permission-reasons-text
                     (list `((resource . ,script) (rule . ,oidc))
                           `((resource . "\"$W\" status 2>&1") (rule . ,dynamic))
                           `((resource . "\"$W\" status") (rule . ,dynamic))
                           '((resource . "curl example.com")))))
                   (concat "\n\nApproval required"
                           "\n  shell rule \"*kanopy-oidc*\":"
                           "\n    python3 - <<'EOF' …"
                           "\n      line 3: mode = 'kanopy-oidc'"
                           "\n  shell rule \"\"$*\":"
                           "\n    \"$W\" status 2>&1"
                           "\n  no rule allows it:"
                           "\n    curl example.com")))
    (should (equal (opencode-permission-why
                    (list :reasons `(((resource . "a") (rule . ,dynamic)) ((resource . "b") (rule . ,dynamic))
                                     ((resource . "c\nd")))))
                   "rule \"\"$*\": a (+1); no rule allows: c …"))))

(ert-deftest opencode-test-permission-why ()
  "A plugin's message says why first; a rule's \"*\" resource stands for the title; nothing says nil."
  (let ((rule '((resource . "*") (rule (action . "slack_post") (resource . "*") (effect . "ask")))))
    (should (equal (opencode-permission-why `(:message "  agent-cleanup: rm x deletes files\nmore" :reasons (,rule)))
                   "agent-cleanup: rm x deletes files …"))
    (should (equal (opencode-permission-why `(:title "Post in #general" :message "" :reasons (,rule)))
                   "rule \"*\": Post in #general"))
    (should-not (opencode-permission-why '(:title "Run ls" :action "shell")))))

(ert-deftest opencode-test-permission-plugin-message ()
  "A plugin's message, not the bare action, heads the expansion and makes the collapsed line."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty id))
           (message "agent-cleanup: unlink /x deletes files this session did not create.")
           (request `((id . "per_plugin") (sessionID . ,id) (action . "shell") (resources "unlink /x")
                      (source (type . "tool") (messageID . "msg_plugin") (id . "call_plugin"))
                      (message . ,message)
                      (metadata (command . "ls; unlink /x") (cwd . ,opencode-test-workspace)))))
      (with-current-buffer buffer
        (opencode-tool-start "call_plugin" "shell" '((command . "ls; unlink /x")) "running")
        (opencode-permission-queue request)
        (let* ((permission (car opencode-pending-permissions))
               (block (opencode--permission-block permission)))
          (should (string-search message (overlay-get block 'opencode-summary)))
          (should (string-prefix-p (concat "Approval required\n  " message "\n\n$ ls; unlink /x")
                                   (substring-no-properties (opencode--expanded-content block)))))))))

(ert-deftest opencode-test-permission-reject-commands ()
  "Plain rejection omits feedback; the feedback command sends its trimmed text."
  (dolist (feedback '(nil "  Use a patch instead.  "))
    (opencode-test-with-server
      (let* ((id (opencode-test-scenario "permission"))
             (buffer (opencode-test-open-empty id)))
        (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")
        (with-current-buffer buffer
          (let ((opencode--permission-transient-state
                 (list :buffer buffer :permission (car opencode-pending-permissions))))
            (if feedback
                (opencode-permission-reject-with-feedback feedback)
              (opencode-permission-reject))
            (should (equal (plist-get (car opencode-test-requests) :body)
                           (if feedback
                               '((decision . "reject") (message . "Use a patch instead."))
                             '((decision . "reject")))))
            (should-not opencode-pending-permissions)))))))

(ert-deftest opencode-test-permission-empty-feedback-stays-pending ()
  "Empty feedback never silently becomes a plain rejection."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "permission"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")
      (with-current-buffer buffer
        (let* ((permission (car opencode-pending-permissions))
               (opencode--permission-transient-state (list :buffer buffer :permission permission))
               (requests (length opencode-test-requests)))
          (should-error (opencode-permission-reject-with-feedback "  ") :type 'user-error)
          (should (equal (length opencode-test-requests) requests))
          (should (memq permission opencode-pending-permissions))
          (should (eq (plist-get opencode--permission-transient-state :permission) permission)))))))

(ert-deftest opencode-test-permission-reasons-spelling ()
  "A rule matching another spelling of a command shows that spelling, and locates its match there."
  (let ((push '((action . "shell") (resource . "git push *") (effect . "ask")))
        (oidc '((action . "shell") (resource . "*kanopy-oidc*") (effect . "ask"))))
    (should (equal (substring-no-properties
                    (opencode-permission-reasons-text
                     (list `((resource . "/usr/bin/git push origin") (spelling . "git push origin") (rule . ,push))
                           `((resource . "bash -c \"$S\"")
                             (spelling . "set -e\ncd src\nmode=kanopy-oidc")
                             (rule . ,oidc)))))
                   (concat "\n\nApproval required"
                           "\n  shell rule \"git push *\":"
                           "\n    /usr/bin/git push origin"
                           "\n      as: git push origin"
                           "\n  shell rule \"*kanopy-oidc*\":"
                           "\n    bash -c \"$S\""
                           "\n      as: set -e …"
                           "\n      line 3: mode=kanopy-oidc")))))

(ert-deftest opencode-test-question-form-on-its-block ()
  "A question form marks its tool block and is answered with option values per field."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-dispatch-until (opencode-test-events id) "form.created")
      (with-current-buffer buffer
        (should (= (length (opencode-open-forms)) 1))
        (let* ((entry (car opencode-pending-forms))
               (overlay (opencode--form-block entry)))
          (should overlay)
          (should (eq (plist-get (opencode-block-data overlay) :waiting-kind) 'question))
          (should (overlay-get overlay 'opencode-expanded))
          ;; Blue in the first question, Apple and Plum in the second.
          (aset (plist-get entry :answers) 0 (cons (vector nil t) nil))
          (aset (plist-get entry :answers) 1 (cons (vector t nil t) nil))
          (opencode-form-send entry)
          (let ((request (car opencode-test-requests)))
            (should (string-suffix-p "/reply" (plist-get request :path)))
            (should (equal (plist-get request :body)
                           '((answer . ((q0 . "Blue") (q1 . ["Apple" "Plum"])))))))
          (should-not opencode-pending-forms))))))

(ert-deftest opencode-test-question-answer-hands-back ()
  "Answering a form hands the turn back; dismissing it does not."
  (opencode-test-with-server
   (let* ((id (opencode-test-scenario "question"))
          (buffer (opencode-test-open-empty id))
          (handed nil)
          (opencode-handed-back-functions (list (lambda (kind) (push kind handed)))))
     (opencode-test-dispatch-until (opencode-test-events id) "form.created")
     (with-current-buffer buffer
       (let ((entry (car opencode-pending-forms)))
         (opencode-form-send entry t)
         (should-not handed)
         (opencode-form-send entry)
         (should (equal handed '(question))))))))

(defun opencode-test-tool-form (call-id)
  "Return a web search consent form, as tool call CALL-ID asks it."
  `((id . "frm_websearch") (sessionID . "ses_test") (title . "Web Search")
    (metadata (kind . "websearch.provider") (tool (messageID . "msg_test") (id . ,call-id)))
    (fields ((key . "choice") (type . "string") (required . t) (custom . :false)
             (description . "Allow OpenCode to search the web for up-to-date information?")
             (options ((value . "allow") (label . "Allow search via Exa"))
                      ((value . "disable") (label . "Disable web search")))))))

(defun opencode-test-summary (overlay)
  "Return block OVERLAY's summary line."
  (buffer-substring-no-properties (overlay-start overlay) (1- (overlay-end overlay))))

(ert-deftest opencode-test-tool-form-on-its-block ()
  "A form another tool asks marks that tool's block, named by its title, without expanding it."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "read-tools"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-dispatch-until (opencode-test-events id) "session.tool.called")
      (with-current-buffer buffer
        (let* ((overlay (car (sort (opencode-tool-blocks) :key #'overlay-start)))
               (entry (opencode-form-queue
                       (opencode-test-tool-form (plist-get (opencode-block-data overlay) :key)))))
          (should (eq (opencode--form-block entry) overlay))
          (should (plist-get (opencode-block-data overlay) :waiting))
          (should (eq (opencode-block-face (opencode-block-data overlay)) 'opencode-attention))
          (should (string-suffix-p " · Web Search" (opencode-test-summary overlay)))
          (should-not (overlay-get overlay 'opencode-expanded))
          ;; The block shows the form, so no separate notice does.
          (should-not (string-search "Form: Web Search" (buffer-string)))
          (opencode--form-resolved "frm_websearch")
          (should-not (plist-get (opencode-block-data overlay) :waiting))
          (should-not (string-search "Web Search" (opencode-test-summary overlay))))))))

(ert-deftest opencode-test-tool-form-before-its-block ()
  "A form queued before its tool's block is drawn marks the block once it is."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "read-tools"))
           (buffer (opencode-test-open-empty id))
           (events (opencode-test-events id))
           (call (alist-get 'id (alist-get 'data (seq-find (lambda (event)
                                                             (equal (alist-get 'type event)
                                                                    "session.tool.input.started"))
                                                           events)))))
      (with-current-buffer buffer
        (opencode-form-queue (opencode-test-tool-form call)))
      (opencode-test-dispatch-until events "session.tool.called")
      (with-current-buffer buffer
        (let ((overlay (opencode-block call)))
          (should overlay)
          (should (plist-get (opencode-block-data overlay) :waiting))
          (should (string-suffix-p " · Web Search" (opencode-test-summary overlay))))))))

(ert-deftest opencode-test-question-answers-in-summary ()
  "A completed question block summarizes each question with its answers."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open (opencode-test-scenario "question"))
      (let ((summaries (mapcar (lambda (overlay)
                                 (buffer-substring-no-properties (overlay-start overlay)
                                                                 (1- (overlay-end overlay))))
                               (seq-filter (lambda (overlay)
                                             (equal (plist-get (opencode-block-data overlay) :tool) "question"))
                                           (opencode-tool-blocks)))))
        (should (seq-some (lambda (summary) (string-match-p "Color → blue; Fruits → apple, plum" summary))
                          summaries))))))

(defconst opencode-test-question-body
  "Justin asked whether hardening goes to the QSRR.

Draft reply:

> Hi Justin, **yes**: it goes in section 5.

| Choice | Effect |
|---|---|
| Post | Sends it now |"
  "Markdown body of the question `opencode-test-question-with-body' asks.")

(defun opencode-test-question-with-body (session message call &optional field body)
  "Dispatch question CALL of assistant MESSAGE in SESSION, its question with a body, then its form.
The body is BODY, Markdown, else `opencode-test-question-body'.  The
form's only field is FIELD's when given, else the one asking the
question, which carries the body too.  Return the form."
  (let* ((body (or body opencode-test-question-body))
         (base `((sessionID . ,session) (assistantMessageID . ,message) (id . ,call)))
         (question `((question . "Post the reply above?") (header . "Reply")
                     (body . ,body)
                     (options ((label . "Post it") (description . "Send it as written"))
                              ((label . "Edit first")))))
         (form `((id . "frm_body") (sessionID . ,session) (title . "Questions")
                 (metadata (kind . "question") (tool (messageID . ,message) (id . ,call)))
                 (fields ,(or field
                              `((key . "q0") (title . "Reply") (description . "Post the reply above?")
                                (body . ,body) (type . "string") (custom . t)
                                (options ((value . "Post it") (label . "Post it")
                                          (description . "Send it as written"))
                                         ((value . "Edit first") (label . "Edit first")))))))))
    (opencode-test-dispatch
     `(((type . "session.step.started") (data (sessionID . ,session) (assistantMessageID . ,message)))
       ((type . "session.tool.input.started") (data ,@base (name . "question")))
       ((type . "session.tool.called") (data ,@base (input (questions ,question))))
       ((type . "form.created") (data (form . ,form)))))
    form))

(defun opencode-test-check-question-body (block answered)
  "Check that question BLOCK's body shows once, above it, as the agent's text.
The body is Markdown of the call's message, its table laid out as an
answer's, and the latest answer starts with it.  The block's expansion
shows the question alone, verbatim, with its options, or its answers
when ANSWERED."
  (let* ((before (buffer-substring-no-properties (point-min) (overlay-start block)))
         (offset (string-search "Justin asked" before))
         (body (+ (point-min) offset)))
    (should (string-search "Justin asked whether hardening goes to the QSRR.\n\nDraft reply:\n\n> Hi Justin," before))
    (should (string-suffix-p "|Choice|Effect      |\n|------|------------|\n|Post  |Sends it now|\n\n" before))
    (should (length= (split-string (buffer-string) "Justin asked") 2))
    (should (equal (get-text-property body 'opencode-message) "msg_body"))
    (should (= opencode-last-response-start body))
    (should-not (opencode-fontify-kinds body))
    (font-lock-ensure body (overlay-start block))
    (should (memq 'markdown-ts-bold
                  (ensure-list (get-text-property (+ (point-min) (string-search "yes" before offset)) 'face)))))
  (unless (overlay-get block 'opencode-expanded) (opencode-expand-block block))
  (let* ((content (overlay-get block 'opencode-content-overlay))
         (start (overlay-start content))
         (text (buffer-substring-no-properties start (overlay-end content))))
    (should (string-prefix-p "❓ Post the reply above?" text))
    (should (string-search (if answered "  ✓ Post it" "  1. Post it") text))
    (should (equal (opencode-fontify-kinds start) '(verbatim)))))

(ert-deftest opencode-test-question-body ()
  "A question's body shows above its block as the agent's text, live as replayed."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-turn id "started")
      (opencode-test-question-with-body id "msg_body" "call_body")
      (with-current-buffer buffer
        (should (overlay-get (opencode-block "call_body") 'opencode-expanded))
        (opencode-test-check-question-body (opencode-block "call_body") nil))
      (opencode-test-dispatch
       `(((type . "form.replied") (data (sessionID . ,id) (id . "frm_body")))
         ((type . "session.tool.success")
          (data (sessionID . ,id) (assistantMessageID . "msg_body") (id . "call_body")
                (content ((type . "text") (text . "Answered.")))
                (metadata (answers ("Post it")))))))
      (with-current-buffer buffer
        (let ((block (opencode-block "call_body")))
          ;; Answered, the block collapses; the body stays in view.
          (should-not (overlay-get block 'opencode-expanded))
          (opencode-test-check-question-body block t)))))
  ;; Replayed, the call's input carries the body.
  (opencode-test-with-transcript
      (list (opencode-test-step "msg_body"
                                `((type . "tool") (id . "call_body") (name . "question")
                                  (state (status . "completed")
                                         (input (questions ((question . "Post the reply above?") (header . "Reply")
                                                            (body . ,opencode-test-question-body)
                                                            (options ((label . "Post it"))
                                                                     ((label . "Edit first"))))))
                                         (content ((type . "text") (text . "Answered.")))
                                         (metadata (answers ("Post it")))))))
    (with-current-buffer (opencode-test-open (opencode-test-session))
      (opencode-test-check-question-body (opencode-block "call_body") t))))

(ert-deftest opencode-test-question-body-without-input-start ()
  "A question call announced only with its input shows its body above its block, once."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id))
           (called `((type . "session.tool.called")
                     (data (sessionID . ,id) (assistantMessageID . "msg_body") (id . "call_body")
                           (name . "question")
                           (input (questions ((question . "Post the reply above?") (header . "Reply")
                                              (body . ,opencode-test-question-body)
                                              (options ((label . "Post it"))))))))))
      (opencode-test-turn id "started")
      (opencode-test-dispatch
       `(((type . "session.step.started") (data (sessionID . ,id) (assistantMessageID . "msg_body")))
         ,called
         ;; The same input again writes nothing more.
         ,called))
      (with-current-buffer buffer
        (opencode-test-check-question-body (opencode-block "call_body") nil)))))

(ert-deftest opencode-test-question-body-in-old-block ()
  "A block written before bodies showed above it keeps its questions' bodies in its expansion."
  (let ((questions `(((question . "Post the reply above?") (header . "Reply")
                      (body . ,opencode-test-question-body) (options ((label . "Post it")))))))
    (should (string-prefix-p "❓ Post the reply above?"
                             (substring-no-properties (opencode-format-questions questions))))
    (should (string-prefix-p "Justin asked whether hardening goes to the QSRR."
                             (substring-no-properties (opencode-format-questions questions nil t))))
    (should (equal (opencode-question-bodies `((questions . ,questions))) opencode-test-question-body))
    (should-not (opencode-question-bodies "{\"questions\": [{"))))

(ert-deftest opencode-test-question-body-in-panel ()
  "Answered in place, the question panel shows a question's body whole, read as Markdown, before the question."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-turn id "started")
      (opencode-test-question-with-body id "msg_body" "call_body")
      (opencode-test-in-place id
        (opencode-respond-session id nil t)
        (let ((text (opencode-test-panel-text)))
          (should (string-search "\n\nJustin asked whether hardening goes to the QSRR.\n\nDraft reply:" text))
          (should (< (string-search "Sends it now" text) (string-search "❓ Post the reply above?" text)))
          ;; Its markup hidden, its emphasis shown.
          (should-not (string-search "**" text))
          (with-current-buffer opencode-question-buffer-name
            (should (memq 'markdown-ts-bold
                          (ensure-list (get-text-property (opencode-test-find "yes") 'face))))))
        ;; One question: choosing answers it.
        (opencode-test-keys "1"))
      (should (equal (car (opencode-test-requests-to 'post "/form/frm_body/reply"))
                     '((answer (q0 . "Post it")))))
      (with-current-buffer buffer (should-not (opencode-open-forms))))))

(ert-deftest opencode-test-question-body-not-repeated ()
  "The panel leaves out a body its transcript shows in a window, and shows it again once none does."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-turn id "started")
      (opencode-test-question-with-body id "msg_body" "call_body")
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        (should (get-buffer-window buffer 'visible))
        (should (string-prefix-p "❓ Post the reply above?\n" (opencode-test-panel-text)))
        (should-not (string-search "Justin asked" (opencode-test-panel-text)))
        (opencode-test-keys "q"))
      ;; Answered from a list, the transcript is in no window.
      (opencode-test-in-place id
        (opencode-respond-session id nil t)
        (should (string-search "\n\nJustin asked whether hardening goes to the QSRR." (opencode-test-panel-text)))
        (should (< (string-search "Justin asked" (opencode-test-panel-text))
                   (string-search "❓ Post the reply above?" (opencode-test-panel-text))))
        (opencode-test-keys "q"))
      ;; Shown again in a window, the transcript has it once more.
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        (should-not (string-search "Justin asked" (opencode-test-panel-text)))
        (opencode-test-keys "1"))
      (should (equal (car (opencode-test-requests-to 'post "/form/frm_body/reply"))
                     '((answer (q0 . "Post it"))))))))

(ert-deftest opencode-test-form-in-panel ()
  "Another tool's form shows in the panel under its title, its body first; an option's value answers it."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "read-tools"))
           (buffer (opencode-test-open-empty id))
           (form (copy-tree (opencode-test-tool-form "call_none"))))
      (setf (alist-get 'body (car (alist-get 'fields form))) "Exa sees the **query** only.\n")
      (with-current-buffer buffer (opencode-form-queue form))
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        (let ((text (opencode-test-panel-text)))
          (should (string-prefix-p "Web Search\n\nExa sees the query only.\n\n❓ Allow OpenCode to search the web" text))
          (should (string-search "1. Allow search via Exa\n  2. Disable web search\n" text))
          ;; Its field takes no answer of one's own.
          (should-not (string-search "Type your own answer" text)))
        (opencode-test-keys "1"))
      (should (equal (car (opencode-test-requests-to 'post "/form/frm_websearch/reply"))
                     '((answer (choice . "allow"))))))))

(defun opencode-test-typed-fields (session)
  "Return a form of SESSION with a field of each kind, one asked only on a condition."
  `((id . "frm_kinds") (sessionID . ,session) (title . "Setup")
    (metadata (kind . "elicitation"))
    (fields ((key . "ok") (type . "boolean") (title . "Proceed") (description . "Proceed?"))
            ((key . "why") (type . "string") (title . "Why") (description . "Why?") (required . t)
             (when ((key . "ok") (op . "eq") (value . t))))
            ((key . "count") (type . "integer") (title . "Count") (description . "How many?")
             (minimum . 1) (maximum . 5))
            ((key . "tags") (type . "multiselect") (title . "Tags") (description . "Which tags?")
             (maxItems . 2)
             (options ((value . "a") (label . "Alpha")) ((value . "b") (label . "Beta"))
                      ((value . "c") (label . "Gamma")))))))

(ert-deftest opencode-test-form-field-kinds ()
  "Fields of every kind are answered in the panel, their answers checked, a field asked once its condition holds."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "read-tools"))
           (buffer (opencode-test-open-empty id)))
      (with-current-buffer buffer (opencode-form-queue (opencode-test-typed-fields id)))
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        ;; Why is not asked before Proceed is answered yes.
        (should (equal (opencode-test-panel-line 'header-line-format)
                       " ☐ Proceed  ☐ Count  ☐ Tags  ✔ Submit "))
        (should (string-search "1. Yes\n  2. No\n" (opencode-test-panel-text)))
        (opencode-test-keys "2")
        (should (string-search "❓ How many?\nType a whole number from 1 to 5" (opencode-test-panel-text)))
        (opencode-test-keys "9 RET")
        (should (string-search "⚠ Type 5 or less." (opencode-test-panel-text)))
        (opencode-test-keys "DEL 3 RET")
        (should (string-search "❓ Which tags?" (opencode-test-panel-text)))
        (opencode-test-keys "<backtab> <backtab> 1")
        (should (string-search "❓ Why?" (opencode-test-panel-text)))
        ;; Submitting without the answer it requires shows it again, saying so.
        (opencode-test-keys "TAB C-c C-c")
        (should (string-search "❓ Why?" (opencode-test-panel-text)))
        (should (string-search "⚠ This question needs an answer." (opencode-test-panel-text)))
        (opencode-test-keys "b e c a u s e RET TAB 1 2 3 C-c C-c")
        (should (string-search "⚠ Choose 2 at most." (opencode-test-panel-text)))
        (opencode-test-keys "3 C-c C-c"))
      (should (equal (car (opencode-test-requests-to 'post "/form/frm_kinds/reply"))
                     '((answer (ok . t) (why . "because") (count . 3) (tags . ["a" "b"])))))
      (with-current-buffer buffer (should-not (opencode-open-forms))))))

(ert-deftest opencode-test-live-matches-replay-everywhere ()
  "Every recorded scenario renders the same live as when replayed."
  (dolist (scenario '("read-tools" "permission" "question" "subagent" "interrupt"
                      "switch" "steer" "shell-input"))
    (opencode-test-with-server
      (let* ((id (opencode-test-scenario scenario))
             (replayed (opencode-test-text (opencode-test-open id))))
        (kill-buffer (gethash id opencode-session-buffers))
        (let ((live (opencode-test-open-empty id)))
          (opencode-test-dispatch (opencode-test-events id))
          (should (equal (cons scenario (opencode-test-text live)) (cons scenario replayed))))))))

;;;; Answering in the transients and the panel

(defvar opencode-test-transient-buffer nil
  "Session buffer whose request `opencode-test-outer-respond' answers.")

(transient-define-suffix opencode-test-outer-respond ()
  "Answer the request of `opencode-test-transient-buffer', as drover's menu does."
  (interactive)
  (with-current-buffer opencode-test-transient-buffer
    (opencode-respond)))

(transient-define-prefix opencode-test-outer-transient ()
  "Stand for another package's menu answering requests, such as `drover-dispatch'."
  [("A" "Answer" opencode-test-outer-respond)])

(defmacro opencode-test-with-transients (buffer &rest body)
  "Run BODY with session BUFFER selected, as when answering its requests by keys.
Transients show their menu, when they do, and the question panel, in a
window of their own below; every transient still active afterwards is
left, and the panel closed."
  (declare (indent 1) (debug t))
  `(let ((opencode-test-transient-buffer ,buffer)
         (opencode--active-form nil)
         (opencode--active-permission nil)
         (opencode--permission-transient-state nil))
     (save-window-excursion
       (delete-other-windows)
       (set-window-buffer (selected-window) opencode-test-transient-buffer)
       (cl-letf (((symbol-function 'display-buffer)
                  (lambda (buffer &rest _)
                    (unless (member (buffer-name (get-buffer buffer))
                                    (list transient--buffer-name opencode-question-buffer-name))
                      (ert-fail "Unexpected display"))
                    (or (get-buffer-window buffer)
                        (let ((window (split-window (frame-root-window) nil 'below)))
                          (display-buffer-record-window 'window window (get-buffer buffer))
                          (set-window-buffer window buffer)
                          window)))))
         (unwind-protect (progn ,@body)
           (transient--emergency-exit)
           (opencode-question-close)
           (remove-hook 'transient-exit-hook #'opencode--permission-on-exit))))))

(defun opencode-test-keys (keys)
  "Type KEYS, as the command loop would read them."
  (execute-kbd-macro (kbd keys)))

(defun opencode-test-shown-text (start end)
  "Return the text of the current buffer from START to END as it shows.
It is fontified first, as redisplay would, and what markup hides is
left out: invisible text, and text displayed as nothing."
  (when (font-lock-specified-p t)
    (font-lock-ensure start end))
  (let ((pieces nil)
        (position start))
    (while (< position end)
      (let ((next (next-char-property-change position end)))
        (unless (or (invisible-p position) (equal (get-char-property position 'display) ""))
          (push (buffer-substring-no-properties position next) pieces))
        (setq position next)))
    (apply #'concat (nreverse pieces))))

(defun opencode-test-panel-text ()
  "Return the text of the question panel as it shows."
  (with-current-buffer opencode-question-buffer-name
    (opencode-test-shown-text (point-min) (point-max))))

(defun opencode-test-panel-line (format)
  "Return the question panel's header line, or its mode line when FORMAT is `mode-line-format'.
Read from the functions making them: `format-mode-line' gives nothing
in a batch Emacs."
  (with-current-buffer opencode-question-buffer-name
    (string-replace "%%" "%" (substring-no-properties
                              (if (eq format 'header-line-format)
                                  (opencode-question--tab-line)
                                (opencode-question--hints))))))

(defun opencode-test-panel-shown-p ()
  "Return non-nil when the question panel shows, selected."
  (and (get-buffer opencode-question-buffer-name)
       (eq (window-buffer (selected-window)) (get-buffer opencode-question-buffer-name))))

(defun opencode-test-five-questions (session)
  "Return a question form of SESSION asking five questions, the third of several answers.
Their options, three or four, have descriptions."
  `((id . "frm_five") (sessionID . ,session) (title . "Questions")
    (metadata (kind . "question"))
    (fields ,@(cl-loop for index below 5
                       collect `((key . ,(format "q%d" index)) (title . ,(format "Topic %d" index))
                                 (description . ,(format "Question %d?" index))
                                 (type . ,(if (= index 2) "multiselect" "string"))
                                 (custom . t)
                                 (options ,@(cl-loop for option below (if (cl-oddp index) 4 3)
                                                     collect `((value . ,(format "v%d%d" index option))
                                                               (label . ,(format "Option %d.%d" index option))
                                                               (description . ,(format "Means %d.%d" index option))))))))))

(defun opencode-test-answer-five (between &optional direct)
  "Answer five questions opened from another transient, calling BETWEEN after each.
BETWEEN receives the session buffer and the index of the question just
answered.  DIRECT opens them with `opencode-respond' instead.  Return
the messages shown."
  (let* ((id (opencode-test-scenario "question"))
         (buffer (opencode-test-open-empty id))
         (form (opencode-test-five-questions id))
         (messages nil))
    (setq opencode-test-routes
          (cons (list 'get "/form\\'" (lambda (_) `((data ,form)))) opencode-test-routes))
    (with-current-buffer buffer (opencode-form-queue form))
    (opencode-test-with-transients buffer
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest arguments)
                   (when format (push (apply #'format-message format arguments) messages)))))
        (if direct
            (with-current-buffer buffer (opencode-respond))
          (call-interactively #'opencode-test-outer-transient)
          (opencode-test-keys "A"))
        (should (opencode-test-panel-shown-p))
        (should (equal (plist-get (plist-get opencode--active-form :entry) :index) 0))
        (should (string-prefix-p "❓ Question 0?\nChoose one answer, or type your own\n\n  1. Option 0.0\n     Means 0.0\n"
                                 (opencode-test-panel-text)))
        (should (string-search "  4. \n" (opencode-test-panel-text)))
        (should (string-prefix-p " ↑↓ move  1-3 choose  RET choose  TAB next  C-c C-c submit"
                                 (opencode-test-panel-line 'mode-line-format)))
        (opencode-test-keys "2")
        (funcall between buffer 0)
        (should (string-prefix-p "❓ Question 1?" (opencode-test-panel-text)))
        (should (string-prefix-p " ☑ Topic 0  ☐ Topic 1 " (opencode-test-panel-line 'header-line-format)))
        (opencode-test-keys "4")
        (funcall between buffer 1)
        (should (string-search "Choose any that apply" (opencode-test-panel-text)))
        (opencode-test-keys "1 3")
        (should (string-search "1. [x] Option 2.0" (opencode-test-panel-text)))
        (should (string-search "2. [ ] Option 2.1" (opencode-test-panel-text)))
        (opencode-test-keys "TAB")
        (funcall between buffer 2)
        (opencode-test-keys "5 m i n e RET")
        (funcall between buffer 3)
        ;; Back to the typed answer, kept, and on.
        (opencode-test-keys "<backtab>")
        (should (string-search "  5. mine ✓\n" (opencode-test-panel-text)))
        (opencode-test-keys "TAB 3")
        ;; The review lists the answers, its cursor on its last row, which submits.
        (let ((review (opencode-test-panel-text)))
          (should (string-prefix-p "Review your answers\n\n  1. Topic 0  Option 0.1\n" review))
          (should (string-search "  3. Topic 2  Option 2.0, Option 2.2\n  4. Topic 3  mine\n" review))
          (should (string-suffix-p "  Submit answers\n" review)))
        (opencode-test-keys "RET")
        (should-not (get-buffer opencode-question-buffer-name))))
    (with-current-buffer buffer
      (should (equal (car (opencode-test-requests-to 'post (format "/form/%s/reply" "frm_five")))
                     '((answer (q0 . "v01") (q1 . "v13") (q2 . ["v20" "v22"]) (q3 . "mine") (q4 . "v42")))))
      (should-not opencode-pending-forms))
    (should-not opencode--active-form)
    messages))

(ert-deftest opencode-test-question-from-another-transient ()
  "A form opened from another transient's suffix, as drover's menu does, is answered to the end.
Opened directly, it is answered alike, and never said deferred."
  (dolist (direct '(nil t))
    (opencode-test-with-server
      (let ((messages (opencode-test-answer-five #'ignore direct)))
        (should-not (seq-find (lambda (message) (string-prefix-p "OpenCode question deferred" message))
                              messages))))))

(ert-deftest opencode-test-question-survives-events ()
  "Between questions, the form asked again, synchronized, reloaded and reconnected stays answerable."
  (opencode-test-with-server
    (let ((opencode--stream-seen t))
      (opencode-test-dispatch '(((type . "server.connected") (data))))
      (opencode-test-answer-five
       (lambda (buffer index)
         (pcase index
           (0 (opencode-test-dispatch
               `(((type . "form.created")
                  (data (form . ,(opencode-test-five-questions (buffer-local-value 'opencode-session-id buffer))))))))
           (1 (with-current-buffer buffer (opencode-form-sync)))
           (2 (with-current-buffer buffer (opencode-session-reload)))
           (3 (opencode-test-dispatch '(((type . "server.connected") (data))))))
         (should (opencode-test-panel-shown-p))
         (with-current-buffer buffer
           (should (= (length opencode-pending-forms) 1))
           (should (eq (car opencode-pending-forms) (plist-get opencode--active-form :entry)))
           (should (= (plist-get (car opencode-pending-forms) :index) (1+ index)))))))))

(ert-deftest opencode-test-question-resolved-while-typing ()
  "A form answered elsewhere while an answer is typed closes the panel, without a reply or an error."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id)))
      (with-current-buffer buffer (opencode-form-queue (opencode-test-five-questions id)))
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        (opencode-test-keys "4 l a t")
        (should (member "The OpenCode question was answered elsewhere"
                        (opencode-test-messages-shown
                          (opencode-test-dispatch
                           `(((type . "form.replied") (data (sessionID . ,id) (id . "frm_five"))))))))
        (should-not (get-buffer opencode-question-buffer-name))
        (should (eq (window-buffer (selected-window)) buffer)))
      (should-not (opencode-test-requests-to 'post "/reply"))
      (should-not opencode--active-form)
      (with-current-buffer buffer (should-not opencode-pending-forms)))))

(ert-deftest opencode-test-question-asked-again-while-typing ()
  "A question asked again while its answer is typed keeps the panel, and takes the answer."
  (dolist (early '(nil t))
    (opencode-test-asking
      (plist-put entry :index 0)
      (aset (plist-get entry :answers) 0 nil)
      (opencode-test-with-transients (current-buffer)
        (opencode-respond)
        (opencode-test-keys "3 l a t")
        (with-current-buffer opencode-test-transient-buffer (sync))
        (should-not (opencode--form-open-p entry))
        (should (opencode-test-panel-shown-p))
        ;; Submitted before the service asks again, or after.
        (unless early (opencode-test-form-event "created" again))
        (should (opencode-test-panel-shown-p))
        (opencode-test-keys "e r C-c C-c")
        (should-not (get-buffer opencode-question-buffer-name))
        (when early (opencode-test-form-event "created" again)))
      (should (equal (replies "frm_again") '(((answer (q0 . "later"))))))
      (should-not (replies (alist-get 'id form)))
      (should-not opencode-pending-forms))))

(ert-deftest opencode-test-question-dismissed-in-panel ()
  "C-c C-k dismisses the form, its agent told so, and gives the turn back to nobody."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id))
           (handed nil)
           (opencode-handed-back-functions (list (lambda (kind) (push kind handed)))))
      (with-current-buffer buffer (opencode-form-queue (opencode-test-five-questions id)))
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        (opencode-test-keys "2 C-c C-k")
        (should-not (get-buffer opencode-question-buffer-name)))
      (let ((dismissal (seq-find (lambda (request)
                                   (and (eq (plist-get request :method) 'delete)
                                        (string-suffix-p "/form/frm_five" (plist-get request :path))))
                                 opencode-test-requests)))
        (should dismissal)
        (should (equal (alist-get 'message (plist-get dismissal :query)) "dismissed")))
      (should-not handed))))

(ert-deftest opencode-test-question-field-editing ()
  "The panel's field takes text typed, yanked and deleted; the rest of the panel stays read-only."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id)))
      (with-current-buffer buffer (opencode-form-queue (opencode-test-five-questions id)))
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        ;; A number goes to the field's row; there, numbers and letters type.
        (opencode-test-keys "4 a 1 DEL DEL DEL")
        (kill-new "pasted")
        (opencode-test-keys "C-y ! q")
        (with-current-buffer opencode-question-buffer-name
          (should (string-search "  4. pasted!q\n" (opencode-test-panel-text)))
          (should-error (save-excursion (goto-char (point-min)) (insert "x")) :type 'buffer-read-only))
        ;; Leaving the field keeps what it holds as the answer chosen.
        (opencode-test-keys "<up>")
        (should (equal (aref (plist-get (plist-get opencode--active-form :entry) :answers) 0)
                       (cons (vector nil nil nil) "pasted!q")))
        (should (string-search "  4. pasted!q ✓\n" (opencode-test-panel-text)))
        ;; Put away from the field, where q types, it shows again where it was.
        (opencode-test-keys "4 C-g")
        (should-not (get-buffer opencode-question-buffer-name))
        (with-current-buffer buffer (opencode-respond))
        (should (string-search "  4. pasted!q ✓\n" (opencode-test-panel-text)))))))

(defmacro opencode-test-asked (question &rest body)
  "Run BODY with the panel asking a single choice of One and Two, or an answer typed.
QUESTION is a plist whose properties replace that question's.  BODY
calls `field', the text of the field, or nil once the panel went, and
`sent', what was submitted, as (VALUE), or nil."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (let* ((question (append ,question
                              (list :key "q0" :kind 'single :header "Way" :question "Which way?" :custom t
                                    :options '((:label "One" :value "v1") (:label "Two" :value "v2")))))
            (state (list :answers (vector nil) :index 0))
            (submitted nil))
       (cl-labels ((ask ()
                     (opencode-question-show :questions (list question) :state state
                                             :submit (lambda () (setq submitted t)) :dismiss #'ignore))
                   (field ()
                     (when-let* ((buffer (get-buffer opencode-question-buffer-name)))
                       (with-current-buffer buffer
                         (buffer-substring-no-properties (car opencode-question--field)
                                                         (cdr opencode-question--field)))))
                   (sent ()
                     (and submitted
                          (list (opencode-question-value question (aref (plist-get state :answers) 0))))))
         (ignore #'field #'sent)
         (opencode-test-with-transients (current-buffer)
           (ask)
           ,@body)))))

(ert-deftest opencode-test-question-field-keys ()
  "The keys of the field type and edit its text alone, and never leave it by moving nor by scrolling."
  (let ((long (mapconcat (lambda (line) (format "Line %d of the body." line)) (number-sequence 1 60) "\n\n")))
    (pcase-dolist (`(,keys ,text . ,question)
                   `(("3 h i S-SPC y o" "hi yo")
                     ("3 S-SPC a" " a")
                     ("h i S-SPC 1 q" "hi 1q" :kind text :options nil)
                     ;; Moving stops at the ends of the field, where numbers and letters still type.
                     ("3 a b C-b C-b C-b 1" "1ab")
                     ("3 a <left> <left> q" "qa")
                     ("3 a b SPC c M-b M-b M-b 1" "1ab c")
                     ("3 a <right> C-f 1" "a1")
                     ("3 M-b M-f 1" "1")
                     ("3 a b SPC c C-a M-f x C-e y" "abx cy")
                     ;; So does deleting.
                     ("3 a b SPC c C-a M-d x" "x c")
                     ("3 a b C-k x" "abx")
                     ("3 a b C-a C-k C-y C-y" "abab")
                     ("3 a b <up> 3 C-a C-k x" "x")
                     ("3 a b M-DEL M-DEL x" "x")
                     ("3 DEL C-d <delete> x" "x")
                     ("3 a b c S-<left> S-<left> DEL" "a")
                     ("3 a b c C-x h DEL x" "x")
                     ("3 a C-/ b" "b")
                     ("3 a C-j b" "a\nb")
                     ;; Scrolled away, the answer is still what is typed.
                     ("3 h i S-SPC 1" "hi 1" :body ,long)
                     ("3 h i M-v 1" "hi1" :body ,long)
                     ("3 h i M-v M-v DEL" "h" :body ,long)
                     ("3 h i M-< C-y" "hikilled" :body ,long)))
      (ert-info ((format "Typing %s" keys))
        (opencode-test-asked question
          (let ((kill-ring nil) (kill-ring-yank-pointer nil)
                (interprogram-paste-function nil) (interprogram-cut-function nil)
                (transient-mark-mode t))
            (kill-new "killed")
            (opencode-test-keys keys))
          (should (equal (field) text))
          (should-not (sent)))))
    ;; Scrolling did take point out of the field.
    (opencode-test-asked (list :body long)
      (opencode-test-keys "3 h i M-v")
      (with-current-buffer opencode-question-buffer-name
        (should (< (point) (car opencode-question--field))))
      (opencode-test-keys "RET")
      (should (equal (sent) '("hi"))))))

(ert-deftest opencode-test-question-option-after-typing ()
  "An option chosen once an answer was typed is the one sent, not what was typed."
  (pcase-dolist (`(,keys ,value) '(("3 a b RET" "ab")
                                   ("3 a b C-c C-c" "ab")
                                   ("3 a b <up> RET" "v2")
                                   ("3 a b <up> 1" "v1")
                                   ("3 a b <up> SPC C-c C-c" "v2")
                                   ("3 a b <up> S-SPC C-c C-c" "v2")
                                   ("3 a b <up> C-c C-c" "ab")
                                   ("2 " "v2")))
    (ert-info ((format "Typing %s" keys))
      (opencode-test-asked nil
        (opencode-test-keys keys)
        (should (equal (sent) (list value))))))
  ;; One of several answers, it is sent with them.
  (opencode-test-asked '(:kind multiple)
    (opencode-test-keys "3 a b <up> S-SPC C-c C-c RET")
    (should (equal (sent) '(["v2" "ab"])))))

(ert-deftest opencode-test-question-asked-while-shown ()
  "Asking again the form the panel shows keeps what is typed in its field."
  (opencode-test-asked nil
    (opencode-test-keys "3 a b")
    (ask)
    (should (equal (field) "ab"))
    (opencode-test-keys "c RET")
    (should (equal (sent) '("abc")))))

(ert-deftest opencode-test-question-entry-before-panel ()
  "A form queued before the panel, its entry without questions, is answered in it all the same."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id)))
      (with-current-buffer buffer
        (opencode-form-queue (opencode-test-five-questions id))
        ;; As an earlier version queued it: its first question answered, the second shown.
        (let ((entry (car opencode-pending-forms)))
          (setcar opencode-pending-forms
                  (list :id (plist-get entry :id) :form (plist-get entry :form) :call-id nil :index 1
                        :answers (vector (cons (vector nil t nil) nil) nil nil nil nil) :submitted nil))))
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        (should (string-prefix-p "❓ Question 1?" (opencode-test-panel-text)))
        (opencode-test-keys "C-c C-c"))
      (should (equal (car (opencode-test-requests-to 'post "/form/frm_five/reply"))
                     '((answer (q0 . "v01"))))))))

(ert-deftest opencode-test-question-panel-window ()
  "In a graphical frame, the panel shows below, selected and fitted, its lines drawn, and goes with its window."
  :tags '(gui)
  (skip-unless (display-graphic-p))
  (let ((display (symbol-function 'display-buffer)))
    (opencode-test-with-server
      (let* ((id (opencode-test-scenario "question"))
             (buffer (opencode-test-open-empty id))
             (opencode--active-form nil))
        (with-current-buffer buffer (opencode-form-queue (opencode-test-five-questions id)))
        (cl-letf (((symbol-function 'display-buffer) display))
          (save-window-excursion
            (delete-other-windows)
            (set-window-buffer (selected-window) buffer)
            (let ((origin (selected-window)))
              (unwind-protect
                  (progn
                    (with-current-buffer buffer (opencode-respond))
                    (let ((window (selected-window)))
                      (should (eq (window-buffer window) (get-buffer opencode-question-buffer-name)))
                      (should (eq (window-parameter window 'window-side) 'bottom))
                      ;; Fitted to the question, which it shows whole.
                      (should (<= (window-total-height window) (/ (frame-height) 2)))
                      (redisplay)
                      (should (pos-visible-in-window-p
                               (with-current-buffer (window-buffer window) (1- (point-max))) window))
                      (with-current-buffer (window-buffer window)
                        (should (string-search "☐ Topic 0" (format-mode-line header-line-format nil window)))
                        (should (string-search "C-c C-k dismiss" (format-mode-line mode-line-format nil window))))
                      (opencode-test-keys "q")
                      (should-not (window-live-p window))
                      (should (eq (selected-window) origin))))
                (opencode-question-close)))))))))

(ert-deftest opencode-test-permission-from-another-transient ()
  "A permission opened from another transient's suffix stays the one shown, closed once answered elsewhere."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "permission"))
           (buffer (opencode-test-open-empty id))
           (rest (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")))
      (opencode-test-with-transients buffer
        (call-interactively #'opencode-test-outer-transient)
        (opencode-test-keys "A")
        (should (opencode-transient-displayed-p 'opencode-permission-transient))
        (should (equal (plist-get opencode--active-permission :id)
                       (plist-get (car (buffer-local-value 'opencode-pending-permissions buffer)) :id)))
        (opencode-test-dispatch-until rest "permission.replied")
        (should-not (opencode-transient-displayed-p 'opencode-permission-transient))
        (should-not opencode--active-permission)))))
;;;; Answering in place

(defvar opencode-test-in-place-session nil
  "Session whose request `opencode-test-list-respond' answers in place.")

(transient-define-suffix opencode-test-list-respond ()
  "Answer the request of `opencode-test-in-place-session' in place, as drover's list may."
  (interactive)
  (opencode-respond-session opencode-test-in-place-session nil t))

(transient-define-prefix opencode-test-list-transient ()
  "Stand for drover's menu over its session list."
  [("A" "Answer" opencode-test-list-respond)])

(defmacro opencode-test-in-place (session &rest body)
  "Run BODY answering SESSION's requests in place from a list in the only window.
The list's buffer stands for drover's; showing any buffer but a
transient's menu or the question panel fails, and so does showing a
session buffer otherwise."
  (declare (indent 1) (debug t))
  `(let ((opencode-test-in-place-session ,session)
         (list (get-buffer-create " *opencode-test-list*")))
     (unwind-protect
         (opencode-test-with-transients list
           ,@body
           (should (eq (window-buffer (frame-first-window)) list))
           (should-not (seq-some (lambda (buffer) (get-buffer-window buffer t))
                                 (hash-table-values opencode-session-buffers))))
       (kill-buffer list))))

(defun opencode-test-heading-line (heading)
  "Return the first line of transient HEADING."
  (car (split-string heading "\n")))

(ert-deftest opencode-test-permission-in-place ()
  "A permission answered from a list has only its command and why above the controls."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "permission"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")
      (let ((permission (car (buffer-local-value 'opencode-pending-permissions buffer))))
        (opencode-test-in-place id
          ;; Menus delayed or off still show: the menu holds the request.
          (cl-progv (list opencode--transient-menu-variable) (list nil)
            (call-interactively #'opencode-test-list-transient)
            (opencode-test-keys "A"))
          (should (opencode-transient-displayed-p 'opencode-permission-transient))
          (should (window-live-p transient--window))
          (should (equal (substring-no-properties (opencode--permission-description))
                         "rm junk.txt\nWhy: rule \"rm *\": rm junk.txt"))
          (opencode-test-keys "o"))
        (should (equal (car (opencode-test-requests-to
                             'post (format "/api/session/%s/permission/%s/reply" id (plist-get permission :id))))
                       '((decision . "once"))))
        (with-current-buffer buffer
          (should-not opencode-pending-permissions)
          (should-not (plist-get (opencode-block-data (opencode--permission-block permission)) :waiting)))
        (should-not opencode--active-permission)))))

(ert-deftest opencode-test-permission-in-place-scrolls-menu ()
  "Answered in place, the transcript keys scroll the menu, not the list they were called from."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "permission"))
           (buffer (opencode-test-open-empty id))
           (scrolled nil))
      (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")
      (opencode-test-in-place id
        (with-current-buffer buffer (opencode-respond-session id nil t))
        (cl-letf (((symbol-function 'scroll-up-command)
                   (lambda (&rest _) (push (selected-window) scrolled))))
          (opencode-test-keys "C-v"))
        (should (equal scrolled (list transient--window)))
        (should (opencode-transient-displayed-p 'opencode-permission-transient)))
      ;; Answered in its buffer, they scroll its transcript.
      (setq scrolled nil)
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        (cl-letf (((symbol-function 'scroll-up-command)
                   (lambda (&rest _) (push (selected-window) scrolled))))
          (opencode-test-keys "C-v"))
        (should (equal scrolled (list (get-buffer-window buffer))))))))

(ert-deftest opencode-test-form-in-place ()
  "A form answered in place names the session first, then the form."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "read-tools"))
           (buffer (opencode-test-open-empty id)))
      (with-current-buffer buffer (opencode-form-queue (opencode-test-tool-form "call_none")))
      (opencode-test-in-place id
        (opencode-respond-session id nil t)
        (should (string-prefix-p (concat (opencode-test-session-title id) "  ") (opencode-test-panel-text)))
        (should (string-search "\nWeb Search\n\n❓ Allow OpenCode" (opencode-test-panel-text)))
        (opencode-test-keys "2"))
      (should (equal (car (opencode-test-requests-to 'post "/form/frm_websearch/reply"))
                     '((answer (choice . "disable"))))))))

(defun opencode-test-edit-permission (session message call)
  "Dispatch an edit CALL of assistant MESSAGE in SESSION asking a permission; return the request's ID."
  (let ((base `((sessionID . ,session) (assistantMessageID . ,message) (id . ,call))))
    (opencode-test-dispatch
     `(((type . "session.step.started") (data (sessionID . ,session) (assistantMessageID . ,message)))
       ((type . "session.tool.input.started") (data ,@base (name . "edit")))
       ((type . "session.tool.called")
        (data ,@base (input (path . "notes.txt") (oldString . "alpha\nbeta\ngamma")
                            (newString . "alpha\nBETA\ngamma\ndelta"))))
       ((type . "permission.asked")
        (data (id . ,(concat "per_" call)) (sessionID . ,session) (action . "edit")
              (resources "notes.txt") (save "*")
              (source (type . "tool") (messageID . ,message) (id . ,call))))))
    (concat "per_" call)))

(ert-deftest opencode-test-permission-change-stays-in-expansion ()
  "File changes stay in the expansion, whether the compact form is opened here or from a list."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-edit-permission id "msg_test_edit" "call_test_edit")
      (opencode-test-in-place id
        (opencode-respond-session id nil t)
        (should (equal (opencode--permission-description) "Edit notes.txt"))
        (with-current-buffer buffer
          (let ((block (opencode-block "call_test_edit")))
            (opencode-expand-block block)
            (should (string-search "-beta" (opencode-test-text buffer)))
            (should (string-search "+BETA" (opencode-test-text buffer)))
            (should (string-search "+delta" (opencode-test-text buffer)))))
        (opencode-test-keys "n"))
      (should (equal (car (opencode-test-requests-to 'post "/permission/per_call_test_edit/reply"))
                     '((decision . "reject"))))
      (with-current-buffer buffer (should-not opencode-pending-permissions))
      ;; Answered in its buffer, the transcript shows the change instead.
      (opencode-test-edit-permission id "msg_test_edit_3" "call_test_edit_3")
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        (should (equal (opencode--permission-description) "Edit notes.txt"))))))

(ert-deftest opencode-test-question-in-place ()
  "Questions are answered from a list to the last one, the panel naming the session, its buffer shown nowhere."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id))
           (title (opencode-test-session-title id)))
      (with-current-buffer buffer (opencode-form-queue (opencode-test-five-questions id)))
      (opencode-test-in-place id
        (call-interactively #'opencode-test-list-transient)
        (opencode-test-keys "A")
        (should (opencode-test-panel-shown-p))
        (dolist (keys '("2" "4" "1 3 TAB" "5 m i n e RET" "3"))
          (should (string-prefix-p title (opencode-test-panel-text)))
          (opencode-test-keys keys))
        (should (string-search "Review your answers" (opencode-test-panel-text)))
        (opencode-test-keys "RET"))
      (should (equal (car (opencode-test-requests-to 'post "/form/frm_five/reply"))
                     '((answer (q0 . "v01") (q1 . "v13") (q2 . ["v20" "v22"]) (q3 . "mine") (q4 . "v42")))))
      (with-current-buffer buffer (should-not opencode-pending-forms))
      (should-not opencode--active-form))))

(ert-deftest opencode-test-question-resumed-in-place ()
  "A question put away in its buffer shows again in place where it was left, named by its session."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id))
           (title (opencode-test-session-title id)))
      (with-current-buffer buffer (opencode-form-queue (opencode-test-five-questions id)))
      (opencode-test-with-transients buffer
        (with-current-buffer buffer (opencode-respond))
        (should-not (string-prefix-p title (opencode-test-panel-text)))
        (opencode-test-keys "1 q")
        (should-not (get-buffer opencode-question-buffer-name))
        (should-not opencode--active-form))
      (opencode-test-in-place id
        (opencode-respond-session id nil t)
        (should (opencode-test-panel-shown-p))
        (should (string-prefix-p title (opencode-test-panel-text)))
        (should (string-search "❓ Question 1?" (opencode-test-panel-text)))
        (opencode-test-keys "1")
        (should (= (plist-get (plist-get opencode--active-form :entry) :index) 2))))))

(defconst opencode-test-rich-body
  "Run this first:

```elisp
(opencode-question-body-above overlay text message)
```

See [the docs](https://example.com/docs).

| Choice | Effect |
|---|---|
| Post | Sends it now |"
  "Markdown body with a code block, a link and a table, as a question may carry.")

(defvar opencode-test-table-windows nil
  "Windows `opencode-test-render-table' laid tables out for, the latest first.")

(defun opencode-test-render-table (beg end)
  "Render the Markdown table between BEG and END as the user's agent-shell renderer does.
Its borders and cells are faced through `font-lock-face' alone, in
`shadow' and `success', its rendering shows verbatim, and it keeps the
Comint output properties.  The window it is laid out for, the one
showing the buffer, goes to `opencode-test-table-windows'."
  (push (get-buffer-window (current-buffer) t) opencode-test-table-windows)
  (let ((output (opencode-output-properties beg))
        (end (copy-marker end t))
        (border (propertize "│" 'font-lock-face 'shadow)))
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (let* ((line-end (min (pos-eol) end))
               (cells (split-string (string-trim (buffer-substring-no-properties (point) line-end)
                                                 "[ \t|]+" "[ \t|]+")
                                    "[ \t]*|[ \t]*")))
          (delete-region (point) line-end)
          (insert (apply #'propertize
                         (concat border
                                 (mapconcat (lambda (cell) (propertize cell 'font-lock-face 'success))
                                            cells border)
                                 border)
                         output))
          (forward-line 1))))
    (opencode-mark-fontify beg end 'verbatim)
    (set-marker end nil)))

(defmacro opencode-test-with-rich-body (spec &rest body)
  "Run BODY with the panel showing `opencode-test-rich-body', answered in place.
SPEC is (BUFFER): BUFFER is bound to the session buffer, whose
transcript shows the body above the question's block.  Both are
fontified, as redisplay would, and their tables rendered by
`opencode-test-render-table'.  The question is answered after BODY."
  (declare (indent 1) (debug ((symbolp) body)))
  `(let ((opencode-render-table-function #'opencode-test-render-table)
         (opencode-test-table-windows nil))
     (opencode-test-with-server
       (let* ((id (opencode-test-scenario "question"))
              (,(car spec) (opencode-test-open-empty id)))
         (opencode-test-turn id "started")
         (opencode-test-question-with-body id "msg_body" "call_body" nil opencode-test-rich-body)
         (with-current-buffer ,(car spec)
           (font-lock-ensure))
         (opencode-test-in-place id
           (opencode-respond-session id nil t)
           (with-current-buffer opencode-question-buffer-name
             (font-lock-ensure))
           ,@body
           (opencode-test-keys "1"))))))

(defun opencode-test-code-block-look (start end)
  "Return how the body from START to END shows, as (TEXT FACES).
TEXT is the body as it shows, FACES those of the overlays markdown-ts
lays behind its code block."
  (list (opencode-test-shown-text start end)
        (seq-keep (lambda (overlay)
                    (and (overlay-get overlay 'markdown-ts-code-block) (overlay-get overlay 'face)))
                  (overlays-at (opencode-test-find "(opencode-question-body-above")))))

(defun opencode-test-face-shown (position)
  "Return the face text at POSITION of the current buffer shows in, overlays aside.
That is its `face', else its `font-lock-face', as Font Lock mode shows
it, which batch Emacs does not turn on."
  (or (get-text-property position 'face) (get-text-property position 'font-lock-face)))

(ert-deftest opencode-test-question-body-table-in-panel ()
  "A table of a body shows in the panel in the faces it has in the transcript, laid out for the panel's window."
  (opencode-test-with-rich-body (buffer)
    (let ((panel (get-buffer opencode-question-buffer-name)))
      (should (eq (car opencode-test-table-windows) (get-buffer-window panel)))
      (dolist (text '("Sends it now" "│Post"))
        (let ((faces (mapcar (lambda (shown)
                               (with-current-buffer shown
                                 (opencode-test-face-shown (opencode-test-find text))))
                             (list buffer panel))))
          (should (car faces))
          (should (equal (cadr faces) (car faces))))))))

(ert-deftest opencode-test-question-body-code-in-panel ()
  "A code block of a body shows in the panel as in the transcript: on its background, with no more blank lines."
  (opencode-test-with-rich-body (buffer)
    (let ((transcript (with-current-buffer buffer
                        (opencode-test-code-block-look (opencode-test-find "Run this first:")
                                                       (overlay-start (opencode-block "call_body")))))
          (panel (with-current-buffer opencode-question-buffer-name
                   (opencode-test-code-block-look (opencode-test-find "Run this first:")
                                                  (opencode-test-find "❓")))))
      (should (equal (cadr transcript) '(markdown-ts-code-block-markup-hidden)))
      (should (equal panel transcript)))))

(ert-deftest opencode-test-question-body-link-in-panel ()
  "A link of a body is a button in the panel, as in the transcript, which RET and a click follow."
  (opencode-test-with-rich-body (buffer)
    (with-current-buffer buffer
      (should (equal (button-get (button-at (opencode-test-find "the docs")) 'url) "https://example.com/docs")))
    (with-current-buffer opencode-question-buffer-name
      (let ((label (opencode-test-find "the docs"))
            (opened nil))
        (should (equal (button-get (button-at label) 'url) "https://example.com/docs"))
        (should-not (invisible-p label))
        (save-excursion
          (goto-char label)
          (should (eq (key-binding (kbd "RET")) #'push-button)))
        (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq opened url))))
          (push-button label))
        (should (equal opened "https://example.com/docs"))))))

(ert-deftest opencode-test-question-body-alone-is-markdown ()
  "Only the body is Markdown in the panel: a code block it leaves open ends with it, and the rows written again get no parser."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-turn id "started")
      (opencode-test-question-with-body id "msg_body" "call_body" nil "Run this:\n\n```sh\nmake check")
      (opencode-test-in-place id
        (opencode-respond-session id nil t)
        (with-current-buffer opencode-question-buffer-name
          (font-lock-ensure)
          (let ((parsers (length (treesit-parser-list nil nil 'embedded)))
                (body (car opencode-question--body)))
            (cl-flet ((in-code-p (text)
                        (seq-some (lambda (overlay) (overlay-get overlay 'markdown-ts-code-block))
                                  (overlays-at (opencode-test-find text)))))
              (should (in-code-p "make check"))
              (should-not (in-code-p "❓"))
              (should-not (in-code-p "Edit first")))
            ;; Going to the question again writes its rows again.
            (let ((tick (buffer-chars-modified-tick)))
              (opencode-test-keys "TAB")
              (should (> (buffer-chars-modified-tick) tick)))
            (font-lock-ensure)
            (should (eq (car opencode-question--body) body))
            (should (length= (treesit-parser-list nil nil 'embedded) parsers))))
        (opencode-test-keys "1"))
      (should (equal (car (opencode-test-requests-to 'post "/form/frm_body/reply"))
                     '((answer (q0 . "Post it")))))
      (with-current-buffer buffer (should-not (opencode-open-forms))))))

(ert-deftest opencode-test-question-body-panel-window ()
  "In a graphical frame, a body shows in the panel with its markup hidden, its code block on its background, its table laid out for the panel's window."
  :tags '(gui)
  (skip-unless (display-graphic-p))
  (let ((display (symbol-function 'display-buffer))
        (opencode-render-table-function #'opencode-test-render-table)
        (opencode-test-table-windows nil))
    (opencode-test-with-server
      (let* ((id (opencode-test-scenario "question"))
             (buffer (opencode-test-open-empty id))
             (opencode--active-form nil))
        (opencode-test-turn id "started")
        (opencode-test-question-with-body id "msg_body" "call_body" nil opencode-test-rich-body)
        (cl-letf (((symbol-function 'display-buffer) display))
          (save-window-excursion
            (delete-other-windows)
            ;; No window shows the transcript, as when answering from a list.
            (set-window-buffer (selected-window) (get-scratch-buffer-create))
            (unwind-protect
                (progn
                  (with-current-buffer buffer (opencode-respond))
                  (let ((window (selected-window)))
                    (should (eq (window-buffer window) (get-buffer opencode-question-buffer-name)))
                    (should (eq (car opencode-test-table-windows) window))
                    (should (<= (window-total-height window) (/ (frame-height) 2)))
                    (redisplay)
                    (with-current-buffer (window-buffer window)
                      (should (invisible-p (opencode-test-find "```")))
                      (should (seq-some (lambda (overlay) (overlay-get overlay 'markdown-ts-code-block))
                                        (overlays-at (opencode-test-find "(opencode-question-body-above")))))
                    (opencode-test-keys "1")))
              (opencode-question-close))))
        (should (equal (car (opencode-test-requests-to 'post "/form/frm_body/reply"))
                       '((answer (q0 . "Post it")))))))))

(ert-deftest opencode-test-in-place-opens-in-background ()
  "A session without a buffer gets one in the background, loads its request, and is answered in place."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (permission `((id . "per_test_background") (sessionID . ,id) (action . "shell")
                         (resources "make check") (save "make *")))
           (opencode-test-routes
            (cons (list 'get "/permission\\'" (lambda (_) `((data ,permission)))) opencode-test-routes)))
      (opencode-test-in-place id
        (opencode-respond-session id nil t)
        (should (buffer-live-p (gethash id opencode-session-buffers)))
        (should (opencode-transient-displayed-p 'opencode-permission-transient))
        (should (equal "make check" (opencode--permission-description)))
        (opencode-test-keys "a"))
      (should (equal (car (opencode-test-requests-to 'post "/permission/per_test_background/reply"))
                     '((decision . "always"))))
      (with-current-buffer (gethash id opencode-session-buffers)
        (should-not opencode-pending-permissions)))))

(ert-deftest opencode-test-in-place-loads-request ()
  "A buffer not knowing the session's request yet loads it, then answers it in place."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty id))
           (permission `((id . "per_test_late") (sessionID . ,id) (action . "shell")
                         (resources "make check") (save "make *"))))
      (with-current-buffer buffer (should-not (opencode-pending-request-p)))
      (let ((opencode-test-routes
             (cons (list 'get "/permission\\'" (lambda (_) `((data ,permission)))) opencode-test-routes)))
        (opencode-test-in-place id
          (opencode-respond-session id nil t)
          (should (opencode-transient-displayed-p 'opencode-permission-transient))
          (opencode-test-keys "o")))
      (should (opencode-test-requests-to 'post "/permission/per_test_late/reply"))
      (with-current-buffer buffer (should-not opencode-pending-permissions)))))

(ert-deftest opencode-test-subagent-in-place ()
  "Answered in place, a parent waiting only on its subagent answers the subagent's request, showing neither."
  (opencode-test-with-server
    (let* ((parent (opencode-test-scenario "subagent"))
           (child (opencode-test-scenario "subagent-child")))
      (opencode-test-open-empty parent)
      (opencode-test-dispatch-until
       (seq-filter (lambda (event)
                     (member (or (alist-get 'sessionID (alist-get 'data event))
                                 (alist-get 'sessionID (alist-get 'form (alist-get 'data event))))
                             (list parent child)))
                   (opencode-test-events))
       "permission.asked")
      (opencode--flush-sync)
      (let* ((child-buffer (gethash child opencode-session-buffers))
             (permission (car (buffer-local-value 'opencode-pending-permissions child-buffer))))
        (opencode-test-in-place parent
          (opencode-respond-session parent nil t)
          (should (eq (plist-get opencode--permission-transient-state :buffer) child-buffer))
          (should (equal (opencode-test-heading-line (opencode--permission-description)) "rm junk3.txt"))
          (opencode-test-keys "o"))
        (should (opencode-test-requests-to
                 'post (format "/api/session/%s/permission/%s/reply" child (plist-get permission :id))))
        (with-current-buffer child-buffer (should-not opencode-pending-permissions))))))

;;;; Sending while a request waits

(defvar opencode-test-choices nil
  "Keys `read-multiple-choice' answers under `opencode-test-choosing', in order.")

(defvar opencode-test-asked nil
  "Prompts `read-multiple-choice' showed under `opencode-test-choosing', newest first.")

(defvar opencode-test-answered nil
  "Answering commands called under `opencode-test-choosing', newest first.")

(defmacro opencode-test-choosing (choices &rest body)
  "Run BODY with `read-multiple-choice' answering CHOICES, keys in order.
The prompts it shows go to `opencode-test-asked'; asking more often
than CHOICES fails, and so do the answering commands, which are recorded
in `opencode-test-answered' instead."
  (declare (indent 1) (debug t))
  `(let ((opencode-test-choices ,choices)
         (opencode-test-asked nil)
         (opencode-test-answered nil))
     (cl-letf (((symbol-function 'read-multiple-choice)
                (lambda (prompt choices &rest _)
                  (push prompt opencode-test-asked)
                  (or (assq (or (pop opencode-test-choices) (ert-fail "Asked once too often")) choices)
                      (ert-fail "No such choice"))))
               ((symbol-function 'opencode-respond)
                (lambda () (interactive) (push (list 'respond (current-buffer)) opencode-test-answered)))
               ((symbol-function 'opencode-respond-session)
                (lambda (id &rest _) (push (list 'respond-session id) opencode-test-answered))))
       ,@body)))

(defun opencode-test-type (text)
  "Type TEXT at the end of the input."
  (goto-char (point-max))
  (insert text))

(defun opencode-test-sends ()
  "Return the bodies of the prompts, commands and shell commands requested, oldest first."
  (nreverse (delq nil (mapcar (lambda (request)
                                (when (string-match "/\\(prompt\\|command\\|shell\\)\\'" (plist-get request :path))
                                  (cons (intern (match-string 1 (plist-get request :path)))
                                        (plist-get request :body))))
                              opencode-test-requests))))

(ert-deftest opencode-test-send-while-question-asks ()
  "Sending while a question waits asks first: answering or cancelling keeps the input."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-waiting "question" "form.created")
      (should (opencode-open-forms))
      (opencode-test-type "use red instead")
      (opencode-test-choosing '(?c ?a ?q)
        (opencode-send-input)
        (should (equal (car opencode-test-asked)
                       "This session waits for your answer to a question; it reads the prompt only once the question is answered or dismissed."))
        (should-not (opencode-test-sends))
        (should (equal (opencode-test-typed) "use red instead"))
        ;; Answering opens the question, keeping the input, and says nothing more.
        (let ((messages nil))
          (cl-letf (((symbol-function 'message)
                     (lambda (format &rest arguments)
                       (when format (push (apply #'format-message format arguments) messages)))))
            (opencode-send-input))
          (should-not (member "Not sent" messages)))
        (should (equal opencode-test-answered `((respond ,(current-buffer)))))
        (should-not (opencode-test-sends))
        (should (equal (opencode-test-typed) "use red instead"))
        ;; Queued, it steers as usual, to wait: the question stays.
        (opencode-send-input)
        (should (equal (length opencode-test-asked) 3))
        (pcase-let ((`((prompt . ,body)) (opencode-test-sends)))
          (should (equal (alist-get 'text body) "use red instead"))
          (should (equal (alist-get 'delivery body) "steer")))
        (should-not (opencode-test-requests-to 'delete (format "/form/%s" (plist-get (car (opencode-open-forms)) :id))))
        (should (opencode-open-forms))
        (should (equal (opencode-test-typed) ""))))))

(ert-deftest opencode-test-send-while-waiting-menu ()
  "The choices of a send while a request waits come in order: send, queue, answer, cancel, discard."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-waiting "question" "form.created")
      (opencode-test-type "go")
      (let ((offered nil))
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (_prompt choices &rest _)
                     (setq offered choices)
                     (assq ?c choices))))
          (opencode-send-input))
        (should (equal (mapcar (lambda (choice) (list (car choice) (cadr choice))) offered)
                       '((?s "send") (?q "queue") (?a "answer") (?c "cancel") (?d "discard"))))))))

(ert-deftest opencode-test-send-dismisses-question ()
  "Sending past a question dismisses it, telling the agent why, then sends and hands the turn back."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-waiting "question" "form.created")
      (let* ((form (plist-get (car (opencode-open-forms)) :id))
             (handed nil)
             (opencode-handed-back-functions (list (lambda (kind) (push kind handed)))))
        (opencode-test-type "use red instead")
        (opencode-test-choosing '(?s)
          (opencode-send-input))
        (let ((dismissal (seq-find (lambda (request)
                                     (and (eq (plist-get request :method) 'delete)
                                          (string-suffix-p (format "/form/%s" form) (plist-get request :path))))
                                   opencode-test-requests)))
          (should dismissal)
          (should (equal (alist-get 'message (plist-get dismissal :query)) opencode-dismiss-to-send-message)))
        (pcase-let ((`((prompt . ,body)) (opencode-test-sends)))
          (should (equal (alist-get 'text body) "use red instead")))
        (should (equal handed '(prompt)))
        (should (equal (opencode-test-typed) ""))))))

(ert-deftest opencode-test-send-dismisses-only-once-sent ()
  "A later check keeping the input leaves the requests waiting."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-waiting "question" "form.created")
      (let ((opencode-send-checks (append opencode-send-checks (list (lambda (_) 'cancel)))))
        (opencode-test-type "use red instead")
        (opencode-test-choosing '(?s)
          (opencode-send-input))
        (should-not (opencode-test-requests-to 'delete (format "/form/%s" (plist-get (car (opencode-open-forms)) :id))))
        (should-not (opencode-test-sends))
        (should (equal (opencode-test-typed) "use red instead"))))))

(ert-deftest opencode-test-queue-hands-nothing-back ()
  "Input queued behind a request hands the turn back neither from RET nor through Comint."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-waiting "question" "form.created")
      (let* ((handed nil)
             (opencode-handed-back-functions (list (lambda (kind) (push kind handed)))))
        (opencode-test-choosing '(?q ?q)
          (opencode-test-type "first")
          (opencode-send-input)
          (opencode-test-type "second")
          (comint-send-input nil t))
        (should (equal (mapcar (lambda (send) (alist-get 'text (cdr send))) (opencode-test-sends))
                       '("first" "second")))
        (should-not handed)))))

(ert-deftest opencode-test-discard-input ()
  "Discarding deletes the input into the kill ring, its attachments with it, and sends nothing."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-waiting "question" "form.created")
      (let ((kill-ring nil))
        (opencode-test-type "never mind")
        (opencode-test-choosing '(?d)
          (opencode-send-input))
        (should (equal (opencode-test-typed) ""))
        (should (equal (car kill-ring) "never mind"))
        (should-not opencode--attachments)
        (should-not (opencode-test-sends))
        (should (opencode-open-forms))
        ;; Input Comint took is discarded the same way.
        (opencode-test-type "nor this")
        (opencode-test-choosing '(?d)
          (comint-send-input nil t))
        (should (equal (opencode-test-typed) ""))
        (should (equal (car kill-ring) "nor this"))
        (should-not (opencode-test-sends))))))

(ert-deftest opencode-test-empty-input-sends-nothing ()
  "RET on an empty or blank input starts no turn."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-waiting "question" "form.created")
      (dolist (input '("" "  \n "))
        (opencode-test-type input)
        (opencode-test-choosing nil
          (opencode-send-input))
        (should-not (opencode-test-sends))
        (should (equal (opencode-test-typed) input))
        (delete-region (opencode-pmark) (point-max))))))

(ert-deftest opencode-test-send-while-permission-asks ()
  "A command sent while a permission request waits asks too, naming the request, and sending rejects it with a correction."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-waiting "permission" "permission.asked")
      (let ((permission (car opencode-pending-permissions)))
        (opencode-test-type "/review HEAD")
        (opencode-test-choosing '(?s)
          (opencode-send-input)
          (should (string-prefix-p "This session waits for your answer to a permission request;"
                                   (car opencode-test-asked)))
          (should (equal (opencode-test-requests-to
                          'post (format "/permission/%s/reply" (plist-get permission :id)))
                         `(((decision . "reject") (message . ,opencode-dismiss-to-send-message)))))
          (should-not opencode-pending-permissions)
          (should (equal (mapcar #'car (opencode-test-sends)) '(command))))))))

(ert-deftest opencode-test-send-while-waiting-without-asking ()
  "Queued input, shell commands and sends without a check go out unasked, to wait."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-waiting "question" "form.created")
      (opencode-test-choosing nil
        (opencode-test-type "after this turn")
        (opencode-queue-input)
        (opencode-test-type "!ls")
        (opencode-send-input)
        ;; Scheduled sends call the function directly.
        (opencode-session-send "scheduled" :show t)
        (let ((opencode-prompt-delivery 'queue))
          (opencode-test-type "queued by default")
          (opencode-send-input))
        (should-not opencode-test-asked)
        (should (equal (mapcar (lambda (send) (list (car send) (or (alist-get 'delivery (cdr send))
                                                                   (alist-get 'command (cdr send)))))
                               (opencode-test-sends))
                       '((prompt "queue") (shell "ls") (prompt "steer") (prompt "queue"))))))))

(ert-deftest opencode-test-queued-behind-request-hands-nothing-back ()
  "Input queued while a request waits hands no turn back; with none waiting, it does.
The session still waits on the user: queueing it, unasked, waits on the
request as the queue choice of the question does."
  (opencode-test-with-server
   (with-current-buffer (opencode-test-open-waiting "question" "form.created")
     (let* ((handed nil)
            (opencode-handed-back-functions (list (lambda (kind) (push kind handed)))))
       (opencode-test-choosing nil
         (opencode-test-type "after this turn")
         (opencode-queue-input)
         (let ((opencode-prompt-delivery 'queue))
           (opencode-test-type "queued by default")
           (opencode-send-input)))
       (should (equal (mapcar (lambda (send) (alist-get 'text (cdr send))) (opencode-test-sends))
                      '("after this turn" "queued by default")))
       (should-not handed))))
  (opencode-test-with-server
   (with-current-buffer (opencode-test-open-empty (opencode-test-scenario "text"))
     (let* ((handed nil)
            (opencode-handed-back-functions (list (lambda (kind) (push kind handed)))))
       (opencode-test-choosing nil
         (opencode-test-type "after this turn")
         (opencode-queue-input))
       (should (equal handed '(prompt)))))))

(ert-deftest opencode-test-send-without-request-unasked ()
  "With nothing waiting, sending never asks."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open-empty (opencode-test-scenario "text"))
      (opencode-test-choosing nil
        (opencode-test-type "hello")
        (opencode-send-input)
        (should-not opencode-test-asked)
        (should (equal (mapcar #'car (opencode-test-sends)) '(prompt)))))))

(defun opencode-test-subagent-events (&optional background)
  "Return the events of the subagent scenario's parent and child, oldest first.
With BACKGROUND, the parent runs the subagent in the background: its
call says so and ends at once, the subagent still running, as the
service reports such a call."
  (let* ((parent (opencode-test-scenario "subagent"))
         (child (opencode-test-scenario "subagent-child"))
         (events (seq-filter (lambda (event)
                               (member (or (alist-get 'sessionID (alist-get 'data event))
                                           (alist-get 'sessionID (alist-get 'form (alist-get 'data event))))
                                       (list parent child)))
                             (opencode-test-events))))
    (if (not background)
        events
      (mapcan
       (lambda (event)
         (let ((type (alist-get 'type event))
               (data (alist-get 'data event)))
           (cl-flet ((with-data (data) (cons (cons 'data data) (assq-delete-all 'data (copy-alist event)))))
             (cond
              ((not (equal (alist-get 'sessionID data) parent)) (list event))
              ((and (equal type "session.tool.called") (alist-get 'agent (alist-get 'input data)))
               (list (with-data (cons (cons 'input (append (alist-get 'input data) '((background . t))))
                                      (assq-delete-all 'input (copy-alist data))))))
              ((and (equal type "session.tool.progress")
                    (equal (alist-get 'sessionID (alist-get 'metadata data)) child))
               (list event
                     `((type . "session.tool.success")
                       (data (sessionID . ,parent)
                             (assistantMessageID . ,(alist-get 'assistantMessageID data))
                             (id . ,(alist-get 'id data))
                             (content ((type . "text")
                                       (text . ,(format "The subagent is working in the background (sessionID: %s)."
                                                        child))))
                             (metadata (sessionID . ,child) (status . "running"))))))
              ;; Its foreground completion.
              ((and (equal type "session.tool.success")
                    (equal (alist-get 'sessionID (alist-get 'metadata data)) child))
               nil)
              (t (list event))))))
       events))))

(defun opencode-test-open-subagent-asking (&optional background)
  "Open the subagent scenario's parent and stream until its child asks permission.
BACKGROUND runs the child in the background, as for
`opencode-test-subagent-events'.  Return the parent's buffer."
  (let ((buffer (opencode-test-open-empty (opencode-test-scenario "subagent"))))
    (opencode-test-dispatch-until (opencode-test-subagent-events background) "permission.asked")
    (opencode--flush-sync)
    (should (buffer-live-p (gethash (opencode-test-scenario "subagent-child") opencode-session-buffers)))
    buffer))

(defun opencode-test-subagent-block (buffer)
  "Return the data of the block of the subagent call in BUFFER."
  (with-current-buffer buffer
    (opencode-block-data (seq-find (lambda (overlay)
                                     (equal (plist-get (opencode-block-data overlay) :tool) "subagent"))
                                   (opencode-tool-blocks)))))

(ert-deftest opencode-test-send-while-subagent-asks ()
  "A subagent run in the foreground and asking makes its parent ask, naming it, and is answered in its buffer."
  (opencode-test-with-server
    (let* ((child (opencode-test-scenario "subagent-child"))
           (buffer (opencode-test-open-subagent-asking)))
      (with-current-buffer buffer
        (should (equal (plist-get (opencode-test-subagent-block buffer) :status) "running"))
        (should (equal opencode--pending-children (list child)))
        (setq opencode-test-requests nil)
        (opencode-test-type "never mind")
        (opencode-test-choosing '(?a)
          (opencode-send-input)
          (should (equal (car opencode-test-asked)
                         (format-message "Its subagent `%s' waits for your answer to a permission request; this session reads the prompt only once the request is answered or dismissed."
                                         (opencode-test-session-title child))))
          (should (equal opencode-test-answered `((respond-session ,child))))
          (should-not (opencode-test-sends))
          (should (equal (opencode-test-typed) "never mind")))))))

(ert-deftest opencode-test-send-dismisses-subagent-request ()
  "Sending past a subagent's request rejects it in the subagent's buffer, then sends to the parent."
  (opencode-test-with-server
    (let* ((child (opencode-test-scenario "subagent-child"))
           (buffer (opencode-test-open-subagent-asking))
           (child-buffer (gethash child opencode-session-buffers))
           (permission (car (buffer-local-value 'opencode-pending-permissions child-buffer))))
      (with-current-buffer buffer
        (setq opencode-test-requests nil)
        (opencode-test-type "never mind")
        (opencode-test-choosing '(?s)
          (opencode-send-input))
        (should (equal (opencode-test-requests-to
                        'post (format "/api/session/%s/permission/%s/reply" child (plist-get permission :id)))
                       `(((decision . "reject") (message . ,opencode-dismiss-to-send-message)))))
        (with-current-buffer child-buffer (should-not opencode-pending-permissions))
        (pcase-let ((`((prompt . ,body)) (opencode-test-sends)))
          (should (equal (alist-get 'text body) "never mind")))))))

(ert-deftest opencode-test-send-while-background-subagent-asks ()
  "A subagent run in the background holds up nothing: its parent sends at once, and still answers it."
  (opencode-test-with-server
    (let* ((child (opencode-test-scenario "subagent-child"))
           (buffer (opencode-test-open-subagent-asking t)))
      (with-current-buffer buffer
        (let ((block (opencode-test-subagent-block buffer)))
          (should (equal (plist-get block :status) "completed"))
          (should (equal (opencode-tool-background-note block) "in the background")))
        (should-not opencode--pending-children)
        (should-not (opencode-awaited-requests))
        (should (equal (mapcar (lambda (request) (plist-get request :session)) (opencode-tree-requests))
                       (list child)))
        (setq opencode-test-requests nil)
        (opencode-test-type "meanwhile, look at the docs")
        (opencode-test-choosing nil
          (opencode-send-input)
          (should-not opencode-test-asked)
          (pcase-let ((`((prompt . ,body)) (opencode-test-sends)))
            (should (equal (alist-get 'text body) "meanwhile, look at the docs"))
            (should (equal (alist-get 'delivery body) "steer"))))
        ;; Answering from the parent still reaches the subagent.
        (cl-letf (((symbol-function 'opencode-respond-session)
                   (lambda (id &rest arguments) (push (cons id arguments) opencode-test-answered))))
          (let ((opencode-test-answered nil))
            (opencode-respond)
            (should (equal opencode-test-answered `((,child))))))))))

(ert-deftest opencode-test-send-while-registry-knows-request ()
  "Requests the registry knows count when they hold up the session: its own, and its foreground subagents'."
  (opencode-test-with-server
    (let* ((parent (opencode-test-scenario "subagent"))
           (child (opencode-test-scenario "subagent-child"))
           (buffer (opencode-test-open-empty parent))
           (opencode-state--ready t)
           (opencode-state--stream opencode-events--stream))
      ;; The parent runs its child in the foreground; the child has no buffer.
      (opencode-test-dispatch-until (opencode-test-events parent) "session.tool.progress")
      (should-not (gethash child opencode-session-buffers))
      (puthash parent (list :id parent :running t) opencode-state--sessions)
      (puthash child (list :id child :parent-id parent :running t :title "Delete junk"
                           :requests '((:kind question :id "frm_child" :time 2.0)))
               opencode-state--sessions)
      ;; Below a subagent without a buffer, nothing tells how it runs its own.
      (puthash "ses_test_grandchild" (list :id "ses_test_grandchild" :parent-id child :running t
                                           :requests '((:kind permission :id "per_grandchild" :time 1.0)))
               opencode-state--sessions)
      ;; No call of the parent runs it: it runs in the background.
      (puthash "ses_test_background" (list :id "ses_test_background" :parent-id parent :running t
                                           :requests '((:kind question :id "frm_background" :time 3.0)))
               opencode-state--sessions)
      (puthash "ses_test_other" (list :id "ses_test_other" :running t
                                      :requests '((:kind question :id "frm_other" :time 0.5)))
               opencode-state--sessions)
      (with-current-buffer buffer
        (should (equal (mapcar (lambda (request) (plist-get request :id)) (opencode-tree-requests))
                       '("per_grandchild" "frm_child" "frm_background")))
        (should (equal (mapcar (lambda (request) (plist-get request :id)) (opencode-awaited-requests))
                       '("frm_child")))
        (opencode-test-type "go on")
        (opencode-test-choosing '(?a)
          (opencode-send-input)
          (should (equal (car opencode-test-asked)
                         (format-message "Its subagent `Delete junk' waits for your answer to a question; this session reads the prompt only once the question is answered or dismissed.")))
          (should (equal opencode-test-answered `((respond-session ,child))))
          (should-not (opencode-test-sends))
          (should (equal (opencode-test-typed) "go on")))
        ;; Its own request comes first, and both are told.
        (puthash parent (list :id parent :running t
                              :requests '((:kind permission :id "per_parent" :time 4.0)))
                 opencode-state--sessions)
        (should (equal (mapcar (lambda (request) (plist-get request :id)) (opencode-awaited-requests))
                       '("per_parent" "frm_child")))
        (should (equal (opencode--describe-awaited (opencode-awaited-requests))
                       "This session and its subagents wait for your answer to 2 requests; this session reads the prompt only once they are answered or dismissed."))
        (should (equal (opencode--describe-awaited (list (car (opencode-awaited-requests))))
                       "This session waits for your answer to a permission request; it reads the prompt only once the request is answered or dismissed."))
        ;; A registry that no longer follows the service is not trusted.
        (let ((opencode-state--ready nil))
          (should-not (opencode-awaited-requests))
          (should-not (opencode-tree-requests)))
        ;; Sending dismisses those it waits on through the service, each to its session.
        (setq opencode-test-requests nil)
        (opencode-test-choosing '(?s)
          (opencode-send-input))
        (should (equal (opencode-test-requests-to 'post (format "/api/session/%s/permission/per_parent/reply" parent))
                       `(((decision . "reject") (message . ,opencode-dismiss-to-send-message)))))
        (let ((dismissal (seq-find (lambda (request) (eq (plist-get request :method) 'delete))
                                   opencode-test-requests)))
          (should (equal (plist-get dismissal :path) (format "/api/session/%s/form/frm_child" child)))
          (should (equal (alist-get 'message (plist-get dismissal :query)) opencode-dismiss-to-send-message)))
        (should-not (seq-find (lambda (request) (string-search "background" (plist-get request :path)))
                              opencode-test-requests))
        (pcase-let ((`((prompt . ,body)) (opencode-test-sends)))
          (should (equal (alist-get 'text body) "go on")))))))

;;;; Answering a subagent's request from its parent

(ert-deftest opencode-test-background-subagent-in-place ()
  "Answered in place, a parent answers the request of a subagent it runs in the background."
  (opencode-test-with-server
    (let* ((parent (opencode-test-scenario "subagent"))
           (child (opencode-test-scenario "subagent-child"))
           (buffer (opencode-test-open-subagent-asking t))
           (child-buffer (gethash child opencode-session-buffers))
           (permission (car (buffer-local-value 'opencode-pending-permissions child-buffer))))
      (with-current-buffer buffer (should-not (opencode-pending-request-p)))
      (opencode-test-in-place parent
        (opencode-respond-session parent nil t)
        (should (eq (plist-get opencode--permission-transient-state :buffer) child-buffer))
        (opencode-test-keys "o"))
      (should (opencode-test-requests-to
               'post (format "/api/session/%s/permission/%s/reply" child (plist-get permission :id))))
      (with-current-buffer child-buffer (should-not opencode-pending-permissions)))))

(ert-deftest opencode-test-nested-subagent-in-place ()
  "Answered in place, a session answers the request of a subagent of its subagent, none of them shown."
  (opencode-test-with-server
    (let* ((top (opencode-test-scenario "text"))
           (child (opencode-test-scenario "subagent-child"))
           (buffer (opencode-test-open-empty top)))
      (opencode-test-dispatch-until (opencode-test-subagent-events) "permission.asked")
      (let* ((child-buffer (gethash child opencode-session-buffers))
             (permission (car (buffer-local-value 'opencode-pending-permissions child-buffer)))
             (opencode-state--ready t))
        ;; The child asking runs under a subagent of TOP, which has no buffer.
        (puthash top (list :id top :running t) opencode-state--sessions)
        (puthash "ses_test_middle" (list :id "ses_test_middle" :parent-id top :running t) opencode-state--sessions)
        (puthash child (list :id child :parent-id "ses_test_middle" :running t
                             :requests (list (list :kind 'permission :id (plist-get permission :id) :time 1.0)))
                 opencode-state--sessions)
        (with-current-buffer buffer
          (should-not (opencode-pending-request-p))
          (should (equal (opencode--waiting-subagent) child)))
        (opencode-test-in-place top
          (opencode-respond-session top nil t)
          (should (eq (plist-get opencode--permission-transient-state :buffer) child-buffer))
          (opencode-test-keys "o"))
        (should (opencode-test-requests-to
                 'post (format "/api/session/%s/permission/%s/reply" child (plist-get permission :id))))))))

(ert-deftest opencode-test-own-request-before-subagent-in-place ()
  "Answered in place, a session's own request comes before an older one of its subagent."
  (opencode-test-with-server
    (let* ((id (opencode-test-scenario "permission"))
           (child (opencode-test-scenario "subagent-child"))
           (buffer (opencode-test-open-empty id)))
      (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")
      (opencode-test-dispatch-until (opencode-test-events child) "permission.asked")
      (let ((child-buffer (gethash child opencode-session-buffers))
            (opencode-state--ready t))
        (puthash id (list :id id :running t) opencode-state--sessions)
        (puthash child (list :id child :parent-id id :running t
                             :requests '((:kind permission :id "per_older" :time 1.0)))
                 opencode-state--sessions)
        (with-current-buffer buffer
          (should (equal (opencode--waiting-subagent) child))
          (should (equal (plist-get (car (opencode-tree-requests)) :session) id)))
        (opencode-test-in-place id
          (opencode-respond-session id nil t)
          (should (eq (plist-get opencode--permission-transient-state :buffer) buffer))
          (should-not (eq (plist-get opencode--permission-transient-state :buffer) child-buffer))
          (opencode-test-keys "C-g"))))))

(ert-deftest opencode-test-nothing-pending-in-place ()
  "Answered in place, a session whose tree awaits nothing says so."
  (opencode-test-with-server
    (let* ((parent (opencode-test-scenario "subagent"))
           (buffer (opencode-test-open-empty parent)))
      (opencode-test-dispatch-until (opencode-test-events parent) "session.tool.progress")
      (with-current-buffer buffer
        (should-not (opencode-tree-requests))
        (should-not (opencode--waiting-subagent)))
      (opencode-test-in-place parent
        (should (member "No pending OpenCode request"
                        (opencode-test-messages-shown
                          (opencode-respond-session parent nil t))))
        (should-not (bound-and-true-p transient--prefix))))))

;;;; Key hints

(defun opencode-test-drover-keys (command)
  "Return keys a package binding COMMAND in its own maps would report, or nil."
  (alist-get command '((opencode-respond . "C-' A") (opencode-revert-clear . "C-' R")
                       (opencode-interrupt . "C-' k"))))

(ert-deftest opencode-test-command-keys ()
  "Hints name the keys the function reports, else those of the keymaps, else M-x."
  (with-temp-buffer
    (let ((opencode-command-keys-function nil))
      (should (equal (opencode-command-keys 'opencode-respond) "M-x opencode-respond"))
      (should (equal (opencode-command-keys 'opencode-desktop-retry 'opencode-desktop-pending-mode-map) "g")))
    (let* ((asked nil)
           (opencode-command-keys-function
            (lambda (command) (push (cons command (current-buffer)) asked) (opencode-test-drover-keys command))))
      (let ((keys (opencode-command-keys 'opencode-respond)))
        (should (equal keys "C-' A"))
        (should (eq (get-text-property 0 'face keys) 'help-key-binding)))
      (should (equal asked `((opencode-respond . ,(current-buffer)))))
      ;; A command it knows no keys for falls back on the keymaps.
      (should (equal (opencode-command-keys 'opencode-desktop-retry 'opencode-desktop-pending-mode-map) "g"))
      (should (equal (opencode-command-keys 'opencode-select-model) "M-x opencode-select-model")))
    (let ((opencode-command-keys-function (lambda (_) "")))
      (should (equal (opencode-command-keys 'opencode-respond) "M-x opencode-respond")))
    (let ((opencode-command-keys-function (lambda (_) (propertize "C-' A" 'face 'bold))))
      (should (eq (get-text-property 0 'face (opencode-command-keys 'opencode-respond)) 'bold)))))

(ert-deftest opencode-test-question-hints-name-keys ()
  "Question hints name the keys of `opencode-command-keys-function'."
  (opencode-test-with-server
    (let* ((opencode-command-keys-function #'opencode-test-drover-keys)
           (id (opencode-test-scenario "question"))
           (buffer (opencode-test-open-empty id))
           (messages (cl-letf (((symbol-function 'opencode-buffer-active-p) (lambda (_) t)))
                       (opencode-test-messages-shown
                         (opencode-test-dispatch-until (opencode-test-events id) "form.created")))))
      (should (member "OpenCode question pending; C-' A answers it" messages))
      (with-current-buffer buffer
        (let* ((entry (car opencode-pending-forms))
               (overlay (opencode--form-block entry)))
          (should (equal (overlay-get overlay 'help-echo) "Question pending.  C-' A answers it."))
          (opencode-test-with-transients buffer
            (opencode-respond)
            (should (member "OpenCode question deferred; C-' A resumes it"
                            (opencode-test-messages-shown (opencode-test-keys "q")))))
          (let ((opencode-test-routes (cons (list 'post "/reply\\'" (lambda (_) '(:error 500 "busy")))
                                            opencode-test-routes)))
            (should (seq-some (lambda (message) (string-suffix-p "; C-' A retries" message))
                              (opencode-test-messages-shown (opencode-form-send entry))))))))))

(ert-deftest opencode-test-permission-hints-name-keys ()
  "Permission hints name the keys of `opencode-command-keys-function'."
  (opencode-test-with-server
    (let* ((opencode-command-keys-function #'opencode-test-drover-keys)
           (id (opencode-test-scenario "permission"))
           (buffer (opencode-test-open-empty id))
           (messages (cl-letf (((symbol-function 'opencode-buffer-active-p) (lambda (_) t)))
                       (opencode-test-messages-shown
                         (opencode-test-dispatch-until (opencode-test-events id) "permission.asked")))))
      (should (member "OpenCode permission pending; C-' A answers it" messages))
      (with-current-buffer buffer
        (let ((permission (car opencode-pending-permissions)))
          (should (equal (overlay-get (opencode--permission-block permission) 'help-echo)
                         "Permission pending: Run rm junk.txt, rule \"rm *\": rm junk.txt.  C-' A responds."))
          (should (equal (opencode-test-messages-shown
                           (let ((opencode--active-permission (list :buffer buffer :id (plist-get permission :id))))
                             (opencode--permission-on-exit)))
                         '("OpenCode permission deferred; C-' A resumes it")))
          (let ((opencode-test-routes (cons (list 'post "/reply\\'" (lambda (_) '(:error 500 "busy")))
                                            opencode-test-routes)))
            (should (seq-some (lambda (message) (string-suffix-p "; C-' A retries" message))
                              (opencode-test-messages-shown
                                (opencode-permission-reply permission 'once))))))))))

(ert-deftest opencode-test-session-hints-name-keys ()
  "The staged revert notice and Comint refusals name the keys of `opencode-command-keys-function'."
  (opencode-test-with-server
    (let ((opencode-command-keys-function #'opencode-test-drover-keys)
          (id (opencode-test-scenario "text")))
      (with-current-buffer (opencode-test-open-empty id)
        (opencode-test-dispatch `(((type . "session.revert.staged")
                                   (data (sessionID . ,id) (revert (messageID . "msg_cut"))))))
        (should (string-search "A revert is staged: the next prompt drops everything after it, C-' R cancels it"
                               (buffer-string)))
        (should (equal (opencode--comint-refusal 'comint-quit-subjob)
                       "An OpenCode session takes no quit signal: C-' k stops the turn"))
        ;; What the function does not know comes from the keymaps.
        (should (equal (substring-no-properties (opencode--comint-refusal 'comint-clear-buffer))
                       (format "The transcript is the server's and cannot be cleared: %s renders it again"
                               (substitute-command-keys "\\[revert-buffer]"))))))))

(provide 'opencode-requests-test)
;;; opencode-requests-test.el ends here
