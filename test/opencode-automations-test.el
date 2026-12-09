;;; opencode-automations-test.el --- Tests of the automations' calls  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; The calls of opencode-automations.el talk to the fake service of
;; opencode-test-server.el, over sockets as to the real one, so that
;; what they send is what `make contract' checks and what they read is
;; what the service's JSON decodes to.  The fake service keeps
;; automations as the real one answers them: it creates, pauses,
;; resumes, runs and deletes them, and refuses as it does.

;;; Code:

(require 'opencode-test-server)
(require 'opencode-automations)

(defvar opencode-test-automations nil
  "The automations of the fake service, oldest first, as alists.")

(defvar opencode-test-automation-serial 0
  "The number of the last automation the fake service created.")

(defvar opencode-test-automation-refusals nil
  "Refusals of the fake service, an alist of (METHOD PATH) and (STATUS . BODY).")

(defconst opencode-test-automation-path "/api/experimental/automation"
  "The route of the automations.")

(defun opencode-test-automation (id &rest fields)
  "Return an automation ID as the service tells one, with FIELDS, an alist's pairs."
  (append fields
          `((id . ,id) (name . ,(concat "Automation " id)) (projectID . "prj_1")
            (sessionID . "ses_owner") (directory . "/tmp/project")
            (trigger (type . "every") (every . "15 minutes")) (tz . "Europe/Paris")
            (action (type . "code") (code . "return { state: 1 }")
                    (args (list . [1 "two" :null :false]) (empty) (none . [])))
            (status . "active") (nextDueAt . 1800000000000) (runCount . 3)
            (time (created . 1700000000000) (updated . 1700000000001)))))

(defun opencode-test-automation--find (id)
  "Return the automation ID of the fake service, or nil."
  (seq-find (lambda (automation) (equal (alist-get 'id automation) id)) opencode-test-automations))

(defun opencode-test-automation--put (automation)
  "Keep AUTOMATION in the fake service, in place of the one of its ID."
  (let ((id (alist-get 'id automation)))
    (setq opencode-test-automations
          (if (opencode-test-automation--find id)
              (mapcar (lambda (other) (if (equal (alist-get 'id other) id) automation other))
                      opencode-test-automations)
            (append opencode-test-automations (list automation))))
    automation))

(defun opencode-test-automation--with (automation &rest pairs)
  "Return AUTOMATION with PAIRS, keys and values, set in it."
  (let ((copy (copy-alist automation)))
    (cl-loop for (key value) on pairs by #'cddr
             do (setf (alist-get key copy) value))
    copy))

(defun opencode-test-automation--answer (request)
  "Answer REQUEST, on a route of the automations, as the service does."
  (let* ((method (plist-get request :method))
         (path (car (split-string (plist-get request :path) "?")))
         (rest (string-remove-prefix opencode-test-automation-path path))
         (parts (split-string rest "/" t))
         (id (car parts))
         (verb (cadr parts))
         (found (and id (opencode-test-automation--find id)))
         (refusal (alist-get (list method path) opencode-test-automation-refusals nil nil #'equal)))
    (cond
     (refusal)
     ((and (not id) (equal method "GET"))
      (let ((session (alist-get 'sessionID (opencode-test-query request))))
        (cons 200 `((data . ,(vconcat (seq-filter (lambda (automation)
                                                    (or (not session)
                                                        (equal (alist-get 'sessionID automation) session)))
                                                  opencode-test-automations)))))))
     ((and (not id) (equal method "POST"))
      (let* ((body (json-parse-string (plist-get request :body) :object-type 'alist
                                      :null-object :null :false-object :false))
             (trigger (alist-get 'trigger body)))
        (if (and (equal (alist-get 'type trigger) "at") (string-prefix-p "2020" (alist-get 'at trigger)))
            (cons 400 `((_tag . "InvalidRequestError") (kind . "automation")
                        (message . ,(concat "Time is in the past: " (alist-get 'at trigger)))))
          (let ((new (opencode-test-automation--put
                      `((id . ,(format "aut_new%d" (cl-incf opencode-test-automation-serial)))
                        (name . ,(alist-get 'name body)) (projectID . "prj_1")
                        ,@(and (alist-get 'sessionID body) `((sessionID . ,(alist-get 'sessionID body))))
                        (directory . ,(alist-get 'directory body))
                        (trigger . ,trigger) (tz . "Europe/Paris")
                        (action . ,(alist-get 'action body))
                        ,@(and (alist-get 'expires body) '((expires . 1900000000000)))
                        (status . "active") (nextDueAt . 1800000000000) (runCount . 0)
                        (time (created . 1750000000000) (updated . 1750000000000))))))
            (cons 200 `((data . ,new)))))))
     ((not found)
      (cons 404 `((_tag . "AutomationNotFoundError") (automationID . ,id)
                  (message . ,(concat "Automation not found: " id)))))
     ((and (not verb) (equal method "GET")) (cons 200 `((data . ,found))))
     ((and (not verb) (equal method "DELETE"))
      (setq opencode-test-automations (delq found opencode-test-automations))
      (cons 204 ""))
     ((and (equal verb "pause") (equal method "POST"))
      (cons 200 `((data . ,(opencode-test-automation--put
                            (opencode-test-automation--with found 'status "paused"))))))
     ((and (equal verb "resume") (equal method "POST"))
      (cons 200 `((data . ,(opencode-test-automation--put
                            (opencode-test-automation--with found 'status "active"))))))
     ((and (equal verb "run") (equal method "POST"))
      (if (equal (alist-get 'status found) "active")
          (cons 200 `((data . ,(opencode-test-automation--put
                                (opencode-test-automation--with
                                 found 'runCount (1+ (alist-get 'runCount found))
                                 'lastOutcome "fired" 'lastRunAt 1760000000000)))))
        (cons 400 '((_tag . "InvalidRequestError") (kind . "automation")
                    (message . "Resume the automation before running it")))))
     (t (cons 404 '((message . "Not found")))))))

(defmacro opencode-test-with-automations (automations &rest body)
  "Run BODY with a fake service keeping AUTOMATIONS, and creating four more at most."
  (declare (indent 1) (debug t))
  `(opencode-test-with-service
     (let ((opencode-test-automations ,automations)
           (opencode-test-automation-serial 0)
           (opencode-test-automation-refusals nil))
       (setf (opencode-test-service-routes opencode-test-service)
             (cons (cons opencode-test-automation-path #'opencode-test-automation--answer)
                   (mapcan (lambda (id)
                             (mapcar (lambda (suffix)
                                       (cons (concat opencode-test-automation-path "/" id suffix)
                                             #'opencode-test-automation--answer))
                                     '("" "/pause" "/resume" "/run")))
                           (append (mapcar (lambda (automation) (alist-get 'id automation))
                                           opencode-test-automations)
                                   '("aut_gone" "aut_new1" "aut_new2" "aut_new3" "aut_new4")))))
       ,@body)))

(defun opencode-test-automation-call (function &rest arguments)
  "Call FUNCTION, a call of the automations, with ARGUMENTS, and return how it settled.
As (then . VALUES), what its THEN got, or (else . ERROR)."
  (let (outcome)
    (apply function (append arguments
                            (list (lambda (&rest values) (setq outcome (cons 'then values)))
                                  (lambda (error) (setq outcome (cons 'else error))))))
    (opencode-test-wait-for (lambda () outcome))
    outcome))

(defun opencode-test-automation-bodies (path)
  "Return the bodies of the requests the fake service received on PATH, decoded, oldest first."
  (mapcar (lambda (request)
            (json-parse-string (plist-get request :body) :object-type 'alist
                               :null-object :null :false-object :false))
          (seq-filter (lambda (request) (equal (plist-get request :method) "POST"))
                      (opencode-test-requests-on path))))

(ert-deftest opencode-test-automations-list ()
  "Automations come as the service tells them, read exactly; a session narrows them."
  (opencode-test-with-automations (list (opencode-test-automation "aut_1")
                                        (opencode-test-automation "aut_2" '(sessionID . "ses_other")))
    (pcase-let ((`(then ,automations) (opencode-test-automation-call #'opencode-automations)))
      (should (equal (mapcar (lambda (automation) (alist-get 'id automation)) automations) '("aut_1" "aut_2")))
      (let ((args (alist-get 'args (alist-get 'action (car automations)))))
        ;; Arrays, null, false and an empty object, as `json-serialize' takes them back.
        (should (equal (alist-get 'list args) [1 "two" :null :false]))
        (should (equal (alist-get 'none args) []))
        (should (equal (json-serialize args) "{\"list\":[1,\"two\",null,false],\"empty\":{},\"none\":[]}"))))
    (pcase-let ((`(then ,automations)
                 (let (outcome)
                   (opencode-automations (lambda (automations) (setq outcome (list 'then automations)))
                                         #'ignore "ses_other")
                   (opencode-test-wait-for (lambda () outcome))
                   outcome)))
      (should (equal (mapcar (lambda (automation) (alist-get 'id automation)) automations) '("aut_2"))))
    ;; Asked without a query, then with the session alone.
    (should (equal (mapcar (lambda (request) (plist-get request :path))
                           (opencode-test-requests-on opencode-test-automation-path))
                   (list opencode-test-automation-path
                         (concat opencode-test-automation-path "?sessionID=ses_other"))))
    ;; No directory header: the routes belong to no location.
    (should-not (assoc "x-opencode-directory"
                       (plist-get (car (opencode-test-requests-on opencode-test-automation-path)) :headers)))))

(ert-deftest opencode-test-automations-act ()
  "One is read, paused, resumed, run and deleted; the service's refusals come as errors."
  (opencode-test-with-automations (list (opencode-test-automation "aut_1"))
    (pcase-let ((`(then ,automation) (opencode-test-automation-call #'opencode-automation "aut_1")))
      (should (equal (alist-get 'name automation) "Automation aut_1")))
    (pcase-let ((`(then ,automation) (opencode-test-automation-call #'opencode-automation-pause "aut_1")))
      (should (equal (alist-get 'status automation) "paused")))
    ;; Paused, it does not run.
    (pcase-let ((`(else . ,error) (opencode-test-automation-call #'opencode-automation-run "aut_1")))
      (should (eql (opencode-error-status error) 400))
      (should (equal (opencode-error-message error) "Resume the automation before running it")))
    (pcase-let ((`(then ,automation) (opencode-test-automation-call #'opencode-automation-resume "aut_1")))
      (should (equal (alist-get 'status automation) "active")))
    (pcase-let ((`(then ,automation) (opencode-test-automation-call #'opencode-automation-run "aut_1")))
      (should (= (alist-get 'runCount automation) 4))
      (should (equal (alist-get 'lastOutcome automation) "fired")))
    (should (equal (opencode-test-automation-call #'opencode-automation-delete "aut_1") '(then)))
    (should-not opencode-test-automations)
    (pcase-let ((`(else . ,error) (opencode-test-automation-call #'opencode-automation "aut_gone")))
      (should (eql (opencode-error-status error) 404))
      (should (equal (opencode-error-tag error) "AutomationNotFoundError")))))

(ert-deftest opencode-test-automations-create ()
  "A body creates an automation; one the service refuses comes as an error."
  (opencode-test-with-automations nil
    (pcase-let ((`(then ,automation)
                 (opencode-test-automation-call
                  #'opencode-automation-create
                  '((sessionID . "ses_owner") (name . "Check the build")
                    (trigger (type . "cron") (cron . "0 9 * * 1-5") (tz . "Europe/Paris"))
                    (action (type . "prompt") (prompt . "Check the build."))
                    (expires . "in 8 hours")))))
      (should (equal (alist-get 'id automation) "aut_new1"))
      (should (equal (alist-get 'cron (alist-get 'trigger automation)) "0 9 * * 1-5")))
    (pcase-let ((`(else . ,error)
                 (opencode-test-automation-call
                  #'opencode-automation-create
                  '((directory . "/tmp/project") (name . "Too late")
                    (trigger (type . "at") (at . "2020-01-01T09:00"))
                    (action (type . "prompt") (prompt . "Never.") (to (session . "ses_owner")))))))
      (should (eql (opencode-error-status error) 400))
      (should (string-search "Time is in the past" (opencode-error-message error))))
    (should (length= opencode-test-automations 1))))

(ert-deftest opencode-test-automations-body ()
  "The body of an automation creates it again: what it runs as it is, its expiry a time."
  (let ((body (opencode-automation-body
               (opencode-test-automation "aut_1" '(expires . 1796845166739) '(state . 4)
                                         '(lastOutput . "Prompted ses_owner")))))
    (should (equal (mapcar #'car body) '(sessionID directory name trigger action expires)))
    (should (equal (alist-get 'expires body) "2026-12-09T19:39:26.739Z"))
    (should (equal (alist-get 'args (alist-get 'action body))
                   '((list . [1 "two" :null :false]) (empty) (none . [])))))
  ;; Created by no session, and never expiring.
  (should (equal (mapcar #'car (opencode-automation-body
                                (seq-remove (lambda (pair) (eq (car pair) 'sessionID))
                                            (opencode-test-automation "aut_1"))))
                 '(directory name trigger action))))

(ert-deftest opencode-test-automations-replace ()
  "A replacement is created from the edited body, then the automation it replaces is deleted."
  (opencode-test-with-automations (list (opencode-test-automation "aut_1" '(expires . 1796845166739)))
    (pcase-let ((`(then ,new ,note)
                 (opencode-test-automation-call
                  #'opencode-automation-replace "aut_1"
                  (lambda (body)
                    (let ((action (copy-alist (alist-get 'action body))))
                      (setf (alist-get 'code action) "return { state: 2 }")
                      `((sessionID . ,(alist-get 'sessionID body))
                        (directory . ,(alist-get 'directory body))
                        (name . "Renamed")
                        (trigger (type . "every") (every . "1 hour"))
                        (action . ,action)))))))
      (should-not note)
      (should (equal (alist-get 'id new) "aut_new1"))
      (should (equal (alist-get 'status new) "active"))
      (should (equal (mapcar (lambda (automation) (alist-get 'id automation)) opencode-test-automations)
                     '("aut_new1")))
      ;; What the program is given goes back as it came.
      (let ((sent (car (opencode-test-automation-bodies opencode-test-automation-path))))
        (should (equal (alist-get 'name sent) "Renamed"))
        (should (equal (alist-get 'sessionID sent) "ses_owner"))
        (should (equal (alist-get 'every (alist-get 'trigger sent)) "1 hour"))
        (should (equal (alist-get 'code (alist-get 'action sent)) "return { state: 2 }"))
        (should (equal (json-serialize (alist-get 'args (alist-get 'action sent)))
                       "{\"list\":[1,\"two\",null,false],\"empty\":{},\"none\":[]}"))
        (should-not (assq 'expires sent))))))

(ert-deftest opencode-test-automations-replace-paused ()
  "The replacement of a paused automation is paused; what did not follow is noted."
  (opencode-test-with-automations (list (opencode-test-automation "aut_1" '(status . "paused")))
    (pcase-let ((`(then ,new ,note) (opencode-test-automation-call #'opencode-automation-replace "aut_1" #'identity)))
      (should-not note)
      (should (equal (alist-get 'status new) "paused"))
      (should (equal (mapcar (lambda (automation) (alist-get 'id automation)) opencode-test-automations)
                     '("aut_new1"))))
    ;; The old one could not be deleted: both stay, and the caller is told.
    (push (cons (list "DELETE" (concat opencode-test-automation-path "/aut_new1"))
                (cons 500 '((message . "database is locked"))))
          opencode-test-automation-refusals)
    (pcase-let ((`(then ,new ,note) (opencode-test-automation-call #'opencode-automation-replace "aut_new1" #'identity)))
      (should (equal (alist-get 'id new) "aut_new2"))
      (should (string-search "the automation it replaces stays" note))
      (should (string-search "database is locked" note))
      (should (length= opencode-test-automations 2)))))

(ert-deftest opencode-test-automations-replace-refused ()
  "A replacement the service refuses, or its edit fails, leaves the automation as it was."
  (opencode-test-with-automations (list (opencode-test-automation "aut_1"))
    (pcase-let ((`(else . ,error)
                 (opencode-test-automation-call
                  #'opencode-automation-replace "aut_1"
                  (lambda (body)
                    (cons '(trigger (type . "at") (at . "2020-01-01T09:00"))
                          (seq-remove (lambda (pair) (eq (car pair) 'trigger)) body))))))
      (should (string-search "Time is in the past" (opencode-error-message error))))
    (pcase-let ((`(else . ,error)
                 (opencode-test-automation-call #'opencode-automation-replace "aut_1"
                                                (lambda (_body) (error "No trigger given")))))
      (should (equal (opencode-error-message error) "No trigger given")))
    (pcase-let ((`(else . ,error) (opencode-test-automation-call #'opencode-automation-replace "aut_gone" #'identity)))
      (should (eql (opencode-error-status error) 404)))
    (should (equal (mapcar (lambda (automation) (alist-get 'id automation)) opencode-test-automations)
                   '("aut_1")))
    ;; Only the creation the service refused was asked.
    (should (length= (opencode-test-automation-bodies opencode-test-automation-path) 1))))

(provide 'opencode-automations-test)
;;; opencode-automations-test.el ends here
