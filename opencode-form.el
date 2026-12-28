;;; opencode-form.el --- Questions and other forms  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Arthur Heymans
;; Copyright (C) 2026  Valentin Leon

;; Author: Arthur Heymans <arthur@aheymans.xyz>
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

;; The server asks the user through forms.  The question tool's form has
;; one field per question, q0, q1 and so on, each a string or, for
;; questions allowing several answers, a multiselect, with the options'
;; labels as values and custom answers allowed.  Its block stays expanded
;; with every option, numbered as the question panel numbers them, while
;; pending, and collapses to the answers once the call completes.  A
;; question may carry a body, the Markdown context its answer needs,
;; which shows before it: above the question tool's block, as the
;; agent's text, and in the panel unless a window shows that text.
;; Every form, the question tool's as the others, such as MCP
;; elicitations, is answered in the question panel (see
;; opencode-question.el).
;;
;; Each queued form keeps its own progress, the question shown and the
;; state of each question, so that putting one away to answer another,
;; or to read the transcript, loses nothing.  A reply that fails returns
;; the form to the queue; a 404 means the server already resolved it.
;; Forms live only in the server's memory: after a reconnect the queue is
;; reconciled with the server's list, and a form the server lost is
;; reported in the transcript rather than dropped.

;;; Code:

(require 'opencode-blocks)
(require 'opencode-common)
(require 'opencode-events)
(require 'opencode-http)
(require 'opencode-question)
(require 'opencode-requests)
(require 'opencode-session)

(defvar-local opencode-pending-forms nil
  "Forms of this session awaiting an answer, oldest first.
Each is a plist (:id :form :questions :call-id :index :answers
:submitted): :questions are its fields as the question panel shows
them (see `opencode-question-from-field'), :answers the state of each,
\(MARKED-VECTOR . TEXT), and :index the question shown, or `submit'.")

(defvar-local opencode--resolved-forms nil
  "IDs of forms recently resolved, never to be queued again.")

(defvar opencode--active-form nil
  "Plist (:buffer :entry :in-place) of the form the question panel shows.
:in-place is non-nil when it is answered in place, see
`opencode-respond-session'.")

;;;; Forms

(defun opencode-form-question-p (form)
  "Return non-nil when FORM asks the question tool's questions."
  (equal (alist-get 'kind (alist-get 'metadata form)) "question"))

(defun opencode-form-fields (form)
  "Return the answerable fields of FORM."
  (alist-get 'fields form))

(defun opencode--form-entry (form)
  "Return a queue entry for FORM, its fields' defaults chosen."
  (let ((questions (mapcar #'opencode-question-from-field (opencode-form-fields form))))
    (list :id (alist-get 'id form) :form form :questions questions
          :call-id (alist-get 'id (alist-get 'tool (alist-get 'metadata form)))
          :index 0 :answers (vconcat (mapcar #'opencode-question-initial-state questions))
          :submitted nil)))

(defun opencode--form-find (key value)
  "Return this buffer's form entry whose KEY equals VALUE."
  (and value (seq-find (lambda (entry) (equal (plist-get entry key) value))
                       opencode-pending-forms)))

(defun opencode-open-forms ()
  "Return this buffer's forms awaiting an answer."
  (seq-remove (lambda (entry) (plist-get entry :submitted)) opencode-pending-forms))

(defun opencode--field-options (field)
  "Return the option labels of FIELD."
  (mapcar (lambda (option) (alist-get 'label option)) (alist-get 'options field)))

(defun opencode--entry-questions (entry)
  "Return the questions of form ENTRY, as the question panel shows them.
An entry queued before the panel, in a buffer open while opencode.el
was updated, gets them now; its saved selections read the same."
  (or (plist-get entry :questions)
      (let ((questions (mapcar #'opencode-question-from-field
                               (opencode-form-fields (plist-get entry :form)))))
        (plist-put entry :questions questions)
        questions)))

(defun opencode--entry-answer (entry)
  "Return ENTRY's saved selections as the answer object the server expects."
  (opencode-question-answer (opencode--entry-questions entry) (plist-get entry :answers)))

;;;; Question blocks

(defun opencode--form-block (entry)
  "Return the live block of the tool call that asked ENTRY."
  (when-let* ((id (plist-get entry :call-id)))
    (opencode-block id)))

(defun opencode--set-form-waiting (overlay waiting &optional title)
  "Mark tool block OVERLAY as WAITING for a form's answer.
A question block is expanded meanwhile, since it lists its questions;
another tool's block stays collapsed, its summary naming the form by
TITLE."
  (let* ((data (opencode-block-data overlay))
         (question (equal (plist-get data :tool) "question")))
    (unless (eq (and (eq (plist-get data :waiting-kind) 'question) t) (and waiting t))
      (opencode-block-update overlay :waiting (and waiting t)
                             :waiting-kind (and waiting 'question)
                             :waiting-description (and waiting (not question) title))
      (overlay-put overlay 'help-echo
                   (and waiting (format "Question pending.  %s answers it."
                                           (opencode-command-keys 'opencode-respond))))
      (when question
        (opencode-call-preserving-viewport
         (overlay-buffer overlay)
         (lambda ()
           (opencode--refresh-expanded overlay)
           (when waiting (opencode-expand-block overlay)))))
      (force-mode-line-update))))

(defun opencode--form-attach (overlay)
  "Mark newly inserted tool block OVERLAY when a form it asked is queued."
  (let ((data (opencode-block-data overlay)))
    (when (and (eq (plist-get data :type) 'tool)
               (not (member (plist-get data :status) '("completed" "error"))))
      (when-let* ((entry (opencode--form-find :call-id (plist-get data :key))))
        (unless (plist-get entry :submitted)
          (opencode--set-form-waiting overlay t (alist-get 'title (plist-get entry :form))))))))

(defun opencode--form-block-finished (overlay)
  "Release the form tool block OVERLAY asked, once the call ended.
A question block, expanded while it waited, collapses."
  (let ((data (opencode-block-data overlay)))
    (when (equal (plist-get data :tool) "question")
      (opencode--set-form-waiting overlay nil)
      (opencode-call-preserving-viewport (overlay-buffer overlay)
                                         (lambda () (opencode-collapse-block overlay))))
    (when-let* ((entry (opencode--form-find :call-id (plist-get data :key))))
      (opencode--form-resolved (plist-get entry :id)))))

(defun opencode--question-block-content (data)
  "Return the expansion of question tool block DATA, or nil for other blocks.
It holds its questions' bodies only when they are not written above it."
  (when (and (eq (plist-get data :type) 'tool) (equal (plist-get data :tool) "question"))
    (opencode-format-questions
     (alist-get 'questions (plist-get data :input))
     (cond
      ((eq (plist-get data :waiting-kind) 'question) nil)
      ((plist-get data :answers))
      ((plist-get data :error)
       (make-list (length (alist-get 'questions (plist-get data :input))) nil)))
     (not (plist-get data :body-shown)))))

(add-hook 'opencode-block-content-functions #'opencode--question-block-content)
(add-hook 'opencode-blocks-attach-functions #'opencode--form-attach)
(add-hook 'opencode-blocks-finished-functions #'opencode--form-block-finished)

;;;; Queue

(defun opencode-form-queue (form)
  "Queue FORM in this session buffer, unless known.  Return its entry."
  (let ((id (alist-get 'id form)))
    (unless (or (opencode--form-find :id id) (member id opencode--resolved-forms))
      (let ((entry (opencode--form-entry form)))
        (setq opencode-pending-forms (append opencode-pending-forms (list entry)))
        (if-let* ((overlay (opencode--form-block entry)))
            (opencode--set-form-waiting overlay t (alist-get 'title form))
          (opencode-output-notice
           (format "%s %s" (if (opencode-form-question-p form) "Question:" "Form:")
                   (or (alist-get 'title form) id))
           'opencode-attention))
        (force-mode-line-update)
        (opencode-request-state-changed)
        (if (opencode-buffer-active-p (current-buffer))
            (message "OpenCode question pending; %s answers it" (opencode-command-keys 'opencode-respond))
          (opencode-notify-session
           "OpenCode question"
           (or (alist-get 'description (car (opencode-form-fields form))) (alist-get 'title form) "")
           'question id)
          (opencode-alert-session))
        entry))))

(defun opencode--form-resolved (id)
  "Forget form ID of this buffer once answered or cancelled, by any client."
  (opencode-dismiss-notifications 'question id)
  (unless (member id opencode--resolved-forms)
    (push id opencode--resolved-forms)
    (when (nthcdr 50 opencode--resolved-forms)
      (setcdr (nthcdr 49 opencode--resolved-forms) nil)))
  (when-let* ((entry (opencode--form-find :id id)))
    (setq opencode-pending-forms (delq entry opencode-pending-forms))
    (when (eq entry (plist-get opencode--active-form :entry))
      (opencode--form-close-panel))
    (when-let* ((overlay (opencode--form-block entry)))
      (opencode--set-form-waiting overlay nil))
    (force-mode-line-update)
    (opencode-request-state-changed)))

(defun opencode-form-send (entry &optional cancel)
  "Reply to form ENTRY with its saved answers, or CANCEL it.
A CANCEL that is a string is what the agent is told of the dismissal;
otherwise, it is told the form was dismissed."
  (let ((id (plist-get entry :id))
        (buffer (current-buffer)))
    (opencode-dismiss-notifications 'question id)
    (plist-put entry :submitted t)
    (force-mode-line-update)
    (opencode-request-state-changed)
    (unless cancel
      (opencode-handed-back 'question))
    (cl-flet ((failed (error)
                (if (eql (opencode-error-status error) 404)
                    (progn (opencode--form-resolved id)
                           (message "The OpenCode question is no longer pending"))
                  (with-current-buffer buffer
                    (plist-put entry :submitted nil)
                    (force-mode-line-update)
                    (opencode-request-state-changed))
                  (message "OpenCode %s failed (%s); %s retries"
                           (if cancel "dismissal" "reply") (opencode-error-describe error)
                           (opencode-command-keys 'opencode-respond)))))
      (if cancel
          (opencode-request 'delete (format "/api/session/%s/form/%s" opencode-session-id id)
                            :query `((message . ,(if (stringp cancel) cancel "dismissed")))
                            :then (lambda (_) (opencode--form-resolved id)) :else #'failed)
        (opencode-request 'post (format "/api/session/%s/form/%s/reply" opencode-session-id id)
                          :body `((answer . ,(or (opencode--entry-answer entry) (opencode-empty-object))))
                          :then (lambda (_) (opencode--form-resolved id)) :else #'failed)))))

;;;; Answering

(defun opencode--form-let-go (entry)
  "Forget that the question panel shows form ENTRY."
  (when (eq entry (plist-get opencode--active-form :entry))
    (setq opencode--active-form nil)))

(defun opencode--form-close-panel ()
  "Close the question panel of the active form, settled elsewhere."
  (setq opencode--active-form nil)
  (when (opencode-question-close)
    (message "The OpenCode question was answered elsewhere")))

(defun opencode--form-heading (entry)
  "Return the heading of form ENTRY in the question panel, or nil.
Answered in place, it names the session asking; a form other than the
question tool's has its title too."
  (let* ((form (plist-get entry :form))
         (title (and (not (opencode-form-question-p form))
                     (stringp (alist-get 'title form))
                     (not (string-blank-p (alist-get 'title form)))
                     (string-trim (alist-get 'title form))))
         (lines (delq nil (list (and opencode--answering-in-place
                                     (string-trim-right (opencode--request-session-heading)))
                                (and title (propertize title 'face 'bold))))))
    (and lines (string-join lines "\n"))))

(defun opencode--form-body-shown-p (entry question)
  "Return non-nil when the user sees the body of QUESTION, of form ENTRY, in this buffer.
That is when a window of a visible frame shows this session buffer and
the question tool's call asking ENTRY wrote that body above its block,
as the agent's text (see `opencode-question-body-above').  The bodies
of other forms' fields are nowhere in the transcript."
  (when-let* ((body (plist-get question :body))
              ((get-buffer-window (current-buffer) 'visible))
              (overlay (opencode--form-block entry))
              (data (opencode-block-data overlay))
              ((plist-get data :body-shown)))
    (and (member body (seq-keep #'opencode-field-body (alist-get 'questions (plist-get data :input))))
         t)))

(defun opencode--form-show (entry)
  "Answer form ENTRY of this session buffer in the question panel.
Its answers go from this buffer, for its service, whichever buffer is
current then.  A question's body the transcript shows in a window is
left out of the panel (see `opencode--form-body-shown-p')."
  (let ((buffer (current-buffer))
        (service opencode--buffer-service))
    (cl-flet ((here (function)
                (lambda ()
                  (opencode-with-service service
                    (if (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (opencode--form-let-go entry)
                          (funcall function))
                      (message "The OpenCode session asking is no longer open"))))))
      (opencode-question-show
       :questions (opencode--entry-questions entry) :state entry
       :heading (opencode--form-heading entry)
       :body-shown (lambda (question)
                     (and (buffer-live-p buffer)
                          (with-current-buffer buffer
                            (opencode--form-body-shown-p entry question))))
       :submit (here (lambda () (opencode-form-send entry)))
       :dismiss (here (lambda () (opencode-form-send entry t)))
       :closed (here (lambda ()
                       (message "OpenCode question deferred; %s resumes it"
                                (opencode-command-keys 'opencode-respond))))))
    (setq opencode--active-form (list :buffer buffer :entry entry :in-place opencode--answering-in-place))))

(defun opencode-respond-form (&optional entry)
  "Answer form ENTRY, else the oldest open form of this session.
It shows in the question panel, where it was left if it was put away.
Answered in place (see `opencode-respond-session'), the panel names the
session first."
  (interactive)
  (let ((entry (or entry (car (opencode-open-forms)))))
    (unless entry
      (user-error "No pending OpenCode question"))
    (opencode--form-show entry)))

(defun opencode--form-at-point ()
  "Return the open form whose question block is at point."
  (when-let* ((overlay (opencode-block-at (point)))
              (data (opencode-block-data overlay))
              ((equal (plist-get data :tool) "question"))
              (entry (opencode--form-find :call-id (plist-get data :key))))
    (unless (plist-get entry :submitted) entry)))

(defun opencode-form-dismiss (session-id id message)
  "Dismiss form ID of session SESSION-ID, telling the agent MESSAGE.
The session's buffer, when it knows the form, dismisses it as when
dismissed there; otherwise the dismissal goes straight to the service,
from the current buffer.  A form already answered or dismissed is left
alone."
  (unless (opencode-with-session-buffer session-id
            (when-let* ((entry (opencode--form-find :id id)))
              (unless (plist-get entry :submitted)
                (opencode-form-send entry message))
              t))
    (opencode-request 'delete (format "/api/session/%s/form/%s" session-id id)
                      :query `((message . ,message))
                      :else (lambda (error)
                              (unless (memql (opencode-error-status error) '(404 409))
                                (message "OpenCode question dismissal failed (%s)"
                                         (opencode-error-describe error)))))))

(defun opencode--form-provider ()
  "Describe this buffer's pending forms for `opencode-respond'."
  (list :kind 'question
        :pending (opencode-open-forms)
        :at-point (when-let* ((entry (opencode--form-at-point)))
                    (lambda () (opencode-respond-form entry)))
        :respond #'opencode-respond-form
        :dismiss #'opencode-form-dismiss
        :sync (lambda (callback) (opencode-form-sync nil callback))))

(add-to-list 'opencode-request-providers #'opencode--form-provider t)

;;;; Events and synchronization

(defun opencode--form-created (event)
  "Queue the form of EVENT in its session's buffer, opening one in the background."
  (let* ((form (alist-get 'form (alist-get 'data event)))
         (session (alist-get 'sessionID form)))
    (unless (equal session "global")
      (if-let* ((buffer (gethash session (opencode-sv opencode-session-buffers)))
                ((buffer-live-p buffer)))
          (with-current-buffer buffer (opencode-form-queue form))
        (opencode-session-open-by-id session :no-display t
                                     :callback (lambda (_info) (opencode-form-queue form)))))))

(defun opencode--form-settled (event)
  "Forget the form EVENT says was answered or cancelled, by any client."
  (let ((data (alist-get 'data event)))
    (opencode-with-session-buffer (alist-get 'sessionID data)
      (opencode--form-resolved (alist-get 'id data)))))

(defun opencode-form-sync (&optional _info callback)
  "Reconcile this buffer's form queue with the server's pending forms.
Only forms queued before the request started are forgotten, so one asked
or answered meanwhile is not misfiled; a forgotten form whose block never
completed was lost by the server and is reported.  A session whose
directory is gone has none.  CALLBACK, when given, is called with no
argument in this buffer afterwards, even when the request failed."
  (if (not opencode-session-id)
      (when callback (funcall callback))
    (let ((known (opencode-open-forms)))
      (cl-flet ((reconcile (forms)
                  (let ((ids (mapcar (lambda (form) (alist-get 'id form)) forms)))
                    (dolist (entry known)
                      (when (and (memq entry opencode-pending-forms)
                                 (not (plist-get entry :submitted))
                                 (not (member (plist-get entry :id) ids)))
                        (let ((overlay (opencode--form-block entry)))
                          (opencode--form-resolved (plist-get entry :id))
                          (unless (and overlay (member (plist-get (opencode-block-data overlay) :status)
                                                       '("completed" "error")))
                            (opencode-output-notice
                             (format "The OpenCode service no longer has the question “%s”; answer it in a normal message."
                                     (or (alist-get 'title (plist-get entry :form)) (plist-get entry :id)))
                             'opencode-attention)))))
                    (mapc #'opencode-form-queue forms))))
        (opencode-request
         'get (format "/api/session/%s/form" opencode-session-id)
         :then (lambda (response)
                 (reconcile (opencode-request-data response))
                 (when callback (funcall callback)))
         :else (lambda (error)
                 (if (opencode-location-not-found-p error)
                     (reconcile nil)
                   (message "OpenCode question sync failed: %s" (opencode-error-describe error)))
                 (when callback (funcall callback))))))))

(opencode-events-register "form.created" #'opencode--form-created)
(opencode-events-register "form.replied" #'opencode--form-settled)
(opencode-events-register "form.cancelled" #'opencode--form-settled)
(add-hook 'opencode-session-resync-functions #'opencode-form-sync)
(add-hook 'opencode-session-replayed-hook #'opencode-form-sync)

(provide 'opencode-form)
;;; opencode-form.el ends here
