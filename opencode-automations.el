;;; opencode-automations.el --- The automations the service runs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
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

;; The service runs automations: a prompt, a Code Mode program or a
;; shell command, at a time, every interval, on a cron or as an MCP
;; server sends an event.  Agents create them with their tools, and the
;; service keeps and runs them whatever client is connected.  This file
;; is the service's calls for them, for whatever shows them: listing
;; them, reading one, creating, pausing, resuming, running and deleting
;; one, and replacing one, which stands for the update the service has
;; no call for.  It shows nothing itself.
;;
;; The routes are experimental, under `/api/experimental/automation',
;; and belong to no location.  The service tells no event as an
;; automation changes or runs: whoever shows them lists them again.
;;
;; An automation is told as the service's JSON read exactly (see
;; `opencode-request-parse-exact'): an alist of `id', `name',
;; `sessionID', the session that created it, `directory', `trigger',
;; `tz', `action', `status', `nextDueAt', `expires', `runCount',
;; `lastRunAt', `lastOutcome', `lastOutput', `state' and `time', its
;; times in epoch milliseconds, its arrays vectors.  Read so, what a
;; program is given (`args' of its action) and what it kept (`state'),
;; any JSON, go back to the service as they came.

;;; Code:

(require 'opencode-common)
(require 'opencode-http)

(defconst opencode-automations--path "/api/experimental/automation"
  "The route of the service's automations.")

(defun opencode-automations--request (method path then else &rest arguments)
  "Send METHOD on PATH under the automations' route with ARGUMENTS.
THEN gets the `data' of the answer, read exactly, ELSE the
`opencode-error' of a failure, either in whatever buffer is current.
ARGUMENTS are keywords of `opencode-request'."
  (apply #'opencode-request method (concat opencode-automations--path path)
         :directory nil :buffer nil :as #'opencode-request-parse-exact
         :then (lambda (response) (funcall then (alist-get 'data response)))
         :else else
         arguments))

(defun opencode-automations (then &optional else session directory)
  "List the automations of the current service, oldest first.
THEN is called with them, a list; ELSE with the `opencode-error' of a
failure, which is otherwise reported.  SESSION keeps those the session
of that ID created, DIRECTORY those of the project owning that
directory.  The service leaves out the automations of a directory whose
configuration turns automations off."
  (opencode-automations--request
   'get "" (lambda (data) (funcall then (append data nil))) else
   ;; No query at all rather than an empty one.
   :query (delq nil (list (and session (cons 'sessionID session))
                          (and directory (cons 'directory (opencode-directory-name directory)))))))

(defun opencode-automation (id then &optional else)
  "Read the automation ID of the current service.
THEN is called with it, ELSE with the `opencode-error' of a failure,
which is otherwise reported."
  (opencode-automations--request 'get (concat "/" id) then else))

(defun opencode-automation-create (body then &optional else)
  "Create the automation BODY describes on the current service.
BODY is an alist of `name', `trigger', `action', and optionally
`sessionID', the session creating it, `directory', where it runs
without one, and `expires', a time as the service reads one.  THEN is
called with the automation created, ELSE with the `opencode-error' of
a refusal, which is otherwise reported.

The service settles the permissions an action needs with nobody to ask:
a program or a command needing an approval is refused.  It creates no
automation waiting for an MCP server's event this way, which only an
agent's tool call does."
  (opencode-automations--request 'post "" then else :body body))

(defun opencode-automation-delete (id then &optional else)
  "Delete the automation ID of the current service for good.
THEN is called with no argument once it is gone, ELSE with the
`opencode-error' of a failure, which is otherwise reported."
  (opencode-automations--request 'delete (concat "/" id) (lambda (_) (funcall then)) else))

(defun opencode-automation-pause (id then &optional else)
  "Pause the automation ID of the current service: it runs no more until resumed.
THEN is called with the automation as it is then, ELSE with the
`opencode-error' of a failure, which is otherwise reported."
  (opencode-automations--request 'post (concat "/" id "/pause") then else))

(defun opencode-automation-resume (id then &optional else)
  "Resume the automation ID of the current service, paused.
One whose time passed meanwhile runs once; one repeating runs again
from its next time.  THEN is called with the automation as it is then,
ELSE with the `opencode-error' of a failure, which is otherwise
reported."
  (opencode-automations--request 'post (concat "/" id "/resume") then else))

(defun opencode-automation-run (id then &optional else)
  "Run the automation ID of the current service once now.
Its times stay as they were.  The service refuses one paused or done,
and one waiting for an event.  THEN is called with the automation as
it is then, which may not tell the run's outcome yet, as a command
goes on; ELSE with the `opencode-error' of a failure, which is
otherwise reported."
  (opencode-automations--request 'post (concat "/" id "/run") then else))

(defun opencode-automation-time (milliseconds)
  "Return MILLISECONDS, a time of an automation, as the service reads one.
An instant in UTC, as `expires' of `opencode-automation-create' takes."
  (format-time-string "%FT%T.%3NZ" (seconds-to-time (/ milliseconds 1000.0)) t))

(defun opencode-automation-body (automation)
  "Return the body creating an automation as AUTOMATION is.
AUTOMATION is as the service tells it; the body is what
`opencode-automation-create' takes: its session, directory, name,
trigger and action as they are, and its expiry as a time.  What the
service counts and keeps of its runs, and whether it is paused, a body
does not tell."
  (let ((session (alist-get 'sessionID automation))
        (expires (alist-get 'expires automation)))
    `(,@(and (stringp session) `((sessionID . ,session)))
      (directory . ,(alist-get 'directory automation))
      (name . ,(alist-get 'name automation))
      (trigger . ,(alist-get 'trigger automation))
      (action . ,(alist-get 'action automation))
      ,@(and (numberp expires) `((expires . ,(opencode-automation-time expires)))))))

(defun opencode-automation-replace (id edit then &optional else)
  "Replace the automation ID of the current service with one EDIT changed.
The service updates no automation: the automation is read, EDIT is
called with the body that would create it again (see
`opencode-automation-body') and returns the body to create, the new
automation is created, paused when ID was, and ID is deleted.  The new
one starts over: its runs are counted from none, and a program finds
nothing of what the old one kept.  EDIT may signal an error, which
fails the replacement as a refusal does.

THEN is called with the new automation and a NOTE, nil, or a line
telling what did not follow its creation: it could not be paused, or
ID could not be deleted and stays beside it.  ELSE is called with the
`opencode-error' of a failure before that, ID then being as it was; a
failure is otherwise reported."
  (let ((else (or else (lambda (error) (opencode-report-error (opencode-error-describe error))))))
    (opencode-automation
     id
     (lambda (old)
       (let ((body (condition-case err
                       (funcall edit (opencode-automation-body old))
                     (error
                      (funcall else (opencode-error--make
                                     :method 'post :path opencode-automations--path
                                     :message (error-message-string err)))
                      nil))))
         (when body
           (opencode-automation-create
            body
            (lambda (new)
              (let ((notes nil))
                (cl-labels
                    ((finish ()
                       (funcall then new (and notes (string-join (nreverse notes) "; "))))
                     (delete ()
                       (opencode-automation-delete
                        id #'finish
                        (lambda (error)
                          ;; Gone meanwhile: replaced all the same.
                          (unless (eql (opencode-error-status error) 404)
                            (push (format "the automation it replaces stays: %s"
                                          (opencode-error-describe error))
                                  notes))
                          (finish)))))
                  (if (equal (alist-get 'status old) "paused")
                      (opencode-automation-pause
                       (alist-get 'id new)
                       (lambda (paused) (setq new paused) (delete))
                       (lambda (error)
                         (push (format "it runs, where the one it replaces was paused: %s"
                                       (opencode-error-describe error))
                               notes)
                         (delete)))
                    (delete)))))
            else))))
     else)))

(provide 'opencode-automations)
;;; opencode-automations.el ends here
