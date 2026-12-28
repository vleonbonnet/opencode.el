;;; opencode-unused.el --- Close the buffers of sessions no longer used  -*- lexical-binding: t; -*-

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

;; A session buffer holds its whole transcript with its text properties,
;; which every garbage collection goes through, and nothing closed one
;; but the user or archiving its session: buffers opened in the
;; background, as for a question, and those the desktop restores piled
;; up.  A timer closes the buffer of a session in which nothing happened
;; and at which nobody looked for `opencode-close-unused-after' days.
;; The session stays in the service, and opens again as any other.

;;; Code:

(require 'opencode-common)
(require 'opencode-state)
(require 'opencode-render)

(defvar opencode--holding)

(defcustom opencode-close-unused-after 30
  "Days after which the buffer of a session no longer used closes, or nil for never.
A session is used when something happens in it, such as a turn, or when
its buffer shows in a window.  Its buffer stays open while its turn runs
or waits for the user, and while it holds text typed and not sent.  The
session itself stays in the service: opening it again reads it back."
  :type '(choice (const :tag "Never" nil) (number :tag "Days"))
  :group 'opencode)

(defconst opencode--unused-interval 3600
  "Seconds between two searches of buffers no longer used.")

(defvar opencode--unused-timer nil
  "The timer of the next search or closing of buffers no longer used, or nil.")

(defun opencode--last-used ()
  "Return when this buffer's session was last used, a float time, or nil.
Nil means in use, or not known: the registry does not follow its service
now, or the buffer has yet to catch up with it."
  (opencode-with-service opencode--buffer-service
    (when-let* (((not (get-buffer-window (current-buffer) t)))
                ((not opencode--holding))
                ((opencode-state-loaded-p))
                (entry (opencode-state-get opencode-session-id))
                ((not (memq (opencode-state-status entry) '(waiting working retrying)))))
      (max (or (plist-get entry :updated) 0)
           (or (opencode-state-activity entry) 0)
           (if buffer-display-time (float-time buffer-display-time) 0)))))

(defun opencode--unsent-p ()
  "Return non-nil when this session buffer holds text typed that its service lacks."
  (or opencode--editable-pending
      (and (get-buffer-process (current-buffer))
           (without-restriction
             (not (string-blank-p (buffer-substring-no-properties (opencode-pmark) (point-max))))))))

(defun opencode--unused-days (buffer)
  "Return for how many days BUFFER's session was not used, when it is to close.
Nil when BUFFER is to stay open, or is no session buffer."
  (when (and opencode-close-unused-after (buffer-live-p buffer))
    (with-current-buffer buffer
      (when-let* (((derived-mode-p 'opencode-session-mode))
                  (last (opencode--last-used))
                  (days (/ (- (float-time) last) 86400))
                  ((>= days opencode-close-unused-after))
                  ((not (opencode--unsent-p))))
        days))))

(defun opencode--close-unused (buffer)
  "Close BUFFER, without asking, when its session is still not used."
  (with-demoted-errors "OpenCode: a buffer no longer used did not close: %S"
    (when-let* ((days (opencode--unused-days buffer)))
      (let ((name (buffer-name buffer)))
        (with-current-buffer buffer
          (let ((kill-buffer-query-functions nil))
            (kill-buffer buffer)))
        (let ((inhibit-message t))
          (message "OpenCode: closed %s, not used for %d days" name days))))))

(defun opencode--close-unused-buffers (&optional buffers)
  "Close the first of BUFFERS and leave the others to timers, a second apart.
Without BUFFERS, search those no longer used.  Once none is left, the
next search comes after `opencode--unused-interval'.  Closing many at
once would hold Emacs, and the user may open one meanwhile."
  (setq opencode--unused-timer nil)
  (let ((buffers (or buffers (seq-filter #'opencode--unused-days (buffer-list)))))
    (when buffers
      (opencode--close-unused (car buffers)))
    (setq opencode--unused-timer
          (if (cdr buffers)
              (run-at-time 1 nil #'opencode--close-unused-buffers (cdr buffers))
            (run-at-time opencode--unused-interval nil #'opencode--close-unused-buffers)))))

(defun opencode--watch-unused ()
  "Have the buffers no longer used searched for, from now on."
  (unless opencode--unused-timer
    (setq opencode--unused-timer
          (run-at-time opencode--unused-interval nil #'opencode--close-unused-buffers))))

(add-hook 'opencode-session-mode-hook #'opencode--watch-unused)

;; Session buffers open already, this file being loaded over a running
;; Emacs, need the timer as well.
(when (seq-some (lambda (buffer) (eq (buffer-local-value 'major-mode buffer) 'opencode-session-mode))
                (buffer-list))
  (opencode--watch-unused))

(provide 'opencode-unused)
;;; opencode-unused.el ends here
