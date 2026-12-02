;;; drover-test-helpers.el --- Shared test helpers for drover  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; A trimmed copy of drover's test/drover-test-helpers.el, for the tests
;; of opencode-edits-test.el, which never load it: the macros the tests
;; of drover-usage-test.el call, which declare how they indent.

;;; Code:

(defmacro drover-test-with-backend (sessions &rest body)
  "Run BODY with the fake backend alone registered, serving SESSIONS."
  (declare (indent 1) (debug t))
  `(let ((drover--backends nil)
         (drover--started nil)
         (drover--running nil)
         (drover-test-sessions ,sessions)
         (drover-changed-hook nil))
     (drover-test-register)
     (unwind-protect
         (progn ,@body)
       (drover-stop))))

(defmacro drover-test-with-homes (&rest body)
  "Run BODY with the local state of every engine under a fresh directory.
The directory is bound to `home' in BODY, and deleted afterwards."
  (declare (indent 0) (debug t))
  `(let ((home (file-name-as-directory (make-temp-file "drover-homes" t))))
     (dlet ((drover-claude-code-home (expand-file-name "claude" home))
            (drover-state-directory (expand-file-name "state" home))
            (drover-codex-home (expand-file-name "codex" home)))
       (unwind-protect
           (cl-letf (((symbol-function 'w32-read-registry) #'ignore))
             ,@body)
         (delete-directory home t)))))

(provide 'drover-test-helpers)
;;; drover-test-helpers.el ends here
