;;; opencode-tables-test.el --- Tests of tables drawn by agent-shell's renderer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Org links and kept faces in drawn tables, at the first layout and
;; after a reflow, and what copying a drawn table gives.  They need the
;; package agent-shell.

;;; Code:

(require 'opencode-test-helpers)
(require 'opencode-tables)
(require 'agent-shell-markdown nil t)

(defconst opencode-test-link-text "Write down what every host needs before the next release of the service"
  "Description of the Org link of `opencode-test-table'.")

(defconst opencode-test-link (format "[[id:7825F88D-1EB9-40DA-B3E7-0F6C22CA0868][%s]]" opencode-test-link-text)
  "Org link of `opencode-test-table'.")

(defconst opencode-test-table
  (concat "| # | Item | Next |\n"
          "|---|---|---|\n"
          "| 1 | Done in " opencode-test-link ", see [T-1](https://example.org/T-1) | **Note** the release |\n"
          "| 2 | Plain | |\n")
  "A table as an agent writes it, whose Org link wraps in its cell.")

(defmacro opencode-test-with-width (width &rest body)
  "Run BODY with tables laid out for WIDTH columns, or skip without agent-shell."
  (declare (indent 1) (debug t))
  `(progn
     (unless (featurep 'agent-shell-markdown)
       (ert-skip "The package agent-shell is not installed"))
     (cl-letf (((symbol-function 'agent-shell-markdown--display-width) (lambda (&optional _) ,width)))
       ,@body)))

(defun opencode-test-draw-table (markdown width)
  "Insert MARKDOWN at point and draw its table, WIDTH columns wide."
  (let ((start (point)))
    (insert markdown)
    (opencode-test-with-width width (opencode-tables-render start (point)))))

(defun opencode-test-reflow-table (width)
  "Lay out again the table the buffer holds, WIDTH columns wide."
  (opencode-test-with-width width (agent-shell-markdown-rerender-table :position (point-min)))
  (opencode-tables--adopt (point-min) (point-max)))

(defun opencode-test-shown-widths ()
  "Return the width of each line of the buffer as shown, string displays applied."
  (let ((pos (point-min))
        parts)
    (while (< pos (point-max))
      (let ((display (get-text-property pos 'display))
            (next (next-single-property-change pos 'display nil (point-max))))
        (push (if (stringp display) display (buffer-substring-no-properties pos next)) parts)
        (setq pos next)))
    (mapcar #'string-width (split-string (apply #'concat (nreverse parts)) "\n" t))))

(defun opencode-test-link-pieces ()
  "Return (POSITION . TEXT) of each run of an Org link's description in the buffer."
  (let (pieces match)
    (save-excursion
      (goto-char (point-min))
      (while (setq match (text-property-search-forward 'org-link nil nil))
        (push (cons (prop-match-beginning match)
                    (buffer-substring-no-properties (prop-match-beginning match) (prop-match-end match)))
              pieces)))
    (nreverse pieces)))

(ert-deftest opencode-test-table-org-link ()
  "A table shows an Org link's description alone, a button on each line it wraps to.
Every line is then as wide as shown, and no border is part of a button,
at the first layout and at a reflow."
  (with-temp-buffer
    (opencode-test-draw-table opencode-test-table 60)
    (dolist (width '(60 45))
      (unless (= width 60) (opencode-test-reflow-table width))
      (should-not (string-search "[[" (buffer-string)))
      (should (length= (delete-dups (opencode-test-shown-widths)) 1))
      (let ((pieces (opencode-test-link-pieces)))
        (should (length> pieces 1))
        (should (equal (mapconcat #'cdr pieces " ") opencode-test-link-text))
        (dolist (piece pieces)
          (let (opened)
            (cl-letf (((symbol-function 'org-link-open-from-string) (lambda (target &rest _) (setq opened target))))
              (push-button (car piece)))
            (should (equal opened opencode-test-link)))))
      (save-excursion
        (goto-char (point-min))
        (while (search-forward "│" nil t)
          (should-not (button-at (match-beginning 0))))))))

(ert-deftest opencode-test-table-kept-faces ()
  "A face a package kept on text of a cell shows in the drawn table, and after a reflow."
  (with-temp-buffer
    (opencode-test-draw-table (concat "| # | Status |\n|---|---|\n| 1 | "
                                      (propertize "V" 'opencode-face 'success) " done |\n| 2 | "
                                      (propertize "W" 'opencode-face 'warning 'font-lock-face 'warning) " open |\n")
                              60)
    (cl-flet ((faces (text)
                (save-excursion
                  (let ((case-fold-search nil))
                    (goto-char (point-min))
                    (search-forward text)
                    (ensure-list (get-text-property (match-beginning 0) 'font-lock-face))))))
      (dolist (width '(60 30))
        (unless (= width 60) (opencode-test-reflow-table width))
        (should (memq 'success (faces "V")))
        (should (memq 'warning (faces "W")))
        (should-not (memq 'success (faces "done")))))))

(ert-deftest opencode-test-table-keeps-its-edges ()
  "Drawing a table leaves the text and the markers around it, and its missing last newline."
  (with-temp-buffer
    (insert "Before\n| a |\n|---|\n| b |")
    (let ((before (copy-marker 8)))
      (opencode-test-with-width 40 (opencode-tables-render 8 (point-max)))
      (should (= before 8))
      (should (string-prefix-p "Before\n" (buffer-string)))
      (should-not (string-suffix-p "\n" (buffer-string)))
      (should (string-search "│ b │" (buffer-string))))))

(ert-deftest opencode-test-table-copies-as-markdown ()
  "Copying a drawn table gives the Markdown rows it touches, or a cell's text with its links."
  (skip-unless (and (featurep 'agent-shell-markdown) (boundp 'agent-shell-markdown-table-window)))
  (let ((row (nth 2 (split-string opencode-test-table "\n"))))
    (with-temp-buffer
      (insert "Before\n")
      (opencode-test-draw-table opencode-test-table 60)
      (insert "After\n")
      (cl-flet* ((find (text) (save-excursion (goto-char (point-min)) (search-forward text) (match-beginning 0)))
                 (line (text) (save-excursion (goto-char (find text)) (cons (pos-bol) (pos-eol))))
                 (copy (from to) (filter-buffer-substring from to))
                 (copy-text (text) (copy (find text) (+ (find text) (length text)))))
        (should-not (equal (line "Write down") (line "service")))
        (should (equal (copy (car (line "Write down")) (cdr (line "Write down"))) row))
        (should (equal (copy (car (line "service")) (cdr (line "service"))) row))
        (should (equal (copy (car (line "Write down")) (cdr (line "Plain"))) (concat row "\n| 2 | Plain | |")))
        (should (equal (copy (point-min) (point-max)) (concat "Before\n" opencode-test-table "After\n")))
        (should (equal (copy-text "down what") "[[id:7825F88D-1EB9-40DA-B3E7-0F6C22CA0868][down what]]"))
        (should (equal (copy-text "T-1") "[T-1](https://example.org/T-1)"))
        (should (equal (copy-text "release") "release"))
        (should (equal (copy (point-min) (car (line "#"))) "Before\n"))
        ;; Deleting takes the text as drawn.
        (should (string-search "│" (filter-buffer-substring (car (line "Plain")) (cdr (line "Plain")) t)))))))

(ert-deftest opencode-test-table-rows-without-numbers-copy-as-drawn ()
  "Rows of a renderer that does not number them copy as drawn."
  (skip-unless (featurep 'agent-shell-markdown))
  (with-temp-buffer
    (opencode-test-draw-table opencode-test-table 60)
    (remove-text-properties (point-min) (point-max) '(agent-shell-markdown-table-row nil))
    (should (string-search "│" (filter-buffer-substring (point-min) (point-max))))))

(provide 'opencode-tables-test)
;;; opencode-tables-test.el ends here
