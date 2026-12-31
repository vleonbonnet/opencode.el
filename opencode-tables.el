;;; opencode-tables.el --- Tables drawn with agent-shell's renderer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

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

;; Draws the Markdown tables of session buffers with box borders, cell
;; markup converted and long cells wrapped, by the renderer of the
;; package agent-shell, which must be installed.  To use it, set
;; `opencode-render-table-function' to `opencode-tables-render' and
;; `opencode-rerender-tables-function' to `opencode-tables-reflow'.
;;
;; Text copied from such a table is the Markdown it was drawn from.  That
;; needs the text property `agent-shell-markdown-table-row' on each
;; drawn row, which the renderer of https://github.com/vleonbonnet/agent-shell
;; sets; without it, rows copy as drawn.

;;; Code:

(require 'opencode-common)
(require 'opencode-render)
(require 'opencode-links)
(require 'text-property-search)

(declare-function agent-shell-markdown-replace-markup "agent-shell-markdown" (&rest args))
(declare-function agent-shell-markdown-rerender-tables "agent-shell-markdown" (&rest args))
(declare-function agent-shell-markdown-reconstruct "agent-shell-markdown" (start end))
(defvar agent-shell-markdown-render-functions)
(defvar agent-shell-markdown-table-use-unicode-borders)
(defvar agent-shell-markdown-table-window)
(defvar org-link-bracket-re)

;;;; Drawing

(defun opencode-tables--text (beg end)
  "Return the Markdown table between BEG and END with the faces kept on its cells.
Those are the faces a package marked with `opencode-keep-face'.  The
renderer keeps them on what it draws, and in the Markdown it stores for
a reflow."
  (let ((text (buffer-substring-no-properties beg end))
        (pos beg))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'opencode-face nil end)))
        (when-let* ((face (get-text-property pos 'opencode-face)))
          (add-text-properties (- pos beg) (- next beg) (list 'face face 'font-lock-face face) text))
        (setq pos next)))
    text))

(defun opencode-tables--render-org-links (_context)
  "Show each Org link of this buffer as its description, a button opening it.
A function of `agent-shell-markdown-render-functions'.  The table pass
then measures and wraps the descriptions alone, not links whose brackets
and target would be hidden later.  The description is frozen, so that the
emphasis passes leave its text alone."
  (require 'ol)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward org-link-bracket-re nil t)
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (link (match-string-no-properties 0))
             (label-beg (or (match-beginning 2) (match-beginning 1)))
             (label-end (or (match-end 2) (match-end 1)))
             (new-end (+ beg (- label-end label-beg))))
        (if (string-search "\n" link)
            ;; A table row is one line, so this spans two rows and is no link.
            (goto-char (1+ beg))
          ;; The suffix first, so that the bounds of the label stay valid.
          (delete-region label-end end)
          (delete-region beg label-beg)
          (opencode-make-org-link-button beg new-end link)
          (add-face-text-property beg new-end 'agent-shell-markdown-link)
          (add-text-properties beg new-end (list 'agent-shell-markdown-frozen t
                                                 'agent-shell-markdown-source link))
          (goto-char new-end)))))
  nil)

(defun opencode-tables--adopt (beg end)
  "Keep the layout and the buttons of the table drawn between BEG and END."
  (opencode-keep-display beg end)
  (opencode-mark-fontify beg end 'verbatim)
  (opencode-buttonize beg end)
  (add-function :around (local 'filter-buffer-substring-function) #'opencode-tables--copy))

;;;###autoload
(defun opencode-tables-render (beg end)
  "Replace the completed Markdown table between BEG and END with its drawing.
A function for `opencode-render-table-function'.  The renderer runs in a
buffer that holds the table alone, laid out for the window of the session."
  (require 'agent-shell-markdown)
  (let* ((text (opencode-tables--text beg end))
         (output-properties (opencode-output-properties beg))
         (window (get-buffer-window (current-buffer) t))
         (drawn (with-temp-buffer
                  (setq-local agent-shell-markdown-table-window window)
                  (add-hook 'agent-shell-markdown-render-functions #'opencode-tables--render-org-links nil t)
                  (insert text)
                  (agent-shell-markdown-replace-markup :complete t :render-images nil)
                  (buffer-string)))
         (inhibit-read-only t))
    ;; The renderer ends rows with a newline; a table that ended the text without one stays so.
    (unless (string-suffix-p "\n" text)
      (setq drawn (string-remove-suffix "\n" drawn)))
    (save-excursion
      (goto-char beg)
      ;; Inserted before the source goes, so that markers at either edge stay on their side.
      (insert drawn)
      (let ((new-end (point)))
        (delete-region new-end (+ new-end (- end beg)))
        (when output-properties
          (add-text-properties beg new-end output-properties))
        (opencode-tables--adopt beg new-end)))))

;;;###autoload
(defun opencode-tables-reflow ()
  "Lay out again the tables drawn for another window width.
A function for `opencode-rerender-tables-function'."
  (when-let* ((window (get-buffer-window (current-buffer) t))
              ((featurep 'agent-shell-markdown)))
    (let ((width (window-body-width window t))
          starts)
      ;; The renderer reflows the tables stamped with another width.
      (save-excursion
        (goto-char (point-min))
        (let (match)
          (while (setq match (text-property-search-forward 'agent-shell-markdown-table-source))
            (unless (eql width (get-text-property (prop-match-beginning match) 'agent-shell-markdown-table-width))
              (push (copy-marker (prop-match-beginning match)) starts)))))
      (agent-shell-markdown-rerender-tables)
      (dolist (start starts)
        (opencode-tables--adopt start (next-single-property-change
                                       start 'agent-shell-markdown-table-source nil (point-max)))
        (set-marker start nil)))))

;;;; Copying

(defun opencode-tables--rows-markdown (source rows)
  "Return the Markdown of ROWS, line numbers in SOURCE, the stored Markdown of a table."
  (with-temp-buffer
    (insert source)
    (mapconcat (lambda (row)
                 (goto-char (point-min))
                 (forward-line row)
                 (agent-shell-markdown-reconstruct (pos-bol) (pos-eol)))
               rows "\n")))

(defun opencode-tables--cell-markdown (beg end)
  "Return the text from BEG to END, inside one cell, with its links written out.
A part of the description of a link is that link, described by the part."
  (let ((pos beg)
        parts)
    (while (< pos end)
      (let* ((next (min (next-single-property-change pos 'org-link nil end)
                        (next-single-property-change pos 'agent-shell-markdown-url nil end)))
             (text (buffer-substring-no-properties pos next))
             (target (and (get-text-property pos 'org-link) (get-text-property pos 'org-link-target)))
             (url (get-text-property pos 'agent-shell-markdown-url)))
        (push (cond ((equal text target) (format "[[%s]]" target))
                    (target (format "[[%s][%s]]" target text))
                    (url (format "[%s](%s)" text url))
                    (t text))
              parts)
        (setq pos next)))
    (apply #'concat (nreverse parts))))

(defun opencode-tables--part-markdown (beg end source)
  "Return the Markdown of the drawn text from BEG to END, or nil.
SOURCE is the stored Markdown of the table.  Text inside one cell is that
text (see `opencode-tables--cell-markdown'); text across cells is the rows
it touches, whole.  Rows drawn without their numbers give nil."
  (let ((text (buffer-substring-no-properties beg end))
        rows)
    (if (not (string-match-p (if agent-shell-markdown-table-use-unicode-borders "[\n│├┼┤]" "[\n|]") text))
        (opencode-tables--cell-markdown beg end)
      (let ((pos beg))
        (while (< pos end)
          (when-let* ((row (get-text-property pos 'agent-shell-markdown-table-row)))
            (unless (memql row rows)
              (push row rows)))
          (setq pos (next-single-property-change pos 'agent-shell-markdown-table-row nil end))))
      (when rows
        (concat (opencode-tables--rows-markdown source (nreverse rows))
                (if (string-suffix-p "\n" text) "\n" ""))))))

(defun opencode-tables--copy (filter beg end &optional delete)
  "Copy the drawn tables between BEG and END as Markdown, the rest through FILTER.
Around `filter-buffer-substring-function'.  With DELETE, FILTER copies and
deletes the text as it is."
  (if (or delete (not (text-property-not-all (min beg end) (max beg end) 'agent-shell-markdown-table-source nil)))
      (funcall filter beg end delete)
    (let ((pos (min beg end))
          (end (max beg end))
          parts)
      (while (< pos end)
        (let ((source (get-text-property pos 'agent-shell-markdown-table-source))
              (next (next-single-property-change pos 'agent-shell-markdown-table-source nil end)))
          (push (or (and source (opencode-tables--part-markdown pos next source))
                    (funcall filter pos next nil))
                parts)
          (setq pos next)))
      (apply #'concat (nreverse parts)))))

(provide 'opencode-tables)
;;; opencode-tables.el ends here
