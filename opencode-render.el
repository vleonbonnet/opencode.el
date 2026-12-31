;;; opencode-render.el --- Transcript output primitives  -*- lexical-binding: t; -*-

;; Copyright (C) 2025  Scott Zimmermann
;; Copyright (C) 2026  Valentin Leon

;; Author: Scott Zimmermann <sczi@disroot.org>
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

;; A session buffer is a Comint buffer whose process is a pipe that
;; never runs anything: input goes over HTTP, and the transcript is
;; written at the process mark as Comint output, so prompt navigation,
;; input history and output commands work as in any REPL.
;;
;; The transcript is Markdown fontified in place by markdown-ts.
;; Font-lock owns `face', `display' and `invisible' there, so output that
;; must look a certain way whatever its Markdown reading carries an
;; `opencode-fontify' property instead, reapplied after every
;; fontification: `verbatim' text drops the Markdown faces and hidden
;; markup (block summaries, rendered tables), `hidden' text displays as
;; nothing (Org link brackets), and `link' text gets the link face on
;; top.  markdown-ts also turns links it parses into buttons, overwriting
;; any action already there, so buttons made with `opencode-make-button'
;; keep their properties in `opencode-button', reasserted by that pass,
;; and a layout drawn with `display', such as a rendered table's
;; pixel-wide padding, is kept in `opencode-display' by
;; `opencode-keep-display'.  A face that text of its own is to keep in
;; Markdown read as such, as an icon in a cell of a table, is kept in
;; `opencode-face' by `opencode-keep-face'.

;;; Code:

(require 'comint)
(require 'markdown-ts-mode)
(require 'opencode-common)
(require 'treesit)

(defcustom opencode-ensure-grammar-function #'opencode-require-grammar
  "Function making a tree-sitter grammar available, called with its language.
Session buffers need the `markdown' and `markdown-inline' grammars; the
default signals an error when one is missing.  A function that installs
or builds grammars lets the first session on a fresh machine set them up."
  :type 'function
  :group 'opencode)

(defcustom opencode-render-table-function #'opencode-align-markdown-table
  "Function rendering the completed Markdown table between BEG and END.
It replaces the region in the session buffer, read-only text that it
is called with `inhibit-read-only' bound to write, and must keep the
Comint output properties, as `opencode-output-properties' returns them,
on whatever it inserts.  Font-lock owns `display' in session buffers, so
a rendering laid out with it keeps it with `opencode-keep-display'.
The default aligns the table's pipes with markdown-ts and keeps its
markup."
  :type 'function
  :group 'opencode)

(defcustom opencode-rerender-tables-function nil
  "Function reflowing rendered tables after a window resize, or nil.
Like `opencode-render-table-function', it is called with
`inhibit-read-only' bound, and keeps any `display' it lays the tables
out with by `opencode-keep-display'."
  :type '(choice (const :tag "Never reflow" nil) function)
  :group 'opencode)

(defcustom opencode-remap-headings nil
  "When non-nil, show Markdown headings of session buffers in `opencode-heading'."
  :type 'boolean
  :group 'opencode)

(defface opencode-heading
  '((t :inherit bold))
  "Markdown headings of session buffers, when `opencode-remap-headings' is set."
  :group 'opencode-faces)

(defvar-local opencode-last-response-start nil
  "Marker at the start of the latest assistant text block.")

(defvar-local opencode--table-scan-marker nil
  "Marker at the Markdown of the current text block not yet scanned for tables.")

(defvar-local opencode--last-block-kind nil
  "Kind of the last block written: `text', `reasoning', `tool', `notice' or `user'.")

;;;; The end of the transcript

(defun opencode-pmark ()
  "Return the process mark position of this session buffer."
  (marker-position (process-mark (get-buffer-process (current-buffer)))))

(defvar-local opencode--prompt-start nil
  "Marker at the start of the last input prompt written.
Comint's `comint-last-prompt' cannot tell: it covers whatever line of
output came last, prompt or not.")

(defun opencode-prompt-shown-p ()
  "Return non-nil when the transcript ends with an input prompt."
  (and (markerp opencode--prompt-start)
       (marker-buffer opencode--prompt-start)
       (= (+ (marker-position opencode--prompt-start) 2) (opencode-pmark))))

(defvar opencode--idle-text-function nil
  "Function returning the text written just before the idle prompt, or nil.
Called as the prompt is written, it returns a string carrying the
property `opencode-idle-text' throughout, or nil for none: the text goes
with the prompt (see `opencode-idle-start').")

(defun opencode-idle-start ()
  "Return where the idle prompt's area starts, or nil without an idle prompt.
That is the start of the text written with the prompt and going with
it (see `opencode--idle-text-function'), else of the prompt itself:
the transcript ends there."
  (when (opencode-prompt-shown-p)
    (save-restriction
      (widen)
      (let ((start (marker-position opencode--prompt-start)))
        (if (and (> start (point-min)) (get-text-property (1- start) 'opencode-idle-text))
            (or (previous-single-property-change start 'opencode-idle-text) (point-min))
          start)))))

(defvar-local opencode--end-text nil
  "Marker at the start of the text ending the transcript without a prompt, or nil.
Such text, written by `opencode-write-end-text' while no idle prompt
shows, such as where a session waiting on its user stands, is no part
of the transcript: it is deleted before anything is written after it
\(see `opencode-lift-end-text').")

(defvar opencode--end-text-lifted-function nil
  "Function called with no argument once the text ending the transcript gave way.
It gives way to output, an event applied or input sent, and may be
written again once they stop (see `opencode-lift-end-text').")

(defun opencode-end-text-start ()
  "Return where the text ending the transcript without a prompt starts, or nil.
See `opencode-write-end-text'."
  (when-let* ((marker opencode--end-text)
              ((eq (marker-buffer marker) (current-buffer)))
              ((get-buffer-process (current-buffer)))
              ((< marker (opencode-pmark))))
    (marker-position marker)))

(defun opencode-write-end-text (text)
  "Write TEXT after the transcript, where no idle prompt shows.
It replaces the text written so before, and gives way to anything
written after the transcript: output, an event applied, the idle
prompt, input sent (see `opencode-lift-end-text')."
  (opencode-lift-end-text)
  (let ((start (opencode-pmark)))
    (opencode-output text)
    ;; Text inserted where it starts, as by expanding the block before
    ;; it, belongs to the transcript.
    (setq opencode--end-text (copy-marker start t))))

(defun opencode-lift-end-text (&optional give-way)
  "Delete the text ending the transcript without a prompt; return non-nil if there was some.
GIVE-WAY non-nil says that something is about to be written after the
transcript: output, an event or input sent.  The text gives way to it,
and `opencode--end-text-lifted-function' is called, which may write it
again once that stops."
  (when opencode--end-text
    (let ((start (opencode-end-text-start)))
      (set-marker opencode--end-text nil)
      (setq opencode--end-text nil)
      (when start
        (let ((inhibit-read-only t))
          (opencode-delete-overlays start (opencode-pmark))
          (delete-region start (opencode-pmark))
          (set-marker (process-mark (get-buffer-process (current-buffer))) start))
        (when (and give-way opencode--end-text-lifted-function)
          (funcall opencode--end-text-lifted-function))
        t))))

;;;; Points following output

;; Comint keeps the points at the process mark after the output it
;; writes: the buffer's point through a marker that advances, window
;; points through `window-point-insertion-type' and
;; `comint-postoutput-scroll-to-bottom'.  Output written in other ways,
;; such as an expansion at the end, a prompt written before typed input
;; or a table aligned in place, keeps them after it with
;; `opencode-keeping-followers'.

(defvar opencode--keeping-followers nil
  "Session buffers whose following points an outer call is keeping.
That call saw them before anything changed, so inner calls leave them.")

(defun opencode--follow-start ()
  "Return where the positions following output start in this buffer.
They are at the end of the transcript or in the input: from the start
of the idle prompt's area ending the transcript (see
`opencode-idle-start'), or of the text ending it without a prompt (see
`opencode-end-text-start'), else from the process mark.  Without a
process, only the end follows."
  (save-restriction
    (widen)
    (cond ((not (get-buffer-process (current-buffer))) (point-max))
          ((opencode-idle-start))
          ((opencode-end-text-start))
          (t (opencode-pmark)))))

(defun opencode-area-start ()
  "Return where an area between the transcript and the input shows.
Such an area, the pending prompts, is an overlay string at that
position: the start of the idle prompt, after the text going with it,
else the process mark, or the end without a process.  The idle prompt
displays as its margin rather than being invisible: redisplay skipping
text an overlay makes invisible draws none of the strings of other
overlays starting where it starts (see `opencode-show-prompt')."
  (save-restriction
    (widen)
    (cond ((not (get-buffer-process (current-buffer))) (point-max))
          ((opencode-prompt-shown-p) (marker-position opencode--prompt-start))
          (t (opencode-pmark)))))

(defun opencode-area-lead (at)
  "Return the newlines an area shown at AT starts with, after the transcript.
An area between the transcript and the input, shown as an overlay
string at AT, starts after a blank line, whatever ends the transcript:
a partial line of streamed text, a line, or a blank line already."
  (cond ((= at (point-min)) "")
        ((/= (char-before at) ?\n) "\n\n")
        ((or (= (1- at) (point-min)) (/= (char-before (1- at)) ?\n)) "\n")
        (t "")))

(defun opencode-follows-output-p (position)
  "Return non-nil when POSITION is at the end of the transcript or in the input.
A point there stays after the output written at the end, at its place
in the input."
  (>= position (opencode--follow-start)))

(defun opencode--followers ()
  "Return this buffer's point and window points that follow output.
The value lists (WHO . DISTANCE): WHO is t for the buffer's point, else
a window showing the buffer, and DISTANCE counts from the end of the
buffer, so changing the transcript before it leaves DISTANCE as it is."
  (save-restriction
    (widen)
    (let ((start (opencode--follow-start))
          (followers nil))
      (when (>= (point) start)
        (push (cons t (- (point-max) (point))) followers))
      (dolist (window (get-buffer-window-list nil nil t))
        (when (>= (window-point window) start)
          (push (cons window (- (point-max) (window-point window))) followers)))
      followers)))

(defun opencode--restore-followers (followers)
  "Put FOLLOWERS, as `opencode--followers' returned them, back at their distance."
  (save-restriction
    (widen)
    (pcase-dolist (`(,who . ,distance) followers)
      (let ((position (max (point-min) (- (point-max) distance))))
        (cond ((eq who t) (goto-char position))
              ((and (window-live-p who) (eq (window-buffer who) (current-buffer)))
               (set-window-point who position)))))))

(defun opencode--call-keeping-followers (function)
  "Call FUNCTION, keeping this buffer's points that follow output after it.
See `opencode-keeping-followers'."
  (let ((buffer (current-buffer)))
    (if (memq buffer opencode--keeping-followers)
        (funcall function)
      (let ((followers (opencode--followers))
            (opencode--keeping-followers (cons buffer opencode--keeping-followers)))
        (unwind-protect (funcall function)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (opencode--restore-followers followers))))))))

(defmacro opencode-keeping-followers (&rest body)
  "Run BODY, keeping the points that follow output after what it writes.
The buffer's point and the window points at the end of the transcript
or in the input keep their distance from the end of the buffer, so BODY
may write, replace or delete transcript text, the process mark
included, as long as it leaves the input alone.  Other points are left
to their markers.  Nested in another one for the same buffer, it leaves
them to the outer one, which saw them before anything changed."
  (declare (indent 0) (debug t))
  `(opencode--call-keeping-followers (lambda () ,@body)))

(defun opencode--line-place (position)
  "Return POSITION as (LINE . OFFSET): its line, and how far into it it is."
  (save-excursion
    (goto-char position)
    (cons (line-number-at-pos position t) (- position (pos-bol)))))

(defun opencode--line-position (place)
  "Return the position of PLACE, a (LINE . OFFSET), within the end of its line."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- (car place)))
    (min (+ (point) (cdr place)) (pos-eol))))

(defun opencode-save-viewport ()
  "Return what puts this buffer's point and windows back once it is rendered again.
Restore it with `opencode-restore-viewport'.  Markers do not survive
the text they are in, so places are numbers: the points that follow
output (see `opencode-follows-output-p') keep their distance from the
end of the buffer, where the typed input is put back, and other points
their line and their offset in it, their windows the line they start
at."
  (save-restriction
    (widen)
    (let ((follow (opencode--follow-start)))
      (cl-flet ((place (position)
                  (if (>= position follow)
                      (list 'end (- (point-max) position))
                    (list 'line (opencode--line-place position)))))
        (cons (list t (place (point)))
              (mapcar (lambda (window)
                        (list window (place (window-point window))
                              (opencode--line-place (window-start window))))
                      (get-buffer-window-list nil nil t)))))))

(defun opencode-restore-viewport (viewport)
  "Put this buffer's point and windows back as `opencode-save-viewport' saved VIEWPORT.
A window whose point follows output keeps the start the new text gave
it, which redisplay moves as it needs to show the point."
  (save-restriction
    (widen)
    (cl-flet ((position (place)
                (pcase place
                  (`(end ,distance) (max (point-min) (- (point-max) distance)))
                  (`(line ,line) (opencode--line-position line)))))
      (pcase-dolist (`(,who ,place ,start) viewport)
        (cond ((eq who t) (goto-char (opencode-shown-position (position place))))
              ((and (window-live-p who) (eq (window-buffer who) (current-buffer)))
               (unless (eq (car place) 'end)
                 (set-window-start who (opencode-shown-position (opencode--line-position start)) t))
               (set-window-point who (opencode-shown-position (position place)))))))))

;;;; Output

(defvar-local opencode--output-point nil
  "Marker keeping point after the output written at it, reused by every write.")

(defvar-local opencode--prompt-markers nil
  "Markers of Comint's last prompt, (START . END), reused by every write.")

(defun opencode--output-filter (process string)
  "Write STRING at PROCESS's mark exactly as `comint-output-filter' does.
That one makes three markers on every call, which stay in the buffer
until a garbage collection, and every insertion adjusts every marker of
the buffer: writing a long transcript cost quadratic time, the more so
with a large `gc-cons-threshold'.  This one reuses its markers."
  (let ((functions comint-preoutput-filter-functions))
    (while (and functions string)
      (if (eq (car functions) t)
          (let ((functions (default-value 'comint-preoutput-filter-functions)))
            (while (and functions string)
              (setq string (funcall (car functions) string))
              (setq functions (cdr functions))))
        (setq string (funcall (car functions) string)))
      (setq functions (cdr functions))))
  (when string
    ;; Output goes after the transcript: text ending it gives way.
    (when opencode--end-text
      (opencode-lift-end-text t))
    (let ((inhibit-read-only t)
          ;; The point should float after any insertion.
          (saved-point (if (and (markerp opencode--output-point)
                                (eq (marker-buffer opencode--output-point) (current-buffer)))
                           (set-marker opencode--output-point (point))
                         (setq opencode--output-point (copy-marker (point) t)))))
      (save-restriction
        (widen)
        (goto-char (process-mark process))
        (set-marker comint-last-output-start (point))
        (put-text-property 0 (length string) 'field 'output string)
        (insert string)
        (set-marker (process-mark process) (point))
        (unless comint-inhibit-carriage-motion
          (comint-carriage-motion comint-last-output-start (point)))
        (goto-char saved-point)
        (run-hook-with-args 'comint-output-filter-functions string)
        (set-marker saved-point (point))
        (goto-char (process-mark process))
        (unless comint-use-prompt-regexp
          (comint--mark-as-output comint-last-output-start (point)))
        ;; Comint's prompt is the last line of output.
        (let ((prompt-start (save-excursion (forward-line 0) (point))))
          (when comint-prompt-read-only
            (with-silent-modifications
              (or (= (point-min) prompt-start)
                  (get-text-property (1- prompt-start) 'read-only)
                  (put-text-property (1- prompt-start) prompt-start 'read-only 'fence))
              (add-text-properties prompt-start (point) '(read-only t front-sticky (read-only)))))
          (when comint-last-prompt
            (font-lock--remove-face-from-text-property
             (car comint-last-prompt) (cdr comint-last-prompt) 'font-lock-face 'comint-highlight-prompt))
          ;; Comint forgets its prompt's markers on every input sent,
          ;; without detaching them: ours are reused instead.
          (unless (and (markerp (car-safe opencode--prompt-markers))
                       (eq (marker-buffer (car opencode--prompt-markers)) (current-buffer)))
            (setq opencode--prompt-markers (cons (make-marker) (make-marker))))
          (set-marker (car opencode--prompt-markers) prompt-start)
          (set-marker (cdr opencode--prompt-markers) (point))
          (setq comint-last-prompt opencode--prompt-markers)
          (font-lock-append-text-property prompt-start (point) 'font-lock-face 'comint-highlight-prompt)
          (add-text-properties prompt-start (point) `(rear-nonsticky ,comint--prompt-rear-nonsticky)))
        ;; Last, once Comint's stickiness is set.
        (opencode-protect comint-last-output-start (point))
        (goto-char saved-point)))))

(defun opencode-move-pmark (position)
  "Move the process mark to POSITION, after output written at it.
What it passes over becomes read-only: output written at the mark
does not move it, nor does the change protect it (see
`opencode--protect-change')."
  (let ((pmark (process-mark (get-buffer-process (current-buffer)))))
    (opencode-protect pmark position)
    (set-marker pmark position)))

(defun opencode-output (string)
  "Write STRING at the process mark as Comint output."
  (let ((start (save-excursion
                 (goto-char (opencode-pmark))
                 (let ((inhibit-field-text-motion t))
                   (line-beginning-position)))))
    (opencode--output-filter (get-buffer-process (current-buffer)) string)
    (opencode-buttonize start (opencode-pmark))))

(defvar-local opencode-synced-end nil
  "Marker where the part of the transcript known complete ends, or nil.
The session module sets it: what follows it is rewritten when the
buffer catches up with the service after a reconnection.")

(defun opencode-insert-output-at (position string)
  "Insert STRING at POSITION as Comint output and return its end.
Unlike `opencode-output', this writes inside an already rendered
transcript, for expanded blocks.  Markers exactly at POSITION that
track the stream (the process mark, the response start, the table scan
marker and `opencode-synced-end') move past STRING, so later output
stays after it, and so do the points that follow output (see
`opencode-keeping-followers')."
  (let* ((process (get-buffer-process (current-buffer)))
         (markers (seq-filter
                   (lambda (marker)
                     (and (markerp marker)
                          (eq (marker-buffer marker) (current-buffer))
                          (= position (marker-position marker))))
                   (list (and process (process-mark process))
                         opencode-last-response-start
                         opencode--table-scan-marker
                         opencode-synced-end)))
         (inhibit-read-only t)
         end)
    (opencode-keeping-followers
      (save-excursion
        (goto-char position)
        (insert string)
        (setq end (point))
        (comint--mark-as-output position end)
        (opencode-protect position end))
      (dolist (marker markers)
        (set-marker marker end)))
    (opencode-buttonize position end t)
    end))

(defun opencode-set-last-response-start (position)
  "Record POSITION as the start of the latest assistant text block."
  (when (markerp opencode-last-response-start)
    (set-marker opencode-last-response-start nil))
  (setq opencode-last-response-start (copy-marker position)))

(defun opencode-open-block (kind)
  "Separate the block of KIND about to be written from the previous one.
Adjacent compact blocks (tools and reasoning) are kept on consecutive
lines so a run of them reads as one group; every other pair gets one
blank line.  Spacing is measured at the process mark and only added."
  (unless (= (point-max) (point-min))
    (let* ((compact '(tool reasoning))
           (want (if (and (memq kind compact) (memq opencode--last-block-kind compact)) 1 2))
           (newlines 0))
      (save-excursion
        (goto-char (opencode-pmark))
        (while (and (> (point) (point-min)) (eq (char-before) ?\n))
          (setq newlines (1+ newlines))
          (backward-char 1)))
      (when (< newlines want)
        (opencode-output (make-string (- want newlines) ?\n)))))
  (setq opencode--last-block-kind kind))

(defun opencode-margin-spec (face)
  "Return the display specification drawing a FACE bar in the `left-margin'.
Text it displays shows nothing else."
  `((margin left-margin) ,(propertize "▎" 'face face)))

(defun opencode-margin (face)
  "Return the `left-margin' display string drawn in FACE."
  (propertize ">" 'display (opencode-margin-spec face)))

(defun opencode-add-margin (start end face)
  "Draw a FACE margin from START up to, excluding, END."
  (let ((overlay (make-overlay start (max start (1- end))))
        (margin (opencode-margin face)))
    (overlay-put overlay 'line-prefix margin)
    (overlay-put overlay 'wrap-prefix margin)
    overlay))

(defun opencode-lift-prompt ()
  "Remove the input prompt ending the transcript; return non-nil if there was one.
Output written while a session is idle belongs before its prompt.  The
text going with the prompt goes with it (see `opencode-idle-start')."
  (when (opencode-prompt-shown-p)
    (let ((start (opencode-idle-start))
          (inhibit-read-only t))
      (opencode-delete-overlays start (opencode-pmark))
      (delete-region start (opencode-pmark))
      (set-marker (process-mark (get-buffer-process (current-buffer))) start)
      (set-marker opencode--prompt-start nil)
      (setq opencode--prompt-start nil)
      t)))

(defmacro opencode-before-prompt (&rest body)
  "Run BODY writing output before the input prompt, which is shown again after."
  (declare (indent 0) (debug t))
  (let ((lifted (make-symbol "lifted")))
    `(let ((,lifted (opencode-lift-prompt)))
       (unwind-protect (progn ,@body)
         (when ,lifted
           (opencode-open-block 'user)
           (opencode-show-prompt))))))

(defun opencode-show-prompt ()
  "Write the hidden input prompt after the transcript, its margin drawn.
The text going with it, if any, comes first (see
`opencode--idle-text-function').  Nothing is written when the
transcript already ends with a prompt.  The prompt displays as the
margin's bar alone, on the row where it starts the input: neither an
invisible prompt, which would hide the strings of the overlays starting
where it starts, such as the pending area's, nor a line prefix, which
would draw the bar on their first row.  Text ending the transcript
without a prompt goes first (see `opencode-write-end-text')."
  (unless (opencode-prompt-shown-p)
    (opencode-lift-end-text)
    (when-let* ((text (and opencode--idle-text-function (funcall opencode--idle-text-function))))
      (opencode-output text))
    (let ((start (opencode-pmark)))
      (opencode-output "> ")
      (let ((overlay (make-overlay start (opencode-pmark))))
        (overlay-put overlay 'display (opencode-margin-spec 'opencode-request-margin-highlight))
        (overlay-put overlay 'opencode-prompt-string t))
      ;; The previous prompt became a sent input's; its marker would
      ;; slow every insertion until a garbage collection.
      (if (markerp opencode--prompt-start)
          (set-marker opencode--prompt-start start)
        (setq opencode--prompt-start (copy-marker start))))))

(defun opencode-prompt-upgrade ()
  "Have the idle prompt an earlier version made invisible display as its margin.
Its margin, a line prefix then, goes.  See `opencode-show-prompt'."
  (when (opencode-prompt-shown-p)
    (let ((start (marker-position opencode--prompt-start))
          (end (opencode-pmark)))
      (dolist (overlay (overlays-in start end))
        (cond
         ((and (eq (overlay-get overlay 'invisible) t)
               (= (overlay-start overlay) start) (= (overlay-end overlay) end))
          (overlay-put overlay 'invisible nil)
          (overlay-put overlay 'display (opencode-margin-spec 'opencode-request-margin-highlight))
          (overlay-put overlay 'opencode-prompt-string t))
         ((and (overlay-get overlay 'line-prefix) (= (overlay-start overlay) start))
          (delete-overlay overlay)))))))

(defun opencode-highlight-input (&optional _process _string)
  "Margin and mark the input just sent or replayed as prompt text.
Its links become buttons, as those of output do: sent, it is part of
the transcript, where a click or RET follows them.  Elsewhere on it,
RET gives the line or the region to `opencode-old-input-function'
\(see `opencode-send-input'); the mouse neither highlights it nor
tells anything about it, unlike Comint's earlier inputs.  It becomes
read-only, the newline after it too."
  (opencode-add-margin comint-last-input-start comint-last-input-end
                       'opencode-request-margin-highlight)
  (with-silent-modifications
    (remove-list-of-text-properties comint-last-input-start comint-last-input-end '(mouse-face help-echo))
    (put-text-property comint-last-input-start comint-last-input-end 'opencode-prompt t))
  (opencode-protect comint-last-input-start (opencode-pmark))
  (opencode-buttonize comint-last-input-start comint-last-input-end t))

(defun opencode-insert-block-with-margin (text face)
  "Write TEXT with a FACE margin; return the start of TEXT."
  (unless (string-empty-p text)
    (let ((beginning (opencode-pmark)))
      (opencode-output text)
      (opencode-add-margin beginning
                           (save-excursion
                             (goto-char (opencode-pmark))
                             (skip-chars-backward "\r\n[:blank:]")
                             (point))
                           face)
      beginning)))

(defun opencode-shown-position (position)
  "Return POSITION, or the start of the summary of the collapsed group hiding it.
A group of blocks hides them under an overlay whose `opencode-group-of'
property is the group's summary overlay (see `opencode-group-runs')."
  (let ((body (seq-find (lambda (overlay) (overlay-get overlay 'opencode-group-of))
                        (overlays-at position))))
    (if (and body (overlay-get body 'invisible) (> position (overlay-start body))
             (overlay-buffer (overlay-get body 'opencode-group-of)))
        (overlay-start (overlay-get body 'opencode-group-of))
      (if (markerp position) (marker-position position) position))))

(defun opencode-call-preserving-viewport (buffer function)
  "Call FUNCTION in BUFFER without moving its point or any window's viewport.
A point in the transcript stays at its text, and its window keeps its
start, unless a group of blocks FUNCTION collapses hides that text: it
goes to the group's summary then.  A point at the end of the transcript or in the input follows
the output FUNCTION writes, as Comint's points do: see
`opencode-keeping-followers'."
  (with-current-buffer buffer
    (let* ((follow (opencode--follow-start))
           (point-marker (and (< (point) follow) (copy-marker (point))))
           (windows (delq nil (mapcar (lambda (window)
                                        (when (< (window-point window) follow)
                                          (list window
                                                (copy-marker (window-start window))
                                                (copy-marker (window-point window)))))
                                      (get-buffer-window-list buffer nil t)))))
      (unwind-protect
          (opencode--call-keeping-followers function)
        (when point-marker
          (goto-char (opencode-shown-position point-marker))
          (set-marker point-marker nil))
        (pcase-dolist (`(,window ,start ,window-point) windows)
          (when (and (window-live-p window) (eq (window-buffer window) buffer))
            (set-window-start window (opencode-shown-position start) t)
            (set-window-point window (opencode-shown-position window-point)))
          (set-marker start nil)
          (set-marker window-point nil))))))

(defun opencode-output-notice (text &optional face)
  "Append TEXT as a notice line in FACE without moving any viewport."
  (when (get-buffer-process (current-buffer))
    (opencode-call-preserving-viewport
     (current-buffer)
     (lambda ()
       (opencode-before-prompt
         (opencode-open-block 'notice)
         (opencode-output (opencode-fontify-as
                           (propertize text 'font-lock-face (or face 'opencode-notice))
                           'verbatim))
         (opencode-output "\n"))))))

;;;; Properties surviving fontification

(defun opencode-fontify-as (string kind)
  "Return STRING marked to show as KIND whatever its Markdown reading."
  (propertize string 'opencode-fontify kind))

(defun opencode-keep-face (string face)
  "Return STRING shown in FACE, which the Markdown read around it keeps.
Markdown's fontification gives the text of a table's cell, or of a
heading, a face of its own, over any `font-lock-face': FACE is put over
it again at every fontification.  For a part of text otherwise read as
Markdown, as an icon in a cell of a table a package shows as a tool's
result (see `opencode-tool-result-functions'); text marked whole with
`opencode-fontify-as' needs `font-lock-face' alone, which STRING has
too."
  (propertize string 'face face 'font-lock-face face 'opencode-face face))

(defun opencode-fontify-kinds (position)
  "Return the list of `opencode-fontify' kinds marked at POSITION."
  (ensure-list (get-text-property position 'opencode-fontify)))

(defun opencode-apply-fontify-properties (start end &optional _loudly)
  "Reassert `opencode-fontify' effects and durable properties between START and END.
Text may be marked with several kinds, such as a link in verbatim text:
verbatim and hidden text first lose what Markdown gave them, then links
get their face.  Faces kept by `opencode-keep-face' go over those
Markdown gave; displays kept by `opencode-keep-display' and buttons
made by `opencode-make-button' are put back last."
  (with-silent-modifications
    (let ((pos start))
      (while (< pos end)
        (let ((next (next-single-property-change pos 'opencode-fontify nil end))
              (kinds (opencode-fontify-kinds pos)))
          (when (memq 'verbatim kinds)
            (remove-text-properties pos next '(face nil invisible nil display nil button nil
                                                    category nil action nil)))
          (when (memq 'hidden kinds)
            (remove-text-properties pos next '(face nil invisible nil button nil category nil
                                                    action nil help-echo nil mouse-face nil))
            (put-text-property pos next 'display ""))
          (when (memq 'link kinds)
            (add-face-text-property pos next 'link))
          (setq pos next))))
    (let ((pos start))
      (while (< pos end)
        (let ((next (next-single-property-change pos 'opencode-face nil end)))
          (when-let* ((face (get-text-property pos 'opencode-face)))
            (add-face-text-property pos next face))
          (setq pos next))))
    (let ((pos start))
      (while (< pos end)
        (let ((next (next-single-property-change pos 'opencode-display nil end)))
          (when-let* ((display (get-text-property pos 'opencode-display)))
            (put-text-property pos next 'display display))
          (setq pos next))))
    (let ((pos start))
      (while (< pos end)
        (let ((next (next-single-property-change pos 'opencode-button nil end)))
          (when-let* ((properties (get-text-property pos 'opencode-button)))
            (add-text-properties pos next properties))
          (setq pos next))))))

(defun opencode-mark-fontify (start end kind &optional add)
  "Mark START..END to show as KIND, and apply it at once.
With ADD, KIND joins the kinds already marked there instead of
replacing them, as a link does in verbatim text."
  (with-silent-modifications
    (if (not add)
        (put-text-property start end 'opencode-fontify kind)
      (let ((pos start))
        (while (< pos end)
          (let ((next (next-single-property-change pos 'opencode-fontify nil end))
                (kinds (opencode-fontify-kinds pos)))
            (unless (memq kind kinds)
              (put-text-property pos next 'opencode-fontify
                                 (if kinds (append kinds (list kind)) kind)))
            (setq pos next))))))
  (opencode-apply-fontify-properties start end))

(defun opencode-keep-display (start end)
  "Keep the `display' properties between START and END through fontification.
Font-lock owns `display' in session buffers, so a layout made with it,
such as the pixel-wide spaces aligning a rendered table's columns, is
lost at the next fontification unless recorded here.  Recording again
forgets what an earlier call kept between START and END."
  (with-silent-modifications
    (remove-text-properties start end '(opencode-display nil))
    (let ((pos start))
      (while (< pos end)
        (let ((next (next-single-property-change pos 'display nil end)))
          (when-let* ((display (get-text-property pos 'display)))
            (put-text-property pos next 'opencode-display display))
          (setq pos next))))))

(defun opencode-make-button (start end &rest properties)
  "Make a text button from START to END with PROPERTIES surviving fontification.
The button's category, which gives it its keys, survives too: verbatim
text drops the buttons Markdown would make there."
  (apply #'make-text-button start end properties)
  (with-silent-modifications
    (put-text-property start end 'opencode-button
                       (append (list 'button (get-text-property start 'button)
                                     'category (get-text-property start 'category))
                               properties))))

(defvar opencode-buttonize-functions nil
  "Functions turning references between START and END into buttons.
Run over every chunk of output, from the start of its first line, so a
reference is found once its closing delimiter arrives.  Each function
must skip references it already buttonized.  A reference without a
closing delimiter, such as a bare URL, ends at END only when
`opencode-buttonize-complete' is non-nil.")

(defvar opencode-buttonize-complete nil
  "Non-nil while the output being buttonized is complete.
The text at the end of streamed output may still grow, so a reference
that ends there without a closing delimiter is left until more output
follows it or the block writing it ends.")

(defun opencode-buttonize (start end &optional complete)
  "Run `opencode-buttonize-functions' between START and END.
COMPLETE means nothing written later continues the text before END."
  (let ((inhibit-read-only t)
        (opencode-buttonize-complete complete))
    (run-hook-with-args 'opencode-buttonize-functions start end)))

(defun opencode-buttonize-output-end ()
  "Buttonize the last line of the output as complete.
Called when the block writing at the process mark ended, so that a
reference ending the output, which more text might have continued,
becomes a button."
  (let ((pmark (opencode-pmark)))
    (opencode-buttonize (save-excursion
                          (goto-char pmark)
                          (let ((inhibit-field-text-motion t))
                            (line-beginning-position)))
                        pmark t)))

;;;; Tree-sitter parsers

;; markdown-ts parses each inline region, a paragraph or a list item,
;; with a parser of its own, which treesit.el keeps in an overlay over
;; the region.  Every change of the buffer edits every parser it holds,
;; and treesit.el deletes one only when updating the ranges of its
;; region finds its overlay stale: a parser whose overlay was deleted,
;; or whose text was deleted where no update looks, lived as long as
;; the buffer, and its region got another one.  So text and overlays of
;; the transcript go with the parsers they hold.

(defvar-local opencode--parsers-checked nil
  "Non-nil once this buffer's changes are watched and its orphan parsers pruned.")

(defvar-local opencode--doomed-parsers nil
  "Parser overlays within the text the change in progress replaces, or nil.
A cons of `buffer-chars-modified-tick' before the change and the overlays.")

(defun opencode--parser-overlays (start end)
  "Return the overlays of tree-sitter parsers lying within START..END."
  (seq-filter (lambda (overlay)
                (and (overlay-get overlay 'treesit-parser)
                     (<= start (overlay-start overlay))
                     (<= (overlay-end overlay) end)))
              (overlays-in start end)))

(defun opencode--delete-parser-overlay (overlay)
  "Delete OVERLAY with the local tree-sitter parser it holds.
The other parsers' overlays only mark their ranges."
  (when (overlay-get overlay 'treesit-parser-local-p)
    ;; Split by `remove-overlays', two overlays may hold one parser.
    (ignore-error treesit-parser-deleted
      (treesit-parser-delete (overlay-get overlay 'treesit-parser))))
  (delete-overlay overlay))

(defun opencode-delete-parsers (start end)
  "Delete the tree-sitter parsers of the text from START to END.
Those are the local parsers whose overlays lie within that text, which
are deleted too.  Call it before deleting the text, or any overlay."
  (mapc #'opencode--delete-parser-overlay (opencode--parser-overlays start end)))

(defun opencode-delete-overlays (start end)
  "Delete the overlays lying within START..END, with the parsers they hold.
Unlike `remove-overlays', leave those reaching outside alone: splitting
the overlay of a parser makes two overlays hold it."
  (opencode-delete-parsers start end)
  (dolist (overlay (overlays-in start end))
    (when (and (<= start (overlay-start overlay)) (<= (overlay-end overlay) end))
      (delete-overlay overlay))))

(defvar opencode--prune-slice 0.03
  "Seconds orphan parsers are deleted at a time when a buffer prunes them by itself.
Each deletion walks the buffer's whole parser list: deleting 9000
orphans of 12000 parsers at once held Emacs for half a second.")

(defun opencode--orphan-parsers ()
  "Return the local parsers of this buffer that parse no text.
Those are parsers whose overlay is gone or empty, as earlier versions of
this package left them.  Overlays holding a parser deleted already, or
one another overlay holds too, are deleted on the way."
  (let ((live (make-hash-table :test #'eq))
        (held (make-hash-table :test #'eq)))
    (dolist (parser (treesit-parser-list nil nil t))
      (puthash parser t live))
    (dolist (overlay (overlays-in (point-min) (point-max)))
      (when-let* ((parser (overlay-get overlay 'treesit-parser))
                  ((overlay-get overlay 'treesit-parser-local-p)))
        (if (and (gethash parser live)
                 (not (gethash parser held))
                 (< (overlay-start overlay) (overlay-end overlay)))
            (puthash parser t held)
          (delete-overlay overlay))))
    (seq-remove (lambda (parser) (gethash parser held))
                (treesit-parser-list nil nil 'embedded))))

(defun opencode-prune-parsers ()
  "Delete the local parsers of this buffer that parse no text; return how many.
See `opencode--orphan-parsers' for which those are."
  (let ((orphans (opencode--orphan-parsers)))
    (mapc #'treesit-parser-delete orphans)
    (length orphans)))

(defun opencode--prune-parsers-slice (buffer)
  "Delete BUFFER's orphan parsers for `opencode--prune-slice' seconds.
The rest are deleted from a timer, a slice at a time."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((orphans (opencode--orphan-parsers))
            (deadline (+ (float-time) opencode--prune-slice)))
        (while (progn (when orphans (treesit-parser-delete (pop orphans)))
                      (and orphans (< (float-time) deadline))))
        (when orphans
          (opencode-run-slice #'opencode--prune-parsers-slice buffer))))))

(defun opencode-prune-parsers-later ()
  "Delete this buffer's orphan parsers from a timer, a slice at a time, if any.
Fontification and catching up call it, which must not hold Emacs for
as long as thousands of deletions take."
  (when (opencode--orphan-parsers)
    (run-at-time 0 nil #'opencode--prune-parsers-slice (current-buffer))))

(defun opencode--parsers-before-change (beg end)
  "Note the parser overlays within BEG..END, which the coming change may delete."
  (setq opencode--doomed-parsers
        (and (< beg end)
             (when-let* ((overlays (opencode--parser-overlays beg end)))
               (cons (buffer-chars-modified-tick) overlays)))))

(defun opencode--parsers-after-change (&rest _)
  "Delete the parsers noted before a change of text, whose text is gone."
  (when-let* ((doomed opencode--doomed-parsers))
    (setq opencode--doomed-parsers nil)
    ;; A change of text properties leaves the tick alone.
    (unless (= (car doomed) (buffer-chars-modified-tick))
      (mapc #'opencode--delete-parser-overlay (cdr doomed)))))

(defun opencode--check-parsers ()
  "Watch this buffer's changes and prune its orphan parsers, the first time.
A buffer set up by an earlier version of this package, which only
watches them once it runs this, may hold thousands."
  (unless opencode--parsers-checked
    (setq opencode--parsers-checked t)
    (add-hook 'before-change-functions #'opencode--parsers-before-change nil t)
    (add-hook 'after-change-functions #'opencode--parsers-after-change nil t)
    (when (treesit-parser-list nil nil 'embedded)
      ;; Not from fontification, which is part of redisplay.
      (run-at-time 0 nil #'opencode--prune-parsers-slice (current-buffer)))))

;; A local parser serves fontification: once its region is fontified,
;; its faces are text properties, and a region fontified again, as after
;; `font-lock-flush', gets a parser anew from `treesit-update-ranges'.
;; Text still written keeps its parsers, which parse it incrementally
;; as it grows; finished text, before `opencode-synced-end', changes no
;; more, yet every change of the buffer edits every parser it holds, and
;; their overlays cost redisplay.  So the parsers of finished text are
;; deleted once it is fontified or finished, from a timer, a slice at a
;; time.

(defvar-local opencode--finished-parsers nil
  "Region of finished text whose parsers are to be deleted, as (START . END), or nil.")

(defvar-local opencode--finished-parsers-timer nil
  "Timer deleting the parsers of `opencode--finished-parsers', or nil.")

(defvar-local opencode--finished-parsers-checked nil
  "Non-nil once the parsers of this buffer's finished text were looked for.
A buffer set up by an earlier version, which kept them, holds hundreds.")

(defun opencode--finished-end ()
  "Return where the finished text of this buffer ends, or nil when none is."
  (and (markerp opencode-synced-end)
       (eq (marker-buffer opencode-synced-end) (current-buffer))
       (marker-position opencode-synced-end)))

(defun opencode-drop-finished-parsers-later (start end)
  "Delete the parsers of the finished text from START to END, from a timer.
Only those of text before `opencode-synced-end' are deleted, those
whose overlays end there or before."
  (when-let* ((finished (opencode--finished-end))
              ((< start (min end finished))))
    (setq opencode--finished-parsers
          (if opencode--finished-parsers
              (cons (min start (car opencode--finished-parsers))
                    (max end (cdr opencode--finished-parsers)))
            (cons start end)))
    (unless (timerp opencode--finished-parsers-timer)
      (setq opencode--finished-parsers-timer
            (opencode-run-slice #'opencode--drop-finished-parsers (current-buffer))))))

(defun opencode--drop-finished-parsers (buffer)
  "Delete the parsers of BUFFER's finished text noted, for `opencode--prune-slice' seconds.
The rest are deleted from a timer, a slice at a time."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq opencode--finished-parsers-timer nil)
      (when-let* ((region opencode--finished-parsers)
                  (finished (opencode--finished-end)))
        (setq opencode--finished-parsers nil)
        (save-restriction
          (widen)
          (let* ((start (max (point-min) (car region)))
                 (end (min (point-max) (cdr region) finished))
                 (deadline (+ (float-time) opencode--prune-slice))
                 (doomed (and (< start end)
                              (seq-filter (lambda (overlay)
                                            (and (overlay-get overlay 'treesit-parser-local-p)
                                                 (<= (overlay-end overlay) finished)))
                                          (overlays-in start end)))))
            ;; One at least, so that every slice gets on.
            (while (progn (when doomed (opencode--delete-parser-overlay (pop doomed)))
                          (and doomed (< (float-time) deadline))))
            (when doomed
              (opencode-drop-finished-parsers-later
               (apply #'min (mapcar #'overlay-start doomed)) end))))))))

;; On a change of text, treesit.el's `treesit--pre-redisplay' updates
;; the ranges of the embedded parsers over every region the primary
;; parser reparsed, which creates and parses the parser of every inline
;; region and code block there, shown or not, from redisplay.  Rewriting
;; a transcript of 365 KB held Emacs for 6 to 11 s there.  Fontification
;; updates the ranges of each region it fontifies already, so Markdown
;; buffers only mark the reparsed regions for it.

(defun opencode--treesit-pre-redisplay (&rest _)
  "Mark the regions the primary parser reparsed for fontification.
Do what `treesit--pre-redisplay' does but update no parser's ranges:
`treesit-font-lock-fontify-region' updates those of each region it
fontifies.  The tick it records makes the calls of
`treesit--pre-redisplay' that remain, as in `treesit-outline-search',
do nothing."
  (unless (eq treesit--pre-redisplay-tick (buffer-chars-modified-tick))
    (when treesit-primary-parser
      (dolist (range (treesit-parser-changed-regions treesit-primary-parser))
        (with-silent-modifications
          (put-text-property (car range) (cdr range) 'fontified nil))
        (setq treesit--syntax-propertize-start
              (min (car range) (or treesit--syntax-propertize-start (car range))))))
    (setq treesit--pre-redisplay-tick (buffer-chars-modified-tick))))

(defun opencode--treesit-pre-syntax-ppss (start end)
  "Extend the region from START to END to propertize, as `treesit--pre-syntax-ppss'.
Marking the reparsed regions first, without updating ranges."
  (opencode--treesit-pre-redisplay)
  (treesit--pre-syntax-ppss start end))

(defun opencode--treesit-outline-search (&rest arguments)
  "Call `treesit-outline-search' with ARGUMENTS, updating no ranges first."
  (opencode--treesit-pre-redisplay)
  (apply #'treesit-outline-search arguments))

(defun opencode--lazy-treesit-ranges ()
  "Have this buffer's text changes leave tree-sitter ranges to fontification.
Replace what `treesit-major-mode-setup' installs to call
`treesit--pre-redisplay' with `opencode--treesit-pre-redisplay'."
  (when (memq #'treesit--pre-redisplay pre-redisplay-functions)
    (remove-hook 'pre-redisplay-functions #'treesit--pre-redisplay t)
    (add-hook 'pre-redisplay-functions #'opencode--treesit-pre-redisplay 0 t))
  (when (memq #'treesit--pre-syntax-ppss syntax-propertize-extend-region-functions)
    (remove-hook 'syntax-propertize-extend-region-functions #'treesit--pre-syntax-ppss t)
    (add-hook 'syntax-propertize-extend-region-functions #'opencode--treesit-pre-syntax-ppss 0 t))
  (when (eq outline-search-function #'treesit-outline-search)
    (setq-local outline-search-function #'opencode--treesit-outline-search)))

;;;; Fontification

(defun opencode--fontify-code-block (mode beg end)
  "Return the MODE faces of BEG..END, collected in an isolated buffer.
markdown-ts fontifies code blocks in an indirect buffer sharing every
session property, where mode setup and cleanup disturb the transcript."
  (let ((text (buffer-substring-no-properties beg end))
        faces)
    (with-temp-buffer
      (insert text)
      (delay-mode-hooks (funcall mode))
      (font-lock-ensure)
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let ((next (next-single-property-change pos 'face nil (point-max)))
                (face (get-text-property pos 'face)))
            (when face
              (push (list (+ beg (1- pos)) (+ beg (1- next)) face) faces))
            (setq pos next)))))
    (nreverse faces)))

(defun opencode--prompt-face-region (start end)
  "Show START..END in `opencode-prompt' instead of the quote face."
  (let ((pos start))
    (while (< pos end)
      (let* ((next (next-single-property-change pos 'face nil end))
             (face (get-text-property pos 'face))
             (faces (remq 'markdown-ts-block-quote
                          (if (and (consp face) (not (keywordp (car face))))
                              face
                            (and face (list face))))))
        (unless (memq 'opencode-prompt faces)
          (setq faces (append faces '(opencode-prompt))))
        (put-text-property pos next 'face faces)
        (setq pos next)))))

(defun opencode--fontify-prompts (start end)
  "Show prompt text between START and END in `opencode-prompt'.
Every prompt follows the hidden \"> \", so markdown-ts reads it as a
block quote; answers keep their quote face.  The input being typed
shows its Markdown as typed: none of it is hidden or displayed as
something else, and none of it is a link, which RET would follow
instead of sending the input."
  (let* ((process (get-buffer-process (current-buffer)))
         (pmark (and process (marker-position (process-mark process)))))
    (with-silent-modifications
      (let ((pos start))
        (while (< pos end)
          (let ((next (next-single-property-change pos 'opencode-prompt nil end)))
            (when (and pmark (< pos pmark next))
              (setq next pmark))
            (when (and pmark (>= pos pmark))
              (remove-list-of-text-properties
               pos next '(invisible display button category action help-echo follow-link mouse-face)))
            (when (or (get-text-property pos 'opencode-prompt)
                      (and pmark (>= pos pmark)))
              (opencode--prompt-face-region pos next))
            (setq pos next)))))))

(defun opencode-fontify-markdown (start end &optional loudly)
  "Fontify START..END as Markdown, LOUDLY, then reassert session properties.
The parsers of the finished text it fontified are deleted after, see
`opencode-drop-finished-parsers-later'."
  (opencode--check-parsers)
  (let ((collect (symbol-function 'markdown-ts--fontify-non-ts-collect-faces)))
    (cl-letf (((symbol-function 'markdown-ts--fontify-non-ts-collect-faces)
               (lambda (mode beg finish)
                 (if (memq mode markdown-ts-code-block-force-conventional-modes)
                     (funcall collect mode beg finish)
                   (opencode--fontify-code-block mode beg finish)))))
      (treesit-font-lock-fontify-region start end loudly)))
  (opencode-apply-fontify-properties start end)
  (opencode--fontify-prompts start end)
  (if opencode--finished-parsers-checked
      (opencode-drop-finished-parsers-later start end)
    (setq opencode--finished-parsers-checked t)
    (opencode-drop-finished-parsers-later (point-min) (point-max))))

(defun opencode-require-grammar (language)
  "Signal an error unless the tree-sitter grammar of LANGUAGE is available."
  (unless (treesit-language-available-p language)
    (error "OpenCode sessions need the %s tree-sitter grammar" language)))

(defun opencode-markdown-setup ()
  "Set up this buffer to show its text as Markdown, as session buffers do.
Its markup is hidden, its code blocks fontified by their languages,
and text marked with `opencode-fontify-as' keeps the look it asks for."
  (dolist (language '(markdown markdown-inline))
    (funcall opencode-ensure-grammar-function language))
  (setq-local markdown-ts-hide-markup t
              markdown-ts-enable-code-block-context-mode nil
              markdown-ts-enable-table-mode nil)
  (markdown-ts-mode--initialize)
  ;; Emacs 32 has the mode hide its markup after its hooks, not here.
  (unless (memq 'markdown-ts--markup (ensure-list buffer-invisibility-spec))
    (add-to-invisibility-spec 'markdown-ts--markup))
  (opencode--lazy-treesit-ranges)
  (opencode--check-parsers)
  (setq-local font-lock-defaults
              '(nil nil nil nil
                    (font-lock-fontify-syntactically-function . opencode-fontify-markdown)))
  (setq-local font-lock-fontify-syntactically-function #'opencode-fontify-markdown)
  ;; Buttons are made from output, not by font-lock.
  (setq-local font-lock-extra-managed-props
              (cl-set-difference font-lock-extra-managed-props
                                 '(button category action help-echo)))
  ;; markdown-ts links bare URLs at redisplay, in the input too, and opens
  ;; them as mail; opencode-links makes them from output instead.
  (jit-lock-unregister 'markdown-ts--fontify-bare-uri)
  ;; Half-typed input can wrap the whole transcript in one error node.
  ;; The settings are shared between markdown buffers, so copy them first.
  (setq-local treesit-font-lock-settings (mapcar #'copy-sequence treesit-font-lock-settings))
  (treesit-font-lock-recompute-features nil '(error)))

;; Loaded over an earlier version, this one spares the Markdown buffers
;; that version set up the ranges updated at redisplay.
(dolist (buffer (buffer-list))
  (when (eq (buffer-local-value 'font-lock-fontify-syntactically-function buffer)
            #'opencode-fontify-markdown)
    (with-current-buffer buffer
      (opencode--lazy-treesit-ranges))))

(defun opencode-remap-markdown-headings ()
  "Show this buffer's Markdown headings in `opencode-heading', if asked to.
That is when `opencode-remap-headings' is set."
  (when opencode-remap-headings
    (dolist (face '(markdown-ts-heading-1 markdown-ts-heading-2 markdown-ts-heading-3
                    markdown-ts-heading-4 markdown-ts-heading-5 markdown-ts-heading-6
                    markdown-ts-setext-heading))
      (face-remap-add-relative face 'opencode-heading))))

(defun opencode-render-setup ()
  "Set up Markdown display and prompt protection in this session buffer."
  (opencode-markdown-setup)
  ;; Typed text inherits from the text before it, and redisplay never
  ;; fontifies hidden text, so text typed after hidden markup would stay
  ;; hidden; text typed after a kept display would take it on.
  (setq-local text-property-default-nonsticky
              (append '((invisible . t) (display . t) (opencode-display . t))
                      text-property-default-nonsticky))
  (setq-local comint-prompt-read-only t)
  (opencode-remap-markdown-headings)
  (opencode-undo-setup)
  (opencode-read-only-setup)
  (add-hook 'window-size-change-functions #'opencode--rerender-tables nil t))

;;;; Undo of the prompt only

(defvar-local opencode--undo-snapshot nil
  "List holding the undo list from before the output change in progress.")

(defun opencode--output-change-p (beg end)
  "Return non-nil when changing BEG..END rewrites output rather than the prompt.
Output is before the process mark, or inserted at it with
`inhibit-read-only', which every writer binds and typing never does."
  (when-let* ((process (get-buffer-process (current-buffer)))
              (pmark (marker-position (process-mark process))))
    (or (and (< beg pmark) (or inhibit-read-only (not (opencode--editable-change-p beg end))))
        (and inhibit-read-only (= beg end pmark)))))

(defun opencode--undo-shift (list from delta seen)
  "Shift positions at or after FROM by DELTA in undo LIST, in place.
SEEN holds the cells and records already shifted, which LIST may share."
  (cl-flet ((move (pos) (if (>= pos from) (+ pos delta) pos)))
    (while (and (consp list) (not (gethash list seen)))
      (puthash list t seen)
      (let ((elt (car list)))
        (cond
         ((integerp elt) (setcar list (move elt)))
         ((or (atom elt) (gethash elt seen)))
         (t
          (puthash elt t seen)
          (pcase elt
            (`(,(and (pred integerp) beg) . ,(and (pred integerp) end))
             (setcar elt (move beg))
             (setcdr elt (move end)))
            (`(,(pred stringp) . ,(and (pred integerp) pos))
             (setcdr elt (if (< pos 0) (- (move (- pos))) (move pos))))
            (`(nil ,_ ,_ ,(pred integerp) . ,(pred integerp))
             (let ((range (nthcdr 3 elt)))
               (setcar range (move (car range)))
               (setcdr range (move (cdr range)))))
            (`(apply ,(pred integerp) ,(pred integerp) ,(pred integerp) . ,_)
             (let ((range (nthcdr 2 elt)))
               (setcar range (move (car range)))
               (setcar (cdr range) (move (cadr range)))))))))
      (setq list (cdr list)))))

(defun opencode--undo-break-stale-run (seen)
  "End this buffer's undo run when its pending records escaped SEEN."
  (let ((head buffer-undo-list))
    (while (and (consp head) (null (car head)))
      (setq head (cdr head)))
    (let ((pending (gethash head undo-equiv-table)))
      (when (or (eq pending 'undo-in-region)
                (and (consp pending) (not (gethash pending seen))))
        (remhash head undo-equiv-table)))))

(defun opencode--undo-before-change (beg end)
  "Remember the undo list when BEG..END is about to change output."
  (setq opencode--undo-snapshot
        (and (listp buffer-undo-list)
             (opencode--output-change-p beg end)
             (list buffer-undo-list))))

(defun opencode--undo-fix (from delta)
  "Shift the prompt's undo records at or after FROM by DELTA."
  (unless (or (zerop delta) (not (consp buffer-undo-list)))
    (let ((seen (make-hash-table :test #'eq)))
      (opencode--undo-shift buffer-undo-list from delta seen)
      (opencode--undo-break-stale-run seen))))

(defun opencode--undo-after-change (beg end old-len)
  "Drop the records of the output change at BEG..END of OLD-LEN, shifting the prompt's."
  (when-let* ((snapshot opencode--undo-snapshot))
    (setq opencode--undo-snapshot nil
          buffer-undo-list (car snapshot))
    (opencode--undo-fix (+ beg old-len) (- end beg old-len))))

(defun opencode--call-without-undo (function)
  "Call FUNCTION, writing output that records no undo, then fix the prompt's records.
See `opencode-without-undo'."
  (let ((saved buffer-undo-list)
        (process (get-buffer-process (current-buffer)))
        (buffer (current-buffer)))
    (if (or (not (listp saved)) (not process))
        (funcall function)
      (let ((pmark (marker-position (process-mark process)))
            (input (- (point-max) (marker-position (process-mark process)))))
        (unwind-protect
            (let ((buffer-undo-list t))
              (funcall function))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              ;; The input kept its text, so its records only moved with
              ;; it; any other records would undo the wrong text.
              (setq buffer-undo-list
                    (and (= input (- (point-max) (opencode-pmark))) saved))
              (opencode--undo-fix pmark (- (opencode-pmark) pmark)))))))))

(defmacro opencode-without-undo (&rest body)
  "Run BODY, which writes output and leaves the input as it found it.
Each output change otherwise shifts every record of the prompt's undo
list, and replaying a transcript makes thousands: BODY records nothing,
and the prompt's records are shifted once afterwards, by how far the
input moved."
  (declare (indent 0) (debug t))
  `(opencode--call-without-undo (lambda () ,@body)))

(defun opencode--undo-forget-sent-input (&rest _)
  "Drop the undo history of a prompt that became part of the conversation."
  (when (listp buffer-undo-list)
    (setq buffer-undo-list nil)))

(defun opencode-undo-setup ()
  "Keep only prompt edits in this buffer's undo list.
The transcript is rewritten constantly (every streamed delta replaces a
summary), so recording output made undo walk into it and break block
overlays."
  (add-hook 'before-change-functions #'opencode--undo-before-change nil t)
  (add-hook 'after-change-functions #'opencode--undo-after-change nil t)
  (add-hook 'comint-input-filter-functions #'opencode--undo-forget-sent-input nil t))

;;;; The transcript, read-only

;; Everything before the process mark is the server's: the user reads,
;; selects and copies it, and types only in the input.  The transcript
;; carries the `opencode-transcript' property, which session buffers
;; read as `read-only' (`char-property-alias-alist'): text copied out of
;; them, by a package measuring it or into another buffer, is read-only
;; nowhere else, as text carrying `read-only' itself would be.  It is
;; front-sticky so that nothing is inserted within the transcript or
;; before it, and rear-nonsticky so that the input is typed right after
;; it and inherits nothing.  Every writer binds `inhibit-read-only'.

(defun opencode-protect (start end)
  "Make the transcript text from START to END read-only to the user.
It gets the `opencode-transcript' property, which session buffers read
as `read-only', front-sticky and rear-nonsticky, whatever stickiness
the text had for its other properties, which it keeps.  Text inserted
in front of it later is protected after Comint marks it as output (see
`opencode--protect-inserted').  The text the user edits in a result
stays editable (see `opencode-editable')."
  (if-let* ((editables (and (< start end) (opencode--editables-in start end))))
      (let ((pos start))
        (dolist (overlay editables)
          (opencode--protect-text pos (max pos (overlay-start overlay)))
          (setq pos (max pos (overlay-end overlay))))
        (opencode--protect-text pos end)
        (mapc #'opencode--editable-guard editables))
    (opencode--protect-text start end)))

(defun opencode--protect-text (start end)
  "Make the text from START to END read-only to the user, as `opencode-protect' does."
  (when (< start end)
    (with-silent-modifications
      (let ((pos start))
        (while (< pos end)
          (let ((next (next-single-property-change pos 'front-sticky nil end))
                (value (get-text-property pos 'front-sticky)))
            (unless (or (eq value t) (memq 'read-only value))
              (put-text-property pos next 'front-sticky (cons 'read-only value)))
            (setq pos next))))
      (let ((pos start))
        (while (< pos end)
          (let ((next (next-single-property-change pos 'rear-nonsticky nil end))
                (value (get-text-property pos 'rear-nonsticky)))
            (unless (or (eq value t)
                        (and (memq 'read-only value) (memq 'opencode-transcript value)))
              (put-text-property pos next 'rear-nonsticky
                                 (append (unless (memq 'read-only value) '(read-only))
                                         (unless (memq 'opencode-transcript value) '(opencode-transcript))
                                         value)))
            (setq pos next))))
      (let ((pos start))
        (while (< pos end)
          (let ((next (next-single-property-change pos 'insert-in-front-hooks nil end))
                (hooks (get-text-property pos 'insert-in-front-hooks)))
            (when (and (memq #'comint--mark-as-output hooks)
                       (not (memq #'opencode--protect-inserted hooks)))
              (put-text-property pos next 'insert-in-front-hooks
                                 (append hooks (list #'opencode--protect-inserted))))
            (setq pos next))))
      (put-text-property start end 'opencode-transcript t))))

(defun opencode--protect-inserted (beg end)
  "Make the text inserted from BEG to END in front of the transcript read-only.
Comint marks such text as output, its stickiness with it, after the
buffer's change hooks protected it: this one comes after Comint's.
Text the user types at the end of a text of a result the user edits
stays editable (see `opencode-editable')."
  (unless (opencode--editable-change-p beg end)
    (opencode-protect beg end)))

(defun opencode--protect-change (beg end old-length)
  "Make the text written from BEG to END in place of OLD-LENGTH characters read-only.
That is text written before the process mark, by writers binding
`inhibit-read-only': output written at the mark is protected as it is
written (see `opencode--output-filter'), input never.  A change of
properties alone, which keeps the text, keeps its protection."
  (when-let* (((/= old-length (- end beg)))
              (process (get-buffer-process (current-buffer)))
              (pmark (marker-position (process-mark process)))
              ((< beg pmark))
              ((not (opencode--editable-change-p beg end))))
    (opencode-protect beg (min end pmark))))

(defun opencode-protect-transcript ()
  "Make the whole transcript of this session buffer read-only to the user, at once."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (save-restriction
      (widen)
      (opencode-protect (point-min) (marker-position (process-mark process))))))

(defconst opencode--protect-slice 65536
  "Characters of a transcript an earlier version rendered protected at a time.")

(defun opencode--protect-from (marker)
  "Protect the transcript of MARKER's buffer from MARKER on, a slice at a time.
Each slice protects `opencode--protect-slice' characters and leaves the
rest to a timer, so that a long transcript blocks nothing for long."
  (when-let* ((buffer (marker-buffer marker)))
    (with-current-buffer buffer
      (with-demoted-errors "OpenCode: cannot make a transcript read-only: %S"
        (let* ((process (get-buffer-process buffer))
               (pmark (and process (marker-position (process-mark process))))
               (end (and pmark (min pmark (+ marker opencode--protect-slice)))))
          (if (not (and end (< marker end)))
              (set-marker marker nil)
            (save-restriction
              (widen)
              (opencode-protect marker end))
            (set-marker marker end)
            (run-at-time 0 nil #'opencode--protect-from marker)))))))

(defun opencode-read-only-upgrade ()
  "Make the transcript of a session buffer an earlier version rendered read-only.
What it writes from now on is protected as it is written, and what it
showed already a slice at a time, the first at once (see
`opencode--protect-from')."
  (unless (memq #'opencode--protect-change after-change-functions)
    (opencode-read-only-setup)
    (opencode--protect-from (copy-marker (point-min))))
  (opencode-editable-setup))

(defcustom opencode-transcript-quiet-commands
  '((self-insert-command . insert) (opencode-electric-slash . insert)
    (opencode-add-subagent . insert) (newline . insert) (open-line . insert)
    (electric-newline-and-maybe-indent . insert) (quoted-insert . insert)
    (insert-char . insert) (yank . insert) (clipboard-yank . insert)
    (yank-from-kill-ring . insert)
    (delete-char . forward) (delete-forward-char . forward)
    (delete-backward-char . backward) (backward-delete-char . backward)
    (backward-delete-char-untabify . backward))
  "Commands that do nothing in the transcript, rather than say it is read-only.
Each is (COMMAND . WHERE), WHERE telling what COMMAND changes: `insert'
inserts at point, `forward' deletes after point, `backward' before it.
Typing or holding a key in the transcript then changes nothing and
says nothing; other edits there signal that the text is read-only, and
killing copies it (see `kill-read-only-ok')."
  :type '(alist :key-type (symbol :tag "Command")
                :value-type (choice (const :tag "Inserts at point" insert)
                                    (const :tag "Deletes after point" forward)
                                    (const :tag "Deletes before point" backward)))
  :group 'opencode)

(defconst opencode--region-deleting-commands
  '(delete-forward-char delete-backward-char backward-delete-char-untabify)
  "Commands deleting the active region when the option `delete-active-region' says so.")

(defun opencode--transcript-edit-start ()
  "Return where the command about to run would change the buffer, or nil.
For a command of `opencode-transcript-quiet-commands', called before it
runs: the region's start when it would replace or delete the region,
else point, or the first character a backward deletion deletes."
  (when-let* ((where (alist-get this-command opencode-transcript-quiet-commands)))
    (let ((count (prefix-numeric-value prefix-arg)))
      (cond
       ((and (use-region-p)
             (or (and (bound-and-true-p delete-selection-mode)
                      (get this-command 'delete-selection))
                 (and delete-active-region (= count 1)
                      (memq this-command opencode--region-deleting-commands))))
        (region-beginning))
       ((eq where 'backward) (- (point) (max 1 count)))
       (t (point))))))

(defun opencode--quiet-transcript-edit ()
  "Have the edit about to run do nothing when it would change the transcript.
The command is replaced by `ignore', which says nothing.  For the
buffer's `pre-command-hook'."
  (when-let* ((process (get-buffer-process (current-buffer)))
              (start (opencode--transcript-edit-start))
              ((< start (marker-position (process-mark process))))
              ((not (opencode--editable-edit-p start))))
    (setq this-command #'ignore)))

(defun opencode-read-only-setup ()
  "Make this buffer's transcript read-only to the user, and quietly so.
Text written before the process mark becomes read-only, typing there
does nothing, and killing there copies.  Yanking text copied from the
transcript into the input leaves it editable."
  (unless (memq 'opencode-transcript (alist-get 'read-only char-property-alias-alist))
    (setq-local char-property-alias-alist
                (cons (cons 'read-only (cons 'opencode-transcript
                                             (alist-get 'read-only char-property-alias-alist)))
                      (assq-delete-all 'read-only (copy-alist char-property-alias-alist)))))
  (unless (assq 'opencode-transcript text-property-default-nonsticky)
    (setq-local text-property-default-nonsticky
                (cons '(opencode-transcript . t) text-property-default-nonsticky)))
  (unless (or (eq yank-excluded-properties t) (memq 'opencode-transcript yank-excluded-properties))
    (setq-local yank-excluded-properties (cons 'opencode-transcript yank-excluded-properties)))
  (add-hook 'after-change-functions #'opencode--protect-change nil t)
  (add-hook 'pre-command-hook #'opencode--quiet-transcript-edit nil t)
  (setq-local kill-read-only-ok t)
  (opencode-editable-setup))

;;;; Text the user edits in the transcript

;; A package may show text the user edits in place, in what a call
;; shows as its result (see `opencode-tool-result-functions'): a draft
;; its agent wrote, which the user corrects before it goes.  The rest
;; of the transcript stays read-only.  The package marks the text with
;; `opencode-editable'; once written, an overlay holds it, its text
;; unprotected, and the newline after it protected but not
;; front-sticky, so that the user types at its end but never joins it
;; to what follows.  The user's edits are the package's to keep: they
;; are handed to its :commit function as point leaves the text, after
;; `opencode-editable-commit-delay' seconds idle, before its block
;; closes and before the buffer is killed.  Until then the text is
;; dirty, and a block drawn again puts the user's text back in place of
;; the package's, by its :id, points staying where they were in it.

(defface opencode-editable
  '((t :inherit secondary-selection :extend t))
  "Face of the text the user edits in a result."
  :group 'opencode)

(defcustom opencode-editable-commit-delay 1.0
  "Seconds idle after which the user's edits of a text in a result are kept.
See `opencode-editable'."
  :type 'number
  :group 'opencode)

(defvar-keymap opencode-editable-map
  :doc "Keys of the text the user edits in a result, below the package's own."
  "RET" #'newline
  "<return>" #'newline)

(defvar-local opencode--editable-pending nil
  "The overlays of texts the user edited, whose edits are not kept yet.")

(defvar-local opencode--editable-timer nil
  "The idle timer keeping the user's edits of this buffer's texts, or nil.")

(defun opencode-editable (text &rest properties)
  "Return TEXT marked as text the user edits where a call's result shows it.
For a function of `opencode-tool-result-functions'.  The text returned
ends with a newline, which stays after the text whatever the user
does to it.  PROPERTIES are:

 :id      what names the text across drawings, compared with `equal':
          a block drawn again while the user's edits of the text are
          not kept puts them back in place of TEXT, and keeps the
          points in it where they were.
 :commit  a function called with the text, in the session buffer, to
          keep the user's edits: once point leaves the text, after
          `opencode-editable-commit-delay' seconds idle, before its
          block closes and before the buffer is killed.
 :editing a function called with t, in the session buffer, as the user
          begins to change the text, and with nil once the edits were
          given to :commit.
 :keymap  a keymap active over the text, before `opencode-editable-map'.
 :face    the face the text shows in, `opencode-editable' by default.

TEXT shows as written, never read as Markdown nor made links."
  (let ((spec (list :id (plist-get properties :id)
                    :commit (plist-get properties :commit)
                    :editing (plist-get properties :editing)
                    :keymap (plist-get properties :keymap)
                    :face (or (plist-get properties :face) 'opencode-editable))))
    (apply #'propertize (concat text "\n") (opencode--editable-properties spec))))

(defun opencode--editable-properties (spec)
  "Return the text properties of the text the user edits, of SPEC."
  (list 'opencode-editable spec 'opencode-fontify 'verbatim 'opencode-no-links t))

(defun opencode--editable-p (overlay)
  "Return non-nil when OVERLAY holds text the user edits."
  (and (overlay-get overlay 'opencode-editable) (overlay-buffer overlay) t))

(defun opencode--editables-in (start end)
  "Return the overlays of the texts the user edits from START to END, in order."
  (sort (seq-filter (lambda (overlay)
                      (and (opencode--editable-p overlay)
                           (<= start (overlay-start overlay)) (<= (overlay-end overlay) end)))
                    (overlays-in start end))
        :key #'overlay-start))

(defun opencode-editable-at (position)
  "Return the overlay of the text the user edits at POSITION, or nil.
POSITION is in it from its start to its end, both included."
  (seq-find (lambda (overlay)
              (and (opencode--editable-p overlay)
                   (<= (overlay-start overlay) position (overlay-end overlay))))
            (overlays-in (max (point-min) (1- position)) (min (point-max) (1+ position)))))

(defun opencode-editable-find (id)
  "Return the overlay of the text the user edits named ID in this buffer, or nil."
  (seq-find (lambda (overlay) (equal (opencode-editable-id overlay) id))
            (opencode--editables-in (point-min) (point-max))))

(defun opencode-editable-id (overlay)
  "Return the :id of the text OVERLAY holds."
  (plist-get (overlay-get overlay 'opencode-editable) :id))

(defun opencode-editable-text (overlay)
  "Return the text OVERLAY holds, as the user left it."
  (buffer-substring-no-properties (overlay-start overlay) (overlay-end overlay)))

(defun opencode-editable-dirty-p (overlay)
  "Return non-nil when the user's edits of OVERLAY's text are not kept yet."
  (overlay-get overlay 'opencode-editable-dirty))

(defun opencode--editable-change-p (beg end)
  "Return non-nil when changing BEG..END changes the text of one overlay the user edits."
  (and (seq-find (lambda (overlay) (<= (overlay-start overlay) beg end (overlay-end overlay)))
                 (seq-filter #'opencode--editable-p
                             (overlays-in (max (point-min) (1- beg)) (min (point-max) (1+ end)))))
       t))

(defun opencode--editable-edit-p (start)
  "Return non-nil when an edit beginning at START edits a text the user edits."
  (and (opencode-editable-at start) t))

(defun opencode--editable-guard (overlay)
  "Let the user type at the end of OVERLAY's text, but not delete the newline after it.
That newline keeps its read-only protection, without its front-stickiness."
  (let ((pos (overlay-end overlay)))
    (when (< pos (point-max))
      (let ((sticky (get-text-property pos 'front-sticky)))
        (when (or (eq sticky t) (memq 'read-only sticky))
          (with-silent-modifications
            (put-text-property pos (1+ pos) 'front-sticky
                               (and (listp sticky) (remq 'read-only sticky)))))))))

(defun opencode-make-editables (start end)
  "Make the texts `opencode-editable' marked from START to END editable by the user.
Return their overlays, in order."
  (let ((pos start)
        (made nil))
    (while (and (< pos end) (setq pos (text-property-not-all pos end 'opencode-editable nil)))
      (let* ((spec (get-text-property pos 'opencode-editable))
             (stop (next-single-property-change pos 'opencode-editable nil end))
             (text-end (max pos (1- stop)))
             (overlay (make-overlay pos text-end nil nil t)))
        (overlay-put overlay 'opencode-editable spec)
        (overlay-put overlay 'face (plist-get spec :face))
        (overlay-put overlay 'priority 3)
        (overlay-put overlay 'keymap (if-let* ((keymap (plist-get spec :keymap)))
                                         (make-composed-keymap keymap opencode-editable-map)
                                       opencode-editable-map))
        (with-silent-modifications
          (remove-list-of-text-properties pos text-end '(opencode-transcript)))
        (opencode--editable-guard overlay)
        (push overlay made)
        (setq pos stop)))
    (nreverse made)))

(defun opencode-delete-editables (start end)
  "Delete the overlays of the texts the user edits from START to END, whose text goes.
An overlay emptied would take the text written in its place: it does
not evaporate, as the user may empty a text to write it anew."
  (dolist (overlay (opencode--editables-in start end))
    (setq opencode--editable-pending (delq overlay opencode--editable-pending))
    (delete-overlay overlay)))

(defun opencode--editable-call (spec key &rest arguments)
  "Call the function SPEC has as KEY with ARGUMENTS, reporting its failure."
  (when-let* ((function (plist-get spec key)))
    (with-demoted-errors "OpenCode: an edited text's function failed: %S"
      (apply function arguments))))

(defun opencode--editable-mark-dirty (overlay)
  "Note that the user edited OVERLAY's text, and keep the edits later."
  (unless (opencode-editable-dirty-p overlay)
    (overlay-put overlay 'opencode-editable-dirty t)
    (opencode--editable-call (overlay-get overlay 'opencode-editable) :editing t))
  (cl-pushnew overlay opencode--editable-pending)
  (when (timerp opencode--editable-timer)
    (cancel-timer opencode--editable-timer))
  (setq opencode--editable-timer
        (run-with-idle-timer opencode-editable-commit-delay nil
                             #'opencode--editable-idle (current-buffer))))

(defun opencode--editable-changed (beg end _old-length)
  "Note the user's change of BEG..END in a text the user edits.
The text typed takes the text's properties, so that it shows and
behaves as the rest.  For the buffer's `after-change-functions'."
  (unless inhibit-read-only
    (when-let* ((overlay (opencode-editable-at beg))
                ((<= end (overlay-end overlay))))
      (when (< beg end)
        (with-silent-modifications
          (remove-list-of-text-properties beg end '(opencode-transcript read-only))
          (add-text-properties beg end (opencode--editable-properties
                                        (overlay-get overlay 'opencode-editable)))))
      (opencode--editable-mark-dirty overlay))))

(defun opencode-editable-commit (&optional overlay)
  "Give the user's edits of OVERLAY's text, or of every text of this buffer, to their package.
Only edits not kept yet; see `opencode-editable'."
  (let ((overlays (if overlay (list overlay) opencode--editable-pending)))
    (setq opencode--editable-pending (seq-difference opencode--editable-pending overlays #'eq))
    (when (and (null opencode--editable-pending) (timerp opencode--editable-timer))
      (cancel-timer opencode--editable-timer)
      (setq opencode--editable-timer nil))
    (dolist (overlay overlays)
      (when (and (overlay-buffer overlay) (opencode-editable-dirty-p overlay))
        (overlay-put overlay 'opencode-editable-dirty nil)
        (let ((spec (overlay-get overlay 'opencode-editable)))
          (opencode--editable-call spec :commit (opencode-editable-text overlay))
          (opencode--editable-call spec :editing nil))))))

(defun opencode-editables-commit-in (start end)
  "Give the user's edits of the texts from START to END to their packages."
  (dolist (overlay (opencode--editables-in start end))
    (when (opencode-editable-dirty-p overlay)
      (opencode-editable-commit overlay))))

(defun opencode--editable-idle (buffer)
  "Keep the user's edits of BUFFER's texts, Emacs being idle."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq opencode--editable-timer nil)
      (opencode-editable-commit))))

(defun opencode--editable-left ()
  "Keep the user's edits of the texts point left.  For `post-command-hook'."
  (when opencode--editable-pending
    (let ((here (opencode-editable-at (point))))
      (dolist (overlay opencode--editable-pending)
        (unless (eq overlay here)
          (opencode-editable-commit overlay))))))

(defun opencode--editable-kill ()
  "Keep the user's edits of this buffer's texts, the buffer being killed."
  (opencode-editable-commit))

(defun opencode-editables-save (start end)
  "Return what to put back of the texts the user edits from START to END once drawn again.
For each text with an :id, (ID TEXT DIRTY OFFSETS SPEC): TEXT the
user's, DIRTY when its edits are not kept yet, OFFSETS where points are
in it, each (WINDOW . OFFSET), WINDOW nil for the buffer's point, and
SPEC its specification.  See `opencode-editables-restore'."
  (seq-keep
   (lambda (overlay)
     (when-let* ((id (opencode-editable-id overlay)))
       (let* ((start (overlay-start overlay))
              (end (overlay-end overlay))
              (offsets (delq nil (cons (and (<= start (point) end) (cons nil (- (point) start)))
                                       (mapcar (lambda (window)
                                                 (let ((point (window-point window)))
                                                   (and (<= start point end) (cons window (- point start)))))
                                               (get-buffer-window-list nil nil t))))))
         (when (or offsets (opencode-editable-dirty-p overlay))
           (setq opencode--editable-pending (delq overlay opencode--editable-pending))
           (list id (opencode-editable-text overlay) (opencode-editable-dirty-p overlay) offsets
                 (overlay-get overlay 'opencode-editable))))))
   (opencode--editables-in start end)))

(defun opencode-editables-restore (saved start end)
  "Put back SAVED, of `opencode-editables-save', in the texts the user edits from START to END.
A text drawn again with the same :id gets the user's edits not kept
yet, and the points that were in it.  The edits of a text no longer
drawn are given to its package now."
  (let ((found nil))
    (dolist (overlay (opencode--editables-in start end))
      (when-let* ((entry (assoc (opencode-editable-id overlay) saved)))
        (push (car entry) found)
        (pcase-let ((`(,_ ,text ,dirty ,offsets ,_) entry))
          (when dirty
            (let ((inhibit-read-only t)
                  (from (overlay-start overlay)))
              (save-excursion
                (goto-char from)
                (delete-region from (overlay-end overlay))
                (insert (apply #'propertize text (opencode--editable-properties
                                                  (overlay-get overlay 'opencode-editable)))))
              (move-overlay overlay from (+ from (length text)))
              (opencode--editable-guard overlay)
              (opencode--editable-mark-dirty overlay)))
          (pcase-dolist (`(,window . ,offset) offsets)
            (let ((position (min (+ (overlay-start overlay) offset) (overlay-end overlay))))
              (if (null window)
                  (goto-char position)
                (when (and (window-live-p window) (eq (window-buffer window) (current-buffer)))
                  (set-window-point window position))))))))
    (pcase-dolist (`(,id ,text ,dirty ,_ ,spec) saved)
      (when (and dirty (not (member id found)))
        (opencode--editable-call spec :commit text)
        (opencode--editable-call spec :editing nil)))))

(defun opencode-editable-setup ()
  "Let the user edit the texts packages mark editable in this buffer's results.
See `opencode-editable'."
  (add-hook 'after-change-functions #'opencode--editable-changed nil t)
  (add-hook 'post-command-hook #'opencode--editable-left nil t)
  (add-hook 'kill-buffer-hook #'opencode--editable-kill nil t))

;;;; Tables

(defun opencode-output-properties (position)
  "Return the Comint output properties at POSITION as a plist."
  (cl-loop for property in '(field read-only insert-in-front-hooks
                                   inhibit-line-move-field-capture front-sticky)
           for value = (get-text-property position property)
           when value append (list property value)))

(defvar opencode--table-buffer nil
  "Buffer in `markdown-ts-mode' where tables are aligned, set up once.")

(defun opencode--table-buffer ()
  "Return the buffer tables are aligned in, setting it up the first time.
Setting up `markdown-ts-mode' looks up every grammar it may use, which
costs tens of milliseconds: setting up a buffer for each table made
writing a transcript with tables slow."
  (unless (buffer-live-p opencode--table-buffer)
    (setq opencode--table-buffer (generate-new-buffer " *opencode-table*" t))
    (with-current-buffer opencode--table-buffer
      ;; Context modes start timers that would run in the session later.
      (let ((markdown-ts-enable-table-mode nil)
            (markdown-ts-enable-code-block-context-mode nil))
        (delay-mode-hooks (markdown-ts-mode)))))
  opencode--table-buffer)

(defun opencode-align-markdown-table (beg end)
  "Align the completed Markdown table between BEG and END in place.
markdown-ts aligns it in an isolated buffer and only the changed text is
applied back, so properties and markers on unchanged text survive."
  (let ((source (current-buffer))
        (text (buffer-substring-no-properties beg end))
        (output-properties (opencode-output-properties beg))
        (inhibit-read-only t))
    (save-excursion
      (with-current-buffer (opencode--table-buffer)
        (erase-buffer)
        (insert text)
        (goto-char (point-min))
        ;; Entered anew, the table counts as changed, which alignment needs.
        (markdown-ts-in-table-mode -1)
        (markdown-ts-in-table-mode 1)
        (markdown-ts-table-align-table t)
        ;; Alignment always ends with a newline; keep an unterminated table so.
        (unless (string-suffix-p "\n" text)
          (when (eq (char-before (point-max)) ?\n)
            (delete-region (1- (point-max)) (point-max))))
        (let ((aligned (current-buffer)))
          (with-current-buffer source
            (save-restriction
              (narrow-to-region beg end)
              (replace-region-contents (point-min) (point-max) aligned)
              ;; New padding also needs Comint's output field and protection.
              (when output-properties
                (let ((pos (point-min)))
                  (while (< pos (point-max))
                    (let ((next (next-single-property-change pos 'field nil (point-max))))
                      (unless (get-text-property pos 'field)
                        (add-text-properties pos next output-properties))
                      (setq pos next)))))
              (opencode-protect (point-min) (point-max))
              (opencode-buttonize (point-min) (point-max) t))))))))

(defun opencode--table-free-p (finished)
  "Return non-nil when the text the next table scan covers holds no pipe.
FINISHED is as for `opencode-align-finished-tables'.  A pipe table needs
one, and scanning parses the transcript, whose cost grows with it, so
the scan is skipped: the scan marker is left where it would leave it."
  (let* ((inhibit-field-text-motion t)
         (start (marker-position opencode--table-scan-marker))
         (pmark (opencode-pmark))
         (end (if finished pmark (save-excursion (goto-char pmark) (line-beginning-position)))))
    (when (or (>= start end)
              (not (save-excursion (goto-char start) (search-forward "|" end t))))
      (if finished
          (progn (set-marker opencode--table-scan-marker nil)
                 (setq opencode--table-scan-marker nil))
        (set-marker opencode--table-scan-marker
                    (max start (save-excursion (goto-char end) (line-beginning-position 0)))))
      t)))

(defun opencode-align-finished-tables (&optional finished)
  "Render the tables of the current text block whose end has arrived.
A table is complete once a later complete line follows it; FINISHED
means the block ended, so a table at its end is complete too.  One line
of context is kept for a header whose delimiter row has yet to arrive.
A table ending the output may grow at the process mark, which then
moves past it with the points following output."
  (when (and opencode--table-scan-marker
             (not (opencode--table-free-p finished)))
    (opencode-keeping-followers
      (save-excursion
        (save-restriction
          ;; Pending input is not part of the assistant's Markdown.
          (narrow-to-region (point-min) (opencode-pmark))
          (let* ((inhibit-field-text-motion t)
                 (limit (copy-marker (opencode-pmark)))
                 (complete-end (copy-marker (if finished
                                                limit
                                              (goto-char limit)
                                              (line-beginning-position))))
                 waiting)
            (unwind-protect
                (progn
                  (goto-char opencode--table-scan-marker)
                  (while (and (< (point) complete-end) (not waiting))
                    (let ((node (treesit-node-at (point) 'markdown)))
                      (while (and node (not (equal (treesit-node-type node) "pipe_table")))
                        (setq node (treesit-node-parent node)))
                      ;; At whitespace the node can be the table before point.
                      (if (and node (< (point) (treesit-node-end node)))
                          (let ((beg (treesit-node-start node))
                                (end (treesit-node-end node)))
                            (if (and (<= end limit)
                                     (or finished
                                         (< (save-excursion
                                              (goto-char end)
                                              (if (bolp) (point) (line-beginning-position 2)))
                                            complete-end)))
                                (let ((next (copy-marker end t))
                                      (output-end (= end (opencode-pmark))))
                                  (unwind-protect
                                      (progn
                                        (let ((inhibit-read-only t))
                                          (funcall opencode-render-table-function beg end))
                                        ;; What aligning appends to a table ending the output is output too.
                                        (when output-end
                                          (opencode-move-pmark next))
                                        (goto-char next)
                                        (set-marker opencode--table-scan-marker next))
                                    (set-marker next nil)))
                              (set-marker opencode--table-scan-marker beg)
                              (setq waiting t)))
                        (set-marker opencode--table-scan-marker (point))
                        (forward-line 1))))
                  (when finished
                    (set-marker opencode--table-scan-marker nil)
                    (setq opencode--table-scan-marker nil)))
              (set-marker limit nil)
              (set-marker complete-end nil))))))))

(defun opencode-render-tables-between (start end)
  "Render the Markdown tables written between START and END; return the new END.
For text written inside a rendered transcript, as an expanded block's
is (see `opencode-insert-output-at'), which the scan of an answer as it
streams never reaches.  A table is a run of lines starting with a pipe,
the second its delimiter row: found by its lines rather than by the
parser, for which a table goes on over the lines of whatever follows the
text, as a block's summary.  Each is given to
`opencode-render-table-function'.  The stream's markers at END, the
process mark among them, stay after what rendering writes, and so do the
points following output."
  (let* ((process (get-buffer-process (current-buffer)))
         (stop (copy-marker end t))
         (markers (seq-filter
                   (lambda (marker)
                     (and (markerp marker)
                          (eq (marker-buffer marker) (current-buffer))
                          (= end (marker-position marker))))
                   (list (and process (process-mark process))
                         opencode-last-response-start
                         opencode--table-scan-marker
                         opencode-synced-end)))
         (inhibit-read-only t)
         (inhibit-field-text-motion t))
    (unwind-protect
        (opencode-keeping-followers
          (save-excursion
            (goto-char start)
            (while (< (point) stop)
              (if (and (looking-at-p "[ \t]*|")
                       ;; Text the user edits shows as written.
                       (not (get-text-property (point) 'opencode-editable))
                       (save-excursion
                         (forward-line 1)
                         (and (< (point) stop) (looking-at-p "[ \t]*|?[ \t]*:?-+[ \t]*[|:]"))))
                  (let ((table-start (point))
                        (next (make-marker)))
                    (while (and (< (point) stop) (looking-at-p "[ \t]*|")
                                (not (get-text-property (point) 'opencode-editable)))
                      (forward-line 1))
                    (set-marker next (min (point) stop))
                    (set-marker-insertion-type next t)
                    (unwind-protect
                        (progn
                          (funcall opencode-render-table-function table-start (marker-position next))
                          (goto-char next))
                      (set-marker next nil)))
                (forward-line 1))))
          (dolist (marker markers)
            (if (and process (eq marker (process-mark process)))
                (opencode-move-pmark (marker-position stop))
              (set-marker marker stop)))
          (marker-position stop))
      (set-marker stop nil))))

(defun opencode-call-keeping-extents (function)
  "Call FUNCTION, which may write text anew, keeping the overlays that hold it.
Those whose property `opencode-keep-extent' is non-nil, as the overlay
of a block's expansion.  A table laid out again is deleted and written
anew where it began.  An overlay that began or ended with it, made to
leave out what is inserted at its ends, would leave the new table out,
and, emptied, evaporate: its block would no longer know its expansion,
which then stays when the block closes and shows twice when it opens.
Each such overlay covers afterwards what was written between its ends,
which must begin after and end before any other text written anew."
  (let ((kept (seq-keep
               (lambda (overlay)
                 (when (overlay-get overlay 'opencode-keep-extent)
                   (prog1 (list overlay
                                (copy-marker (overlay-start overlay))
                                (copy-marker (overlay-end overlay) t)
                                (overlay-get overlay 'evaporate))
                     (overlay-put overlay 'evaporate nil))))
               (overlays-in (point-min) (point-max)))))
    (unwind-protect
        (funcall function)
      (pcase-dolist (`(,overlay ,start ,end ,evaporate) kept)
        (when (overlay-buffer overlay)
          (move-overlay overlay start end)
          (overlay-put overlay 'evaporate evaporate))
        (set-marker start nil)
        (set-marker end nil)))))

(defvar opencode-tables-reflowed-hook nil
  "Normal hook run in a session buffer once its rendered tables were laid out again.
For what is placed by where a table ends, as the overlay hiding the
blocks of a group is.")

(defun opencode--rerender-tables (&rest _)
  "Reflow rendered tables after a window resize, keeping the stream markers.
Markers are restored by their distance from the end of the buffer, which
a change before them does not alter, and so are the points following
output.  The expansions of blocks keep the tables they hold (see
`opencode-call-keeping-extents'), and `opencode-tables-reflowed-hook'
runs once they are laid out."
  (when opencode-rerender-tables-function
    (let* ((process (get-buffer-process (current-buffer)))
           (markers (delq nil (list (and process (process-mark process))
                                    opencode--table-scan-marker)))
           (distances (mapcar (lambda (marker) (- (point-max) marker)) markers)))
      (opencode-keeping-followers
        (let ((inhibit-read-only t))
          (opencode-call-keeping-extents opencode-rerender-tables-function)
          (run-hooks 'opencode-tables-reflowed-hook)))
      (cl-mapc (lambda (marker distance)
                 (if (and process (eq marker (process-mark process)))
                     (opencode-move-pmark (- (point-max) distance))
                   (set-marker marker (- (point-max) distance))))
               markers distances))))

(provide 'opencode-render)
;;; opencode-render.el ends here
