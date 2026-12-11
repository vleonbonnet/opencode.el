;;; opencode-groups-test.el --- Tests of block boxes and groups of earlier turns  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; A block's summary takes the mouse on its box only, which keeps its
;; look and its width under the mouse.  Once a later prompt is sent, the
;; runs of blocks of earlier turns collapse into groups: live, on a
;; reload and on a catch-up alike, the current turn and blocks waiting
;; on the user never, points hidden going to the group's summary.

;;; Code:

(require 'opencode-test-helpers)

(defun opencode-test-group-tool (id name status &optional input)
  "Return the content of tool call ID of NAME in STATUS, called with INPUT."
  `((type . "tool") (id . ,id) (name . ,name)
    (state (status . ,status) (input . ,(or input '((command . "make check"))))
           (content ((type . "text") (text . "ok")))
           ,@(when (equal status "error") '((error (type . "") (message . "boom")))))))

(defun opencode-test-group-turn (n &optional blocks)
  "Return the messages of turn N: a prompt, a step of BLOCKS tool calls then text, its end.
BLOCKS defaults to three: reasoning, a file read and a shell command."
  (list (opencode-test-prompt (format "msg_g%02du" n) (format "Question %d" n))
        (apply #'opencode-test-step (format "msg_g%02da" n)
               (append (if blocks
                           (mapcar (lambda (index)
                                     (opencode-test-group-tool (format "call_g%02d_%d" n index) "shell" "completed"))
                                   (number-sequence 1 blocks))
                         (list `((type . "reasoning") (text . ,(format "Thinking about %d." n)))
                               (opencode-test-group-tool (format "call_g%02dr" n) "read" "completed"
                                                         '((path . "README.md")))
                               (opencode-test-group-tool (format "call_g%02ds" n) "shell" "error")))
                       (list `((type . "text") (text . ,(format "Answer %d." n))))))
        (opencode-test-idle (format "msg_g%02di" n))))

(defun opencode-test-visible-text ()
  "Return the text of the current buffer that shows, hidden text left out.
That is invisible text, and text an overlay hides otherwise, such as
the prompt string before each prompt (see `opencode--hidden-p')."
  (let ((parts nil)
        (pos (point-min)))
    (while (< pos (point-max))
      (let ((next (next-char-property-change pos)))
        (unless (or (invisible-p pos) (opencode--hidden-p pos))
          (push (buffer-substring-no-properties pos next) parts))
        (setq pos next)))
    (string-trim-right (apply #'concat (nreverse parts)))))

(defun opencode-test-groups ()
  "Return the groups of the current buffer, in order, as (SUMMARY MEMBERS EXPANDED)."
  (mapcar (lambda (overlay)
            (list (buffer-substring-no-properties (overlay-start overlay) (1- (overlay-end overlay)))
                  (length (plist-get (opencode-block-data overlay) :members))
                  (and (overlay-get overlay 'opencode-expanded) t)))
          (sort (seq-filter (lambda (overlay) (and (overlay-get overlay 'opencode-collapsible)
                                                   (opencode-group-p overlay)))
                            (overlays-in (point-min) (point-max)))
                :key #'overlay-start)))

(defun opencode-test-group-at (text)
  "Return the group overlay whose summary holds TEXT, the first in the buffer."
  (opencode-collapsible-at (opencode-test-find text)))

(defun opencode-test-fresh-look (id)
  "Return (TEXT VISIBLE GROUPS) of a buffer opened afresh on session ID, and kill it."
  (let ((buffer (gethash id opencode-session-buffers)))
    (with-current-buffer buffer
      (rename-buffer "opencode-test-old" t)
      (remhash id opencode-session-buffers))
    (let ((fresh (opencode-test-open id)))
      (prog1 (with-current-buffer fresh
               (list (opencode-test-text fresh) (opencode-test-visible-text) (opencode-test-groups)))
        (kill-buffer fresh)
        (puthash id buffer opencode-session-buffers)))))

(defun opencode-test-look ()
  "Return (TEXT VISIBLE GROUPS) of the current buffer."
  (list (opencode-test-text (current-buffer)) (opencode-test-visible-text) (opencode-test-groups)))

;;;; The box

(defun opencode-test-summary-runs (overlay)
  "Return the (START END PROPERTY-VALUES) runs of OVERLAY's summary line.
PROPERTY-VALUES holds the `mouse-face' and `opencode-box' there."
  (let ((pos (overlay-start overlay))
        (end (1- (overlay-end overlay)))
        (runs nil))
    (while (< pos end)
      (let ((next (min (next-single-property-change pos 'mouse-face nil end)
                       (next-single-property-change pos 'opencode-box nil end))))
        (push (list pos next (get-text-property pos 'mouse-face) (get-text-property pos 'opencode-box)) runs)
        (setq pos next)))
    (nreverse runs)))

(ert-deftest opencode-test-group-box-alone-takes-the-mouse ()
  "Only a summary's box has a mouse face, one for icon and label, the icon's own face."
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (with-current-buffer (opencode-test-open (opencode-test-session))
      (font-lock-ensure)
      (dolist (overlay (list (opencode-block "call_g01r") (opencode-block "call_g01s")
                             (opencode-block (opencode-reasoning-key "msg_g01a" 0))))
        (should-not (overlay-get overlay 'mouse-face))
        (should-not (overlay-get overlay 'help-echo))
        (let* ((runs (opencode-test-summary-runs overlay))
               (boxed (seq-filter (lambda (run) (nth 3 run)) runs)))
          ;; The box starts the line, and nothing else has a mouse face.
          (should (= (car (car boxed)) (overlay-start overlay)))
          (should (seq-every-p (lambda (run) (eq (and (nth 2 run) t) (and (nth 3 run) t))) runs))
          (should (seq-every-p (lambda (run) (null (get-text-property (car run) 'help-echo))) runs))
          ;; One object, so that the box highlights as one.
          (should (= (length (seq-uniq (mapcar (lambda (run) (nth 2 run)) boxed) #'eq)) 1))
          (let ((icon-face (get-text-property (overlay-start overlay) 'font-lock-face))
                (mouse-face (nth 2 (car boxed))))
            (should (equal mouse-face icon-face))
            ;; The label keeps its box and slant under the mouse.
            (let ((label-face (get-text-property (car (car (last boxed))) 'font-lock-face)))
              (should (equal (plist-get mouse-face :box) (plist-get label-face :box)))
              (should (eq (plist-get mouse-face :slant) (plist-get label-face :slant)))))))
      ;; A failed call's box hovers in its own color.
      (should (equal (plist-get (get-text-property (overlay-start (opencode-block "call_g01s")) 'mouse-face)
                                :foreground)
                     (face-foreground 'error nil t))))))

(ert-deftest opencode-test-group-click-on-box-only ()
  "A click on a summary's box toggles its block; elsewhere on the line, it runs the global click."
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (let ((buffer (opencode-test-open (opencode-test-session)))
          (clicked nil))
      (with-current-buffer buffer
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (let* ((overlay (opencode-block "call_g01r"))
                 (global-map (make-sparse-keymap)))
            (keymap-set global-map "<mouse-1>" (lambda (event) (interactive "e") (push event clicked)))
            (cl-flet ((click (position)
                        (opencode-mouse-toggle-block
                         (list 'mouse-1 (list (selected-window) position '(0 . 0) 0 nil position
                                              nil nil nil nil)))))
              (should (eq (lookup-key (overlay-get overlay 'keymap) [mouse-1]) 'opencode-mouse-toggle-block))
              (click (opencode-test-find "README.md"))
              (should-not (overlay-get overlay 'opencode-expanded))
              (should (= (length clicked) 1))
              (click (1+ (overlay-start overlay)))
              (should (overlay-get overlay 'opencode-expanded))
              (click (opencode-test-find " read "))
              (should-not (overlay-get overlay 'opencode-expanded))
              (should (= (length clicked) 1))
              ;; TAB stays on the whole line; RET quotes it, as on any line.
              (goto-char (opencode-test-find "README.md"))
              (should (eq (key-binding (kbd "TAB")) 'opencode-toggle-block))
              (should (eq (key-binding (kbd "RET")) 'opencode-send-input)))))))))

(defun opencode-test-pixel-positions (buffer start end)
  "Return the x pixel positions of the characters of BUFFER from START to END.
BUFFER shows in the selected window, whose start is START."
  (set-window-buffer (selected-window) buffer)
  (with-current-buffer buffer
    (set-window-start (selected-window) start t)
    (redisplay t)
    (mapcar (lambda (position) (car (posn-x-y (posn-at-point position))))
            (number-sequence start end))))

(defun opencode-test-hovered-copy (overlay)
  "Return a buffer drawing OVERLAY's summary line as Emacs draws it under the mouse.
The text with a `mouse-face' shows in it alone, as the display does,
which merges no face of the text under it."
  (let* ((start (overlay-start overlay))
         (line (buffer-substring start (1- (overlay-end overlay))))
         (remapping face-remapping-alist)
         (copy (generate-new-buffer " *opencode hovered*")))
    (with-current-buffer copy
      (setq-local face-remapping-alist remapping)
      (insert line)
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let ((next (next-single-property-change pos 'font-lock-face nil (point-max))))
            (put-text-property pos next 'face (get-text-property pos 'font-lock-face))
            (setq pos next)))
        (setq pos (point-min))
        (while (< pos (point-max))
          (let ((next (next-single-property-change pos 'mouse-face nil (point-max))))
            (when-let* ((mouse-face (get-text-property pos 'mouse-face)))
              (put-text-property pos next 'face mouse-face))
            (setq pos next)))))
    copy))

(defun opencode-test-plain-copy (overlay)
  "Return a buffer drawing OVERLAY's summary line as Emacs draws it without the mouse."
  (let ((line (buffer-substring (overlay-start overlay) (1- (overlay-end overlay))))
        (remapping face-remapping-alist)
        (copy (generate-new-buffer " *opencode plain*")))
    (with-current-buffer copy
      (setq-local face-remapping-alist remapping)
      (insert line)
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (let ((next (next-single-property-change pos 'font-lock-face nil (point-max))))
            (put-text-property pos next 'face (get-text-property pos 'font-lock-face))
            (setq pos next)))))
    copy))

(ert-deftest opencode-test-group-hover-keeps-widths ()
  "Under the mouse, a summary's box keeps every glyph where it was, its box drawn still.
Run in a graphical Emacs, with the user's font and theme when given."
  :tags '(gui)
  (skip-unless (display-graphic-p))
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (let ((buffer (opencode-test-open (opencode-test-session))))
      (with-current-buffer buffer
        (save-window-excursion
          (dolist (overlay (list (opencode-block "call_g01r") (opencode-block "call_g01s")
                                 (opencode-block (opencode-reasoning-key "msg_g01a" 0))))
            (let ((plain (opencode-test-plain-copy overlay))
                  (hovered (opencode-test-hovered-copy overlay))
                  ;; As the summary drew before: the line's mouse face
                  ;; replaced the box's faces.
                  (former (opencode-test-plain-copy overlay)))
              (unwind-protect
                  (progn
                    (with-current-buffer former
                      (put-text-property (point-min) (point-max) 'face 'highlight))
                    (let ((end (with-current-buffer plain (point-max))))
                      (should (equal (opencode-test-pixel-positions plain 1 end)
                                     (opencode-test-pixel-positions hovered 1 end)))
                      ;; The test tells the two looks apart.
                      (should-not (equal (opencode-test-pixel-positions plain 1 end)
                                         (opencode-test-pixel-positions former 1 end))))
                    ;; The label, after the icon's three characters, keeps its box.
                    (with-current-buffer hovered
                      (should (plist-get (get-text-property 5 'face) :box))))
                (mapc #'kill-buffer (list plain hovered former))))))))))

(ert-deftest opencode-test-group-arrow-click-on-box ()
  "A click on a summary's arrow lands on its box, and so toggles the block."
  :tags '(gui)
  (skip-unless (display-graphic-p))
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (let ((buffer (opencode-test-open (opencode-test-session))))
      (with-current-buffer buffer
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (let ((overlay (opencode-block "call_g01r")))
            (set-window-start (selected-window) (point-min) t)
            (redisplay t)
            (let* ((y (cdr (posn-x-y (posn-at-point (overlay-start overlay)))))
                   (posn (posn-at-x-y 2 y)))
              ;; The arrow is the overlay's string, shown at its start.
              (should (equal (car (posn-string posn)) (overlay-get overlay 'before-string)))
              (should (= (posn-point posn) (overlay-start overlay)))
              (opencode-mouse-toggle-block (list 'mouse-1 posn))
              (should (overlay-get overlay 'opencode-expanded)))))))))

;;;; Groups

(ert-deftest opencode-test-group-reload-groups-earlier-turns ()
  "Opened, a session groups the runs of its earlier turns, never the current one."
  (opencode-test-with-transcript (append (opencode-test-group-turn 1) (opencode-test-group-turn 2)
                                         (opencode-test-group-turn 3))
    (with-current-buffer (opencode-test-open (opencode-test-session))
      (should (equal (opencode-test-groups)
                     '((" 󰌨  3 blocks  1 thinking · 1 read · 1 shell · 1 failed" 3 nil)
                       (" 󰌨  3 blocks  1 thinking · 1 read · 1 shell · 1 failed" 3 nil))))
      (let ((visible (opencode-test-visible-text)))
        ;; Earlier turns show their answers between groups.
        (should (string-search "Question 1\n\n 󰌨  3 blocks" visible))
        (should (string-search "1 failed\n\nAnswer 1." visible))
        (should-not (string-search "Thinking about 1." visible))
        (should-not (string-search "Thinking about 2." visible))
        ;; The current turn shows each of its blocks.
        (should (string-search "Thinking about 3." visible))
        (should (= (cl-count ?\n (opencode-test-text (current-buffer)))
                   (+ 2 (cl-count ?\n (opencode-test-visible-text)) 6)))))))

(ert-deftest opencode-test-group-single-block-stays ()
  "A run of one block of an earlier turn is no group."
  (opencode-test-with-transcript (append (opencode-test-group-turn 1 1) (opencode-test-group-turn 2 2)
                                         (opencode-test-group-turn 3 2))
    (with-current-buffer (opencode-test-open (opencode-test-session))
      (should (equal (mapcar #'cadr (opencode-test-groups)) '(2)))
      (should (opencode-block "call_g01_1"))
      (should-not (overlay-get (opencode-block "call_g01_1") 'opencode-group))
      (should (eq (overlay-get (opencode-block "call_g02_1") 'opencode-group)
                  (overlay-get (opencode-block "call_g02_2") 'opencode-group))))))

(ert-deftest opencode-test-group-live-on-new-prompt ()
  "A prompt sent here groups the turn before it, as one rendered from the service does."
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (let ((id (opencode-test-session)))
      (with-current-buffer (opencode-test-open id)
        (should-not (opencode-test-groups))
        (goto-char (point-max))
        (insert "Question 2")
        (should-not (opencode-test-press (current-buffer) "RET"))
        (should (equal (mapcar #'cadr (opencode-test-groups)) '(3)))
        (should-not (string-search "Thinking about 1." (opencode-test-visible-text)))
        ;; Another client's prompt groups the turn before it too.
        (opencode-test-dispatch (opencode-test-inbox-events id "msg_g02x" "From the TUI"))
        (should (equal (mapcar #'cadr (opencode-test-groups)) '(3)))))))

(ert-deftest opencode-test-group-live-matches-reload ()
  "The groups a turn's live events end with are those a reload draws."
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (let* ((id (opencode-test-session))
           (step '((assistantMessageID . "msg_g02a"))))
      (with-current-buffer (opencode-test-open id)
        (opencode-test-dispatch
         (append
          (opencode-test-inbox-events id "msg_g02u" "Question 2")
          (list (opencode-test-event id "session.execution.started" "evt_g02s")
                (apply #'opencode-test-event id "session.step.started" "evt_g02b" step))
          (apply #'append
                 (mapcar (lambda (call)
                           (list (apply #'opencode-test-event id "session.tool.called" (format "evt_%s_c" call)
                                        `(id . ,call) '(name . "shell") '(input (command . "make check")) step)
                                 (apply #'opencode-test-event id "session.tool.success" (format "evt_%s_s" call)
                                        `(id . ,call) '(content ((type . "text") (text . "ok"))) step)))
                         '("call_g02_1" "call_g02_2")))))
        (opencode-test-answer id "msg_g02a" "Answer 2.")
        ;; The current turn is not grouped; the earlier one is.
        (should (equal (mapcar #'cadr (opencode-test-groups)) '(3)))
        (opencode-test-dispatch (opencode-test-inbox-events id "msg_g03u" "Question 3"))
        (should (equal (mapcar #'cadr (opencode-test-groups)) '(3 2)))
        (let ((live (opencode-test-look)))
          (setq opencode-test-transcript
                (append (opencode-test-group-turn 1)
                        (list (opencode-test-prompt "msg_g02u" "Question 2")
                              (opencode-test-step "msg_g02a"
                                                  (opencode-test-group-tool "call_g02_1" "shell" "completed")
                                                  (opencode-test-group-tool "call_g02_2" "shell" "completed")
                                                  '((type . "text") (text . "Answer 2.")))
                              (opencode-test-prompt "msg_g03u" "Question 3"))))
          (let ((fresh (opencode-test-fresh-look id)))
            (should (equal (nth 2 live) (nth 2 fresh)))
            (should (equal (opencode-test-before "Question 3" (nth 1 live))
                           (opencode-test-before "Question 3" (nth 1 fresh))))))))))

(defun opencode-test-before (marker text)
  "Return TEXT up to MARKER, a string it holds."
  (substring text 0 (string-search marker text)))

(defconst opencode-test-program-calls
  '(((tool . "slack.get_user") (status . "completed") (input (name_or_id . "U1")))
    ((tool . "anvil-eval.emacs-eval-read") (status . "completed") (input (expression . "emacs-version"))))
  "The tool calls of the code mode program of `opencode-test-program-content'.")

(defun opencode-test-program-content ()
  "Return the content of a code mode program's call that made two calls."
  `((type . "tool") (id . "call_g02p") (name . "execute")
    (state (status . "completed") (input (code . "const e = 1;\nreturn e"))
           (content ((type . "text") (text . "1")))
           (metadata (toolCalls ,@opencode-test-program-calls)))))

(ert-deftest opencode-test-program-open-while-latest ()
  "A code mode program shows its calls while its turn is the latest, live or reloaded, and closes after."
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (let* ((id (opencode-test-session))
           (step '((assistantMessageID . "msg_g02a")))
           (call '((id . "call_g02p"))))
      (with-current-buffer (opencode-test-open id)
        (opencode-test-dispatch
         (append
          (opencode-test-inbox-events id "msg_g02u" "Question 2")
          (list (opencode-test-event id "session.execution.started" "evt_g02s")
                (apply #'opencode-test-event id "session.step.started" "evt_g02b" step)
                (apply #'opencode-test-event id "session.tool.input.started" "evt_g02i"
                       '(name . "execute") (append call step))
                (apply #'opencode-test-event id "session.tool.called" "evt_g02c"
                       '(input (code . "const e = 1;\nreturn e")) (append call step))
                (apply #'opencode-test-event id "session.tool.progress" "evt_g02g"
                       `(metadata (toolCalls ,(car opencode-test-program-calls))) (append call step))
                (apply #'opencode-test-event id "session.tool.success" "evt_g02d"
                       '(content ((type . "text") (text . "1")))
                       `(metadata (toolCalls ,@opencode-test-program-calls)) (append call step)))))
        (opencode-test-answer id "msg_g02a" "Answer 2.")
        (opencode-test-turn id "succeeded")
        (let ((block (opencode-block "call_g02p")))
          (should (overlay-get block 'opencode-expanded))
          (should (equal (opencode-test-children block) '(0 1 program)))
          (should (string-search "2 calls · 1 slack.get_user · 1 anvil-eval.emacs-eval-read"
                                 (opencode-test-summary-text block))))
        (setq opencode-test-transcript
              (append (opencode-test-group-turn 1)
                      (list (opencode-test-prompt "msg_g02u" "Question 2")
                            (opencode-test-step "msg_g02a" (opencode-test-program-content)
                                                '((type . "text") (text . "Answer 2."))))))
        (should (equal (opencode-test-look) (opencode-test-fresh-look id)))
        ;; A later prompt closes it, as a reload draws it.
        (opencode-test-dispatch (opencode-test-inbox-events id "msg_g03u" "Question 3"))
        (let ((block (opencode-block "call_g02p")))
          (should-not (overlay-get block 'opencode-expanded))
          (should-not (overlay-get block 'opencode-children)))
        (setq opencode-test-transcript
              (append opencode-test-transcript (list (opencode-test-prompt "msg_g03u" "Question 3"))))
        (let ((live (opencode-test-look))
              (fresh (opencode-test-fresh-look id)))
          (should (equal (nth 2 live) (nth 2 fresh)))
          (dotimes (index 2)
            (should (equal (opencode-test-before "Question 3" (nth index live))
                           (opencode-test-before "Question 3" (nth index fresh))))))))))

;;;; Results shown open

(defvar opencode-test-result-table "| # | Item |\n|---|---|\n| 1 | First of the list |"
  "What the tool lists.set returns in the tests, a Markdown table, or nil for nothing.")

(defvar opencode-test-result-calls nil
  "The data `opencode-test-result' was called with, newest first.")

(defun opencode-test-result (data)
  "Return `opencode-test-result-table' as what the call of DATA returned, noting DATA."
  (push data opencode-test-result-calls)
  opencode-test-result-table)

(defun opencode-test-result-program (id)
  "Return the content of a code mode program's call ID that called lists.set, then slack.get_user."
  `((type . "tool") (id . ,id) (name . "execute")
    (state (status . "completed") (input (code . "await tools.lists.set({})"))
           (content ((type . "text") (text . "done")))
           (metadata (toolCalls ((tool . "lists.set") (status . "completed") (input (review . t)))
                                ((tool . "slack.get_user") (status . "completed") (input (name_or_id . "U1"))))))))

(defun opencode-test-result-transcript (&optional latest)
  "Return a transcript of three turns, the second calling lists.set from a program.
The second turn has a file read and a shell command after its program.
With LATEST, it has no third turn: the second is the latest."
  (append (opencode-test-group-turn 1)
          (list (opencode-test-prompt "msg_g02u" "Question 2")
                (opencode-test-step "msg_g02a" (opencode-test-result-program "call_g02p")
                                    (opencode-test-group-tool "call_g02r" "read" "completed" '((path . "README.md")))
                                    (opencode-test-group-tool "call_g02s" "shell" "completed")
                                    '((type . "text") (text . "Answer 2.")))
                (opencode-test-idle "msg_g02i"))
          (unless latest
            (opencode-test-group-turn 3))))

(defmacro opencode-test-with-results (&rest body)
  "Run BODY with the tool lists.set showing what it returned, a table."
  (declare (indent 0) (debug t))
  `(let ((opencode-tool-result-functions '(("lists_set" . opencode-test-result)))
         (opencode-test-result-table opencode-test-result-table)
         (opencode-test-result-calls nil))
     ,@body))

(ert-deftest opencode-test-result-of-a-program-call-shown-open ()
  "A call whose package shows what it returned shows it open under its program, in the latest turn."
  (opencode-test-with-results
    (opencode-test-with-transcript (opencode-test-result-transcript t)
      (let ((id (opencode-test-session)))
        (with-current-buffer (opencode-test-open id)
          (let ((block (opencode-block "call_g02p")))
            ;; Open, its call open under it, the others not.
            (should (overlay-get block 'opencode-expanded))
            (should (equal (opencode-block-shows-result-p block) '(0)))
            (should (equal (opencode-test-children block) '(0 1 program)))
            (should (equal (mapcar (lambda (child) (and (overlay-get child 'opencode-expanded) t))
                                   (overlay-get block 'opencode-children))
                           '(t nil nil)))
            ;; The arrow of the call tells it open, as the others tell them closed.
            (should (equal (mapcar (lambda (child) (string-trim (substring-no-properties (overlay-get child 'before-string))))
                                   (overlay-get block 'opencode-children))
                           (list (string-trim (substring-no-properties (opencode-disclosure-string t 'default)))
                                 (string-trim (substring-no-properties (opencode-disclosure-string nil 'default)))
                                 (string-trim (substring-no-properties (opencode-disclosure-string nil 'default))))))
            ;; The text of the conversation: what shows holds the table's cells.
            (let ((shown (opencode-test-visible-text)))
              (should (string-search "First of the list" shown))
              (should (string-search "lists.set" shown))
              ;; In place of the call's usual expansion, its arguments.
              (should-not (string-search "review: t" shown)))
            ;; The function was given the call: its tool, input, status, the program's ID and its place.
            (let ((data (car opencode-test-result-calls)))
              (should (equal (plist-get data :tool) "lists_set"))
              (should (equal (plist-get data :input) '((review . t))))
              (should (equal (plist-get data :status) "completed"))
              (should (equal (plist-get data :key) "call_g02p"))
              (should (eql (plist-get data :child) 0)))
            ;; Closed by hand, it stays closed while it returns the same.
            (opencode-collapse-block block)
            (opencode-refresh-tool-blocks "lists_set")
            (should-not (overlay-get block 'opencode-expanded))
            (opencode-expand-block block)
            (should (string-search "First of the list" (opencode-test-visible-text)))
            ;; What it returns changing shows, drawn again.
            (setq opencode-test-result-table "| # | Item |\n|---|---|\n| 1 | Second thoughts |")
            (opencode-refresh-tool-blocks "lists_set")
            (should (string-search "Second thoughts" (opencode-test-visible-text)))
            (should-not (string-search "First of the list" (opencode-test-visible-text)))
            ;; Returning nothing more, its call is one as any other, closed under its program.
            (setq opencode-test-result-table nil)
            (opencode-refresh-tool-blocks "lists_set")
            (let ((block (opencode-block "call_g02p")))
              (should-not (opencode-block-shows-result-p block))
              (should (overlay-get block 'opencode-expanded))
              (should-not (seq-some (lambda (child) (overlay-get child 'opencode-expanded))
                                    (overlay-get block 'opencode-children))))
            (should-not (string-search "Second thoughts" (opencode-test-visible-text)))
            ;; And open again once it returns something.
            (setq opencode-test-result-table "| # | Item |\n|---|---|\n| 1 | Third time |")
            (opencode-refresh-tool-blocks "lists_set")
            (should (string-search "Third time" (opencode-test-visible-text)))
            ;; As a buffer opened afresh draws it.
            (should (equal (opencode-test-look) (opencode-test-fresh-look id)))))))))

(ert-deftest opencode-test-result-closed-with-its-turn ()
  "In an earlier turn, a call showing what it returned is closed and grouped as any other, and opens on its result."
  (opencode-test-with-results
    (opencode-test-with-transcript (opencode-test-result-transcript)
      (let ((id (opencode-test-session)))
        (with-current-buffer (opencode-test-open id)
          (let ((block (opencode-block "call_g02p")))
            ;; Closed with its turn, in the group of its turn's calls.
            (should-not (overlay-get block 'opencode-expanded))
            (should (equal (opencode-block-shows-result-p block) '(0)))
            (should (overlay-get block 'opencode-group))
            (should (equal (mapcar #'cadr (opencode-test-groups)) '(3 3)))
            (should-not (string-search "First of the list" (opencode-test-visible-text)))
            ;; What it returns changing leaves it closed.
            (setq opencode-test-result-table "| # | Item |\n|---|---|\n| 1 | Second thoughts |")
            (opencode-refresh-tool-blocks "lists_set")
            (let ((block (opencode-block "call_g02p")))
              (should-not (overlay-get block 'opencode-expanded))
              (should (overlay-get block 'opencode-group))
              ;; Opened, it shows what its call returned, once, under the call, open.
              (opencode-expand-block (overlay-get block 'opencode-group))
              (opencode-expand-block block)
              (should (equal (mapcar (lambda (child) (and (overlay-get child 'opencode-expanded) t))
                                     (overlay-get block 'opencode-children))
                             '(t nil nil)))
              (let ((shown (opencode-test-visible-text)))
                (should (eql (opencode-test-count "Second thoughts" shown) 1))
                (should-not (string-search "review: t" shown)))
              ;; Returning nothing more, it stays as the user left it, its call as any other.
              (setq opencode-test-result-table nil)
              (opencode-refresh-tool-blocks "lists_set")
              (should (overlay-get (opencode-block "call_g02p") 'opencode-expanded))
              (should-not (string-search "Second thoughts" (opencode-test-visible-text))))))))))

(ert-deftest opencode-test-result-shown-open-live ()
  "A call's result shows as its call completes, and closes with its turn once a later prompt is sent."
  (opencode-test-with-results
    (opencode-test-with-transcript (opencode-test-group-turn 1)
      (let* ((id (opencode-test-session))
             (step '((assistantMessageID . "msg_g02a")))
             (call '((id . "call_g02p")))
             (calls '(((tool . "lists.set") (status . "completed") (input (review . t)))
                      ((tool . "slack.get_user") (status . "completed") (input (name_or_id . "U1"))))))
        (with-current-buffer (opencode-test-open id)
          (opencode-test-dispatch
           (append
            (opencode-test-inbox-events id "msg_g02u" "Question 2")
            (list (opencode-test-event id "session.execution.started" "evt_g02s")
                  (apply #'opencode-test-event id "session.step.started" "evt_g02b" step)
                  (apply #'opencode-test-event id "session.tool.input.started" "evt_g02i"
                         '(name . "execute") (append call step))
                  (apply #'opencode-test-event id "session.tool.called" "evt_g02c"
                         '(input (code . "await tools.lists.set({})")) (append call step))
                  (apply #'opencode-test-event id "session.tool.progress" "evt_g02g"
                         `(metadata (toolCalls ((tool . "lists.set") (status . "running") (input (review . t)))))
                         (append call step)))))
          ;; Running, it returned nothing yet.
          (let ((block (opencode-block "call_g02p")))
            (should (overlay-get block 'opencode-expanded))
            (should-not (opencode-block-shows-result-p block))
            (should-not (string-search "First of the list" (opencode-test-visible-text))))
          (opencode-test-dispatch
           (list (apply #'opencode-test-event id "session.tool.success" "evt_g02d"
                        '(content ((type . "text") (text . "done")))
                        `(metadata (toolCalls ,@calls)) (append call step))))
          (opencode-test-answer id "msg_g02a" "Answer 2.")
          (opencode-test-turn id "succeeded")
          (let ((block (opencode-block "call_g02p")))
            (should (equal (opencode-block-shows-result-p block) '(0)))
            (should (string-search "First of the list" (opencode-test-visible-text))))
          ;; A later prompt closes it with its turn, as any program.
          (opencode-test-dispatch (opencode-test-inbox-events id "msg_g03u" "Question 3"))
          (let ((block (opencode-block "call_g02p")))
            (should-not (overlay-get block 'opencode-expanded))
            (should (opencode-block-shows-result-p block))
            (should-not (string-search "First of the list" (opencode-test-visible-text)))
            ;; Opened again, it shows the table once.
            (opencode-expand-block block)
            (should (eql (opencode-test-count "First of the list" (opencode-test-visible-text)) 1))
            (opencode-collapse-block block))
          (setq opencode-test-transcript
                (append (opencode-test-group-turn 1)
                        (list (opencode-test-prompt "msg_g02u" "Question 2")
                              (opencode-test-step "msg_g02a"
                                                  `((type . "tool") (id . "call_g02p") (name . "execute")
                                                    (state (status . "completed")
                                                           (input (code . "await tools.lists.set({})"))
                                                           (content ((type . "text") (text . "done")))
                                                           (metadata (toolCalls ,@calls))))
                                                  '((type . "text") (text . "Answer 2.")))
                              (opencode-test-idle "msg_g02i")
                              (opencode-test-prompt "msg_g03u" "Question 3"))))
          (let ((live (opencode-test-look))
                (fresh (opencode-test-fresh-look id)))
            (should (equal (nth 2 live) (nth 2 fresh)))
            (dotimes (index 2)
              (should (equal (opencode-test-before "Question 3" (nth index live))
                             (opencode-test-before "Question 3" (nth index fresh)))))))))))

(ert-deftest opencode-test-result-of-a-direct-call-shown-open ()
  "A tool called directly shows what it returned open, in place of its call and output, in the latest turn."
  (opencode-test-with-results
    (opencode-test-with-transcript
        (list (opencode-test-prompt "msg_g01u" "Question 1")
              (opencode-test-step "msg_g01a"
                                  (opencode-test-group-tool "call_g01l" "lists_set" "completed"
                                                            '((review . t)))
                                  (opencode-test-group-tool "call_g01r" "read" "completed"
                                                            '((path . "README.md")))
                                  (opencode-test-group-tool "call_g01e" "lists_set" "error")
                                  '((type . "text") (text . "Answer 1.")))
              (opencode-test-idle "msg_g01i"))
      (let ((id (opencode-test-session)))
        (with-current-buffer (opencode-test-open id)
          (let ((block (opencode-block "call_g01l")))
            (should (overlay-get block 'opencode-expanded))
            (should (eq (opencode-block-shows-result-p block) t))
            (let ((shown (opencode-test-visible-text)))
              (should (string-search "First of the list" shown))
              ;; Neither its arguments nor its raw output.
              (should-not (string-search "lists_set true\n" shown))
              (should-not (string-search "\nok\n" shown)))
            ;; Its data tells the output and the call's own ID.
            (let ((data (seq-find (lambda (data) (equal (plist-get data :key) "call_g01l"))
                                  opencode-test-result-calls)))
              (should (equal (plist-get data :output) "ok"))
              (should-not (plist-get data :child))))
          ;; One that failed returned nothing: it shows as any other, closed.
          (should-not (opencode-block-shows-result-p (opencode-block "call_g01e")))
          (should-not (seq-find (lambda (data) (equal (plist-get data :key) "call_g01e"))
                                opencode-test-result-calls))
          (should-not (overlay-get (opencode-block "call_g01e") 'opencode-expanded))
          ;; A later prompt closes it with its turn, in the group of its turn's calls.
          (opencode-test-dispatch (opencode-test-inbox-events id "msg_g02u" "Question 2"))
          (let ((block (opencode-block "call_g01l")))
            (should-not (overlay-get block 'opencode-expanded))
            (should (eq (opencode-block-shows-result-p block) t))
            (should (overlay-get block 'opencode-group))
            (should (equal (mapcar #'cadr (opencode-test-groups)) '(3)))
            (should-not (string-search "First of the list" (opencode-test-visible-text)))
            ;; As a buffer opened afresh draws it.
            (setq opencode-test-transcript
                  (append opencode-test-transcript (list (opencode-test-prompt "msg_g02u" "Question 2"))))
            (let ((live (opencode-test-look))
                  (fresh (opencode-test-fresh-look id)))
              (should (equal (nth 2 live) (nth 2 fresh)))
              (dotimes (index 2)
                (should (equal (opencode-test-before "Question 2" (nth index live))
                               (opencode-test-before "Question 2" (nth index fresh))))))
            ;; Opened again, it shows what it returned, once.
            (opencode-expand-block (overlay-get block 'opencode-group))
            (opencode-expand-block block)
            (let ((shown (opencode-test-visible-text)))
              (should (eql (opencode-test-count "First of the list" shown) 1))
              (should-not (string-search "lists_set true\n" shown))))
          ;; A function that fails shows the call as any other.
          (let ((opencode-tool-result-functions '(("lists_set" . (lambda (_data) (error "No list")))))
                (inhibit-message t))
            (opencode-refresh-tool-blocks "lists_set")
            (let ((block (opencode-block "call_g01l")))
              (should-not (opencode-block-shows-result-p block))
              (should (string-search "lists_set true\n" (opencode-test-visible-text)))
              (should-not (string-search "First of the list" (opencode-test-visible-text))))))))))

(ert-deftest opencode-test-result-lost-in-the-latest-turn ()
  "A direct call of the latest turn that shows a result no more closes: it was open for it."
  (opencode-test-with-results
    (opencode-test-with-transcript
        (list (opencode-test-prompt "msg_g01u" "Question 1")
              (opencode-test-step "msg_g01a"
                                  (opencode-test-group-tool "call_g01l" "lists_set" "completed" '((review . t)))
                                  '((type . "text") (text . "Answer 1.")))
              (opencode-test-idle "msg_g01i"))
      (with-current-buffer (opencode-test-open (opencode-test-session))
        (should (overlay-get (opencode-block "call_g01l") 'opencode-expanded))
        (setq opencode-test-result-table nil)
        (opencode-refresh-tool-blocks "lists_set")
        (should-not (overlay-get (opencode-block "call_g01l") 'opencode-expanded))
        (setq opencode-test-result-table "| # | Item |\n|---|---|\n| 1 | Back |")
        (opencode-refresh-tool-blocks "lists_set")
        (should (overlay-get (opencode-block "call_g01l") 'opencode-expanded))
        (should (string-search "Back" (opencode-test-visible-text)))))))

;;;; Texts the user edits in a result

(defvar opencode-test-edited-text "Hello there\n| not | a table |\n|---|---|"
  "The text the tool lists.set shows for the user to edit, in the tests.")

(defvar opencode-test-edits nil
  "What the edited text's functions were called with, newest first.")

(defvar-keymap opencode-test-edit-keymap
  :doc "The keymap the edited text of the tests gives."
  "C-c C-c" #'ignore)

(defun opencode-test-edited-result (_data)
  "Return a result holding `opencode-test-edited-text', for the user to edit."
  (concat "**Draft #1**\n\n"
          (opencode-editable opencode-test-edited-text
                             :id 'draft-1
                             :commit (lambda (text) (push (list :commit text) opencode-test-edits))
                             :editing (lambda (on) (push (list :editing on) opencode-test-edits))
                             :keymap opencode-test-edit-keymap)
          "\nC-c C-c sends it."))

(defmacro opencode-test-with-edited-result (&rest body)
  "Run BODY in the buffer of a session whose latest call of lists.set shows a text to edit."
  (declare (indent 0) (debug t))
  `(let ((opencode-tool-result-functions '(("lists_set" . opencode-test-edited-result)))
         (opencode-test-edited-text opencode-test-edited-text)
         (opencode-test-edits nil)
         (opencode-editable-commit-delay 3600))
     (opencode-test-with-transcript
         (list (opencode-test-prompt "msg_e01u" "Question 1")
               (opencode-test-step "msg_e01a"
                                   (opencode-test-group-tool "call_e01l" "lists_set" "completed" '((text . "x")))
                                   '((type . "text") (text . "Answer 1.")))
               (opencode-test-idle "msg_e01i"))
       (with-current-buffer (opencode-test-open (opencode-test-session))
         ,@body))))

(defun opencode-test-edited ()
  "Return the overlay of the text the user edits in this buffer."
  (or (opencode-editable-find 'draft-1) (ert-fail "No text to edit")))

(ert-deftest opencode-test-editable-text-in-a-result ()
  "A result may hold text the user edits in place; the rest of the transcript stays read-only."
  (opencode-test-with-edited-result
    (let* ((overlay (opencode-test-edited))
           (start (overlay-start overlay)))
      (should (equal (opencode-editable-text overlay) opencode-test-edited-text))
      ;; Shown as written: its lines starting with a bar are no table.
      (should (string-search "| not | a table |" (opencode-test-visible-text)))
      ;; Typed in its middle, at its start and at its end.
      (goto-char (+ start 5))
      (insert ",")
      (goto-char start)
      (insert "Oh. ")
      (goto-char (overlay-end overlay))
      (insert "\nBye")
      (should (equal (opencode-editable-text overlay)
                     "Oh. Hello, there\n| not | a table |\n|---|---|\nBye"))
      ;; Typed text is the text's: shown as written, kept editable.
      (should (eq (get-text-property (1- (overlay-end overlay)) 'opencode-fontify) 'verbatim))
      (should-not (get-text-property (1- (overlay-end overlay)) 'opencode-transcript))
      ;; The newline after it stays, and the text before it is read-only.
      (should-error (delete-region (overlay-end overlay) (1+ (overlay-end overlay))) :type 'text-read-only)
      (should-error (progn (goto-char (1- start)) (insert "x")) :type 'text-read-only)
      (should (equal (char-after (overlay-end overlay)) ?\n))
      ;; Its keys: the package's, then RET making a new line.
      (should (eq (lookup-key (overlay-get overlay 'keymap) (kbd "C-c C-c")) #'ignore))
      (should (eq (lookup-key (overlay-get overlay 'keymap) (kbd "RET")) #'newline))
      ;; Typing in it is no edit of the transcript that does nothing.
      (goto-char (1+ start))
      (let ((this-command #'self-insert-command))
        (opencode--quiet-transcript-edit)
        (should (eq this-command #'self-insert-command)))
      (goto-char (1- start))
      (let ((this-command #'self-insert-command))
        (opencode--quiet-transcript-edit)
        (should (eq this-command #'ignore)))
      ;; Its edits are undone as the input's are.
      (goto-char (overlay-end overlay))
      (undo-boundary)
      (insert "!")
      (undo-boundary)
      (let ((last-command nil))
        (undo))
      (should (equal (opencode-editable-text overlay)
                     "Oh. Hello, there\n| not | a table |\n|---|---|\nBye")))))

(ert-deftest opencode-test-editable-text-kept ()
  "The user's edits go to the package as point leaves the text, and stay while the block is drawn again."
  (opencode-test-with-edited-result
    (let ((overlay (opencode-test-edited)))
      (goto-char (overlay-end overlay))
      (insert " now")
      ;; Editing told once, nothing kept yet.
      (should (equal opencode-test-edits '((:editing t))))
      (insert "!")
      (should (equal opencode-test-edits '((:editing t))))
      (should (opencode-editable-dirty-p overlay))
      ;; Drawn again with the package's text: the user's stays, and point in it.
      (setq opencode-test-edited-text "The agent's version")
      (let ((offset (- (point) (overlay-start overlay))))
        (opencode-refresh-tool-blocks "lists_set")
        (setq overlay (opencode-test-edited))
        (should (string-suffix-p "now!" (opencode-editable-text overlay)))
        (should (opencode-editable-dirty-p overlay))
        (should (= (- (point) (overlay-start overlay)) offset)))
      ;; Point leaving it keeps the edits.
      (goto-char (point-min))
      (run-hooks 'post-command-hook)
      (should (equal (car opencode-test-edits) '(:editing nil)))
      (should (equal (car (cadr opencode-test-edits)) :commit))
      (should (string-suffix-p "now!" (cadr (cadr opencode-test-edits))))
      (should-not (opencode-editable-dirty-p overlay))
      ;; Kept, the package's text shows as it is drawn again.
      (opencode-refresh-tool-blocks "lists_set")
      (should (equal (opencode-editable-text (opencode-test-edited)) "The agent's version")))))

(ert-deftest opencode-test-editable-text-of-a-program-call ()
  "A program's call may show text the user edits, kept as its program's block is drawn again."
  (let ((opencode-tool-result-functions '(("lists_set" . opencode-test-edited-result)))
        (opencode-test-edited-text "Draft of a program")
        (opencode-test-edits nil)
        (opencode-editable-commit-delay 3600))
    (opencode-test-with-transcript (opencode-test-result-transcript t)
      (with-current-buffer (opencode-test-open (opencode-test-session))
        (let ((overlay (opencode-test-edited)))
          (goto-char (overlay-end overlay))
          (insert " edited")
          (setq opencode-test-edited-text "Drawn anew")
          (opencode-refresh-tool-blocks "lists_set")
          (should (equal (opencode-editable-text (opencode-test-edited)) "Draft of a program edited"))
          (should (= (point) (overlay-end (opencode-test-edited))))
          (opencode-editable-commit)
          (should (equal (cadr opencode-test-edits) '(:commit "Draft of a program edited")))
          (opencode-refresh-tool-blocks "lists_set")
          (should (equal (opencode-editable-text (opencode-test-edited)) "Drawn anew")))))))

(ert-deftest opencode-test-editable-text-kept-as-it-goes ()
  "The user's edits go to the package before their block closes, after a while idle, and as the buffer is killed."
  (opencode-test-with-edited-result
    (let ((block (opencode-block "call_e01l")))
      (goto-char (overlay-end (opencode-test-edited)))
      (insert " A")
      (opencode-collapse-block block)
      (should (equal (cadr opencode-test-edits) (list :commit (concat opencode-test-edited-text " A"))))
      (opencode-expand-block block)
      (setq opencode-test-edits nil)
      ;; Idle.
      (goto-char (overlay-end (opencode-test-edited)))
      (insert " B")
      (should (timerp opencode--editable-timer))
      (opencode--editable-idle (current-buffer))
      (should (equal (cadr opencode-test-edits) (list :commit (concat opencode-test-edited-text " B"))))
      (setq opencode-test-edits nil)
      ;; Its text no longer drawn: the edits go at once.
      (goto-char (overlay-end (opencode-test-edited)))
      (insert " C")
      (let ((opencode-tool-result-functions '(("lists_set" . (lambda (_data) "Sent.")))))
        (opencode-refresh-tool-blocks "lists_set"))
      (should (equal (cadr opencode-test-edits) (list :commit (concat opencode-test-edited-text " B C"))))
      (should-not (opencode-editable-find 'draft-1))
      (opencode-refresh-tool-blocks "lists_set")
      (setq opencode-test-edits nil)
      ;; Killed.
      (goto-char (overlay-end (opencode-test-edited)))
      (insert " D")
      (kill-buffer (current-buffer))
      (should (equal (cadr opencode-test-edits) (list :commit (concat opencode-test-edited-text " D")))))))

(defun opencode-test-count (needle text)
  "Return how many times NEEDLE occurs in TEXT."
  (let ((count 0)
        (start 0))
    (while (setq start (string-search needle text start))
      (setq count (1+ count)
            start (+ start (length needle))))
    count))

(defun opencode-test-rewrite-table (beg end)
  "Write the table between BEG and END anew from BEG, its cells in capitals.
As a renderer replacing a table by its rendering does."
  (let ((text (upcase (buffer-substring-no-properties beg end)))
        (properties (opencode-output-properties beg)))
    (save-excursion
      (goto-char beg)
      (insert text)
      (let ((new-end (point)))
        (delete-region new-end (+ new-end (- end beg)))
        (when properties
          (add-text-properties beg new-end properties))))))

(ert-deftest opencode-test-result-tables-rendered ()
  "The tables of a result shown open are rendered as an answer's, and go whole as it closes."
  (opencode-test-with-results
    (opencode-test-with-transcript
        (list (opencode-test-prompt "msg_g01u" "Question 1")
              (opencode-test-step "msg_g01a" (opencode-test-result-program "call_g01p")
                                  '((type . "text") (text . "Answer 1.")))
              (opencode-test-idle "msg_g01i"))
      (let ((id (opencode-test-session))
            (opencode-test-result-table "Kept:\n\n| # | Item |\n|---|---|\n| 1 | A longer cell |\n| 22 | b |"))
        ;; Aligned in place, as a table an answer ends with.
        (with-current-buffer (opencode-test-open id)
          (let ((shown (opencode-test-visible-text)))
            (should (string-search "|# |Item         |" shown))
            (should (string-search "|22|b            |" shown)))
          (let* ((block (opencode-block "call_g01p"))
                 (text (opencode-test-text (current-buffer))))
            (opencode-collapse-block block)
            (should-not (string-search "A longer cell" (opencode-test-text (current-buffer))))
            (opencode-expand-block block)
            (should (equal (opencode-test-text (current-buffer)) text)))
          (kill-buffer))
        ;; A renderer writing the table anew from its start leaves nothing behind either.
        (let ((opencode-render-table-function #'opencode-test-rewrite-table)
              (opencode-test-result-table "| # | Item |\n|---|---|\n| 1 | whole |"))
          (remhash id opencode-session-buffers)
          (with-current-buffer (opencode-test-open id)
            (should (string-search "| 1 | WHOLE |" (opencode-test-visible-text)))
            (let ((block (opencode-block "call_g01p"))
                  (text (opencode-test-text (current-buffer))))
              (opencode-collapse-block block)
              (should-not (string-search "WHOLE" (opencode-test-text (current-buffer))))
              (should-not (string-search "| # |" (upcase (opencode-test-text (current-buffer)))))
              (opencode-expand-block block)
              (should (equal (opencode-test-text (current-buffer)) text))
              ;; What follows it is written after it, and it closes with its turn, whole.
              (opencode-test-dispatch (opencode-test-inbox-events id "msg_g02u" "Question 2"))
              (should-not (string-search "WHOLE" (opencode-test-text (current-buffer))))
              (opencode-expand-block (opencode-block "call_g01p"))
              (should (< (opencode-test-find "WHOLE") (opencode-test-find "Question 2"))))))))))

(defun opencode-test-mark-table (beg end)
  "Mark the table between BEG and END as one a renderer drew, to lay out again."
  (put-text-property beg end 'opencode-test-table t))

(defun opencode-test-reflow-tables (insert-first)
  "Write anew each table marked by `opencode-test-mark-table', its cells in capitals.
As a renderer laying tables out again for another width does: deleted
then written where it began, or, with INSERT-FIRST, written there then
its former text deleted."
  (let ((regions nil)
        (position (point-min)))
    (while (setq position (text-property-any position (point-max) 'opencode-test-table t))
      (let ((end (next-single-property-change position 'opencode-test-table nil (point-max))))
        (push (cons (copy-marker position) (copy-marker end)) regions)
        (setq position end)))
    (pcase-dolist (`(,beg . ,end) regions)
      (let ((text (upcase (buffer-substring beg end)))
            (start (marker-position beg)))
        (save-excursion
          (goto-char start)
          (if insert-first
              (progn (insert text)
                     (delete-region (point) (marker-position end)))
            (delete-region start (marker-position end))
            (insert text))))
      (set-marker beg nil)
      (set-marker end nil))))

(defun opencode-test-expansion (overlay)
  "Return the text block OVERLAY holds as its expansion, or nil without one."
  (when-let* ((content (overlay-get overlay 'opencode-content-overlay))
              ((overlay-buffer content)))
    (buffer-substring-no-properties (overlay-start content) (overlay-end content))))

(ert-deftest opencode-test-result-tables-laid-out-again ()
  "A table of a result laid out again stays its call's expansion: it goes whole as the call closes."
  (dolist (insert-first '(nil t))
    (opencode-test-with-results
      (opencode-test-with-transcript
          (list (opencode-test-prompt "msg_g01u" "Question 1")
                (opencode-test-step "msg_g01a" (opencode-test-result-program "call_g01p")
                                    (opencode-test-group-tool "call_g01l" "lists_set" "completed" '((review . t)))
                                    '((type . "text") (text . "Answer 1.")))
                (opencode-test-idle "msg_g01i"))
        (let ((opencode-render-table-function
               (lambda (beg end)
                 (opencode-test-rewrite-table beg end)
                 (opencode-test-mark-table beg end)))
              (opencode-rerender-tables-function
               (lambda () (opencode-test-reflow-tables insert-first)))
              (opencode-test-result-table "| # | Item |\n|---|---|\n| 1 | whole |"))
          (with-current-buffer (opencode-test-open (opencode-test-session))
            (let* ((program (opencode-block "call_g01p"))
                   (call (car (overlay-get program 'opencode-children)))
                   (direct (opencode-block "call_g01l"))
                   (table "| # | ITEM |\n|---|---|\n| 1 | WHOLE |\n")
                   (text (opencode-test-text (current-buffer))))
              (should (equal (opencode-test-expansion call) table))
              (should (equal (opencode-test-expansion direct) table))
              (opencode--rerender-tables)
              ;; Each call still holds its table, and its program all of its calls.
              (should (overlay-get call 'opencode-expanded))
              (should (equal (opencode-test-expansion call) table))
              (should (equal (opencode-test-expansion direct) table))
              (should (string-search "program  await" (opencode-test-expansion program)))
              (should (equal (opencode-test-text (current-buffer)) text))
              ;; Closed, a call shows no table; opened, one.
              (opencode-toggle-block (overlay-start call))
              (should-not (overlay-get call 'opencode-expanded))
              (should (eql (opencode-test-count "WHOLE" (opencode-test-text (current-buffer))) 1))
              (opencode-toggle-block (overlay-start call))
              (should (equal (opencode-test-text (current-buffer)) text))
              (opencode-collapse-block direct)
              (opencode-collapse-block program)
              (should-not (string-search "WHOLE" (opencode-test-text (current-buffer))))
              (opencode-expand-block program)
              (opencode-expand-block direct)
              (should (equal (opencode-test-text (current-buffer)) text)))))))))

(ert-deftest opencode-test-result-tables-laid-out-again-in-a-group ()
  "A table laid out again in a block a closed group hides stays hidden, and the group's line whole."
  (dolist (insert-first '(nil t))
    (opencode-test-with-results
      (opencode-test-with-transcript
          (append (list (opencode-test-prompt "msg_g01u" "Question 1")
                        (opencode-test-step "msg_g01a"
                                            (opencode-test-group-tool "call_g01r" "read" "completed"
                                                                      '((path . "README.md")))
                                            (opencode-test-group-tool "call_g01l" "lists_set" "completed"
                                                                      '((review . t)))
                                            '((type . "text") (text . "Answer 1.")))
                        (opencode-test-idle "msg_g01i"))
                  (opencode-test-group-turn 2))
        (let ((opencode-render-table-function
               (lambda (beg end)
                 (opencode-test-rewrite-table beg end)
                 (opencode-test-mark-table beg end)))
              (opencode-rerender-tables-function
               (lambda () (opencode-test-reflow-tables insert-first)))
              (opencode-test-result-table "| # | Item |\n|---|---|\n| 1 | whole |"))
          (with-current-buffer (opencode-test-open (opencode-test-session))
            (let* ((block (opencode-block "call_g01l"))
                   (group (overlay-get block 'opencode-group))
                   (closed (opencode-test-visible-text)))
              (should group)
              (should-not (overlay-get block 'opencode-expanded))
              ;; Its group opened, the call opened, the group closed again over it.
              (opencode-expand-block group)
              (opencode-expand-block block)
              (should (string-search "WHOLE" (opencode-test-visible-text)))
              (opencode-collapse-block group)
              (should (equal (opencode-test-visible-text) closed))
              (opencode--rerender-tables)
              (should (equal (opencode-test-visible-text) closed))
              (should (= (overlay-end (opencode--group-body group)) (1- (opencode--block-end block))))
              ;; Opened again, the table shows once, the call's own.
              (opencode-expand-block group)
              (should (eql (opencode-test-count "WHOLE" (opencode-test-visible-text)) 1))
              (opencode-collapse-block block)
              (should-not (string-search "WHOLE" (opencode-test-text (current-buffer)))))))))))

;;;;; A turn of a command that ends on its list

;; The turn of a /threads command, as the service keeps it, of the
;; session ses_dec5d6f72ffeRo3yL2gf2oDZdj: the command's prompt, a
;; program reading what is held, in three calls, another giving the
;; list, in two calls, the first without input, and no reply, the last
;; message of the turn empty.  Titles are cut short; the tools are
;; named lists.get and lists.set for drover's.

(defun opencode-test-threads-program ()
  "Return the content of the program of the /threads turn that gives the list."
  `((type . "tool") (id . "toolu_01RSs9RyJT5C9RbhkuabPiMN") (name . "execute") (executed . :false)
    (state (status . "completed")
           (input (code . "const T = tools[\"anvil-tools\"];\nconst r = await T[\"lists.get\"]({});\nawait T[\"lists.set\"]({items});"))
           (content ((type . "text") (text . "{\"count\":47,\"show\":true}")))
           (metadata (toolCalls ((tool . "lists.get") (status . "completed"))
                                ((tool . "lists.set") (status . "completed")
                                 (input (items ((id . 1) (title . "Review 30 days of sessions") (status . "done"))
                                               ((id . 2) (title . "Check the web") (status . "done"))
                                               ((id . 3) (title . "Hand-off commands") (status . "done"))))))
                     (truncated . :false)))
    (time (created . 1795973403115) (ran . 1795973410423) (completed . 1795973411373))))

(defun opencode-test-threads-turn (&optional direct)
  "Return the messages of the /threads turn, after a first turn.
With DIRECT, its list is given by a call of the tool made directly, not
by a program."
  (append
   (opencode-test-group-turn 1)
   (list `((id . "msg_2285acba3001TNLSZM2md7NN3X") (type . "user") (time (created . 1795973368773))
           (metadata (thinkingLoss . "ask") (emacsCommandID . "cmd_2285ac6fc001nccK6VSUhx8KEX")
                     (emacsCommand . "/threads"))
           (text . "List every item, thread and task this session opened.\nGive the list to the drover tool."))
         (opencode-test-step
          "msg_2285acbd9001duoc44aIch6H4b"
          '((type . "reasoning") (text . "I need to send the full item list so the table displays everything."))
          `((type . "tool") (id . "toolu_01LMmUfQAXfHXJmj4bW3zEqQ") (name . "execute") (executed . :false)
            (state (status . "completed") (input (code . "const T = tools[\"anvil-tools\"];\nconst out = {};"))
                   (content ((type . "text") (text . "{\"sched\":[]}")))
                   (metadata (toolCalls ((tool . "anvil-tools.drover-scheduled") (status . "completed")
                                         (input (key . "opencode/ses_dec5d6f72ffeRo3yL2gf2oDZdj") (limit . 5)))
                                        ((tool . "anvil-tools.drover-session") (status . "completed")
                                         (input (key . "opencode/ses_de79e200dffeZFBPmsaAVQgEaW") (recap . :false)))
                                        ((tool . "lists.get") (status . "completed")))
                             (truncated . :false)))))
         (opencode-test-step
          "msg_2285b2b4b001N3zm6O9ruFeEvi"
          '((type . "reasoning") (text . "Giving every item with its id."))
          (if direct
              (opencode-test-group-tool "toolu_01RSs9RyJT5C9RbhkuabPiMN" "lists_set" "completed"
                                        '((items ((id . 1) (title . "Review 30 days of sessions") (status . "done")))))
            (opencode-test-threads-program)))
         ;; No reply: the turn's last message holds nothing.
         `((id . "msg_2285b727e001K3vYbtaLOn0dIm") (type . "assistant")
           (time (created . 1795973411486) (completed . 1795973414936)) (content) (finish . "stop"))
         (opencode-test-idle "msg_2285b802d0017PMAW0zcsDKM6e"))))

(defun opencode-test-fill-table (beg end)
  "Lay the table between BEG and END out as wide as the window, as a renderer filling it does.
Each line is padded to the window's body width."
  (let ((lines (split-string (string-trim-right (buffer-substring-no-properties beg end)) "\n"))
        (width (window-body-width))
        (properties (opencode-output-properties beg)))
    (save-excursion
      (goto-char beg)
      (delete-region beg end)
      (dolist (line lines)
        (insert (string-pad (string-limit line (1- width)) (1- width)) "|\n"))
      (when properties
        (add-text-properties beg (point) properties)))))

(defun opencode-test-expansion-width (overlay)
  "Return the columns the widest line of block OVERLAY's expansion takes, its indentation included.
The bar of its margin shows in the window's margin, and takes none."
  (let* ((content (overlay-get overlay 'opencode-content-overlay))
         (prefix (overlay-get content 'line-prefix))
         (indentation (string-width (substring-no-properties prefix 1))))
    (should (equal (overlay-get content 'wrap-prefix) prefix))
    (+ indentation
       (apply #'max (mapcar #'string-width
                            (split-string (buffer-substring-no-properties (overlay-start content) (overlay-end content))
                                          "\n"))))))

(ert-deftest opencode-test-result-in-a-turn-without-reply ()
  "A turn that ends on a call showing its result, with no reply, shows the result open, as wide as the window.
The call one of several of a program, or made directly; written from
the service or as it streams.  A later prompt closes it with its turn."
  (dolist (direct '(nil t))
    (opencode-test-with-results
      (opencode-test-with-transcript (opencode-test-threads-turn direct)
        (let ((id (opencode-test-session))
              (opencode-render-table-function #'opencode-test-fill-table))
          (with-current-buffer (opencode-test-open id)
            (let* ((block (opencode-block "toolu_01RSs9RyJT5C9RbhkuabPiMN"))
                   (call (if direct block (nth 1 (overlay-get block 'opencode-children)))))
              ;; The turn is the latest: none of its blocks is in a group, and the call is open.
              (should-not (opencode--earlier-turn (overlay-start block)))
              (should-not (overlay-get block 'opencode-group))
              (should (overlay-get block 'opencode-expanded))
              (should (equal (opencode-block-shows-result-p block) (if direct t '(1))))
              (should (overlay-get call 'opencode-expanded))
              (should (eql (opencode-test-count "First of the list" (opencode-test-visible-text)) 1))
              (unless direct
                (should (equal (opencode-test-children block) '(0 1 program)))
                (should (equal (mapcar (lambda (child) (and (overlay-get child 'opencode-expanded) t))
                                       (overlay-get block 'opencode-children))
                               '(nil t nil))))
              ;; A table laid out as wide as the window fits it: what a call shows as its
              ;; result is not indented, under a program's call either, where every line wrapped.
              (should (= (opencode-test-expansion-width call) (window-body-width)))
              ;; So after a reflow.
              (let ((opencode-rerender-tables-function
                     (lambda ()
                       (let ((content (overlay-get call 'opencode-content-overlay)))
                         (opencode-test-fill-table (overlay-start content) (overlay-end content))))))
                (opencode--rerender-tables)
                (should (= (opencode-test-expansion-width call) (window-body-width))))
              ;; Any other expansion of a program's call stays indented under it.
              (unless direct
                (let ((other (car (overlay-get block 'opencode-children))))
                  (opencode-expand-block (car (overlay-get (opencode-block "toolu_01LMmUfQAXfHXJmj4bW3zEqQ")
                                                           'opencode-children)))
                  (should (equal (substring-no-properties
                                  (overlay-get (overlay-get (car (overlay-get (opencode-block
                                                                               "toolu_01LMmUfQAXfHXJmj4bW3zEqQ")
                                                                              'opencode-children))
                                                            'opencode-content-overlay)
                                               'line-prefix)
                                  1)
                                 "    "))
                  (should-not (overlay-get other 'opencode-expanded)))))
            ;; A later prompt: the turn folds into one line, the call closed in it.
            (opencode-test-dispatch (opencode-test-inbox-events id "msg_2285d5e7d001c8g6rmoEGaPvAh"
                                                                "looks all borked"))
            (let* ((block (opencode-block "toolu_01RSs9RyJT5C9RbhkuabPiMN"))
                   (group (overlay-get block 'opencode-group)))
              (should group)
              (should-not (overlay-get group 'opencode-expanded))
              (should-not (overlay-get block 'opencode-expanded))
              (should-not (string-search "First of the list" (opencode-test-visible-text)))
              ;; The group opened, then the call: the one table, as wide as the window.
              (opencode-toggle-block (overlay-start group))
              (should-not (string-search "First of the list" (opencode-test-visible-text)))
              (opencode-toggle-block (overlay-start block))
              (let ((call (if direct block (nth 1 (overlay-get (opencode-block "toolu_01RSs9RyJT5C9RbhkuabPiMN")
                                                              'opencode-children)))))
                (should (overlay-get call 'opencode-expanded))
                (should (eql (opencode-test-count "First of the list" (opencode-test-visible-text)) 1))
                (should (= (opencode-test-expansion-width call) (window-body-width)))))))))))

(ert-deftest opencode-test-result-in-a-turn-without-reply-live ()
  "A turn streamed that ends on a program's call showing its result, with no reply, shows it open."
  (opencode-test-with-results
    (opencode-test-with-transcript (opencode-test-group-turn 1)
      (let* ((id (opencode-test-session))
             (step '((assistantMessageID . "msg_2285b2b4b001N3zm6O9ruFeEvi")))
             (call '((id . "toolu_01RSs9RyJT5C9RbhkuabPiMN")))
             (state (alist-get 'state (opencode-test-threads-program)))
             (opencode-render-table-function #'opencode-test-fill-table))
        (with-current-buffer (opencode-test-open id)
          (opencode-test-dispatch
           (append
            (opencode-test-inbox-events id "msg_2285acba3001TNLSZM2md7NN3X" "/threads")
            (list (opencode-test-event id "session.execution.started" "evt_t01")
                  (apply #'opencode-test-event id "session.step.started" "evt_t02" step)
                  (apply #'opencode-test-event id "session.tool.input.started" "evt_t03"
                         '(name . "execute") (append call step))
                  (apply #'opencode-test-event id "session.tool.called" "evt_t04"
                         `(input . ,(alist-get 'input state)) (append call step))
                  (apply #'opencode-test-event id "session.tool.progress" "evt_t05"
                         '(metadata (toolCalls ((tool . "lists.get") (status . "completed"))
                                               ((tool . "lists.set") (status . "running"))))
                         (append call step))
                  (apply #'opencode-test-event id "session.tool.success" "evt_t06"
                         `(content . ,(alist-get 'content state))
                         `(metadata . ,(alist-get 'metadata state)) (append call step)))))
          ;; The turn ends with no reply.
          (opencode-test-turn id "succeeded")
          (let* ((block (opencode-block "toolu_01RSs9RyJT5C9RbhkuabPiMN"))
                 (shown (nth 1 (overlay-get block 'opencode-children))))
            (should (equal (opencode-block-shows-result-p block) '(1)))
            (should (overlay-get block 'opencode-expanded))
            (should (overlay-get shown 'opencode-expanded))
            (should-not (overlay-get block 'opencode-group))
            (should (eql (opencode-test-count "First of the list" (opencode-test-visible-text)) 1))
            (should (= (opencode-test-expansion-width shown) (window-body-width)))))))))

(ert-deftest opencode-test-result-keeps-the-faces-of-its-cells ()
  "A face a package keeps on text of a cell of its result shows in the table, over Markdown's."
  (opencode-test-with-results
    (opencode-test-with-transcript
        (list (opencode-test-prompt "msg_g01u" "Question 1")
              (opencode-test-step "msg_g01a" (opencode-test-result-program "call_g01p")
                                  (opencode-test-group-tool "call_g01l" "lists_set" "completed" '((review . t)))
                                  '((type . "text") (text . "Answer 1.")))
              (opencode-test-idle "msg_g01i"))
      (let ((opencode-test-result-table
             (concat "| # | Status |\n|---|---|\n| 1 | " (opencode-keep-face "V" 'success) " done |\n| 22 | "
                     (opencode-keep-face "W" 'warning) " open |")))
        (with-current-buffer (opencode-test-open (opencode-test-session))
          (font-lock-ensure)
          (cl-flet ((faces (text nth)
                      (save-excursion
                        (let ((case-fold-search nil))
                          (goto-char (point-min))
                          (search-forward text nil nil nth)
                          (ensure-list (get-text-property (match-beginning 0) 'face))))))
            ;; Under a program's call and under a direct one, the table aligned in place.
            (dolist (nth '(1 2))
              (should (eq (car (faces "V" nth)) 'success))
              (should (eq (car (faces "W" nth)) 'warning))
              ;; The words after them are the cell's, as Markdown shows them.
              (should-not (memq 'success (faces "done" nth)))
              (should (memq 'markdown-ts-table-cell (faces "done" nth))))
            ;; Fontified again, and the call closed and opened: still so.
            (font-lock-flush)
            (font-lock-ensure)
            (should (eq (car (faces "V" 1)) 'success))
            (opencode-collapse-block (opencode-block "call_g01l"))
            (opencode-expand-block (opencode-block "call_g01l"))
            (font-lock-ensure)
            (should (eq (car (faces "V" 2)) 'success))
            (should (eq (car (faces "W" 2)) 'warning))))))))

(ert-deftest opencode-test-structured-argument-described ()
  "A call whose only argument is a list or an object is described by its JSON, not as Lisp."
  (let ((items '((items ((id . 41) (title . "Fix the cache")) ((id . 42) (title . "Ship"))))))
    (should (equal (opencode-tool-description "lists_set" items)
                   "[{\"id\":41,\"title\":\"Fix the cache\"},{\"id\":42,\"title\":\"Ship\"}]"))
    (should (equal (opencode-tool-description "lists_set" '((name . "U1"))) "U1"))
    (should (equal (opencode-tool-description "lists_set" '((count . 3))) "3"))
    (should (equal (opencode-tool-description "lists_set" '((review . t) (count . 3))) "[2 args]"))
    ;; So does the line of a call a program made, and a call shown in full.
    (let ((line (substring-no-properties
                 (opencode--summary-text
                  (opencode-child-summary (list :type 'tool :child 0 :tool "lists_set" :path "lists.set"
                                                :status "completed" :input items))))))
      (should (string-search "[{\"id\":41," line))
      (should-not (string-search "(id . 41)" line)))
    (should (equal (opencode-format-tool-call "lists_set" items)
                   "lists_set [{\"id\":41,\"title\":\"Fix the cache\"},{\"id\":42,\"title\":\"Ship\"}]"))
    (should (equal (opencode-format-tool-call "lists_set" (append items '((review . t))))
                   "lists_set [items=[{\"id\":41,\"title\":\"Fix the cache\"},{\"id\":42,\"title\":\"Ship\"}], review=true]"))))

(defun opencode-test-program-transcript ()
  "Return a transcript whose latest turn runs the program of `opencode-test-program-content'."
  (append (opencode-test-group-turn 1)
          (list (opencode-test-prompt "msg_g02u" "Question 2")
                (opencode-test-step "msg_g02a" (opencode-test-program-content)
                                    '((type . "text") (text . "Answer 2."))))))

(ert-deftest opencode-test-program-first-child-redrawn ()
  "Redrawing a program's first child keeps it in the program's expansion, which collapses whole."
  (opencode-test-with-transcript (opencode-test-program-transcript)
    (with-current-buffer (opencode-test-open (opencode-test-session))
      (let* ((block (opencode-block "call_g02p"))
             (content (overlay-get block 'opencode-content-overlay))
             (child (car (overlay-get block 'opencode-children))))
        (should (equal (opencode-test-children block) '(0 1 program)))
        (opencode-replace-summary child "slack.get_user redrawn")
        (should (equal (opencode-test-summary-text child) "slack.get_user redrawn"))
        (should (= (overlay-start content) (overlay-end block)))
        (should (= (overlay-start child) (overlay-end block)))
        (opencode-collapse-block block)
        (should-not (opencode-test-children block))
        (should-not (string-search "redrawn" (buffer-substring-no-properties (point-min) (point-max))))))))

(ert-deftest opencode-test-program-upgraded-closes-whole ()
  "A program expanded when a later version loads closes whole on the next prompt, as a reload draws it."
  (opencode-test-with-transcript (opencode-test-program-transcript)
    (let ((id (opencode-test-session)))
      (with-current-buffer (opencode-test-open id)
        (let ((block (opencode-block "call_g02p")))
          (should (overlay-get block 'opencode-expanded))
          (opencode-blocks-upgrade)
          (should (= (overlay-start (overlay-get block 'opencode-content-overlay)) (overlay-end block)))
          (should (equal (opencode-test-look) (opencode-test-fresh-look id)))
          (opencode-test-dispatch (opencode-test-inbox-events id "msg_g03u" "Question 3"))
          (should-not (overlay-get block 'opencode-expanded)))
        (setq opencode-test-transcript
              (append opencode-test-transcript (list (opencode-test-prompt "msg_g03u" "Question 3"))))
        (let ((live (opencode-test-look))
              (fresh (opencode-test-fresh-look id)))
          (should (equal (nth 2 live) (nth 2 fresh)))
          (dotimes (index 2)
            (should (equal (opencode-test-before "Question 3" (nth index live))
                           (opencode-test-before "Question 3" (nth index fresh))))))))))

(ert-deftest opencode-test-group-catch-up-as-reload ()
  "Catching up after a reconnection groups as a buffer opened afresh does."
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (let* ((id (opencode-test-session))
           (buffer (opencode-test-open id)))
      (setq opencode-test-transcript
            (append opencode-test-transcript (opencode-test-group-turn 2) (opencode-test-group-turn 3 2)
                    (opencode-test-group-turn 4)))
      (opencode-test-reconnect)
      (with-current-buffer buffer
        (should (equal (mapcar #'cadr (opencode-test-groups)) '(3 3 2)))
        (should (equal (opencode-test-look) (opencode-test-fresh-look id)))))))

(ert-deftest opencode-test-group-revert-keeps-groups-and-point ()
  "Reverting draws the same groups, and a point at a group's summary stays there."
  (opencode-test-with-transcript (append (opencode-test-group-turn 1) (opencode-test-group-turn 2))
    (with-current-buffer (opencode-test-open (opencode-test-session))
      (let ((look (opencode-test-look)))
        (goto-char (overlay-start (opencode-test-group-at "3 blocks")))
        (forward-char 3)
        (let ((line (line-number-at-pos)))
          (revert-buffer)
          (should (equal (opencode-test-look) look))
          (should (= (line-number-at-pos) line))
          (should (opencode-test-group-at "3 blocks"))
          (should (eq (opencode-collapsible-at (point)) (opencode-test-group-at "3 blocks"))))))))

(ert-deftest opencode-test-group-expand-and-collapse ()
  "TAB on a group shows its blocks as they were; again, hides them, points coming back."
  (opencode-test-with-transcript (append (opencode-test-group-turn 1) (opencode-test-group-turn 2))
    (let ((buffer (opencode-test-open (opencode-test-session))))
      (with-current-buffer buffer
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (let ((group (opencode-test-group-at "3 blocks")))
            (goto-char (overlay-start group))
            (should-not (opencode-test-press buffer "TAB"))
            (should (overlay-get group 'opencode-expanded))
            (let ((visible (opencode-test-visible-text)))
              (should (string-search "Thinking about 1." visible))
              (should (string-search "README.md" visible))
              ;; The blocks show collapsed, as they were.
              (should-not (string-search "ok" (opencode-test-before "Answer 1." visible))))
            ;; A block of an open group expands and collapses as any.
            (goto-char (overlay-start (opencode-block "call_g01r")))
            (should-not (opencode-test-press buffer "TAB"))
            (should (overlay-get (opencode-block "call_g01r") 'opencode-expanded))
            ;; Collapsing the group brings a point it hides to its summary.
            (set-window-point (selected-window) (point))
            (opencode-collapse-block group)
            (should (= (point) (overlay-start group)))
            (should (= (window-point) (overlay-start group)))
            (should-not (string-search "README.md" (opencode-test-before "Answer 1." (opencode-test-visible-text))))
            ;; The expansion of its block hides with it.
            (should-not (string-search "ok" (opencode-test-before "Answer 1." (opencode-test-visible-text))))
            (should-not (opencode-test-press buffer "TAB"))
            (should (overlay-get group 'opencode-expanded))
            (should (string-search "ok" (opencode-test-before "Answer 1." (opencode-test-visible-text))))
            ;; A click on its box toggles it.
            (opencode-mouse-toggle-block
             (list 'mouse-1 (list (selected-window) (1+ (overlay-start group)) '(0 . 0) 0 nil
                                  (1+ (overlay-start group)) nil nil nil nil)))
            (should-not (overlay-get group 'opencode-expanded))
            ;; TAB elsewhere moves over the blocks it hides.
            (goto-char (opencode-test-find "Question 1"))
            (should-not (opencode-test-press buffer "TAB"))
            (should (= (point) (overlay-start group)))
            (goto-char (opencode-test-find "Answer 1."))
            (should-not (opencode-test-press buffer "TAB"))
            (should (= (point) (overlay-start (opencode-block (opencode-reasoning-key "msg_g02a" 0)))))))))))

(ert-deftest opencode-test-group-keeps-points ()
  "Grouping brings the points its blocks held to its summary, and leaves the others at their text."
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (let* ((id (opencode-test-session))
           (buffer (opencode-test-open id)))
      (with-current-buffer buffer
        (save-window-excursion
          (let* ((top (selected-window))
                 (bottom (split-window top)))
            (set-window-buffer top buffer)
            (set-window-buffer bottom buffer)
            (goto-char (+ 3 (opencode-test-find "README.md")))
            (set-window-point top (point))
            (set-window-point bottom (+ 2 (opencode-test-find "Answer 1.")))
            (set-window-start bottom (save-excursion (goto-char (overlay-start (opencode-block "call_g01s")))
                                                     (pos-bol))
                              t)
            (opencode-test-dispatch (opencode-test-inbox-events id "msg_g02u" "Question 2"))
            (let ((group (opencode-test-group-at "3 blocks")))
              (should (= (point) (overlay-start group)))
              (should (= (window-point top) (overlay-start group)))
              (should (= (window-point bottom) (+ 2 (opencode-test-find "Answer 1."))))
              (should (= (window-start bottom) (overlay-start group))))))))))

(ert-deftest opencode-test-group-waits-for-blocks-done ()
  "A block running or waiting on the user joins no group until done, then its turn groups again."
  (opencode-test-with-transcript (opencode-test-group-turn 1)
    (let* ((id (opencode-test-session))
           (step '((assistantMessageID . "msg_g02a"))))
      (with-current-buffer (opencode-test-open id)
        (opencode-test-dispatch
         (append
          (opencode-test-inbox-events id "msg_g02u" "Question 2")
          (list (opencode-test-event id "session.execution.started" "evt_g02s")
                (apply #'opencode-test-event id "session.step.started" "evt_g02b" step))
          (apply #'append
                 (mapcar (lambda (call)
                           (list (apply #'opencode-test-event id "session.tool.called" (format "evt_%s_c" call)
                                        `(id . ,call) '(name . "shell") '(input (command . "make check")) step)
                                 (apply #'opencode-test-event id "session.tool.success" (format "evt_%s_s" call)
                                        `(id . ,call) '(content ((type . "text") (text . "ok"))) step)))
                         '("call_g02_1" "call_g02_2")))
          (list (apply #'opencode-test-event id "session.tool.called" "evt_g02_3c"
                       '(id . "call_g02_3") '(name . "shell") '(input (command . "rm junk")) step)
                `((type . "permission.asked")
                  (data (id . "per_g02") (sessionID . ,id) (action . "shell") (resources "rm junk")
                        (source (type . "tool") (messageID . "msg_g02a") (id . "call_g02_3")))))))
        (should (plist-get (opencode-block-data (opencode-block "call_g02_3")) :waiting))
        ;; A prompt steering the turn while the call waits.
        (opencode-test-dispatch (opencode-test-inbox-events id "msg_g02v" "Steer"))
        (should (equal (mapcar #'cadr (opencode-test-groups)) '(3 2)))
        (should-not (overlay-get (opencode-block "call_g02_3") 'opencode-group))
        (should (string-search "rm junk" (opencode-test-visible-text)))
        ;; A request coming to a block of a group takes it out.
        (let ((member (opencode-block "call_g02_2")))
          (opencode-block-update member :waiting t)
          (should-not (overlay-get member 'opencode-group))
          (should (equal (mapcar #'cadr (opencode-test-groups)) '(3)))
          (opencode-block-update member :waiting nil)
          (should (equal (mapcar #'cadr (opencode-test-groups)) '(3 2))))
        (opencode-test-dispatch
         (list `((type . "permission.replied")
                 (data (sessionID . ,id) (requestID . "per_g02") (reply . "once")))
               (apply #'opencode-test-event id "session.tool.success" "evt_g02_3s"
                      '(id . "call_g02_3") '(content ((type . "text") (text . "ok"))) step)))
        (should (equal (mapcar #'cadr (opencode-test-groups)) '(3 3)))
        (should-not (string-search "rm junk" (opencode-test-visible-text)))))))

(ert-deftest opencode-test-group-expanded-stays-expanded ()
  "A group the user expanded stays expanded when its turn groups again."
  (opencode-test-with-transcript (append (opencode-test-group-turn 1 3) (opencode-test-group-turn 2))
    (with-current-buffer (opencode-test-open (opencode-test-session))
      (let ((group (opencode-test-group-at "3 blocks")))
        (opencode-expand-block group)
        (opencode-block-update (opencode-block "call_g01_3") :waiting t)
        (should (equal (opencode-test-groups) '((" 󰌨  2 blocks  2 shell" 2 t))))
        (opencode-block-update (opencode-block "call_g01_3") :waiting nil)
        (should (equal (opencode-test-groups) '((" 󰌨  3 blocks  3 shell" 3 t))))))))

(ert-deftest opencode-test-group-upgrades-earlier-look ()
  "A buffer an earlier version drew takes this version's look in place, as drawn afresh."
  (opencode-test-with-transcript (append (opencode-test-group-turn 1) (opencode-test-group-turn 2))
    (let ((id (opencode-test-session)))
      (with-current-buffer (opencode-test-open id)
        (let ((inhibit-read-only t))
          ;; As drawn before: no groups, the whole line highlighted, the
          ;; prompts highlighted and helping, the summaries unboxed.
          (dolist (group (seq-filter #'opencode-group-p (overlays-in (point-min) (point-max))))
            (opencode--dissolve-group group))
          (dolist (overlay (overlays-in (point-min) (point-max)))
            (when (overlay-get overlay 'opencode-collapsible)
              (overlay-put overlay 'mouse-face 'highlight)
              (with-silent-modifications
                (remove-list-of-text-properties (overlay-start overlay) (overlay-end overlay)
                                                '(mouse-face opencode-box)))
              (overlay-put overlay 'opencode-summary nil)))
          (let ((start (opencode-test-find "Question 1")))
            (with-silent-modifications
              (add-text-properties start (+ start 10) '(mouse-face highlight help-echo "edit")))))
        (goto-char (opencode-test-find "README.md"))
        (should-not (opencode-test-groups))
        (opencode--unhighlight-sent-prompts)
        (opencode-blocks-upgrade)
        (should (= (point) (overlay-start (opencode-test-group-at "3 blocks"))))
        (should-not (get-text-property (opencode-test-find "Question 1") 'mouse-face))
        (should-not (get-text-property (opencode-test-find "Question 1") 'help-echo))
        (should-not (seq-some (lambda (overlay) (overlay-get overlay 'mouse-face))
                              (overlays-in (point-min) (point-max))))
        (should (get-text-property (1+ (overlay-start (opencode-block "call_g02r"))) 'mouse-face))
        (let ((look (opencode-test-look)))
          (should (equal look (opencode-test-fresh-look id))))))))

(ert-deftest opencode-test-group-replay-cost ()
  "Grouping the earlier turns of a long transcript adds little to rendering it."
  (let ((transcript (opencode-test-long-transcript 300)))
    (cl-flet ((render-time ()
                (opencode-test-with-transcript transcript
                  (garbage-collect)
                  (let ((start (float-time)))
                    (with-current-buffer (opencode-test-open (opencode-test-session))
                      (prog1 (- (float-time) start)
                        (should (= (length (opencode-test-groups))
                                   (if (eq (symbol-function 'opencode-group-earlier-turn) #'ignore)
                                       0 299)))))))))
      (let* ((grouped (render-time))
             (ungrouped (cl-letf (((symbol-function 'opencode-group-earlier-turn) #'ignore))
                          (render-time))))
        (message "Rendering 300 turns: %.3fs grouped, %.3fs ungrouped" grouped ungrouped)
        (should (< grouped (* 1.5 (+ ungrouped 0.05))))))))

(provide 'opencode-groups-test)
;;; opencode-groups-test.el ends here
