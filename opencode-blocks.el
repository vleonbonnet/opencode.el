;;; opencode-blocks.el --- Collapsible reasoning and tool blocks  -*- lexical-binding: t; -*-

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

;; Reasoning and tool calls are mostly output nobody reads (file reads,
;; thinking, command output), and fontifying all of it buries the answer.
;; Each is shown as one summary line instead, expanded on demand:
;;
;; - A reasoning block shows its size and a one-line preview, updated on
;;   every streamed delta.  Anthropic can return a block only as a
;;   signature; its undocumented header names the kind, so such blocks
;;   read "thinking hidden" or, in the attention face, "progress update
;;   hidden".  A progress update is a note the agent wrote for the user,
;;   of which the provider returns only a summary: it is shown as prose
;;   once it ends, under a label saying so.
;; - A tool block shows an icon, a boxed kind and a description, colored
;;   by status: blue while running, orange while waiting on the user,
;;   the error face on failure.  Formatting a diff or a patch waits for
;;   expansion.
;; - A code mode program's block holds the tool calls the program makes,
;;   which its metadata lists, as child blocks, and its JavaScript as
;;   the last.
;;
;; The arrow is an overlay `before-string', never buffer text: text on an
;; overlay boundary drifts out from under it when edited.  Summaries are
;; `verbatim' so a command or path is never read as Markdown.  Each
;; window shows a summary cut to its own width (see the fitting section).

;;; Code:

(require 'opencode-changes)
(require 'opencode-common)
(require 'opencode-look)
(require 'opencode-render)
(require 'opencode-jobs)

(defcustom opencode-tool-summary-max-width 500
  "Most characters kept in a collapsed summary line.
Only an upper bound on the text; each window shows what fits."
  :type 'integer
  :group 'opencode)

(defcustom opencode-question-summary-width 100
  "Characters an answered question summary aims for, answers included."
  :type 'integer
  :group 'opencode)

(defcustom opencode-tool-summary-functions nil
  "Alist of tool names and functions describing their calls.
Each function receives the call input and returns the description shown
after the tool's boxed label, or nil for the default description."
  :type '(alist :key-type string :value-type function)
  :group 'opencode)

(defcustom opencode-tool-display-functions nil
  "Alist of tool names and functions displaying their calls in full.
Each function receives the call input and returns the text an expanded
block shows for the call, or nil for the default display.  The text is
read as Markdown unless marked with `opencode-fontify-as'."
  :type '(alist :key-type string :value-type function)
  :group 'opencode)

(defcustom opencode-tool-result-functions nil
  "Alist of tool names and functions showing what their calls returned.
Each function receives the data of a call's block, a plist, in the
buffer of its session: :tool, :input and :status, with :output and
:metadata as far as the service reported them, and :key, the call's
ID; for a call a code mode program made, which reports neither output
nor metadata, :key is the program's and :child the call's place among
its calls.  It returns the text the call shows as its result once it
completed, or nil to show the call as any other.

A call that shows a result shows it open, in place of its usual
expansion, while its turn is the latest.  It closes as its turn becomes
an earlier one and joins a group there, as a code mode program does;
opened again, it shows the result.  A call of a code mode program shows
it under its line in the program's block.  The text is read as Markdown
unless marked with `opencode-fontify-as'; a part of it marked with
`opencode-editable' is text the user edits in place.

A function may answer from what its package knows rather than from the
call alone; `opencode-refresh-tool-blocks' then draws the calls again
once that changed."
  :type '(alist :key-type string :value-type function)
  :group 'opencode)

(defcustom opencode-show-tool-output nil
  "When non-nil, write the output of finished tools below their summary."
  :type 'boolean
  :group 'opencode)

(defvar-local opencode--blocks nil
  "Hash table of block keys to their summary overlays.
Reasoning keys are \"MESSAGE/r/ORDINAL\", tool keys are call IDs.")

(defvar opencode-blocks-attach-functions nil
  "Functions called with each newly inserted tool block overlay.
Pending permissions and questions use it to mark the block they belong to.")

(defvar opencode-blocks-finished-functions nil
  "Functions called with a tool block overlay once its call has finished.")

(defvar opencode-collapsible-keymap
  (let ((map (make-sparse-keymap)))
    (keymap-set map "<mouse-1>" #'opencode-mouse-toggle-block)
    (keymap-set map "TAB" #'opencode-toggle-block)
    map)
  "Keymap of collapsible summary lines.
TAB toggles the block anywhere on the line, a click on its box only:
elsewhere on the line, a click does what it does in other text, and RET
quotes the line as on any line of the transcript (see
`opencode-old-input-function').")

;; Loaded over an earlier version, whose RET toggled the block, this one
;; leaves RET to quote the line.
(when (eq (keymap-lookup opencode-collapsible-keymap "RET") #'opencode-toggle-block)
  (keymap-unset opencode-collapsible-keymap "RET" t))

(defun opencode-blocks-ensure ()
  "Initialize the block table of this buffer."
  (unless (hash-table-p opencode--blocks)
    (setq opencode--blocks (make-hash-table :test #'equal))))

(defun opencode-block (key)
  "Return the live summary overlay of block KEY, or nil."
  (when-let* (((hash-table-p opencode--blocks))
              (overlay (gethash key opencode--blocks)))
    (and (overlay-buffer overlay) overlay)))

(defun opencode-block-data (overlay)
  "Return the data plist of block OVERLAY."
  (overlay-get overlay 'opencode-data))

(defun opencode-reasoning-key (message-id ordinal)
  "Return the block key of reasoning ORDINAL of assistant MESSAGE-ID."
  (format "%s/r/%d" message-id ordinal))

(defun opencode-tool-blocks ()
  "Return the live tool block overlays of this buffer."
  (let (overlays)
    (when (hash-table-p opencode--blocks)
      (maphash (lambda (_key overlay)
                 (when (and (overlay-buffer overlay)
                            (eq (plist-get (opencode-block-data overlay) :type) 'tool))
                   (push overlay overlays)))
               opencode--blocks))
    overlays))

(defun opencode-question-call-running-p (id)
  "Return non-nil when call ID of this session is the question tool's, shown running.
The service leaves it running when it stops before the user answered,
and runs it again once restarted: the same call then asks the same
question, under new request IDs.  Another tool's call may have acted
before it asked, so it fails instead."
  (when-let* ((overlay (and id (opencode-block id)))
              (data (opencode-block-data overlay)))
    (and (equal (plist-get data :tool) "question")
         (equal (plist-get data :status) "running"))))

;;;; Disclosure arrows

(defun opencode-disclosure-string (expanded face)
  "Return the arrow of an EXPANDED or collapsed block, colored by FACE."
  (let ((text (propertize (if expanded "▾ " "▸ ")
                          'face `(:foreground ,(face-foreground face nil t)))))
    (add-face-text-property 0 1 'opencode-disclosure nil text)
    text))

;;;; Summaries

(defun opencode-tool-icon (tool &optional input)
  "Return the Nerd Font icon of TOOL called with INPUT."
  (pcase tool
    ("read" "\uf0f6")                          ; nf-fa-file_text_o
    ("write" "\uf15c")                         ; nf-fa-file_text
    ("edit" "\uf040")                          ; nf-fa-pencil
    ("patch" "\uf4d2")                         ; nf-fa-puzzle_piece
    ("shell" "\ue795")                         ; nf-dev-terminal
    ("grep" "\uf002")                          ; nf-fa-search
    ("glob" "\uf0c5")                          ; nf-fa-files_o
    ((or "websearch" "webfetch" "fetch") "\uf0ac") ; nf-fa-globe
    ("question" "\uf059")                      ; nf-fa-question_circle
    ("skill" "\uf02d")                         ; nf-fa-book
    ("execute" "\uf121")                       ; nf-fa-code
    ("subagent" (if (equal (alist-get 'agent input) "explore")
                    "\uf14e"                   ; nf-fa-compass
                  "\U000F06A9"))               ; nf-md-robot
    (_ "\uf0ad")))                             ; nf-fa-wrench

(defun opencode-tool-short-label (tool)
  "Return the boxed label of TOOL; MCP tools keep their last name segment."
  (pcase tool
    ("websearch" "search")
    ("webfetch" "fetch")
    ("execute" "code")
    (_ tool)))

(defun opencode-boxed-label (icon label face)
  "Return ICON in an inverse box and LABEL in a bordered box, colored as FACE.
Both make one box, the box a click on a block's summary toggles it on.
Under the mouse, Emacs draws text in its `mouse-face' alone, not over
its face, so the box's `mouse-face' is the icon's face, box and slant
included: the icon stays as it is and the label fills with the color,
every glyph keeping its width."
  (let* ((foreground (face-foreground face nil t))
         (box (list :color foreground))
         (icon-face (list :foreground foreground :background (face-background 'default nil t)
                          :inverse-video t :box box :slant 'italic))
         (box-face (list :box box :slant 'italic)))
    ;; One `mouse-face' object, so that both highlight as one.
    (concat (propertize (format " %s " icon) 'face icon-face 'font-lock-face icon-face
                        'mouse-face icon-face 'opencode-box t)
            (propertize (format " %s " label) 'face box-face 'font-lock-face box-face
                        'mouse-face icon-face 'opencode-box t))))

(defun opencode--generic-tool-description (input)
  "Describe INPUT by its only value, or by its number of arguments.
The value shows as `opencode--input-value-text' writes it: a list or an
object as JSON, as an expanded call shows its arguments."
  (if (= 1 (length input))
      (opencode--input-value-text (cdar input))
    (format "[%d args]" (length input))))

(defun opencode--patch-description (patch-text)
  "Return the first file named by PATCH-TEXT, or \"patch\"."
  (or (and (stringp patch-text)
           (save-match-data
             (and (string-match "^\\*\\*\\* \\(?:Add\\|Update\\|Delete\\) File: \\(.+\\)$" patch-text)
                  (match-string 1 patch-text))))
      "patch"))

(defun opencode-question-label (question)
  "Return QUESTION's header, or its text when it has none."
  (let ((header (alist-get 'header question)))
    (if (and header (not (string-empty-p header))) header (alist-get 'question question))))

(defun opencode-question-description (input)
  "Describe question tool INPUT by its question, or by a batch's headers."
  (let ((questions (alist-get 'questions input)))
    (or (if (cdr questions)
            (mapconcat #'opencode-question-label questions "; ")
          (alist-get 'question (car questions)))
        "question")))

(defun opencode-question-answer-description (input answers)
  "Describe INPUT's questions, each followed by its entry of ANSWERS.
Questions are shortened so the answers stay within the summary width."
  (let* ((questions (alist-get 'questions input))
         (single (null (cdr questions))))
    (string-join
     (cl-loop for question in questions
              for index from 0
              for answer = (nth index answers)
              for text = (if answer (string-join answer ", ") "unanswered")
              for label = (string-trim
                           (replace-regexp-in-string
                            "[ \t\n\r]+" " "
                            (or (if single (alist-get 'question question)
                                  (opencode-question-label question))
                                "")))
              for width = (if single
                              (max 20 (- opencode-question-summary-width 25 (length text)))
                            30)
              collect (format "%s → %s"
                              (if (> (length label) width)
                                  (concat (string-trim-right (substring label 0 (1- width))) "…")
                                label)
                              text))
     "; ")))

(defun opencode-field-body (field)
  "Return the Markdown body FIELD carries, trimmed, or nil when it has none.
FIELD is a form's field, or a question of the question tool's input,
which carries the same body: what the user needs to answer it, shown
in full before it."
  (let ((body (alist-get 'body field)))
    (and (stringp body) (not (string-blank-p body)) (string-trim body))))

(defun opencode-question-bodies (input)
  "Return the bodies of question tool INPUT's questions as one text, or nil.
Each is Markdown the agent wrote for the user before its question: the
transcript shows them as the agent's text, above the call's block (see
`opencode-question-body-above')."
  (when-let* (((listp input))
              (bodies (seq-keep #'opencode-field-body (alist-get 'questions input))))
    (string-join bodies "\n\n")))

(defun opencode-call-tool-function (functions tool input)
  "Call the function FUNCTIONS, an alist, has for TOOL with INPUT.
Return its value, or nil when TOOL has none or it fails: a package's
description must not keep a block, or the permission it waits on, from
showing."
  (when-let* ((function (cdr (assoc tool functions))))
    (condition-case err
        (funcall function input)
      (error
       (message "OpenCode %s description failed: %s" tool
                (truncate-string-to-width (error-message-string err) 200 nil nil "…"))
       nil))))

(defun opencode-tool-result (data)
  "Return the text tool block DATA shows open as what its call returned, or nil.
The function of `opencode-tool-result-functions' for its tool gives it,
once the call completed; one that fails gives nothing, and the call
shows as any other."
  (when-let* (((eq (plist-get data :type) 'tool))
              (function (alist-get (plist-get data :tool) opencode-tool-result-functions nil nil #'equal))
              ((equal (plist-get data :status) "completed"))
              ((not (eq (plist-get data :child) 'program))))
    (condition-case err
        (let ((text (funcall function data)))
          (and (stringp text) (not (string-blank-p text)) text))
      (error
       (message "OpenCode %s result failed: %s" (plist-get data :tool)
                (truncate-string-to-width (error-message-string err) 200 nil nil "…"))
       nil))))

(defun opencode-tool-description (tool input)
  "Return the raw, possibly multi-line, description of TOOL called with INPUT."
  (or (opencode-call-tool-function opencode-tool-summary-functions tool input)
      (let-alist input
        (pcase tool
          ((or "read" "write" "edit")
           (or (and .path (opencode-relative-path-for-display .path)) "?"))
          ("patch" (opencode--patch-description .patchText))
          ("shell" (or .command "?"))
          ((or "grep" "glob") (format "%S" (or .pattern "?")))
          ("websearch" (format "%S" (or .query "?")))
          ("webfetch" (or .url "?"))
          ("fetch" (format "%s %s" (or .method "GET") (or .url "?")))
          ("question" (opencode-question-description input))
          ("skill" (or .id "?"))
          ("execute" (or (and (stringp .code) (car (split-string (string-trim .code) "\n")))
                         (opencode--generic-tool-description input)))
          ("subagent" (format "%s: %s" (capitalize (or .agent "subagent")) (or .description "")))
          (_ (opencode--generic-tool-description input))))))

(defun opencode-tool-summary (tool input face &optional status-icon description note label)
  "Return the one-line summary of TOOL called with INPUT, colored as FACE.
STATUS-ICON goes between the boxed label and the description, which
DESCRIPTION replaces; NOTE follows the description.  LABEL, when
non-nil, replaces the tool's own in the box.  Whitespace is flattened
so a multi-line argument cannot break the line.  A failing description
falls back to the generic one: the block must exist for a permission to
expand it."
  (let* ((description
          (or description
              (condition-case err
                  (opencode-tool-description tool input)
                (error
                 (message "OpenCode %s summary failed: %s" tool
                          (truncate-string-to-width (error-message-string err) 200 nil nil "…"))
                 (opencode--generic-tool-description input)))))
         (full (concat (opencode-boxed-label (opencode-tool-icon tool input)
                                             (or label (opencode-tool-short-label tool)) face)
                       (when status-icon (concat " " status-icon))
                       " "
                       (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " (or description "")))
                       (when note (concat " · " note)))))
    (if (> (length full) opencode-tool-summary-max-width)
        (concat (substring full 0 opencode-tool-summary-max-width) "…")
      full)))

(defun opencode-pending-prompt-icon ()
  "Return the icon of a block waiting on the user: that of the waiting status.
See `opencode-session-status-icons'."
  (opencode-session-status-glyph 'waiting))

(defun opencode-tool-error-info (error)
  "Return (KIND . SOURCE) describing tool ERROR, an alist with `type' and `message'."
  (let ((type (or (alist-get 'type error) ""))
        (message (or (alist-get 'message error) "")))
    (cond
     ((equal type "permission.rejected") '(rejected . "you"))
     ((string-prefix-p "permission." type) '(blocked . "an OpenCode permission rule"))
     ((string-match "\\`\\[\\([^]]+\\)\\]" message)
      (cons 'blocked (format "plugin %s" (match-string 1 message))))
     ((equal message "dismissed") '(dismissed . "you"))
     ((equal type "aborted") '(interrupted))
     (t '(failed)))))

(defun opencode-tool-error-message (error)
  "Return a readable failure message for tool ERROR."
  (pcase-let ((`(,kind . ,source) (opencode-tool-error-info error))
              (message (or (alist-get 'message error) "")))
    (pcase kind
      ('rejected (if (string-empty-p message) "Rejected"
                   (format "Rejected: %s" message)))
      ('blocked (format "Blocked by %s: %s" source
                        (if (string-match "\\`\\[[^]]+\\][[:space:]]*" message)
                            (substring message (match-end 0))
                          message)))
      ('dismissed "Question dismissed")
      ('interrupted "Interrupted")
      (_ (format "Failed: %s" message)))))

(defun opencode-tool-error-summary (tool input error &optional note description)
  "Return TOOL's summary for INPUT with a status icon for ERROR, then NOTE.
DESCRIPTION, when non-nil, replaces the description of INPUT."
  (let ((icon (propertize (if (memq (car (opencode-tool-error-info error))
                                    '(blocked rejected dismissed))
                              "\uf05e"          ; nf-fa-ban
                            "\uf057")           ; nf-fa-times_circle
                          'face 'error 'font-lock-face 'error)))
    (opencode-tool-summary tool input 'error icon description note)))

(defun opencode-tool-background-outcome (data)
  "Return how the background job of block DATA ended, or nil while running.
The value is (TEXT . FAILED), for a launch or its completion block.
A command that exited non-zero, was killed or timed out failed."
  (when-let* ((state (or (plist-get data :background-state) (plist-get data :job-state)))
              ((not (equal state "running"))))
    (let-alist (or (plist-get data :job-metadata) (plist-get data :metadata))
      (pcase state
        ("completed"
         (cond (.timeout '("timed out" . t))
               (.signal (cons (format "killed by %s" .signal) t))
               ((and (numberp .exit) (/= .exit 0)) (cons (format "exited with code %d" .exit) t))
               (t '("finished"))))
        ("error" '("failed" . t))
        (_ (cons state t))))))

(defun opencode-tool-background-note (data)
  "Return the note ending the summary of tool block DATA about background jobs.
A shell command or subagent the model ran in the background ends its
call at once, still running: its block says so.  Once the job ends, its
launch and completion blocks say how it ended.  Other blocks get nil."
  (if-let* ((outcome (opencode-tool-background-outcome data)))
      (concat (car outcome) " in the background")
    (and (member (plist-get data :tool) '("shell" "subagent"))
         (equal (plist-get data :status) "completed")
         (equal (alist-get 'status (plist-get data :metadata)) "running")
         "in the background")))

;;;; Code mode programs

;; In code mode, the model calls one tool, execute, whose input is a
;; JavaScript program, and the program calls the other tools.  The
;; call's metadata lists those calls in `toolCalls' as they start and
;; end, each with its path in the program, such as slack.send_message,
;; its status and its input.  The program's block holds them as child
;; blocks, each drawn as its tool's call would be, through the
;; functions of `opencode-tool-summary-functions' and
;; `opencode-tool-display-functions', and the program as the last.  It
;; is expanded while its turn is the latest, as the calls would show
;; made directly, and collapsed once a later prompt is written, as
;; groups are made.  The children are drawn from the block's data with
;; its expansion, so a transcript written again shows them alike; the
;; children expanded are remembered on the block.  A permission one of
;; the calls asks names it as the service does, slack_send_message, and
;; comes from the execute call.

(defvar opencode--replaying)

(defun opencode-execute-call-name (path)
  "Return the tool name of PATH, a tool's path in a code mode program.
Permissions and `opencode-tool-summary-functions' name it so: the
service joins a tool's namespace and name with \"_\" where a program
joins them with \".\"."
  (string-replace "." "_" path))

(defun opencode-execute-calls (metadata)
  "Return the tool calls listed in METADATA of a code mode program, in start order.
Each is an alist with the call's `tool' path, `status' and `input'."
  (let ((calls (alist-get 'toolCalls metadata)))
    (and (proper-list-p calls)
         (seq-filter (lambda (call) (and (consp call) (stringp (alist-get 'tool call)))) calls))))

(defun opencode-execute-container-p (data)
  "Return non-nil when block DATA is that of a code mode program, which holds child blocks."
  (and (equal (plist-get data :tool) "execute")
       (not (plist-get data :child))))

(defun opencode-execute-failed-p (data)
  "Return non-nil when tool block DATA is a code mode program that failed.
A program that throws still ends its call as a success, its metadata
saying it failed."
  (and (opencode-execute-container-p data)
       (eq (alist-get 'error (plist-get data :metadata)) t)))

(defun opencode--call-description (name input)
  "Return the description of a call of tool NAME with INPUT, or nil.
The function of `opencode-tool-summary-functions' for NAME gives it,
else, when there is INPUT, the built-in one."
  (or (opencode-call-tool-function opencode-tool-summary-functions name input)
      (and input (opencode-tool-description name input))))

(defun opencode-execute-call-description (call)
  "Return the one-line description of CALL, a tool call of a code mode program.
The function of `opencode-tool-summary-functions' for its tool gives it,
else its path followed by the built-in description of its input."
  (let-alist call
    (let ((name (opencode-execute-call-name .tool)))
      (or (opencode-call-tool-function opencode-tool-summary-functions name .input)
          (if .input (concat .tool " " (opencode-tool-description name .input)) .tool)))))

(defun opencode-execute-description (input metadata)
  "Return the description of the code mode program INPUT whose call has METADATA.
A program that made one call is described as that call, one that made
several as a group is: how many calls, then how many of each tool.
Before its first call, it is described by its first line."
  (let ((calls (opencode-execute-calls metadata)))
    (cond
     ((null calls) (opencode-tool-description "execute" input))
     ((null (cdr calls)) (opencode-execute-call-description (car calls)))
     (t (let (counts)
          (dolist (call calls)
            (let ((entry (assoc (alist-get 'tool call) counts)))
              (if entry
                  (cl-incf (cdr entry))
                (push (cons (alist-get 'tool call) 1) counts))))
          (concat (format "%d calls · " (length calls))
                  (mapconcat (lambda (entry) (format "%d %s" (cdr entry) (car entry)))
                             (nreverse counts) " · ")))))))

(defun opencode--execute-summary (data)
  "Return the description of tool block DATA when it runs a code mode program, else nil.
A failing description gives nil, so the block keeps the default one."
  (when (opencode-execute-container-p data)
    (condition-case err
        (opencode-execute-description (plist-get data :input) (plist-get data :metadata))
      (error
       (message "OpenCode execute summary failed: %s"
                (truncate-string-to-width (error-message-string err) 200 nil nil "…"))
       nil))))

(defun opencode-execute-failures-note (metadata)
  "Return the note counting the failed calls listed in code mode METADATA, or nil."
  (let ((failed (seq-count (lambda (call) (equal (alist-get 'status call) "error"))
                           (opencode-execute-calls metadata))))
    (when (> failed 0)
      (opencode-face-string (format "%d failed" failed) 'error))))

(defun opencode--json-value (value)
  "Return VALUE, read from the service's JSON, ready for `json-serialize'.
The service's arrays are read as lists, its null and false as nil."
  (cond ((null value) :null)
        ((and (consp value) (consp (car value)) (symbolp (caar value)))
         (mapcar (lambda (pair) (cons (car pair) (opencode--json-value (cdr pair)))) value))
        ((consp value) (vconcat (mapcar #'opencode--json-value value)))
        (t value)))

(defun opencode--input-value-text (value)
  "Return VALUE, an argument of a tool call, as text: a string as it is, else JSON."
  (if (stringp value)
      value
    (condition-case nil
        (decode-coding-string (json-serialize (opencode--json-value value)) 'utf-8)
      (error (format "%S" value)))))

(defun opencode-execute-input-lines (input &optional resources)
  "Return INPUT, the arguments of a tool call, as verbatim lines.
Each argument is a line of its name and value, a multi-line value going
indented under its name.  Without arguments, RESOURCES other than \"*\"
are listed.  Nil when there is nothing to show."
  (let ((lines (if input
                   (mapcar (lambda (pair)
                             (let ((value (opencode--input-value-text (cdr-safe pair))))
                               (if (string-search "\n" value)
                                   (concat (format "%s:\n" (car-safe pair))
                                           (mapconcat (lambda (line) (concat "  " line))
                                                      (split-string (string-trim-right value) "\n") "\n"))
                                 (format "%s: %s" (car-safe pair) value))))
                           input)
                 (when-let* ((shown (remove "*" resources)))
                   (list (concat "resources: " (string-join shown ", ")))))))
    (when lines
      (opencode-fontify-as (string-join lines "\n") 'verbatim))))

(defun opencode-execute-call-display (name input &optional resources)
  "Return the full display of a code mode program's call of tool NAME with INPUT.
The function of `opencode-tool-display-functions' for NAME gives it,
else the arguments, one per line, or RESOURCES without arguments; nil
when there is nothing to show."
  (or (opencode-call-tool-function opencode-tool-display-functions name input)
      (opencode-execute-input-lines input resources)))

(defun opencode-execute-program (input)
  "Return the program of code mode INPUT as a JavaScript code block."
  (opencode-fenced-block (or (alist-get 'code input) (format "%S" input)) "javascript"))

(defun opencode-block-calls-p (data tools)
  "Return non-nil when tool block DATA calls one of TOOLS, itself or from its program."
  (or (member (plist-get data :tool) tools)
      (and (opencode-execute-container-p data)
           (seq-some (lambda (call) (member (opencode-execute-call-name (alist-get 'tool call)) tools))
                     (opencode-execute-calls (plist-get data :metadata))))))

;;;;; Child blocks

(defun opencode--waiting-call (calls action)
  "Return the index in CALLS of the last one running a call of tool ACTION, or nil."
  (let (found)
    (seq-do-indexed (lambda (call index)
                      (when (and (equal (alist-get 'status call) "running")
                                 (equal (opencode-execute-call-name (alist-get 'tool call)) action))
                        (setq found index)))
                    calls)
    found))

(defun opencode-execute-children (data)
  "Return the data of the child blocks of code mode block DATA, in order.
Each call the program made is one, keyed by its index, and the program
the last, keyed `program'.  The call a pending permission is for
carries it; a permission for a call not listed yet gets a child of its
own, keyed `request', before the program.  Each has the program's :key,
which names the call permissions come from."
  (let* ((key (plist-get data :key))
         (calls (opencode-execute-calls (plist-get data :metadata)))
         (action (and (plist-get data :waiting) (plist-get data :waiting-action)))
         (waiting (and action (opencode--waiting-call calls action)))
         (request (and action
                       (list :waiting t :waiting-kind (plist-get data :waiting-kind)
                             :waiting-summary (plist-get data :waiting-summary)
                             :permission-display (plist-get data :permission-display)))))
    (append
     (seq-map-indexed
      (lambda (call index)
        (let-alist call
          (append (list :type 'tool :child index :key key :path .tool
                        :tool (opencode-execute-call-name .tool) :input .input
                        :status .status :failed (equal .status "error"))
                  (and (eql index waiting) request))))
      calls)
     (when (and action (not waiting))
       (list (append (list :type 'tool :child 'request :key key :path action :tool action
                           :input (plist-get data :waiting-input) :status "running")
                     request)))
     (list (list :type 'tool :child 'program :key key :tool "execute"
                 :input (plist-get data :input) :status (plist-get data :status)
                 :output (plist-get data :output)
                 :failed (or (plist-get data :error) (opencode-execute-failed-p data)))))))

(defun opencode-child-summary (data)
  "Return the summary line of DATA, a child block of a code mode program's block.
A call shows its path in its box, the program \"program\"."
  (let ((face (opencode-block-face data))
        (icon (cond ((plist-get data :waiting) (opencode-pending-prompt-icon))
                    ((plist-get data :failed) (opencode-face-string "\uf057" 'error))))) ; nf-fa-times_circle
    (if (eq (plist-get data :child) 'program)
        (opencode-tool-summary "execute" (plist-get data :input) face icon
                               (and (equal (plist-get data :status) "streaming") "…") nil "program")
      (opencode-tool-summary (plist-get data :tool) (plist-get data :input) face icon
                             (or (plist-get data :waiting-summary)
                                 (opencode--call-description (plist-get data :tool) (plist-get data :input))
                                 "")
                             nil (plist-get data :path)))))

(defun opencode-child-content (data)
  "Return the expansion of DATA, a child block of a code mode program's block.
A call shows as its tool's display shows it, or its pending permission;
the program shows with its output."
  (if (eq (plist-get data :child) 'program)
      (let ((output (plist-get data :output)))
        (string-join (delq nil (list (opencode-execute-program (plist-get data :input))
                                     (and output (not (string-empty-p output))
                                          (opencode-fenced-block output "text"))))
                     "\n"))
    (or (plist-get data :permission-display)
        (opencode-execute-call-display (plist-get data :tool) (plist-get data :input)))))

(defconst opencode--child-indent "  "
  "Indentation of the child blocks of a code mode program's block.")

(defun opencode--arrow (overlay expanded face)
  "Return the arrow of block OVERLAY, EXPANDED or not, colored by FACE, after its indentation."
  (concat (overlay-get overlay 'opencode-indent) (opencode-disclosure-string expanded face)))

(defun opencode--attach-children (overlay start)
  "Make child blocks of the lines from START, the expansion of code mode block OVERLAY.
Each line is that of one of its children (see `opencode-execute-children');
those expanded before are expanded again."
  (let ((children nil))
    (save-excursion
      (goto-char start)
      (dolist (data (opencode-execute-children (opencode-block-data overlay)))
        (let* ((line-start (point))
               (line-end (progn (forward-line 1) (point))))
          (push (opencode--collapsible-overlay line-start line-end
                                               (buffer-substring line-start (1- line-end))
                                               (opencode-block-face data) data overlay)
                children))))
    (setq children (nreverse children))
    (overlay-put overlay 'opencode-children children)
    (let ((open (overlay-get overlay 'opencode-open-children)))
      (dolist (child children)
        (when (memql (overlay-get child 'opencode-child-key) open)
          (opencode-expand-block child))))))

(defun opencode--delete-children (overlay)
  "Delete the child blocks of OVERLAY, whose expansion is about to go."
  (dolist (child (overlay-get overlay 'opencode-children))
    (dolist (fit (overlay-get child 'opencode-fit-overlays))
      (delete-overlay (cdr fit)))
    (when-let* ((content (overlay-get child 'opencode-content-overlay)))
      (delete-overlay content))
    (delete-overlay child))
  (overlay-put overlay 'opencode-children nil))

(defun opencode--child-toggled (overlay)
  "Note on its parent that child block OVERLAY was expanded or collapsed.
The parent remembers it, and its expansion covers the child's, which
may end it."
  (when-let* ((parent (overlay-get overlay 'opencode-parent))
              ((overlay-buffer parent)))
    (let ((key (overlay-get overlay 'opencode-child-key))
          (open (overlay-get parent 'opencode-open-children)))
      (overlay-put parent 'opencode-open-children
                   (if (overlay-get overlay 'opencode-expanded)
                       (cl-adjoin key open)
                     (remove key open))))
    (when-let* ((content (overlay-get parent 'opencode-content-overlay))
                ((overlay-buffer content)))
      (move-overlay content (overlay-start content)
                    (max (overlay-end content) (opencode--block-end overlay))))
    (opencode--refit-group-of parent)))

(defun opencode--child-anchor (overlay position)
  "Return where POSITION lies in the expansion of code mode block OVERLAY, or nil.
The value is (KEY . OFFSET): OFFSET characters into the child keyed
KEY, or into the expansion when KEY is nil."
  (when-let* ((content (overlay-get overlay 'opencode-content-overlay))
              ((overlay-buffer content))
              ((<= (overlay-start content) position))
              ((< position (overlay-end content))))
    (if-let* ((child (seq-find (lambda (child)
                                 (and (overlay-buffer child)
                                      (<= (overlay-start child) position)
                                      (< position (opencode--block-end child))))
                               (overlay-get overlay 'opencode-children))))
        (cons (overlay-get child 'opencode-child-key) (- position (overlay-start child)))
      (cons nil (- position (overlay-start content))))))

(defun opencode--child-position (overlay anchor)
  "Return the position ANCHOR names in the expansion of OVERLAY, or nil.
ANCHOR is a value of `opencode--child-anchor'; a child no longer there
counts as the expansion's start."
  (when-let* ((content (overlay-get overlay 'opencode-content-overlay))
              ((overlay-buffer content)))
    (if-let* ((key (car anchor))
              (child (seq-find (lambda (child) (eql (overlay-get child 'opencode-child-key) key))
                               (overlay-get overlay 'opencode-children))))
        (min (+ (overlay-start child) (cdr anchor)) (1- (opencode--block-end child)))
      (min (+ (overlay-start content) (if (car anchor) 0 (cdr anchor)))
           (max (overlay-start content) (1- (overlay-end content)))))))

(defun opencode--expansion-anchors (overlay)
  "Return the points and window starts in the expansion of OVERLAY, anchored to its children.
Each is (SET ANCHOR), SET a function of a position putting it back."
  (let ((anchors nil))
    (when-let* ((anchor (opencode--child-anchor overlay (point))))
      (push (list #'goto-char anchor) anchors))
    (dolist (window (get-buffer-window-list nil nil t))
      (when-let* ((anchor (opencode--child-anchor overlay (window-point window))))
        (push (list (lambda (position) (set-window-point window position)) anchor) anchors))
      (when-let* ((anchor (opencode--child-anchor overlay (window-start window))))
        (push (list (lambda (position)
                      (set-window-start window (save-excursion (goto-char position) (line-beginning-position)) t))
                    anchor)
              anchors)))
    anchors))

(defun opencode--restore-anchors (overlay anchors)
  "Put the points and window starts of ANCHORS back in the expansion of OVERLAY."
  (pcase-dolist (`(,set ,anchor) anchors)
    (when-let* ((position (opencode--child-position overlay anchor)))
      (funcall set position))))

(defun opencode--close-programs (from to)
  "Collapse the code mode blocks between FROM and TO, a turn becoming an earlier one.
And the calls showing open what they returned, open for that turn alone."
  (dolist (overlay (opencode-tool-blocks))
    (when (and (overlay-get overlay 'opencode-expanded)
               (<= from (overlay-start overlay)) (< (overlay-start overlay) to)
               (or (opencode-execute-container-p (opencode-block-data overlay))
                   (opencode-block-shows-result-p overlay)))
      (opencode-collapse-block overlay))))

(defun opencode-open-replayed-programs ()
  "Expand the code mode blocks of the latest turn written from the service.
A transcript is written collapsed; those of its latest turn show as
they did live, and so do its calls showing open what they returned."
  (dolist (overlay (opencode-tool-blocks))
    (when (overlay-get overlay 'opencode-open-pending)
      (overlay-put overlay 'opencode-open-pending nil)
      (when (and (null (opencode--earlier-turn (overlay-start overlay)))
                 (not (overlay-get overlay 'opencode-group)))
        (opencode-call-preserving-viewport (current-buffer)
                                           (lambda () (opencode-expand-block overlay)))))))

(add-hook 'opencode-session-replayed-hook #'opencode-open-replayed-programs)

;;;; Reasoning summaries

(defun opencode-reasoning-block-kind (native)
  "Return the block kind named by the Anthropic signature in reasoning NATIVE data.
The decoded header names the type as a length-prefixed string such as
\"thinking\" or \"narration\", the kind of a progress update.  The
format is undocumented; an unknown or malformed header gives nil."
  (let ((signature (alist-get 'signature native)))
    (when (stringp signature)
      (let ((head (ignore-errors
                    (base64-decode-string
                     (substring signature 0 (min 64 (- (length signature)
                                                       (mod (length signature) 4))))))))
        (save-match-data
          (when (and head
                     (string-match "B\\([\x01-\x20]\\)\\([a-z_]+\\)" head)
                     (= (aref (match-string 1 head) 0) (length (match-string 2 head))))
            (match-string 2 head)))))))

(defconst opencode-progress-update-kind "progress update"
  "Kind of a reasoning block that is a progress update, as the transcript names it.
A progress update is a note a Claude model writes for the user before a
tool call; the provider returns it as a thinking block, and its text as
a summary of a sentence or two.")

(defconst opencode-progress-update-icon "\xf0e5" ; nf-fa-comment_o
  "Icon of a progress update, in its label and in the box of one withheld.")

(defun opencode-reasoning-progress-p (native &optional progress)
  "Return non-nil when a reasoning block is a progress update.
PROGRESS is the service's mark of one, on the event ending the block and
on its stored part.  Parts stored before the service marked them have
none: the kind the signature in NATIVE data names tells instead."
  (or (and progress t)
      (equal (opencode-reasoning-block-kind native) "narration")))

(defun opencode-reasoning-hidden-kind (text native &optional progress)
  "Return the kind of a reasoning block whose TEXT the provider withheld.
That is `opencode-progress-update-kind' for a progress update, PROGRESS
or NATIVE telling it (see `opencode-reasoning-progress-p'), else the
kind NATIVE's signature names, such as \"thinking\".  Nil unless TEXT
is empty and the kind known."
  (when (string-empty-p (or text ""))
    (if (opencode-reasoning-progress-p native progress)
        opencode-progress-update-kind
      (opencode-reasoning-block-kind native))))

(defun opencode-progress-update-p (text native &optional progress)
  "Return non-nil when reasoning TEXT is a progress update the transcript shows.
PROGRESS and NATIVE tell a progress update (see
`opencode-reasoning-progress-p'); one whose TEXT the provider withheld
shows as a block of its kind instead."
  (and (not (string-empty-p (or text "")))
       (opencode-reasoning-progress-p native progress)))

(define-obsolete-function-alias 'opencode-narration-p #'opencode-progress-update-p "2.1.0")

(defun opencode-reasoning-preview (text)
  "Return a bounded one-line preview of reasoning TEXT.
The leading Markdown heading or emphasis wrapper is omitted; only enough
of TEXT is read to fill the summary."
  (save-match-data
    (let* ((text (or text ""))
           (end (length text))
           (limit (1+ (max 0 opencode-tool-summary-max-width)))
           (_ (string-match "\\`[ \t\r\n]*\\(?:#+[ \t]+\\)?\\(\\*\\*\\|__\\|`+\\|\\*\\|_\\)?" text))
           (pos (match-end 0))
           (delimiter (match-string 1 text))
           (size 0)
           chars space)
      (while (and (< pos end) (< size limit))
        (cond
         ((and delimiter
               (<= (+ pos (length delimiter)) end)
               (string= delimiter (substring text pos (+ pos (length delimiter)))))
          (setq pos (+ pos (length delimiter)) delimiter nil))
         ((memq (aref text pos) '(?\s ?\t ?\r ?\n))
          (string-match "[ \t\r\n]+" text pos)
          (setq pos (match-end 0) space (> size 0)))
         (t
          (when space
            (push ?\s chars)
            (setq size (1+ size) space nil))
          (when (< size limit)
            (push (aref text pos) chars)
            (setq size (1+ size) pos (1+ pos))))))
      (concat (apply #'string (nreverse chars)) (when (< pos end) "…")))))

(defun opencode-dropped-as-text-p (dropped)
  "Return non-nil when DROPPED thinking is replayed to the model as text."
  (and dropped (alist-get 'asText dropped)))

(defun opencode-reasoning-summary (text &optional hidden-kind dropped)
  "Return the summary of a reasoning block with raw TEXT so far.
HIDDEN-KIND names a block whose text the provider withheld; a withheld
progress update was addressed to the user and shows in the attention
face.  DROPPED is the marker of thinking no longer sent to the model
signed: labelled \"as text\" when its text replaces it, \"dropped\"
otherwise."
  (let* ((progress (equal hidden-kind opencode-progress-update-kind))
         (boxes (opencode-boxed-label (if progress opencode-progress-update-icon "\xf0eb")
                                      (or hidden-kind "thinking")
                                      (if progress 'opencode-attention
                                        'opencode-reasoning-margin-highlight)))
         (detail (cond
                  (progress (propertize "hidden" 'face 'opencode-attention
                                        'font-lock-face 'opencode-attention))
                  (hidden-kind "hidden")
                  (t (let ((preview (opencode-reasoning-preview text)))
                       (format "(%d chars) %s" (length text)
                               (if (string-empty-p preview) "…" preview))))))
         (full (concat boxes
                       (when dropped
                         (concat " " (propertize (if (opencode-dropped-as-text-p dropped)
                                                     "as text" "dropped")
                                                 'face 'opencode-attention
                                                 'font-lock-face 'opencode-attention)))
                       " " detail)))
    (truncate-string-to-width full opencode-tool-summary-max-width nil nil "…")))

;;;; Insertion and update

(defun opencode--summary-text (summary)
  "Return SUMMARY marked as a block summary's text.
It shows verbatim, and the URLs in it are not links: a summary is cut to
fit, and its keys expand or collapse the block."
  (propertize (opencode-fontify-as summary 'verbatim) 'opencode-no-links t))

(defun opencode-insert-collapsed (summary face data)
  "Write SUMMARY as a collapsed block line with a FACE margin and return its overlay.
DATA, a plist, is kept on the overlay for expansion.  The margin lives on
this overlay: its end marker sits after the trailing newline and follows
every summary replacement."
  (let ((start (opencode-pmark)))
    (opencode-output (opencode--summary-text (concat summary "\n")))
    (opencode--collapsible-overlay start (opencode-pmark) summary face data)))

(defun opencode--collapsible-overlay (start end summary face data &optional parent)
  "Return the overlay of a collapsed block whose SUMMARY line spans START..END.
FACE colors its arrow and margin; DATA is kept on it.  Text inserted at
START goes before it.  PARENT, when non-nil, is the block whose
expansion holds this one, a child indented under it whose properties
win over the expansion's."
  (let ((overlay (make-overlay start end nil t nil))
        (margin (opencode-margin face)))
    (when parent
      (overlay-put overlay 'opencode-parent parent)
      (overlay-put overlay 'opencode-child-key (plist-get data :child))
      (overlay-put overlay 'opencode-indent opencode--child-indent)
      (overlay-put overlay 'priority 2))
    (overlay-put overlay 'opencode-collapsible t)
    (overlay-put overlay 'opencode-expanded nil)
    (overlay-put overlay 'opencode-data data)
    (overlay-put overlay 'opencode-summary summary)
    (overlay-put overlay 'before-string (opencode--arrow overlay nil face))
    (overlay-put overlay 'keymap opencode-collapsible-keymap)
    (overlay-put overlay 'line-prefix margin)
    (overlay-put overlay 'wrap-prefix margin)
    (opencode-summary-fit-queue overlay)
    overlay))

(defun opencode-replace-summary (overlay summary)
  "Replace OVERLAY's summary text with SUMMARY, unless it already shows it.
Faces count: a finished call's summary reads as its running one did,
in another color.  An overlay starting with the summary and holding it,
such as the expansion of the program whose first child OVERLAY is, still
starts with it, though text inserted at its start goes before it."
  (let ((inhibit-read-only t)
        (start (overlay-start overlay))
        (end (overlay-end overlay)))
    (unless (and (equal-including-properties summary (overlay-get overlay 'opencode-summary))
                 (equal summary (buffer-substring-no-properties start (1- end))))
      (let ((holders (seq-filter (lambda (other)
                                   (and (not (eq other overlay))
                                        (= (overlay-start other) start)
                                        (<= end (overlay-end other))))
                                 (overlays-at start))))
        (save-excursion
          (goto-char start)
          (delete-region start (1- end))
          (insert (opencode--summary-text summary))
          (move-overlay overlay start (1+ (point))))
        (dolist (holder holders)
          (move-overlay holder start (overlay-end holder))))
      (overlay-put overlay 'opencode-summary summary)
      (opencode-summary-fit-queue overlay))))

(defun opencode-style-block (overlay face)
  "Color OVERLAY's arrow and margins with FACE."
  (let ((margin (opencode-margin face)))
    (overlay-put overlay 'face nil)
    (overlay-put overlay 'before-string
                 (opencode--arrow overlay (overlay-get overlay 'opencode-expanded) face))
    (overlay-put overlay 'line-prefix margin)
    (overlay-put overlay 'wrap-prefix margin)))

(defun opencode-block-face (data)
  "Return the display face of block DATA."
  (cond
   ((or (plist-get data :error) (plist-get data :failed) (opencode-execute-failed-p data)
        (cdr (opencode-tool-background-outcome data))) 'error)
   ((plist-get data :waiting) 'opencode-attention)
   ((or (equal (plist-get data :job-state) "running")
        (member (plist-get data :status) '("streaming" "running"))) 'opencode-tool-running-margin)
   ((eq (plist-get data :type) 'reasoning) 'opencode-reasoning-margin-highlight)
   ((eq (plist-get data :type) 'notice) 'opencode-reasoning-margin-highlight)
   (t 'opencode-tool-margin-highlight)))

(defun opencode-tool-collapsed-summary (data)
  "Return the collapsed summary of tool block DATA."
  (let ((tool (plist-get data :tool))
        (input (plist-get data :input))
        (face (opencode-block-face data)))
    (cond
     ((plist-get data :waiting)
      (opencode-tool-summary tool input face (opencode-pending-prompt-icon)
                             (plist-get data :waiting-summary)
                             (plist-get data :waiting-description)))
     ((plist-get data :error)
      (opencode-tool-error-summary tool input (plist-get data :error) (opencode-tool-background-note data)
                                   (opencode--execute-summary data)))
     ((and (equal tool "question") (plist-get data :answers))
      (opencode-tool-summary tool input face nil
                             (opencode-question-answer-description input (plist-get data :answers))))
     ((equal (plist-get data :status) "streaming")
      (opencode-tool-summary tool input face nil "…"))
     (t (opencode-tool-summary tool input face
                               (when (opencode-execute-failed-p data)
                                 (opencode-face-string "\uf057" 'error)) ; nf-fa-times_circle
                               (opencode--execute-summary data)
                               (let ((notes (delq nil (list (opencode-tool-background-note data)
                                                            (and (member tool '("shell" "write"))
                                                                 (opencode-changes-note (plist-get data :metadata)
                                                                                        (equal tool "write")))
                                                            (and (equal tool "execute")
                                                                 (opencode-execute-failures-note
                                                                  (plist-get data :metadata)))))))
                                 (and notes (string-join notes " · "))))))))

(defun opencode-block-summary (overlay)
  "Return the summary block OVERLAY shows for its data, or nil to keep its own.
A notice's summary is given once, as it is written."
  (let ((data (opencode-block-data overlay)))
    (pcase (plist-get data :type)
      ('reasoning (opencode-reasoning-summary (plist-get data :text) (plist-get data :hidden-kind)
                                              (plist-get data :dropped)))
      ('tool (if (plist-get data :child)
                 (opencode-child-summary data)
               (opencode-tool-collapsed-summary data)))
      ('group (opencode-group-summary (plist-get data :members))))))

(defun opencode--results-shown (data)
  "Return what tool block DATA shows open as returned by its calls, or nil.
For a code mode program, the keys of its calls that show a result; for
any other call, t when it shows one (see `opencode-tool-result')."
  (when (and (eq (plist-get data :type) 'tool) opencode-tool-result-functions)
    (if (opencode-execute-container-p data)
        (when (opencode-block-calls-p data (mapcar #'car opencode-tool-result-functions))
          (seq-keep (lambda (child) (and (opencode-tool-result child) (plist-get child :child)))
                    (opencode-execute-children data)))
      (and (opencode-tool-result data) t))))

(defun opencode-block-shows-result-p (overlay)
  "Return non-nil when block OVERLAY shows what a call of its returned.
In place of the call's usual expansion: open while its turn is the
latest, and whenever the block is opened afterwards."
  (overlay-get overlay 'opencode-results-shown))

(defun opencode--note-results (overlay)
  "Note on block OVERLAY what its calls show open as their results.
Return non-nil when that changed since it was last noted, as (NOW
. BEFORE).  A program's calls that show one are among its children
drawn expanded from then on, those that did and no longer do not."
  (unless (or (opencode-group-p overlay) (overlay-get overlay 'opencode-parent))
    (let ((now (opencode--results-shown (opencode-block-data overlay)))
          (before (overlay-get overlay 'opencode-results-shown)))
      (unless (equal now before)
        (overlay-put overlay 'opencode-results-shown now)
        (when (or (consp now) (consp before))
          (overlay-put overlay 'opencode-open-children
                       (seq-union (and (consp now) now)
                                  (seq-difference (overlay-get overlay 'opencode-open-children)
                                                  (and (consp before) before)))))
        (cons now before)))))

(defun opencode--settle-results (overlay change)
  "Open or close block OVERLAY as CHANGE, of `opencode--note-results', tells.
A result that came to show opens the block while its turn is the
latest, once a transcript being written is whole (see
`opencode-open-replayed-programs'); in an earlier turn the block stays
as it is, closed with its turn unless the user opened it.  When none
shows any more, a call of the latest turn that is no program closes: it
was open for its result.  A change of what a function answers alone
never opens a block the user closed."
  (when change
    (cond
     ((car change)
      (cond ((bound-and-true-p opencode--replaying)
             (overlay-put overlay 'opencode-open-pending t))
            ((null (opencode--earlier-turn (overlay-start overlay)))
             (opencode-expand-block overlay))))
     ((and (overlay-get overlay 'opencode-expanded)
           (not (bound-and-true-p opencode--replaying))
           (not (opencode-execute-container-p (opencode-block-data overlay)))
           (null (opencode--earlier-turn (overlay-start overlay))))
      (opencode-collapse-block overlay)))))

(defun opencode-refresh-block (overlay)
  "Redraw OVERLAY's summary, colors and expanded content after its data changed.
A block of an earlier turn that becomes able to join a group, or no
longer is, groups its turn's blocks anew (see `opencode-group-runs').
A call of the latest turn whose result comes to show opens (see
`opencode-tool-result-functions')."
  (when (and (overlayp overlay) (overlay-buffer overlay))
    (let ((data (opencode-block-data overlay))
          (results (opencode--note-results overlay)))
      (when-let* ((summary (opencode-block-summary overlay)))
        (opencode-replace-summary overlay summary))
      (opencode-style-block overlay (opencode-block-face data))
      (opencode--refresh-expanded overlay)
      (opencode--settle-results overlay results)
      (unless (eq (plist-get data :type) 'group)
        (opencode--regroup-after-change overlay)))))

(defun opencode-block-update (overlay &rest properties)
  "Set PROPERTIES on OVERLAY's data and redraw it when they change anything."
  (let ((data (opencode-block-data overlay))
        changed)
    (while properties
      (let ((key (pop properties))
            (value (pop properties)))
        (unless (equal (plist-get data key) value)
          (setq data (plist-put data key value) changed t))))
    (when changed
      (setq data (opencode--block-job-data data))
      (overlay-put overlay 'opencode-data data)
      (opencode-refresh-block overlay))
    changed))

;;;; Expansion

(defun opencode--format-patch (patch-text)
  "Return PATCH-TEXT with file names relative to the project, for display."
  (with-temp-buffer
    (insert patch-text)
    (goto-char (point-min))
    (while (re-search-forward "^\\*\\*\\* \\(?:Begin\\|End\\) Patch\n?" nil t)
      (replace-match "" t t))
    (goto-char (point-min))
    (while (re-search-forward "^\\*\\*\\* \\(Add File\\|Update File\\|Delete File\\|Move to\\): \\(.*\\)$" nil t)
      ;; Path resolution can overwrite the header's match data.
      (replace-match (save-match-data (opencode-relative-path-for-display (match-string 2))) t t nil 2))
    (string-trim (buffer-string) "\n+" "\n+")))

(defun opencode-format-tool-call (tool input &optional metadata)
  "Return the full display of TOOL called with INPUT.
A function of `opencode-tool-display-functions' for TOOL comes first.
METADATA is what the finished call reported, nil before."
  (or (opencode-call-tool-function opencode-tool-display-functions tool input)
      (opencode--default-tool-call tool input metadata)))

(defun opencode--default-tool-call (tool input &optional metadata)
  "Return the built-in full display of TOOL called with INPUT.
METADATA is what the call reported: a shell command shows the file
changes reported once it ran, or those predicted before, and a write
the diff it reports."
  (let-alist input
    (pcase tool
      ("edit" (concat "edit " (opencode-relative-path-for-display (or .path "")) ":\n"
                      (opencode-fenced-block
                       (opencode--format-edit-diff (or .oldString "") (or .newString "")) "diff")))
      ("patch" (concat "patch:\n" (opencode-fenced-block (opencode--format-patch (or .patchText "")) "diff")))
      ("write"
       (let ((change (car (opencode-changes-files metadata))))
         (concat "write " (opencode-relative-path-for-display (or .path "")) ":\n"
                 (if-let* (((equal (alist-get 'status change) "modified"))
                           (hunks (opencode-changes--hunks (alist-get 'patch change))))
                     (opencode-fenced-block hunks "diff")
                   (opencode-fenced-block (or .content "") (or (and .path (opencode-changes-file-language .path))
                                                               "text"))))))
      ("read" (if .offset
                  (format "read `%s:%s`%s" (opencode-relative-path-for-display .path) .offset
                          (if .limit (format " limit=%s" .limit) ""))
                (format "read `%s`" (opencode-relative-path-for-display (or .path "")))))
      ("shell"
       (let ((command (or .command ""))
             (reported (opencode-reported-changes metadata)))
         (concat (opencode-shell-command-display
                  command
                  (delq nil (list (when .workdir (format "# in %s" (opencode-relative-path-for-display .workdir)))
                                  (when .background "# in the background"))))
                 (when-let* ((changes (or reported
                                          ;; A finished call reported what it changed, if anything.
                                          (unless (equal (alist-get 'status metadata) "completed")
                                            (opencode-shell-predicted-changes command)))))
                   (concat "\n\n" changes)))))
      ((or "grep" "glob") (concat (format "%s %S" tool (or .pattern ""))
                                  (when .path (format " in %s" .path))
                                  (when .include (format " (%s)" .include))))
      ("websearch" (format "websearch %S" .query))
      ("webfetch" (format "webfetch %s" .url))
      ("execute" (opencode-execute-program input))
      (_ (if (= 1 (length input))
             (let ((value (opencode--input-value-text (cdar input))))
               (format "%s%s%s" tool (if (string-search "\n" value) "\n" " ") value))
           (concat tool " ["
                   (mapconcat (lambda (pair)
                                (format "%s=%s" (car pair) (opencode--input-value-text (cdr pair))))
                              input ", ")
                   "]"))))))

(defvar opencode-block-content-functions nil
  "Functions rendering the expanded content of special blocks.
Each receives the block data and returns a string, or nil to defer.")

(defun opencode-render-block-content (data)
  "Return the expanded content of block DATA."
  (or (run-hook-with-args-until-success 'opencode-block-content-functions data)
      (pcase (plist-get data :type)
        ('reasoning
         (let* ((hidden (plist-get data :hidden-kind))
                (dropped (plist-get data :dropped))
                (content (cond
                          ((equal hidden opencode-progress-update-kind)
                           "The provider returned this progress update encrypted, so its text never reached OpenCode.  Ask the agent to repeat it as plain text.")
                          (hidden (format "The provider returned this %s block encrypted, so its text never reached OpenCode." hidden))
                          (t (plist-get data :text)))))
           (if dropped
               (concat (format (if (opencode-dropped-as-text-p dropped)
                                   "_Replayed to the model as plain text from then on: %s._\n\n"
                                 "_Left out of later requests: %s._\n\n")
                               (alist-get 'reason dropped))
                       (or content ""))
             content)))
        ('notice (plist-get data :text))
        ('tool
         (let ((tool (plist-get data :tool))
               (input (plist-get data :input))
               (output (plist-get data :output)))
           (cond
            ;; What its call returned, when its package shows it: its tables drawn as an answer's.
            ((when-let* ((result (opencode-tool-result data)))
               (propertize result 'opencode-tables t)))
            ((plist-get data :child) (opencode-child-content data))
            ;; Its children's lines, which become blocks once written.
            ((opencode-execute-container-p data)
             (mapconcat (lambda (child) (opencode--summary-text (opencode-child-summary child)))
                        (opencode-execute-children data) "\n"))
            (t
             (string-join
              (delq nil
                    (if (equal tool "subagent")
                        (list (alist-get 'prompt input) output)
                      (list (or (plist-get data :permission-display)
                                (opencode-format-tool-call tool input (plist-get data :metadata)))
                            (and output (not (string-empty-p output))
                                 (opencode-fenced-block output "text")))))
              "\n"))))))))

(defun opencode--expanded-content (overlay)
  "Return the full expansion text of OVERLAY, error included."
  (let* ((data (opencode-block-data overlay))
         (content (opencode-render-block-content data))
         (error (plist-get data :error)))
    (string-join (delq nil (list (and content (not (string-empty-p content)) content)
                                 (and error (opencode-tool-error-message error))))
                 "\n\n")))

(defun opencode--insert-expansion (overlay position)
  "Insert OVERLAY's expansion at POSITION and record its content overlay.
A child's expansion is indented under it and wins over its parent's; a
code mode program's lines become its child blocks.  What a call shows
as its result is not indented, under a program's call either: a
renderer lays a table out as wide as the window, and every line of one
indented would be that much too wide, and wrap."
  (let ((content (opencode--expanded-content overlay))
        (face (opencode-block-face (opencode-block-data overlay)))
        (indent (overlay-get overlay 'opencode-indent)))
    (if (string-empty-p content)
        (overlay-put overlay 'opencode-content-overlay nil)
      (let* ((end (opencode-insert-output-at position (concat content "\n")))
             ;; Exclude output later inserted at either boundary.
             (content-overlay (make-overlay position end nil t nil))
             (result (text-property-any 0 (length content) 'opencode-tables t content))
             (margin (concat (opencode-margin face) (and indent (not result) (concat indent "  ")))))
        ;; A renderer may write its table anew from where it starts, the overlay's own start.
        (when result
          (move-overlay content-overlay position (opencode-render-tables-between position end)))
        (overlay-put content-overlay 'evaporate t)
        ;; A table of its laid out again is its text still (see `opencode-call-keeping-extents').
        (overlay-put content-overlay 'opencode-keep-extent t)
        ;; Own the margin, or a tight following block would lend its own.
        (overlay-put content-overlay 'line-prefix margin)
        (overlay-put content-overlay 'wrap-prefix margin)
        (overlay-put content-overlay 'priority (if indent 2 1))
        (overlay-put content-overlay 'opencode-summary overlay)
        (overlay-put overlay 'opencode-content-overlay content-overlay)
        (when result
          (opencode-make-editables position (overlay-end content-overlay)))
        (when (opencode-execute-container-p (opencode-block-data overlay))
          (opencode--attach-children overlay position))))))

(defun opencode--refresh-expanded (overlay)
  "Rewrite OVERLAY's expansion after its data changed.
Points in the old expansion stay at its start, and those following
output after it, as `opencode-call-preserving-viewport' keeps them;
those in a code mode program's child stay where they were in it.  A
group's expansion is its blocks, which stay."
  (when (and (overlay-get overlay 'opencode-expanded)
             (not (opencode-group-p overlay)))
    (let* ((old (overlay-get overlay 'opencode-content-overlay))
           (anchors (and (opencode-execute-container-p (opencode-block-data overlay))
                         (opencode--expansion-anchors overlay)))
           (edited (and (overlayp old) (overlay-buffer old)
                        (opencode-editables-save (overlay-start old) (overlay-end old))))
           (inhibit-read-only t))
      ;; Told apart before the deletion, which brings the points of an
      ;; expansion ending the output to the process mark.
      (opencode-call-preserving-viewport
       (current-buffer)
       (lambda ()
         (opencode--delete-children overlay)
         (if (and (overlayp old) (overlay-buffer old))
             (let ((start (overlay-start old))
                   (end (overlay-end old)))
               (delete-overlay old)
               (opencode-delete-editables start end)
               (delete-region start end)
               (opencode--insert-expansion overlay start))
           (opencode--insert-expansion overlay (overlay-end overlay)))
         (opencode--refit-group-of overlay)))
      (opencode--restore-anchors overlay anchors)
      (when edited
        (let ((new (overlay-get overlay 'opencode-content-overlay)))
          (if (and (overlayp new) (overlay-buffer new))
              (opencode-editables-restore edited (overlay-start new) (overlay-end new))
            (opencode-editables-restore edited (point-min) (point-min))))))))

(defun opencode-collapsible-at (position)
  "Return the collapsible summary overlay at POSITION, if any."
  (seq-find (lambda (overlay) (overlay-get overlay 'opencode-collapsible))
            (overlays-at position)))

(defun opencode-block-at (position)
  "Return the summary overlay of the block whose summary or content is at POSITION.
In a child's expansion, that is the child."
  (or (opencode-collapsible-at position)
      (seq-some (lambda (overlay)
                  (let ((summary (overlay-get overlay 'opencode-summary)))
                    (and (overlayp summary) (overlay-buffer summary) summary)))
                (overlays-at position t))))

(defun opencode-expand-block (overlay)
  "Expand OVERLAY's block unless it is already expanded.
A group shows its blocks, as they were."
  (unless (overlay-get overlay 'opencode-expanded)
    (let ((inhibit-read-only t)
          (face (opencode-block-face (opencode-block-data overlay))))
      (overlay-put overlay 'opencode-expanded t)
      (if (opencode-group-p overlay)
          (opencode--group-show overlay t)
        (opencode--insert-expansion overlay (overlay-end overlay))
        (opencode--refit-group-of overlay))
      (overlay-put overlay 'before-string (opencode--arrow overlay t face))
      (opencode--child-toggled overlay))))

(defun opencode--refit-group-of (overlay)
  "Make the group of block OVERLAY, if any, hide it as it is now."
  (when-let* ((group (overlay-get overlay 'opencode-group))
              ((overlay-buffer group)))
    (opencode--group-fit-body group)))

(defun opencode-collapse-block (overlay)
  "Collapse OVERLAY's block unless it is already collapsed.
A group hides its blocks again."
  (cond
   ((not (overlay-get overlay 'opencode-expanded)))
   ((opencode-group-p overlay)
    (overlay-put overlay 'opencode-expanded nil)
    (opencode--group-show overlay nil)
    (overlay-put overlay 'before-string
                 (opencode-disclosure-string nil (opencode-block-face (opencode-block-data overlay)))))
   (t
    (let* ((content (overlay-get overlay 'opencode-content-overlay))
           (pmark (and (get-buffer-process (current-buffer)) (opencode-pmark)))
           (inhibit-read-only t))
      ;; An expansion that swallowed later output must not delete it.
      (if (and (overlayp content) (overlay-buffer content) pmark
               (< (overlay-start content) pmark (overlay-end content)))
          (message "Cannot collapse an expansion that contains later output")
        ;; The user's edits of a text in it are kept before it goes.
        (when (and (overlayp content) (overlay-buffer content))
          (opencode-editables-commit-in (overlay-start content) (overlay-end content)))
        (opencode--delete-children overlay)
        (when (and (overlayp content) (overlay-buffer content))
          (let ((start (overlay-start content))
                (end (overlay-end content)))
            (delete-overlay content)
            (opencode-delete-editables start end)
            (delete-region start end)))
        (overlay-put overlay 'opencode-content-overlay nil)
        (overlay-put overlay 'opencode-expanded nil)
        (overlay-put overlay 'before-string
                     (opencode--arrow overlay nil (opencode-block-face (opencode-block-data overlay))))
        (opencode--refit-group-of overlay)
        (opencode--child-toggled overlay))))))

(defun opencode-toggle-block (&optional position)
  "Expand or collapse the block whose summary is at POSITION or point."
  (interactive)
  (when-let* ((overlay (opencode-collapsible-at (or position (point)))))
    (if (overlay-get overlay 'opencode-expanded)
        (opencode-collapse-block overlay)
      (opencode-expand-block overlay))))

(defun opencode-mouse-toggle-block (event)
  "Expand or collapse the block whose box was clicked, EVENT being the click.
Only the box at the start of a summary takes clicks (see
`opencode-boxed-label'); elsewhere, the click runs its global binding,
as on other text."
  (interactive "e")
  (let* ((end (event-end event))
         (window (posn-window end))
         (position (posn-point end)))
    (if (and (windowp window) (integerp position)
             (with-current-buffer (window-buffer window)
               (and (get-text-property position 'opencode-box)
                    (opencode-collapsible-at position))))
        (with-selected-window window
          (opencode-toggle-block position))
      (opencode-run-global-click event))))

(defun opencode-run-global-click (event)
  "Run the global binding of the click EVENT, if any."
  (interactive "e")
  (when-let* ((command (lookup-key global-map (vector (car-safe event))))
              ((commandp command)))
    (call-interactively command nil (vector event))))

(defun opencode--next-block-start (position)
  "Return the start of the first collapsible summary after POSITION, or nil.
The blocks a collapsed group hides are skipped."
  (let (best)
    (dolist (overlay (overlays-in position (point-max)) best)
      (when (and (overlay-get overlay 'opencode-collapsible)
                 (> (overlay-start overlay) position)
                 (or (null best) (< (overlay-start overlay) best))
                 (not (invisible-p (overlay-start overlay))))
        (setq best (overlay-start overlay))))))

(defun opencode-tab-dwim ()
  "Complete in the input, else toggle the block at point or move on to the next.
In the input, after the process mark, this completes with
`completion-at-point', as TAB does in Shell mode.  In the read-only
transcript, it expands or collapses the block whose summary or
expansion holds point, else moves to the next button when point is on
one, else to the next block.  It never switches the session agent, as
TAB does in the TUI; that is `opencode-cycle-agent'."
  (interactive)
  (if (comint-after-pmark-p)
      (completion-at-point)
    (if-let* ((summary (opencode-block-at (point))))
        (progn
          (goto-char (overlay-start summary))
          (opencode-toggle-block (point)))
      (if (button-at (point))
          (forward-button 1)
        (if-let* ((next (opencode--next-block-start (point))))
            (goto-char next)
          (message "No block after point"))))))

;;;; Reasoning blocks

(defun opencode-reasoning-start (key &optional text native progress)
  "Write a collapsed reasoning block for KEY with TEXT and NATIVE data; return it.
PROGRESS is the service's mark of a progress update, see
`opencode-reasoning-hidden-kind'."
  (opencode-blocks-ensure)
  (or (opencode-block key)
      (let* ((text (or text ""))
             (hidden (opencode-reasoning-hidden-kind text native progress))
             (overlay (opencode-insert-collapsed
                       (opencode-reasoning-summary text hidden)
                       'opencode-reasoning-margin-highlight
                       (list :type 'reasoning :key key :text text :hidden-kind hidden))))
        (puthash key overlay opencode--blocks)
        overlay)))

(defun opencode-reasoning-append (key delta)
  "Append DELTA to reasoning block KEY and update its summary."
  (when-let* ((overlay (opencode-block key)))
    (opencode-block-update overlay :text (concat (plist-get (opencode-block-data overlay) :text) delta))))

(defun opencode-reasoning-key-message (key)
  "Return the ID of the assistant message of reasoning block KEY."
  (substring key 0 (string-match-p "/r/[0-9]+\\'" key)))

(defun opencode-progress-update-label ()
  "Return the line heading a progress update the transcript shows.
It tells what the text under it is: the provider's summary of a note
the agent wrote for the user, which only the agent has whole."
  (opencode-fontify-as
   (propertize (concat opencode-progress-update-icon " " opencode-progress-update-kind
                       " · summary; only the agent has the full note\n")
               'font-lock-face 'opencode-progress-update
               'help-echo "The agent wrote this note for you before a tool call, and the \
provider returned only a summary of it, a sentence or two.  The agent reads the full \
note on later requests, so it may refer to what the summary leaves out.")
   'verbatim))

(defun opencode-progress-update-prose (text)
  "Return progress update TEXT as the transcript shows it, under its label.
TEXT is read as Markdown, as an answer is."
  (concat (opencode-progress-update-label) (string-trim text)))

(defun opencode-progress-update-mark (key start end)
  "Record that the progress update of reasoning block KEY shows from START to END.
Its overlay stands for the block, which events updating a reasoning
block of KEY then leave alone; return it."
  (let ((overlay (make-overlay start end nil t nil)))
    (overlay-put overlay 'opencode-progress-update t)
    (overlay-put overlay 'opencode-data (list :type 'progress-update :key key))
    (puthash key overlay opencode--blocks)
    overlay))

(defun opencode--show-progress-update (overlay text)
  "Replace reasoning block OVERLAY of a progress update with its TEXT as prose.
Its kind is only known once it ends, after a provisional thinking block
was shown; an expanded copy goes too.  The prose is written as from the
transcript, under its label (see `opencode-progress-update-prose').
Points in the block stay at its start, and those following output
after it, as `opencode-call-preserving-viewport' keeps them."
  (let* ((content (overlay-get overlay 'opencode-content-overlay))
         (start (overlay-start overlay))
         (end (if (and content (overlay-buffer content)) (overlay-end content) (overlay-end overlay)))
         (key (plist-get (opencode-block-data overlay) :key))
         (inhibit-read-only t))
    (when content (delete-overlay content))
    (delete-overlay overlay)
    ;; Told apart before the deletion, which brings the points of a block
    ;; ending the output to the process mark.
    (opencode-call-preserving-viewport
     (current-buffer)
     (lambda ()
       (delete-region start end)
       (let* ((prefix (if (or (= start (point-min))
                              (and (> start (1+ (point-min)))
                                   (equal (buffer-substring-no-properties (- start 2) start) "\n\n")))
                          "" "\n"))
              (from (+ start (length prefix)))
              (prose (propertize (opencode-progress-update-prose text)
                                 'opencode-message (opencode-reasoning-key-message key)))
              (finish (opencode-insert-output-at start (concat prefix prose "\n\n"))))
         (opencode-progress-update-mark key from (- finish 2))
         (opencode-set-last-response-start from))))))

(defun opencode-question-body-above (overlay text message)
  "Write TEXT above question block OVERLAY as the agent's text for MESSAGE.
TEXT, the bodies of its questions (see `opencode-question-bodies'), is
read as Markdown, its tables laid out, as an answer is, and its start
becomes the latest answer's.  The block was written when the call
started, before its input brought the bodies.  Points in the block stay
in it, and those following output after it, as
`opencode-call-preserving-viewport' keeps them."
  (let ((start (overlay-start overlay)))
    (opencode-call-preserving-viewport
     (current-buffer)
     (lambda ()
       (let* ((prefix (if (or (= start (point-min))
                              (and (> start (1+ (point-min)))
                                   (equal (buffer-substring-no-properties (- start 2) start) "\n\n")))
                          "" "\n"))
              (from (+ start (length prefix)))
              (finish (opencode-insert-output-at
                       start (concat prefix (propertize text 'opencode-message message) "\n\n"))))
         (opencode-render-tables-between from (- finish 2))
         (opencode-set-last-response-start from))))))

(defun opencode-reasoning-end (key text native &optional progress)
  "Finish reasoning block KEY with its full TEXT and the provider's NATIVE data.
PROGRESS is the service's mark of a progress update, which shows as
prose when its text came (see `opencode-progress-update-p')."
  (opencode-blocks-ensure)
  (let ((overlay (or (opencode-block key) (opencode-reasoning-start key text native progress))))
    (unless (overlay-get overlay 'opencode-progress-update)
      (if (opencode-progress-update-p text native progress)
          (progn (opencode--show-progress-update overlay text)
                 (setq opencode--last-block-kind 'text))
        (opencode-block-update overlay :text (or text "")
                               :hidden-kind (opencode-reasoning-hidden-kind text native progress)
                               :ended t)))))

(defun opencode-reasoning-mark-dropped (key dropped)
  "Relabel reasoning block KEY with its DROPPED marker."
  (when-let* ((overlay (opencode-block key)))
    (unless (overlay-get overlay 'opencode-progress-update)
      (opencode-block-update overlay :dropped dropped))))

;;;; Tool blocks

(defun opencode--block-job-data (data)
  "Return block DATA with the current state of the job its call launched."
  (when-let* (((not (plist-get data :background-state)))
              ((equal (plist-get data :status) "completed"))
              (id (opencode-job-id (plist-get data :tool) (plist-get data :metadata)))
              ((not (plist-get data :job-metadata))))
    (let* ((job (opencode-job id))
           (state (or (alist-get 'status job)
                      (unless (opencode-sv opencode-jobs--ready) "running"))))
      (setq data (plist-put data :job-state state))
      (when-let* ((metadata (alist-get 'metadata job)))
        (setq data (plist-put data :job-metadata metadata)))))
  data)

(defun opencode-blocks-job-finished (id metadata)
  "Settle the original blocks of job ID with its terminal completion METADATA."
  (dolist (overlay (opencode-tool-blocks))
    (let ((data (opencode-block-data overlay)))
      (when (and id (member (alist-get 'state metadata) '("completed" "error" "cancelled"))
                 (not (plist-get data :background-state))
                 (not (plist-get data :job-settled))
                 (equal id (opencode-job-id (plist-get data :tool) (plist-get data :metadata))))
        (opencode-block-update overlay :job-state (alist-get 'state metadata)
                               :job-metadata metadata :job-settled t)))))

(defun opencode-blocks--jobs-changed (ids)
  "Reconcile blocks of sessions IDS with their jobs, all open sessions when nil."
  (dolist (id (or ids (hash-table-keys (opencode-sv opencode-session-buffers))))
    (when-let* ((buffer (gethash id (opencode-sv opencode-session-buffers)))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (dolist (overlay (opencode-tool-blocks))
          (let* ((data (opencode-block-data overlay))
                 (next (opencode--block-job-data (copy-sequence data))))
            (unless (equal data next)
              (overlay-put overlay 'opencode-data next)
              (opencode-refresh-block overlay))))))))

(add-hook 'opencode-jobs-changed-functions #'opencode-blocks--jobs-changed)

(defun opencode-tool-start (id name &optional input status)
  "Write a collapsed tool block for call ID of tool NAME and return its overlay.
INPUT and STATUS default to an empty input still streaming."
  (opencode-blocks-ensure)
  (or (opencode-block id)
      (let* ((data (list :type 'tool :key id :tool name :input input
                         :status (or status "streaming")))
             (overlay (opencode-insert-collapsed (opencode-tool-collapsed-summary data)
                                                 (opencode-block-face data) data)))
        (puthash id overlay opencode--blocks)
        (run-hook-with-args 'opencode-blocks-attach-functions overlay)
        ;; A program's calls show while its turn is the latest.
        (when (opencode-execute-container-p data)
          (if (bound-and-true-p opencode--replaying)
              (overlay-put overlay 'opencode-open-pending t)
            (opencode-expand-block overlay)))
        overlay)))

(defun opencode-tool-update (id &rest properties)
  "Update tool block ID with PROPERTIES, then run the finished hooks on completion."
  (when-let* ((overlay (opencode-block id)))
    (let ((before (plist-get (opencode-block-data overlay) :status)))
      (apply #'opencode-block-update overlay properties)
      (let ((after (plist-get (opencode-block-data overlay) :status)))
        (when (and (member after '("completed" "error"))
                   (not (member before '("completed" "error"))))
          (run-hook-with-args 'opencode-blocks-finished-functions overlay)
          (when (and opencode-show-tool-output (plist-get (opencode-block-data overlay) :output)
                     (not (overlay-get overlay 'opencode-expanded)))
            (opencode-expand-block overlay)))))
    overlay))

(defun opencode-tool-data-from-content (item)
  "Return the tool block properties of projected assistant tool content ITEM."
  (let-alist item
    (list :status .state.status
          :input (if (stringp .state.input) nil .state.input)
          :output (opencode-content-text .state.content)
          :metadata .state.metadata
          :error .state.error
          :session-id (alist-get 'sessionID .state.metadata)
          :answers (alist-get 'answers .state.metadata))))

;;;; Notice blocks

(defun opencode-notice-block (summary text &optional key)
  "Write a collapsed notice showing SUMMARY that expands to TEXT.
KEY, when given, identifies the block."
  (opencode-blocks-ensure)
  (let ((overlay (opencode-insert-collapsed
                  (opencode-fontify-as (propertize summary 'font-lock-face 'opencode-notice) 'verbatim)
                  'opencode-reasoning-margin-highlight
                  (list :type 'notice :key key :text text))))
    (when key (puthash key overlay opencode--blocks))
    overlay))

;;;; Groups of blocks

;; Once a later prompt is sent, the blocks of an earlier turn matter
;; less than the answers between them: each run of two blocks or more
;; following one another collapses into one group, whose summary counts
;; its blocks by kind, and expands to show them as they were.  The
;; group's summary is buffer text written before the run, so that keys,
;; points and fitting treat it as any summary; its blocks stay, hidden
;; by an overlay from the end of the summary's line to the end of the
;; last block's line, as Org hides an entry.  Groups are made where a
;; prompt is written, sent or rendered from the service, so that a
;; buffer rendered again groups as it grouped live.  A block still
;; running, or waiting on the user, joins none, and once it is done its
;; turn groups again.

(defconst opencode-group-icon "\U000F0328"     ; nf-md-layers
  "Icon of a group's box.")

(defun opencode-group-p (overlay)
  "Return non-nil when OVERLAY is the summary of a group of blocks."
  (eq (plist-get (overlay-get overlay 'opencode-data) :type) 'group))

(defun opencode--groupable-p (overlay)
  "Return non-nil when block OVERLAY may join a group of an earlier turn.
It may once done: a tool call finished and waiting on nobody, reasoning
ended, a notice; never a group."
  (when (and (overlay-buffer overlay) (overlay-get overlay 'opencode-collapsible))
    (let ((data (opencode-block-data overlay)))
      (pcase (plist-get data :type)
        ('tool (and (member (plist-get data :status) '("completed" "error"))
                    (not (equal (plist-get data :job-state) "running"))
                    (not (plist-get data :waiting))))
        ('reasoning (plist-get data :ended))
        ('notice t)))))

(defun opencode--block-end (overlay)
  "Return where block OVERLAY ends, its expansion included."
  (let ((content (overlay-get overlay 'opencode-content-overlay)))
    (if (and (overlayp content) (overlay-buffer content))
        (max (overlay-end overlay) (overlay-end content))
      (overlay-end overlay))))

(defun opencode--block-kind-label (data)
  "Return the name a group's summary counts block DATA under."
  (pcase (plist-get data :type)
    ('tool (opencode-tool-short-label (plist-get data :tool)))
    ('reasoning (or (plist-get data :hidden-kind) "thinking"))
    (_ "notice")))

(defun opencode-group-summary (members)
  "Return the summary of a group of MEMBERS, block overlays, in order.
Its box counts the blocks; then come the counts of each kind, in the
order they first appear, and of the failed ones, in the error face."
  (let ((counts nil)
        (total 0)
        (failed 0))
    (dolist (member members)
      (when (overlay-buffer member)
        (let* ((data (opencode-block-data member))
               (kind (opencode--block-kind-label data))
               (entry (assoc kind counts)))
          (cl-incf total)
          (if entry
              (cl-incf (cdr entry))
            (push (cons kind 1) counts))
          (when (or (plist-get data :error) (opencode-execute-failed-p data)
                    (cdr (opencode-tool-background-outcome data)))
            (cl-incf failed)))))
    (concat (opencode-boxed-label opencode-group-icon (format "%d blocks" total)
                                  'opencode-tool-margin-highlight)
            " "
            (mapconcat (lambda (entry) (format "%d %s" (cdr entry) (car entry))) (nreverse counts) " · ")
            (when (> failed 0)
              (concat " · " (propertize (format "%d failed" failed) 'face 'error 'font-lock-face 'error))))))

(defun opencode--group-body (overlay)
  "Return the live overlay hiding the blocks of group OVERLAY, or nil."
  (let ((body (overlay-get overlay 'opencode-group-body)))
    (and (overlayp body) (overlay-buffer body) body)))

(defun opencode--group-settle-points (overlay)
  "Bring the points that collapsed group OVERLAY hides to its summary line.
The buffer's point and its windows' points go to the start of the line,
and a window starting in the hidden text starts there."
  (when-let* ((body (opencode--group-body overlay)))
    (let ((from (overlay-start body))
          (to (overlay-end body))
          (home (overlay-start overlay)))
      (cl-flet ((hidden (position) (< from position to)))
        (when (hidden (point))
          (goto-char home))
        (dolist (window (get-buffer-window-list nil nil t))
          (when (hidden (window-point window))
            (set-window-point window home))
          (when (hidden (window-start window))
            (set-window-start window home t)))))))

(defun opencode--group-fit-body (overlay)
  "Make the overlay hiding the blocks of group OVERLAY cover them as they are now.
A block expanded or collapsed changes where the last one ends."
  (when-let* ((body (opencode--group-body overlay))
              (last (seq-find #'overlay-buffer (reverse (plist-get (opencode-block-data overlay) :members)))))
    (move-overlay body (1- (overlay-end overlay)) (max (1- (overlay-end overlay))
                                                       (1- (opencode--block-end last))))))

(defun opencode--refit-groups ()
  "Make every group of this buffer hide its blocks as they are now.
Once tables were laid out again: one ending the expansion of a group's
last block, written anew, moved where the group's hidden text ends."
  (dolist (body (overlays-in (point-min) (point-max)))
    (when-let* ((group (overlay-get body 'opencode-group-of))
                ((overlay-buffer group)))
      (opencode--group-fit-body group))))

(add-hook 'opencode-tables-reflowed-hook #'opencode--refit-groups)

(defun opencode--group-show (overlay show)
  "Show the blocks of group OVERLAY when SHOW is non-nil, else hide them."
  (when-let* ((body (opencode--group-body overlay)))
    (opencode--group-fit-body overlay)
    (overlay-put body 'invisible (unless show 'opencode-group))
    (unless show
      (opencode--group-settle-points overlay))))

(defun opencode--group-isearch-open (body)
  "Expand the group whose blocks BODY hides, as Isearch found a match there."
  (when-let* ((overlay (overlay-get body 'opencode-group-of))
              ((overlay-buffer overlay)))
    (opencode-expand-block overlay)))

(defun opencode--make-group (members expanded)
  "Group MEMBERS, block overlays following one another; return the group's overlay.
Its summary line is written before the first; the blocks show when
EXPANDED, else hide, the points they held going to the summary."
  (let* ((start (overlay-start (car members)))
         (summary (opencode-group-summary members))
         (face 'opencode-tool-margin-highlight)
         (inhibit-read-only t)
         (end (opencode-insert-output-at start (opencode--summary-text (concat summary "\n"))))
         (overlay (opencode--collapsible-overlay start end summary face
                                                 (list :type 'group :members members)))
         (body (make-overlay (1- end) (1- (opencode--block-end (car (last members)))) nil t t)))
    (overlay-put body 'opencode-group-of overlay)
    (overlay-put body 'isearch-open-invisible #'opencode--group-isearch-open)
    (overlay-put overlay 'opencode-group-body body)
    (dolist (member members)
      (overlay-put member 'opencode-group overlay))
    (if expanded
        (progn (overlay-put overlay 'opencode-expanded t)
               (overlay-put overlay 'before-string (opencode-disclosure-string t face)))
      (opencode--group-show overlay nil))
    overlay))

(defun opencode--dissolve-group (overlay)
  "Delete group OVERLAY and its summary line, its blocks showing again as they are."
  (let ((inhibit-read-only t))
    (when-let* ((body (opencode--group-body overlay)))
      (delete-overlay body))
    (dolist (member (plist-get (opencode-block-data overlay) :members))
      (when (eq (overlay-get member 'opencode-group) overlay)
        (overlay-put member 'opencode-group nil)))
    (dolist (fit (overlay-get overlay 'opencode-fit-overlays))
      (delete-overlay (cdr fit)))
    (when (overlay-buffer overlay)
      (let ((start (overlay-start overlay))
            (end (overlay-end overlay)))
        (delete-overlay overlay)
        (opencode-keeping-followers
          (delete-region start end))))))

(defun opencode--block-runs (blocks headers)
  "Return the runs of BLOCKS, overlays in buffer order, that may form groups.
A run is a list of two blocks or more, each able to join a group, each
starting where the one before it ends, or where the summary line of a
group ends that starts there, HEADERS mapping the start of such a line
to its end."
  (let ((runs nil)
        (run nil))
    (dolist (overlay blocks)
      (if (not (opencode--groupable-p overlay))
          (progn (push run runs)
                 (setq run nil))
        (when run
          (let ((end (opencode--block-end (car run))))
            (unless (= (gethash end headers end) (overlay-start overlay))
              (push run runs)
              (setq run nil))))
        (push overlay run)))
    (push run runs)
    (mapcar #'reverse (seq-filter #'cdr runs))))

(defun opencode-group-runs (from to)
  "Group the blocks between FROM and TO, where an earlier turn lies.
Each run of two blocks or more following one another, each done (see
`opencode--groupable-p'), becomes a group, collapsed.  A group already
there that holds a run as it is stays as it is, expanded or not; the
others make way, a group made of blocks of an expanded one starting
expanded.  Points left in the text a group hides go to its summary."
  (opencode-without-undo
    (let ((from (copy-marker from))
          (to (copy-marker to))
          (headers (make-hash-table))
          (groups nil)
          (blocks nil))
      (unwind-protect
          (progn
            (dolist (overlay (overlays-in from to))
              (when (and (overlay-get overlay 'opencode-collapsible)
                         (not (overlay-get overlay 'opencode-parent))
                         (<= from (overlay-start overlay)) (< (overlay-start overlay) to))
                (if (opencode-group-p overlay)
                    (progn (push overlay groups)
                           (puthash (overlay-start overlay) (overlay-end overlay) headers))
                  (push overlay blocks))))
            (let ((runs (opencode--block-runs (sort blocks :key #'overlay-start) headers))
                  (expanded nil))
              (dolist (group groups)
                (let ((members (plist-get (opencode-block-data group) :members)))
                  (if (member members runs)
                      (progn (setq runs (delete members runs))
                             (opencode-refresh-block group))
                    (when (overlay-get group 'opencode-expanded)
                      (setq expanded (append members expanded)))
                    (opencode--dissolve-group group))))
              (dolist (run runs)
                (opencode--make-group run (seq-some (lambda (member) (memq member expanded)) run)))))
        (set-marker from nil)
        (set-marker to nil)))))

(defun opencode--earlier-turn (position)
  "Return (FROM . TO) of the earlier turn holding POSITION, or nil.
FROM is the end of the prompt before POSITION, or the start of the
buffer, and TO the start of the prompt after it; POSITION in the latest
turn, after the last prompt, gives nil."
  (when-let* (((get-buffer-process (current-buffer)))
              (pmark (opencode-pmark))
              (to (next-single-property-change position 'opencode-prompt nil pmark))
              ((< to pmark)))
    (cons (or (previous-single-property-change position 'opencode-prompt) (point-min)) to)))

(defun opencode-group-earlier-turn (prompt-start)
  "Group the blocks of the turn that the prompt at PROMPT-START follows.
That turn runs from the end of the prompt before, or the start of the
buffer, to PROMPT-START (see `opencode-group-runs').  Its code mode
programs collapse first, their calls no longer the latest, and so do
its calls showing open what they returned."
  (let ((from (or (previous-single-property-change prompt-start 'opencode-prompt) (point-min)))
        (to (copy-marker prompt-start)))
    (opencode-without-undo
      (opencode--close-programs from to))
    (opencode-group-runs from to)
    (set-marker to nil)))

(defun opencode--regroup-after-change (overlay)
  "Group anew the turn of block OVERLAY when the change of its data matters.
In a group still able to join one, it only changes the group's summary;
in an earlier turn, becoming able to join a group or no longer able to
groups its turn again."
  (let ((group (overlay-get overlay 'opencode-group))
        (groupable (opencode--groupable-p overlay)))
    (when (and group (not (overlay-buffer group)))
      (setq group nil))
    (cond
     ((and group groupable)
      (opencode-refresh-block group))
     ((or group groupable)
      (when-let* ((turn (opencode--earlier-turn (overlay-start overlay))))
        (opencode-group-runs (car turn) (cdr turn)))))))

(defun opencode-group-all-turns ()
  "Group the blocks of every turn followed by a prompt, as rendering them does."
  (when (get-buffer-process (current-buffer))
    (let ((position (point-min))
          (start (make-marker)))
      (while (< (setq position (if (get-text-property position 'opencode-prompt)
                                   position
                                 (next-single-property-change position 'opencode-prompt nil (opencode-pmark))))
                (opencode-pmark))
        ;; Grouping writes before the prompt.
        (set-marker start position)
        (opencode-group-earlier-turn position)
        (setq position (next-single-property-change start 'opencode-prompt nil (opencode-pmark))))
      (set-marker start nil))))

;;;; Fitting summaries to the window

;; Lines are only truncated per buffer, and prose must keep wrapping, so
;; an overflowing summary would wrap.  Each one that overflows a window
;; gets an overlay restricted to that window (its `window' property)
;; displaying "…" over the line's tail; one buffer in two windows of
;; different widths is cut separately.  Widths are pixels, measured with
;; the buffer's face remapping, since icons and boxes are wider than a
;; column.  Work stays proportional to what windows show: resizes, scrolls
;; and font scaling refit the summaries around a window's text, and each
;; summary caches its width per font and the room it was fitted to per
;; window.  Changed summaries are fitted at once, so redisplay never
;; flashes one wrapped; while redisplay is inhibited, as during replay,
;; they are batched into one timer.

(defvar-local opencode--fit-pending nil
  "Summary overlays changed since the last fit.")

(defvar-local opencode--fit-timer nil
  "Timer fitting `opencode--fit-pending'.")

(defun opencode--fit-p (overlay)
  "Return non-nil when collapsible OVERLAY has a summary line to fit."
  (and (overlay-buffer overlay)
       (< (overlay-start overlay) (overlay-end overlay))
       (overlay-get overlay 'opencode-collapsible)))

(defun opencode--fit-text (overlay)
  "Return OVERLAY's arrow and summary line, `font-lock-face' runs shown as `face'."
  (let* ((start (overlay-start overlay))
         (text (concat (or (overlay-get overlay 'before-string) "")
                       (buffer-substring start (save-excursion (goto-char start) (line-end-position)))))
         (pos 0))
    (while (< pos (length text))
      (let ((next (next-single-property-change pos 'font-lock-face text (length text)))
            (face (get-text-property pos 'font-lock-face text)))
        (when face (put-text-property pos next 'face face text))
        (setq pos next)))
    ;; Measured in a work buffer that would refuse to add properties to
    ;; read-only text, which it reads as this buffer does.
    (remove-list-of-text-properties 0 (length text) '(opencode-transcript read-only) text)
    text))

(defun opencode--fit-chars (text room buffer)
  "Return how many leading characters of TEXT fit in ROOM pixels, as BUFFER shows them."
  (let ((remapping (buffer-local-value 'face-remapping-alist buffer)))
    (with-work-buffer
      (setq-local face-remapping-alist remapping)
      (insert text)
      (let ((low 0)
            (high (length text)))
        (while (< low high)
          (let ((mid (/ (+ low high 1) 2)))
            (save-restriction
              (narrow-to-region (point-min) (+ (point-min) mid))
              (if (<= (car (buffer-text-pixel-size nil nil t)) room)
                  (setq low mid)
                (setq high (1- mid))))))
        low))))

(defun opencode--fit-room (window)
  "Return the pixels one unwrapped line of WINDOW's text area holds."
  (* (window-max-chars-per-line window) (window-font-width window)))

(defun opencode--fit-cut (overlay window room width text fits)
  "Return FITS, the (WINDOW . CUT) overlays of OVERLAY, with WINDOW's cut for ROOM.
WIDTH is OVERLAY's full pixel width; TEXT its measured line, or nil."
  (let ((old (alist-get window fits)))
    (if (<= width room)
        (when old
          (delete-overlay old)
          (setq fits (assq-delete-all window fits)))
      (let* ((text (or text (opencode--fit-text overlay)))
             (kept (- (opencode--fit-chars text (- room (string-pixel-width "…" (current-buffer)))
                                           (current-buffer))
                      (length (or (overlay-get overlay 'before-string) ""))))
             (start (overlay-start overlay))
             (end (save-excursion (goto-char start) (line-end-position)))
             (cut (min end (+ start (max 0 kept)))))
        (if old
            (move-overlay old cut end)
          (setq old (make-overlay cut end))
          (overlay-put old 'window window)
          (overlay-put old 'display "…")
          (overlay-put old 'evaporate t)
          (push (cons window old) fits))))
    fits))

(defun opencode-summary-fit (overlay window room)
  "Cut OVERLAY's summary beyond ROOM pixels, in WINDOW only.
Skip it when its text, font and WINDOW's ROOM are those last fitted."
  (let* ((key (cons (window-font-width window) face-remapping-alist))
         (state (overlay-get overlay 'opencode-fit-state))
         (fresh (equal (car state) key)))
    (unless (and fresh (eql (alist-get window (nth 2 state)) room))
      (let (fits text width)
        (dolist (fit (overlay-get overlay 'opencode-fit-overlays))
          (if (and (window-live-p (car fit)) (overlay-buffer (cdr fit)))
              (push fit fits)
            (delete-overlay (cdr fit))))
        (setq width (if fresh
                        (nth 1 state)
                      (setq text (opencode--fit-text overlay))
                      (string-pixel-width text (current-buffer))))
        (setq fits (opencode--fit-cut overlay window room width text fits))
        (overlay-put overlay 'opencode-fit-overlays fits)
        (overlay-put overlay 'opencode-fit-state
                     (list key width
                           (cons (cons window room)
                                 (seq-filter (lambda (entry)
                                               (and (window-live-p (car entry))
                                                    (not (eq (car entry) window))))
                                             (and fresh (nth 2 state))))))))))

(defun opencode--fit-window (window overlays)
  "Fit the summaries among OVERLAYS to WINDOW, when it shows this buffer."
  (when (and (window-live-p window) (eq (window-buffer window) (current-buffer)))
    (with-demoted-errors "OpenCode summary fit: %S"
      (save-excursion
        (save-restriction
          (widen)
          (let ((room (opencode--fit-room window)))
            (dolist (overlay overlays)
              (when (opencode--fit-p overlay)
                (opencode-summary-fit overlay window room)))))))))

(defun opencode--fit-visible (window &optional start)
  "Fit the summaries from a screen above to two below START in WINDOW."
  (when (and (window-live-p window) (eq (window-buffer window) (current-buffer)))
    (save-excursion
      (save-restriction
        (widen)
        (let ((height (window-body-height window)))
          (goto-char (or start (window-start window)))
          (opencode--fit-window window (overlays-in (line-beginning-position (- 1 height))
                                                    (line-end-position (* 2 height)))))))))

(defun opencode-summary-fit-all-windows (&optional overlays)
  "Fit OVERLAYS, or the visible summaries, in each window showing this buffer."
  (dolist (window (get-buffer-window-list nil nil t))
    (if overlays
        (opencode--fit-window window overlays)
      (opencode--fit-visible window))))

(defun opencode--fit-near (window overlays)
  "Return those of OVERLAYS that WINDOW shows, or will once redisplayed.
They are those from a screen above to two below its start, as
`opencode--fit-visible' fits them, and those within a screen of its
point, which redisplay brings into view."
  (save-excursion
    (save-restriction
      (widen)
      (let* ((height (window-body-height window))
             (ranges (mapcar (lambda (position)
                               (goto-char position)
                               (cons (line-beginning-position (- 1 height))
                                     (line-end-position (* 2 height))))
                             (list (window-start window) (window-point window)))))
        (seq-filter (lambda (overlay)
                      (and (overlay-buffer overlay)
                           (seq-some (lambda (range) (<= (car range) (overlay-start overlay) (cdr range)))
                                     ranges)))
                    overlays)))))

(defun opencode--fit-flush (buffer)
  "Fit BUFFER's pending summaries that its windows show.
A transcript written whole changes thousands, which fitting all cost
tens of milliseconds a slice; the others are fitted when scrolled to."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((pending (seq-uniq opencode--fit-pending #'eq)))
        (setq opencode--fit-pending nil
              opencode--fit-timer nil)
        (when pending
          (dolist (window (get-buffer-window-list nil nil t))
            (opencode--fit-window window (opencode--fit-near window pending))))))))

(defun opencode-summary-fit-queue (overlay)
  "Fit changed summary OVERLAY in every window showing its buffer."
  (overlay-put overlay 'opencode-fit-state nil)
  (if (not inhibit-redisplay)
      (opencode-summary-fit-all-windows (list overlay))
    (push overlay opencode--fit-pending)
    (unless (timerp opencode--fit-timer)
      (setq opencode--fit-timer (run-with-timer 0 nil #'opencode--fit-flush (current-buffer))))))

(defun opencode-blocks-setup ()
  "Prepare block state, groups and window fitting in this session buffer."
  (opencode-blocks-ensure)
  (add-to-invisibility-spec 'opencode-group)
  (add-hook 'window-size-change-functions #'opencode--fit-visible nil t)
  (add-hook 'window-scroll-functions #'opencode--fit-visible nil t)
  (add-hook 'text-scale-mode-hook #'opencode-summary-fit-all-windows nil t))

;;;; Blocks drawn by earlier versions

(defun opencode-blocks-upgrade ()
  "Bring the blocks this session buffer shows to this version's look.
Earlier versions highlighted a summary's whole line under the mouse,
and drew its box otherwise; nor did they group the blocks of earlier
turns.  They called a progress update narration: a withheld one is
named anew, and the prose of one shown keeps standing for its block,
though without the label written now, until the transcript is written
again.  Points and windows stay at their text."
  (add-to-invisibility-spec 'opencode-group)
  (opencode-call-preserving-viewport
   (current-buffer)
   (lambda ()
     (opencode-without-undo
       (dolist (overlay (overlays-in (point-min) (point-max)))
         (when (overlay-get overlay 'opencode-narration)
           (overlay-put overlay 'opencode-progress-update t))
         (when (and (overlay-get overlay 'opencode-collapsible) (not (opencode-group-p overlay)))
           (overlay-put overlay 'mouse-face nil)
           (when (equal (plist-get (opencode-block-data overlay) :hidden-kind) "narration")
             (overlay-put overlay 'opencode-data
                          (plist-put (opencode-block-data overlay) :hidden-kind opencode-progress-update-kind)))
           (when-let* ((summary (opencode-block-summary overlay)))
             (opencode-replace-summary overlay summary)))))))
  (opencode-group-all-turns))

(provide 'opencode-blocks)
;;; opencode-blocks.el ends here
