;;; opencode-question.el --- The question panel  -*- lexical-binding: t; -*-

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

;; A form the service asks, the question tool's above all, is answered
;; in a panel at the bottom of the frame, laid out as coding agents'
;; own front ends lay out their questions (Claude Code, Gemini CLI,
;; OpenCode's terminal).  Its header line holds a tab per question
;; and, for a batch, a last tab reviewing the answers and submitting
;; them; its mode line the keys.  The buffer holds the question's body,
;; Markdown read as the transcript reads the agent's text, unless the
;; user sees it there already, the question, then its options as
;; numbered rows, each description under its label, and last the row
;; where an answer of one's own is typed in place.
;;
;; A number chooses its row; the arrows, n and p, j and k move the
;; cursor; RET chooses the row of the cursor, which in a single-choice
;; question goes on to the next question, and SPC chooses without going
;; on; in a question of several answers both toggle.  TAB and S-TAB go
;; from question to question, keeping the answers.  q, or C-g, which
;; the field where an answer is typed lets through, puts the panel
;; away, its answers kept, C-c C-c submits them and C-c C-k dismisses
;; the form.  While the cursor is on the row of one's own answer, the
;; keys type it, wherever scrolling took point.
;;
;; The panel knows nothing of sessions.  It shows questions, plists
;; made of a form's fields (`opencode-question-from-field') or of the
;; question tool's input (`opencode-question-from-input'); it keeps
;; what is chosen in the state its caller gives it, so that an answer
;; put away and shown again goes on where it was; and it calls its
;; caller back to submit or dismiss, and to tell whether the user sees
;; a question's body elsewhere.  A question block in a transcript
;; shows its options as the panel numbers them (`opencode-format-questions').

;;; Code:

(require 'cl-lib)
(require 'opencode-blocks)
(require 'opencode-common)
(require 'opencode-render)
(require 'seq)
(require 'subr-x)

;;;; Questions

(defun opencode-question--line (value)
  "Return VALUE trimmed when it is a string holding text, else nil."
  (and (stringp value) (not (string-blank-p value)) (string-trim value)))

(defconst opencode-question--yes-no
  '((:label "Yes" :value t) (:label "No" :value :false))
  "The options of a boolean field, their values as the service takes them.")

(defun opencode-question--options (options)
  "Return OPTIONS, alists of a form or of the question tool, as plists.
A description saying no more than its label is left out."
  (mapcar (lambda (option)
            (let-alist option
              (let ((label (format "%s" (or .label .value ""))))
                (list :label label
                      :value (if (assq 'value option) .value label)
                      :description (and (not (equal .description label))
                                        (opencode-question--line .description))))))
          options))

(defun opencode-question-from-field (field)
  "Return FIELD, a form's as the service sends it, as a question.
A question is a plist the question panel and question blocks show:
:key, the field's; :kind, `single', `multiple', `text' or `external';
:header, the short label of its tab; :question; :body, Markdown, or nil;
:options, plists of :label, :value and :description; :custom, non-nil
when an answer of one's own may be typed; :placeholder, shown in the
empty row where it is typed; and the field's constraints: :required,
:hidden, :when, :default, :numeric (`number' or `integer'), :minimum,
:maximum, :min-length, :max-length, :min-items, :max-items, and :url,
the page an external field opens."
  (let-alist field
    (let* ((boolean (equal .type "boolean"))
           (options (if boolean opencode-question--yes-no (opencode-question--options .options)))
           (kind (pcase .type
                   ("multiselect" 'multiple)
                   ("external" 'external)
                   ((or "number" "integer") 'text)
                   (_ (if options 'single 'text))))
           (title (opencode-question--line .title))
           (description (opencode-question--line .description)))
      (list :key .key :kind kind
            :header (or title description .key)
            :question (or description title .key)
            :body (opencode-field-body field)
            :options options
            :custom (and (memq kind '(single multiple)) (not boolean) .custom t)
            :placeholder (opencode-question--line .placeholder)
            :required (and .required t) :hidden (and .hidden t) :when .when :default .default
            :numeric (pcase .type ("number" 'number) ("integer" 'integer))
            :minimum .minimum :maximum .maximum
            :min-length .minLength :max-length .maxLength
            :min-items .minItems :max-items .maxItems
            :url .url))))

(defun opencode-question-from-input (question)
  "Return QUESTION, of the question tool's input, as a question.
See `opencode-question-from-field'; the values of its options are
their labels, and an answer of one's own may always be typed."
  (list :kind (if (eq (alist-get 'multiple question) t) 'multiple 'single)
        :header (opencode-question-label question)
        :question (format "%s" (or (alist-get 'question question) ""))
        :body (opencode-field-body question)
        :options (opencode-question--options (alist-get 'options question))
        :custom t))

;;;; Answers

;; What is chosen for a question is its state, (MARKED . TEXT): MARKED a
;; vector telling which of its options are chosen, TEXT the answer typed,
;; or nil.  A single-choice question has one option chosen, or a text.

(defun opencode-question-initial-state (question)
  "Return the state of QUESTION before the user answers it: its default chosen.
Nil when it has no default."
  (when-let* ((default (plist-get question :default)))
    (let* ((options (plist-get question :options))
           (defaults (ensure-list default))
           (typed (seq-remove (lambda (value)
                                (seq-some (lambda (option) (equal (plist-get option :value) value)) options))
                              defaults)))
      (pcase (plist-get question :kind)
        ('text (cons nil (format "%s" default)))
        ('external nil)
        (_ (cons (vconcat (mapcar (lambda (option) (and (member (plist-get option :value) defaults) t))
                                  options))
                 (and (plist-get question :custom) typed (format "%s" (car typed)))))))))

(defun opencode-question-chosen (question state)
  "Return what STATE chooses for QUESTION: the labels of its options, then the text typed."
  (append (cl-loop for option in (plist-get question :options)
                   for marked across (or (car state) [])
                   when marked collect (plist-get option :label))
          (and (cdr state) (list (cdr state)))))

(defun opencode-question-answered-p (question state)
  "Return non-nil when STATE answers QUESTION.
An external question, which only opens a page, needs no answer."
  (or (eq (plist-get question :kind) 'external)
      (and (opencode-question-chosen question state) t)))

(defun opencode-question--number (text numeric)
  "Return TEXT read as a number, a whole one when NUMERIC is `integer', or nil."
  (let ((text (string-trim text)))
    (and (string-match-p (if (eq numeric 'integer)
                             "\\`[-+]?[0-9]+\\'"
                           "\\`[-+]?\\([0-9]+\\.?[0-9]*\\|\\.[0-9]+\\)\\([eE][-+]?[0-9]+\\)?\\'")
                         text)
         (string-to-number text))))

(defun opencode-question-value (question state)
  "Return the value STATE answers QUESTION with, as the service takes it, or nil."
  (let ((values (append (cl-loop for option in (plist-get question :options)
                                 for marked across (or (car state) [])
                                 when marked collect (plist-get option :value))
                        (and (cdr state) (list (cdr state))))))
    (pcase (plist-get question :kind)
      ('multiple (and values (vconcat values)))
      ('single (car values))
      ('text (when-let* ((text (cdr state)))
               (if-let* ((numeric (plist-get question :numeric)))
                   (opencode-question--number text numeric)
                 text))))))

(defun opencode-question-problem (question state &optional submitting)
  "Return what is wrong with STATE as the answer to QUESTION, a sentence, or nil.
SUBMITTING checks too that a required question is answered."
  (let ((text (cdr state))
        (count (length (opencode-question-chosen question state)))
        (numeric (plist-get question :numeric)))
    (cl-flet ((limit (key) (let ((value (plist-get question key))) (and (numberp value) value))))
      (cond
       ((and submitting (plist-get question :required) (not (opencode-question-answered-p question state)))
        "This question needs an answer.")
       ((and text numeric)
        (let ((number (opencode-question--number text numeric)))
          (cond ((null number) (if (eq numeric 'integer) "Type a whole number." "Type a number."))
                ((and (limit :minimum) (< number (limit :minimum))) (format "Type %s or more." (limit :minimum)))
                ((and (limit :maximum) (> number (limit :maximum))) (format "Type %s or less." (limit :maximum))))))
       ((and text (limit :min-length) (length< text (limit :min-length)))
        (format "Type %d characters or more." (limit :min-length)))
       ((and text (limit :max-length) (length> text (limit :max-length)))
        (format "Type %d characters at most." (limit :max-length)))
       ((and (eq (plist-get question :kind) 'multiple) (> count 0)
             (limit :min-items) (< count (limit :min-items)))
        (format "Choose %d or more." (limit :min-items)))
       ((and (eq (plist-get question :kind) 'multiple) (limit :max-items) (> count (limit :max-items)))
        (format "Choose %d at most." (limit :max-items)))))))

(defun opencode-question-active-p (questions states index)
  "Return non-nil when question INDEX of QUESTIONS is asked, given their STATES.
A hidden question never is; one with conditions only once each holds
of the answer to the earlier question it names, which a question not
answered, or not asked, never does."
  (let ((question (nth index questions)))
    (and (not (plist-get question :hidden))
         (seq-every-p
          (lambda (condition)
            (let-alist condition
              (when-let* ((other (cl-position .key questions :end index :test #'equal
                                              :key (lambda (question) (plist-get question :key))))
                          ((opencode-question-active-p questions states other))
                          ((opencode-question-answered-p (nth other questions) (aref states other))))
                (let* ((value (opencode-question-value (nth other questions) (aref states other)))
                       (holds (if (vectorp value)
                                  (and (seq-contains-p value .value #'equal) t)
                                (equal (if (eq value :false) nil value) .value))))
                  (xor (equal .op "neq") holds)))))
          (plist-get question :when)))))

(defun opencode-question-answer (questions states)
  "Return the answer STATES give QUESTIONS, as the service takes a form's reply.
An alist of each question's key, a symbol, and its value; a question
not answered, not asked or only opening a page is left out."
  (cl-loop for question in questions
           for index from 0
           for value = (and (opencode-question-active-p questions states index)
                            (opencode-question-value question (aref states index)))
           when value collect (cons (intern (plist-get question :key)) value)))

;;;; Rows

(defface opencode-question-pointer
  '((t :inherit minibuffer-prompt))
  "The pointer before the row of the cursor in the question panel."
  :group 'opencode-faces)

(defface opencode-question-current
  '((t :inherit bold))
  "The row of the cursor in the question panel."
  :group 'opencode-faces)

(defface opencode-question-description
  '((t :inherit shadow))
  "The descriptions of options, in the question panel and in question blocks."
  :group 'opencode-faces)

(defface opencode-question-tab
  '((t :inherit shadow))
  "The tabs of the question panel."
  :group 'opencode-faces)

(defface opencode-question-tab-current
  '((t :inherit (highlight bold)))
  "The tab of the question the question panel shows."
  :group 'opencode-faces)

(defconst opencode-question--own-answer "Type your own answer…"
  "What the empty row of an answer of one's own says.")

(defun opencode-question--face (string face)
  "Return STRING in FACE, in buffers fontified or not."
  (propertize string 'face face 'font-lock-face face))

(defun opencode-question--row-text (gutter mark label &optional description face)
  "Return a row: GUTTER, MARK, then LABEL in FACE, and DESCRIPTION under LABEL."
  (let ((indent (make-string (string-width (concat gutter mark)) ?\s)))
    (concat gutter mark (if face (opencode-question--face label face) label)
            (when description
              (concat "\n" indent
                      (opencode-question--face (string-replace "\n" (concat "\n" indent) description)
                                               'opencode-question-description))))))

(defun opencode-question--block-rows (question chosen answered)
  "Return the rows of QUESTION in its block, CHOSEN the labels answered.
ANSWERED non-nil marks those chosen, and shows the others dim; else
the rows are numbered as the panel numbers them."
  (let* ((options (plist-get question :options))
         (labels (mapcar (lambda (option) (plist-get option :label)) options))
         (typed (seq-remove (lambda (answer)
                              (seq-some (lambda (label) (string-equal-ignore-case label answer)) labels))
                            chosen)))
    (string-join
     (append
      (cl-loop for option in options
               for row from 1
               for label = (plist-get option :label)
               for picked = (seq-some (lambda (answer) (string-equal-ignore-case answer label)) chosen)
               collect (cond
                        ((not answered)
                         (opencode-question--row-text "  " (format "%d. " row) label (plist-get option :description)))
                        (picked
                         (opencode-question--row-text "  " (opencode-question--face "✓ " 'success) label
                                                      (plist-get option :description) 'success))
                        (t (opencode-question--row-text "    " "" label (plist-get option :description) 'shadow))))
      (cond
       ((not answered)
        (and (plist-get question :custom)
             (list (opencode-question--row-text "  " (format "%d. " (1+ (length options)))
                                                opencode-question--own-answer nil 'shadow))))
       (typed (mapcar (lambda (answer)
                        (opencode-question--row-text "  " (opencode-question--face "✎ " 'success) answer nil 'success))
                      typed))
       ((null chosen) (list (opencode-question--face "  (unanswered)" 'shadow)))))
     "\n")))

(defun opencode-format-questions (questions &optional answers bodies)
  "Return QUESTIONS, the question tool's input, with their options.
The options are numbered as the question panel numbers them; the text
is verbatim.  ANSWERS, the chosen labels per question, marks each
chosen option and shows typed answers in place of the numbers.  BODIES
puts each question's body first, read as Markdown, as an answer is,
its tables laid out as an answer's: for a block written before the
transcript showed bodies above their block (see
`opencode-question-body-above')."
  (string-join
   (cl-loop for input in questions
            for index from 0
            for question = (opencode-question-from-input input)
            for body = (and bodies (plist-get question :body))
            collect
            (concat
             (when body
               (concat (propertize body 'opencode-tables t) (opencode-fontify-as "\n\n" 'verbatim)))
             (opencode-fontify-as
              (concat "❓ " (plist-get question :question) "\n"
                      (opencode-question--block-rows question (and answers (nth index answers)) answers))
              'verbatim)))
   (opencode-fontify-as "\n\n" 'verbatim)))

;;;; The panel

(defcustom opencode-question-height 0.5
  "Most of the frame's height the question panel takes.
A float is a fraction of the frame's height, an integer a number of
lines.  A longer question scrolls, the row of the cursor in view."
  :type '(choice (float :tag "Fraction of the frame's height") (integer :tag "Lines"))
  :group 'opencode)

(defcustom opencode-question-display-action
  '((display-buffer-reuse-window display-buffer-in-side-window)
    (side . bottom) (slot . 1) (window-height . opencode-question-fit-window))
  "How the question panel shows, a `display-buffer' action."
  :type 'sexp
  :group 'opencode)

(make-obsolete-variable 'opencode-question-body-height
                        "the question panel shows a question's body whole and scrolls."
                        "2.2.0")

(defconst opencode-question-buffer-name "*OpenCode question*"
  "Name of the buffer of the question panel.")

(defvar opencode-question--panel nil
  "Plist of what the question panel shows, or nil when it shows nothing.
:questions, the questions; :state, the plist its caller keeps, whose
:answers holds the state of each question, a vector, and :index the
question shown, or `submit' for the review; :heading, a line naming
the session asking, or nil; :submit, :dismiss and :closed, functions
of no argument called once the panel went, to submit its answers,
dismiss the form, or keep it for later; :body-shown, a function of a
question telling that the user sees its body elsewhere, or nil;
:service, the service its bodies' links are made for; :origin, the
window selected before it showed; :cursor, the row of the cursor;
:rows, how many rows it shows; :field-row, the row of the field, or
nil; :problem, what is wrong with the answer, said under it.")

(defvar-local opencode-question--field nil
  "Markers (START . END) of the panel's field, where an answer is typed, or nil.")

(defvar-local opencode-question--overlays nil
  "The overlays of the panel: (POINTER CURRENT PLACEHOLDER).")

(defvar-local opencode-question--top nil
  "What the top of the panel shows, as (HEADING BODY), or nil when it was not written.
The top is the panel's heading, then the body of the question shown;
rendering keeps it while they stay the same, so that only the question
and its rows are written anew.")

(defvar-local opencode-question--top-end nil
  "Marker where the top of the panel ends and the question begins, or nil.")

(defvar-local opencode-question--body nil
  "Markers (START . END) of the body the top of the panel shows, or nil.")

(defvar-local opencode-question--markdown nil
  "Whether the panel reads bodies as Markdown: t, `failed', or nil before the first body.")

(defvar opencode-question--rendering nil
  "Non-nil while the panel's buffer is written anew.")

(defmacro opencode-question--in-panel (&rest body)
  "Run BODY in the buffer of the question panel, which must show a form."
  (declare (indent 0) (debug t))
  `(let ((buffer (get-buffer opencode-question-buffer-name)))
     (unless (and opencode-question--panel (buffer-live-p buffer))
       (user-error "No OpenCode question is shown"))
     (with-current-buffer buffer ,@body)))

(defun opencode-question--get (key)
  "Return KEY of the panel's plist."
  (plist-get opencode-question--panel key))

(defun opencode-question--put (key value)
  "Set KEY of the panel's plist to VALUE."
  (setq opencode-question--panel (plist-put opencode-question--panel key value)))

(defun opencode-question--questions ()
  "Return the questions of the panel."
  (opencode-question--get :questions))

(defun opencode-question--states ()
  "Return the states of the panel's questions, a vector its caller keeps."
  (plist-get (opencode-question--get :state) :answers))

(defun opencode-question--active ()
  "Return the indexes of the panel's questions asked."
  (let ((questions (opencode-question--questions))
        (states (opencode-question--states)))
    (cl-loop for index below (length questions)
             when (opencode-question-active-p questions states index) collect index)))

(defun opencode-question--review-p ()
  "Return non-nil when the panel has a tab to review and submit the answers.
It has unless it asks one question, whose choice or typed answer then
submits it."
  (let ((active (opencode-question--active)))
    (or (null active) (cdr active)
        (memq (plist-get (nth (car active) (opencode-question--questions)) :kind)
              '(multiple external)))))

(defun opencode-question--current ()
  "Return the index of the question the panel shows, or `submit' for its review.
A question no longer asked gives way to the next one asked."
  (let ((index (plist-get (opencode-question--get :state) :index))
        (active (opencode-question--active)))
    (cond
     ((and (eq index 'submit) (opencode-question--review-p)) 'submit)
     ((memql index active) index)
     ((seq-find (lambda (other) (> other (if (natnump index) index -1))) active))
     ((car active))
     (t 'submit))))

(defun opencode-question--state (index)
  "Return the state of question INDEX, with a vector of marks of its options."
  (let ((state (aref (opencode-question--states) index))
        (count (length (plist-get (nth index (opencode-question--questions)) :options))))
    (cons (if (length= (car state) count) (copy-sequence (car state)) (make-vector count nil))
          (cdr state))))

(defun opencode-question--initial-row (index)
  "Return the row the cursor starts on in question INDEX, or the review's.
That is the option chosen first, else the typed answer, else the first row."
  (if (eq index 'submit)
      (length (opencode-question--active))
    (let* ((question (nth index (opencode-question--questions)))
           (state (opencode-question--state index))
           (options (plist-get question :options)))
      (or (cl-position t (car state))
          (and (cdr state) (length options))
          0))))

;;;;; Bodies

(defun opencode-question--shown-body (index)
  "Return the body the panel shows before question INDEX, Markdown, or nil.
Nil when the question has none, or when the panel's caller says the
user sees it elsewhere, in a transcript a window shows.  Asked whenever
the panel writes the question, so that the body comes back once that
transcript is out of view, and goes once it is in view."
  (let ((question (nth index (opencode-question--questions))))
    (when-let* ((body (plist-get question :body)))
      (unless (when-let* ((shown (opencode-question--get :body-shown)))
                (funcall shown question))
        body))))

(defun opencode-question--markdown-p ()
  "Return non-nil when the panel reads bodies as Markdown, set up the first time.
It is set up as session buffers are (see `opencode-markdown-setup'), so
that a body shows as the transcript shows the agent's text; only once
a body shows, as setting it up looks up grammars, which can take a
tenth of a second.  Should a grammar be missing, bodies show as written."
  (unless opencode-question--markdown
    (setq opencode-question--markdown
          (condition-case err
              (progn
                (opencode-markdown-setup)
                ;; Its cycling would take TAB, which goes to the next question, on a heading.
                (outline-minor-mode -1)
                (font-lock-refresh-defaults)
                (add-hook 'window-size-change-functions #'opencode-question--reflow nil t)
                t)
            (error
             (message "OpenCode question bodies show as written: %s" (error-message-string err))
             'failed))))
  (eq opencode-question--markdown t))

(defun opencode-question--confine ()
  "Have the panel's Markdown parser read its body alone.
The rest of the panel is no Markdown.  Parsed as such, the question and
each of its rows would get a parser at every rendering, each costing
milliseconds, and a body leaving a code block open would run over them.
Without a body, the parser reads nothing."
  (when (and (eq opencode-question--markdown t) (treesit-parser-p treesit-primary-parser))
    (treesit-parser-set-included-ranges
     treesit-primary-parser
     (list (if-let* ((body opencode-question--body))
               (cons (marker-position (car body)) (marker-position (cdr body)))
             (cons (point-min) (point-min)))))))

(defun opencode-question--reflow (&rest _)
  "Lay the tables of the panel's body out again once its window changed size.
As session buffers do theirs (see `opencode-rerender-tables-function').
A body laid out anew moves what follows it, so the undo records of
the field, made before, are dropped, as a rendering drops them."
  (when opencode-question--body
    (let ((tick (buffer-chars-modified-tick)))
      (let ((buffer-undo-list t))
        (opencode--rerender-tables))
      (unless (= tick (buffer-chars-modified-tick))
        (setq buffer-undo-list nil)
        (set-buffer-modified-p nil)
        (opencode-question--confine)))))

(defun opencode-question--verbatim (start end)
  "Have the panel's text from START to END show as written, whatever Markdown reads in it.
Its faces become its `font-lock-face' too, which fontification leaves
alone, as the transcript's text kept verbatim has them: the text the
panel writes, and the heading its caller gives, have them as `face',
which fontification removes."
  (with-silent-modifications
    (let ((position start))
      (while (< position end)
        (let ((next (min (next-single-property-change position 'face nil end)
                         (next-single-property-change position 'font-lock-face nil end))))
          (when-let* ((face (get-text-property position 'face))
                      ((not (get-text-property position 'font-lock-face))))
            (put-text-property position next 'font-lock-face face))
          (setq position next))))
    (put-text-property start end 'opencode-fontify 'verbatim)))

(defun opencode-question--insert-body (body)
  "Insert Markdown BODY at point, then a blank line, as the transcript shows the agent's text.
The panel's own Markdown fontifies it, its links are made as output's,
and its tables rendered by `opencode-render-table-function', for the
service and in the directory of the buffer the panel was shown from
\(see `opencode-question-show'); it shows as written should no grammar
read it."
  (let ((start (point))
        (end (progn (insert body) (point))))
    (when (opencode-question--markdown-p)
      (opencode-with-service (opencode-question--get :service)
        (with-demoted-errors "OpenCode cannot render a question's body: %S"
          (opencode-buttonize start end t)
          (opencode-render-tables-between start end))))
    (goto-char (point-max))
    (insert "\n\n")
    (setq opencode-question--body (cons (copy-marker start) (point-marker)))))

(defun opencode-question--forget-top ()
  "Let go of the top of the panel, which the next rendering writes anew."
  (when opencode-question--top-end
    (set-marker opencode-question--top-end nil))
  (when opencode-question--body
    (set-marker (car opencode-question--body) nil)
    (set-marker (cdr opencode-question--body) nil))
  (setq opencode-question--top nil
        opencode-question--top-end nil
        opencode-question--body nil))

(defun opencode-question--write-top (heading body)
  "Write the top of the panel: HEADING, a line naming who asks, then BODY, Markdown.
Either may be nil.  A top showing them already is kept, its body
fontified and its tables laid out, and what follows it deleted, so that
choosing an option writes its rows alone."
  (let ((top (list heading body)))
    (if (and opencode-question--top-end (equal top opencode-question--top))
        (delete-region opencode-question--top-end (point-max))
      (opencode-question--forget-top)
      (erase-buffer)
      ;; Set up before any text is written, which its folding would read.
      (when body
        (opencode-question--markdown-p))
      (when heading
        (insert heading "\n\n")
        (opencode-question--verbatim (point-min) (point)))
      (when body
        (opencode-question--insert-body body))
      (setq opencode-question--top top
            opencode-question--top-end (point-marker))
      (opencode-question--confine))))

;;;;; Writing the panel

(defvar opencode-question-row-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "<mouse-1>" #'opencode-question-click)
    map)
  "Keymap of the rows of the question panel.")

(defvar-keymap opencode-question-mode-map
  :doc "Keymap of the question panel."
  :parent special-mode-map
  "<down>" #'opencode-question-next-row
  "C-n" #'opencode-question-next-row
  "n" #'opencode-question-next-row
  "j" #'opencode-question-next-row
  "<up>" #'opencode-question-previous-row
  "C-p" #'opencode-question-previous-row
  "p" #'opencode-question-previous-row
  "k" #'opencode-question-previous-row
  "1" #'opencode-question-pick "2" #'opencode-question-pick "3" #'opencode-question-pick
  "4" #'opencode-question-pick "5" #'opencode-question-pick "6" #'opencode-question-pick
  "7" #'opencode-question-pick "8" #'opencode-question-pick "9" #'opencode-question-pick
  "RET" #'opencode-question-choose
  "SPC" #'opencode-question-toggle
  ;; Unbound, Emacs reads it as SPC; `special-mode-map' scrolls with it.
  "S-SPC" nil
  "TAB" #'opencode-question-next-question
  "<right>" #'opencode-question-next-question
  "<backtab>" #'opencode-question-previous-question
  "<left>" #'opencode-question-previous-question
  "C-c C-c" #'opencode-question-submit
  "C-c C-k" #'opencode-question-dismiss
  "q" #'opencode-question-later
  ;; It puts away a question whose cursor is in the field, where q types.
  "C-g" #'opencode-question-later)

(defconst opencode-question--field-commands
  '( self-insert-command quoted-insert newline electric-newline-and-maybe-indent open-line
     yank yank-pop clipboard-yank transpose-chars transpose-words cycle-spacing mark-whole-buffer
     backward-char forward-char left-char right-char backward-word forward-word left-word right-word
     beginning-of-line end-of-line move-beginning-of-line move-end-of-line
     delete-backward-char delete-char delete-forward-char kill-line kill-word backward-kill-word)
  "The commands whose keys act in the panel's field alone.
See `opencode-question-edit-field'.")

(defvar opencode-question-field-map
  (let ((map (make-keymap)))
    (set-keymap-parent map opencode-question-mode-map)
    (set-char-table-range (nth 1 map) (cons ?\s (max-char)) #'self-insert-command)
    (dolist (command opencode-question--field-commands)
      (keymap-set map (format "<remap> <%s>" command) #'opencode-question-edit-field))
    (keymap-set map "DEL" #'delete-backward-char)
    (keymap-set map "<delete>" #'delete-forward-char)
    (keymap-set map "<left>" #'left-char)
    (keymap-set map "<right>" #'right-char)
    map)
  "Keymap of the panel while its cursor is on the field's row.
An answer of one's own is typed there: its keys type and edit it; the
panel's, such as RET, TAB and the arrows up and down, keep what was
typed first.")

(defun opencode-question--insert-row (row text)
  "Insert TEXT as ROW of the panel, its first two characters its gutter.
A click on it chooses it."
  (insert (propertize (concat text "\n") 'opencode-question-row row
                      'mouse-face 'highlight 'keymap opencode-question-row-map
                      'help-echo "mouse-1: choose")))

(defun opencode-question--field-properties (row)
  "Return the text properties of the field on ROW, where an answer is typed.
What is typed shows as typed, whatever Markdown would read in it."
  (list 'opencode-question-row row 'inhibit-read-only t
        'field 'opencode-question 'opencode-fontify 'verbatim))

(defun opencode-question--insert-field (row question state)
  "Insert ROW, the field where the answer to QUESTION is typed, STATE's text in it.
The field is the only text of the panel that can be edited.  Emacs
lets text be inserted where the character after it allows, and the
character ending the field does, though it cannot be deleted itself,
nor can the character before the field."
  (let* ((kind (plist-get question :kind))
         (text (or (cdr state) ""))
         (chosen (and (cdr state) (eq kind 'single) (not (cl-position t (car state))))))
    (insert (propertize (concat "  " (if (eq kind 'text) "✎" (format "%d." (1+ row)))
                                (when (eq kind 'multiple)
                                  (if (cdr state) (opencode-question--face " [x]" 'success) " [ ]")))
                        'opencode-question-row row)
            (propertize " " 'opencode-question-row row 'read-only t 'rear-nonsticky '(read-only)))
    (let ((start (point))
          end)
      (insert (apply #'propertize text (opencode-question--field-properties row)))
      (setq end (point))
      (when chosen
        (insert (propertize (opencode-question--face " ✓" 'success) 'opencode-question-row row)))
      (insert (propertize "\n" 'opencode-question-row row))
      (add-text-properties end (1+ end) '(inhibit-read-only t read-only t))
      ;; Made once the row is written, the end following only what is typed at it.
      (setq opencode-question--field (cons (copy-marker start) (copy-marker end t)))
      (let ((placeholder (make-overlay (1- start) start nil t nil))
            (text (or (plist-get question :placeholder)
                      (if (eq kind 'text)
                          (pcase (plist-get question :numeric)
                            ('integer "Type a whole number…")
                            ('number "Type a number…")
                            (_ "Type your answer…"))
                        opencode-question--own-answer))))
        ;; The cursor shows on the placeholder's first character, where typing starts.
        (overlay-put placeholder 'opencode-question-placeholder
                     (propertize text 'face 'shadow 'cursor t))
        (setcar (nthcdr 2 opencode-question--overlays) placeholder)
        (opencode-question--show-placeholder)))))

(defun opencode-question--show-placeholder ()
  "Show what the field is for in it while it is empty."
  (when-let* ((field opencode-question--field)
              (placeholder (nth 2 opencode-question--overlays))
              ((overlay-buffer placeholder)))
    (overlay-put placeholder 'after-string
                 (and (= (car field) (cdr field))
                      (overlay-get placeholder 'opencode-question-placeholder)))))

(defun opencode-question--instruction (question)
  "Return the line telling how QUESTION is answered."
  (let ((own (plist-get question :custom)))
    (concat
     (pcase (plist-get question :kind)
       ('single (if own "Choose one answer, or type your own" "Choose one answer"))
       ('multiple (if own "Choose any that apply, or type your own" "Choose any that apply"))
       ('external "Open the page, then submit")
       (_ (pcase (plist-get question :numeric)
            ('integer "Type a whole number")
            ('number "Type a number")
            (_ "Type your answer"))))
     (let ((minimum (plist-get question :minimum))
           (maximum (plist-get question :maximum)))
       (cond ((and (numberp minimum) (numberp maximum)) (format " from %s to %s" minimum maximum))
             ((numberp minimum) (format ", %s or more" minimum))
             ((numberp maximum) (format ", %s or less" maximum))))
     (when (plist-get question :required) " (required)"))))

(defun opencode-question--insert-question (index)
  "Insert question INDEX of the panel: the question, then its rows.
Its body, if shown, is the top's (see `opencode-question--write-top')."
  (let* ((question (nth index (opencode-question--questions)))
         (state (opencode-question--state index))
         (kind (plist-get question :kind))
         (options (plist-get question :options))
         (rows 0)
         (field nil))
    (insert (propertize (concat "❓ " (plist-get question :question)) 'face 'bold) "\n"
            (propertize (opencode-question--instruction question) 'face 'shadow) "\n\n")
    (cl-loop for option in options
             for row from 0
             for marked = (aref (car state) row)
             do (opencode-question--insert-row
                 row
                 (opencode-question--row-text
                  "  "
                  (concat (format "%d. " (1+ row))
                          (when (eq kind 'multiple)
                            (if marked (opencode-question--face "[x] " 'success) "[ ] ")))
                  (concat (plist-get option :label)
                          (when (and marked (eq kind 'single)) (opencode-question--face " ✓" 'success)))
                  (plist-get option :description)))
             do (cl-incf rows))
    (when (or (plist-get question :custom) (eq kind 'text))
      (setq field rows)
      (opencode-question--insert-field rows question state)
      (cl-incf rows))
    (when (eq kind 'external)
      (opencode-question--insert-row rows (concat "  ↗ Open " (format "%s" (plist-get question :url))))
      (cl-incf rows))
    (when-let* ((problem (opencode-question--get :problem)))
      (insert "\n" (propertize (concat "⚠ " problem) 'face 'error) "\n"))
    (opencode-question--put :rows rows)
    (opencode-question--put :field-row field)))

(defun opencode-question--insert-review ()
  "Insert the review of the panel's answers, its last row submitting them."
  (let* ((questions (opencode-question--questions))
         (states (opencode-question--states))
         (active (opencode-question--active))
         (width (min 24 (apply #'max 1 (mapcar (lambda (index)
                                                 (string-width (plist-get (nth index questions) :header)))
                                               active))))
         (missing 0))
    (insert (propertize "Review your answers" 'face 'bold) "\n\n")
    (cl-loop for index in active
             for row from 0
             for question = (nth index questions)
             for state = (aref states index)
             for chosen = (opencode-question-chosen question state)
             do (unless (opencode-question-answered-p question state) (cl-incf missing))
             do (opencode-question--insert-row
                 row
                 (concat "  " (format "%d. " (1+ row))
                         (string-pad (truncate-string-to-width (plist-get question :header) width nil nil "…")
                                     width)
                         "  "
                         (cond (chosen (opencode-question--face (string-join chosen ", ") 'success))
                               ((eq (plist-get question :kind) 'external)
                                (opencode-question--face (format "%s" (plist-get question :url)) 'shadow))
                               (t (opencode-question--face "(no answer)" 'warning))))))
    (when (> missing 0)
      (insert "\n" (propertize (format "⚠ %s no answer" (if (= missing 1) "1 question has"
                                                          (format "%d questions have" missing)))
                               'face 'warning)
              "\n"))
    (when-let* ((problem (opencode-question--get :problem)))
      (insert "\n" (propertize (concat "⚠ " problem) 'face 'error) "\n"))
    (insert "\n")
    (opencode-question--insert-row (length active)
                                   (concat "  " (opencode-question--face "Submit answers" 'success)))
    (opencode-question--put :rows (1+ (length active)))
    (opencode-question--put :field-row nil)))

(defun opencode-question--forget-field ()
  "Let go of the panel's field and overlays, before it is written anew."
  (when opencode-question--field
    (set-marker (car opencode-question--field) nil)
    (set-marker (cdr opencode-question--field) nil)
    (setq opencode-question--field nil))
  (mapc (lambda (overlay) (when overlay (delete-overlay overlay))) opencode-question--overlays)
  (setq opencode-question--overlays
        (list (make-overlay (point-min) (point-min)) (make-overlay (point-min) (point-min)) nil)))

(defun opencode-question--row-start (row)
  "Return where ROW of the panel starts, or nil."
  (text-property-any (point-min) (point-max) 'opencode-question-row row))

(defun opencode-question--set-cursor (row &optional place)
  "Put the panel's cursor on ROW, its first row when ROW is none.
PLACE puts point there too: at the end of the field on its row, else at
the row's start.  Point shows only in the field, and the row decides
what the keys do: those of `opencode-question-field-map' on the field's."
  (let* ((rows (or (opencode-question--get :rows) 0))
         (row (if (and (natnump row) (< row rows)) row 0))
         (start (opencode-question--row-start row))
         (field (eql row (opencode-question--get :field-row))))
    (opencode-question--put :cursor row)
    (pcase-let ((`(,pointer ,current . ,_) opencode-question--overlays))
      (if (not start)
          (progn (delete-overlay pointer) (delete-overlay current))
        (move-overlay pointer start (+ start 2))
        (overlay-put pointer 'display (propertize "❯ " 'face 'opencode-question-pointer))
        (move-overlay current (+ start 2) (save-excursion (goto-char start) (pos-eol)))
        (overlay-put current 'face 'opencode-question-current)
        (when place
          (goto-char (if field (cdr opencode-question--field) start)))))
    (setq-local cursor-type (and field t))
    (use-local-map (if field opencode-question-field-map opencode-question-mode-map))))

(defun opencode-question--render (&optional same)
  "Write the panel's question, or its review, anew, the cursor on its row.
SAME keeps the window's start, the panel showing the same question.
The top, the heading and the question's body, is kept when it shows
them already (see `opencode-question--write-top'); what follows is
written as is, whatever Markdown would read in it."
  (when-let* ((buffer (get-buffer opencode-question-buffer-name))
              ((and opencode-question--panel (buffer-live-p buffer))))
    (with-current-buffer buffer
      (let* ((window (get-buffer-window buffer))
             (start (and same (window-live-p window) (window-start window)))
             (index (opencode-question--current))
             (opencode-question--rendering t)
             (inhibit-read-only t))
        (opencode-question--forget-field)
        (opencode-question--write-top (opencode-question--get :heading)
                                      (and (natnump index) (opencode-question--shown-body index)))
        (goto-char (point-max))
        (let ((rest (point)))
          (if (eq index 'submit)
              (opencode-question--insert-review)
            (opencode-question--insert-question index))
          (opencode-question--verbatim rest (point-max)))
        (setq buffer-undo-list nil)
        (set-buffer-modified-p nil)
        (opencode-question--set-cursor (opencode-question--get :cursor) t)
        (when (window-live-p window)
          (opencode-question-fit-window window)
          (set-window-point window (point))
          (set-window-start window (or start (point-min)) t))
        (force-mode-line-update)))))

(defun opencode-question-fit-window (window)
  "Fit WINDOW to the question panel it shows, `opencode-question-height' at most."
  (let ((height (if (floatp opencode-question-height)
                    (floor (* opencode-question-height (frame-height (window-frame window))))
                  opencode-question-height)))
    (fit-window-to-buffer window (max window-min-height height) window-min-height)))

;;;;; Header and mode lines

(defun opencode-question--tab (label target current)
  "Return the tab LABEL showing TARGET, a question's index or `submit'.
CURRENT non-nil says the panel shows it."
  (let ((map (make-sparse-keymap)))
    (keymap-set map "<header-line> <mouse-1>"
                (lambda ()
                  (interactive)
                  (opencode-question--in-panel
                    (opencode-question--commit-field)
                    (opencode-question--goto target))))
    (propertize (concat " " (string-replace "%" "%%" label) " ")
                'face (if current 'opencode-question-tab-current 'opencode-question-tab)
                'mouse-face 'mode-line-highlight 'local-map map
                'help-echo "mouse-1: show this tab")))

(defun opencode-question--tab-line ()
  "Return the header line of the question panel: its tabs."
  (when opencode-question--panel
    (let ((questions (opencode-question--questions))
          (states (opencode-question--states))
          (current (opencode-question--current)))
      (concat
       (mapconcat (lambda (index)
                    (let ((question (nth index questions)))
                      (opencode-question--tab
                       (concat (if (opencode-question-answered-p question (aref states index)) "☑ " "☐ ")
                               (truncate-string-to-width (plist-get question :header) 24 nil nil "…"))
                       index (eql index current))))
                  (opencode-question--active) "")
       (when (opencode-question--review-p)
         (opencode-question--tab "✔ Submit" 'submit (eq current 'submit)))))))

(defun opencode-question--hints ()
  "Return the mode line of the question panel: the keys that answer."
  (when opencode-question--panel
    (let* ((index (opencode-question--current))
           (question (and (natnump index) (nth index (opencode-question--questions))))
           (kind (plist-get question :kind))
           (options (length (plist-get question :options)))
           (tabs (opencode-question--review-p))
           (field (eql (opencode-question--get :cursor) (opencode-question--get :field-row)))
           (hints (cond
                   ((eq index 'submit)
                    '(("↑↓" . "move") ("RET" . "submit, or change the answer") ("TAB" . "questions")))
                   (field
                    `(("RET" . ,(if (eq kind 'multiple) "keep" "choose")) ("↑↓" . "leave")
                      ,@(and tabs '(("TAB" . "next")))))
                   (t
                    `(("↑↓" . "move")
                      ,@(and (> options 0)
                             `((,(if (> options 1) (format "1-%d" (min options 9)) "1")
                                . ,(if (eq kind 'multiple) "toggle" "choose"))))
                      ,@(if (eq kind 'multiple)
                            '(("SPC" . "toggle"))
                          '(("RET" . "choose")))
                      ,@(and tabs '(("TAB" . "next"))))))))
      (string-replace
       "%" "%%"
       (concat " "
               (mapconcat (lambda (hint) (concat (propertize (car hint) 'face 'help-key-binding) " " (cdr hint)))
                          (append hints
                                  (and (or tabs field) '(("C-c C-c" . "submit")))
                                  (list (cons (if field "C-g" "q") "later") '("C-c C-k" . "dismiss")))
                          "  "))))))

;;;;; Answering

(defun opencode-question--commit-field (&optional choose)
  "Keep what is typed in the panel's field as the answer of its question.
In a single-choice question, an answer typed anew, or any when CHOOSE,
is the one chosen, the options cleared.  A field the cursor left was
kept then: what it still holds is no answer once an option is chosen.
Return non-nil when the question's state changed."
  (when-let* ((field opencode-question--field)
              ((marker-buffer (car field)))
              ((eql (opencode-question--get :cursor) (opencode-question--get :field-row)))
              (index (opencode-question--current))
              ((natnump index)))
    (with-current-buffer (marker-buffer (car field))
      (let* ((question (nth index (opencode-question--questions)))
             (state (opencode-question--state index))
             (text (opencode-question--line (buffer-substring-no-properties (car field) (cdr field))))
             (single (eq (plist-get question :kind) 'single)))
        (when (or (not (equal text (cdr state))) (and choose single text (cl-position t (car state))))
          (when (and single text)
            (fillarray (car state) nil))
          (aset (opencode-question--states) index (cons (car state) text))
          (opencode-question--put :problem nil)
          t)))))

(defun opencode-question--goto (index &optional problem)
  "Show question INDEX, or the review when INDEX is `submit', saying PROBLEM.
The cursor starts on what is chosen."
  (plist-put (opencode-question--get :state) :index index)
  (opencode-question--put :problem problem)
  (opencode-question--put :cursor (opencode-question--initial-row (opencode-question--current)))
  (opencode-question--render))

(defun opencode-question--move-cursor (row)
  "Move the panel's cursor to ROW, keeping what was typed in the field it leaves."
  (if (and (not (eql row (opencode-question--get :cursor)))
           (eql (opencode-question--get :cursor) (opencode-question--get :field-row))
           (opencode-question--commit-field))
      (progn (opencode-question--put :cursor row)
             (opencode-question--render t))
    (opencode-question--set-cursor row t)))

(defun opencode-question--advance ()
  "Go on from the question shown: to the next one asked, else to the review, else submit."
  (let* ((index (opencode-question--current))
         (question (nth index (opencode-question--questions)))
         (problem (opencode-question-problem question (opencode-question--state index)))
         (next (seq-find (lambda (other) (> other index)) (opencode-question--active))))
    (cond
     (problem (opencode-question--put :problem problem)
              (opencode-question--render t))
     (next (opencode-question--goto next))
     ((opencode-question--review-p) (opencode-question--goto 'submit))
     (t (opencode-question-submit)))))

(defun opencode-question--act (row advance)
  "Choose ROW of the panel; ADVANCE goes on once a single choice is made.
In a question of several answers, an option toggles.  On the field's
row, what is typed is chosen; on the review's, a question is shown
again, or the last row submits."
  (let ((index (opencode-question--current)))
    (if (eq index 'submit)
        (let ((active (opencode-question--active)))
          (if (length> active row)
              (opencode-question--goto (nth row active))
            (opencode-question-submit)))
      (let* ((question (nth index (opencode-question--questions)))
             (kind (plist-get question :kind))
             (options (plist-get question :options))
             (state (opencode-question--state index)))
        (cond
         ((eq kind 'external)
          (browse-url (format "%s" (plist-get question :url)))
          (if advance (opencode-question--advance) (opencode-question--render t)))
         ((length> options row)
          (let ((marked (car state)))
            (opencode-question--put :problem nil)
            (if (eq kind 'multiple)
                (progn (aset marked row (not (aref marked row)))
                       (aset (opencode-question--states) index (cons marked (cdr state)))
                       (opencode-question--render t))
              (fillarray marked nil)
              (aset marked row t)
              (aset (opencode-question--states) index (cons marked nil))
              (if advance (opencode-question--advance) (opencode-question--render t)))))
         ((eql row (opencode-question--get :field-row))
          (opencode-question--commit-field t)
          (let ((state (opencode-question--state index)))
            (cond
             ((not (cdr state))
              (message "Type an answer first")
              (opencode-question--render t))
             ((opencode-question-problem question state)
              (opencode-question--put :problem (opencode-question-problem question state))
              (opencode-question--render t))
             ((and advance (memq kind '(single text))) (opencode-question--advance))
             (t (opencode-question--render t))))))))))

(defun opencode-question-choose ()
  "Choose the row of the cursor.
In a single-choice question, or on the row of a typed answer, go on to
the next question, or to the review; in a question of several answers,
toggle the option.  On the review, show the question of the row, or
submit the answers."
  (interactive)
  (opencode-question--in-panel
    (opencode-question--act (opencode-question--get :cursor) t)))

(defun opencode-question-toggle ()
  "Choose the row of the cursor without going on; toggle it in a question of several answers."
  (interactive)
  (opencode-question--in-panel
    (opencode-question--act (opencode-question--get :cursor) nil)))

(defun opencode-question-pick ()
  "Choose the row whose number was typed, as \\[opencode-question-choose] there.
The field's row is only gone to, to type in."
  (interactive)
  (opencode-question--in-panel
    (let ((row (- (event-basic-type last-command-event) ?1)))
      (if (not (< -1 row (or (opencode-question--get :rows) 0)))
          (message "No row %d" (1+ row))
        (opencode-question--move-cursor row)
        (unless (eql row (opencode-question--get :field-row))
          (opencode-question--act row t))))))

(defun opencode-question-click (event)
  "Choose the row clicked at, EVENT the click."
  (interactive "e")
  (mouse-set-point event)
  (opencode-question--in-panel
    (when-let* ((row (get-text-property (point) 'opencode-question-row)))
      (opencode-question--move-cursor row)
      (opencode-question--act row t))))

(defun opencode-question-next-row (&optional count)
  "Move the cursor COUNT rows down, from the last row to the first."
  (interactive "p")
  (opencode-question--in-panel
    (let ((rows (max 1 (or (opencode-question--get :rows) 1))))
      (opencode-question--move-cursor (mod (+ (or (opencode-question--get :cursor) 0) (or count 1)) rows)))))

(defun opencode-question-previous-row (&optional count)
  "Move the cursor COUNT rows up, from the first row to the last."
  (interactive "p")
  (opencode-question-next-row (- (or count 1))))

(defun opencode-question--tabs ()
  "Return what the panel's tabs show: the indexes of the questions asked, then `submit'."
  (append (opencode-question--active) (and (opencode-question--review-p) '(submit))))

(defun opencode-question-next-question (&optional count)
  "Show the question COUNT tabs further, the review after the last, the first after it.
What is chosen and typed is kept."
  (interactive "p")
  (opencode-question--in-panel
    (opencode-question--commit-field)
    (let* ((tabs (opencode-question--tabs))
           (position (or (cl-position (opencode-question--current) tabs) 0)))
      (opencode-question--goto (nth (mod (+ position (or count 1)) (length tabs)) tabs)))))

(defun opencode-question-previous-question (&optional count)
  "Show the question COUNT tabs back, the review before the first."
  (interactive "p")
  (opencode-question-next-question (- (or count 1))))

(defun opencode-question-edit-field ()
  "Run the command the key typed runs elsewhere, in the panel's field alone.
Point comes back to the field first, at its end, when scrolling or a
click took it away.  The command sees nothing but the field: moving
stops at its ends, and deleting takes no more than it holds."
  (interactive)
  (when-let* ((command this-original-command)
              (field opencode-question--field))
    (unless (<= (car field) (point) (cdr field))
      (goto-char (cdr field)))
    (when (and mark-active (not (<= (car field) (mark) (cdr field))))
      (deactivate-mark))
    (setq this-command command)
    (with-restriction (car field) (cdr field)
      (let ((inhibit-read-only t))
        (condition-case nil
            (call-interactively command)
          ((beginning-of-buffer end-of-buffer) nil))))))

(defun opencode-question-submit ()
  "Send the answers of the question panel.
An answer the form refuses, a required one missing, shows its question
again, saying what is wrong."
  (interactive)
  (opencode-question--in-panel
    (opencode-question--commit-field)
    (let* ((questions (opencode-question--questions))
           (states (opencode-question--states))
           (wrong (seq-find (lambda (index)
                              (opencode-question-problem (nth index questions) (aref states index) t))
                            (opencode-question--active))))
      (if wrong
          (let ((problem (opencode-question-problem (nth wrong questions) (aref states wrong) t)))
            (opencode-question--goto wrong problem)
            (message "%s" problem))
        (let ((submit (opencode-question--get :submit)))
          (opencode-question--close)
          (funcall submit))))))

(defun opencode-question-later ()
  "Put the question panel away, its answers kept for when it shows again."
  (interactive)
  (opencode-question--in-panel
    (opencode-question--commit-field)
    (let ((closed (opencode-question--get :closed)))
      (opencode-question--close)
      (when closed (funcall closed)))))

(defun opencode-question-dismiss ()
  "Dismiss the form of the question panel: its agent is told so, and goes on."
  (interactive)
  (opencode-question--in-panel
    (let ((dismiss (opencode-question--get :dismiss)))
      (opencode-question--close)
      (funcall dismiss))))

;;;;; Showing

(defun opencode-question--keep-field ()
  "Give the text of the panel's field the field's properties again.
Text yanked comes without them, and must not take the text typed
after it out of the field; text put back by undo comes as it was.
Its placeholder shows while it is empty."
  (when-let* ((field opencode-question--field)
              ((marker-buffer (car field)))
              ((not opencode-question--rendering)))
    (let ((inhibit-read-only t))
      ;; A command editing the field sees it alone; its row is told before it.
      (without-restriction
        (with-silent-modifications
          (remove-list-of-text-properties (car field) (cdr field) '(rear-nonsticky front-sticky))
          (add-text-properties (car field) (cdr field)
                               (opencode-question--field-properties
                                (get-text-property (1- (car field)) 'opencode-question-row))))))
    (opencode-question--show-placeholder)))

(defun opencode-question--follow-point ()
  "Put the panel's cursor on the row a command moved point to.
On the field's row it stays, wherever scrolling, a search or a click
in the text takes point: what is typed next is still the answer's.
The keys and clicks choosing another row move it themselves."
  (when opencode-question--panel
    (opencode-question--keep-field)
    (when-let* (((not (eql (opencode-question--get :cursor) (opencode-question--get :field-row))))
                ((not (eq this-command 'opencode-question-click)))
                (row (get-text-property (point) 'opencode-question-row))
                ((not (eql row (opencode-question--get :cursor)))))
      (opencode-question--set-cursor row))))

(defun opencode-question--field-changed (beg end _length)
  "Keep the text changed between BEG and END, in the field, the field's own."
  (when-let* ((field opencode-question--field)
              ((<= (car field) beg end (cdr field))))
    (opencode-question--keep-field)))

(defun opencode-question--killed ()
  "Keep the answers of the panel whose buffer is killed, as \\[opencode-question-later] does."
  (when opencode-question--panel
    (opencode-question--commit-field)
    (let ((closed (opencode-question--get :closed)))
      (setq opencode-question--panel nil)
      (when closed (funcall closed)))))

(define-derived-mode opencode-question-mode special-mode "OpenCode question"
  "Answer the questions of an OpenCode form.
A number chooses its row, as RET does the row of the cursor; the arrows
move.  TAB and S-TAB go from question to question.  On the row of an
answer of one's own, the keys type it, until one of these leaves it.

\\{opencode-question-mode-map}"
  (setq-local word-wrap t
              truncate-lines nil
              header-line-format '(:eval (opencode-question--tab-line))
              mode-line-format '(:eval (opencode-question--hints))
              revert-buffer-function (lambda (&rest _)
                                       (opencode-question--commit-field)
                                       (opencode-question--forget-top)
                                       (opencode-question--render t)))
  (opencode-remap-markdown-headings)
  (add-hook 'post-command-hook #'opencode-question--follow-point nil t)
  (add-hook 'after-change-functions #'opencode-question--field-changed nil t)
  (add-hook 'kill-buffer-hook #'opencode-question--killed nil t))

(defun opencode-question--close ()
  "Take the question panel away, selecting the window selected before it showed."
  (let ((origin (opencode-question--get :origin))
        (buffer (get-buffer opencode-question-buffer-name)))
    (setq opencode-question--panel nil)
    (when (buffer-live-p buffer)
      (dolist (window (get-buffer-window-list buffer nil t))
        (quit-restore-window window 'bury))
      (kill-buffer buffer))
    (when (window-live-p origin)
      (select-window origin))))

(defun opencode-question-shown-p (state)
  "Return non-nil when the question panel shows the form whose state is STATE."
  (and opencode-question--panel (eq (opencode-question--get :state) state)))

(defun opencode-question-close ()
  "Take the question panel away, its form settled elsewhere; nothing is called back.
Return non-nil when it showed one."
  (when opencode-question--panel
    (opencode-question--close)
    t))

(cl-defun opencode-question-show (&key questions state heading submit dismiss closed body-shown)
  "Show QUESTIONS in the question panel, and select it.
STATE is a plist kept by the caller, whose :answers, a vector, holds
the state of each question (see `opencode-question-initial-state'),
and :index the one to show, or `submit' for the review; the panel
keeps both up to date, so that once put away, the form shows again
where it was.  HEADING is a line naming who asks, or nil.  SUBMIT is
called with no argument once the answers are in STATE, DISMISS once
the user dismissed the form, CLOSED once the panel was put away with
the form unanswered, a form shown before put away so too.

A question's body shows before it, Markdown read as session buffers
read the agent's text: its links are made for the service and in the
directory of the buffer current here, the one asking.  BODY-SHOWN, a
function of a question, or nil, returns non-nil when the user sees
that question's body elsewhere, as in a transcript a window shows: the
panel leaves it out then.  It is asked whenever the panel writes the
question, so that what the user sees decides each time."
  (let* ((buffer (get-buffer opencode-question-buffer-name))
         (window (and buffer (get-buffer-window buffer)))
         (same (opencode-question-shown-p state))
         (origin (if (and window (eq window (selected-window)))
                     (opencode-question--get :origin)
                   (selected-window)))
         (directory default-directory)
         (service (opencode-current-service)))
    (when (and opencode-question--panel (buffer-live-p buffer))
      (with-current-buffer buffer (opencode-question--commit-field)))
    (unless same
      (when-let* ((opencode-question--panel)
                  (closed (opencode-question--get :closed)))
        (setq opencode-question--panel nil)
        (funcall closed)))
    (setq opencode-question--panel
          (list :questions questions :state state :heading heading :submit submit :dismiss dismiss
                :closed closed :body-shown body-shown :service service :origin origin))
    (let ((buffer (get-buffer-create opencode-question-buffer-name)))
      (with-current-buffer buffer
        (unless (derived-mode-p 'opencode-question-mode)
          (opencode-question-mode))
        (setq default-directory directory)
        (unless same
          (opencode-question--forget-top))
        (opencode-question--put :cursor (opencode-question--initial-row (opencode-question--current))))
      ;; Written once shown, so that its tables are laid out for its window.
      (when-let* ((window (display-buffer buffer opencode-question-display-action)))
        (select-window window))
      (opencode-question--render))))

(provide 'opencode-question)
;;; opencode-question.el ends here
