;;; opencode-links.el --- Links in session transcripts  -*- lexical-binding: t; -*-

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

;; Four kinds of references in the transcript, the agent's output and the
;; prompts sent alike, become buttons, each
;; once its closing delimiter arrives: backticked file references with an
;; optional line (`file.el:12'), once a shell found that a file has the
;; name (see `opencode-find-file-reference'), bracketed Org links of any type
;; (`[[id:UUID][heading]]', opened by Org's own dispatcher, custom link
;; types included), Markdown links (`[label](url)', local paths open
;; in Emacs), and URLs written out (http, https, ftp and file), which
;; end where a URL cannot continue, or where the text ends, without the
;; punctuation closing a sentence or a bracket they do not open.  Org
;; link brackets are hidden so only the description shows, as in Org.
;; File references, Org labels and URLs get the link face over whatever
;; Markdown gave them.  A renderer showing an Org link's description
;; alone, as a table renderer may so that its columns fit what shows,
;; makes it a button with `opencode-make-org-link-button', which keeps
;; the faces the renderer gave it.
;;
;; \\[opencode-open-link-at-point] follows the link at point, else offers
;; the links of the exchange around point, the way `org-open-at-point'
;; falls back to the links of the entry.

;;; Code:

(require 'button)
(require 'opencode-common)
(require 'opencode-render)
(require 'url-parse)
(require 'url-util)

(declare-function org-link-open-from-string "ol" (s &optional arg))
(declare-function org-link-types "ol" ())
(defvar org-link-bracket-re)

(defvar opencode-open-link-functions nil
  "Functions tried first by `opencode-open-link-at-point', without arguments.
The first returning non-nil has handled the link at point.")

(defconst opencode--file-reference-regexp
  (rx "`"
      ;; Backslashes only after a drive letter: elsewhere they quote.
      (group (or (seq (any "a-zA-Z") ":" (any "/\\")
                      (* (any alnum "@%_./~+\\-")))
                 (seq (any alnum "._~/")
                      (* (any alnum "@%_./~+-")))))
      (optional ":"
                (group (+ digit))
                (optional (any "-" "–") (+ digit)))
      "`")
  "Backticked file reference with an optional line number or range.")

(defconst opencode--markdown-link-regexp
  "\\[\\([^]\n]+\\)\\](\\([^) \t\n]+\\)\\(?:[^)\n]*\\))"
  "Inline Markdown link; the URL group stops before any title.")

;;;; Which names are files

;; A name in backticks is a link when a file has it, and most are not
;; names of files.  Asking the file system about each held Emacs for
;; seconds on a slow network share, so a shell asks instead, one for all
;; buffers and services, and the link is made when its answer arrives.
;; The names asked last, those of the newest text, are answered first.

(defconst opencode--file-shell-script
  "while IFS= read -r f; do if [ -f \"$f\" ]; then echo y; else echo n; fi; done"
  "Shell script telling, for each name it reads, whether a regular file has it.")

(defconst opencode--file-answer-ttl 5
  "Seconds an answer about a file is reused.
Short, as an agent names a file, then writes it and names it again.")

(defconst opencode--file-batch 64
  "Names sent to the shell at once, at most.
Its answers come together, and making their links holds Emacs.")

(defconst opencode--file-timeout 2
  "Seconds the shell may take about one name.
Its directory then counts as not answering, and the other names go on.")

(defconst opencode--file-retry 30
  "Seconds before asking again about a directory that did not answer.")

(defvar opencode--file-answers (make-hash-table :test #'equal)
  "Answers of the shell, each NAME with (TIME . REGULAR).")

(defvar opencode--file-waiting (make-hash-table :test #'equal)
  "Names without an answer yet, each with the functions to call then.")

(defvar opencode--files-queued nil
  "Names to send to the shell, the next one first.")

(defvar opencode--files-asked nil
  "Names sent to the shell, in the order it answers.")

(defvar opencode--file-shell-program "sh"
  "Shell to ask whether names are files, or nil to have Emacs look them up.")

(defvar opencode--file-shell nil
  "Process answering whether names are files, or nil.")

(defvar opencode--file-timer nil
  "Timer running when the shell takes too long, or nil.")

(defun opencode-find-file-reference (file function)
  "Call FUNCTION with the absolute name of regular file FILE, or with nil.
See `opencode-file-candidates' for the names tried.  Emacs does not wait
for the file system: FUNCTION is called at once if the answer is known,
else when it arrives, whatever the current buffer is then.  Without a
shell to ask, this waits as `opencode-resolve-file-reference' does."
  (if (and opencode--file-shell-program
           (or (process-live-p opencode--file-shell)
               (executable-find opencode--file-shell-program)))
      (opencode--find-first-file
       (seq-remove #'file-remote-p (opencode-file-candidates file)) function)
    (funcall function (opencode-resolve-file-reference file))))

(defun opencode--file-answer (name)
  "Return the recent answer about NAME, yes or no, or nil without one."
  (when-let* ((answer (gethash name opencode--file-answers))
              ((< (abs (- (float-time) (car answer))) opencode--file-answer-ttl)))
    (if (cdr answer) 'yes 'no)))

(defun opencode--find-first-file (names function)
  "Call FUNCTION with the first of NAMES a regular file has, or with nil."
  (while (and names (eq (opencode--file-answer (car names)) 'no))
    (pop names))
  (if (or (null names) (opencode--file-answer (car names)))
      (funcall function (car names))
    (let* ((name (car names))
           (waiting (gethash name opencode--file-waiting)))
      (puthash name
               (cons (lambda (regular)
                       (if regular
                           (funcall function name)
                         (opencode--find-first-file (cdr names) function)))
                     waiting)
               opencode--file-waiting)
      (unless waiting
        (push name opencode--files-queued)
        (opencode--ask-files)))))

(defun opencode--encode-file-name (name)
  "Return NAME in the bytes the shell reads it in."
  (encode-coding-string name (or (unless (memq system-type '(windows-nt ms-dos))
                                   (or file-name-coding-system default-file-name-coding-system))
                                 'utf-8)))

(defun opencode--ask-files ()
  "Send the shell its next names, unless it has some to answer."
  (when (and opencode--files-queued (null opencode--files-asked))
    (setq opencode--files-asked (take opencode--file-batch opencode--files-queued)
          opencode--files-queued (nthcdr opencode--file-batch opencode--files-queued))
    (condition-case nil
        (progn
          (unless (process-live-p opencode--file-shell)
            (setq opencode--file-shell
                  (let ((default-directory temporary-file-directory))
                    (make-process :name "opencode-files" :buffer nil :noquery t
                                  :command (list opencode--file-shell-program "-c"
                                                  opencode--file-shell-script)
                                  :connection-type 'pipe :coding 'binary
                                  :filter #'opencode--files-answered
                                  :sentinel #'opencode--file-shell-ended))))
          (process-send-string
           opencode--file-shell
           (mapconcat (lambda (name) (concat (opencode--encode-file-name name) "\n"))
                      opencode--files-asked))
          (opencode--watch-file-shell))
      (error (opencode--put-off-files #'always)))))

(defun opencode--watch-file-shell ()
  "Notice when the shell does not answer the next name in time."
  (when opencode--file-timer
    (cancel-timer opencode--file-timer))
  (setq opencode--file-timer
        (when opencode--files-asked
          (run-at-time opencode--file-timeout nil #'opencode--file-shell-late))))

(defun opencode--files-answered (process output)
  "Take the answers in OUTPUT of the shell PROCESS."
  (when (eq process opencode--file-shell)
    (seq-doseq (char output)
      (when (memq char '(?y ?n))
        (when-let* ((name (pop opencode--files-asked)))
          (let ((functions (gethash name opencode--file-waiting))
                (regular (eq char ?y)))
            (remhash name opencode--file-waiting)
            ;; Bounded: a long-lived Emacs sees many names.
            (when (> (hash-table-count opencode--file-answers) 4096)
              (clrhash opencode--file-answers))
            (puthash name (cons (float-time) regular) opencode--file-answers)
            (dolist (function functions)
              (with-demoted-errors "OpenCode: cannot link a file: %S"
                (funcall function regular)))))))
    (opencode--watch-file-shell)
    (opencode--ask-files)))

(defun opencode--put-off-files (predicate)
  "Ask later about the names without an answer that satisfy PREDICATE.
The shell, which may be stuck, is replaced, and answers the others."
  (let ((names (append opencode--files-asked opencode--files-queued))
        (shell opencode--file-shell))
    (setq opencode--file-shell nil
          opencode--files-asked nil
          opencode--files-queued (seq-remove predicate names))
    (when (process-live-p shell)
      (delete-process shell))
    (opencode--watch-file-shell)
    (when-let* ((late (seq-filter predicate names)))
      (run-at-time opencode--file-retry nil
                   (lambda ()
                     (setq opencode--files-queued (append opencode--files-queued late))
                     (opencode--ask-files))))
    (opencode--ask-files)))

(defun opencode--file-shell-late ()
  "Go on without the directory about which the shell does not answer."
  ;; The answer may be there already, had Emacs been busy itself.
  (unless (and (process-live-p opencode--file-shell)
               (accept-process-output opencode--file-shell 0 nil t))
    (when-let* ((name (car opencode--files-asked))
                (directory (file-name-directory name)))
      (opencode--put-off-files (lambda (name) (string-prefix-p directory name))))))

(defun opencode--file-shell-ended (process _event)
  "Ask later what the shell PROCESS did not answer before it ended."
  (when (and (eq process opencode--file-shell) (not (process-live-p process)))
    (opencode--put-off-files #'always)))

;;;; File references

(defun opencode-visit-file-location (location)
  "Open LOCATION, a cons (FILE . LINE), in another window."
  (find-file-other-window (car location))
  (goto-char (point-min))
  (forward-line (1- (or (cdr location) 1)))
  (recenter))

(defun opencode--buttonize-file-references (start end)
  "Turn backticked file references between START and END into buttons.
Each becomes one when a file is known to have its name, maybe later."
  (save-excursion
    (goto-char start)
    (while (re-search-forward opencode--file-reference-regexp end t)
      (let ((beg (match-beginning 0))
            (finish (match-end 0))
            (file (match-string-no-properties 1))
            (line (match-string-no-properties 2)))
        ;; Text streamed on a line has its references seen again.
        (unless (or (button-at beg)
                    (get-text-property beg 'opencode-file-asked))
          (with-silent-modifications
            (put-text-property beg finish 'opencode-file-asked t))
          (let ((from (copy-marker beg))
                (to (copy-marker finish)))
            (opencode-find-file-reference
             file
             (lambda (path)
               (opencode--link-file-reference from to path file line)))))))))

(defun opencode--link-file-reference (from to path file line)
  "Make the text between markers FROM and TO a button opening PATH.
The text names FILE, at LINE, a string or nil.  Do nothing if PATH is
nil, or if the text was replaced or became part of another link."
  (when-let* ((buffer (marker-buffer from)))
    (with-current-buffer buffer
      (with-silent-modifications
        (let ((beg (marker-position from))
              (finish (marker-position to)))
          (when (and (< beg finish)
                     (not (text-property-not-all beg finish 'opencode-file-asked t)))
            (remove-text-properties beg finish '(opencode-file-asked nil))
            (when (and path (not (text-property-not-all beg finish 'opencode-button nil)))
              (opencode-make-button
               beg finish
               'action #'opencode-visit-file-location
               'button-data (cons path (if line (string-to-number line) 1))
               'follow-link t
               'help-echo (format "Open %s%s in another window" file (if line (concat ":" line) ""))
               'mouse-face 'highlight
               'opencode-guessed-link t)
              (opencode-mark-fontify beg finish 'link t)))))))
  (set-marker from nil)
  (set-marker to nil))

(defun opencode--follow-org-link (button)
  "Open BUTTON's Org link with Org's link dispatcher."
  (require 'ol)
  (org-link-open-from-string (button-get button 'org-link)))

;; No face of its own: the text's shows, the link face the transcript's
;; Org links are marked with, or the faces a renderer gave them.
(define-button-type 'opencode-org-link 'face nil)

(defun opencode-make-org-link-button (start end link)
  "Make START..END a button opening LINK, a bracketed Org link.
The button opens LINK with Org's link dispatcher, whatever its type,
as the Org links of the transcript do.  It has no face of its own, so
the text between START and END keeps the faces it has, such as those
of a table cell.  For example, a table renderer showing
\"[[id:X][Task]]\" as \"Task\" makes \"Task\" a button with this."
  (require 'ol)
  (opencode-make-button
   start end
   'type 'opencode-org-link
   'action #'opencode--follow-org-link
   'org-link link
   'org-link-target (save-match-data
                      (if (string-match org-link-bracket-re link)
                          (match-string 1 link)
                        link))
   'follow-link t
   'help-echo (format "Open %s" link)
   'mouse-face 'highlight))

(defun opencode--buttonize-org-links (start end)
  "Turn bracketed Org links between START and END into buttons."
  (require 'ol)
  (save-excursion
    (goto-char start)
    (while (re-search-forward org-link-bracket-re end t)
      (let* ((beg (match-beginning 0))
             (finish (match-end 0))
             (link-beg (match-beginning 1))
             (link-end (match-end 1))
             (label-beg (or (match-beginning 2) link-beg))
             (label-end (or (match-end 2) link-end))
             (link (match-string-no-properties 0)))
        (opencode--unlink-guesses beg finish)
        (unless (get-text-property label-beg 'opencode-button)
          (opencode-make-org-link-button label-beg label-end link)
          (opencode-mark-fontify label-beg label-end 'link t)
          (opencode-mark-fontify beg label-beg 'hidden)
          (opencode-mark-fontify label-end finish 'hidden))))))

(defconst opencode--browser-schemes '("http" "https" "ftp" "mailto" "news")
  "URL schemes a browser opens, which `opencode--follow-url' leaves to `browse-url'.
Org knows them too, but the user's Org may open them otherwise: an
https link to a ticket could open in a ticket client.")

(defun opencode--follow-url (button)
  "Open BUTTON's local file in Emacs, its Org link with Org, or its URL in a browser.
A URL whose scheme is an Org link type other than a browser's, such as
agent-session: or id:, opens as the same Org link would: no browser
claims those schemes, and macOS `open' would fail out of sight."
  (let* ((url (button-get button 'url))
         (parsed (url-generic-parse-url url))
         (scheme (url-type parsed)))
    (cond
     ((or (null scheme)
          (and (equal scheme "file")
               (member (url-host parsed) '(nil "" "localhost"))))
      (let* ((file (url-unhex-string (url-filename parsed)))
             (path (opencode-resolve-file-reference file))
             (fragment (url-target parsed))
             (line (if (and fragment (string-match "\\`L\\([1-9][0-9]*\\)\\'" fragment))
                       (string-to-number (match-string 1 fragment))
                     1)))
        (unless path
          (user-error "File not found: %s" file))
        (opencode-visit-file-location (cons path line))))
     ((and (not (member scheme opencode--browser-schemes))
           (progn (require 'ol) (member scheme (org-link-types))))
      (org-link-open-from-string (format "[[%s]]" url)))
     (t (browse-url url)))))

(defun opencode--buttonize-markdown-links (start end)
  "Turn `[label](url)' Markdown links between START and END into buttons."
  (save-excursion
    (goto-char start)
    (while (re-search-forward opencode--markdown-link-regexp end t)
      (let ((label-beg (match-beginning 1))
            (url (match-string-no-properties 2)))
        (opencode--unlink-guesses (match-beginning 0) (match-end 0))
        (unless (get-text-property label-beg 'opencode-button)
          (opencode-make-button
           label-beg (match-end 1)
           'action #'opencode--follow-url
           'url url
           'follow-link t
           'help-echo (format "Open %s" url)
           'mouse-face 'highlight))))))

;;;; Bare URLs

(defconst opencode--bare-url-regexp
  (rx (or "https" "http" "ftp" "file") "://"
      (group (* (not (any (?\0 . ?\s) ?\177 blank ?< ?> ?\" ?`)))))
  "A URL written out in text, up to whatever cannot be part of one.
Its first group is what follows the scheme.  Trailing punctuation is
left to `opencode--bare-url-end'.")

(defconst opencode--guessed-link-properties
  '(button category action url button-data follow-link help-echo mouse-face
           opencode-button opencode-guessed-link)
  "Text properties of the button of a bare URL or of a file reference.")

(defun opencode--bare-url-end (beg end)
  "Return where the URL from BEG ends, its match ending at END.
Punctuation closing the sentence or quote it is in is not part of it,
nor a closing bracket it does not open, as in GitHub's Markdown."
  (let ((stop end)
        (done nil))
    (while (and (> stop beg) (not done))
      (let* ((char (char-before stop))
             (opening (cdr (assq char '((?\) . ?\() (?\] . ?\[) (?} . ?{))))))
        (if (or (memq char '(?. ?, ?: ?\; ?! ?? ?' ?* ?_ ?~))
                (and opening
                     (let ((url (buffer-substring-no-properties beg stop)))
                       (< (cl-count opening url) (cl-count char url))))
                (and (> char 127)
                     (memq (get-char-code-property char 'general-category)
                           '(Po Pe Pf Pi Ps))))
            (setq stop (1- stop))
          (setq done t))))
    stop))

(defun opencode--bare-url-skip-p (beg end)
  "Return non-nil when the URL from BEG to END must not be a button of its own.
That is when it continues a word, is or is in a link already, is the
hidden target of an Org link or the destination of a Markdown one, or is
in text marked `opencode-no-links'."
  (or (and (> beg (point-min))
           (string-match-p "[[:alnum:]]" (string (char-before beg))))
      (text-property-not-all beg end 'opencode-button nil)
      (text-property-not-all beg end 'opencode-no-links nil)
      (memq 'hidden (opencode-fontify-kinds beg))
      (save-excursion
        (goto-char beg)
        (looking-back "\\](<?" (max (point-min) (- beg 3))))))

(defun opencode--buttonize-bare-urls (start end)
  "Turn the URLs written out between START and END into buttons.
A URL ending at END may still grow, unless the output is complete
\(see `opencode-buttonize-complete'), and is left for the next pass."
  (save-excursion
    (goto-char start)
    (while (re-search-forward opencode--bare-url-regexp end t)
      (let* ((beg (match-beginning 0))
             (path-beg (match-beginning 1))
             (run-end (match-end 0))
             (finish (opencode--bare-url-end path-beg run-end)))
        (when (and (or (< run-end end) opencode-buttonize-complete)
                   (> finish path-beg)
                   (not (opencode--bare-url-skip-p beg finish)))
          (let ((url (buffer-substring-no-properties beg finish)))
            (opencode-make-button
             beg finish
             'action #'opencode--follow-url
             'url url
             'follow-link t
             'help-echo (format "Open %s" url)
             'mouse-face 'highlight
             'opencode-guessed-link t)
            (opencode-mark-fontify beg finish 'link t)))))))

(defun opencode--unlink-guesses (start end)
  "Undo the buttons of bare URLs and file references overlapping START..END.
A link whose delimiters arrived later, such as an Org link with a
description, may hold a URL or a file name that was made a button on
its own.  What the link says wins."
  (let ((pos start))
    (while (and (< pos end) (setq pos (text-property-any pos end 'opencode-guessed-link t)))
      (let* ((button (button-at pos))
             (beg (button-start button))
             (finish (button-end button)))
        (with-silent-modifications
          (remove-list-of-text-properties beg finish opencode--guessed-link-properties)
          (let ((run beg))
            (while (< run finish)
              (let ((next (next-single-property-change run 'opencode-fontify nil finish))
                    (kinds (remq 'link (opencode-fontify-kinds run))))
                (put-text-property run next 'opencode-fontify (if (cdr kinds) kinds (car kinds)))
                (setq run next)))
            (setq run beg)
            (while (< run finish)
              (let ((next (next-single-property-change run 'face nil finish))
                    (face (get-text-property run 'face)))
                (cond ((eq face 'link) (put-text-property run next 'face nil))
                      ((and (consp face) (memq 'link face))
                       (put-text-property run next 'face (remq 'link face))))
                (setq run next)))))
        (setq pos finish)))))

(add-hook 'opencode-buttonize-functions #'opencode--buttonize-file-references)
(add-hook 'opencode-buttonize-functions #'opencode--buttonize-org-links)
(add-hook 'opencode-buttonize-functions #'opencode--buttonize-markdown-links)
;; Last, so that a URL in a link of another kind is left to it.
(add-hook 'opencode-buttonize-functions #'opencode--buttonize-bare-urls 90)

;;;; Prompts rendered without their links

(defun opencode-link-sent-prompts ()
  "Make the links of the prompts sent in this session buffer that lack them.
A prompt gets its links when it becomes sent text; earlier versions of
this package made none, and the prompts a buffer showed then keep none
until it is rendered again.  The input is left as it is."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (let ((end (marker-position (process-mark process)))
          (pos (point-min)))
      (with-silent-modifications
        (while (< pos end)
          (let ((next (next-single-property-change pos 'opencode-prompt nil end)))
            (when (get-text-property pos 'opencode-prompt)
              (opencode-buttonize pos next t))
            (setq pos next)))))))

;;;; Opening links

(defun opencode--prompt-positions ()
  "Return the sorted positions of the Comint prompts."
  (save-excursion
    (goto-char (point-min))
    (let (prompts)
      (catch 'done
        (while t
          (comint-next-prompt 1)
          (when (or (>= (point) (point-max)) (member (point) prompts))
            (throw 'done nil))
          (push (point) prompts)))
      (nreverse prompts))))

(defun opencode--section-bounds ()
  "Return (BEG . END) of the exchange around point, delimited by prompts."
  (let ((beg (point-min))
        (end (point-max))
        (pt (point)))
    (dolist (stop (opencode--prompt-positions))
      (cond ((<= stop pt) (setq beg (max beg stop)))
            ((< stop end) (setq end stop))))
    (cons beg end)))

(defun opencode--button-target (button)
  "Return a key identifying BUTTON's destination, for merging duplicates."
  (cond
   ((button-get button 'org-link-target) (cons 'org-link (button-get button 'org-link-target)))
   ((button-get button 'url) (cons 'url (button-get button 'url)))
   ((button-get button 'button-data) (cons 'file (button-get button 'button-data)))
   (t (cons 'text (string-trim (buffer-substring-no-properties
                                (button-start button) (button-end button)))))))

(defun opencode--section-links ()
  "Return an alist (LABEL . POSITION) of the link buttons of the current exchange.
Buttons sharing a target are merged; distinct targets sharing a label
are numbered so completion keys stay unique."
  (pcase-let ((`(,beg . ,end) (opencode--section-bounds)))
    (let (links (seen (make-hash-table :test #'equal)))
      (save-excursion
        (let ((button (or (button-at beg) (next-button beg))))
          (while (and button (< (button-start button) end))
            (let ((target (opencode--button-target button)))
              (unless (gethash target seen)
                (puthash target t seen)
                (let* ((base (string-trim (buffer-substring-no-properties
                                           (button-start button) (button-end button))))
                       (key base)
                       (count 1))
                  (while (assoc key links)
                    (setq key (format "%s <%d>" base (cl-incf count))))
                  (push (cons key (button-start button)) links))))
            (setq button (next-button (button-end button))))))
      (nreverse links))))

(defun opencode-open-link-at-point ()
  "Follow the link at point, else offer the links of the exchange around point."
  (interactive)
  (cond
   ((run-hook-with-args-until-success 'opencode-open-link-functions))
   ((button-at (point)) (push-button))
   ((thing-at-point 'url t) (browse-url (thing-at-point 'url t)))
   (t (let ((links (opencode--section-links)))
        (pcase links
          ('nil (user-error "No links in this exchange"))
          (`(,only) (push-button (cdr only)))
          (_ (let ((choice (completing-read (format-prompt "Open link" (caar links))
                                            links nil t nil nil (caar links))))
               (when-let* ((position (cdr (assoc choice links))))
                 (push-button position)))))))))

(provide 'opencode-links)
;;; opencode-links.el ends here
