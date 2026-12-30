;;; opencode-links-test.el --- Tests of links in session transcripts  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; URLs written out in the agent's text are buttons, as Markdown links
;; are: RET and mouse-1 follow them in the transcript, while RET in the
;; input still sends it.

;;; Code:

(require 'opencode-test-helpers)

(defun opencode-test-links (&optional start end)
  "Return the link buttons from START to END as a list of (TEXT . URL)."
  (let ((end (or end (point-max)))
        (button (or (button-at (or start (point-min))) (next-button (or start (point-min)))))
        links)
    (while (and button (< (button-start button) end))
      (push (cons (buffer-substring-no-properties (button-start button) (button-end button))
                  (button-get button 'url))
            links)
      (setq button (next-button (button-end button))))
    (nreverse links)))

(defun opencode-test-stream (session message &rest deltas)
  "Stream DELTAS as text of assistant MESSAGE in SESSION, without ending it."
  (let ((base `((sessionID . ,session) (assistantMessageID . ,message) (ordinal . 0))))
    (opencode-test-dispatch
     `(((type . "session.step.started") (data (sessionID . ,session) (assistantMessageID . ,message)))
       ((type . "session.text.started") (data ,@base))
       ,@(mapcar (lambda (delta) `((type . "session.text.delta") (data ,@base (delta . ,delta))))
                 deltas)))))

(defun opencode-test-end-stream (session message text)
  "End the text of assistant MESSAGE in SESSION, whose full TEXT it was."
  (opencode-test-dispatch
   `(((type . "session.text.ended")
      (data (sessionID . ,session) (assistantMessageID . ,message) (ordinal . 0) (text . ,text))))))

(defmacro opencode-test-with-answer (bindings &rest body)
  "Run BODY in a session buffer during a turn.
BINDINGS is a list (SESSION) of the variable bound to the session's ID."
  (declare (indent 1) (debug t))
  `(opencode-test-with-server
     (let* ((,(car bindings) (opencode-test-scenario "text")))
       (with-current-buffer (opencode-test-open-empty ,(car bindings))
         (opencode-test-turn ,(car bindings) "started")
         ,@body))))

(ert-deftest opencode-test-bare-url-is-a-link ()
  "A URL in the agent's text is a button that RET and mouse-1 follow."
  (opencode-test-with-answer (session)
    (opencode-test-answer session "msg_link" "See https://example.com/docs for more.")
    (let ((position (opencode-test-find "https://example.com/docs"))
          browsed)
      (should (equal (opencode-test-links) '(("https://example.com/docs" . "https://example.com/docs"))))
      (goto-char (+ position 3))
      (should (eq (key-binding (kbd "RET")) 'push-button))
      (should (mouse-on-link-p (+ position 3)))
      (should (equal (get-text-property position 'help-echo) "Open https://example.com/docs"))
      (should (memq 'link (ensure-list (get-text-property position 'face))))
      (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq browsed url))))
        (push-button (+ position 3))
        (should (equal browsed "https://example.com/docs"))
        (setq browsed nil)
        (opencode-open-link-at-point)
        (should (equal browsed "https://example.com/docs"))))))

(ert-deftest opencode-test-bare-url-boundaries ()
  "Punctuation around a URL stays out of it, brackets it opens stay in it."
  (pcase-dolist (`(,text ,url)
                 '(("Read https://example.com/a." "https://example.com/a")
                   ("Read https://example.com/a, then" "https://example.com/a")
                   ("Is it https://example.com/a? Yes" "https://example.com/a")
                   ("(see https://example.com/a)" "https://example.com/a")
                   ("(see https://en.wikipedia.org/wiki/Lisp_(language))" "https://en.wikipedia.org/wiki/Lisp_(language)")
                   ("[https://example.com/a]" "https://example.com/a")
                   ("'https://example.com/a'" "https://example.com/a")
                   ("\"https://example.com/a\"" "https://example.com/a")
                   ("“https://example.com/a”." "https://example.com/a")
                   ("**https://example.com/a**" "https://example.com/a")
                   ("<https://example.com/a>" "https://example.com/a")
                   ("at https://example.com/a?q=1&r=2#top." "https://example.com/a?q=1&r=2#top")
                   ("at http://[::1]:8080/x;" "http://[::1]:8080/x")
                   ("open file:///tmp/notes.txt" "file:///tmp/notes.txt")))
    (opencode-test-with-answer (session)
      (opencode-test-answer session "msg_bounds" text)
      (should (equal (cons text (opencode-test-links)) (list text (cons url url))))))
  (pcase-dolist (text '("https:// is a scheme" "nohttps://example.com" "http://."))
    (opencode-test-with-answer (session)
      (opencode-test-answer session "msg_none" text)
      (should (equal (cons text (opencode-test-links)) (list text))))))

(ert-deftest opencode-test-bare-url-in-links ()
  "A URL a Markdown or Org link holds is that link, never a link of its own."
  (opencode-test-with-answer (session)
    (opencode-test-answer session "msg_md"
                          "See [the docs](https://example.com/docs \"Docs\"), [https://a.example](https://b.example) and [[https://c.example][the Org page]].")
    (should (equal (opencode-test-links)
                   '(("the docs" . "https://example.com/docs")
                     ("https://a.example" . "https://b.example")
                     ("the Org page")))))
  (opencode-test-with-answer (session)
    (opencode-test-answer session "msg_org" "Bare Org: [[https://d.example]] done.")
    (should (equal (mapcar #'car (opencode-test-links)) '("https://d.example")))
    (should (button-get (button-at (opencode-test-find "https://d.example")) 'org-link))))

(ert-deftest opencode-test-markdown-link-of-org-type ()
  "A Markdown link whose scheme Org knows opens through Org, unless a browser's.
No browser claims a scheme such as agent-session:, while Org opens it as
the bracketed Org link of the same target.  Web links, and schemes Org
does not know, still go to `browse-url'."
  (require 'ol)
  (let ((org-link-parameters (copy-sequence org-link-parameters)))
    (org-link-set-parameters "opencode-test-session" :follow #'ignore)
    (opencode-test-with-answer (session)
      (opencode-test-answer session "msg_md_org"
                            (concat "See [the session](opencode-test-session://core/opencode/ses_X),"
                                    " [the docs](https://example.com/docs) and [the call](zoommtg://zoom.us/join)."))
      (let (opened browsed)
        (cl-letf (((symbol-function 'org-link-open-from-string) (lambda (link &rest _) (push link opened)))
                  ((symbol-function 'browse-url) (lambda (url &rest _) (push url browsed))))
          (dolist (label '("the session" "the docs" "the call"))
            (push-button (1+ (opencode-test-find label)))))
        (should (equal opened '("[[opencode-test-session://core/opencode/ses_X]]")))
        (should (equal (nreverse browsed) '("https://example.com/docs" "zoommtg://zoom.us/join")))))))

(ert-deftest opencode-test-bare-url-in-code ()
  "URLs in code spans and code blocks are links, which keep their code faces."
  (opencode-test-with-answer (session)
    (opencode-test-answer session "msg_code" "Run `curl https://example.com/a` or:\n\n```sh\ncurl https://example.com/b\n```\n\nDone.")
    (font-lock-ensure)
    (should (equal (opencode-test-links)
                   '(("https://example.com/a" . "https://example.com/a")
                     ("https://example.com/b" . "https://example.com/b"))))
    (let ((faces (ensure-list (get-text-property (opencode-test-find "https://example.com/a") 'face))))
      (should (memq 'link faces))
      (should (memq 'markdown-ts-code-span faces)))
    ;; The backticks around the code span stay code markup.
    (should-not (button-at (1- (opencode-test-find "curl https://example.com/a"))))))

(ert-deftest opencode-test-bare-url-streamed ()
  "A URL arriving over several deltas is one link once complete, never a partial one."
  (opencode-test-with-answer (session)
    (opencode-test-stream session "msg_stream" "Look at https://exa" "mple.com/pa")
    (should-not (opencode-test-links))
    (opencode-test-dispatch
     `(((type . "session.text.delta")
        (data (sessionID . ,session) (assistantMessageID . "msg_stream") (ordinal . 0) (delta . "th.")))))
    ;; The final period may yet be part of the URL.
    (should-not (opencode-test-links))
    (opencode-test-dispatch
     `(((type . "session.text.delta")
        (data (sessionID . ,session) (assistantMessageID . "msg_stream") (ordinal . 0) (delta . " Then https://second.example")))))
    (should (equal (opencode-test-links) '(("https://example.com/path" . "https://example.com/path"))))
    ;; The end of the text completes a URL ending it.
    (opencode-test-end-stream session "msg_stream" "Look at https://example.com/path. Then https://second.example")
    (should (equal (opencode-test-links) '(("https://example.com/path" . "https://example.com/path")
                                           ("https://second.example" . "https://second.example"))))))

(ert-deftest opencode-test-bare-url-yields-to-later-link ()
  "A URL made a link before the Org or Markdown link holding it closed gives way to that link."
  (opencode-test-with-answer (session)
    (opencode-test-stream session "msg_late" "See [[https://a.example][the A" " page]] and [https://b.example and" " more](https://c.example) now")
    (should (equal (opencode-test-links) '(("the A page") ("https://b.example and more" . "https://c.example"))))
    (let ((url (opencode-test-find "https://a.example")))
      (should-not (memq 'link (opencode-fontify-kinds url)))
      (should-not (get-text-property url 'opencode-guessed-link)))
    (should (equal (button-get (button-at (opencode-test-find "the A page")) 'org-link-target)
                   "https://a.example"))))

(ert-deftest opencode-test-bare-url-live-matches-replay ()
  "Replaying a message makes the links streaming it made."
  (let* ((text "First https://example.com/one, then `https://example.com/two` and [x](https://example.com/three) https://example.com/end")
         (live (opencode-test-with-answer (session)
                 (opencode-test-stream session "msg_same" (substring text 0 20) (substring text 20 50) (substring text 50))
                 (opencode-test-end-stream session "msg_same" text)
                 (opencode-test-links)))
         (replayed (opencode-test-with-server
                     (with-current-buffer (opencode-test-open-empty (opencode-test-scenario "text"))
                       (opencode-replay-message
                        `((type . "assistant") (id . "msg_same") (content ((type . "text") (text . ,text)))))
                       (opencode-test-links)))))
    (should (= (length live) 4))
    (should (equal live replayed))))

(ert-deftest opencode-test-bare-url-in-verbatim-text ()
  "A URL in an error keeps its keys and link face over the error's own face."
  (opencode-test-with-answer (session)
    (opencode--output-error '((type . "api") (message . "Rate limited; see https://status.example/.")))
    (let ((position (opencode-test-find "https://status.example/")))
      (should (equal (opencode-test-links) '(("https://status.example/" . "https://status.example/"))))
      ;; Fontification drops the buttons Markdown makes in verbatim text.
      (opencode-apply-fontify-properties (point-min) (point-max))
      (should (eq (get-text-property position 'category) 'default-button))
      (goto-char (1+ position))
      (should (eq (key-binding (kbd "RET")) 'push-button))
      (should (memq 'link (ensure-list (get-text-property position 'face))))
      (should (equal (opencode-fontify-kinds position) '(verbatim link)))
      (should (eq (get-text-property position 'font-lock-face) 'error)))))

(ert-deftest opencode-test-bare-url-in-blocks ()
  "URLs are links in a tool's output and in reasoning, not in block summaries."
  (opencode-test-with-answer (session)
    (let ((opencode-show-tool-output t)
          (base `((sessionID . ,session) (assistantMessageID . "msg_tool") (id . "call_url"))))
      (opencode-test-dispatch
       `(((type . "session.tool.input.started") (data ,@base (name . "shell")))
         ((type . "session.tool.called") (data ,@base (input (command . "curl https://api.example/v1"))))
         ((type . "session.tool.success")
          (data ,@base (content ((type . "text") (text . "Moved to https://api.example/v2\n")))))))
      (let ((block (opencode-block "call_url")))
        (should (overlay-get block 'opencode-expanded))
        (should-not (opencode-test-links (overlay-start block) (overlay-end block)))
        (should (member '("https://api.example/v2" . "https://api.example/v2") (opencode-test-links)))
        (should (member '("https://api.example/v1" . "https://api.example/v1")
                        (opencode-test-links (overlay-end block)))))
      (let ((reasoning `((sessionID . ,session) (assistantMessageID . "msg_tool") (ordinal . 0))))
        (opencode-test-dispatch
         `(((type . "session.reasoning.started") (data ,@reasoning))
           ((type . "session.reasoning.delta") (data ,@reasoning (delta . "Check https://think.example first.")))
           ((type . "session.reasoning.ended") (data ,@reasoning (text . "Check https://think.example first.")))))
        (let ((block (opencode-block (opencode-reasoning-key "msg_tool" 0))))
          (opencode-expand-block block)
          (should (equal (opencode-test-links (overlay-end block))
                         '(("https://think.example" . "https://think.example")))))))))

(ert-deftest opencode-test-url-in-input-is-not-a-link ()
  "Links typed in the input stay input: RET sends it, even once fontified as Markdown."
  (opencode-test-with-server
    (with-current-buffer (opencode-test-open (opencode-test-scenario "text"))
      (should-not (memq 'markdown-ts--fontify-bare-uri jit-lock-functions))
      (goto-char (point-max))
      (insert "fetch https://example.com/x, [the docs](https://example.com/y) and <https://example.com/z>")
      (when jit-lock-mode (jit-lock-fontify-now))
      (font-lock-ensure)
      (should-not (opencode-test-links (opencode-pmark)))
      (dolist (text '("example.com/x" "the docs" "example.com/z"))
        (goto-char (opencode-test-find text))
        (should (eq (key-binding (kbd "RET")) 'opencode-send-input))))))

;;;; Org links

(ert-deftest opencode-test-org-link-is-a-link ()
  "An Org link in the agent's text shows its description, a button opening the link."
  (opencode-test-with-answer (session)
    (opencode-test-answer session "msg_org_link" "Do [[id:ABC-123][the task]] next.")
    (font-lock-ensure)
    (let ((label (opencode-test-find "the task"))
          opened)
      (should (equal (opencode-test-links) '(("the task"))))
      (should (equal (get-text-property (opencode-test-find "[[id:") 'display) ""))
      (should (equal (get-text-property (opencode-test-find "]]") 'display) ""))
      (should (memq 'link (ensure-list (get-text-property label 'face))))
      (should (equal (button-get (button-at label) 'org-link-target) "id:ABC-123"))
      (cl-letf (((symbol-function 'org-link-open-from-string) (lambda (link &rest _) (setq opened link))))
        (push-button (1+ label)))
      (should (equal opened "[[id:ABC-123][the task]]")))))

(ert-deftest opencode-test-org-link-button-keeps-text-faces ()
  "A rendered Org link's button keeps the faces its renderer gave it, through fontification.
A table renderer shows the description alone, faced as the cell and the
row it is in; a button's default face would hide those."
  (with-temp-buffer
    ;; As `font-lock-mode' makes `font-lock-face' a face, which batch Emacs does not turn on.
    (setq-local char-property-alias-alist '((face font-lock-face)))
    (insert (propertize "the task" 'font-lock-face '(bold highlight)) " next")
    (opencode-make-org-link-button 1 9 "[[id:ABC-123][the task]]")
    (opencode-mark-fontify (point-min) (point-max) 'verbatim)
    (let (opened)
      (should (equal (get-char-property 3 'face) '(bold highlight)))
      (should (equal (button-get (button-at 3) 'org-link-target) "id:ABC-123"))
      (should (equal (button-start (button-at 3)) 1))
      (should (equal (button-end (button-at 3)) 9))
      (should-not (button-at 10))
      (cl-letf (((symbol-function 'org-link-open-from-string) (lambda (link &rest _) (setq opened link))))
        (push-button 3))
      (should (equal opened "[[id:ABC-123][the task]]")))))

;;;; Links in sent prompts

(defconst opencode-test-prompt-with-links
  "Please investigate: https://mongodb.slack.com/archives/C0C8DPY6L78/p179209784790270 and [the doc](https://example.com/doc)."
  "A prompt with a URL written out and a Markdown link.")

(defconst opencode-test-prompt-links
  '(("https://mongodb.slack.com/archives/C0C8DPY6L78/p179209784790270"
     . "https://mongodb.slack.com/archives/C0C8DPY6L78/p179209784790270")
    ("the doc" . "https://example.com/doc"))
  "The links of `opencode-test-prompt-with-links', as `opencode-test-links' lists them.")

(defconst opencode-test-answer-with-link "On it: see https://example.com/answer."
  "An answer with a URL written out, following the prompt.")

(defconst opencode-test-exchange-links
  (append opencode-test-prompt-links
          '(("https://example.com/answer" . "https://example.com/answer")))
  "The links of a prompt `opencode-test-prompt-with-links' answered with
`opencode-test-answer-with-link', as `opencode-test-links' lists them.")

(defun opencode-test-answer-turn (session)
  "Answer the prompt of SESSION with `opencode-test-answer-with-link', ending the turn."
  (opencode-test-turn session "started")
  (opencode-test-answer session "msg_answer" opencode-test-answer-with-link)
  (opencode-test-turn session "succeeded"))

(defun opencode-test-check-link-keys (buffer)
  "Check that M-n and M-p go through the links of BUFFER's exchange.
From the start of the transcript, M-n reaches the prompt's URL, then
each link after it, and stops at the last; M-p goes back to the first."
  (with-current-buffer buffer
    (let ((links (list (opencode-test-find "https://mongodb.slack.com")
                       (opencode-test-find "the doc")
                       (opencode-test-find "https://example.com/answer"))))
      (goto-char (point-min))
      (should (eq (key-binding (kbd "M-n")) 'opencode-next-input-or-button))
      (should (eq (key-binding (kbd "M-p")) 'opencode-previous-input-or-button))
      (dolist (link links)
        (should-not (opencode-test-press buffer "M-n"))
        (should (= (point) link)))
      (should (equal (opencode-test-press buffer "M-n") '(user-error "No more buttons")))
      (should (= (point) (car (last links))))
      (dolist (link (cdr (reverse links)))
        (should-not (opencode-test-press buffer "M-p"))
        (should (= (point) link)))
      (should (equal (opencode-test-press buffer "M-p") '(user-error "No more buttons")))
      (should (= (point) (car links))))))

(defun opencode-test-check-prompt-links (buffer)
  "Check that the sent prompt of BUFFER has its links, which the keys reach and follow.
The prompt is `opencode-test-prompt-with-links', answered with
`opencode-test-answer-with-link'."
  (with-current-buffer buffer
    (font-lock-ensure)
    (let ((url (opencode-test-find "https://mongodb.slack.com"))
          (doc (opencode-test-find "the doc"))
          (browsed nil)
          (prompts (length (opencode-test-requests-to 'post "/prompt"))))
      (should (equal (opencode-test-links (point-min) (opencode-pmark)) opencode-test-exchange-links))
      (should (get-text-property url 'opencode-prompt))
      (should (memq 'link (ensure-list (get-text-property url 'face))))
      (should (equal (get-text-property url 'help-echo)
                     "Open https://mongodb.slack.com/archives/C0C8DPY6L78/p179209784790270"))
      (should (mouse-on-link-p (1+ url)))
      (opencode-test-check-link-keys buffer)
      (cl-letf (((symbol-function 'browse-url) (lambda (target &rest _) (push target browsed)))
                ((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _)
                   (should (equal (mapcar #'car collection) (mapcar #'car opencode-test-exchange-links)))
                   "the doc")))
        ;; RET and C-c C-o follow the link at point, and send nothing.
        (goto-char (+ url 10))
        (should (eq (key-binding (kbd "RET")) 'push-button))
        (should-not (opencode-test-press buffer "RET"))
        (goto-char (1+ doc))
        (should-not (opencode-test-press buffer "C-c C-o"))
        ;; Elsewhere in the exchange, C-c C-o offers its links.
        (goto-char (opencode-test-find "Please"))
        (should-not (opencode-test-press buffer "C-c C-o")))
      (should (= (length (opencode-test-requests-to 'post "/prompt")) prompts))
      (should (equal (nreverse browsed)
                     '("https://mongodb.slack.com/archives/C0C8DPY6L78/p179209784790270"
                       "https://example.com/doc" "https://example.com/doc"))))))

(ert-deftest opencode-test-sent-prompt-links ()
  "The links of a prompt sent from the input are links, and the input's never are."
  (opencode-test-with-server
    (let* ((session (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty session)))
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert opencode-test-prompt-with-links)
        (should-not (opencode-test-press buffer "RET"))
        (should (equal (alist-get 'text (car (opencode-test-requests-to 'post "/prompt")))
                       opencode-test-prompt-with-links))
        (opencode-test-answer-turn session)
        (opencode-test-check-prompt-links buffer)
        ;; In the input, RET still sends.
        (goto-char (point-max))
        (insert "again https://example.com/x")
        (font-lock-ensure)
        (should-not (opencode-test-links (opencode-pmark)))
        (goto-char (opencode-test-find "example.com/x"))
        (should (eq (key-binding (kbd "RET")) 'opencode-send-input))
        (should-not (opencode-test-press buffer "RET"))
        (should (equal (alist-get 'text (car (last (opencode-test-requests-to 'post "/prompt"))))
                       "again https://example.com/x"))
        (should (equal (opencode-test-links (point-min) (opencode-pmark))
                       (append opencode-test-exchange-links
                               '(("https://example.com/x" . "https://example.com/x")))))))))

(defun opencode-test-exchange-transcript ()
  "Return a transcript of `opencode-test-prompt-with-links' and its answer."
  (list (opencode-test-prompt "msg_ask" opencode-test-prompt-with-links)
        (opencode-test-step "msg_reply" `((type . "text") (text . ,opencode-test-answer-with-link)))
        (opencode-test-idle "msg_done")))

(ert-deftest opencode-test-replayed-prompt-links ()
  "A prompt replayed from the transcript has its links, after a reload too."
  (opencode-test-with-transcript (opencode-test-exchange-transcript)
    (let ((buffer (opencode-test-open (opencode-test-session))))
      (opencode-test-check-prompt-links buffer)
      (with-current-buffer buffer (revert-buffer))
      (opencode-test-check-prompt-links buffer))))

(ert-deftest opencode-test-other-client-prompt-links ()
  "Another client's prompt, rendered as it arrives, has its links, the input kept apart."
  (opencode-test-with-server
    (let* ((session (opencode-test-scenario "text"))
           (buffer (opencode-test-open-empty session)))
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert "draft https://example.com/draft")
        (opencode-test-dispatch (opencode-test-inbox-events session "msg_tui" opencode-test-prompt-with-links))
        (opencode-test-answer-turn session)
        (should (equal (buffer-substring-no-properties (opencode-pmark) (point-max))
                       "draft https://example.com/draft"))
        (should-not (opencode-test-links (opencode-pmark)))
        (delete-region (opencode-pmark) (point-max)))
      (opencode-test-check-prompt-links buffer))))

(defun opencode-test-highlight-input-unlinked (&optional _process _string)
  "Mark the input just sent as prompt text, as versions making no links of it did."
  (opencode-add-margin comint-last-input-start comint-last-input-end
                       'opencode-request-margin-highlight)
  (with-silent-modifications
    (put-text-property comint-last-input-start comint-last-input-end 'opencode-prompt t)))

(ert-deftest opencode-test-earlier-version-prompt-links ()
  "Loaded over a version that made no links of prompts, the package links those it rendered.
The input typed meanwhile is left as it is, and buffers of other modes too."
  (opencode-test-with-transcript (opencode-test-exchange-transcript)
    (let ((buffer (cl-letf (((symbol-function 'opencode-highlight-input)
                             #'opencode-test-highlight-input-unlinked))
                    (opencode-test-open (opencode-test-session))))
          modified undo)
      (with-temp-buffer
        (insert "https://example.com/elsewhere")
        (put-text-property (point-min) (point-max) 'opencode-prompt t)
        (let ((other (current-buffer)))
          (with-current-buffer buffer
            (font-lock-ensure)
            (goto-char (point-max))
            (insert "draft https://example.com/draft")
            ;; The prompt's URL is no link: M-n from the start skips it.
            (should-not (get-char-property (opencode-test-find "https://mongodb.slack.com") 'button))
            (goto-char (point-min))
            (should-not (opencode-test-press buffer "M-n"))
            (should (> (point) (opencode-test-find "https://mongodb.slack.com")))
            (setq modified (buffer-modified-p)
                  undo buffer-undo-list
                  opencode--look-version nil))
          (load "opencode-session" nil t)
          (with-current-buffer other
            (should-not (next-button (point-min))))))
      (with-current-buffer buffer
        (should (equal (buffer-substring-no-properties (opencode-pmark) (point-max))
                       "draft https://example.com/draft"))
        (should-not (opencode-test-links (opencode-pmark)))
        ;; Linking is no edit.
        (should (eq (buffer-modified-p) modified))
        (should (eq buffer-undo-list undo))
        (delete-region (opencode-pmark) (point-max))
        ;; Its prompts are not read-only either: the buffer has this
        ;; version's protection, so loading protected nothing anew.
        (opencode-protect-transcript))
      (opencode-test-check-prompt-links buffer))))

(defun opencode-test-file-links ()
  "Return the file links of this buffer as a list of (TEXT FILE . LINE)."
  (let ((button (next-button (point-min) t))
        links)
    (while button
      (when-let* ((location (button-get button 'button-data)))
        (push (cons (buffer-substring-no-properties (button-start button) (button-end button)) location)
              links))
      (setq button (next-button (button-end button) t)))
    (nreverse links)))

(defun opencode-test-await-files ()
  "Wait until no file reference waits for an answer."
  (with-timeout (10 (error "No answer about files"))
    (while (> (hash-table-count opencode--file-waiting) 0)
      (accept-process-output nil 0.01))))

(defmacro opencode-test-with-files (files &rest body)
  "Run BODY in a temporary directory with FILES, knowing nothing about files.
The variable `directory' is bound to it.  Emacs looks up no file itself."
  (declare (indent 1) (debug t))
  `(let* ((directory (file-name-as-directory (file-truename (make-temp-file "opencode-links" t))))
          (default-directory directory)
          (opencode--file-answers (make-hash-table :test #'equal))
          (opencode--file-waiting (make-hash-table :test #'equal))
          (opencode--files-queued nil)
          (opencode--files-asked nil)
          (opencode--file-timer nil)
          (opencode--file-shell-program "sh")
          (opencode--file-shell nil))
     (unwind-protect
         (progn
           (dolist (file ,files)
             (make-directory (file-name-directory (expand-file-name file directory)) t)
             (write-region "" nil (expand-file-name file directory) nil 'silent))
           (with-temp-buffer
             ;; Its project, which is looked up once.
             (opencode-project-directory)
             (cl-letf (((symbol-function 'file-regular-p)
                        (lambda (name) (error "Emacs looked up %s" name))))
               ,@body)))
       (when (process-live-p opencode--file-shell)
         (delete-process opencode--file-shell))
       (when opencode--file-timer
         (cancel-timer opencode--file-timer))
       (delete-directory directory t))))

(ert-deftest opencode-test-file-links ()
  "Names in backticks become links once a shell finds their files, with no wait."
  (opencode-test-with-files '("here.el" "sub/a b.el" "sub/ünï.el")
    (insert "`here.el`, `here.el:12`, `sub`, `gone.el`, `sub/ünï.el:3-5` and `" directory "here.el`.")
    (opencode-buttonize (point-min) (point-max) t)
    (should-not (opencode-test-file-links))
    (opencode-test-await-files)
    (let ((here (expand-file-name "here.el")))
      (should (equal (opencode-test-file-links)
                     `(("`here.el`" ,here . 1) ("`here.el:12`" ,here . 12)
                       ("`sub/ünï.el:3-5`" ,(expand-file-name "sub/ünï.el") . 3)
                       (,(concat "`" here "`") ,here . 1)))))
    (should-not (text-property-any (point-min) (point-max) 'opencode-file-asked t))
    (should (equal (get-text-property (+ 12 (point-min)) 'help-echo) "Open here.el:12 in another window"))
    (should (memq 'link (ensure-list (get-text-property (point-min) 'face))))
    ;; A known answer needs no shell.
    (delete-process opencode--file-shell)
    (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (error "Asked again"))))
      (goto-char (point-max))
      (let ((start (point)))
        (insert " Again `here.el` and `gone.el`.")
        (opencode-buttonize start (point-max) t)
        (should (length= (opencode-test-file-links) 5))))))

(ert-deftest opencode-test-file-reference-drive ()
  "A name with a drive letter is a file reference, with slashes or backslashes."
  (pcase-dolist (`(,text ,file ,line)
                 '(("`C:/Users/val/a.el`" "C:/Users/val/a.el" nil)
                   ("`c:\\Users\\val\\a.el:12`" "c:\\Users\\val\\a.el" "12")
                   ("`a.el:12-14`" "a.el" "12")))
    (should (string-match (concat "\\`" opencode--file-reference-regexp "\\'") text))
    (should (equal (match-string 1 text) file))
    (should (equal (match-string 2 text) line)))
  (should-not (string-match opencode--file-reference-regexp "`\\(foo\\)`")))

(ert-deftest opencode-test-file-links-asked-again ()
  "A file written after its name was first shown gets a link where it is named next."
  (opencode-test-with-files nil
    (insert "I write `new.el`.\n")
    (opencode-buttonize (point-min) (point-max) t)
    (opencode-test-await-files)
    (should-not (opencode-test-file-links))
    (write-region "" nil (expand-file-name "new.el") nil 'silent)
    (let ((opencode--file-answer-ttl 0)
          (start (point-max)))
      (insert "Wrote `new.el`.\n")
      (opencode-buttonize start (point-max) t)
      (opencode-test-await-files)
      (should (length= (opencode-test-file-links) 1)))))

(ert-deftest opencode-test-file-links-many ()
  "Many names are asked in batches, each once, the newest text first."
  (opencode-test-with-files '("f3" "f299")
    (dotimes (_ 2)
      (dotimes (i 300)
        (insert (format "`f%d` " i))))
    (let (asked)
      (cl-letf* ((send (symbol-function 'process-send-string))
                 ((symbol-function 'process-send-string)
                  (lambda (process string)
                    (push (split-string string "\n" t) asked)
                    (funcall send process string))))
        (opencode-buttonize (point-min) (point-max) t)
        (opencode-test-await-files))
      (should (equal (mapcar #'cadr (opencode-test-file-links))
                     (mapcar #'expand-file-name '("f3" "f299" "f3" "f299"))))
      (should (length= (apply #'append asked) 300))
      (should (<= (apply #'max (mapcar #'length asked)) opencode--file-batch))
      (should (equal (car (nth 1 (reverse asked))) (expand-file-name "f299"))))))

(ert-deftest opencode-test-file-links-text-gone ()
  "An answer about text replaced or erased meanwhile changes nothing."
  (opencode-test-with-files '("here.el")
    (insert "`here.el` and `here.el`")
    (opencode-buttonize (point-min) (point-max) t)
    (delete-region 3 5)
    (goto-char 3)
    (insert "XX")
    (opencode-test-await-files)
    (should (equal (mapcar #'car (opencode-test-file-links)) '("`here.el`")))
    (erase-buffer)
    (clrhash opencode--file-answers)
    (insert "`here.el`")
    (opencode-buttonize (point-min) (point-max) t)
    (erase-buffer)
    (insert "Other text here")
    (opencode-test-await-files)
    (should-not (opencode-test-file-links))))

(ert-deftest opencode-test-file-links-in-links ()
  "A link that text spells out wins over the file its label names, whenever that is known."
  (dolist (known '(nil t))
    (opencode-test-with-files '("here.el")
      (when known
        (puthash (expand-file-name "here.el") (cons (float-time) t) opencode--file-answers))
      (insert "[`here.el`](https://example.com/a) and [[https://example.com/b][`here.el`]]")
      ;; As streamed: the names first, then the links around them.
      (opencode-buttonize (point-min) (+ (point-min) 11))
      (opencode-buttonize (point-min) (point-max) t)
      (opencode-test-await-files)
      (should-not (opencode-test-file-links))
      (should (equal (button-get (button-at 3) 'url) "https://example.com/a"))
      (should (equal (button-get (button-at (- (point-max) 4)) 'org-link)
                     "[[https://example.com/b][`here.el`]]")))))

(ert-deftest opencode-test-file-links-stuck-directory ()
  "Names in a directory that does not answer wait, the others do not."
  (opencode-test-with-files '("away/a.el" "away/b.el" "here.el")
    (let ((opencode--file-timeout 0.3)
          (opencode--file-retry 0.6)
          (stuck (concat "while IFS= read -r f; do case $f in */away/*) [ -e open ] || sleep 60;; esac;"
                         " if [ -f \"$f\" ]; then echo y; else echo n; fi; done"))
          (temporary-file-directory directory))
      (cl-letf (((symbol-value 'opencode--file-shell-script) stuck))
        (insert "`here.el` `away/a.el` `away/b.el`")
        (opencode-buttonize (point-min) (point-max) t)
        (with-timeout (5 (error "The other file got no link"))
          (while (null (opencode-test-file-links))
            (accept-process-output nil 0.01)))
        (should (equal (mapcar #'car (opencode-test-file-links)) '("`here.el`")))
        (write-region "" nil "open" nil 'silent)
        (opencode-test-await-files)
        (should (equal (mapcar #'car (opencode-test-file-links))
                       '("`here.el`" "`away/a.el`" "`away/b.el`")))))))

(ert-deftest opencode-test-file-links-shell-ends ()
  "The names a shell did not answer before it ended are asked again."
  (opencode-test-with-files '("here.el")
    (let ((opencode--file-retry 0.1))
      (insert "`here.el`")
      (cl-letf (((symbol-value 'opencode--file-shell-script) "exit 1"))
        (opencode-buttonize (point-min) (point-max) t)
        (with-timeout (5 (error "The shell did not end"))
          (while opencode--file-shell
            (accept-process-output nil 0.01))))
      (opencode-test-await-files)
      (should (length= (opencode-test-file-links) 1)))))

(ert-deftest opencode-test-file-links-without-shell ()
  "Without a shell, Emacs looks up the files itself.
A name on a file system that does not answer gets no link, and stops nothing."
  (opencode-test-with-files '("here.el" "away/there.el")
    (cl-letf (((symbol-function 'executable-find) #'ignore)
              ((symbol-function 'file-regular-p)
               (lambda (name)
                 (if (string-search "/away/" name)
                     (signal 'file-error (list "Not responding" name))
                   (file-exists-p name)))))
      (insert "`away/there.el` and `here.el`")
      (opencode-buttonize (point-min) (point-max) t)
      (should (equal (mapcar #'car (opencode-test-file-links)) '("`here.el`"))))))

(provide 'opencode-links-test)
;;; opencode-links-test.el ends here
