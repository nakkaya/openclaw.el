;;; openclaw-test.el --- Tests for openclaw.el  -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests run against a stubbed gateway: `openclaw-request' records
;; each request and `openclaw-test--reply' answers it.  Run from the
;; repository root with
;;
;;   emacs --batch -Q -f package-initialize -L . -L test \
;;     -l openclaw-test -f ert-run-tests-batch-and-exit
;;
;; or with M-x ert in Emacs after loading this file.

;;; Code:

(require 'ert)
(require 'openclaw)

;;;; Helpers

(defvar openclaw-test--requests nil
  "Requests made under `openclaw-test--with-gateway': (METHOD PARAMS CALLBACK).")

(defvar openclaw-test--connected t
  "Whether the stubbed gateway is connected.")

(defmacro openclaw-test--with-gateway (&rest body)
  "Run BODY with the gateway stubbed out."
  `(let ((openclaw-test--requests nil))
     (cl-letf (((symbol-function 'openclaw-request)
                (lambda (method params &optional cb)
                  (unless openclaw-test--connected (user-error "OpenClaw not connected"))
                  (push (list method params cb) openclaw-test--requests)
                  "1"))
               ((symbol-function 'openclaw-connected-p)
                (lambda () openclaw-test--connected)))
       ,@body)))

(defun openclaw-test--request (method)
  "The last METHOD request: (METHOD PARAMS CALLBACK)."
  (assoc method openclaw-test--requests))

(defun openclaw-test--params (method)
  "Params of the last METHOD request."
  (nth 1 (openclaw-test--request method)))

(defun openclaw-test--reply (method payload)
  "Answer the last METHOD request successfully with PAYLOAD."
  (let ((r (openclaw-test--request method)))
    (setq openclaw-test--requests (delq r openclaw-test--requests))
    (when (nth 2 r) (funcall (nth 2 r) t payload))))

(defun openclaw-test--messages (n)
  "N alternating user/assistant messages."
  (cl-loop for i below n
           collect (list :role (if (cl-evenp i) "user" "assistant")
                         :content (format "message number %d with some text" i))))

(defun openclaw-test--turn (i)
  "Messages of turn I: question, answer (thinking, tool call, table), result."
  (list (list :role "user" :content (format "question %d" i))
        (list :role "assistant"
              :content (list (list :type "thinking" :thinking "hmm")
                             (list :type "toolCall" :id (format "t%d" i) :name "exec"
                                   :arguments '(:command "ls"))
                             (list :type "text"
                                   :text (format "| a | b |\n|--|--|\n| **x** | %d |\n\nAnswer %d is a long line of prose that needs filling at the column so we can compare." i i))))
        (list :role "toolResult" :toolCallId (format "t%d" i) :content "out")))

(defun openclaw-test--open-chat (key &optional messages)
  "Open the chat for session KEY with MESSAGES (default 60) and return it."
  (setq openclaw--sessions (list (list :key key :displayName key)))
  (openclaw-chat key)
  (openclaw-test--reply "chat.history"
                        (list :messages (or messages (openclaw-test--messages 60))))
  (openclaw--chat-buffer key))

(defun openclaw-test--kill-chats ()
  "Kill all chat buffers without unsubscribing."
  (dolist (b (buffer-list))
    (when (buffer-local-value 'openclaw--session-key b)
      (let ((kill-buffer-hook nil)) (kill-buffer b)))))

(defun openclaw-test--kill-sidebar ()
  "Kill the sessions sidebar buffer, if any."
  (when (get-buffer "*openclaw-sessions*")
    (kill-buffer "*openclaw-sessions*")))

(defmacro openclaw-test--with-temp-dir (var &rest body)
  "Bind VAR to a new temporary directory for BODY, then delete it."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "openclaw-test" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defmacro openclaw-test--with-files (bindings &rest body)
  "Run BODY with each (VAR NAME CONTENT) in BINDINGS bound to a temp file."
  (declare (indent 1))
  (let ((dir (make-symbol "dir")))
    `(openclaw-test--with-temp-dir ,dir
       (let* ,(mapcar (lambda (b)
                        `(,(car b)
                          (let ((f (expand-file-name ,(nth 1 b) ,dir))
                                (coding-system-for-write 'binary))
                            (with-temp-file f (set-buffer-multibyte nil) (insert ,(nth 2 b)))
                            f)))
                      bindings)
         ,@body))))

;;;; Transcript rendering

(ert-deftest openclaw-test-render ()
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "k1")
     (should (derived-mode-p 'openclaw-chat-mode))
     (should (string-match-p "message number 59" (buffer-string)))
     (should (= (point) (point-max)))
     (should (eq (get-text-property (1- openclaw--input-marker) 'field) 'openclaw-prompt))
     ;; The input is editable, the transcript read-only.
     (insert "hello")
     (should-error (progn (goto-char (point-min)) (insert "x")))
     ;; Reloading keeps pending input.
     (goto-char (point-max))
     (openclaw-chat-reload)
     (openclaw-test--reply "chat.history" (list :messages (openclaw-test--messages 60)))
     (should (string-suffix-p "hello" (buffer-string)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-render-blocks ()
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "k2")
     (openclaw--chat-render
      (list (list :role "assistant"
                  :content (list (list :type "thinking" :thinking "hmm ```")
                                 (list :type "toolCall" :id "t1" :name "exec"
                                       :arguments '(:command "ls"))
                                 (list :type "text"
                                       :text "| a | b |\n|---|---|\n| `x` | yy |\n\nDone.")))
            (list :role "toolResult" :toolCallId "t1" :content "out")))
     (should (string-match-p "| `x` | yy +|" (buffer-string)))
     (should (string-match-p "⚙ Terminal\n" (buffer-string)))
     (should (= 2 (cl-count-if (lambda (o) (overlay-get o 'openclaw-body))
                               (overlays-in (point-min) (point-max)))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-tool-args-body ()
  "Tool arguments: one per line, code as real text, highlighted."
  (let ((body (openclaw--tool-args-body "exec" '(:title "T" :code "const a = 1;\nreturn a;"))))
    ;; The title is in the header already.
    (should (equal (substring-no-properties body) "code:\n  const a = 1;\n  return a;"))
    (should (get-text-property (string-search "const" body) 'font-lock-face body)))
  (should (equal (substring-no-properties (openclaw--tool-args-body "exec" '(:command "ls -la")))
                 "ls -la"))
  (should (equal (substring-no-properties
                  (openclaw--tool-args-body "remote_exec" '(:host "h" :wait 20 :command "ls")))
                 "host: h\nwait: 20\ncommand: ls"))
  (should (equal (substring-no-properties (openclaw--tool-args-body "x" '(:ids ("a" "b"))))
                 "ids:\n  [\n    \"a\",\n    \"b\"\n  ]")))

(ert-deftest openclaw-test-tool-prose ()
  "A tool header fits one line; prose arguments are filled, code isn't."
  (let ((long (mapconcat #'identity (make-list 6 "Working on it: one two three.") " ")))
    (with-temp-buffer
      (setq fill-column 40)
      (let ((head (openclaw--tool-summary "sessions_yield" (list :acknowledgment long))))
        (should (= (string-width head) 38))
        (should (string-suffix-p "…" head)))
      (should (string-suffix-p "…" (openclaw--tool-summary "exec" (list :title long))))
      (cl-flet ((lines (s) (split-string (substring-no-properties s) "\n")))
        (let ((alone (lines (openclaw--tool-args-body "sessions_yield" (list :acknowledgment long)))))
          (should (> (length alone) 1))
          (should (cl-every (lambda (l) (<= (string-width l) 40)) alone)))
        (let ((block (lines (openclaw--tool-args-body "m" (list :to "x" :message long)))))
          (should (equal (car block) "to: x"))
          (should (equal (cadr block) "message:"))
          (should (string-prefix-p "  Working" (nth 2 block)))
          (should (cl-every (lambda (l) (<= (string-width l) 40)) block)))
        ;; Code and multi-line text keep their lines.
        (should (equal (lines (openclaw--tool-args-body "exec" (list :command long)))
                       (list long)))
        (should (equal (lines (openclaw--tool-args-body "write" (list :content (concat long "\nx"))))
                       (list long "x")))))))

(ert-deftest openclaw-test-tool-result-body ()
  "Tool results: JSON indented like jq; code-mode results without the noise."
  (cl-flet ((body (s) (substring-no-properties (openclaw--tool-result-body s))))
    (should (equal (body "{\"a\":1,\"b\":\"x\"}") "{\n  \"a\": 1,\n  \"b\": \"x\"\n}"))
    (should (equal (body "plain output\n") "plain output\n"))
    (let ((cell "{\"status\":\"completed\",\"replaySafe\":false,\"telemetry\":{\"n\":1},\"output\":[{\"type\":\"text\",\"text\":\"{\\\"name\\\":\\\"x\\\"}\"}],\"value\":null}"))
      (should (equal (body cell) "{\n  \"name\": \"x\"\n}")))
    (should (equal (body "{\"status\":\"completed\",\"telemetry\":{},\"output\":[],\"value\":\"one\\ntwo\"}")
                   "one\ntwo"))
    (should (equal (body "{\"status\":\"completed\",\"telemetry\":{},\"output\":[],\"value\":{\"k\":true}}")
                   "{\n  \"k\": true\n}"))
    (should (equal (body "{\"status\":\"failed\",\"telemetry\":{},\"error\":\"boom\"}")
                   "status: failed\n\nboom"))))

(ert-deftest openclaw-test-tool-fold-highlighted ()
  "A stored tool call's expanded body keeps its highlighting."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "hl")
     (openclaw--chat-render
      (list (list :role "assistant"
                  :content (list (list :type "toolCall" :id "t1" :name "exec"
                                       :arguments '(:title "T" :code "const a = 1;"))))
            (list :role "toolResult" :toolCallId "t1" :content "{\"a\":1}")))
     (goto-char (point-min))
     (search-forward "const")
     (should (get-text-property (match-beginning 0) 'font-lock-face))
     (should (search-forward "{\n  \"a\": 1\n}" nil t))
     ;; Shown, too, when markdown-mode paints code blocks itself.
     (setq-local markdown-fontify-code-blocks-natively t)
     (font-lock-ensure)
     (goto-char (point-min))
     (search-forward "const")
     (should (eq (get-text-property (match-beginning 0) 'face) 'font-lock-keyword-face))
     ;; The output reads apart from the code.
     (search-forward "{\n")
     (should (eq (get-text-property (match-beginning 0) 'face) 'openclaw-tool-output))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-blank-line-before-fold ()
  "A block following reply text is one blank line below it."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "bl")
     (openclaw--chat-render
      (list (list :role "assistant"
                  :content (list (list :type "text" :text "Let me re-run.")
                                 (list :type "toolCall" :id "t1" :name "exec"
                                       :arguments '(:command "ls"))
                                 (list :type "toolCall" :id "t2" :name "exec"
                                       :arguments '(:command "ls"))))))
     ;; Expanded, a block's body has a blank line at each end.
     (should (string-match-p "Let me re-run\\.\n\n⚙ Terminal\n~~~~\n\n[^⚙]*~~~~\n\n⚙ Terminal"
                             (buffer-string)))
     ;; Collapsed, both are hidden with it.
     (goto-char (point-min))
     (search-forward "⚙ Terminal")
     (let ((body (overlay-get (seq-find (lambda (o) (overlay-get o 'openclaw-body))
                                        (overlays-at (1- (point))))
                              'openclaw-body)))
       (should (= (overlay-start body) (1+ (point))))
       (should (= (overlay-end body) (save-excursion (search-forward "⚙ Terminal")
                                                     (line-beginning-position)))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-streamed-blank-line-after-fold ()
  "A streamed thinking block ends, like a stored one, with a hidden blank line."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "sa")
     (openclaw--chat-on-event "agent" '(:sessionKey "sa" :stream "thinking" :data (:delta "Hmm.")))
     (openclaw--chat-on-event "agent" '(:sessionKey "sa" :stream "tool" :data (:phase "start" :name "exec" :args (:command "ls"))))
     (should (string-match-p "Thinking: Hmm\\.\n~~~~\n\nHmm\\.\n~~~~\n\n⚙ Terminal" (buffer-string)))
     (goto-char (point-min))
     (search-forward "⚙ Terminal")
     (should (invisible-p (- (line-beginning-position) 1)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-streamed-blank-line-before-fold ()
  "A streamed block following reply text is one blank line below it."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "sb" (openclaw-test--messages 2))
     (dolist (text '("Let me re-run." "Let me re-run.\n\n"))
       (openclaw--chat-on-event "agent" `(:sessionKey "sb" :stream "assistant" :data (:delta ,text)))
       (openclaw--chat-on-event "agent" '(:sessionKey "sb" :stream "tool" :data (:phase "start" :name "exec" :args (:command "ls"))))
       (should (string-match-p "Let me re-run\\.\n\n⚙ Terminal" (buffer-string)))
       (openclaw--chat-render (openclaw-test--messages 2)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-transcript-edits-not-undoable ()
  "Streaming and reloading the transcript record nothing for undo."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "un" (openclaw-test--messages 2))
     (should (listp buffer-undo-list))
     (dotimes (i 50)
       (openclaw--chat-on-event
        "agent" `(:sessionKey "un" :stream "assistant" :data (:delta ,(format "chunk %d " i)))))
     (openclaw--chat-render (openclaw-test--messages 2))
     (should-not (delq nil (copy-sequence buffer-undo-list)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-undo-input-across-transcript-edit ()
  "Undo in the input works and never touches the transcript."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "ui" (openclaw-test--messages 2))
     (goto-char (point-max))
     (insert "hello")
     (undo-boundary)
     (openclaw--chat-on-event
      "agent" '(:sessionKey "ui" :stream "assistant" :data (:delta "streamed reply")))
     (goto-char (point-max))
     (insert " world")
     (undo-boundary)
     (let ((last-command nil)) (undo))
     (should (string-suffix-p "> hello" (buffer-string)))
     (should (string-match-p "streamed reply" (buffer-string)))))
  (openclaw-test--kill-chats))

(defun openclaw-test--numbered (from to)
  "Messages number FROM to TO - 1, as `openclaw-test--messages' makes them."
  (seq-subseq (openclaw-test--messages to) from))

(ert-deftest openclaw-test-reload-limit ()
  "A chat loads only the last `openclaw-chat-max-messages' messages."
  (openclaw-test--with-gateway
   (let ((openclaw-chat-max-messages 7))
     (with-current-buffer (openclaw-test--open-chat "rl" (openclaw-test--messages 4))
       (openclaw-chat-reload)
       (should (= 7 (plist-get (openclaw-test--params "chat.history") :limit))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-load-older ()
  "The top line loads the page before the messages shown, above them."
  (openclaw-test--with-gateway
   (let ((openclaw-chat-max-messages 4))
     (setq openclaw--sessions (list (list :key "lo" :displayName "lo")))
     (openclaw-chat "lo")
     (openclaw-test--reply "chat.history"
                           (list :messages (openclaw-test--numbered 4 8) :hasMore t))
     (with-current-buffer (openclaw--chat-buffer "lo")
       ;; The "+" is drawn, not in the text: markdown would make it a bullet.
       (should (string-prefix-p "Load older messages" (buffer-substring-no-properties (point-min) (point-max))))
       ;; Centered on the window, whatever its width.
       (should (seq-some (lambda (o)
                           (let ((s (or (overlay-get o 'before-string) " ")))
                             (and (equal (get-text-property 0 'display s)
                                         '(space :align-to (- center 10.5)))
                                  (string-suffix-p "+ " s))))
                         (overlays-at (point-min))))
       (goto-char (point-min))
       (openclaw-chat-load-older)
       (let ((params (openclaw-test--params "chat.history")))
         (should (= 4 (plist-get params :offset)))
         (should (= 4 (plist-get params :limit))))
       (openclaw-test--reply "chat.history"
                             (list :messages (openclaw-test--numbered 0 4) :hasMore :false))
       (let ((text (buffer-string)))
         (should-not (string-match-p "Load older" text))
         (should (< (string-search "message number 0" text)
                    (string-search "message number 3" text)
                    (string-search "message number 4" text))))
       (should (= 8 (length openclaw--message-starts)))
       ;; You stay where you were: at the first message shown before.
       (should (>= (point) (save-excursion (goto-char (point-min))
                                           (search-forward "message number 3")
                                           (point))))
       (should (get-text-property (point-min) 'read-only)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-trim-messages ()
  "After a turn, messages beyond `openclaw-chat-max-messages' are dropped,
but not while a window shows them."
  (openclaw-test--with-gateway
   (let ((openclaw-chat-max-messages 4))
     (with-current-buffer (openclaw-test--open-chat "tm" (openclaw-test--numbered 0 4))
       (set-window-buffer (selected-window) (current-buffer))
       (set-window-start (selected-window) (point-min))
       (openclaw--chat-replace-turn (openclaw-test--numbered 4 6))
       (should (string-match-p "message number 0" (buffer-string)))
       (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
       (openclaw--chat-replace-turn (openclaw-test--numbered 6 7))
       (let ((text (buffer-substring-no-properties (point-min) (point-max))))
         (should (string-prefix-p "Load older messages" text))
         (should-not (string-match-p "message number [012]\\b" text))
         (should (string-match-p "message number 3" text))
         (should (string-match-p "message number 6" text)))
       (should (= 4 (length openclaw--message-starts)))
       (should (get-text-property (point-min) 'read-only)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-completion-only-commands ()
  "A chat completes only slash commands: no word or dictionary completion,
with `completion-at-point' or company alike."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "cc" (openclaw-test--messages 2))
     (should (equal completion-at-point-functions '(openclaw--command-capf)))
     (should (local-variable-p 'company-backends))
     (should (equal company-backends '(company-capf)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-tab-completes-command ()
  "TAB completes a slash command, and never moves into the prompt."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "tb" (openclaw-test--messages 2))
     (setq openclaw--commands
           (list (list :name "compact" :textAliases '("/compact") :description "Compact.")))
     (goto-char (point-max))
     (insert "/compa")
     (openclaw-chat-tab)
     (should (string-suffix-p "> /compact" (buffer-string)))
     (delete-region openclaw--input-marker (point-max))
     (insert "hello")
     (openclaw-chat-tab)
     (should (>= (point) openclaw--input-marker))
     (should (string-suffix-p "> hello" (buffer-string)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-system-message-header ()
  "A user-role message the gateway marks as internal_system (e.g. a remote
job's report) is headed System, not with your name, and isn't one of your
messages for forks or navigation."
  (openclaw-test--with-gateway
   (let ((openclaw-user-name "Me"))
     (with-current-buffer
         (openclaw-test--open-chat
          "sys" (list (list :role "user" :content "hello"
                            :__openclaw '(:id "u1"))
                      (list :role "user"
                            :content [(:type "text" :text "[remote job] done\n\nLast lines:\nok")]
                            :provenance '(:kind "internal_system" :sourceTool "hook")
                            :__openclaw '(:id "s1"))
                      (list :role "user" :content "[cron] ping"
                            :provenance '(:kind "internal_system"))))
       (goto-char (point-min))
       (should (search-forward "Me\n\nhello" nil t))
       (should (search-forward "System\n\n[remote job] done" nil t))
       (goto-char (match-beginning 0))
       (should-not (eq (get-text-property (point) 'font-lock-face) 'openclaw-user))
       (should-not (get-text-property (point) 'openclaw-entry))
       ;; Collapsed: the first line shows, the rest is hidden until toggled.
       (search-forward "[remote job] done")
       (should-not (invisible-p (1- (point))))
       (search-forward "Last lines:")
       (should (invisible-p (1- (point))))
       (search-backward "[remote job] done")
       (openclaw-chat-toggle-fold)
       (search-forward "Last lines:")
       (should-not (invisible-p (1- (point))))
       ;; A one-line message has nothing to fold.
       (should (search-forward "System\n\n[cron] ping\n" nil t))
       (should-not (invisible-p (- (point) 2)))
       (goto-char (point-min))
       (should-not (search-forward "Me\n\n[remote job]" nil t)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-system-message-markdown ()
  "An expanded system message is markdown: bold is bold, only code is code,
and an unclosed fence doesn't turn later messages into code."
  (openclaw-test--with-gateway
   (with-current-buffer
       (openclaw-test--open-chat
        "sysmd" (list (list :role "user"
                            :content "[remote job] done\n\n**Status** fine\n\n```\nlog line\n"
                            :provenance '(:kind "internal_system"))
                      (list :role "assistant" :content "after **it**")))
     (goto-char (point-min))
     (search-forward "[remote job] done")
     (openclaw-chat-toggle-fold)
     (font-lock-ensure)
     (cl-flet ((faces (s) (goto-char (point-min))
                      (search-forward s)
                      (ensure-list (get-text-property (1- (point)) 'face))))
       (should (memq 'markdown-bold-face (faces "Status")))
       (should (memq 'markdown-pre-face (faces "log line")))
       (should (memq 'markdown-bold-face (faces "after **it")))
       (should-not (memq 'markdown-pre-face (faces "after "))))))
  (openclaw-test--kill-chats))

(defconst openclaw-test--png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAIAAACQd1PeAAAADElEQVR4nGP4z8AAAAMBAQDJ/pLvAAAAAElFTkSuQmCC")
  "A 1x1 PNG.")

(defun openclaw-test--image-message ()
  "An assistant reply with text and an image block."
  (list (list :role "assistant"
              :content (list '(:type "text" :text "Here it is:")
                             '(:type "image" :artifactId "art1" :alt "shot.png"
                               :mimeType "image/png")))))

(ert-deftest openclaw-test-image-text-display ()
  "Without image support an image is an [image] line, after a blank line."
  (openclaw-test--with-gateway
   (cl-letf (((symbol-function 'display-images-p) #'ignore))
     (with-current-buffer (openclaw-test--open-chat "img" (openclaw-test--image-message))
       (should-not (get-char-property (point-min) 'display))
       (should (string-match-p "Here it is:\n\n\\[image\\]\n" (buffer-string)))
       (should-not (openclaw-test--request "artifacts.download")))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-image-inline ()
  "With image support an image is fetched once and shown in place of its line."
  (openclaw-test--with-gateway
   (let ((openclaw--image-cache (make-hash-table :test #'equal))
         (openclaw-url "ws://gw.example:80/")
         fetched)
     (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
               ((symbol-function 'url-retrieve)
                (lambda (url callback &rest _)
                  (push url fetched)
                  (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert "HTTP/1.1 200 OK\nContent-Type: image/png\n\n" openclaw-test--png)
                    (setq-local url-http-end-of-headers
                                (save-excursion (goto-char (point-min))
                                                (search-forward "\n\n")
                                                (1- (point))))
                    (funcall callback nil)))))
       (with-current-buffer (openclaw-test--open-chat "img" (openclaw-test--image-message))
         (should (string-match-p "Here it is:\n\n\\[image\\]\n" (buffer-string)))
         (let ((req (openclaw-test--request "artifacts.download")))
           (should (equal (plist-get (nth 1 req) :artifactId) "art1")))
         (openclaw-test--reply "artifacts.download" '(:url "/api/media/art1?mediaTicket=t"))
         (should (equal fetched '("http://gw.example:80/api/media/art1?mediaTicket=t")))
         ;; Refontifying, as redisplay does, keeps it: markdown-mode's
         ;; font-lock clears `display' text properties.
         (font-lock-flush)
         (font-lock-ensure)
         (goto-char (point-min))
         (search-forward "[image]")
         (should (eq (car-safe (get-char-property (1- (point)) 'display)) 'image))
         ;; A reload shows it again from the cache, without fetching.
         (openclaw-chat-reload)
         (openclaw-test--reply "chat.history" (list :messages (openclaw-test--image-message)))
         (should-not (openclaw-test--request "artifacts.download"))
         (font-lock-flush)
         (font-lock-ensure)
         (goto-char (point-min))
         (search-forward "[image]")
         (should (eq (car-safe (get-char-property (1- (point)) 'display)) 'image))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-chat-final-ends-turn ()
  "A reply's final \"chat\" event ends the turn, even with no agent run
(a command such as /compact), and fetches the stored messages."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "cf" (openclaw-test--messages 2))
     (setq openclaw--history-cursor "c1")
     (dolist (state '("final" "aborted" "error"))
       (openclaw--set-busy t)
       (setq openclaw-test--requests nil)
       (openclaw--chat-on-done "chat" '(:sessionKey "cf" :state "delta"))
       (should openclaw--busy)
       (openclaw--chat-on-done "chat" `(:sessionKey "cf" :state ,state))
       (should-not openclaw--busy)
       (should (openclaw-test--request "chat.history")))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-code-highlighting ()
  "Code blocks are highlighted by their language's major mode."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "hl")
     (openclaw--chat-render
      (list (list :role "assistant"
                  :content "Here:\n\n```emacs-lisp\n(defun fib (n) n)\n```\n")))
     (font-lock-ensure)
     (goto-char (point-min))
     (search-forward "(defun")
     (should (memq 'font-lock-keyword-face
                   (ensure-list (get-text-property (1- (point)) 'face))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-bold-over-lines ()
  "Bold filled over two lines is bold even when the lines are fontified
apart, as redisplay does a chunk or a window at a time."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "bo")
     (openclaw--chat-render
      (list (list :role "assistant"
                  :content (concat "Then:\n\n**My recommendation for the most paranoid, automatable,"
                                   " trustworthy route, which takes a few hops:**\n"))))
     (goto-char (point-min))
     (search-forward "hops")
     (let ((mid (line-beginning-position)))
       (should-not (string-prefix-p "**My" (buffer-substring mid (point))))   ; filled over two lines
       (font-lock-fontify-region (point-min) mid)
       (font-lock-fontify-region mid (point-max)))
     (goto-char (point-min))
     (search-forward "**My")
     (should (memq 'markdown-bold-face (ensure-list (get-text-property (point) 'face))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-plain-url-trailing-markup ()
  "A plain URL ends before trailing emphasis or punctuation, as in GFM:
clicking **https://x.y/a**. opens https://x.y/a."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "url")
     (openclaw--chat-render
      (list (list :role "assistant"
                  :content "See **https://x.y/a_(b)/c**. And https://x.y/d?e=f, ok.")))
     (font-lock-ensure)
     (cl-flet ((url-at (s) (goto-char (point-min)) (search-forward s)
                 (nth 3 (markdown-link-at-pos (1- (point))))))
       (should (equal (url-at "https://x.y/a") "https://x.y/a_(b)/c"))
       (should (equal (url-at "https://x.y/d") "https://x.y/d?e=f")))
     (goto-char (point-min))
     (search-forward "/c")
     (should (memq 'markdown-plain-url-face (ensure-list (get-text-property (1- (point)) 'face))))
     (should-not (memq 'markdown-plain-url-face (ensure-list (get-text-property (point) 'face))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-no-footnotes-in-code ()
  "Code like [^Module m] or ^[x] is not a footnote: it isn't raised,
shrunk or stripped of its brackets.  Footnotes in prose still are."
  (let ((markdown-hide-markup t))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "fn")
       (openclaw--chat-render
        (list (list :role "assistant"
                    :content (concat "A note[^1] and `[^x y]` inline.\n\n"
                                     "```clojure\n(doseq [^Module m (mods model)]\n  ^[x])\n```\n"))))
       (font-lock-ensure)
       (cl-flet ((at (s) (goto-char (point-min)) (search-forward s) (- (point) (length s))))
         (dolist (s '("[^Module" "Module m" "^[x]" "[^x y]" "x y"))
           (should-not (get-text-property (at s) 'display))
           (should-not (get-text-property (at s) 'invisible)))
         (should (get-text-property (at "1]") 'display))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-tool-summary ()
  (should (equal (openclaw--tool-summary "exec" '(:command "ls -la")) "⚙ Terminal"))
  ;; A code-mode cell's title names the step.
  (should (equal (openclaw--tool-summary "exec" '(:title "Read the code" :code "x"))
                 "⚙ Terminal: Read the code"))
  (should (equal (openclaw--tool-summary "web_search" '(:query "q")) "⚙ Search"))
  (should (equal (openclaw--tool-summary "tool_call" '(:id "mcp:x" :args (:a 1))) "⚙ Tool Call"))
  (should (equal (openclaw--tool-summary "tool_search" '(:query "q")) "⚙ Tool Search"))
  (should (equal (openclaw--tool-summary "tool_describe" '(:id "x")) "⚙ Tool Describe"))
  (should (equal (openclaw--tool-summary "web_fetch" '(:url "u")) "⚙ web_fetch u")))

(ert-deftest openclaw-test-reload-keeps-position ()
  "Reloading keeps the place of a window scrolled back, or follows the end."
  (openclaw-test--with-gateway
   (switch-to-buffer (openclaw-test--open-chat "b1"))
   (goto-char (point-min))
   (forward-line 9)
   (forward-char 3)
   (let ((line (line-number-at-pos)) (col (current-column)))
     (openclaw-chat-reload)
     (openclaw-test--reply "chat.history" (list :messages (openclaw-test--messages 62)))
     (should (= (line-number-at-pos) line))
     (should (= (current-column) col))
     (should (= (window-point) (point))))
   (goto-char (point-max))
   (openclaw-chat-reload)
   (openclaw-test--reply "chat.history" (list :messages (openclaw-test--messages 64)))
   (should (= (point) (point-max))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-reload-keeps-mark ()
  "Reloading keeps the mark in place instead of moving it to the top."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "k1")
     (goto-char (point-min))
     (forward-line 9)
     (forward-char 3)
     (set-marker (mark-marker) (point))
     (let ((line (line-number-at-pos)) (col (current-column)))
       (goto-char (point-max))
       (openclaw-chat-reload)
       (openclaw-test--reply "chat.history" (list :messages (openclaw-test--messages 62)))
       (save-excursion
         (goto-char (mark t))
         (should (= (line-number-at-pos) line))
         (should (= (current-column) col)))
       (should-not (region-active-p)))
     ;; In the input: the same offset into it.
     (goto-char (point-max))
     (insert "draft")
     (set-marker (mark-marker) (+ openclaw--input-marker 2))
     (openclaw-chat-reload)
     (openclaw-test--reply "chat.history" (list :messages (openclaw-test--messages 64)))
     (should (= (mark t) (+ openclaw--input-marker 2)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-user-name ()
  (let ((openclaw--profiles nil) (openclaw-user-name nil))
    (should (equal (openclaw--user-name) "You"))
    (setq openclaw--profiles '((:id "other" :displayName "X")
                               (:id "gateway-owner" :displayName "El Nuro")))
    (should (equal (openclaw--user-name) "El Nuro"))
    (let ((openclaw-user-name "Me"))
      (should (equal (openclaw--user-name) "Me")))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "u1")
       (should (string-match-p "^El Nuro\n\nmessage number 0" (buffer-string)))))
    (openclaw-test--kill-chats)))

(ert-deftest openclaw-test-mode-line-and-usage ()
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "k5")
     (setq openclaw--sessions (list (list :key "k5" :model "m" :modelProvider "p"
                                          :totalTokens 50 :contextTokens 200
                                          :totalTokensFresh nil)))
     (should (equal (openclaw--context-usage) "~25%%"))
     (let ((openclaw--models nil))
       (should (string-match-p "p/m ~25%%" (openclaw--mode-line))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-mode-line-model-name ()
  "The mode line names the model as the gateway does, e.g. the machine."
  (let ((openclaw--models '((:provider "claude-remote" :id "dev-core"
                             :name "Claude Code (dev-core)")
                            (:provider "deepseek" :id "v4" :name "DeepSeek V4"))))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "m1")
       ;; claude-remote reports itself as the active model; the
       ;; session's chosen model (the machine) is shown instead.
       (setq openclaw--sessions
             (list (list :key "m1" :modelProvider "claude-remote" :model "dev-core"
                         :activeModelProvider "claude-remote" :activeModel "claude-remote")))
       (should (equal (openclaw--session-model) "Claude Code (dev-core)"))
       (setq openclaw--live-model '("claude-remote" . "claude-remote"))
       (should (equal (openclaw--session-model) "Claude Code (dev-core)"))
       ;; A run's model wins; unknown models show as provider/model.
       (setq openclaw--live-model '("deepseek" . "v4"))
       (should (equal (openclaw--session-model) "DeepSeek V4"))
       (setq openclaw--live-model '("other" . "x"))
       (should (equal (openclaw--session-model) "other/x"))
       ;; A model named like its provider is still shown if it's all there is.
       (setq openclaw--live-model nil
             openclaw--sessions (list (list :key "m1" :modelProvider "solo" :model "solo")))
       (should (equal (openclaw--session-model) "solo/solo"))))
    (openclaw-test--kill-chats)))

(ert-deftest openclaw-test-mode-line-permission-mode ()
  "The mode line shows the session's permission mode, else the agent's default."
  (let ((openclaw--agents '(:defaultId "a" :agents ((:id "a" :defaultPermissionMode "full")))))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "pm")
       (should (string-match-p "  Full Access" (openclaw--mode-line)))
       (setq openclaw--sessions (list (list :key "pm" :permissionMode "read-only")))
       (should (equal (openclaw--permission-mode) "Read Only"))
       (let ((openclaw--agents nil))
         (setq openclaw--sessions (list (list :key "pm")))
         (should-not (openclaw--permission-mode)))))
    (openclaw-test--kill-chats)))

(ert-deftest openclaw-test-set-permission ()
  "C-c C-r patches the mode; \"agent default\" clears it."
  (let ((openclaw--agents '(:defaultId "a" :agents ((:id "a" :defaultPermissionMode "full")))))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "sp")
       (should (eq (key-binding (kbd "C-c C-r")) 'openclaw-chat-set-permission))
       (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Guarded"))
                 ((symbol-function 'openclaw-sessions-refresh) #'ignore))
         (openclaw-chat-set-permission)
         (should (equal (openclaw-test--params "sessions.patch")
                        '(:key "sp" :permissionMode "guarded")))
         (openclaw-test--reply "sessions.patch" nil)
         (should (equal (openclaw--permission-mode) "Guarded")))
       (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "agent default"))
                 ((symbol-function 'openclaw-sessions-refresh) #'ignore))
         (openclaw-chat-set-permission)
         (should (equal (openclaw-test--params "sessions.patch")
                        '(:key "sp" :permissionMode :null)))
         (openclaw-test--reply "sessions.patch" nil)
         (should (equal (openclaw--permission-mode) "Full Access")))))
    (openclaw-test--kill-chats)))

(ert-deftest openclaw-test-command-completion ()
  "Slash commands from commands.list complete at the start of the input."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "cmd")
     (should (equal (plist-get (openclaw-test--params "commands.list") :sessionKey) "cmd"))
     (openclaw-test--reply "commands.list"
                           '(:commands ((:textAliases ("/compact") :description "Compact")
                                        (:textAliases ("/think" "/t") :description "Think"))))
     (goto-char (point-max))
     (insert "/co")
     (let ((capf (openclaw--command-capf)))
       (should (equal (all-completions "/co" (nth 2 capf)) '("/compact")))
       (should (string-match-p "Think" (funcall (plist-get (nthcdr 3 capf) :annotation-function) "/t"))))
     ;; Only as the first word of the message.
     (insert " /t")
     (should-not (openclaw--command-capf))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-message-navigation ()
  "C-<up>/C-<down> move between the messages you sent."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "nav") ; you sent the even ones
     (should (eq (key-binding (kbd "C-<up>")) 'openclaw-chat-previous-message))
     (should (eq (key-binding (kbd "C-<down>")) 'openclaw-chat-next-message))
     (cl-flet ((here () (buffer-substring-no-properties (point) (line-end-position 3))))
       (goto-char (point-max))
       (insert "draft")
       ;; From the input: the last message you sent.
       (openclaw-chat-previous-message)
       (should (equal (here) "You\n\nmessage number 58 with some text"))
       (openclaw-chat-previous-message)
       (should (equal (here) "You\n\nmessage number 56 with some text"))
       ;; From inside a message's text.
       (forward-line 1) (forward-char 5)
       (openclaw-chat-previous-message)
       (should (equal (here) "You\n\nmessage number 56 with some text"))
       (forward-line 1) (forward-char 5)
       (openclaw-chat-next-message)
       (should (equal (here) "You\n\nmessage number 58 with some text"))
       ;; Past the last one: back to the input.
       (openclaw-chat-next-message)
       (should (= (point) (point-max)))
       ;; Top edge.
       (goto-char (point-min))
       (should (equal (here) "You\n\nmessage number 0 with some text"))
       (should-error (openclaw-chat-previous-message) :type 'user-error)
       (openclaw-chat-next-message)
       (should (equal (here) "You\n\nmessage number 2 with some text"))
       (should (string-suffix-p "draft" (buffer-string))))))
  (openclaw-test--kill-chats))

;;;; Markdown formatting

(ert-deftest openclaw-test-fill ()
  (with-temp-buffer
    (setq fill-column 20)
    (insert "one two three four five six seven eight\n\n\n# H\ntext\n```\na  b   c d e f g h i j k l m\n```\n")
    (openclaw--fill-markdown (point-min) (point-max))
    (should (equal (buffer-string)
                   "one two three four\nfive six seven eight\n\n# H\n\ntext\n\n```\na  b   c d e f g h i j k l m\n```\n"))))

(ert-deftest openclaw-test-fill-blank-before-list ()
  "A list right after a paragraph gets a blank line before it, as
headings do; items of one list, nested ones too, stay together."
  (with-temp-buffer
    (setq fill-column 80)
    (insert "what changes is mostly:\n- orb values\n- caps\n  - nested\n1. one\n\nAlready apart:\n\n- x\n")
    (openclaw--fill-markdown (point-min) (point-max))
    (should (equal (buffer-string)
                   "what changes is mostly:\n\n- orb values\n- caps\n  - nested\n1. one\n\nAlready apart:\n\n- x\n"))))

(ert-deftest openclaw-test-fill-hidden-links ()
  "With link markup and URLs hidden, prose fills to the width shown:
\"[one source](URL)\" is drawn as \"one source∞\"."
  (let ((text (concat "See [one source](https://example.com/a/very/long/path) and "
                      "[two](https://example.com/b/long/url_(x)) for more words here.")))
    (with-temp-buffer
      ;; As the chat's own settings: the URL hiding is buffer-local.
      (setq fill-column 40 buffer-invisibility-spec '(markdown-markup t))
      (setq-local markdown-hide-urls t)
      (should (equal (split-string (openclaw--format text) "\n" t)
                     '("See [one source](https://example.com/a/very/long/path) and [two](https://example.com/b/long/url_(x)) for more words"
                       "here."))))
    ;; Shown in full, links count in full.
    (with-temp-buffer
      (setq fill-column 40 buffer-invisibility-spec '(t))
      (setq-local markdown-hide-urls nil)
      (should (equal (car (split-string (openclaw--format text) "\n" t))
                     "See"))))
  ;; A link is never split: markdown-mode may then not recognize it
  ;; and show its markup.
  (with-temp-buffer
    (setq fill-column 30 buffer-invisibility-spec '(t))
    (setq-local markdown-hide-urls nil)
    (should (equal (split-string (openclaw--format "aaaa bbbb cccc dddd eeee [ffff gggg hhhh](http://x.y/z) iiii")
                                 "\n" t)
                   '("aaaa bbbb cccc dddd eeee" "[ffff gggg hhhh](http://x.y/z)" "iiii")))))

(ert-deftest openclaw-test-fill-blockquote ()
  "A blockquote is filled inside its > markers: its paragraphs, blank quote
lines and list items stay apart, and wrapped lines keep the marker."
  (with-temp-buffer
    (setq fill-column 30)
    (insert "Intro:\n\n"
            "> First paragraph of the quote that is long enough to wrap.\n"
            ">\n"
            "> A list:\n"
            "> - one\n"
            "> - two\n"
            ">\n"
            "> Last.\n"
            "\nAfter.\n")
    (openclaw--fill-markdown (point-min) (point-max))
    (should (equal (buffer-string)
                   (concat "Intro:\n\n"
                           "> First paragraph of the quote\n"
                           "> that is long enough to wrap.\n"
                           ">\n"
                           "> A list:\n"
                           ">\n"
                           "> - one\n"
                           "> - two\n"
                           ">\n"
                           "> Last.\n"
                           "\nAfter.\n")))))

(ert-deftest openclaw-test-fill-code-block-spacing ()
  "A code block gets a blank line before and after if it has none."
  (with-temp-buffer
    (setq fill-column 40)
    (insert "**1. helper**\n```clojure\n(defn f [])\n```\nIt lives here.\n\n```\nx\n```\n\nend\n")
    (openclaw--fill-markdown (point-min) (point-max))
    (should (equal (buffer-string)
                   "**1. helper**\n\n```clojure\n(defn f [])\n```\n\nIt lives here.\n\n```\nx\n```\n\nend\n"))))

(ert-deftest openclaw-test-fill-long-heading ()
  "A heading longer than the fill column is split into same-level headings,
so it isn't left wider than the text (and centered off it)."
  (with-temp-buffer
    (setq fill-column 40)
    (insert "## So: yes, if the question is \"will it be colorful\" — fixed and measured.\ntext\n")
    (openclaw--fill-markdown (point-min) (point-max))
    (should (equal (buffer-string)
                   "## So: yes, if the question is \"will it\n## be colorful\" — fixed and measured.\n\ntext\n"))))

(ert-deftest openclaw-test-tilde-fences ()
  "~~~ fences are code like ``` ones: not filled, balanced, nestable."
  (let ((fill-column 40))
    ;; Filling keeps fence lines on their own.
    (with-temp-buffer
      (insert "~~~~\nsome thinking text that is long enough to be filled at forty\n\nmore text\n~~~~\nafter\n")
      (openclaw--fill-markdown (point-min) (point-max))
      (should (string-prefix-p "~~~~\nsome thinking text that is long enough to be filled at forty\n"
                               (buffer-string)))
      (should (string-match-p "^~~~~\n\nafter" (buffer-string))))
    ;; A ``` inside ~~~~ (or the other way round) doesn't toggle code.
    (should (equal (openclaw--close-fences "```\n~~~~\nx\n```") "```\n~~~~\nx\n```"))
    (should (equal (openclaw--close-fences "~~~~\n```\nx\n~~~~") "~~~~\n```\nx\n~~~~"))
    ;; Unclosed fences are closed with their own kind.
    ;; A fence with an info string can't close a block: it's code.
    (should (equal (openclaw--close-fences "```\n```clojure\nx\n```") "```\n```clojure\nx\n```"))
    (should (equal (openclaw--close-fences "```\n```clojure") "```\n```clojure\n```"))
    (with-temp-buffer
      (insert "```\na\n```clojure\n(defn f [])\n```\n")
      (openclaw--fill-markdown (point-min) (point-max))
      (should (equal (buffer-string) "```\na\n```clojure\n(defn f [])\n```\n")))
    (should (equal (openclaw--close-fences "~~~~\nx") "~~~~\nx\n~~~~"))
    (should (equal (openclaw--close-fences "a\n```py\nx") "a\n```py\nx\n```"))))

(ert-deftest openclaw-test-visible-width ()
  "The visible width of table cells matches markdown-mode's."
  (dolist (hide '(nil t))
    (with-temp-buffer
      (gfm-mode)
      (markdown-toggle-markup-hiding (if hide 1 -1))
      (insert "| **bold** | `code` | plain ç |\n|---|---|---|\n")
      (font-lock-ensure)
      (let ((cells (openclaw--table-cells
                    (point-min) (save-excursion (goto-char (point-min)) (line-end-position)))))
        (should (= 3 (length cells)))
        (dolist (cell cells)
          (should (= (openclaw--visible-width cell) (markdown--string-width cell))))
        (should (= (openclaw--visible-width (car cells)) (if hide 4 8)))))))

(ert-deftest openclaw-test-visible-width-emoji ()
  "A narrow character made an emoji by U+FE0F is two columns in a GUI and
one in a terminal, as each draws it."
  (cl-letf (((symbol-function 'display-graphic-p) #'always))
    (should (= (openclaw--visible-width "☁️ dry") 6))   ; U+2601 U+FE0F
    (should (= (openclaw--visible-width "⛅ dry") 6))    ; wide on its own
    (should (= (openclaw--visible-width "⛅️ dry") 6))   ; wide, with U+FE0F
    (should (= (openclaw--visible-width "plain") 5)))
  (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
    (should (= (openclaw--visible-width "☁️ dry") 5))
    (should (= (openclaw--visible-width "⛅ dry") 6))))

(ert-deftest openclaw-test-align-indented-table ()
  "A table indented as code (e.g. in a list item) is measured as the table
it becomes once aligned flush left, with its markup hidden."
  (with-temp-buffer
    (gfm-mode)
    (markdown-toggle-markup-hiding 1)
    (insert "     | At point | Diff |\n     |---|---|\n     | unstaged | `git diff` |\n     | a range | that range |\n")
    (openclaw--align-tables)
    (font-lock-ensure)
    (goto-char (point-min))
    (let (ends)
      (while (not (eobp))
        (end-of-line)
        (push (cl-loop for p from (line-beginning-position) below (point)
                       count (not (invisible-p p)))
              ends)
        (forward-line 1))
      (should (= 1 (length (delete-dups ends)))))))

(ert-deftest openclaw-test-visible-width-links ()
  "With markup hidden, link URLs don't count, even split from their text."
  (let ((buffer-invisibility-spec '(markdown-markup t)))
    (should (= (openclaw--visible-width "- [a b](http://x.y/z_(1))") 5))
    (should (= (openclaw--visible-width "  Community)](https://dev.to/x)") 12)))
  (let ((buffer-invisibility-spec '(t)))
    (should (= (openclaw--visible-width "[a](u)") 6))))

;;;; Streaming and turn updates

(ert-deftest openclaw-test-stream ()
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "k3")
     (insert "draft")
     (openclaw--chat-on-event "agent" '(:sessionKey "k3" :stream "lifecycle" :data (:phase "start")))
     (should openclaw--busy)
     (openclaw--chat-on-event "agent" '(:sessionKey "k3" :stream "thinking" :data (:delta "pondering")))
     (openclaw--chat-on-event "agent" '(:sessionKey "k3" :stream "assistant" :data (:delta "Hello ")))
     (openclaw--chat-on-event "agent" '(:sessionKey "k3" :stream "assistant" :data (:delta "world")))
     (should (string-match-p "Hello world\n" (buffer-string)))
     (should (string-suffix-p "draft" (buffer-string)))
     (openclaw--chat-on-event "agent" '(:sessionKey "k3" :stream "lifecycle" :data (:phase "end")))
     (should-not openclaw--busy)
     (should (openclaw-test--request "chat.history"))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-stream-header-blank-line ()
  "One blank line after the header, even if the reply starts with newlines."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "hb")
     (openclaw--chat-on-event "agent" '(:sessionKey "hb" :stream "assistant" :data (:delta "\n\nHello")))
     (should (string-match-p "openclaw\n\nHello\n" (buffer-string)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-split-reading-and-typing ()
  "With the chat in two windows, one reading back and one at the prompt,
a reply keeps the first in place and the second at the end, whichever
is selected."
  (dolist (select-reader '(nil t))
    (openclaw-test--with-gateway
     (save-window-excursion
       (delete-other-windows)
       (switch-to-buffer (openclaw-test--open-chat "sp"))
       (setq openclaw--history-cursor "c1")
       (let* ((typer (selected-window))
              (reader (split-window-below))
              (reading (progn (goto-char (point-min))
                              (search-forward "message number 5 ")
                              (line-beginning-position)))
              (check (lambda (what)
                       (ert-info (what)
                         (should (string-prefix-p
                                  "message number 5 "
                                  (with-selected-window reader
                                    (buffer-substring-no-properties (window-start) (pos-eol)))))
                         (should (= (window-point typer) (point-max)))))))
         (set-window-buffer reader (current-buffer))
         (set-window-start reader reading)
         (set-window-point reader reading)
         (set-window-point typer (point-max))
         (select-window (if select-reader reader typer))
         (openclaw--chat-on-event "agent" '(:sessionKey "sp" :stream "lifecycle" :data (:phase "start")))
         (openclaw--chat-on-event "agent" '(:sessionKey "sp" :stream "assistant" :data (:delta "A reply.")))
         (funcall check "streaming")
         (openclaw--chat-on-event "agent" '(:sessionKey "sp" :stream "lifecycle" :data (:phase "end")))
         (openclaw-test--reply "chat.history"
                               '(:kind "delta" :deltaCursor "c2"
                                 :messages ((:message (:role "assistant" :content "A reply.")))))
         (funcall check "stored reply")
         (openclaw-chat-reload)
         (openclaw-test--reply "chat.history" (list :messages (openclaw-test--messages 62)))
         (funcall check "reload")))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-editing-draft-while-streaming ()
  "Editing inside the draft while a reply streams or the transcript is
reloaded, point stays where it is, in every window."
  (openclaw-test--with-gateway
   (save-window-excursion
     (delete-other-windows)
     (switch-to-buffer (openclaw-test--open-chat "ed"))
     (setq openclaw--history-cursor "c1")
     (let ((other (split-window-below))
           (draft "fix the tpyo here"))
       (goto-char (point-max))
       (insert draft)
       (search-backward "tpyo")
       (set-window-point other (+ openclaw--input-marker 4))
       (let ((offset (- (point) openclaw--input-marker))
             (check (lambda (what)
                      (ert-info (what)
                        (should (equal (buffer-substring-no-properties
                                        openclaw--input-marker (point-max))
                                       draft))
                        (should (= (- (point) openclaw--input-marker) 8))
                        (should (= (- (window-point other) openclaw--input-marker) 4))))))
         (should (= offset 8))
         (openclaw--chat-on-event "agent" '(:sessionKey "ed" :stream "lifecycle" :data (:phase "start")))
         (openclaw--chat-on-event "agent" '(:sessionKey "ed" :stream "thinking" :data (:delta "Hmm.")))
         (funcall check "thinking")
         (openclaw--chat-on-event "agent" '(:sessionKey "ed" :stream "assistant" :data (:delta "A reply.")))
         (funcall check "reply")
         (openclaw--chat-on-event "agent" '(:sessionKey "ed" :stream "lifecycle" :data (:phase "end")))
         (openclaw-test--reply "chat.history"
                               '(:kind "delta" :deltaCursor "c2"
                                 :messages ((:message (:role "assistant" :content "A reply.")))))
         (funcall check "stored reply")
         (openclaw-chat-reload)
         (openclaw-test--reply "chat.history" (list :messages (openclaw-test--messages 62)))
         (funcall check "reload")))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-open-in-second-window ()
  "Opening a chat already shown elsewhere, or jumping to its input, moves
only the selected window to the end."
  (openclaw-test--with-gateway
   (save-window-excursion
     (delete-other-windows)
     (switch-to-buffer (openclaw-test--open-chat "ow"))
     (let* ((reader (selected-window))
            (other (split-window-below))
            (reading (progn (goto-char (point-min))
                            (search-forward "message number 5 ")
                            (line-beginning-position))))
       (set-window-start reader reading)
       (set-window-point reader reading)
       (select-window other)
       (switch-to-buffer "*scratch*")
       (openclaw-chat "ow")
       (should (= (window-point other) (point-max)))
       (should (= (window-start reader) reading))
       (should (= (window-point reader) reading))
       (goto-char (point-min))
       (openclaw-chat-return)
       (should (= (window-point other) (point-max)))
       (should (= (window-start reader) reading))
       (should (= (window-point reader) reading)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-stream-keeps-reading-place ()
  "Reading back inside the reply being streamed, the window doesn't jump
as the reply is refilled, nor when the stored messages replace it."
  (openclaw-test--with-gateway
   (save-window-excursion
     (delete-other-windows)
     (switch-to-buffer (openclaw-test--open-chat "rp"))
     (setq openclaw--history-cursor "c1")
     (let ((reply (mapconcat (lambda (i) (format "Paragraph %d of the streaming reply, long enough to wrap when filled to eighty columns." i))
                             (number-sequence 1 30) "\n\n"))
           (top (lambda () (save-excursion (goto-char (window-start))
                                           (buffer-substring-no-properties (point) (line-end-position))))))
       (openclaw--chat-on-event "agent" '(:sessionKey "rp" :stream "lifecycle" :data (:phase "start")))
       (openclaw--chat-on-event "agent" (list :sessionKey "rp" :stream "assistant" :data (list :delta reply)))
       (goto-char (point-min))
       (search-forward "Paragraph 5 ")
       (set-window-start nil (line-beginning-position) t)
       (let ((line (funcall top)))
         (should (string-prefix-p "Paragraph 5 " line))
         (dotimes (i 5)
           (openclaw--chat-on-event "agent" (list :sessionKey "rp" :stream "assistant"
                                                  :data (list :delta (format " more %d" i)))))
         (should (equal (funcall top) line))
         (should (string-prefix-p "Paragraph 5 " (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
         ;; The run ends: the draft is replaced by the stored reply.
         (openclaw--chat-on-event "agent" '(:sessionKey "rp" :stream "lifecycle" :data (:phase "end")))
         (openclaw-test--reply "chat.history"
                               (list :kind "delta" :deltaCursor "c2"
                                     :messages (list (list :message (list :role "assistant" :content (list (list :type "text" :text reply)))))))
         (should (equal (funcall top) line))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-stream-after-reload ()
  "Thinking keeps streaming after a reload (e.g. on reconnect) mid-block."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "k6")
     (openclaw--chat-on-event "agent" '(:sessionKey "k6" :stream "thinking" :data (:delta "one")))
     (openclaw-chat-reload)
     (openclaw-test--reply "chat.history" (list :messages (openclaw-test--messages 60)))
     (openclaw--chat-on-event "agent" '(:sessionKey "k6" :stream "thinking" :data (:delta "two")))
     (openclaw--chat-on-event "agent" '(:sessionKey "k6" :stream "thinking" :data (:delta " three")))
     (should (string-match-p "two three" (buffer-string)))
     (should (overlay-buffer openclaw--live-fold))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-thinking-label ()
  "A thinking header names its first sentence, cut to one line."
  (with-temp-buffer
    (setq fill-column 40)
    (should (equal (openclaw--thinking-label "I'm checking x.  Then y.") "Thinking: I'm checking x."))
    (should (equal (openclaw--thinking-label "**Planning the fix**\n\nFirst.") "Thinking: Planning the fix"))
    (should (equal (openclaw--thinking-label "") "Thinking"))
    (should (equal (openclaw--thinking-label "no end yet" t) "Thinking"))
    ;; With the "▶ " before it, the header fits in `fill-column'.
    (let ((long (openclaw--thinking-label (make-string 100 ?a))))
      (should (= (string-width long) 38))
      (should (string-suffix-p "…" long)))))

(defun openclaw-test--thinking-body ()
  "Lines of the first thinking block's body, without its fences."
  (save-excursion
    (goto-char (point-min))
    (search-forward "Thinking")
    (forward-line 2)
    (let ((beg (point))
          ;; A streamed block has no closing fence yet.
          (end (if (search-forward "~~~~" openclaw--live-marker t)
                   (line-beginning-position)
                 openclaw--live-marker)))
      (split-string (buffer-substring-no-properties beg end) "\n" t))))

(ert-deftest openclaw-test-thinking-paragraph ()
  "Stored thinking: a blank line under the header, then filled text."
  (let ((text (mapconcat #'identity (make-list 8 "This is a long line of thinking.") " ")))
    (openclaw-test--with-gateway
     (with-current-buffer
         (openclaw-test--open-chat
          "th" (list (list :role "assistant" :content (list (list :type "thinking" :thinking text)))))
       (goto-char (point-min))
       (should (search-forward "Thinking: This is a long line of thinking.\n~~~~\n\nThis" nil t))
       (let ((lines (openclaw-test--thinking-body)))
         (should (> (length lines) 1))
         (should (cl-every (lambda (l) (<= (string-width l) fill-column)) lines))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-thinking-live ()
  "Streamed thinking: header named once its first sentence is in, body filled."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "tl")
     (cl-flet ((delta (d) (openclaw--chat-on-event
                           "agent" `(:sessionKey "tl" :stream "thinking" :data (:delta ,d)))))
       (delta "I'm checking")
       (should (string-match-p "^Thinking$" (buffer-string)))
       (delta " the code. ")
       (dotimes (_ 8) (delta "This is a long line of thinking. "))
       (should (string-match-p "^Thinking: I'm checking the code\\.$" (buffer-string)))
       ;; Still read-only and its header still toggles the body.
       (goto-char (point-min))
       (search-forward "Thinking: ")
       (should (get-text-property (point) 'read-only))
       (openclaw-chat-toggle-fold)
       (should-not (overlay-get openclaw--live-fold 'invisible))
       (let ((lines (openclaw-test--thinking-body)))
         (should (string-prefix-p "I'm checking the code. This is" (car lines)))
         (should (cl-every (lambda (l) (<= (string-width l) fill-column)) lines))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-stream-split-list ()
  "Streaming formats the whole reply so far, so chunk splits don't merge lines."
  (openclaw-test--with-gateway
   (let ((reply (concat "## Section 3\n"
                        (mapconcat #'identity
                                   (make-list 3 "This is a long sentence of prose that will need filling.")
                                   " ")
                        "\n\n- item one with `code` and **bold** text that goes on for a while\n- item two\n- item three\n")))
     (with-current-buffer (openclaw-test--open-chat "p1")
       (cl-loop for i from 0 below (length reply) by 7
                do (openclaw--chat-on-event
                    "agent" `(:sessionKey "p1" :stream "assistant"
                              :data (:delta ,(substring reply i (min (length reply) (+ i 7)))))))
       (should (string-match-p "for a while\n- item two\n- item three" (buffer-string))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-delta-update ()
  "After a run only the new messages replace the draft, matching a full render."
  (openclaw-test--with-gateway
   (let* ((old (append (openclaw-test--turn 1) (openclaw-test--turn 2)))
          (new (openclaw-test--turn 3))
          expected)
     (setq openclaw--sessions (list (list :key "d1" :displayName "d1")))
     (openclaw-chat "d1")
     (openclaw-test--reply "chat.history" (list :messages old :deltaCursor "c1"))
     (with-current-buffer (openclaw--chat-buffer "d1")
       (openclaw--chat-render (append old new))
       (setq expected (buffer-string))
       (openclaw--chat-render old)
       (setq openclaw--history-cursor "c1")
       (insert "question 3")
       (openclaw-chat-send)
       (dolist (ev '((:stream "lifecycle" :data (:phase "start"))
                     (:stream "thinking" :data (:delta "hm"))
                     (:stream "tool" :data (:phase "start" :name "exec" :args (:command "ls")))
                     (:stream "assistant" :data (:delta "| a | b |\n|--|--|\n| **x** | 3 |\n\nAnswer"))
                     (:stream "lifecycle" :data (:phase "end"))))
         (openclaw--chat-on-event "agent" (append '(:sessionKey "d1") ev)))
       (should (equal (plist-get (openclaw-test--params "chat.history") :cursor) "c1"))
       (openclaw-test--reply "chat.history"
                             (list :kind "delta" :deltaCursor "c2"
                                   :messages (mapcar (lambda (m) (list :message m)) new)))
       (should (equal openclaw--history-cursor "c2"))
       (should-not openclaw--turn-start)
       (should (equal (substring-no-properties (buffer-string))
                      (substring-no-properties expected)))
       ;; Folds still work: 3 turns, each with thinking and a tool call.
       (should (= 6 (cl-count-if (lambda (o) (overlay-get o 'openclaw-body))
                                 (overlays-in (point-min) (point-max)))))
       (should (= (point) (point-max))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-message-outside-run ()
  "A message added without a run here (e.g. a reminder) is fetched and shown."
  (openclaw-test--with-gateway
   (let ((old (openclaw-test--turn 1)))
     (setq openclaw--sessions (list (list :key "m1" :displayName "m1")))
     (openclaw-chat "m1")
     (openclaw-test--reply "chat.history" (list :messages old :deltaCursor "c1"))
     (with-current-buffer (openclaw--chat-buffer "m1")
       (setq openclaw-test--requests nil)
       ;; During a run: left for the end of the run.
       (setq openclaw--busy t)
       (openclaw--chat-on-message "session.message" '(:sessionKey "m1"))
       (should-not (openclaw-test--request "chat.history"))
       (setq openclaw--busy nil)
       ;; Other sessions are ignored.
       (openclaw--chat-on-message "session.message" '(:sessionKey "other"))
       (should-not (openclaw-test--request "chat.history"))
       (openclaw--chat-on-message "session.message" '(:sessionKey "m1"))
       (should (equal (plist-get (openclaw-test--params "chat.history") :cursor) "c1"))
       (openclaw-test--reply "chat.history"
                             '(:kind "delta" :deltaCursor "c2"
                               :messages ((:message (:role "assistant"
                                                     :content ((:type "text" :text "Reminder: stretch")))))))
       (should (string-match-p "Reminder: stretch" (buffer-string)))
       (should (equal openclaw--history-cursor "c2")))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-delta-reset-reloads ()
  "A stale cursor (\"reset\") reloads the whole transcript."
  (openclaw-test--with-gateway
   (setq openclaw--sessions (list (list :key "d2" :displayName "d2")))
   (openclaw-chat "d2")
   (openclaw-test--reply "chat.history" (list :messages (openclaw-test--turn 1) :deltaCursor "c1"))
   (with-current-buffer (openclaw--chat-buffer "d2")
     (openclaw--chat-update)
     (openclaw-test--reply "chat.history" (list :kind "reset" :messages nil))
     (let ((req (openclaw-test--request "chat.history")))
       (should req)
       (should-not (plist-get (nth 1 req) :cursor)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-delta-stale-refetches ()
  "An update overtaken by another fetches again from the newer cursor."
  (openclaw-test--with-gateway
   (setq openclaw--sessions (list (list :key "d3" :displayName "d3")))
   (openclaw-chat "d3")
   (openclaw-test--reply "chat.history" (list :messages (openclaw-test--turn 1) :deltaCursor "c1"))
   (with-current-buffer (openclaw--chat-buffer "d3")
     (openclaw--chat-update)
     (setq openclaw--history-cursor "c9")
     (openclaw-test--reply "chat.history" (list :kind "delta" :deltaCursor "c2" :messages nil))
     (should (equal (plist-get (openclaw-test--params "chat.history") :cursor) "c9"))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-no-pin-while-mouse-down ()
  "Pressing on the prompt doesn't scroll it to the bottom until release:
the release would land on other text and select up to it as a drag."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "pin")
     (save-window-excursion
       (set-window-buffer nil (current-buffer))
       (goto-char (point-max))
       (let (recentered)
         (cl-letf (((symbol-function 'recenter) (lambda (&rest _) (setq recentered t))))
           (let ((last-input-event (list 'down-mouse-1 (posn-at-point))))
             (openclaw--pin-bottom))
           (should-not recentered)
           (let ((last-input-event (list 'mouse-1 (posn-at-point))))
             (openclaw--pin-bottom))
           (should recentered))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-gap-before-prompt ()
  "A blank line separates the transcript from the prompt while streaming too."
  (let ((openclaw-center-messages nil))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "g1")
       (cl-flet ((shown-gap ()
                   ;; Newlines between the last text and the prompt, as displayed.
                   (let ((pad (and openclaw--gap-overlay (overlay-buffer openclaw--gap-overlay)
                                   (overlay-get openclaw--gap-overlay 'before-string))))
                     (save-excursion
                       (goto-char openclaw--live-marker)
                       (+ (length pad) 1 (- (point) (progn (skip-chars-backward "\n") (point))))))))
         (let ((rendered (shown-gap)))
           (insert "question")
           (openclaw-chat-send)
           (should (= (shown-gap) rendered))
           (openclaw--chat-on-event "agent" '(:sessionKey "g1" :stream "thinking" :data (:delta "pondering")))
           (should (= (shown-gap) rendered))
           (openclaw--chat-on-event "agent" '(:sessionKey "g1" :stream "tool" :data (:phase "start" :name "exec" :args (:command "ls"))))
           (should (= (shown-gap) rendered))
           (openclaw--chat-on-event "agent" '(:sessionKey "g1" :stream "assistant" :data (:delta "Hello world")))
           (should (= (shown-gap) rendered))
           (openclaw--chat-on-event "agent" '(:sessionKey "g1" :stream "lifecycle" :data (:phase "end")))
           (openclaw-test--reply "chat.history"
                                 (list :messages (append (openclaw-test--messages 60)
                                                         '((:role "user" :content "question")
                                                           (:role "assistant" :content "Hello world")))))
           (should (= (shown-gap) rendered))))))
    (openclaw-test--kill-chats)))

(ert-deftest openclaw-test-streamed-thinking-with-code ()
  "Streamed thinking holding code and paragraphs still ends before the reply.
Markdown scans the fold's opening fence before the closing one is
streamed, then rescans only from the blank line before that, where the
closing fence looked like an opening one."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "tc" (openclaw-test--messages 2))
     (dolist (d '("So:\n" "```python\nx = 1\n```\n" "\nThen more.\n" "done"))
       (openclaw--chat-on-event "agent" `(:sessionKey "tc" :stream "thinking" :data (:delta ,d)))
       ;; As redisplay does after each event.
       (syntax-propertize (point-max)))
     (openclaw--chat-on-event "agent" '(:sessionKey "tc" :stream "assistant" :data (:delta "Hello")))
     (syntax-propertize (point-max))
     (let ((reply (save-excursion (goto-char (point-max)) (search-backward "Hello"))))
       (should-not (get-text-property reply 'markdown-fenced-code))
       (should (get-text-property (- reply 6) 'markdown-tilde-fence-end)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-session-tool-event ()
  "Tool calls sent as session.tool, to clients other than the run's, show live."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "st")
     (openclaw--chat-on-event "agent" '(:sessionKey "st" :stream "thinking" :data (:delta "hm")))
     (openclaw--chat-on-event "session.tool" '(:sessionKey "st" :stream "tool" :data (:phase "start" :name "exec" :args (:command "ls"))))
     ;; The thinking block is closed and the tool call follows it.
     (should-not openclaw--live-fold)
     (should (equal openclaw--live-stream "tool"))
     (should (= 2 (cl-count-if (lambda (o) (overlay-get o 'openclaw-body))
                               (overlays-in openclaw--turn-start openclaw--live-marker))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-live-tools-running-only ()
  "Live tool lines show the running calls; each goes when its result arrives."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "lt")
     (setq-local openclaw-tool-min-time 0)
     (cl-flet ((tool (phase id name)
                 (openclaw--chat-on-event
                  "session.tool"
                  `(:sessionKey "lt" :stream "tool"
                    :data (:phase ,phase :toolCallId ,id :name ,name :args (:command "ls")))))
               (shown () (let ((s (buffer-substring openclaw--turn-start openclaw--live-marker)))
                           (list (string-match-p "⚙ one" s) (string-match-p "⚙ two" s)))))
       (openclaw--chat-on-event "agent" '(:sessionKey "lt" :stream "thinking" :data (:delta "hm")))
       (tool "start" "a" "one")
       (tool "start" "b" "two")
       (should (cl-every #'identity (shown)))
       (tool "update" "a" "one")
       (tool "result" "a" "one")
       (should-not (car (shown)))
       (should (cadr (shown)))
       (tool "result" "b" "two")
       (should (equal (shown) '(nil nil)))
       ;; The thinking block stays.
       (should (string-match-p "Thinking"
                               (buffer-substring openclaw--turn-start openclaw--live-marker))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-live-tools-min-time ()
  "A quick tool's line stays `openclaw-tool-min-time' seconds, then goes."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "lm")
     (let ((openclaw-tool-min-time 1) timers)
       (cl-letf (((symbol-function 'run-at-time)
                  (lambda (secs _repeat fn &rest args) (push (list secs fn args) timers))))
         (openclaw--chat-on-event
          "session.tool" '(:sessionKey "lm" :stream "tool"
                           :data (:phase "start" :toolCallId "q" :name "quick" :args (:x 1))))
         (openclaw--chat-on-event
          "session.tool" '(:sessionKey "lm" :stream "tool"
                           :data (:phase "result" :toolCallId "q" :name "quick")))
         (should (string-match-p "⚙ quick" (buffer-substring openclaw--turn-start openclaw--live-marker)))
         (should (= 1 (length timers)))
         (should (< 0 (car (car timers)) 1.01))
         (apply (nth 1 (car timers)) (nth 2 (car timers)))
         (should-not (string-match-p "⚙ quick"
                                     (buffer-substring openclaw--turn-start openclaw--live-marker)))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-chat-subagents ()
  "A chat shows its running subagents above the prompt, until they finish."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "sp")
     (cl-flet ((shown () (buffer-substring-no-properties openclaw--live-marker
                                                         openclaw--input-marker)))
       (let ((openclaw--sessions
              (list (list :key "sp")
                    (list :key "s1" :displayName "Worker" :classification "subagent"
                          :status "running" :spawnedBy "sp")
                    (list :key "s4" :displayName "Helper" :classification "subagent"
                          :status "running" :spawnedBy "sp")
                    (list :key "s2" :displayName "Finished" :classification "subagent"
                          :status "done" :spawnedBy "sp")
                    (list :key "s3" :displayName "Other" :classification "subagent"
                          :status "running" :spawnedBy "elsewhere"))))
         (openclaw--update-subagents)
         ;; One line each, between the transcript and the prompt, with a
         ;; blank line below them.
         (should (string-match-p "\\`● Worker\n● Helper\n\n[^\n]*> \\'" (shown)))
         (should (get-text-property openclaw--live-marker 'read-only))
         ;; Streamed text goes above them.
         (openclaw--chat-on-event "agent" '(:sessionKey "sp" :stream "assistant" :data (:delta "Hi")))
         (should (string-prefix-p "● Worker" (shown)))
         (should (string-match-p "Hi" (buffer-substring (point-min) openclaw--live-marker)))
         ;; Kept across a reload.
         (openclaw-chat-reload)
         (openclaw-test--reply "chat.history" (list :messages nil))
         ;; An empty transcript has no blank line of its own above them.
         (should (string-match-p "\\`\n?● Worker" (shown))))
       (let ((openclaw--sessions (list (list :key "sp"))))
         (openclaw--update-subagents)
         (should-not (string-match-p "Worker" (buffer-string)))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-chat-subagents-after-fold ()
  "A blank line shows between a collapsed block and the subagents."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "sf")
     (openclaw--chat-on-event "agent" '(:sessionKey "sf" :stream "thinking" :data (:delta "Hmm.")))
     (openclaw--chat-on-event "agent" '(:sessionKey "sf" :stream "tool"
                                        :data (:phase "start" :toolCallId "t" :name "exec"
                                               :args (:title "Run"))))
     (let ((openclaw--sessions
            (list (list :key "s1" :displayName "Worker" :classification "subagent"
                        :status "running" :spawnedBy "sf"))))
       (openclaw--show-subagents)
       ;; The text as shown, the collapsed blocks' bodies left out.
       (let ((s ""))
         (dolist (i (number-sequence (point-min) (1- openclaw--input-marker)))
           (unless (invisible-p i) (setq s (concat s (string (char-after i))))))
         (should (string-match-p "Terminal: Run\n\n● Worker\n\n" s))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-chat-open-subagent ()
  "RET or a click on a subagent's line opens its chat."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "so")
     (let ((openclaw--sessions
            (list (list :key "so")
                  (list :key "s1" :displayName "Worker" :classification "subagent"
                        :status "running" :spawnedBy "so")
                  (list :key "s2" :displayName "Helper" :classification "subagent"
                        :status "running" :spawnedBy "so")))
           opened)
       (cl-letf (((symbol-function 'openclaw-chat) (lambda (key) (setq opened key))))
         (openclaw--show-subagents)
         ;; Where the arrow keys leave the cursor: the start of the line.
         (goto-char (point-min))
         (search-forward "Worker")
         (forward-line 0)
         ;; The map Emacs uses at point, as `get-pos-property' finds it.
         (let ((map (or (get-pos-property (point) 'local-map)
                        (get-pos-property (point) 'keymap))))
           (should (keymapp map))
           (should (eq (lookup-key map (kbd "RET")) #'openclaw-chat-open-subagent))
           (should (eq (lookup-key map [mouse-1]) #'openclaw-chat-open-subagent))
           ;; Other chat keys still work there.
           (should (eq (lookup-key map (kbd "C-c C-g")) #'openclaw-chat-reload)))
         (forward-line 1)
         (openclaw-chat-open-subagent)
         (should (equal opened "s2"))))))
  (openclaw-test--kill-chats))

;;;; Sending

(ert-deftest openclaw-test-send ()
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "k4")
     (insert "question")
     (openclaw-chat-send)
     (should openclaw--busy)
     (should (equal (plist-get (openclaw-test--params "chat.send") :message) "question"))
     (should (= openclaw--input-marker (point-max)))
     (should (string-match-p "You\n\nquestion" (buffer-string)))
     (openclaw--set-busy nil)))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-send-fills-draft ()
  "A long message is filled in the draft, as in the stored message."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "fd")
     (let ((text (mapconcat #'identity (make-list 20 "pasted words") " ")))
       (insert text)
       (openclaw-chat-send)
       ;; Sent as typed, shown filled.
       (should (equal (plist-get (openclaw-test--params "chat.send") :message) text))
       (goto-char (point-min))
       (search-forward "pasted words")
       (should (<= (- (line-end-position) (line-beginning-position)) fill-column))
       (should (string-match-p "pasted words\npasted" (buffer-string))))
     (openclaw--set-busy nil)))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-yank-fills-like-typing ()
  "With auto-fill on, yanked long lines are broken as typed ones would be;
short lines, line breaks and code are kept."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "yk")
     (let* ((long (mapconcat #'identity (make-list 20 "pasted words") " "))
            (code (concat "```\n" long "\n```"))
            (text (concat long "\nshort line\n\n" code "\n    " long)))
       ;; Without auto-fill: as is.
       (auto-fill-mode -1)
       (goto-char (point-max))
       (kill-new text)
       (yank)
       (should (string-suffix-p text (buffer-string)))
       (delete-region openclaw--input-marker (point-max))
       ;; With auto-fill: only the prose line is broken, to fit after the prompt.
       (auto-fill-mode 1)
       (yank)
       (let ((input (buffer-substring-no-properties openclaw--input-marker (point-max))))
         (should (string-match-p "\nshort line\n\n```\n" input))
         (should (string-search code input))
         (should (string-suffix-p (concat "\n    " long) input))
         (should (equal (replace-regexp-in-string "\n" " " (substring input 0 (string-search "\nshort" input)))
                        long)))
       (goto-char openclaw--input-marker)
       (should (<= (- (line-end-position) (line-beginning-position)) fill-column))
       (auto-fill-mode -1))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-yank-transcript-text ()
  "Text copied from the transcript is read-only there; pasting and filling
it into the input still works, and the result can be edited."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "yr")
     (let ((long (propertize (mapconcat #'identity (make-list 20 "copied words") " ")
                             'read-only t)))
       (auto-fill-mode 1)
       (goto-char (point-max))
       (kill-new long)
       (yank)
       (should (string-search "\n" (buffer-substring openclaw--input-marker (point-max))))
       (insert " more")
       (goto-char openclaw--input-marker)
       (insert "edited ")
       (should (string-prefix-p "edited copied"
                                (buffer-substring openclaw--input-marker (point-max))))
       (auto-fill-mode -1))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-send-while-disconnected ()
  "A refused send keeps the text and leaves no busy state."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "rc")
     (insert "hello there")
     (let ((openclaw-test--connected nil))
       (should-error (openclaw-chat-send) :type 'user-error))
     (should-not openclaw--busy)
     (should (string-suffix-p "hello there" (buffer-string)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-send-failure-restores-text ()
  "No answer drops the connection; the failed send puts the text back."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "sf")
     (let ((timer-fn nil) (dropped 0))
       (insert "important question")
       (cl-letf (((symbol-function 'run-with-timer)
                  ;; Catch the send timeout, not other timers.
                  (lambda (secs _repeat fn &rest _) (when (eql secs 15) (setq timer-fn fn)) 'timer))
                 ((symbol-function 'openclaw--drop-connection) (lambda () (cl-incf dropped))))
         (openclaw-chat-send)
         (should openclaw--busy)
         (should (= openclaw--input-marker (point-max)))
         ;; No answer within the timeout: the connection is dropped.
         (let ((openclaw--pending (make-hash-table :test #'equal)))
           (puthash "1" #'ignore openclaw--pending)
           (funcall timer-fn))
         (should (= dropped 1))
         ;; Answered: nothing happens.
         (funcall timer-fn)
         (should (= dropped 1)))
       ;; A gateway error puts the text back, and there is no reload
       ;; while disconnected.
       (let ((cb (nth 2 (openclaw-test--request "chat.send")))
             (openclaw-test--connected nil))
         (setq openclaw-test--requests nil)
         (funcall cb nil '(:code "INVALID_REQUEST" :message "nope"))
         (should-not openclaw--busy)
         (should (string-suffix-p "important question" (buffer-string)))
         (should-not openclaw-test--requests)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-send-resent-after-reconnect ()
  "A send lost with the connection may still have arrived (a stalled
gateway answers late), so it isn't put back to send again: it is resent
on reconnect with the same idempotency key, which the gateway dedupes."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "rs")
     (insert "queued question")
     (cl-letf (((symbol-function 'run-with-timer) #'ignore))
       (openclaw-chat-send)
       (let ((params (openclaw-test--params "chat.send")))
         (let ((openclaw--pending (make-hash-table :test #'equal))
               (openclaw--ws 'fake))
           (puthash "1" (nth 2 (openclaw-test--request "chat.send")) openclaw--pending)
           (setq openclaw-test--requests nil)
           (cl-letf (((symbol-function 'openclaw--schedule-reconnect) #'ignore))
             (let ((openclaw-test--connected nil))
               (openclaw--on-close 'fake))))
         (should (= openclaw--input-marker (point-max)))
         (should (string-match-p "queued question" (buffer-string)))
         (should-not (openclaw-test--request "chat.send"))
         (openclaw--resume)
         (should (equal (openclaw-test--params "chat.send") params))
         ;; Sent once only.
         (openclaw-test--reply "chat.send" '(:runId "x" :status "in_flight"))
         (setq openclaw-test--requests nil)
         (openclaw--resume)
         (should-not (openclaw-test--request "chat.send"))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-abort-messages ()
  (openclaw-test--with-gateway
   (with-temp-buffer
     (setq openclaw--session-key "ab")
     (openclaw-chat-abort)
     (let ((cb (nth 2 (car openclaw-test--requests))))
       (should (equal (funcall cb t nil) "OpenClaw: aborted"))
       (should (equal (funcall cb nil '(:message "nope")) "OpenClaw abort failed: nope"))))))

;;;; Forks, rewind and branches

(defun openclaw-test--entries ()
  "Two turns whose messages carry transcript entry ids e0..e3."
  (cl-loop for i below 4
           collect (list :role (if (cl-evenp i) "user" "assistant")
                         :content (format "message %d" i)
                         :__openclaw (list :id (format "e%d" i)))))

(defun openclaw-test--goto-text (text)
  "Move point into TEXT in the transcript."
  (goto-char (point-min))
  (search-forward text)
  (backward-char 2))

(ert-deftest openclaw-test-entry-at-point ()
  "Your message at point, or the one starting the turn point is in."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "ep" (openclaw-test--entries))
     (openclaw-test--goto-text "message 2")
     (should (equal (openclaw--entry-at-point) "e2"))
     (openclaw-test--goto-text "message 3")
     (should (equal (openclaw--entry-at-point) "e2"))
     (openclaw-test--goto-text "message 1")
     (should (equal (openclaw--entry-at-point) "e0"))
     ;; From the input: your last message.
     (goto-char (point-max))
     (should (equal (openclaw--entry-at-point) "e2"))
     ;; Messages without an id (e.g. not stored yet) are skipped.
     (openclaw--chat-render (list (list :role "user" :content "unsaved")))
     (should-error (openclaw--entry-at-point) :type 'user-error)))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-fork ()
  "C-c C-f forks before your message at point into a new chat, named with a short id,
whose input holds that message."
  (openclaw-test--with-gateway
   (cl-letf (((symbol-function 'openclaw-sessions-refresh) #'ignore))
     (with-current-buffer (openclaw-test--open-chat "fk" (openclaw-test--entries))
       (should (eq (key-binding (kbd "C-c C-f")) 'openclaw-chat-fork))
       (openclaw-test--goto-text "message 3")
       (openclaw-chat-fork)
       (should (equal (openclaw-test--params "sessions.fork")
                      '(:sessionKey "fk" :entryId "e2")))
       (openclaw-test--reply "sessions.fork" '(:sessionKey "agent:a:dashboard:5c73e5c7-8c97" :editorText "message 2"))
       (should (equal (openclaw-test--params "sessions.patch")
                      '(:key "agent:a:dashboard:5c73e5c7-8c97" :label "fk (5c73)")))
       (let ((fork (openclaw--chat-buffer "agent:a:dashboard:5c73e5c7-8c97")))
         (should fork)
         (should (eq (window-buffer) fork))
         (should (equal (buffer-name fork) "*openclaw: fk (5c73)*"))
         (with-current-buffer fork
           (openclaw-test--reply "chat.history"
                                 (list :messages (seq-take (openclaw-test--entries) 2)))
           (should (equal (buffer-substring-no-properties openclaw--input-marker (point-max))
                          "message 2"))
           (should (= (point) (point-max)))))
       ;; A refused fork opens nothing.
       (openclaw-chat-fork)
       (should (equal (funcall (nth 2 (openclaw-test--request "sessions.fork"))
                               nil '(:message "busy"))
                      "OpenClaw fork failed: busy")))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-rewind ()
  "C-c C-w cuts the session before your message at point, reloads, and
puts the message back in the input; a draft there is kept."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "rw" (openclaw-test--entries))
     (should (eq (key-binding (kbd "C-c C-w")) 'openclaw-chat-rewind))
     (openclaw-test--goto-text "message 2")
     (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
       (openclaw-chat-rewind)
       (should-not (openclaw-test--request "sessions.rewind")))
     (cl-letf (((symbol-function 'y-or-n-p) #'always))
       (openclaw-chat-rewind)
       (should (equal (openclaw-test--params "sessions.rewind")
                      '(:sessionKey "rw" :entryId "e2")))
       (openclaw-test--reply "sessions.rewind" '(:editorText "message 2"))
       (openclaw-test--reply "chat.history"
                             (list :messages (seq-take (openclaw-test--entries) 2)))
       (should-not (string-match-p "message 3" (buffer-string)))
       (should (equal (buffer-substring-no-properties openclaw--input-marker (point-max))
                      "message 2"))
       (should (= (point) (point-max)))
       ;; A draft in the input stays.
       (delete-region openclaw--input-marker (point-max))
       (insert "draft")
       (openclaw-test--goto-text "message 0")
       (openclaw-chat-rewind)
       (openclaw-test--reply "sessions.rewind" '(:editorText "message 0"))
       (openclaw-test--reply "chat.history"
                             (list :messages (seq-take (openclaw-test--entries) 2)))
       (should (equal (buffer-substring-no-properties openclaw--input-marker (point-max))
                      "draft"))
       (openclaw-chat-rewind)
       (should (equal (funcall (nth 2 (openclaw-test--request "sessions.rewind"))
                               nil '(:message "busy"))
                      "OpenClaw rewind failed: busy")))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-reload-retries-while-rebuilding ()
  "Right after a rewind, history is briefly unavailable; reload retries
instead of leaving the cut messages on screen."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "rb" (openclaw-test--entries))
     (let (timers)
       (cl-letf (((symbol-function 'run-with-timer)
                  (lambda (_secs _repeat fn &rest args) (push (cons fn args) timers))))
         (openclaw-chat-reload)
         (funcall (nth 2 (openclaw-test--request "chat.history"))
                  nil '(:code "UNAVAILABLE" :message "session history is rebuilding; retry shortly"))
         (should (string-match-p "message 3" (buffer-string)))
         (should (= (length timers) 1))
         (setq openclaw-test--requests nil)
         (apply (caar timers) (cdar timers))
         (openclaw-test--reply "chat.history"
                               (list :messages (seq-take (openclaw-test--entries) 2)))
         (should-not (string-match-p "message 3" (buffer-string)))
         ;; Other errors are reported, not retried.
         (setq timers nil)
         (openclaw-chat-reload)
         (funcall (nth 2 (openclaw-test--request "chat.history"))
                  nil '(:code "INVALID_REQUEST" :message "nope"))
         (should-not timers)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-switch-branch ()
  "C-c C-e offers the inactive branches by headline and switches to one."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "br" (openclaw-test--entries))
     (should (eq (key-binding (kbd "C-c C-e")) 'openclaw-chat-switch-branch))
     (openclaw-chat-switch-branch)
     (should (equal (openclaw-test--params "sessions.branches.list") '(:sessionKey "br")))
     (let (offered)
       (cl-letf (((symbol-function 'completing-read)
                  (lambda (_prompt table &rest _)
                    (setq offered (all-completions "" table))
                    (car offered))))
         (openclaw-test--reply "sessions.branches.list"
                               '(:branches ((:leafEntryId "e3" :headline "three"
                                             :messageCount 4 :active t)
                                            (:leafEntryId "x3" :headline "two"
                                             :messageCount 4 :active nil)))))
       (should (equal offered '("two (4 messages)"))))
     (should (equal (openclaw-test--params "sessions.branches.switch")
                    '(:sessionKey "br" :leafEntryId "x3")))
     (openclaw-test--reply "sessions.branches.switch" nil)
     (should (openclaw-test--request "chat.history"))
     ;; Only the active one: nothing to switch to.
     (openclaw-chat-switch-branch)
     (should (equal (funcall (nth 2 (openclaw-test--request "sessions.branches.list"))
                             t '(:branches ((:leafEntryId "e3" :headline "three"
                                             :messageCount 4 :active t))))
                    "OpenClaw: no other branch"))))
  (openclaw-test--kill-chats))

;;;; Attachments

(ert-deftest openclaw-test-attachment-mime ()
  (openclaw-test--with-files ((org "notes.org" "* heading\ntext\n")
                              (el "init.el" "(setq x 1)\n")
                              (png "pic.png" "\211PNG\r\n\032\n\0\0\0")
                              (bin "blob.dat" "ab\0cd")
                              (log "app.log" "line\n"))
    (should (equal (openclaw--file-mime org) "text/plain"))
    (should (equal (openclaw--file-mime el) "text/plain"))
    (should (equal (openclaw--file-mime png) "image/png"))
    (should (equal (openclaw--file-mime bin) "application/octet-stream"))
    (should (equal (openclaw--file-mime log) "text/plain"))))

(ert-deftest openclaw-test-attach-send-and-history ()
  (openclaw-test--with-files ((txt "secret.txt" "The secret word is: PELICAN\n")
                              (png "pic.png" "\211PNG\r\n\032\n\0\0\0")
                              (big "big.txt" (make-string 2000 ?x)))
    (openclaw-test--with-gateway
     (let ((openclaw--hello '(:policy (:attachments (:maxBytes 1000 :maxImageBytes 500)))))
       (with-current-buffer (openclaw-test--open-chat "att")
         ;; Stage two files; refuse a duplicate and an oversized one.
         (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) txt)))
           (openclaw-chat-attach)
           (should-error (openclaw-chat-attach) :type 'user-error))
         (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) png)))
           (openclaw-chat-attach))
         (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) big)))
           (should-error (openclaw-chat-attach) :type 'user-error))
         (should (equal (mapcar (lambda (a) (plist-get a :name)) openclaw--attachments)
                        '("secret.txt" "pic.png")))
         (should (string-match-p "📎 secret.txt (28 B)\n📎 pic.png (11 B)\n"
                                 (overlay-get openclaw--attachments-overlay 'before-string)))
         ;; Remove one, add it back.
         (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "pic.png")))
           (openclaw-chat-attach '(4)))
         (should (= 1 (length openclaw--attachments)))
         (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) png)))
           (openclaw-chat-attach))
         ;; A message is required.
         (should-error (openclaw-chat-send) :type 'user-error)
         (goto-char (point-max))
         (insert "What is the secret word?")
         (openclaw-chat-send)
         (let* ((params (openclaw-test--params "chat.send"))
                (atts (append (plist-get params :attachments) nil)))
           (should (equal (plist-get params :message) "What is the secret word?"))
           (should (equal (mapcar (lambda (a) (list (plist-get a :type) (plist-get a :mimeType)
                                                    (plist-get a :fileName)))
                                  atts)
                          '(("file" "text/plain" "secret.txt") ("image" "image/png" "pic.png"))))
           (should (equal (base64-decode-string (plist-get (car atts) :content))
                          "The secret word is: PELICAN\n"))
           (should (equal (base64-decode-string (plist-get (cadr atts) :content))
                          "\211PNG\r\n\032\n\0\0\0")))
         ;; Staged files are cleared; the draft shows them.
         (should-not openclaw--attachments)
         (should-not openclaw--attachments-overlay)
         (should (string-match-p "You\n\nWhat is the secret word\\?\n\n📎 secret.txt (28 B)\n📎 pic.png (11 B)\n"
                                 (buffer-string)))
         ;; A failed send puts the text and files back.
         (funcall (nth 2 (openclaw-test--request "chat.send")) nil '(:code "INVALID_REQUEST" :message "too big"))
         (should (= 2 (length openclaw--attachments)))
         (should (string-suffix-p "What is the secret word?" (buffer-string)))
         ;; In history, the stored record shows as 📎 lines.
         (openclaw--chat-render
          (list (list :role "user" :content "What is the secret word?"
                      :__openclaw '(:id "u1" :media ((:fileName "secret.txt" :sizeBytes 28
                                                      :contentType "text/plain"))))
                (list :role "assistant" :content "PELICAN" :__openclaw '(:id "a1"))))
         (should (string-match-p "You\n\nWhat is the secret word\\?\n\n📎 secret.txt (28 B)\n\n"
                                 (buffer-string)))
         ;; Staged files survive the re-render.
         (should (overlay-buffer openclaw--attachments-overlay))))))
  (openclaw-test--kill-chats))

;;;; Centering and folds

(ert-deftest openclaw-test-centering ()
  "Wide blocks carry their width; prefixes are spaces for the window width."
  (openclaw-test--with-gateway
   (let ((wide-row (concat "| " (make-string 120 ?x) " | y |")))
     (with-current-buffer (openclaw-test--open-chat "ctr")
       (openclaw--chat-render
        (list (list :role "assistant"
                    :content (list (list :type "text"
                                         :text (concat "Short prose.\n\n| a | b |\n|--|--|\n| 1 | 2 |\n\n"
                                                       wide-row "\n|--|--|\n| 1 | 2 |\n\n"
                                                       "```\n" (make-string 100 ?c) "\nshort\n```\n\nAfter."))
                                   (list :type "toolCall" :id "t" :name "exec" :arguments '(:command "ls"))))
              (list :role "toolResult" :toolCallId "t" :content (make-string 200 ?o))))
       (cl-flet ((at (re prop)
                   (goto-char (point-min))
                   (let ((case-fold-search nil)) (re-search-forward re))
                   (get-text-property (line-beginning-position) prop)))
         ;; Only wide blocks carry a width.
         (should-not (at "Short prose" 'openclaw-width))
         (should-not (at "^| a " 'openclaw-width))
         (let ((w (at "^| x\\{10\\}" 'openclaw-width)))
           (should (= w (string-width (buffer-substring (line-beginning-position) (line-end-position)))))
           (forward-line 2)
           (should (= (get-text-property (point) 'openclaw-width) w)))
         (should (= (at "^```" 'openclaw-width) 100))
         (should (= (at "^short" 'openclaw-width) 100))
         (should-not (at "^After" 'openclaw-width))
         (should (= (at "^o\\{10\\}" 'openclaw-width) 200))
         ;; Prefixes for a 160 column window.
         (openclaw--center-region (point-min) (point-max) 160)
         (should (equal line-prefix (make-string 40 ?\s)))
         (should (equal (at "Short prose" 'line-prefix) (make-string 40 ?\s)))
         (should (equal (at "^```" 'line-prefix) (make-string 30 ?\s)))
         (should (equal (at "^o\\{10\\}" 'line-prefix) "")) ; wider than the window
         (should (equal (at "^After" 'line-prefix) (make-string 40 ?\s)))
         (should (equal (get-text-property (1- openclaw--input-marker) 'line-prefix)
                        (make-string 40 ?\s)))
         ;; A narrower window: everything flush left.
         (openclaw--center-region (point-min) (point-max) 60)
         (should (equal (at "Short prose" 'line-prefix) "")))
       ;; Centering doesn't mark the buffer modified.
       (set-buffer-modified-p nil)
       (openclaw--center-region (point-min) (point-max) 120)
       (should-not (buffer-modified-p)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-centering-off ()
  (let ((openclaw-center-messages nil))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "ctr-off")
       (openclaw--chat-render
        (list (list :role "assistant"
                    :content (list (list :type "text"
                                         :text (concat "| " (make-string 120 ?x) " | y |\n|--|--|\n"))
                                   (list :type "toolCall" :id "t" :name "exec" :arguments '(:command "ls"))))
              (list :role "toolResult" :toolCallId "t" :content (make-string 200 ?o))))
       (should-not line-prefix)
       (should-not (text-property-not-all (point-min) (point-max) 'line-prefix nil))))
    (openclaw-test--kill-chats)))

(ert-deftest openclaw-test-centering-input ()
  "Lines typed into the input carry the prefix too (for completion popups)."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "ctr-in")
     (openclaw--center-region (point-min) (point-max) 160)
     (goto-char (point-max))
     (insert "first line\nsecond line")
     (newline)
     (insert "third")
     (save-excursion
       (goto-char openclaw--input-marker)
       (dolist (re '("first" "second" "third"))
         (re-search-forward re)
         (should (equal (get-text-property (line-beginning-position) 'line-prefix)
                        (make-string 40 ?\s)))))
     ;; Sending still sends plain text.
     (openclaw-chat-send)
     (should (equal (plist-get (openclaw-test--params "chat.send") :message)
                    "first line\nsecond line\nthird"))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-centering-while-hidden ()
  "A reply streamed while the chat isn't shown gets prefixes once it is.
The buffer's `line-prefix' hides missing ones, but completion popups
only keep text property prefixes."
  (let ((openclaw-center-messages t))
    (openclaw-test--with-gateway
     (let ((buf (openclaw-test--open-chat "hid")))
       (switch-to-buffer "*scratch*")
       (with-current-buffer buf
         (openclaw--chat-on-event
          "agent" '(:sessionKey "hid" :stream "assistant" :data (:delta "Streamed while hidden."))))
       (switch-to-buffer buf)
       (openclaw--center-window (selected-window))
       (goto-char (point-min))
       (search-forward "Streamed while hidden")
       (should (stringp (get-text-property (line-beginning-position) 'line-prefix))))))
  (openclaw-test--kill-chats))

(defun openclaw-test--long-messages ()
  "Two messages with lines longer than any window here."
  (list (list :role "user" :content (string-trim (apply #'concat (make-list 20 "short words "))))
        (list :role "assistant" :content (string-trim (apply #'concat (make-list 20 "more words "))))))

(ert-deftest openclaw-test-reflow-narrowest-window ()
  "Like tmux, a chat is filled to the narrowest window showing it, at
most `openclaw-fill-column', and widens again when that window goes."
  (let ((openclaw-fill-column 60))
    (openclaw-test--with-gateway
     (let ((buf (openclaw-test--open-chat "rf" (openclaw-test--long-messages))))
       (save-window-excursion
         (delete-other-windows)
         (switch-to-buffer buf)
         (openclaw--reflow)
         (should (= fill-column 60))    ; an 80 column window
         (should-not (openclaw-test--request "chat.history"))
         (let ((w (split-window-right))) ; 39 and 40 columns
           (set-window-buffer w buf)
           (openclaw--reflow)
           (should (= fill-column 38))
           (openclaw-test--reply "chat.history" (list :messages (openclaw-test--long-messages)))
           (goto-char (point-min))
           (search-forward "short words")
           (should (<= (- (line-end-position) (line-beginning-position)) 38))
           ;; Centered for the narrowest window: flush left.
           (should (equal (get-text-property (point) 'line-prefix) ""))
           (delete-window w))
         (openclaw--reflow)
         (should (= fill-column 60))
         (openclaw-test--reply "chat.history" (list :messages (openclaw-test--long-messages)))
         (goto-char (point-min))
         (search-forward "short words")
         (should (> (- (line-end-position) (line-beginning-position)) 38))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-reflow-waits-for-turn ()
  "A chat narrowed while a reply streams is refilled once the turn ends."
  (let ((openclaw-fill-column 60))
    (openclaw-test--with-gateway
     (let ((buf (openclaw-test--open-chat "rw")))
       (save-window-excursion
         (delete-other-windows)
         (switch-to-buffer buf)
         (set-window-buffer (split-window-right) buf)
         (let (timers)
           (cl-letf (((symbol-function 'run-with-timer)
                      (lambda (_secs _repeat fn &rest _) (push fn timers) nil)))
             (openclaw--set-busy t)
             (openclaw--reflow)
             (should (= fill-column 60))
             (should-not (openclaw-test--request "chat.history"))
             (openclaw--set-busy nil)
             (should (= (length timers) 1))
             (funcall (car timers))
             (should (= fill-column 38))
             (should (openclaw-test--request "chat.history"))))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-reflow-draft ()
  "With auto-fill, a draft typed while the chat was wide is broken at the
new width too; its own line breaks stay."
  (let ((openclaw-fill-column 60))
    (openclaw-test--with-gateway
     (let ((buf (openclaw-test--open-chat "rd")))
       (save-window-excursion
         (delete-other-windows)
         (switch-to-buffer buf)
         (auto-fill-mode 1)
         (goto-char (point-max))
         (insert "first line\n"
                 (string-trim (apply #'concat (make-list 10 "draft words "))))
         (set-window-buffer (split-window-right) buf)
         (openclaw--reflow)
         (should (equal (buffer-substring-no-properties openclaw--input-marker (point-max))
                        (concat "first line\n"
                                "draft words draft words draft words\n"
                                "draft words draft words draft words\n"
                                "draft words draft words draft words\n"
                                "draft words")))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-backspace-at-prompt ()
  "DEL at the start of the input stays there: markdown-mode's DEL takes
the prompt for indentation and moves to the line start to outdent it."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "bs" (openclaw-test--messages 2))
     (goto-char (point-max))
     (insert "ab")
     (dotimes (_ 3)
       (ignore-errors (call-interactively (key-binding (kbd "DEL")))))
     (should (= (point) openclaw--input-marker (point-max)))
     (cl-flet ((del-before (text pos)
                 (delete-region openclaw--input-marker (point-max))
                 (goto-char (point-max))
                 (insert text)
                 (goto-char (+ openclaw--input-marker pos))
                 (call-interactively (key-binding (kbd "DEL")))
                 (buffer-substring-no-properties openclaw--input-marker (point-max))))
       ;; Elsewhere it still deletes, spaces after the prompt too.
       (should (equal (del-before "ab" 2) "a"))
       (should (equal (del-before "    x" 4) "   x"))
       ;; Later lines still outdent as in markdown-mode.
       (should (equal (del-before "- a\n    - b" 8) "- a\n- b")))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-reflow-on-window-changes ()
  "Resizing, showing a chat elsewhere or closing a frame checks the
widths again, once windows settle."
  (dolist (hook '(window-size-change-functions window-buffer-change-functions
                  delete-frame-functions))
    (should (memq #'openclaw--schedule-reflow (default-value hook))))
  (let (timers)
    (cl-letf (((symbol-function 'run-with-timer)
               (lambda (secs _repeat fn &rest _) (push (cons secs fn) timers) nil)))
      (openclaw--schedule-reflow (selected-frame))
      (should (equal timers '((0.3 . openclaw--reflow)))))))

(ert-deftest openclaw-test-copy-trims-hidden-markup ()
  "Copying `code' shown without its backticks leaves out a hidden
backtick at either end; markup inside the copied text is kept."
  (let ((markdown-hide-markup t))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "cp")
       (openclaw--chat-render
        (list (list :role "assistant" :content "Log in as `admin@x.y` / `pa55` now.")))
       (font-lock-ensure)
       (goto-char (point-min))
       (search-forward "`admin")
       (let ((beg (1- (- (point) (length "admin")))))
         (search-forward "x.y`")
         ;; From the hidden opening backtick to past the hidden closing one.
         (should (equal (filter-buffer-substring beg (point)) "admin@x.y")))
       (goto-char (point-min))
       (search-forward "Log")
       (let ((beg (- (point) 3)))
         (search-forward "now.")
         (should (equal (filter-buffer-substring beg (point))
                        "Log in as `admin@x.y` / `pa55` now."))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-copy-strips-centering ()
  "Copied text doesn't carry the centering prefix to other buffers."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "y1")
     (let ((openclaw-center-messages t))
       (set-window-buffer (selected-window) (current-buffer))
       (openclaw--center (point-min) (point-max))
       (goto-char (point-min))
       (search-forward "message number 5 ")
       (should (get-text-property (point) 'line-prefix))
       (kill-ring-save (line-beginning-position) (line-end-position))
       (goto-char (point-max))
       (insert "typed")
       (kill-ring-save (- (point) 5) (point))
       (with-temp-buffer
         (yank 2)
         (insert "\n")
         (yank)
         (should (string-match-p "message number 5 " (buffer-string)))
         (should-not (text-property-not-all (point-min) (point-max) 'line-prefix nil))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-fold-fence-width ()
  "A collapsed wide body's hidden first character has the normal width;
expanded, it has the body's, as it then starts the body's first line."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "f1")
     (openclaw--chat-render
      (list (list :role "assistant"
                  :content (list (list :type "toolCall" :id "t1" :name "exec"
                                       :arguments (list :command (make-string 150 ?x)))))))
     (goto-char (point-min))
     (search-forward "Terminal")
     (let* ((head (seq-find (lambda (o) (overlay-get o 'openclaw-body))
                            (overlays-in (line-beginning-position) (line-end-position))))
            (fence (overlay-start (overlay-get head 'openclaw-body))))
       (should-not (get-text-property fence 'openclaw-width))
       (should (get-text-property (save-excursion (goto-char fence) (line-beginning-position 2))
                                  'openclaw-width))
       (openclaw-chat-toggle-fold)
       (should (= (get-text-property fence 'openclaw-width) 150))
       (openclaw-chat-toggle-fold)
       (should-not (get-text-property fence 'openclaw-width)))))
  (openclaw-test--kill-chats))

;;;; Sessions sidebar

(ert-deftest openclaw-test-sidebar-render ()
  (let ((openclaw--groups (list (list :name "Work")))
        (openclaw--sessions (list (list :key "a" :displayName "Alpha" :category "Work")
                                  (list :key "b" :displayName "Beta" :parentSessionKey "a"
                                        :forkedFromParent t)
                                  (list :key "c" :displayName "Gamma" :status "failed")
                                  (list :key "d" :displayName "Delta" :unread t)
                                  (list :key "e" :displayName "Epsilon" :category "Home"
                                        :parentSessionKey "a")
                                  (list :key "f" :displayName "Zeta" :parentSessionKey "a"
                                        :forkSource '(:sessionKey "a")))))
    (push (list :name "Home") openclaw--groups)
    (get-buffer-create "*openclaw-sessions*")
    (openclaw--render-sidebar)
    (with-current-buffer "*openclaw-sessions*"
      (should (string-match-p "Work" (buffer-string)))
      (should (string-match-p "× Gamma" (buffer-string)))
      ;; Forks sit indented under their parent.
      (should (string-match-p "^  Alpha\n    Beta\n    Zeta$" (buffer-string)))
      ;; Other sessions with a parent stay in their own group.
      (should (string-match-p "^Home\n  Epsilon$" (buffer-string)))
      (goto-char (point-min))
      (search-forward "Delta")
      (should (eq (get-text-property (1- (point)) 'font-lock-face) 'font-lock-builtin-face))))
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-banner ()
  (should (equal (openclaw--banner "h.i")
                 '("█   █   █████"
                   "█   █     █  "
                   "█████     █  "
                   "█   █     █  "
                   "█   █ █ █████")))
  ;; No glyph for a letter: no banner.
  (should-not (openclaw--banner "Ω")))

(ert-deftest openclaw-test-home ()
  (let* ((now (* 1000 (float-time)))
         (openclaw-agent-name "Hi")
         (openclaw--sessions
          (append (list (list :key "old" :displayName "Old" :updatedAt (- now 7200000))
                        (list :key "new" :displayName "New" :updatedAt (- now 120000))
                        (list :key "gone" :displayName "Gone" :archived t :updatedAt now))
                  (mapcar (lambda (i) (list :key (format "s%d" i) :displayName (format "S%d" i)
                                            :updatedAt (- now 86400000 i)))
                          (number-sequence 1 12))))
         opened)
    (openclaw--render-home)
    (with-current-buffer "*openclaw*"
      (should (derived-mode-p 'openclaw-home-mode))
      (should (string-match-p "█   █ █████" (buffer-string)))
      ;; Five most recent, newest first, archived ones left out.
      (should (string-match-p "New +2m ago\n.*Old +2h ago\n.*S1 +1d ago" (buffer-string)))
      (should-not (string-match-p "Gone\\|S4" (buffer-string)))
      ;; Padded to the middle of the window: 14 lines of content.
      (should (= (count-lines (point-min) (point-max)) 14))
      (save-window-excursion
        (set-window-buffer nil (current-buffer))
        (openclaw--home-center (selected-window))
        (should (equal (overlay-get openclaw--home-pad 'before-string)
                       (make-string (/ (- (window-body-height) 14) 2) ?\n))))
      ;; Point starts on the newest session; RET opens it.
      (cl-letf (((symbol-function 'openclaw-chat) (lambda (key) (setq opened key))))
        (openclaw-home-visit)
        (should (equal opened "new"))
        (goto-char (point-min))
        (should-error (openclaw-home-visit) :type 'user-error)))
    (kill-buffer "*openclaw*")))

(ert-deftest openclaw-test-home-click-release-ignored ()
  "A click opens the session on press, in the same window; its release
then lands in the chat, and must not select text there as a drag."
  (let ((openclaw--sessions (list (list :key "s" :displayName "S" :updatedAt 1)))
        opened)
    (openclaw--render-home)
    (with-current-buffer "*openclaw*"
      (goto-char (point-min))
      (search-forward "S ")
      (cl-letf (((symbol-function 'openclaw-chat) (lambda (key) (setq opened key)))
                ((symbol-function 'mouse-set-point) #'ignore))
        (openclaw-home-mouse-visit (list 'down-mouse-1 (posn-at-point))))
      (should (equal opened "s"))
      (should (eq (lookup-key overriding-terminal-local-map [drag-mouse-1]) 'ignore))
      (should (eq (lookup-key overriding-terminal-local-map [mouse-1]) 'ignore))
      (setq overriding-terminal-local-map nil))
    (kill-buffer "*openclaw*")))

(ert-deftest openclaw-test-mode-line-names ()
  ;; `format-mode-line' gives "" in batch, so look at the specs.
  (with-current-buffer (get-buffer-create "*openclaw-sessions*")
    (openclaw-sessions-mode)
    (should (equal mode-line-format " Sessions")))
  (openclaw-test--kill-sidebar)
  (should-not (with-temp-buffer (openclaw-chat-mode) header-line-format)))

(ert-deftest openclaw-test-mode-line-layout ()
  "Name on the left, the rest aligned right; the name gives way in narrow windows."
  (let ((openclaw--models nil)
        (openclaw--agents nil))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "ml")
       (setq openclaw--sessions (list (list :key "ml" :displayName "100% done" :model "m"
                                            :modelProvider "p" :permissionMode "guarded")))
       (let* ((line (openclaw--mode-line))
              (right "p/m  Guarded ")
              (gap (string-search " p/m" line)))
         (should (string-prefix-p " ○ 100%% done" line))   ; % escaped for the mode line
         (should (string-suffix-p "p/m  Guarded " line))
         ;; The gap before the right part aligns it to the right edge.
         (should (equal (get-text-property gap 'display line)
                        `(space :align-to (- right ,(length right))))))
       ;; Busy: a green ●; the model and mode keep their click maps.
       (let ((openclaw--busy t))
         (let ((line (openclaw--mode-line)))
           (should (string-prefix-p " ● " line))
           (should (eq (get-text-property 1 'face line) 'success))
           (should (eq (get-text-property (string-search "p/m" line) 'local-map line)
                       openclaw--mode-line-model-map))
           (should (eq (get-text-property (string-search "Guarded" line) 'local-map line)
                       openclaw--mode-line-permission-map))))
       ;; Narrow: the name is shortened, the right side kept whole.
       (setq openclaw--sessions (list (list :key "ml" :displayName (make-string 200 ?x)
                                            :model "m" :modelProvider "p")))
       (let ((line (openclaw--mode-line)))
         (should (string-search "…" line))
         (should (string-suffix-p "p/m " line))
         (should (<= (string-width line) (window-total-width)))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-sidebar-refresh-keeps-folds ()
  "A refresh keeps folded groups and sessions folded, and forks start shown."
  (let ((openclaw--groups (list (list :name "Work")))
        (openclaw--sessions (list (list :key "a" :displayName "Alpha" :category "Work")
                                  (list :key "b" :displayName "Beta" :parentSessionKey "a"
                                        :forkedFromParent t)
                                  (list :key "c" :displayName "Gamma"))))
    (get-buffer-create "*openclaw-sessions*")
    (openclaw--render-sidebar)
    (with-current-buffer "*openclaw-sessions*"
      (cl-flet ((shown (name) (save-excursion
                                (goto-char (point-min))
                                (search-forward name)
                                (not (invisible-p (1- (point))))))
                (section (name) (save-excursion
                                  (goto-char (point-min))
                                  (search-forward name)
                                  (magit-current-section))))
        (should (shown "Beta"))
        (magit-section-hide (section "Alpha"))
        (magit-section-hide (section "Sessions"))
        (should-not (shown "Beta"))
        (should-not (shown "Gamma"))
        (openclaw--render-sidebar)
        (should-not (shown "Beta"))
        (should-not (shown "Gamma"))
        (should (shown "Alpha")))))
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-sidebar-refresh-keeps-scroll ()
  "A refresh keeps the sidebar window's scroll and point, also when another window is selected."
  (let ((openclaw--groups nil)
        (openclaw--sessions (cl-loop for i below 60
                                     collect (list :key (format "s%d" i)
                                                   :displayName (format "S%d" i)
                                                   :updatedAt (- 100 i)))))
    (save-window-excursion
      (delete-other-windows)
      (let ((w (split-window)))
        (set-window-buffer w (get-buffer-create "*openclaw-sessions*"))
        (openclaw--render-sidebar)
        (with-current-buffer "*openclaw-sessions*"
          (set-window-start w (save-excursion (goto-char (point-min)) (forward-line 20) (point)))
          (set-window-point w (save-excursion (goto-char (point-min)) (forward-line 25) (point))))
        (openclaw--render-sidebar)
        (with-current-buffer "*openclaw-sessions*"
          (should (= (line-number-at-pos (window-start w)) 21))
          (should (= (line-number-at-pos (window-point w)) 26)))))
  (openclaw-test--kill-sidebar)))

(ert-deftest openclaw-test-open-from-sidebar-in-last-window ()
  "From the sidebar, a session opens in the split used last, not always the same one."
  (openclaw-test--with-gateway
   (save-window-excursion
     (delete-other-windows)
     (let* ((top (selected-window))
            (bottom (split-window-below))
            (side (display-buffer-in-side-window (get-buffer-create "*openclaw-sessions*")
                                                 '((side . left) (slot . 0)))))
       (cl-loop for w in (list top bottom) for key in '("wtop" "wbottom") do
         (select-window w)
         (select-window side)
         (let ((buf (openclaw-test--open-chat key)))
           (should (eq (window-buffer w) buf))
           (should (eq (selected-window) w))))
       (should (= 3 (length (window-list))))))) ; no new split
  (openclaw-test--kill-chats)
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-switch-to-chat ()
  "C-c C-b offers the other open chats by name, the last used as default."
  (openclaw-test--with-gateway
   (let ((a (openclaw-test--open-chat "sa"))
         (b (openclaw-test--open-chat "sb"))
         offered default opened)
     (setq openclaw--sessions (list (list :key "sa" :displayName "Alpha")
                                    (list :key "sb" :displayName "Beta")))
     (with-current-buffer a
       (cl-letf (((symbol-function 'completing-read)
                  (lambda (_prompt table _pred _req _init _hist def)
                    (setq offered (all-completions "" table) default def)
                    "Beta"))
                 ((symbol-function 'openclaw-chat) (lambda (key) (setq opened key))))
         (openclaw-switch-to-chat)))
     (should (equal offered '("Beta")))
     (should (equal default "Beta"))
     (should (equal opened "sb"))
     ;; Alone: nothing to switch to.
     (let ((kill-buffer-hook nil)) (kill-buffer b))
     (with-current-buffer a
       (should-error (openclaw-switch-to-chat) :type 'user-error))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-open-session ()
  "C-c C-j offers all sessions newest first; repeated names get their group."
  (let ((openclaw--sessions
         (list (list :key "old" :displayName "Review" :category "Bilo" :updatedAt 1)
               (list :key "new" :displayName "Review" :category "Work" :updatedAt 3)
               (list :key "mid" :displayName "Notes" :updatedAt 2)
               (list :key "gone" :displayName "Gone" :archived t :updatedAt 4)))
        offered metadata default opened)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table _pred _req _init _hist def)
                 (setq offered (all-completions "" table)
                       metadata (cdr (funcall table "" nil 'metadata))
                       default def)
                 "Review (Bilo)"))
              ((symbol-function 'openclaw-chat) (lambda (key) (setq opened key))))
      (openclaw-open-session))
    (should (equal offered '("Review (Work)" "Notes" "Review (Bilo)")))
    (should (eq (cdr (assq 'display-sort-function metadata)) 'identity))
    (should (eq (cdr (assq 'category metadata)) 'openclaw-session))
    (should-not default)
    (should (equal opened "old"))
    (let ((openclaw--sessions nil))
      (should-error (openclaw-open-session) :type 'user-error))))

(ert-deftest openclaw-test-session-fuzzy-match ()
  "Session prompts match fuzzily and ignore case: \"rvw\" finds Review."
  (let* ((completion-ignore-case t)
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      '(metadata (category . openclaw-session))
                    (complete-with-action action '("Review" "Release" "Notes") string pred))))
         (matches (completion-all-completions "rvw" table nil 3)))
    (when (consp matches) (setcdr (last matches) nil))
    (should (equal matches '("Review")))))

(ert-deftest openclaw-test-sidebar-archived ()
  "A shows archived sessions greyed in their groups, and hides them
again; opening one restores it.  Elsewhere they stay hidden."
  (openclaw-test--with-gateway
   (let ((openclaw--show-archived nil)
         (openclaw--groups (list (list :name "Work")))
         (openclaw--sessions (list (list :key "a" :displayName "Alpha" :category "Work")
                                   (list :key "o" :displayName "Old" :category "Work"
                                         :archived t :sessionId "s-o"))))
     (get-buffer-create "*openclaw-sessions*")
     (openclaw--render-sidebar)
     (with-current-buffer "*openclaw-sessions*"
       (should (eq (key-binding (kbd "A")) 'openclaw-sessions-toggle-archived))
       (should-not (string-match-p "Old" (buffer-string)))
       (openclaw-sessions-toggle-archived)
       (openclaw-test--reply "sessions.groups.list" (list :groups openclaw--groups))
       (should (equal (openclaw-test--params "sessions.list") '(:limit 500 :archived "all")))
       (openclaw-test--reply "sessions.list" (list :sessions openclaw--sessions))
       (should (string-match-p "^Work\n  Alpha\n  Old$" (buffer-string)))
       (goto-char (point-min))
       (search-forward "Old")
       (should (eq (get-text-property (1- (point)) 'font-lock-face) 'shadow))
       ;; Archived sessions aren't offered elsewhere.
       (should (equal (mapcar (lambda (s) (plist-get s :key)) (openclaw--visible-sessions))
                      '("a")))
       ;; Opening one restores it, then opens it.
       (setq openclaw-test--requests nil)
       (openclaw-sessions-visit)
       (should (equal (openclaw-test--params "sessions.patch")
                      '(:key "o" :archived :false :expectedSessionId "s-o")))
       (should-not (openclaw--chat-buffer "o"))
       (openclaw-test--reply "sessions.patch" '(:ok t))
       (should (openclaw--chat-buffer "o"))
       (should (openclaw-test--request "sessions.groups.list"))
       (set-buffer "*openclaw-sessions*")
       (setq openclaw-test--requests nil)
       (openclaw-sessions-toggle-archived)
       (openclaw-test--reply "sessions.groups.list" (list :groups openclaw--groups))
       (should (equal (openclaw-test--params "sessions.list") '(:limit 500))))))
  (openclaw-test--kill-chats)
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-sidebar-empty ()
  "Commands on an empty sidebar give a user error."
  (with-current-buffer (get-buffer-create "*openclaw-sessions*")
    (openclaw-sessions-mode)
    (should-error (openclaw-sessions-visit) :type 'user-error)
    (should-error (openclaw--session-at-point) :type 'user-error)
    (should-not (openclaw--section-group)))
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-sidebar-rename-move ()
  (openclaw-test--with-gateway
   (let ((openclaw--groups '((:name "Work"))))
     (with-current-buffer (openclaw-test--open-chat "r1")
       (let ((s (list :key "r1")))
         ;; Rename: label patched, sidebar refreshed, chat buffer renamed.
         (openclaw-sessions-rename s "New name")
         (should (equal (openclaw-test--params "sessions.patch") '(:key "r1" :label "New name")))
         (openclaw-test--reply "sessions.patch" '(:ok t))
         (openclaw-test--reply "sessions.groups.list" '(:groups ((:name "Work"))))
         (openclaw-test--reply "sessions.list"
                               '(:sessions ((:key "r1" :label "New name" :displayName "New name"))))
         (should (equal (buffer-name) "*openclaw: New name*"))
         ;; An empty name clears the label.
         (openclaw-sessions-rename s "")
         (should (equal (openclaw-test--params "sessions.patch") '(:key "r1" :label :null)))
         (setq openclaw-test--requests nil)
         ;; An existing group: patched directly.
         (openclaw-sessions-move s "Work")
         (should-not (openclaw-test--request "sessions.groups.put"))
         (should (equal (openclaw-test--params "sessions.patch") '(:key "r1" :category "Work")))
         (setq openclaw-test--requests nil)
         ;; A new group: the full list is put first, then the session moved.
         (openclaw-sessions-move s "Fresh")
         (should (equal (openclaw-test--params "sessions.groups.put") '(:names ["Work" "Fresh"])))
         (should-not (openclaw-test--request "sessions.patch"))
         (openclaw-test--reply "sessions.groups.put" '(:ok t))
         (should (equal (openclaw-test--params "sessions.patch") '(:key "r1" :category "Fresh")))
         (setq openclaw-test--requests nil)
         ;; An empty group: out of any group.
         (openclaw-sessions-move s "")
         (should (equal (openclaw-test--params "sessions.patch") '(:key "r1" :category :null)))))))
  (openclaw-test--kill-chats)
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-create-in-new-group ()
  "Creating a session in a group that doesn't exist yet creates the group."
  (let ((openclaw--groups (list (list :name "Work")))
        require-match)
    (openclaw-test--with-gateway
     (cl-letf (((symbol-function 'openclaw-sessions-refresh) #'ignore)
               ((symbol-function 'openclaw-chat) #'ignore)
               ((symbol-function 'read-string) (lambda (&rest _) "Notes"))
               ((symbol-function 'completing-read)
                (lambda (_prompt _table _pred req &rest _) (setq require-match req) "Fresh")))
       (with-temp-buffer
         (openclaw-sessions-mode)
         (call-interactively #'openclaw-sessions-create))
       (should-not require-match)
       (should (equal (openclaw-test--params "sessions.groups.put") '(:names ["Work" "Fresh"])))
       (should-not (openclaw-test--request "sessions.create"))
       (openclaw-test--reply "sessions.groups.put" '(:ok t))
       (should (equal (openclaw-test--params "sessions.create")
                      '(:label "Notes" :category "Fresh")))
       ;; An existing group: created directly.
       (setq openclaw-test--requests nil)
       (openclaw-sessions-create "" "Work")
       (should-not (openclaw-test--request "sessions.groups.put"))
       (should (equal (openclaw-test--params "sessions.create") '(:category "Work")))))))

(ert-deftest openclaw-test-mark-read ()
  "Chats on screen are marked read when shown and after new activity;
chats not on screen stay unread."
  (openclaw-test--with-gateway
   (let ((shown (openclaw-test--open-chat "rd1"))
         hidden)
     (setq openclaw--sessions nil)
     (openclaw-chat "rd2")
     (setq hidden (openclaw--chat-buffer "rd2"))
     (switch-to-buffer shown)
     (cl-flet ((patched () (mapcar (lambda (r) (plist-get (nth 1 r) :key))
                                   (seq-filter (lambda (r) (equal (car r) "sessions.patch"))
                                               openclaw-test--requests))))
       ;; New activity in both: only the shown one is marked read.
       (setq openclaw-test--requests nil)
       (openclaw-sessions-refresh)
       (openclaw-test--reply "sessions.groups.list" '(:groups nil))
       (openclaw-test--reply "sessions.list" '(:sessions ((:key "rd1" :unread t)
                                                          (:key "rd2" :unread t))))
       (should (equal (patched) '("rd1")))
       (should (equal (openclaw-test--params "sessions.patch") '(:key "rd1" :unread :false)))
       (should-not (plist-get (car openclaw--sessions) :unread))
       ;; Already read: nothing is sent.
       (setq openclaw-test--requests nil)
       (with-current-buffer shown (openclaw--mark-read))
       (should-not (patched))
       ;; Showing the other one marks it read.
       (switch-to-buffer hidden)
       (openclaw--chat-shown (selected-window))
       (should (equal (patched) '("rd2"))))))
  (openclaw-test--kill-chats)
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-refresh-no-sidebar ()
  "Refreshing loads sessions but doesn't recreate a killed sidebar."
  (openclaw-test--kill-sidebar)
  (openclaw-test--with-gateway
   (let ((called nil) (openclaw--sessions nil) (openclaw--groups nil))
     (openclaw-sessions-refresh nil (lambda () (setq called t)))
     (openclaw-test--reply "sessions.groups.list" '(:groups nil))
     (openclaw-test--reply "sessions.list" '(:sessions ((:key "e5"))))
     (should called)
     (should (equal (plist-get (car openclaw--sessions) :key) "e5"))
     (should-not (get-buffer "*openclaw-sessions*")))))

(ert-deftest openclaw-test-refresh-timer-disconnected ()
  "The debounced sidebar refresh does nothing once disconnected."
  (openclaw-test--with-gateway
   (get-buffer-create "*openclaw-sessions*")
   (openclaw--sessions-on-event "sessions.changed" nil)
   (let ((timer openclaw--refresh-timer)
         (openclaw-test--connected nil))
     (cancel-timer timer)
     (apply (timer--function timer) (timer--args timer))
     (should-not openclaw-test--requests)))
  (openclaw-test--kill-sidebar))

;; Not only the sidebar uses the session list: chats' mode lines and the
;; home view do too.
(ert-deftest openclaw-test-refresh-without-sidebar ()
  "A sessions.changed refreshes the session list whenever an openclaw
buffer is open, e.g. just a chat; with none open, it doesn't."
  (openclaw-test--kill-sidebar)
  (openclaw-test--with-gateway
   (should-not (get-buffer "*openclaw-sessions*"))
   (with-current-buffer (openclaw-test--open-chat "nr")
     (setq openclaw--refresh-timer nil)
     (openclaw--sessions-on-event "sessions.changed" nil)
     (should openclaw--refresh-timer)
     (let ((timer openclaw--refresh-timer))
       (cancel-timer timer)
       (setq openclaw-test--requests nil)
       (apply (timer--function timer) (timer--args timer))
       (should (openclaw-test--request "sessions.groups.list")))))
  (openclaw-test--kill-chats)
  (setq openclaw--refresh-timer nil)
  (openclaw--sessions-on-event "sessions.changed" nil)
  (should-not openclaw--refresh-timer))

(ert-deftest openclaw-test-autoloads ()
  "The entry commands are autoloaded, so they exist before the package loads.
Generates the autoloads file as package installation does."
  (openclaw-test--with-temp-dir dir
    (let ((out (expand-file-name "openclaw-autoloads.el" dir)))
      (copy-file (locate-library "openclaw.el") dir)
      (loaddefs-generate dir out)
      ;; The interactive (autoload 'COMMAND "openclaw" DOC t) forms.
      (let ((commands (with-temp-buffer
                        (insert-file-contents out)
                        (cl-loop for form = (ignore-error end-of-file (read (current-buffer)))
                                 while form
                                 when (and (eq (car-safe form) 'autoload)
                                           (equal (nth 2 form) "openclaw")
                                           (nth 4 form))
                                 collect (cadr (nth 1 form))))))
        (dolist (cmd '(openclaw openclaw-connect openclaw-sidebar openclaw-home
                       openclaw-generate-device-key openclaw-open-session
                       openclaw-switch-to-chat))
          (should (memq cmd commands)))))))

;;;; Connection

(ert-deftest openclaw-test-chat-while-disconnected ()
  "Opening a chat while disconnected fails without leaving a buffer."
  (openclaw-test--with-gateway
   (let ((openclaw-test--connected nil)
         (openclaw--sessions nil)
         (n (length (buffer-list))))
     (should-error (openclaw-chat "b3") :type 'user-error)
     (should-not (openclaw--chat-buffer "b3"))
     (should (= n (length (buffer-list)))))))

(ert-deftest openclaw-test-existing-chat-while-disconnected ()
  "An open chat can still be switched to while disconnected."
  (openclaw-test--with-gateway
   (let ((buf (openclaw-test--open-chat "b3b"))
         (openclaw-test--connected nil))
     (switch-to-buffer "*scratch*")
     (openclaw-chat "b3b")
     (should (eq (current-buffer) buf))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-resume-syncs-busy ()
  "Reconnecting takes each chat's busy state from its session's status."
  (openclaw-test--with-gateway
   (let ((idle (openclaw-test--open-chat "b2a"))
         running)
     (setq openclaw--sessions nil)
     (openclaw-chat "b2b")
     (setq running (openclaw--chat-buffer "b2b"))
     (with-current-buffer idle (openclaw--set-busy t))
     (setq openclaw-test--requests nil)
     (openclaw--resume)
     (openclaw-test--reply "users.list" '(:profiles nil))
     (openclaw-test--reply "agents.list" '(:agents nil))
     (openclaw-test--reply "sessions.groups.list" '(:groups nil))
     (openclaw-test--reply "sessions.list" '(:sessions ((:key "b2a" :status "done")
                                                        (:key "b2b" :status "running"))))
     (should-not (buffer-local-value 'openclaw--busy idle))
     (should (buffer-local-value 'openclaw--busy running))
     (with-current-buffer running (openclaw--set-busy nil))))
  (openclaw-test--kill-chats)
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-request-before-hello ()
  "Only `connect' may be sent before the handshake is done."
  (let ((sent nil)
        (openclaw--ws 'fake)
        (openclaw--hello nil))
    (cl-letf (((symbol-function 'websocket-openp) (lambda (_) t))
              ((symbol-function 'websocket-send-text) (lambda (_ s) (push s sent))))
      (should-error (openclaw-request "chat.send" '(:x 1)) :type 'user-error)
      (should-not sent)
      (openclaw-request "connect" '(:x 1))
      (should (= 1 (length sent)))
      (setq openclaw--hello '(:ok t))
      (openclaw-request "chat.send" '(:x 1))
      (should (= 2 (length sent))))))

(ert-deftest openclaw-test-non-json-frame ()
  "Text frames that aren't JSON are ignored; the next ones still work."
  (let ((openclaw--pending (make-hash-table :test #'equal))
        (got nil))
    (puthash "7" (lambda (ok _) (setq got ok)) openclaw--pending)
    (cl-flet ((frame (text) (make-websocket-frame :opcode 'text :payload text :completep t)))
      (openclaw--on-message nil (frame "Service restarting"))
      (openclaw--on-message nil (frame ""))
      (openclaw--on-message nil (frame "{\"type\":\"res\",\"id\":\"7\",\"ok\":true}")))
    (should got)))

(ert-deftest openclaw-test-close-fails-pending ()
  "A closed connection fails the requests still waiting for an answer."
  (let ((openclaw--pending (make-hash-table :test #'equal))
        (openclaw--ws 'fake)
        (openclaw--hello '(:x 1))
        (got nil))
    (puthash "1" (lambda (ok res) (push (list ok (plist-get res :message)) got)) openclaw--pending)
    (cl-letf (((symbol-function 'openclaw--schedule-reconnect) #'ignore))
      (openclaw--on-close 'fake))
    (should (equal got '((nil "connection lost"))))
    (should (= 0 (hash-table-count openclaw--pending)))))

(ert-deftest openclaw-test-watchdog ()
  "A silent or stuck connection is dropped."
  (let ((dropped 0)
        (openclaw--watchdog-last nil)
        (openclaw--hello '(:policy (:tickIntervalMs 1000))))
    (cl-letf (((symbol-function 'openclaw--drop-connection) (lambda (&rest _) (cl-incf dropped))))
      (let ((openclaw--ws nil) (openclaw--last-frame 0))
        (openclaw--watchdog)            ; nothing open
        (should (= dropped 0)))
      (let ((openclaw--ws 'fake) (openclaw--hello nil)
            (openclaw--last-frame (- (float-time) 61)))
        (openclaw--watchdog)            ; handshake stuck for over 60s
        (should (= dropped 1))
        (setq dropped 0))
      (let ((openclaw--ws 'fake) (openclaw--last-frame (- (float-time) 1)))
        (openclaw--watchdog)
        (should (= dropped 0)))
      (let ((openclaw--ws 'fake) (openclaw--last-frame (- (float-time) 3)))
        (openclaw--watchdog)            ; silent for over two ticks
        (should (= dropped 1))))))

(ert-deftest openclaw-test-watchdog-after-sleep ()
  "A live connection is redone when the watchdog ran late, as after sleep."
  (let ((reason nil)
        (openclaw--ws 'fake)
        (openclaw--last-frame (float-time))
        (openclaw--watchdog-last nil))
    (cl-letf (((symbol-function 'openclaw--drop-connection)
               (lambda (&optional r) (setq reason (or r "silent")))))
      (openclaw--watchdog)              ; first run: nothing to compare
      (should-not reason)
      (setq openclaw--watchdog-last (- (float-time) 5))
      (openclaw--watchdog)              ; on time
      (should-not reason)
      (setq openclaw--watchdog-last (- (float-time) 600))
      (openclaw--watchdog)              ; ten minutes late
      (should (equal reason "resuming after sleep")))))

(ert-deftest openclaw-test-connect-without-token ()
  "Connecting needs a token or a paired device's token."
  (let ((opened nil))
    (cl-letf (((symbol-function 'openclaw--read-identity) (lambda () '(:deviceId "d")))
              ((symbol-function 'openclaw--token) (lambda () nil))
              ((symbol-function 'openclaw--open) (lambda () (setq opened t))))
      (should-error (openclaw-connect) :type 'user-error)
      (should-not opened))
    (cl-letf (((symbol-function 'openclaw--read-identity)
               (lambda () '(:deviceId "d" :deviceToken "x")))
              ((symbol-function 'openclaw--token) (lambda () nil))
              ((symbol-function 'openclaw--open) (lambda () (setq opened t))))
      (openclaw-connect)
      (should opened))))

(ert-deftest openclaw-test-connect-without-key ()
  "Connecting without a device key fails early."
  (openclaw-test--with-temp-dir dir
    (let ((openclaw-device-directory dir)
          (openclaw-token "tok")
          (opened nil))
      (cl-letf (((symbol-function 'openclaw--open) (lambda () (setq opened t))))
        (should-error (openclaw-connect) :type 'user-error)
        (should-not opened)))))

(ert-deftest openclaw-test-connect-payload ()
  "The connect request signs the exact payload the gateway checks."
  (cl-letf (((symbol-function 'openclaw--read-identity)
             (lambda () '(:deviceId "dev" :publicKey "pk")))
            ((symbol-function 'openclaw--token) (lambda () "tok"))
            ((symbol-function 'openclaw--sign) #'identity))
    (let* ((openclaw-scopes '("operator.read" "operator.write"))
           (p (openclaw--connect-params "nonce" 123)))
      (should (equal (plist-get (plist-get p :device) :signature)
                     "v2|dev|cli|cli|operator|operator.read,operator.write|123|tok|nonce"))
      (should (equal (plist-get p :auth) '(:token "tok")))
      ;; No question panel here, so the agent asks in plain text.
      (should (seq-contains-p (plist-get p :caps) "no-question-input")))))

;;;; Device key

(ert-deftest openclaw-test-device-file-modes ()
  "Device files are created private, not made private afterwards."
  (skip-unless (executable-find "openssl"))
  (openclaw-test--with-temp-dir dir
    (let ((openclaw-device-directory (expand-file-name "dev/" dir)))
      (cl-letf (((symbol-function 'set-file-modes) #'ignore))
        (openclaw-generate-device-key))
      (should (= (file-modes openclaw-device-directory) #o700))
      (should (= (file-modes (openclaw--device-file "device.json")) #o600))
      (should (= (file-modes (openclaw--device-file "device-key.pem")) #o600)))))

(ert-deftest openclaw-test-sign-verify ()
  "Signatures verify with openssl against the device's public key."
  (skip-unless (executable-find "openssl"))
  (openclaw-test--with-temp-dir dir
    (let ((openclaw-device-directory dir)
          (msg "v2|dev|cli|cli|operator|a,b|1|tok|nonce ç"))
      (openclaw-generate-device-key)
      (let* ((id (openclaw--read-identity))
             (sig (base64-decode-string (openclaw--sign msg) t))
             (pub (expand-file-name "pub.pem" dir))
             (sigf (expand-file-name "sig" dir))
             (msgf (expand-file-name "msg" dir)))
        (should (= 64 (length (plist-get id :deviceId))))
        (call-process "openssl" nil nil nil "pkey" "-in" (openclaw--device-file "device-key.pem")
                      "-pubout" "-out" pub)
        (let ((coding-system-for-write 'binary))
          (with-temp-file sigf (set-buffer-multibyte nil) (insert sig))
          (with-temp-file msgf (set-buffer-multibyte nil) (insert (encode-coding-string msg 'utf-8))))
        (should (zerop (call-process "openssl" nil nil nil "pkeyutl" "-verify" "-rawin"
                                     "-pubin" "-inkey" pub "-sigfile" sigf "-in" msgf)))))))

;;;; Idiomatic-cleanup safety net
;; Behaviour the cleanup must keep, and (marked :expected-result
;; :failed) the behaviour some of its changes are meant to bring.

(ert-deftest openclaw-test-reload-keeps-own-overlays ()
  "After a full reload, openclaw's own overlays work: folds, staged attachments."
  (openclaw-test--with-files ((txt "a.txt" "hello\n"))
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "ov" (openclaw-test--turn 1))
       (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) txt)))
         (openclaw-chat-attach))
       (openclaw-chat-reload)
       (openclaw-test--reply "chat.history" (list :messages (openclaw-test--turn 1)))
       (should (string-match-p "📎 a.txt"
                               (overlay-get openclaw--attachments-overlay 'before-string)))
       (should (= 2 (cl-count-if (lambda (o) (overlay-get o 'openclaw-body))
                                 (overlays-in (point-min) (point-max))))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-reload-keeps-foreign-overlays ()
  "A reload leaves other modes' overlays (e.g. hl-line's) alone."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "fo")
     (let ((ov (make-overlay (point-min) (+ (point-min) 5))))
       (overlay-put ov 'face 'highlight)
       (openclaw-chat-reload)
       (openclaw-test--reply "chat.history" (list :messages (openclaw-test--messages 4)))
       (should (overlay-buffer ov)))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-table-align-error-still-renders ()
  "If aligning a table fails, the message is still shown."
  (openclaw-test--with-gateway
   (cl-letf (((symbol-function 'openclaw--align-table)
              (lambda (&rest _) (error "Boom"))))
     (with-current-buffer (openclaw-test--open-chat
                           "te" (list (list :role "assistant"
                                            :content "| a | b |\n|-|-|\n| 1 | 2 |\n\nAfter.")))
       (should (string-match-p "| 1 | 2 |" (buffer-string)))
       (should (string-match-p "After\\." (buffer-string))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-sidebar-fit ()
  "The sidebar is sized to its widest line plus 2, at most a quarter of the frame."
  (save-window-excursion
    (delete-other-windows)
    (let ((openclaw--groups nil)
          (openclaw--sessions (list (list :key "a" :displayName "Short")
                                    (list :key "b" :displayName "A somewhat longer name"))))
      (get-buffer-create "*openclaw-sessions*")
      (openclaw--render-sidebar)
      (let ((w (display-buffer-in-side-window (get-buffer "*openclaw-sessions*")
                                              '((side . left) (slot . 0)))))
        (openclaw--sidebar-fit w)
        (should (= (window-body-width w)
                   (min (+ 2 (string-width "  A somewhat longer name"))
                        (/ (frame-width) 4))))
        ;; A long name is capped at a quarter of the frame.
        (setq openclaw--sessions (list (list :key "c" :displayName (make-string 300 ?x))))
        (openclaw--render-sidebar)
        (openclaw--sidebar-fit w)
        (should (<= (window-body-width w) (/ (frame-width) 4))))))
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-commands-run-interactively ()
  "Chat, sidebar and home commands still run from their buffers via M-x."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "ci")
     (call-interactively #'openclaw-chat-abort)
     (should (openclaw-test--request "chat.abort"))
     (call-interactively #'openclaw-chat-reload)
     (should (openclaw-test--request "chat.history"))))
  (openclaw-test--kill-chats)
  (with-current-buffer (get-buffer-create "*openclaw-sessions*")
    (openclaw-sessions-mode)
    (call-interactively #'openclaw-sessions-help))
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-commands-belong-to-their-modes ()
  "M-x offers chat, sidebar and home commands only in their own buffers."
  (dolist (c '(openclaw-chat-send openclaw-chat-abort openclaw-chat-attach
               openclaw-chat-reload openclaw-chat-set-model openclaw-chat-set-permission))
    (should (memq 'openclaw-chat-mode (command-modes c))))
  (dolist (c '(openclaw-sessions-create openclaw-sessions-rename openclaw-sessions-move
               openclaw-sessions-archive openclaw-sessions-delete openclaw-sessions-help))
    (should (memq 'openclaw-sessions-mode (command-modes c))))
  (should (memq 'openclaw-home-mode (command-modes 'openclaw-home-visit))))

(ert-deftest openclaw-test-sessions-help ()
  "The sidebar's ? names the keys of its commands."
  (let (shown)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
      (with-current-buffer (get-buffer-create "*openclaw-sessions*")
        (openclaw-sessions-mode)
        (openclaw-sessions-help)))
    (dolist (k '("RET" "c" "r" "m" "a" "k" "g" "C-c C-b" "C-c C-j"))
      (should (string-match-p (concat "\\(?:\\`\\|[ /]\\)" (regexp-quote k) "[ /]") shown))))
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-sessions-help-follows-rebinding ()
  "Rebinding a sidebar key changes what ? shows."
  (let ((openclaw-sessions-mode-map (copy-keymap openclaw-sessions-mode-map))
        shown)
    (keymap-set openclaw-sessions-mode-map "c" nil)
    (keymap-set openclaw-sessions-mode-map "N" #'openclaw-sessions-create)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
      (with-current-buffer (get-buffer-create "*openclaw-sessions*")
        (openclaw-sessions-mode)
        (use-local-map openclaw-sessions-mode-map)
        (openclaw-sessions-help)))
    (should (string-match-p "\\(?:\\`\\| \\)N create" shown)))
  (openclaw-test--kill-sidebar))

(ert-deftest openclaw-test-mode-line-clicks ()
  "Clicking the model or the permission mode in the mode line runs their commands."
  (should (eq (lookup-key openclaw--mode-line-model-map [mode-line mouse-1])
              #'openclaw-chat-set-model))
  (should (eq (lookup-key openclaw--mode-line-permission-map [mode-line mouse-1])
              #'openclaw-chat-set-permission)))

(ert-deftest openclaw-test-set-model ()
  "C-c C-v lists the agent's available models and patches the session."
  (let ((openclaw--agents '(:defaultId "a" :agents ((:id "a"))))
        offered)
    (openclaw-test--with-gateway
     (with-current-buffer (openclaw-test--open-chat "sm")
       (setq openclaw--sessions (list (list :key "sm" :agentId "a")))
       (openclaw-chat-set-model)
       (should (equal (openclaw-test--params "models.list") '(:agentId "a" :view "default")))
       (cl-letf (((symbol-function 'completing-read)
                  (lambda (_prompt choices &rest _) (setq offered choices) "p/m1")))
         (openclaw-test--reply "models.list"
                               '(:models ((:provider "p" :id "m1" :name "M One")
                                          (:provider "p" :id "m2" :available nil)))))
       (should (equal offered '("agent default" "p/m1")))
       (should (equal (openclaw-test--params "sessions.patch") '(:key "sm" :model "p/m1")))
       ;; "agent default" clears it.
       (openclaw-chat-set-model)
       (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "agent default")))
         (openclaw-test--reply "models.list" '(:models ((:provider "p" :id "m1")))))
       (should (equal (openclaw-test--params "sessions.patch") '(:key "sm" :model :null))))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-typing-after-prompt-with-font-lock ()
  "With font-lock on, the read-only prompt doesn't block typing after it."
  (openclaw-test--with-gateway
   (with-current-buffer (openclaw-test--open-chat "fl" (openclaw-test--turn 1))
     (font-lock-mode 1)
     (font-lock-ensure)
     (goto-char (point-max))
     (insert "typed")
     (should (string-suffix-p "> typed" (buffer-string)))
     (should-not (get-text-property (1- (point-max)) 'read-only))))
  (openclaw-test--kill-chats))

(ert-deftest openclaw-test-fold-toggle-by-mouse ()
  "Clicking a ▶ header toggles that block, wherever point was."
  (openclaw-test--with-gateway
   (save-window-excursion
     (delete-other-windows)
     (switch-to-buffer (openclaw-test--open-chat "fm" (openclaw-test--turn 1)))
     (goto-char (point-min))
     (search-forward "Terminal")
     (let* ((head (seq-find (lambda (o) (overlay-get o 'openclaw-body))
                            (overlays-in (line-beginning-position) (line-end-position))))
            (body (overlay-get head 'openclaw-body))
            (pos (point)))
       (goto-char (point-max))
       ;; A click at POS: (WINDOW POS (X . Y) TIMESTAMP).
       (let ((last-input-event `(mouse-1 (,(selected-window) ,pos (0 . 0) 0))))
         (call-interactively #'openclaw-chat-toggle-fold))
       (should-not (overlay-get body 'invisible)))))
  (openclaw-test--kill-chats))

(provide 'openclaw-test)

;;; openclaw-test.el ends here
