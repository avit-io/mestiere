;;; sources-test.el --- The sources that are here, tried  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of docs/design.org, on each source, and on the one of the guide.  And what no law says,
;; because it is of one source only: that is an example.

;;; Code:

(require 'ert)
(require 'seq)
(require 'mestiere)
(require 'mestiere-contract)
(require 'piccione)

;;;; What can come

(defun sources-test--loop (source n)
  "What can come to the loop SOURCE: the Nth."
  (pcase source
    (`(loop ,_ ,_ ,_ (calling . ,_))
     (let ((calls (seq-map (lambda (i) (list (format "c%d" i) "read_file" "{}"))
                           (number-sequence 1 (if (= 0 (% n 4)) 0 2)))))
       (list 'heard (list (mestiere-told-reply "well")) calls
             `((role . "assistant") (tool_calls . ,(vconcat (seq-map #'car calls)))))))
    ;; One question at a time, so one id is enough.
    (_ (if (= 0 (% n 3)) '(gave t "text")
         (list 'asks (mestiere-contract-id 0) "write f" "write")))))

(defun sources-test--update (update)
  "UPDATE of a session, as a message of ACP."
  `((method . "session/update") (params (sessionId . "s") (update . ,update))))

(defun sources-test--acp (source n)
  "What can come to SOURCE, that speaks ACP: the Nth message."
  (pcase-let* ((`(acp ,_ ,_ ,_ ,_ ,_ ,sent ,_) source)
               (answer (pcase (car sent)
                         ('nil '((id . 99) (result)))
                         (`(,id . session)
                          `((id . ,id) (result (sessionId . "s")
                                               (modes (currentModeId . "default")
                                                      (availableModes . [((id . "plan"))])))))
                         (`(,id . prompt) `((id . ,id) (result (stopReason . "end_turn"))))
                         (`(,id . ,_) `((id . ,id) (result))))))
    (if (memq (cdar sent) '(initialize session))
        answer
      (pcase (% n 10)
        (0 answer)
        (1 (sources-test--update '((sessionUpdate . "agent_message_chunk")
                                   (content (type . "text") (text . "hi")))))
        (2 (sources-test--update '((sessionUpdate . "tool_call") (toolCallId . "t") (title . "Read")
                                   (rawInput (path . "a")))))
        (3 (sources-test--update '((sessionUpdate . "tool_call_update") (toolCallId . "t")
                                   (status . "completed")
                                   (content . [((type . "content")
                                                (content (type . "text") (text . "ok")))]))))
        (4 (sources-test--update '((sessionUpdate . "current_mode_update") (currentModeId . "edits"))))
        (5 '((id . 5) (method . "fs/read_text_file") (params)))
        (6 (if sent `((id . ,(caar sent)) (error (message . "no"))) '((method . "x"))))
        (_ `((id . ,(mestiere-contract-id (% n 3))) (method . "session/request_permission")
             (params (toolCall (title . "Bash"))
                     (options . [((optionId . "y") (kind . "allow_once"))
                                 ((optionId . "n") (kind . "reject_once"))]))))))))

(defun sources-test--hooks (_source n)
  "What can come from a terminal: the Nth."
  (pcase (% n 10)
    (0 '(key))
    (k (list 'hook
             (json-serialize
              (pcase k
                (1 '((hook_event_name . "UserPromptSubmit") (prompt . "go")))
                (2 '((hook_event_name . "PostToolUse") (tool_name . "Bash") (tool_input (command . "ls"))))
                (3 '((hook_event_name . "Stop") (last_assistant_message . "done")))
                (4 '((hook_event_name . "Notification") (notification_type . "permission_prompt")))
                (5 '((hook_event_name . "Notification") (notification_type . "idle_prompt")))
                (6 '((hook_event_name . "PreToolUse") (tool_name . "Bash")))
                (7 '((hook_event_name . "SessionStart") (source . "compact")))
                (_ '((hook_event_name . "PermissionRequest") (tool_name . "Bash")
                     (tool_input (command . "rm"))))))))))

(defun sources-test--piccione (_source n)
  "What the program of the guide can say: the Nth line."
  (pcase (% n 6)
    (0 "dice ciao")
    (1 "fatto")
    (2 "boh")
    (_ (format "chiede %s posso?" (mestiere-contract-id (% n 3))))))

(mestiere-contract "loop" (mestiere-loop "s") #'sources-test--loop)
(mestiere-contract "acp" (mestiere-acp '((cwd . "/w") (mcpServers . []))) #'sources-test--acp)
(mestiere-contract "hooks" (mestiere-hooks) #'sources-test--hooks)
(mestiere-contract "piccione" (piccione) #'sources-test--piccione)

;;;; Examples: what is of one source

(defun sources-test--moves (source &rest news)
  "The moves of the last of NEWS, after the others have come to SOURCE."
  (cdr (seq-reduce (lambda (before one) (mestiere-after (car before) one)) news (list source))))

(ert-deftest loop-hears-no-tool-of-a-past-turn ()
  "What a tool gives when its turn is stopped, and another is at work, is not of the new one."
  (let ((call '(heard nil (("c1" "read_file" "{}")) ((role . "assistant")))))
    (should-not (sources-test--moves (mestiere-loop "s") '(begin) '(say "a") `(came 1 ,call) '(stop)
                                     '(say "b") `(came 2 ,call) '(came 1 (gave t "old"))))
    (should (sources-test--moves (mestiere-loop "s") '(begin) '(say "a") `(came 1 ,call) '(stop)
                                 '(say "b") `(came 2 ,call) '(came 2 (gave t "new"))))))

(ert-deftest acp-leaves-nobody-without-an-answer ()
  "A turn that ends with a request open: the agent is told that nobody will answer it."
  (should (equal (sources-test--moves
                  (mestiere-acp nil) '(begin) '(came 1 ((id . 0) (result)))
                  '(came 1 ((id . 1) (result (sessionId . "s")))) '(say "go")
                  '(came 1 ((id . 7) (method . "session/request_permission")
                            (params (toolCall (title . "Bash")) (options . []))))
                  '(came 1 ((id . 2) (result (stopReason . "end_turn")))))
                 '((send 1 ((jsonrpc . "2.0") (id . 7) (result (outcome (outcome . "cancelled")))))
                   (tell (answered 7 nil))
                   (tell (done t))))))

(ert-deftest acp-says-when-it-took-another-mode ()
  "Asked for a mode, the agent takes another, and says so before it answers."
  (let ((begun (list '(begin) '(came 1 ((id . 0) (result)))
                     '(came 1 ((id . 1) (result (sessionId . "s")))) '(mode "auto"))))
    (should (equal (apply #'sources-test--moves (mestiere-acp nil)
                          (append begun '((came 1 ((id . 2) (result))))))
                   '((tell (mode "auto")))))
    (should (equal (apply #'sources-test--moves (mestiere-acp nil)
                          (append begun
                                  (list (list 'came 1 (sources-test--update
                                                       '((sessionUpdate . "current_mode_update")
                                                         (currentModeId . "default"))))
                                        '(came 1 ((id . 2) (result))))))
                   '((tell (note "the agent took default, not auto")))))))

(ert-deftest hooks-hear-the-key-you-answer-with ()
  "In a terminal your answer is a key: it closes what was asked, and it is nothing otherwise."
  (let ((asked '(came 1 (hook "{\"hook_event_name\":\"PermissionRequest\",\"tool_name\":\"Bash\"}"))))
    (should (equal (sources-test--moves (mestiere-hooks) '(begin) asked '(came 1 (key)))
                   '((tell (answered hook t)))))
    (should-not (sources-test--moves (mestiere-hooks) '(begin) '(came 1 (key))))))

;;;; The guide

(defun sources-test--text (file)
  "The text of FILE of this repository."
  (let ((test (file-name-directory (locate-library "sources-test"))))
    (with-temp-buffer
      (insert-file-contents (expand-file-name file (expand-file-name ".." test)))
      (buffer-string))))

(defun sources-test--forms (text)
  "The definitions in TEXT, of Emacs Lisp or of a page, as they are written."
  (seq-filter (lambda (form) (string-match-p "\\`(\\(defun\\|cl-defmethod\\) " form))
              (seq-map #'string-trim (split-string text "\n\n\\|#\\+\\(begin\\|end\\)_src.*\n"))))

(ert-deftest guide-has-the-code-that-is-tried ()
  "The definitions in the pages are those of campione/, and of piccione.el all."
  (let ((piccione (sources-test--forms (sources-test--text "campione/piccione.el")))
        (page (sources-test--forms (sources-test--text "sito/03-una-fonte.org")))
        (guida (sources-test--forms (sources-test--text "campione/guida.el")))
        (first (sources-test--forms (sources-test--text "sito/01-guidare.org"))))
    (should (= (length piccione) 6))
    (should-not (seq-difference piccione page))
    (should-not (seq-difference page piccione))
    (should (= (length first) 2))
    (should-not (seq-difference first guida))))

(provide 'sources-test)
;;; sources-test.el ends here
