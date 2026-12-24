;;; sources-test.el --- The sources that are here, tried  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of docs/design.org, on each source, and on the one of the guide.  And what no law says,
;; because it is of one source only: that is an example.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)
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

(defun sources-test--line (message)
  "MESSAGE, an alist, as the line an agent writes."
  (json-serialize message))

(defun sources-test--acp (source n)
  "What can come to SOURCE, that speaks ACP: the Nth line."
  (sources-test--line (sources-test--message source n)))

(defun sources-test--message (source n)
  "The message of the Nth line that can come to SOURCE."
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
(mestiere-contract "acp" (mestiere-acp "/w") #'sources-test--acp)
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

(defun sources-test--acp-moves (&rest news)
  "The moves of the last of NEWS, to an agent that speaks ACP.
A message is that it came, and what goes to the agent is read again."
  (seq-map (lambda (move)
             (pcase move
               (`(send ,run ,line)
                (list 'send run (json-parse-string line :object-type 'alist :null-object nil)))
               (_ move)))
           (apply #'sources-test--moves (mestiere-acp "/w")
                  (seq-map (lambda (one)
                             (if (consp (car one)) (mestiere-news-came 1 (sources-test--line one)) one))
                           news))))

(defconst sources-test--begun
  '((begin) ((id . 0) (result)) ((id . 1) (result (sessionId . "s"))))
  "What happens to an agent that speaks ACP until it is ready.")

(ert-deftest acp-says-who-asks-and-where ()
  "The first messages: who speaks, what it can do, the folder without a slash, the tools."
  (let* ((source (mestiere-acp "/w/api/" [((name . "t"))] nil '("ponteggio" "0.1.0")))
         (begun (mestiere-after source '(begin))))
    (should (equal (cdr begun)
                   '((send 1 "{\"jsonrpc\":\"2.0\",\"method\":\"initialize\",\"id\":0,\"params\":{\"clientInfo\":{\"name\":\"ponteggio\",\"version\":\"0.1.0\"},\"protocolVersion\":1,\"clientCapabilities\":{\"fs\":{\"readTextFile\":false,\"writeTextFile\":false}}}}"))))
    (should (equal (cdr (mestiere-after (car begun) '(came 1 "{\"id\":0,\"result\":{}}")))
                   '((send 1 "{\"jsonrpc\":\"2.0\",\"method\":\"session/new\",\"id\":1,\"params\":{\"cwd\":\"/w/api\",\"mcpServers\":[{\"name\":\"t\"}]}}"))))
    ;; Other tools, from the next run on.
    (should (equal (nth 2 (mestiere-acp-with source [])) (nth 2 (mestiere-acp "/w/api" nil nil '("ponteggio" "0.1.0")))))))

(ert-deftest acp-leaves-nobody-without-an-answer ()
  "A turn that ends with a request open: the agent is told that nobody will answer it."
  (should (equal (apply #'sources-test--acp-moves
                        (append sources-test--begun
                                '((say "go")
                                  ((id . 7) (method . "session/request_permission")
                                   (params (toolCall (title . "Bash")) (options . [])))
                                  ((id . 2) (result (stopReason . "end_turn"))))))
                 '((send 1 ((jsonrpc . "2.0") (id . 7) (result (outcome (outcome . "cancelled")))))
                   (tell (answered 7 nil))
                   (tell (done t))))))

(ert-deftest acp-says-when-it-took-another-mode ()
  "The mode one asked for is told once, when the agent answers; another, as soon as it says it."
  (let ((asked (append sources-test--begun '((mode "auto"))))
        (took (lambda (mode) (sources-test--update `((sessionUpdate . "current_mode_update")
                                                     (currentModeId . ,mode)))))
        (yes '((id . 2) (result)))
        (no '((id . 2) (error (message . "No such mode"))))
        (moves #'sources-test--acp-moves))
    (should (equal (apply moves (append asked (list yes))) '((tell (mode "auto")))))
    (should (equal (apply moves (append asked (list (funcall took "auto")))) nil))
    (should (equal (apply moves (append asked (list (funcall took "auto") yes))) '((tell (mode "auto")))))
    (should (equal (apply moves (append asked (list (funcall took "default")))) '((tell (mode "default")))))
    (should (equal (apply moves (append asked (list (funcall took "default") yes)))
                   '((tell (note "the agent took default, not auto")))))
    (should (equal (apply moves (append asked (list no))) '((tell (note "No such mode")))))))

(ert-deftest acp-says-why-what-was-asked-has-failed ()
  "A process that ends with something asked of it: one reads that it ended, and why if it is known."
  (should (equal (sources-test--acp-moves '(begin) '(ended 1 "exited with code 1"))
                 '((tell (note "Agent process ended before completing request: exited with code 1"))
                   (tell (end)))))
  (should (equal (apply #'sources-test--acp-moves (append sources-test--begun '((ended 1 "killed"))))
                 '((tell (end))))))

(defun sources-test--broken (n)
  "A line that is not as it should be: the Nth.
It is a message where a value, one or another, is of another kind; or no message."
  (let* ((kinds '("7" "\"x\"" "[]" "{}" "[1,{}]" "null" "true"))
         (kind (nth (% n (length kinds)) kinds))
         (whole ["{\"id\":@}" "{\"id\":0,\"result\":@}" "{\"id\":1,\"result\":@}" "{\"id\":2,\"result\":@}"
                 "{\"id\":1,\"result\":{\"sessionId\":\"s\",\"modes\":@}}"
                 "{\"id\":1,\"result\":{\"sessionId\":\"s\",\"modes\":{\"availableModes\":@}}}"
                 "{\"id\":2,\"error\":@}" "{\"id\":2,\"error\":{\"message\":@}}" "{\"method\":@}"
                 "{\"method\":\"session/update\",\"params\":@}"
                 "{\"method\":\"session/update\",\"params\":{\"update\":@}}"
                 "{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"tool_call\",\"rawInput\":@}}}"
                 "{\"method\":\"session/update\",\"params\":{\"update\":{\"sessionUpdate\":\"tool_call_update\",\"status\":\"completed\",\"content\":@}}}"
                 "{\"id\":9,\"method\":\"session/request_permission\",\"params\":@}"
                 "{\"id\":9,\"method\":\"session/request_permission\",\"params\":{\"toolCall\":{\"title\":\"x\"},\"options\":@}}"
                 "{\"id\":@,\"method\":\"session/request_permission\",\"params\":{\"toolCall\":{\"title\":\"x\"}}}"
                 "@" "" "{" "npm warn"]))
    (string-replace "@" kind (aref whole (% (/ n (length kinds)) (length whole))))))

(sinopia-law-ert
 (sinopia-law 'acp-no-line-breaks-it
              "Whatever the agent writes, a message or not, it is read without an error."
              (list (sinopia-gen-list (sinopia-gen-element (number-sequence 0 279))))
              (lambda (numbers)
                (let ((live (lambda (news) (seq-reduce (lambda (source one) (car (mestiere-after source one)))
                                                       news (mestiere-acp "/w"))))
                      (lines (seq-map (lambda (n) (mestiere-news-came 1 (sources-test--broken n))) numbers))
                      (begun (seq-map (lambda (one)
                                        (if (consp (car one)) (mestiere-news-came 1 (sources-test--line one)) one))
                                      sources-test--begun)))
                  (and (funcall live (cons '(begin) lines))
                       (funcall live (append begun '((say "go")) lines '((answer 9 t)) lines '((stop)) lines '((ended 1 nil)))))))))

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
