;;; reading-test.el --- What an agent says, read  -*- lexical-binding: t; -*-

;;; Commentary:
;; The messages are those Claude Code and Qwen Code gave, one day.  They were tests of Ponteggio.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-codec)
(require 'sinopia-law)
(require 'mestiere)

(seq-do #'sinopia-law-ert (sinopia-codec-laws mestiere-hook-codec))

(defun mestiere-test--acp (json)
  "JSON, a message of ACP, as the `acp' library reads it."
  (json-parse-string json :object-type 'alist :null-object nil :false-object nil))

(defun mestiere-test--update (json)
  "The events of a session/update whose update is JSON."
  (mestiere-acp-read
   (mestiere-test--acp
    (concat "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s-1\","
            "\"update\":" json "}}"))))

(ert-deftest acp-reads-what-an-agent-says ()
  "Messages as Qwen Code 0.27.4 and claude-agent-acp 0.107.0 sent them, cut short."
  (let ((update #'mestiere-test--update))
    ;; Text comes in pieces, and each is a reply; what the agent thinks is none.
    (should (equal (funcall update "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Ho \"}}")
                   '((reply "Ho "))))
    (should (equal (funcall update "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"\"}}")
                   nil))
    (should (equal (funcall update "{\"sessionUpdate\":\"agent_thought_chunk\",\"content\":{\"type\":\"text\",\"text\":\"hm\"}}")
                   nil))
    ;; A tool is called, and given its input; a call that is still pending says nothing more.
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"call_1\",\"status\":\"pending\",
\"title\":\"WriteFile\",\"content\":[],\"locations\":[],\"kind\":\"edit\",\"rawInput\":{\"file_path\":\"b.txt\"},
\"_meta\":{\"toolName\":\"write_file\"}}")
                   '((use "WriteFile" "{\"file_path\":\"b.txt\"}"))))
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"t\",\"title\":\"Read File\",\"rawInput\":{}}")
                   '((use "Read File" ""))))
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"call_1\",\"status\":\"in_progress\"}")
                   nil))
    ;; It has completed: what it gave, and the change it made, as a unified diff.
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"call_2\",\"status\":\"completed\",
\"content\":[{\"type\":\"diff\",\"path\":\"/p/calc.py\",\"oldText\":\"def add(a, b):\\n    return a - b\\n\",
\"newText\":\"def add(a, b):\\n    return a + b\\n\"}]}")
                   '((change "/p/calc.py" "--- /p/calc.py\n+++ /p/calc.py\n@@ -1,2 +1,2 @@\n def add(a, b):\n-    return a - b\n+    return a + b\n")
                     (result t ""))))
    ;; A file that was not there.
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"t\",\"status\":\"completed\",
\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"written\"}},
{\"type\":\"diff\",\"path\":\"/p/b.txt\",\"oldText\":null,\"newText\":\"hi\"}]}")
                   '((change "/p/b.txt" "--- /p/b.txt\n+++ /p/b.txt\n@@ -0,0 +1,1 @@\n+hi\n")
                     (result t "written"))))
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"t\",\"status\":\"failed\",
\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"one\"}},
{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"two\"}}]}")
                   '((result nil "one\ntwo"))))
    ;; Claude Code tells the diff of what it is to do, and then, with the answer of the tool,
    ;; of what it did: only that is a change.
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Edit\"}},\"toolCallId\":\"t\",
\"sessionUpdate\":\"tool_call_update\",\"content\":[{\"type\":\"diff\",\"path\":\"/p/a\",\"oldText\":\"x\",\"newText\":\"y\"}]}")
                   nil))
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Edit\",\"toolResponse\":{\"filePath\":\"/p/a\"}}},
\"toolCallId\":\"t\",\"sessionUpdate\":\"tool_call_update\",
\"content\":[{\"type\":\"diff\",\"path\":\"/p/a\",\"oldText\":\"x\",\"newText\":\"y\"}]}")
                   '((change "/p/a" "--- /p/a\n+++ /p/a\n@@ -1,1 +1,1 @@\n-x\n+y\n"))))
    ;; Its old text is only the lines around the change: the lines are those of its hunks.
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Edit\",\"toolResponse\":{\"filePath\":\"/p/n\",
\"structuredPatch\":[{\"oldStart\":5,\"oldLines\":3,\"newStart\":5,\"newLines\":3,\"lines\":[\" l5\",\"-l6\",\"+six\",\" l7\"]}]}}},
\"toolCallId\":\"t\",\"sessionUpdate\":\"tool_call_update\",
\"content\":[{\"type\":\"diff\",\"path\":\"/p/n\",\"oldText\":\"l5\\nl6\\nl7\",\"newText\":\"l5\\nsix\\nl7\"}]}")
                   '((change "/p/n" "--- /p/n\n+++ /p/n\n@@ -5,3 +5,3 @@\n l5\n-l6\n+six\n l7\n"))))
    ;; A plan, as Qwen Code tells its todos.
    (should (equal (funcall update "{\"sessionUpdate\":\"plan\",\"entries\":[
{\"content\":\"read calc.py\",\"priority\":\"medium\",\"status\":\"completed\",\"_meta\":{\"qwenTodo\":{\"id\":\"1\"}}},
{\"content\":\"fix calc.py\",\"priority\":\"medium\",\"status\":\"in_progress\"}]}")
                   '((plan (("completed" . "read calc.py") ("in_progress" . "fix calc.py"))))))
    ;; A helper of Claude Code: its call, what it does on the way, and its call completed.
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Agent\"}},\"toolCallId\":\"toolu_h\",
\"sessionUpdate\":\"tool_call\",\"rawInput\":{\"description\":\"Read calc.py\"},\"status\":\"pending\",\"title\":\"Task\",\"kind\":\"think\"}")
                   '((helper "toolu_h" "Read calc.py"))))
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Read\",\"parentToolUseId\":\"toolu_h\"}},
\"toolCallId\":\"toolu_r\",\"sessionUpdate\":\"tool_call\",\"rawInput\":{\"file_path\":\"calc.py\"},\"title\":\"Read calc.py\"}")
                   '((aside "toolu_h" (use "Read calc.py" "{\"file_path\":\"calc.py\"}")))))
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Agent\"}},\"toolCallId\":\"toolu_h\",
\"sessionUpdate\":\"tool_call_update\",\"status\":\"completed\",
\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"Line 2 subtracts.\"}}]}")
                   '((helped "toolu_h" t "Line 2 subtracts."))))
    ;; What is not an event is none, whatever it is.
    (should (equal (seq-mapcat update '("{\"sessionUpdate\":\"usage_update\",\"used\":1,\"size\":2}"
                                        "{\"sessionUpdate\":\"available_commands_update\",\"availableCommands\":[]}"
                                        "{\"sessionUpdate\":\"user_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"x\"}}"
                                        "{\"sessionUpdate\":\"plan\",\"entries\":\"no\"}"
                                        "{}" "42" "[1]"))
                   nil))
    (should (equal (mestiere-acp-read (mestiere-test--acp "{\"jsonrpc\":\"2.0\",\"method\":\"_auth/status_update\",\"params\":{}}"))
                   nil))))

(ert-deftest acp-reads-what-is-asked ()
  "Leave asked as Qwen Code asked it, and the answer chosen by its kind."
  (let* ((message (mestiere-test--acp "{\"jsonrpc\":\"2.0\",\"id\":0,\"method\":\"session/request_permission\",
\"params\":{\"sessionId\":\"s\",\"options\":[{\"optionId\":\"proceed_always\",\"name\":\"Allow All Edits\",\"kind\":\"allow_always\"},
{\"optionId\":\"proceed_once\",\"name\":\"Allow\",\"kind\":\"allow_once\"},
{\"optionId\":\"cancel\",\"name\":\"Reject\",\"kind\":\"reject_once\"}],
\"toolCall\":{\"toolCallId\":\"call_p\",\"status\":\"pending\",\"title\":\"Writing to b.txt\",\"kind\":\"edit\"}}}"))
         (events (mestiere-acp-read message)))
    (pcase-let ((`((ask ,id ,tool ,request)) events))
      (should (equal (list id tool) '(0 "Writing to b.txt")))
      (let ((options (append (alist-get 'options request) nil)))
        (should (equal (mestiere-acp--option options t) "proceed_once"))
        (should (equal (mestiere-acp--option options nil) "cancel"))
        (should (equal (mestiere-acp--option options 'always) "proceed_always"))
        (should (equal (mestiere-acp--option nil t) nil))))
    ;; Another request is no event: it is answered that it is not known.
    (should (equal (mestiere-acp-read (mestiere-test--acp "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"craft/drainMidTurnQueue\",\"params\":{}}"))
                   nil))))

(ert-deftest state-works-while-a-helper-does ()
  "The turn ends with a helper still at work: the session works until it is back."
  (let ((after (lambda (events)
                 (seq-reduce #'mestiere-state-after events (list (mestiere-state-idle))))))
    (should (equal (funcall after '((said "x") (helper "t-2" "read") (done t)))
                   '((working) (helper "t-2" "read"))))
    (should (equal (funcall after '((said "x") (helper "t-2" "read") (done t)
                                    (helped "t-2" t "ok") (reply "so") (done t)))
                   '((idle))))
    ;; A request while a helper works: it waits, and the answer leaves the helper.
    (should (equal (funcall after '((helper "t-2" "read") (ask 1 "Bash" nil)))
                   '((waiting "Bash") (helper "t-2" "read") (ask 1 "Bash" nil))))
    (should (equal (funcall after '((helper "t-2" "read") (ask 1 "Bash" nil) (answered 1 t)))
                   '((working) (helper "t-2" "read"))))
    (should (equal (funcall after '((helper "t-2" "read") (end))) '((gone))))))

(ert-deftest state-knows-what-is-asked ()
  "Two requests, answered the second first: it waits until both are."
  (let ((after (lambda (events)
                 (seq-reduce #'mestiere-state-after events (list (mestiere-state-idle))))))
    (should (equal (funcall after '((said "x") (ask 1 "Write" nil) (ask 2 "Bash" nil)))
                   '((waiting "Write") (said "x") (ask 1 "Write" nil) (ask 2 "Bash" nil))))
    ;; What you said is the turn: it is there until the turn ends.
    (should (equal (funcall after '((said "x") (reply "y"))) '((working) (said "x"))))
    (should (equal (funcall after '((said "x") (reply "y") (done t))) '((idle))))
    (should (equal (funcall after '((ask 1 "Write" nil) (ask 2 "Bash" nil) (reply "so")
                                    (answered 2 t)))
                   '((waiting "Write") (ask 1 "Write" nil))))
    (should (equal (funcall after '((ask 1 "Write" nil) (ask 2 "Bash" nil)
                                    (answered 2 t) (answered 1 nil)))
                   '((working))))
    ;; The end of the turn, and of the process, take what was asked with them.
    (should (equal (funcall after '((ask 1 "Write" nil) (done t))) '((idle))))
    (should (equal (funcall after '((ask 1 "Write" nil) (end))) '((gone))))))

(defun mestiere-test--apply (old patch)
  "OLD, a list of lines, after PATCH, a unified diff of one hunk.
Nil if the lines the patch says were there are not."
  (pcase-let* ((`(,_ ,_ ,header . ,body) (split-string patch "\n" t))
               (`(,from ,count)
                (and (string-match "^@@ -\\([0-9]+\\),\\([0-9]+\\)" header)
                     (list (string-to-number (match-string 1 header))
                           (string-to-number (match-string 2 header)))))
               (start (if (zerop count) from (1- from)))
               (side (lambda (marks)
                       (seq-map (lambda (line) (substring line 1))
                                (seq-filter (lambda (line) (memq (aref line 0) marks)) body)))))
    (and (equal (seq-subseq old start (+ start count)) (funcall side '(?\s ?-)))
         (append (seq-take old start) (funcall side '(?\s ?+)) (seq-drop old (+ start count))))))

(sinopia-law-ert
 (sinopia-law 'acp-patch-gives-the-new-text
              "The patch of a change, applied to the old text, gives the new: no line lost or moved."
              (list (sinopia-gen-list (sinopia-gen-element '("a" "b" "c" "")))
                    (sinopia-gen-list (sinopia-gen-element '("a" "b" "c" ""))))
              (lambda (old new)
                (let ((text (lambda (lines) (and lines (concat (string-join lines "\n") "\n")))))
                  (equal (mestiere-test--apply
                          old (mestiere-acp-patch
                               `((path . "f") (oldText . ,(funcall text old))
                                 (newText . ,(or (funcall text new) "")))))
                         new)))))

(ert-deftest acp-patch-is-the-lines-that-changed ()
  "The diff of a change: the lines that changed, and three around them."
  (let ((patch (lambda (old new)
                 (mestiere-acp-patch `((path . "f") (oldText . ,old) (newText . ,new)))))
        (numbered (lambda (letter changed)
                    (mapconcat (lambda (n) (if (equal n changed) "b5" (format "%s%d" letter n)))
                               (number-sequence 1 10) "\n"))))
    ;; One line of ten: where it is, not from the first.
    (should (equal (funcall patch (funcall numbered "a" nil) (funcall numbered "a" 5))
                   "--- f\n+++ f\n@@ -2,7 +2,7 @@\n a2\n a3\n a4\n-a5\n+b5\n a6\n a7\n a8\n"))
    ;; A line added, with what is around it.
    (should (equal (funcall patch "a1\na2\na3\na4\n" "a1\na2\nX\na3\na4\n")
                   "--- f\n+++ f\n@@ -1,4 +1,5 @@\n a1\n a2\n+X\n a3\n a4\n"))
    ;; A line taken away at the end.
    (should (equal (funcall patch "a1\na2\n" "a1\n")
                   "--- f\n+++ f\n@@ -1,2 +1,1 @@\n a1\n-a2\n"))
    ;; A file that was not there.
    (should (equal (funcall patch nil "x\ny\n") "--- f\n+++ f\n@@ -0,0 +1,2 @@\n+x\n+y\n"))))

(provide 'reading-test)
;;; reading-test.el ends here
