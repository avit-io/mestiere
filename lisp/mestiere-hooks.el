;;; mestiere-hooks.el --- Hooks in the style of Claude Code, read into events  -*- lexical-binding: t; -*-

;;; Commentary:
;; An agent in its terminal runs a command at some of its events, a hook, and gives it a JSON.
;; The names and the fields are those of Claude Code; Qwen Code and Codex have the same for the
;; events they have.  How an agent is given the hooks, and how they reach who listens, is of the
;; agent and of who listens: not here.
;;
;; The source is (hooks RUN ASKING ALIVE).  What comes is (hook JSON), or (key), a key of yours
;; that answers in its terminal.  It sends (type TEXT), to the terminal.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'mestiere-events)
(require 'mestiere-source)

;; What a garzone tells.  Start and end are of the session; compact is that it made a summary of
;; the conversation to go on with, by itself or because you asked; prompt is a message of yours, TEXT,
;; or a turn it begins by itself; tool is a tool that has finished, well or badly, and INPUT is
;; what it was given, an object as an alist; permission is that it needs leave to use TOOL with
;; INPUT; notice is a notification of KIND; stop is the end of a turn, and TEXT what it answered.
;; What an agent does not say is the empty string, or nil for INPUT.
(sinopia-defdata mestiere-hook
  (start)
  (compact)
  (prompt text)
  (tool tool input)
  (permission tool input)
  (notice kind)
  (stop text)
  (end))

(defconst mestiere-hook-names
  '(("SessionStart" . start)
    ("UserPromptSubmit" . prompt)
    ("PostToolUse" . tool)
    ("PostToolUseFailure" . tool)
    ("PostToolBatch" . tool)
    ("PermissionRequest" . permission)
    ("Notification" . notice)
    ("Stop" . stop)
    ("StopFailure" . stop)
    ("Interrupt" . stop)
    ("SessionEnd" . end))
  "The events of Claude Code that are listened to, each with what it is read as.")

(defconst mestiere-hook-asking
  '("permission_prompt" "elicitation_dialog" "elicitation_url_dialog" "agent_needs_input")
  "The kinds of notification that say the agent cannot go on without you.")

(defun mestiere-hook--parse (string)
  "The event that STRING says, the JSON a hook is given; or an error."
  (let* ((object (json-parse-string string :object-type 'alist :null-object nil))
         (text (lambda (key)
                 (let ((value (alist-get key object)))
                   (if (stringp value) value (signal 'wrong-type-argument (list key value))))))
         ;; These say more of the event, and it is one without them.
         (said (lambda (key) (let ((value (alist-get key object))) (if (stringp value) value ""))))
         (input (let ((value (alist-get 'tool_input object))) (and (listp value) value))))
    (pcase-exhaustive (cdr (assoc (funcall text 'hook_event_name) mestiere-hook-names))
      ;; The hook of a session that begins is run after a summary too, in the middle of a turn.
      ('start (if (equal (funcall said 'source) "compact")
                  (mestiere-hook-compact)
                (mestiere-hook-start)))
      ('prompt (mestiere-hook-prompt (funcall said 'prompt)))
      ('tool (mestiere-hook-tool (funcall said 'tool_name) input))
      ('permission (mestiere-hook-permission (funcall text 'tool_name) input))
      ('notice (mestiere-hook-notice (funcall text 'notification_type)))
      ('stop (mestiere-hook-stop (funcall said 'last_assistant_message)))
      ('end (mestiere-hook-end)))))

(defun mestiere-hook--render (event)
  "EVENT as the JSON of a hook, with the fields that say it and no other."
  (let ((named (lambda (kind) (car (rassq kind mestiere-hook-names)))))
    (json-serialize
     (pcase-exhaustive event
       (`(,(and kind (or 'tool 'permission)) ,tool ,input)
        `((hook_event_name . ,(funcall named kind)) (tool_name . ,tool) (tool_input . ,input)))
       ('(compact) `((hook_event_name . ,(funcall named 'start)) (source . "compact")))
       (`(prompt ,text) `((hook_event_name . ,(funcall named 'prompt)) (prompt . ,text)))
       (`(stop ,text)
        `((hook_event_name . ,(funcall named 'stop)) (last_assistant_message . ,text)))
       (`(notice ,kind)
        `((hook_event_name . ,(funcall named 'notice)) (notification_type . ,kind)))
       (`(,kind) `((hook_event_name . ,(funcall named kind))))))))

(defconst mestiere-hook-codec
  (sinopia-codec
   :name 'mestiere-hook-codec
   :parse #'mestiere-hook--parse
   :render #'mestiere-hook--render
   :gen (sinopia-gen-one-of
         (list (sinopia-gen-element (list (mestiere-hook-start) (mestiere-hook-compact)
                                          (mestiere-hook-end)))
               (sinopia-gen-map #'mestiere-hook-prompt (sinopia-gen-string "ab \nè"))
               (sinopia-gen-map #'mestiere-hook-stop (sinopia-gen-string "ab \nè"))
               (sinopia-gen-map
                (pcase-lambda (`(,make ,tool ,input)) (funcall make tool input))
                (sinopia-gen-tuple
                 (list (sinopia-gen-element (list #'mestiere-hook-permission #'mestiere-hook-tool))
                       (sinopia-gen-element '("Bash" "Edit" "Write" "mcp__files__read"))
                       (sinopia-gen-element
                        '(nil ((command . "rm -rf \"build\"\nls") (timeout . 5))
                              ((file_path . "/w/api/a.el") (content . "é\n"))
                              ((edits . [((old . "a") (new . "b"))])))))))
               (sinopia-gen-map #'mestiere-hook-notice
                                (sinopia-gen-element (append mestiere-hook-asking
                                                             '("idle_prompt" "auth_success")))))))
  "An event of a garzone: the JSON a hook of Claude Code is given, and the event.
Of the JSON only what says the event is read.  An event it is not listened to
is not read, and neither is one that lacks the field that says it.")

(defun mestiere-hook-told (event)
  "What EVENT, of a hook, says in the language of every garzone: a list.
An agent in its terminal does not say when you answer.  The key you answer with
does, the (key) that comes, and whatever comes after a request closes
it.  But a notification does not: if it asks, it is one more
request, and the first that was asked is the one that is said; if it does not,
it is nothing.  Nor is a summary: who worked works, and who was idle is idle.
A request has what the tool is given where ACP has it."
  (let ((closed (mestiere-told-answered 'hook t)))
    (pcase-exhaustive event
      (`(start) (list (mestiere-told-ready nil nil)))
      (`(compact) nil)
      (`(prompt ,text) (list closed (mestiere-told-said text)))
      (`(tool ,tool ,input)
       (append (list closed)
               (and (not (string-empty-p tool))
                    (list (mestiere-told-use tool (json-serialize input))))
               (list (mestiere-told-result t ""))))
      (`(permission ,tool ,input)
       (list closed (mestiere-told-ask 'hook tool `((toolCall (rawInput . ,input))))))
      (`(notice ,kind)
       (and (member kind mestiere-hook-asking) (list (mestiere-told-ask 'hook nil nil))))
      (`(stop ,text)
       (append (and (not (string-blank-p text)) (list (mestiere-told-reply text)))
               (list (mestiere-told-done t))))
      (`(end) (list (mestiere-told-end))))))

;;;; The source

(defun mestiere-hooks ()
  "An agent in its terminal that has not begun."
  (list 'hooks 0 nil nil))

(cl-defmethod mestiere-tells ((_source (head hooks)))
  "What the hooks tell."
  '(ready said reply use result ask answered done end))

(cl-defmethod mestiere-asked ((source (head hooks)))
  "The one request, as an agent in its terminal does not name it."
  (and (nth 2 source) '(hook)))

(cl-defmethod mestiere-can ((_source (head hooks)))
  "What one can do from outside the terminal: say a line."
  '(say))

(cl-defmethod mestiere-after ((source (head hooks)) news)
  "The agent in its terminal, SOURCE, after NEWS.
A permission is answered in the terminal, a turn is stopped there: not here.
And nothing is typed to who asks: it would be taken for your answer."
  (pcase-let ((`(hooks ,run ,asking ,alive) source))
    (pcase news
      (`(begin) (list (list 'hooks (1+ run) nil t) (mestiere-move-tell (mestiere-told-ready nil nil))))
      ((guard (not alive)) (list source))
      ((and `(say ,text) (guard (not asking))) (list source (mestiere-move-send run (list 'type text))))
      ((and `(came ,(pred (equal run)) (key)) (guard asking))
       (list (list 'hooks run nil t) (mestiere-move-tell (mestiere-told-answered 'hook t))))
      (`(came ,(pred (equal run)) (hook ,json))
       (pcase (sinopia-codec-read mestiere-hook-codec json)
         (`(ok (end)) (list (list 'hooks run nil nil) (mestiere-move-tell (mestiere-told-end))))
         (`(ok ,event)
          (let ((events (mestiere-hook-told event)))
            (cons (list 'hooks run
                        (seq-reduce (lambda (asking event)
                                      (pcase (car event) ('ask t) ((or 'answered 'done 'ready) nil)
                                             (_ asking)))
                                    events asking)
                        t)
                  (seq-map #'mestiere-move-tell events))))
         (_ (list source))))
      (`(ended ,(pred (equal run)) ,_) (list (list 'hooks run nil nil) (mestiere-move-tell (mestiere-told-end))))
      (_ (list source)))))

(provide 'mestiere-hooks)
;;; mestiere-hooks.el ends here
