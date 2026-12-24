;;; mestiere-acp.el --- The Agent Client Protocol, read into events  -*- lexical-binding: t; -*-

;;; Commentary:
;; An agent that speaks ACP, the Agent Client Protocol, is a program that takes a line and gives
;; lines.  That they are messages of JSON-RPC, which one answers which, and what is in them, is
;; known here and nowhere else: what comes is a line, and what it sends is a line, a text.
;;
;; The source is (acp RUN SETUP CONVERSATION PHASE NEXT SENT ASKED).  SETUP is what the session is
;; asked with, an alist: who asks, the folder and the servers of tools.  CONVERSATION is what the
;; agent calls it, or nil.  PHASE is `out', `beginning' or `ready'.  SENT are the requests with no
;; answer, (ID . WHAT), and ASKED those of the agent, (ID . OPTIONS).

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)
(require 'mestiere-events)
(require 'mestiere-source)

(defun mestiere-acp--text (value)
  "VALUE if it is a string, and the empty string if it is not."
  (if (stringp value) value ""))

(defun mestiere-acp--lines (text)
  "The lines of TEXT, or none if it is no string, or empty."
  (and (stringp text) (not (string-empty-p text))
       (split-string (string-remove-suffix "\n" text) "\n")))

(defun mestiere-acp--ends-p (text)
  "Whether TEXT ends with a newline, or has no line to end."
  (or (not (stringp text)) (string-empty-p text) (string-suffix-p "\n" text)))

(defun mestiere-acp--common (one two)
  "How many lines ONE and TWO, lists of lines, have the same from their start."
  (named-let count ((one one) (two two) (same 0))
    (if (and one two (equal (car one) (car two)))
        (count (cdr one) (cdr two) (1+ same))
      same)))

(defun mestiere-acp-patch (diff)
  "DIFF, what ACP says of a file that changes, as a unified diff.
DIFF has the path, the old text, if the file was there, and the new.  The diff
is a hunk: the lines that changed, and three lines around them.  If only one of
the two ends with a newline, that is a change too: the last line of the other
says that it has none, as in every unified diff."
  ;; shortcut: one hunk, however far apart the changes are; a hunk each when they are far.
  ;; And if an agent gives a piece of the file, not all of it, lines count from the piece.
  (let* ((file (alist-get 'path diff))
         (old-text (alist-get 'oldText diff))
         (new-text (alist-get 'newText diff))
         ;; If neither has it nothing is said: a piece of a file has no newline either.
         (alike (or (null (mestiere-acp--lines old-text))
                    (eq (mestiere-acp--ends-p old-text) (mestiere-acp--ends-p new-text))))
         (lines-of (lambda (text)
                     (let ((lines (mestiere-acp--lines text)))
                       (if (or alike (mestiere-acp--ends-p text))
                           lines
                         (append (butlast lines)
                                 (list (concat (car (last lines)) "\n\\ No newline at end of file")))))))
         (old (funcall lines-of old-text))
         (new (funcall lines-of new-text))
         (head (mestiere-acp--common old new))
         (tail (min (mestiere-acp--common (reverse old) (reverse new))
                    (- (length old) head) (- (length new) head)))
         (before (min head 3))
         (after (min tail 3))
         (from (- head before))
         (end (- (length old) tail))
         (removed (seq-subseq old head end))
         (added (seq-subseq new head (- (length new) tail)))
         (range (lambda (count) (format "%d,%d" (if (zerop count) from (1+ from)) count)))
         (lines (lambda (mark lines) (mapconcat (lambda (line) (concat mark line "\n")) lines ""))))
    (format "--- %s\n+++ %s\n@@ -%s +%s @@\n%s%s%s%s" file file
            (funcall range (+ before (length removed) after))
            (funcall range (+ before (length added) after))
            (funcall lines " " (seq-subseq old from head))
            (funcall lines "-" removed)
            (funcall lines "+" added)
            (funcall lines " " (seq-subseq old end (+ end after))))))

(defun mestiere-acp--hunks (file hunks)
  "The unified diff of FILE whose HUNKS Claude Code gives, its structuredPatch."
  (concat (format "--- %s\n+++ %s\n" file file)
          (mapconcat (lambda (hunk)
                       (format "@@ -%s,%s +%s,%s @@\n%s"
                               (alist-get 'oldStart hunk) (alist-get 'oldLines hunk)
                               (alist-get 'newStart hunk) (alist-get 'newLines hunk)
                               (mapconcat (lambda (line) (concat line "\n"))
                                          (alist-get 'lines hunk) "")))
                     hunks "")))

(defun mestiere-acp--content (content)
  "The text of CONTENT, what a tool call of ACP gave: its parts that are text."
  (mapconcat (lambda (part) (mestiere-acp--text (alist-get 'text (alist-get 'content part))))
             (seq-filter (lambda (part) (equal (alist-get 'type part) "content")) content)
             "\n"))

(defun mestiere-acp--claude (update)
  "What Claude Code adds to UPDATE, beside the protocol: its _meta, or nil."
  (alist-get 'claudeCode (alist-get '_meta update)))

(defun mestiere-acp--helper-p (update)
  "Whether the tool call UPDATE tells of is a helper the agent sent.
Helpers are not of the protocol: Claude Code says which calls are."
  (and (member (alist-get 'toolName (mestiere-acp--claude update)) '("Agent" "Task")) t))

(defun mestiere-acp--called (update)
  "The event of a tool call that begins, UPDATE: a use, or a helper sent."
  (let ((title (mestiere-acp--text (alist-get 'title update)))
        (input (alist-get 'rawInput update)))
    (if (mestiere-acp--helper-p update)
        (mestiere-told-helper (alist-get 'toolCallId update)
                              (or (alist-get 'description input) title))
      (mestiere-told-use title (if input (json-serialize input) "")))))

(defun mestiere-acp--changes (update)
  "The changes a tool call tells, UPDATE: one for each diff, once it is done.
It is done when the call has completed, or Claude Code gives what the tool
answered; before, a diff is what the tool is to do.  Claude Code gives a diff
for each place of the file that changed, with only the lines around it as the
old text, and beside them the hunks of all: then those are the one change."
  (let* ((response (alist-get 'toolResponse (mestiere-acp--claude update)))
         (hunks (alist-get 'structuredPatch response))
         (diffs (seq-filter (lambda (part) (equal (alist-get 'type part) "diff"))
                            (alist-get 'content update))))
    (cond ((not (or (equal (alist-get 'status update) "completed") response)) nil)
          ((and diffs (vectorp hunks) (> (length hunks) 0))
           (let ((file (alist-get 'path (car diffs))))
             (list (mestiere-told-change file (mestiere-acp--hunks file hunks)))))
          (t (seq-map (lambda (diff)
                        (mestiere-told-change (alist-get 'path diff) (mestiere-acp-patch diff)))
                      diffs)))))

(defun mestiere-acp--ended (update)
  "The event of a tool call that has ended, UPDATE, well or not, in a list.
None while it has not: a result, or a helper back."
  (let ((status (alist-get 'status update)))
    (and (member status '("completed" "failed"))
         (let ((ok (equal status "completed"))
               (text (mestiere-acp--content (alist-get 'content update))))
           (list (if (mestiere-acp--helper-p update)
                     (mestiere-told-helped (alist-get 'toolCallId update) ok text)
                   (mestiere-told-result ok text)))))))

(defun mestiere-acp--update (update)
  "The events UPDATE says, a session/update of ACP, whoever says them."
  (pcase (alist-get 'sessionUpdate update)
    ("agent_message_chunk"
     (let ((text (alist-get 'text (alist-get 'content update))))
       (and (stringp text) (not (string-empty-p text)) (list (mestiere-told-reply text)))))
    ("plan"
     (list (mestiere-told-plan
            (seq-map (lambda (entry)
                       (cons (mestiere-acp--text (alist-get 'status entry))
                             (mestiere-acp--text (alist-get 'content entry))))
                     (alist-get 'entries update)))))
    ("tool_call" (list (mestiere-acp--called update)))
    ("current_mode_update"
     (let ((id (alist-get 'currentModeId update)))
       (and (stringp id) (list (mestiere-told-mode id)))))
    ("tool_call_update"
     (append (mestiere-acp--changes update) (mestiere-acp--ended update)))))

(defun mestiere-acp-read (message)
  "The events MESSAGE says, a notification or a request of an agent in ACP.
MESSAGE is as the `acp' library reads it.  Of all an agent says only what is an
event is read: what it thinks, what it spends, its commands and the like are
none, and so is what is not well formed.  What a helper does is aside."
  (pcase (sinopia-try
          (lambda ()
            (let-alist message
              (pcase .method
                ("session/update"
                 (let ((events (mestiere-acp--update .params.update))
                       (helper (alist-get 'parentToolUseId
                                          (mestiere-acp--claude .params.update))))
                   (if (stringp helper)
                       (seq-map (lambda (event) (mestiere-told-aside helper event)) events)
                     events)))
                ("session/request_permission"
                 (list (mestiere-told-ask
                        .id (mestiere-acp--text .params.toolCall.title) .params)))))))
    (`(ok ,events) events)))

;;;; The source

(defun mestiere-acp (folder &optional servers conversation client)
  "An agent that speaks ACP and has not begun, and is to work in FOLDER.
SERVERS are the servers of tools it is given, of MCP: a vector, as session/new
wants them.  With CONVERSATION, what the agent called it, it takes that one up
again.  CLIENT is who speaks to it, (NAME VERSION)."
  (list 'acp 0
        `((clientInfo . ,(pcase client
                           (`(,name ,version) `((name . ,name) (version . ,version)))
                           (_ '((name . "mestiere") (version . "0.1.0")))))
          (cwd . ,(directory-file-name (expand-file-name folder)))
          (mcpServers . ,(or servers [])))
        conversation 'out 0 nil nil))

(defun mestiere-acp-with (source servers)
  "SOURCE, given SERVERS of tools from its next run on."
  (pcase-let ((`(acp ,run ,setup . ,rest) source))
    (append (list 'acp run (append (seq-remove (lambda (one) (eq (car one) 'mcpServers)) setup)
                                   (list (cons 'mcpServers servers))))
            rest)))

(defun mestiere-acp--line (message)
  "MESSAGE as a line: every one says which JSON-RPC it is."
  (json-serialize `((jsonrpc . "2.0") . ,message)))

(defun mestiere-acp--message (line)
  "The message LINE is: an alist, or nil if it is none."
  (pcase (sinopia-try (lambda () (json-parse-string line :object-type 'alist
                                                    :null-object nil :false-object nil)))
    (`(ok ,(and message (pred consp))) message)))

(defun mestiere-acp--object (value)
  "VALUE, read from JSON, if it is an object; and nil if it is anything else.
An object is an alist, and a list of JSON is a vector."
  (and (consp value) value))

(cl-defmethod mestiere-tells ((_source (head acp)))
  "What ACP can say; an agent may say less."
  '(ready mode said reply use result note ask answered done end change plan helper aside helped))

(cl-defmethod mestiere-asked ((source (head acp)))
  "The requests of the agent with no answer."
  (seq-map #'car (nth 7 source)))

(cl-defmethod mestiere-can ((_source (head acp)))
  "Every gesture there is."
  '(say answer stop mode))

(defun mestiere-acp--request (source what method params)
  "SOURCE with a request more, and the move that sends it.
WHAT is what its answer is for."
  (pcase-let ((`(acp ,run ,setup ,conversation ,phase ,next ,sent ,asked) source))
    (list (list 'acp run setup conversation phase (1+ next) (cons (cons next what) sent) asked)
          (mestiere-move-send run (mestiere-acp--line `((method . ,method) (id . ,next)
                                                        (params . ,params)))))))

(defun mestiere-acp--respond (run id outcome)
  "The move that answers the request ID of the agent with OUTCOME."
  (mestiere-move-send run (mestiere-acp--line `((id . ,id) (result (outcome . ,outcome))))))

(defun mestiere-acp--option (options yes)
  "The id of the option of OPTIONS that says YES, `always' or no; nil if none."
  (alist-get 'optionId (seq-find (lambda (option)
                                   (equal (alist-get 'kind option)
                                          (pcase yes ('always "allow_always") ('nil "reject_once")
                                                 (_ "allow_once"))))
                                 options)))

(defun mestiere-acp--unasked (run asked)
  "The moves that answer that nobody will, to all that is ASKED."
  (seq-mapcat (pcase-lambda (`(,id . ,_))
                (list (mestiere-acp--respond run id '((outcome . "cancelled")))
                      (mestiere-move-tell (mestiere-told-answered id nil))))
              asked))

(defun mestiere-acp--over (source ok)
  "SOURCE when its turn has ended, well if OK: what it asked is asked no more."
  (pcase-let ((`(acp ,run ,setup ,conversation ,phase ,next ,sent ,asked) source))
    (cons (list 'acp run setup conversation phase next sent nil)
          (append (mestiere-acp--unasked run asked) (list (mestiere-move-tell (mestiere-told-done ok)))))))

(defun mestiere-acp--answered (source id result error)
  "SOURCE after the answer to its request ID: RESULT, or ERROR."
  (pcase-let* ((`(acp ,run ,setup ,conversation ,phase ,next ,sent ,asked) source)
               (what (alist-get id sent))
               (sent (seq-remove (pcase-lambda (`(,other . ,_)) (equal other id)) sent))
               (source (list 'acp run setup conversation phase next sent asked)))
    (pcase what
      ('nil (list source))
      ;; It may have taken the mode all the same, and said so.
      ((and `(mode ,_ ,took) (guard (and error took)))
       (list source (mestiere-move-tell (mestiere-told-mode took))
             (mestiere-move-tell (mestiere-told-note (mestiere-acp--text (alist-get 'message error))))))
      ((guard error)
       (pcase-let ((note (mestiere-move-tell (mestiere-told-note (mestiere-acp--text (alist-get 'message error)))))
                   (`(,source . ,moves) (if (eq what 'prompt) (mestiere-acp--over source nil) (list source))))
         (cons source (cons note moves))))
      ('initialize
       (let ((given (list (assq 'cwd setup) (assq 'mcpServers setup))))
         (if conversation
             (mestiere-acp--request source 'session "session/load"
                                    `((sessionId . ,conversation) ,@given))
           (mestiere-acp--request source 'session "session/new" given))))
      ('session
       (let* ((id (or conversation (alist-get 'sessionId result)))
              (more (alist-get 'availableModes (mestiere-acp--object (alist-get 'modes result))))
              (modes (mestiere-acp--object (alist-get 'modes result)))
              (mode (alist-get 'currentModeId modes)))
         (cons (list 'acp run setup id 'ready next sent asked)
               (append (and (stringp mode) (list (mestiere-move-tell (mestiere-told-mode mode))))
                       (list (mestiere-move-tell
                              (mestiere-told-ready id (and (vectorp more) (append more nil)))))))))
      ('prompt
       ;; A turn you stopped has not failed: it has ended as you wanted.
       (mestiere-acp--over source (and (member (alist-get 'stopReason result) '("end_turn" "cancelled")) t)))
      ;; An agent may take another mode than the one asked: it says so before it answers.
      ((or `(mode ,mode nil) `(mode ,mode ,(pred (equal mode))))
       (list source (mestiere-move-tell (mestiere-told-mode mode))))
      (`(mode ,mode ,took)
       (list source (mestiere-move-tell (mestiere-told-note (format "the agent took %s, not %s" took mode))))))))

(defun mestiere-acp--took (sent took)
  "SENT when the agent says it took the mode TOOK: a mode that was asked knows it."
  (seq-map (pcase-lambda ((and one `(,id . ,what)))
             (pcase what (`(mode ,mode ,_) (list id 'mode mode took)) (_ one)))
           sent))

(defun mestiere-acp--asks-mode-p (sent mode)
  "Whether among SENT one asks for MODE."
  (seq-some (pcase-lambda (`(,_ . ,what)) (pcase what (`(mode ,(pred (equal mode)) ,_) t))) sent))

(defun mestiere-acp--came (source message)
  "SOURCE after MESSAGE of the agent, an alist, or nil if what came is none."
  (pcase-let* ((`(acp ,run ,setup ,conversation ,phase ,next ,sent ,asked) source)
               (id (alist-get 'id message))
               (method (alist-get 'method message)))
    (cond
     ((not message) (list source))
     ((not method)
      (mestiere-acp--answered source id (mestiere-acp--object (alist-get 'result message))
                              ;; An error that is not well formed is an error all the same.
                              (pcase (alist-get 'error message)
                                ('nil nil)
                                (error (or (mestiere-acp--object error) '((message . "It failed")))))))
     ((equal method "session/request_permission")
      (let ((events (mestiere-acp-read message)))
        (if (or (not id) (not events) (assoc id asked))
            (list source)
          (cons (list 'acp run setup conversation phase next sent
                      (append asked (list (cons id (mestiere-acp--options message)))))
                (seq-map #'mestiere-move-tell events)))))
     (id (list source (mestiere-move-send
                       run (mestiere-acp--line
                            `((id . ,id) (error (code . -32601) (message . "Not known here")))))))
     ;; Before it is ready it tells the old turns again: they are known.
     ((not (eq phase 'ready)) (list source))
     (t
      (pcase (mestiere-acp-read message)
        ;; The mode one asked for is told when the agent answers, and not before.
        (`((mode ,mode))
         (cons (list 'acp run setup conversation phase next (mestiere-acp--took sent mode) asked)
               (and (not (mestiere-acp--asks-mode-p sent mode))
                    (list (mestiere-move-tell (mestiere-told-mode mode))))))
        (events (cons source (seq-map #'mestiere-move-tell events))))))))

(defun mestiere-acp--options (message)
  "The options of MESSAGE, a request for leave: a list of alists."
  (let ((options (alist-get 'options (mestiere-acp--object (alist-get 'params message)))))
    (and (vectorp options) (seq-filter #'mestiere-acp--object options))))

(cl-defmethod mestiere-after ((source (head acp)) news)
  "The agent that speaks ACP, SOURCE, after NEWS."
  (pcase-let* ((`(acp ,run ,setup ,conversation ,phase ,next ,sent ,asked) source)
               (ready (eq phase 'ready))
               (turn (rassq 'prompt sent))
               (without (lambda (id) (list 'acp run setup conversation phase next sent
                                           (seq-remove (pcase-lambda (`(,other . ,_)) (equal other id))
                                                       asked)))))
    (pcase news
      (`(begin)
       (pcase-let ((`(,source . ,moves)
                    (mestiere-acp--request
                     (list 'acp (1+ run) setup conversation 'beginning 0 nil nil)
                     'initialize "initialize"
                     `(,(assq 'clientInfo setup) (protocolVersion . 1)
                       (clientCapabilities (fs (readTextFile . :false) (writeTextFile . :false)))))))
         ;; A run that begins ends the one there was, and what it asked.
         (cons source (append (and (not (eq phase 'out))
                                   (list (mestiere-move-drop) (mestiere-move-tell (mestiere-told-end))))
                              moves))))
      ((guard (eq phase 'out)) (list source))
      ((and `(say ,text) (guard (and ready (not turn) (not asked))))
       (append (mestiere-acp--request source 'prompt "session/prompt"
                                      `((sessionId . ,conversation)
                                        (prompt . [((type . "text") (text . ,text))])))
               (list (mestiere-move-tell (mestiere-told-said text)))))
      (`(answer ,id ,yes)
       (let* ((ask (assoc id asked)) (option (mestiere-acp--option (cdr ask) yes)))
         ;; The agent may give no leave for always: then nothing is answered.
         (if (or (not ask) (and (eq yes 'always) (not option)))
             (list source)
           (list (funcall without id)
                 (mestiere-acp--respond run id (if option `((outcome . "selected") (optionId . ,option))
                                                 '((outcome . "cancelled"))))
                 (mestiere-move-tell (mestiere-told-answered id yes))))))
      ((and '(stop) (guard (or turn asked)))
       (cons (list 'acp run setup conversation phase next sent nil)
             (append (list (mestiere-move-send
                            run (mestiere-acp--line `((method . "session/cancel")
                                                      (params (sessionId . ,conversation))))))
                     (mestiere-acp--unasked run asked)
                     (list (mestiere-move-tell (mestiere-told-note "you stopped the turn"))))))
      ((and `(mode ,id) (guard ready))
       (mestiere-acp--request source (list 'mode id nil) "session/set_mode"
                              `((sessionId . ,conversation) (modeId . ,id))))
      (`(came ,(pred (equal run)) ,line) (mestiere-acp--came source (mestiere-acp--message line)))
      ((and `(failed ,(pred (equal run)) ,why))
       (pcase-let ((`(,source . ,moves)
                    (if (not turn) (list source)
                      (mestiere-acp--over (list 'acp run setup conversation phase next
                                                (seq-remove (pcase-lambda (`(,_ . ,what)) (eq what 'prompt))
                                                            sent)
                                                asked)
                                          nil))))
         (cons source (cons (mestiere-move-tell (mestiere-told-note why)) moves))))
      (`(ended ,(pred (equal run)) ,why)
       ;; What was asked of it and has no answer has failed.
       (cons (list 'acp run setup conversation 'out next nil nil)
             (append (and sent
                          (list (mestiere-move-tell
                                 (mestiere-told-note
                                  (concat "Agent process ended before completing request"
                                          (and why (concat ": " why)))))))
                     (list (mestiere-move-tell (mestiere-told-end))))))
      (_ (list source)))))

(provide 'mestiere-acp)
;;; mestiere-acp.el ends here
