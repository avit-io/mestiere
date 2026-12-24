;;; mestiere-events.el --- What a garzone tells, and how it is after  -*- lexical-binding: t; -*-

;;; Commentary:
;; The language of every garzone: the events, a sum, and what follows from them.  Pure.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)

;; Idle: it has finished, or has not begun.  Working: leave it.  Waiting: it cannot go on
;; without you; TOOL is the name of what it asks leave to use, or nil if it asks something
;; else.  Gone: nobody is there any more.
(sinopia-defdata mestiere-state
  (idle)
  (working)
  (waiting tool)
  (gone))

(defun mestiere-first-line (text)
  "The first line of TEXT that says something, or the empty string.
A fence of Markdown, which agents put around what a tool gave, says nothing."
  (or (seq-find (lambda (line) (not (or (string-blank-p line) (string-prefix-p "```" line))))
                (split-string text "\n"))
      ""))

(defun mestiere-brief (text)
  "The first line of TEXT that says something, and of that what fits in a line."
  (truncate-string-to-width (mestiere-first-line text) 160 nil nil "…"))

(defun mestiere-tool-what (input)
  "What a tool is given in INPUT, the part of it that says most: a text.
INPUT is what an agent gives a tool: an object, as an alist or as its JSON.  A
command, a file, what is searched; or else the first text there is."
  (let* ((object (if (stringp input)
                     (ignore-errors (json-parse-string input :object-type 'alist :null-object nil))
                   input))
         (object (and (listp object) (seq-filter #'consp object)))
         (text (lambda (value)
                 (pcase value
                   ((and (pred stringp) (guard (not (string-blank-p value)))) value)
                   ;; A command can be the list of its words.
                   ((and (or (pred vectorp) (pred consp)) (guard (seq-every-p #'stringp value)))
                    (string-join value " "))))))
    (or (seq-some (lambda (key) (funcall text (alist-get key object)))
                  '(command file_path path notebook_path pattern query url description))
        (seq-some (lambda (field) (and (stringp (cdr field)) (funcall text (cdr field)))) object)
        "")))

;; Ready: the run has begun, ID is what the agent calls the conversation, and MODES those it can
;; be put in; it is ready again when it begins another in the same run.  Mode: the agent is in
;; its mode ID.  Said: a message of yours, or a turn it begins by itself.  Reply: text of the
;; agent, as it comes, a piece at a time.  Use: it uses TOOL, and INPUT is what it gives it, as
;; JSON.  Result: what a tool gave, TEXT, and whether it went well.  Note: what who stands
;; between says: what went wrong between it and the agent, or that you stopped the turn.  Ask: it asks leave to
;; use TOOL, or something else if TOOL is nil; REQUEST is what it asks, the options among them,
;; and ID is what the answer says.  Answered: your answer to the request ID, yes or no.  Done:
;; the turn has ended, well or not.  End: the process is no more.  Change: FILE was changed, and
;; PATCH says how, a unified diff.  Plan: what the agent means to do, ENTRIES, each
;; (STATUS . WHAT).  Helper: the agent sent a helper, ID, to do WHAT, and it works on its own.
;; Aside: EVENT happened to the helper ID, not to the agent.  Helped: the helper ID is back, well
;; or not, and TEXT is what it says.  Goal: you want TEXT of the garzone.  Reached: the agent says
;; the goal NUMBER, from 1 in the order they were set, is reached; TEXT is what it says.
;;
;; Not every agent says all of them: `mestiere-tells' says which, of each source.
(sinopia-defdata mestiere-told
  (ready id modes)
  (mode id)
  (said text)
  (reply text)
  (use tool input)
  (result ok text)
  (note text)
  (ask id tool request)
  (answered id yes)
  (done ok)
  (end)
  (change file patch)
  (plan entries)
  (helper id what)
  (aside id event)
  (helped id ok text)
  (goal text)
  (reached number text))

(defun mestiere-state-after (how event)
  "How a garzone is after EVENT: HOW and the answer are (STATE . PENDING).
STATE is a `mestiere-state', and PENDING what is open, in the order it came:
the turn, what you said, the requests for leave, and the helpers at work.  What
you said, a request or a helper joins them; an answer, or a helper back, takes
its own away.  The end of the turn takes the turn and the requests.

While something is asked it waits, for the first; while a helper works, it
works, even if the turn has ended; when the turn ends, or the last helper is
back after it, it is idle.  Whatever else the agent does, it works.  Its mode, a
note and the goals change nothing.

When it is ready it is idle, and nothing is open.  When it has ended it is gone,
and nothing is open: what it had still to tell changes nothing, until it is
ready again, or a turn begins."
  (pcase-let* ((`(,state . ,pending) how)
               (without (lambda (tag id)
                          (seq-remove (lambda (open) (equal (seq-take open 2) (list tag id)))
                                      pending)))
               (left (pcase event
                       ((or `(said . ,_) `(ask . ,_) `(helper . ,_)) (append pending (list event)))
                       (`(answered ,id ,_) (funcall without 'ask id))
                       (`(helped ,id . ,_) (funcall without 'helper id))
                       (`(done ,_) (seq-filter (lambda (open) (eq (car open) 'helper)) pending))
                       (_ pending)))
               (asked (seq-find (lambda (open) (eq (car open) 'ask)) left)))
    (pcase event
      (`(ready . ,_) (list (mestiere-state-idle)))
      (`(end) (list (mestiere-state-gone)))
      ((guard (and (eq (car state) 'gone) (not (eq (car event) 'said)))) how)
      ((guard asked) (cons (mestiere-state-waiting (nth 2 asked)) left))
      ((or `(mode ,_) `(note ,_) `(goal ,_) `(reached . ,_)) how)
      ((and (or `(done ,_) `(helped . ,_)) (guard (null left))) (list (mestiere-state-idle)))
      (_ (cons (mestiere-state-working) left)))))

(defun mestiere-goals-after (goals event)
  "GOALS after EVENT: each (TEXT . REACHED), in the order they were set.
A goal joins them; that one is reached marks it, by its number: two can say the
same."
  (pcase event
    (`(goal ,text) (append goals (list (cons text nil))))
    (`(reached ,number ,_)
     (seq-map-indexed (pcase-lambda (`(,text . ,reached) place)
                        (cons text (or reached (= (1+ place) number))))
                      goals))
    (_ goals)))

(defun mestiere-reply-after (reply piece)
  "The first line of a reply after PIECE of it, REPLY being what there was.
Once there is a line that says something, and is whole, the rest adds nothing."
  (let* ((text (concat reply piece))
         (whole (substring text 0 (or (string-match-p "\n[^\n]*\\'" text) 0)))
         (first (mestiere-first-line whole)))
    (if (string-empty-p first) text (concat first "\n"))))

(defun mestiere-known-after (known event)
  "What is known of a garzone after EVENT, KNOWN being what was: an alist.
`said' is what you said last: with it a turn begins, and what was of the one
before is forgotten.  `did' is the last tool it used in the turn, with what it
gave it, (TOOL . WHAT).  `reply' is how its last reply begins, and `piece' is
there while that can go on.  `plan' is what it means to do, each a pair
\(STATUS . WHAT); `goals' are yours, each (TEXT . REACHED); `mode' is the one it
is in.  What there is not has no key."
  (pcase-let* ((with (lambda (known key value)
                       (append (seq-remove (lambda (one) (eq (car one) key)) known)
                               (and value (list (cons key value))))))
               (without (lambda (known &rest keys)
                          (seq-remove (lambda (one) (memq (car one) keys)) known)))
               (still (if (eq (car event) 'reply) known (funcall without known 'piece))))
    (pcase event
      (`(ready . ,_) (funcall without still 'did 'plan))
      (`(said ,text)
       (funcall with (funcall without still 'did 'plan 'reply) 'said
                (and (not (string-blank-p text)) text)))
      (`(reply ,text)
       (funcall with
                (funcall with still 'reply
                         (mestiere-reply-after (and (alist-get 'piece known) (alist-get 'reply known))
                                               text))
                'piece t))
      (`(use ,tool ,input) (funcall with still 'did (cons tool (mestiere-tool-what input))))
      ((or `(done ,_) `(end)) (funcall without still 'did))
      (`(plan ,entries) (funcall with still 'plan entries))
      (`(mode ,id) (funcall with still 'mode id))
      ((or `(goal ,_) `(reached . ,_))
       (funcall with still 'goals (mestiere-goals-after (alist-get 'goals known) event)))
      (_ still))))

(provide 'mestiere-events)
;;; mestiere-events.el ends here
