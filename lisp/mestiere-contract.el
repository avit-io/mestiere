;;; mestiere-contract.el --- The laws of every source, tried on one  -*- lexical-binding: t; -*-

;;; Commentary:
;; Who writes a source has its laws already: they are in docs/design.org, as claims, and
;; `mestiere-laws' is what Capitolato writes of them.  Here is what their words mean, and
;; `mestiere-contract', which makes tests of those that are about a source.
;;
;; Two things are asked: the source as it is before it begins, and what can come to it from its
;; agent, a function of how the source is and of a number.  Whatever else can happen, what one says
;; or answers, a run that is past, a process that ends, is put in here.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'mestiere-events)
(require 'mestiere-source)

(defvar mestiere-contract--source nil "The source that is tried, before it begins.")
(defvar mestiere-contract--comes nil "What can come to it: a function of the source and a number.")

(defun mestiere-contract-id (n)
  "The id of the Nth question an agent asks in the cases, N being 0, 1 or 2.
The laws try answers to these: what comes must ask with them."
  (format "q%d" n))

;;;; What happens

;; A news is itself, or a number: then what it is depends on who it comes to.
(defun mestiere-contract--news (source news)
  "NEWS as it comes to SOURCE."
  (let* ((n (if (consp news) 0 news))
         (more (/ n 17))
         (run (mestiere-run source))
         (came (lambda () (funcall mestiere-contract--comes source more))))
    (cond ((consp news) news)
          (t (pcase (% n 17)
               ;; Often: only who works has something to ask.
               ((or 0 9 10 11) (mestiere-news-say "go"))
               (1 (mestiere-news-stop))
               (2 (mestiere-news-mode "plan"))
               ((or 3 4) (mestiere-news-came (1- run) (funcall came)))
               (5 (mestiere-news-failed (- run (% more 2)) "it broke"))
               (6 (mestiere-news-ended (- run (% more 4)) (and (= 0 (% more 3)) "it broke")))
               (7 (if (= 0 (% more 3)) (mestiere-news-begin) (mestiere-news-came run (funcall came))))
               (8 (mestiere-news-answer (or (car (mestiere-asked source)) (mestiere-contract-id 0)) t))
               (_ (mestiere-news-came run (funcall came))))))))

;;;; What the words of the laws mean

(defun mestiere-law-after (source news)
  "SOURCE after NEWS."
  (car (mestiere-after source (mestiere-contract--news source news))))

(defun mestiere-law-to-do (source news)
  "What is to be done after NEWS comes to SOURCE."
  (cdr (mestiere-after source (mestiere-contract--news source news))))

(defun mestiere-law-told (source news)
  "What SOURCE tells after NEWS."
  (seq-map #'cadr (seq-filter (lambda (move) (eq (car move) 'tell)) (mestiere-law-to-do source news))))

(defun mestiere-law-sent (moves)
  "How many of MOVES go to the agent."
  (seq-count (lambda (move) (eq (car move) 'send)) moves))

(defun mestiere-law-late-p (source news)
  "Whether NEWS is of a run SOURCE is no more in."
  (pcase (mestiere-contract--news source news)
    (`(,(or 'came 'failed 'ended) ,run . ,_) (/= run (mestiere-run source)))))

(defun mestiere-law-undeclared (source events)
  "How many of EVENTS are not of those SOURCE says it tells."
  (seq-count (lambda (event) (not (memq (car event) (mestiere-tells source)))) events))

(defun mestiere-law-asking-p (source)
  "Whether SOURCE asks something."
  (and (mestiere-asked source) t))

(defun mestiere-law-lived (history)
  "The source after it has begun, and then HISTORY."
  (seq-reduce #'mestiere-law-after (cons (mestiere-news-begin) history) mestiere-contract--source))

(defun mestiere-law-waits-p (history)
  "Whether who has heard what the source tells in HISTORY knows it waits."
  (pcase (seq-reduce (pcase-lambda (`(,source . ,how) news)
                       (cons (mestiere-law-after source news)
                             (seq-reduce #'mestiere-state-after (mestiere-law-told source news) how)))
                     (cons (mestiere-news-begin) history)
                     (cons mestiere-contract--source (list (mestiere-state-idle))))
    (`(,_ (waiting ,_) . ,_) t)))

(defun mestiere-law-written (source)
  "SOURCE as text."
  (prin1-to-string source))

(defun mestiere-law-read (text)
  "The source TEXT says."
  (read text))

(defun mestiere-law-can-p (source gesture)
  "Whether SOURCE takes GESTURE."
  (and (memq gesture (mestiere-can source)) t))

(defun mestiere-law-gesture (source gesture)
  "GESTURE, done to SOURCE."
  (pcase-exhaustive gesture
    ('say (mestiere-news-say "go"))
    ('stop (mestiere-news-stop))
    ('mode (mestiere-news-mode "plan"))
    ('answer (mestiere-news-answer (or (car (mestiere-asked source)) (mestiere-contract-id 0)) t))))

(defun mestiere-law-asks-p (source ask)
  "Whether SOURCE asks ASK, an id."
  (and (member ask (mestiere-asked source)) t))

(defun mestiere-law-answers (_source ask answer)
  "ANSWER, given to ASK."
  (mestiere-news-answer ask answer))

(defconst mestiere-law-stop (mestiere-news-stop) "One stops the turn.")
(defconst mestiere-law-line (mestiere-news-say "go") "One says a line.")

(defun mestiere-law-end (source)
  "The process of SOURCE is no more."
  (mestiere-news-ended (mestiere-run source) nil))

(defun mestiere-law-begins-p (news)
  "Whether NEWS can be that a run begins."
  (or (equal news (mestiere-news-begin))
      (and (numberp news) (= 7 (% news 17)) (= 0 (% (/ news 17) 3)))))

;;;; The cases

(defun mestiere-law-gen-news ()
  "A generator of news."
  (sinopia-gen-element (number-sequence 0 2000)))

(defun mestiere-law-gen-history ()
  "A generator of what happens to a source, long enough to come to every state."
  (sinopia-gen-map (lambda (parts) (apply #'append parts))
                   (sinopia-gen-tuple (make-list 3 (sinopia-gen-list (mestiere-law-gen-news))))))

(defun mestiere-law-gen-source ()
  "A generator of sources: the one that is tried, after something has happened."
  (sinopia-gen-map #'mestiere-law-lived (mestiere-law-gen-history)))

(defun mestiere-law-gen-gesture ()
  "A generator of gestures."
  (sinopia-gen-element '(say answer stop mode)))

(defun mestiere-law-gen-ask ()
  "A generator of the ids of questions, asked or not."
  (sinopia-gen-element (cons "nobody" (seq-map #'mestiere-contract-id '(0 0 1 2)))))

(defun mestiere-law-gen-answer ()
  "A generator of answers."
  (sinopia-gen-element '(t nil)))

;;;; The tests

(require 'mestiere-laws)

(defun mestiere-contract--is-about (law source)
  "Whether LAW, by its name, is about SOURCE, for what it can do and tell."
  (let ((can (mestiere-can source))
        (section (car (split-string (symbol-name (sinopia-law-name law)) "/"))))
    (pcase section
      ("an-answer-is-to-a-question" (memq 'answer can))
      ("stopped-it-asks-nothing" (memq 'stop can))
      ("a-line-is-not-an-answer" (memq 'ask (mestiere-tells source)))
      ("who-is-gone-is-silent" (memq 'end (mestiere-tells source)))
      ("what-it-cannot-do-does-nothing" (seq-difference '(say answer stop mode) can))
      (_ t))))

(defun mestiere-contract (name source comes)
  "Make tests of ERT of the laws that are about SOURCE: their names, NAME/LAW.
SOURCE is as it is before it begins.  COMES takes the source as it is and a
number, and gives WHAT can come then from its agent: any of it for some number,
and what is likely for many.  A question has an id of `mestiere-contract-id'.  A
law that hardly any case is about does not hold: then COMES is too poor."
  (seq-map
   (lambda (law)
     (let ((test (intern (format "%s/%s" name (sinopia-law-name law)))))
       (mestiere-laws-ert law)
       (let ((body (ert-test-body (ert-get-test (sinopia-law-name law)))))
         (ert-set-test test (make-ert-test :name test :documentation (sinopia-law-doc law)
                                           :body (lambda ()
                                                   (let ((mestiere-contract--source source)
                                                         (mestiere-contract--comes comes))
                                                     (funcall body))))))
       (ert-make-test-unbound (sinopia-law-name law))
       test))
   (seq-filter (lambda (law) (mestiere-contract--is-about law source)) (mestiere-laws))))

(provide 'mestiere-contract)
;;; mestiere-contract.el ends here
