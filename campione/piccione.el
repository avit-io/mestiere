;;; piccione.el --- A source of forty lines, the one of the guide  -*- lexical-binding: t; -*-

;;; Commentary:
;; The agent is a program that takes a line and gives lines: « dice TEXT », « chiede ID TEXT »,
;; « fatto ».  It is told « fai TEXT », and answered « si ID » or « no ID ».
;; sito/03-una-fonte.org has these forms, and a test holds the two together.

;;; Code:

(require 'mestiere)

(defun piccione ()
  "The agent, before it begins: (piccione RUN TURN ASKED).
TURN is `out', `idle' or `works'; ASKED, the ids with no answer."
  (list 'piccione 0 'out nil))

(cl-defmethod mestiere-tells ((_source (head piccione)))
  "What it can tell."
  '(ready said reply ask answered done end))

(cl-defmethod mestiere-can ((_source (head piccione)))
  "What one can do to it: it cannot be stopped, and has no modes."
  '(say answer))

(cl-defmethod mestiere-asked ((source (head piccione)))
  "The ids of what it asks."
  (nth 3 source))

(defun piccione-hears (source line)
  "SOURCE after LINE of the program, and what is to be done."
  (pcase-let ((`(piccione ,run ,turn ,asked) source))
    (pcase (split-string line " ")
      (`("dice" . ,words)
       (list source (mestiere-move-tell (mestiere-told-reply (string-join words " ")))))
      ((and `("chiede" ,id . ,words) (guard (not (member id asked))))
       (list (list 'piccione run turn (append asked (list id)))
             (mestiere-move-tell (mestiere-told-ask id (string-join words " ") nil))))
      ('("fatto") (list (list 'piccione run 'idle nil) (mestiere-move-tell (mestiere-told-done t))))
      (_ (list source)))))

(cl-defmethod mestiere-after ((source (head piccione)) news)
  "SOURCE after NEWS."
  (pcase-let ((`(piccione ,run ,turn ,asked) source))
    (pcase news
      (`(begin) (list (list 'piccione (1+ run) 'idle nil)
                      (mestiere-move-tell (mestiere-told-ready nil nil))))
      ((guard (eq turn 'out)) (list source))
      ((and `(say ,text) (guard (and (eq turn 'idle) (not asked))))
       (list (list 'piccione run 'works nil)
             (mestiere-move-send run (concat "fai " text))
             (mestiere-move-tell (mestiere-told-said text))))
      ((and `(answer ,id ,yes) (guard (member id asked)))
       (list (list 'piccione run turn (remove id asked))
             (mestiere-move-send run (concat (if yes "si " "no ") id))
             (mestiere-move-tell (mestiere-told-answered id yes))))
      (`(came ,(pred (equal run)) ,line) (piccione-hears source line))
      (`(ended ,(pred (equal run)) ,_)
       (list (list 'piccione run 'out nil) (mestiere-move-tell (mestiere-told-end))))
      (_ (list source)))))

(provide 'piccione)
;;; piccione.el ends here
