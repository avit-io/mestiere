;;; mestiere-laws.el --- The laws of design.org, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; Capitolato wrote it from design.org: a law changes there, and not here.
;; Its words are functions of who requires this, and begin with `mestiere-law-'.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)

(defun mestiere-laws ()
  "The laws of design.org."
  (list
   (sinopia-law
    'a-past-run-does-nothing/it-changes-nothing
    "Ciò che arriva da un avvio passato non cambia niente, e non fa fare niente."
    (list (mestiere-law-gen-source) (mestiere-law-gen-news))
    (lambda (source news)
      (if (mestiere-law-late-p source news)
          (equal (mestiere-law-after source news) source)
        'beside)))
   (sinopia-law
    'a-past-run-does-nothing/nothing-is-to-do
    "Ciò che arriva da un avvio passato non cambia niente, e non fa fare niente."
    (list (mestiere-law-gen-source) (mestiere-law-gen-news))
    (lambda (source news)
      (if (mestiere-law-late-p source news) (null (mestiere-law-to-do source news)) 'beside)))
   (sinopia-law
    'a-source-tells-what-it-says-it-tells
    "Racconta solo eventi che ha dichiarato."
    (list (mestiere-law-gen-source) (mestiere-law-gen-news))
    (lambda (source news)
      (equal (mestiere-law-undeclared source (mestiere-law-told source news)) 0)))
   (sinopia-law
    'who-listens-knows-if-it-waits
    "Dagli eventi si sa se aspetta te: è così se e solo se la fonte ha una domanda aperta."
    (list (mestiere-law-gen-history))
    (lambda (history)
      (eq (not (mestiere-law-waits-p history))
          (not (mestiere-law-asking-p (mestiere-law-lived history))))))
   (sinopia-law
    'a-source-can-be-saved
    "Scritta e riletta è la stessa."
    (list (mestiere-law-gen-source))
    (lambda (source) (equal (mestiere-law-read (mestiere-law-written source)) source)))
   (sinopia-law
    'what-it-cannot-do-does-nothing/it-changes-nothing
    "Un gesto che non ha dichiarato non cambia niente, e non fa fare niente."
    (list (mestiere-law-gen-source) (mestiere-law-gen-gesture))
    (lambda (source one)
      (if (not (mestiere-law-can-p source one))
          (equal (mestiere-law-after source (mestiere-law-gesture source one)) source)
        'beside)))
   (sinopia-law
    'what-it-cannot-do-does-nothing/nothing-is-to-do
    "Un gesto che non ha dichiarato non cambia niente, e non fa fare niente."
    (list (mestiere-law-gen-source) (mestiere-law-gen-gesture))
    (lambda (source one)
      (if (not (mestiere-law-can-p source one))
          (null (mestiere-law-to-do source (mestiere-law-gesture source one)))
        'beside)))
   (sinopia-law
    'a-line-is-not-an-answer
    "A chi aspetta una risposta non si manda una riga: la prenderebbe per quella."
    (list (mestiere-law-gen-source))
    (lambda (source)
      (if (mestiere-law-asking-p source)
          (equal (mestiere-law-sent (mestiere-law-to-do source mestiere-law-line)) 0)
        'beside)))
   (sinopia-law
    'an-answer-is-to-a-question/it-arrives-once
    "La risposta arriva una volta a chi l'ha chiesta, e a una domanda che non c'è più non si
risponde."
    (list (mestiere-law-gen-source) (mestiere-law-gen-ask) (mestiere-law-gen-answer))
    (lambda (source ask answer)
      (if (mestiere-law-asks-p source ask)
          (equal (mestiere-law-sent (mestiere-law-to-do source
                                                        (mestiere-law-answers source ask answer)))
                 1)
        'beside)))
   (sinopia-law
    'an-answer-is-to-a-question/it-is-asked-no-more
    "La risposta arriva una volta a chi l'ha chiesta, e a una domanda che non c'è più non si
risponde."
    (list (mestiere-law-gen-source) (mestiere-law-gen-ask) (mestiere-law-gen-answer))
    (lambda (source ask answer)
      (if (mestiere-law-asks-p source ask)
          (not (mestiere-law-asks-p (mestiere-law-after source
                                                        (mestiere-law-answers source ask answer))
                                    ask))
        'beside)))
   (sinopia-law
    'an-answer-is-to-a-question/nobody-asked-nobody-hears
    "La risposta arriva una volta a chi l'ha chiesta, e a una domanda che non c'è più non si
risponde."
    (list (mestiere-law-gen-source) (mestiere-law-gen-ask) (mestiere-law-gen-answer))
    (lambda (source ask answer)
      (if (not (mestiere-law-asks-p source ask))
          (null (mestiere-law-to-do source (mestiere-law-answers source ask answer)))
        'beside)))
   (sinopia-law
    'stopped-it-asks-nothing
    "Fermata, non aspetta più niente da te."
    (list (mestiere-law-gen-source))
    (lambda (source) (not (mestiere-law-asking-p (mestiere-law-after source mestiere-law-stop)))))
   (sinopia-law
    'who-is-gone-is-silent
    "Finito il processo, finché non ricomincia non racconta niente e non riceve niente."
    (list (mestiere-law-gen-source) (mestiere-law-gen-news))
    (lambda (source news)
      (if (not (mestiere-law-begins-p news))
          (null (mestiere-law-to-do (mestiere-law-after source (mestiere-law-end source)) news))
        'beside)))))

(defun mestiere-laws-ert (law)
  "Make LAW a test: it holds, and it speaks of one case in 20 at least.
One that speaks of less is green for nothing: the cases are to be made better."
  (let ((name (sinopia-law-name law))
        (says (lambda (&rest case)
                (list (pcase (ignore-errors (apply (sinopia-law-prop law) case))
                        ('nil (list 'counterexample case))
                        ('beside 'beside))))))
    (ert-set-test
     name
     (make-ert-test
      :name name
      :documentation (sinopia-law-doc law)
      :body (lambda ()
              (let ((tally (sinopia-law-tally law says)))
                (when-let* ((found (seq-find #'consp (seq-map #'car tally))))
                  (ert-fail (cons name found)))
                (when (> (alist-get 'beside tally 0) 95)
                  (ert-fail (list name 'speaks-of-too-few-cases)))))))))

(provide 'mestiere-laws)
;; Local Variables:
;; byte-compile-warnings: (not unresolved free-vars)
;; End:
;;; mestiere-laws.el ends here
