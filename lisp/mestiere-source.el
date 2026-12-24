;;; mestiere-source.el --- What stands between an agent and who looks at it  -*- lexical-binding: t; -*-

;;; Commentary:
;; A source is a value that changes by one function, `mestiere-after'.  What happens to it comes in,
;; and what is to be done comes out: moves, in order.  It does nothing by itself, so it needs no
;; buffer, no process and no network, and who has them does the moves.
;;
;; What happens is the same for every source, `mestiere-news', and so is what is to be done, `mestiere-move'.
;; Only WHAT, that comes from the agent and goes to it, is of each source: a message of ACP, the
;; JSON of a hook, an answer of the model.
;;
;; Who writes a source gives four methods, `mestiere-after', `mestiere-tells', `mestiere-can' and
;; `mestiere-asked', and tries it with `mestiere-contract': the laws are there already.

;;; Code:

(require 'cl-lib)
(require 'sinopia-sum)

(sinopia-defdata mestiere-news
  (begin)                    ; a run begins
  (say text)                 ; you speak
  (answer id yes)            ; you answer what is asked: t, nil or `always'
  (stop)                     ; you stop the turn
  (mode id)                  ; you choose a mode
  (came run what)            ; WHAT came from the agent, for what was sent in RUN
  (failed run why)           ; what was to be done in RUN could not be
  (ended run why))           ; the process of RUN is no more; WHY, a text, or nil if it is not known

(sinopia-defdata mestiere-move
  (tell event)               ; an event, a `mestiere-told'
  (send run what)            ; WHAT goes to the agent, and what comes back is of RUN
  (drop))                    ; leave what one was waiting for

(cl-defgeneric mestiere-after (source news)
  "SOURCE after NEWS, and what is to be done: (SOURCE . MOVES).
What SOURCE cannot do changes nothing, and gives no moves.")

(cl-defgeneric mestiere-tells (source)
  "The tags of `mestiere-told' that SOURCE can tell.")

(cl-defgeneric mestiere-can (source)
  "The gestures SOURCE takes, of `say', `answer', `stop' and `mode'.
One that it does not take changes nothing.")

(cl-defgeneric mestiere-asked (source)
  "The ids of what SOURCE asks and nobody has answered, the first first.")

(defun mestiere-run (source)
  "The run SOURCE is in: a number.  It is the second part of every source."
  (nth 1 source))

(provide 'mestiere-source)
;;; mestiere-source.el ends here
