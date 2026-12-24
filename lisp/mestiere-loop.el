;;; mestiere-loop.el --- A model with a harness, as a source  -*- lexical-binding: t; -*-

;;; Commentary:
;; (loop RUN MESSAGES ALWAYS AT).  RUN goes up at each turn.  It sends (call MESSAGES), (do CALL
;; ALWAYS) and (pass ID YES); (heard EVENTS CALLS MESSAGE), (asks ID QUESTION LEAVE) and
;; (gave OK TEXT) come.

;;; Code:

(require 'seq)
(require 'mestiere-source)
(require 'mestiere-events)

(sinopia-defdata mestiere-loop-at
  (idle)
  (calling left)
  (doing left calls message given)
  (asking left calls message given id question leave))

(defconst mestiere-loop-steps 25 "The most times a turn calls the model.")

(defun mestiere-loop (system)
  "A garzone whose model is told SYSTEM first, and that has not begun."
  (list 'loop 0 (list `((role . "system") (content . ,system))) nil (mestiere-loop-at-idle)))

(cl-defmethod mestiere-tells ((_source (head loop)))
  "What the loop tells."
  '(ready said reply use result note ask answered done))

(cl-defmethod mestiere-asked ((source (head loop)))
  "What the plan at work asks, if it does."
  (pcase source (`(loop ,_ ,_ ,_ (asking ,_ ,_ ,_ ,_ ,id . ,_)) (list id))))

(cl-defmethod mestiere-can ((_source (head loop)))
  "Every gesture but the mode: a model has none."
  '(say answer stop))

(defun mestiere-loop--end (run messages always ok &optional note)
  "The end of the turn RUN."
  (cons (list 'loop run messages always (mestiere-loop-at-idle))
        (append (and note (list (mestiere-move-tell (mestiere-told-note note))))
                (list (mestiere-move-tell (mestiere-told-done ok))))))

(defun mestiere-loop--call (run messages always left)
  "Call the model, that LEFT times more can be called."
  (if (<= left 0)
      (mestiere-loop--end run messages always nil "the model went round too long: the turn ends")
    (list (list 'loop run messages always (mestiere-loop-at-calling (1- left)))
          (mestiere-move-send run (list 'call messages)))))

(cl-defmethod mestiere-after ((source (head loop)) news)
  "The loop SOURCE after NEWS."
  (pcase-let ((`(loop ,run ,messages ,always ,at) source))
    (pcase (list news at)
      (`((begin) (idle)) (list source (mestiere-move-tell (mestiere-told-ready nil nil))))
      (`((say ,text) (idle))
       (pcase-let ((`(,source . ,moves)
                    (mestiere-loop--call (1+ run)
                                         (append messages `(((role . "user") (content . ,text))))
                                         always mestiere-loop-steps)))
         (cons source (cons (mestiere-move-tell (mestiere-told-said text)) moves))))
      (`((came ,(pred (equal run)) (heard ,events ,calls ,message)) (calling ,left))
       (let ((told (seq-map #'mestiere-move-tell events)))
         (if calls
             (cons (list 'loop run messages always (mestiere-loop-at-doing left calls message nil))
                   (append told (list (mestiere-move-send run (list 'do (car calls) always)))))
           (pcase-let ((`(,source . ,moves)
                        (mestiere-loop--end run (append messages (list message)) always t)))
             (cons source (append told moves))))))
      (`((came ,(pred (equal run)) (asks ,id ,question ,leave)) (doing ,left ,calls ,message ,given))
       (list (list 'loop run messages always
                   (mestiere-loop-at-asking left calls message given id question leave))
             (mestiere-move-tell (mestiere-told-ask id question nil))))
      (`((answer ,id ,yes) (asking ,left ,calls ,message ,given ,(pred (equal id)) ,_ ,leave))
       (list (list 'loop run messages (if (eq yes 'always) (cons leave always) always)
                   (mestiere-loop-at-doing left calls message given))
             (mestiere-move-tell (mestiere-told-answered id yes))
             (mestiere-move-send run (list 'pass id yes))))
      (`((came ,(pred (equal run)) (gave ,ok ,text)) (doing ,left (,call . ,rest) ,message ,given))
       (let ((given (append given `(((role . "tool") (tool_call_id . ,(car call))
                                     (name . ,(nth 1 call)) (content . ,text)))))
             (told (mestiere-move-tell (mestiere-told-result ok text))))
         (if rest
             (list (list 'loop run messages always (mestiere-loop-at-doing left rest message given))
                   told (mestiere-move-send run (list 'do (car rest) always)))
           ;; The conversation takes the calls and what they gave at once.
           (pcase-let ((`(,source . ,moves)
                        (mestiere-loop--call run (append messages (list message) given) always left)))
             (cons source (cons told moves))))))
      (`(,(or (and '(stop) (let ok t) (let why "you stopped the turn"))
              (and `(failed ,(pred (equal run)) ,why) (let ok nil)))
         ,(and at (guard (not (equal at (mestiere-loop-at-idle))))))
       (pcase-let ((`(,source . ,moves) (mestiere-loop--end run messages always ok why)))
         (cons source (cons (mestiere-move-drop)
                            (append (pcase at
                                      (`(asking ,_ ,_ ,_ ,_ ,id . ,_)
                                       (list (mestiere-move-tell (mestiere-told-answered id nil)))))
                                    moves)))))
      (_ (list source)))))

(provide 'mestiere-loop)
;;; mestiere-loop.el ends here
