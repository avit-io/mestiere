;;; guida.el --- An agent that speaks ACP, driven from a terminal  -*- lexical-binding: t; -*-

;;; Commentary:
;; The least there is around a source: a process, and who does the moves.  It says one thing to the
;; agent, asks you what the agent asks, and leaves when the turn ends.
;;
;;   emacs --batch -Q -L lisp -L SINOPIA/lisp -l campione/guida.el FOLDER TEXT COMMAND...
;;
;; as in  … campione/guida.el /tmp/prova "scrivi a.txt" qwen --acp

;;; Code:

(require 'mestiere)

(defvar guida-source nil "The agent, as a value.")
(defvar guida-how (list (mestiere-state-idle)) "How it is, from what it told.")
(defvar guida-news nil "What has happened, and is not looked at yet.")

(defun guida-move (process move)
  "Do MOVE, for the agent that runs in PROCESS."
  (pcase move
    (`(tell ,event)
     (setq guida-how (mestiere-state-after guida-how event))
     (princ (format "%-8s %s\n" (caar guida-how) (truncate-string-to-width (format "%S" event) 90))))
    (`(send ,_ ,message)
     (process-send-string process (concat (json-serialize message) "\n")))))

(defun guida-happens (process news)
  "NEWS happens to the agent in PROCESS.  Give the events it told."
  (pcase-let ((`(,source . ,moves) (mestiere-after guida-source news)))
    (setq guida-source source)
    (seq-do (lambda (move) (guida-move process move)) moves)
    (seq-map #'cadr (seq-filter (lambda (move) (eq (car move) 'tell)) moves))))

(defun guida-lines (process text)
  "TEXT comes from PROCESS: a message a line, what is left for the next time."
  (let ((lines (split-string (concat (process-get process 'left) text) "\n")))
    (process-put process 'left (car (last lines)))
    (seq-do (lambda (line)
              (pcase (ignore-errors (json-parse-string line :object-type 'alist :null-object nil))
                ('nil nil)
                (message (setq guida-news
                               (append guida-news (list (mestiere-news-came 1 message)))))))
            (butlast lines))))

(defun guida-run (process text)
  "Say TEXT to the agent in PROCESS once it is ready, and follow its turn."
  (named-let next ((told (guida-happens process (mestiere-news-begin))))
    (pcase told
      (`((done ,_) . ,_) (delete-process process))
      (`((ready . ,_) . ,rest)
       (next (append rest (guida-happens process (mestiere-news-say text)))))
      (`((ask ,id ,what ,_) . ,rest)
       (let ((yes (equal "y" (read-from-minibuffer (format "%s? (y or n) " what)))))
         (next (append rest (guida-happens process (mestiere-news-answer id yes))))))
      (`(,_ . ,rest) (next rest))
      ('nil
       (cond (guida-news
              (let ((news (car guida-news)))
                (setq guida-news (cdr guida-news))
                (next (guida-happens process news))))
             ((process-live-p process) (accept-process-output process 1) (next nil))
             (t (guida-happens process (mestiere-news-ended 1))))))))

(pcase command-line-args-left
  (`(,folder ,text . ,command)
   (setq command-line-args-left nil)
   (setq guida-source (mestiere-acp `((cwd . ,(expand-file-name folder)) (mcpServers . []))))
   (let ((default-directory (file-name-as-directory (expand-file-name folder))))
     (guida-run (make-process :name "agente" :command command :connection-type 'pipe :coding 'utf-8
                              :stderr (get-buffer-create " errori") :filter #'guida-lines)
                text))))

;;; guida.el ends here
