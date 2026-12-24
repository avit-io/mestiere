;;; harness-test.el --- A model with a harness: its tools, its language  -*- lexical-binding: t; -*-

;;; Commentary:
;; They were tests of Ponteggio.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-effect)
(require 'sinopia-law)
(require 'mestiere)

(ert-deftest harness-asks-the-model-in-its-language ()
  (pcase-let* ((model (identity (mestiere-model "http://localhost:9/v1/" "qwen"
                                              mestiere-harness-lettore)))
               (`(,url ,headers ,body)
                (mestiere-harness-request model '(((role . "user") (content . "è?"))) nil))
               (sent (json-parse-string (decode-coding-string body 'utf-8) :object-type 'alist
                                        :array-type 'list :false-object nil)))
    (should (equal url "http://localhost:9/v1/chat/completions"))
    (should (equal headers '(("Content-Type" . "application/json"))))
    (should (equal (alist-get 'model sent) "qwen"))
    (should (equal (alist-get 'stream sent) nil))
    (should (equal (alist-get 'messages sent) '(((role . "user") (content . "è?")))))
    (should (equal (seq-map (lambda (tool) (alist-get 'name (alist-get 'function tool)))
                            (alist-get 'tools sent))
                   '("read_file" "list_files" "search")))
    ;; The key, when there is one, goes in a header, and is not printed until it is sent.
    (let ((headers (cadr (mestiere-harness-request model nil (sinopia-secret "host" "k3y")))))
      (should-not (string-search "k3y" (format "%S" headers)))
      (should (equal (mestiere-harness--open headers)
                     '(("Content-Type" . "application/json")
                       ("Authorization" . "Bearer k3y")))))))

(ert-deftest harness-reads-what-the-model-answers ()
  (should (equal (mestiere-harness-read
                  '((choices ((message (role . "assistant") (content . " Here. ")
                                       (reasoning . "I think"))))))
                 (sinopia-ok (list (list (mestiere-told-reply "Here.")) nil
                                   '((role . "assistant") (content . " Here. "))))))
  (pcase-let ((`(ok (,events ,calls ,message))
               (mestiere-harness-read
                '((choices ((message (role . "assistant") (content . "")
                                     (tool_calls ((id . "c1") (index . 0) (type . "function")
                                                  (function (name . "read_file")
                                                            (arguments . "{\"path\":\"a\"}")))))))))))
    (should (equal events (list (mestiere-told-use "read_file" "{\"path\":\"a\"}"))))
    (should (equal calls '(("c1" "read_file" "{\"path\":\"a\"}"))))
    (should (equal (alist-get 'tool_calls message)
                   [((id . "c1") (type . "function")
                     (function (name . "read_file") (arguments . "{\"path\":\"a\"}")))])))
  (should (equal (car (mestiere-harness-read '((error (message . "no such model")))))
                 'err)))

(ert-deftest harness-a-model-has-only-its-tools-and-its-folder ()
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (outside (make-temp-file "fuori"))
         (plan (lambda (name arguments)
                 (mestiere-harness-plan mestiere-harness-lettore (list "c" name arguments)
                                         folder))))
    (unwind-protect
        (progn
          (make-symbolic-link outside (expand-file-name "link" folder))
          (should (equal (funcall plan "write_file" "{}")
                         (sinopia-err "You have no tool write_file.")))
          (should (eq (car (funcall plan "read_file" "not json")) 'err))
          (should (eq (car (funcall plan "read_file" "[1]")) 'err))
          (should (eq (car (funcall plan "read_file" "{\"path\":\"../x\"}")) 'err))
          (should (eq (car (funcall plan "read_file" "{\"path\":\"/etc/passwd\"}")) 'err))
          (should (eq (car (funcall plan "read_file" "{\"path\":\"link\"}")) 'err))
          (should (eq (car (funcall plan "search" "{}")) 'err))
          (should (eq (car (funcall plan "read_file" "{\"path\":\"a\"}")) 'ok)))
      (delete-directory folder t)
      (delete-file outside))))

(ert-deftest harness-the-reader-reads-and-changes-nothing ()
  "Its tools read the folder; held to reading, their plans mean the same."
  (let ((folder (file-name-as-directory (make-temp-file "space" t))))
    (unwind-protect
        (let ((tell (lambda (name arguments)
                      (pcase-let ((`(ok ,plan) (mestiere-harness-plan
                                                mestiere-harness-lettore
                                                (list "c" name arguments) folder)))
                        (should (equal (sinopia-effect-denote (sinopia-effect-reading plan))
                                       (sinopia-effect-denote plan)))
                        (let ((default-directory folder))
                          (car (sinopia-effect-perform plan)))))))
          (make-directory (expand-file-name "src" folder))
          (write-region "uno\ndue\n" nil (expand-file-name "src/a.txt" folder))
          (write-region "tre\n" nil (expand-file-name "b.txt" folder))
          (should (equal (funcall tell "read_file" "{\"path\":\"src/a.txt\"}") "uno\ndue\n"))
          (should (equal (funcall tell "read_file" "{\"path\":\"c.txt\"}") "No file c.txt."))
          (when (executable-find "rg")
            (should (equal (funcall tell "list_files" "{}") "b.txt\nsrc/a.txt\n"))
            (should (equal (funcall tell "search" "{\"pattern\":\"du\"}") "src/a.txt:2:due\n"))
            (should (equal (funcall tell "search" "{\"pattern\":\"zz\"}") "Nothing found."))))
      (delete-directory folder t))))

(ert-deftest harness-always-is-for-every-write-or-one-program ()
  (let ((always (lambda (effect)
                  (mestiere-harness-always-of (mestiere-harness-question effect)))))
    (should (equal (funcall always (sinopia-effect-write "/a b/c" "x")) "write"))
    (should (equal (funcall always (sinopia-effect-run '("make" "test") #'ignore)) "run make"))
    (should (equal (funcall always (sinopia-effect-live '("my prog" "x") #'ignore)) "run \"my prog\""))
    (should (equal (funcall always (sinopia-effect-write "/a\"b" "x")) "write"))
    ;; A program that runs what it is told has leave for that command, not for any.
    (should (equal (funcall always (sinopia-effect-run '("/bin/sh" "-c" "ls") #'ignore))
                   "run /bin/sh -c ls"))
    (should (equal (funcall always (sinopia-effect-run '("python3.13" "a.py") #'ignore))
                   "run python3.13 a.py"))
    (should (equal (mestiere-harness-question (sinopia-effect-run '("rm" "a b") #'ignore))
                   "run rm \"a b\""))))

(ert-deftest harness-edits-a-text-that-is-there-once ()
  (should (equal (mestiere-harness-edit "a b a" "b" "c") (sinopia-ok "a c a")))
  (should (eq (car (mestiere-harness-edit "a b a" "a" "c")) 'err))
  (should (eq (car (mestiere-harness-edit "a b a" "z" "c")) 'err))
  (should (eq (car (mestiere-harness-edit "a b a" "" "c")) 'err)))

(ert-deftest harness-the-worker-writes-edits-and-runs ()
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (plan (lambda (name arguments)
                 (pcase-let ((`(ok ,plan) (mestiere-harness-plan mestiere-harness-operaio
                                                                  (list "c" name arguments) folder)))
                   plan)))
         (file (lambda (name) (expand-file-name name (file-truename folder)))))
    (unwind-protect
        (progn
          (should (equal (sinopia-effect-denote
                          (mestiere-harness-guard
                           (funcall plan "write_file" "{\"path\":\"a\",\"content\":\"uno\"}") nil)
                          (list :commands (list (cons (list "test" "-d" (file-name-directory (funcall file "a")))
                                                      '(ok "")))
                                :person '("y")))
                         (list "Written a." (format "write %s\n" (funcall file "a")) 0
                               (list (cons (funcall file "a") "uno")))))
          ;; After a no the model is not told that it was written, and it failed.
          (should (equal (sinopia-effect-denote
                          (mestiere-harness-guard
                           (funcall plan "write_file" "{\"path\":\"a\",\"content\":\"uno\"}") nil)
                          (list :commands (list (cons (list "test" "-d" (file-name-directory (funcall file "a")))
                                                      '(ok "")))
                                :person '("n")))
                         (list (format "The user said no to: write %s\n" (funcall file "a"))
                               (format "write %s\n" (funcall file "a")) 1 nil)))
          ;; A folder that is not there is made, and that is asked too.
          (should (equal (nth 1 (sinopia-effect-denote
                                 (mestiere-harness-guard
                                  (funcall plan "write_file" "{\"path\":\"d/a\",\"content\":\"\"}") nil)
                                 (list :commands (list (cons (list "mkdir" "-p" (funcall file "d/"))
                                                             '(ok "")))
                                       :person '("y" "y"))))
                         (format "run mkdir -p %s\nwrite %s\n" (funcall file "d/") (funcall file "d/a"))))
          (should (equal (nth 3 (sinopia-effect-denote
                                 (mestiere-harness-guard
                                  (funcall plan "edit_file" "{\"path\":\"a\",\"old\":\"n\",\"new\":\"N\"}")
                                  '("write"))
                                 (list :files (list (cons (funcall file "a") "uno")))))
                         (list (cons (funcall file "a") "uNo"))))
          (should (equal (car (sinopia-effect-denote
                               (funcall plan "run" "{\"command\":[\"make\",\"test\"]}")
                               '(:commands ((("make" "test") . (ok "fine\n"))))))
                         "fine\n"))
          ;; One string is split into words, without a shell.
          (should (equal (car (sinopia-effect-denote
                               (funcall plan "run" "{\"command\":\"echo \\\"a b\\\" $HOME\"}")
                               '(:commands ((("echo" "a b" "$HOME") . (ok "a b $HOME\n"))))))
                         "a b $HOME\n"))
          (should (eq (car (mestiere-harness-plan mestiere-harness-operaio
                                                   '("c" "run" "{\"command\":[1]}") folder))
                      'err))
          (should (eq (car (mestiere-harness-plan mestiere-harness-lettore
                                                   '("c" "run" "{\"command\":[\"make\"]}") folder))
                      'err)))
      (delete-directory folder t))))

;;;; What the model hears of a command

(defun harness-test--model-hears (planned result)
  "What the model hears when the one command of PLANNED ends with RESULT."
  (pcase-let ((`(ok ((,_ ,_ ,then))) planned))
    (mapconcat (pcase-lambda (`(out ,text)) text) (funcall then result) "")))

(defun harness-test-said-to-fail-p (code printed)
  (string-prefix-p (format "It failed (%d)" code)
                   (harness-test--model-hears (mestiere-harness-run-command '((command "test" "-f" "x")) "/")
                                      (sinopia-err (list 'exit code printed "")))))

(defun harness-test-found (lines)
  "LINES, all found by ripgrep in one file of a folder, as the model reads them."
  (let ((folder (file-name-as-directory (file-truename temporary-file-directory))))
    (seq-map (lambda (line) (string-trim-left line "a\\.sh:[0-9]+:"))
             (split-string
              (harness-test--model-hears
               (mestiere-harness-search '((pattern . ".")) folder)
               (sinopia-ok (apply #'concat (seq-map-indexed
                                            (lambda (line place) (format "%sa.sh:%d:%s\n" folder (1+ place) line))
                                            lines))))
              "\n" t))))

(defun harness-test-gen-lines ()
  "A generator of lines of a file, and some name the folder the file is in."
  (let ((folder (file-name-as-directory (file-truename temporary-file-directory))))
    (sinopia-gen-list
     (sinopia-gen-element (list "make" (concat "cd " folder "build") (concat folder "run") "x = 1")))))

(sinopia-law-ert
 (sinopia-law 'a-command-that-fails-is-said-to-fail
              "A command that ends badly is said to, also if it printed nothing."
              (list (sinopia-gen-element '(1 1 2 127)) (sinopia-gen-element '("" "" "no such file\n")))
              #'harness-test-said-to-fail-p))

(sinopia-law-ert
 (sinopia-law 'what-is-found-is-as-it-is-in-the-file
              "Of what it searches the model reads the lines as they are in the file."
              (list (harness-test-gen-lines))
              (lambda (lines) (equal (harness-test-found lines) lines))))

(provide 'harness-test)
;;; harness-test.el ends here
