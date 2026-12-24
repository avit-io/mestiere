;;; mestiere-harness.el --- A model with a harness: prompt, tools, leave  -*- lexical-binding: t; -*-

;;; Commentary:
;; What makes an agent of a model: values, and pure functions from them to plans of Sinopia.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)
(require 'sinopia-effect)
(require 'mestiere-events)

(defun mestiere-tool (name description schema plan)
  "A tool a model can call: NAME and DESCRIPTION, strings, and SCHEMA.
SCHEMA is the JSON schema of its arguments, as `json-serialize' takes it.  PLAN
takes the arguments, an alist, and the folder the garzone works in, and gives
\(ok PLAN), a plan of Sinopia that prints with `out' what the model is told, or
\(err TEXT), which the model is told instead, and nothing is done."
  (list 'tool name description schema plan))

(defun mestiere-harness (prompt tools)
  "A harness: who the model is, PROMPT, and what it can touch, TOOLS.
TOOLS are `mestiere-tool's."
  (list 'harness prompt tools))

(defun mestiere-model (url name harness)
  "A model NAME at URL, with HARNESS.
URL is where the chat completions of OpenAI are, without the last part, as
\"http://localhost:11434/v1\"."
  (list 'model url name harness))

(defconst mestiere-harness-most 16000
  "The most characters of what a tool printed that the model is told.")

(defun mestiere-harness-cut (text)
  "TEXT as the model is told it: at most `mestiere-harness-most' characters."
  ;; shortcut: a long file is cut, not paged; a tool that reads a part when models want it.
  (if (> (length text) mestiere-harness-most)
      (format "%s\n[cut: %d more characters]" (substring text 0 mestiere-harness-most)
              (- (length text) mestiere-harness-most))
    text))

(defun mestiere-harness-inside (folder path)
  "PATH, relative to FOLDER, as an absolute name if it is inside FOLDER; or nil.
A link that leads out of FOLDER is out of it.  So is another machine, or another
user of this one, as Tramp names them: to look at such a file is to go there, so
it is not looked at."
  (let* ((path (or path "."))
         (here (file-name-as-directory (expand-file-name folder)))
         (root (file-truename here)))
    (unless (file-remote-p path)
      (let ((file (expand-file-name path root)))
        ;; First by the name alone: from enough ../ one comes to /ssh:, and to follow the
        ;; links of a name is already to go where it says.
        (when (seq-some (lambda (folder) (string-prefix-p folder (file-name-as-directory file)))
                        (list here root))
          (let ((file (file-truename file)))
            (and (or (file-equal-p file root) (file-in-directory-p file root)) file)))))))

(defun mestiere-harness--told (result)
  "What the model is told of RESULT, of a command: what it printed, or why not."
  (pcase result
    (`(ok ,output) (mestiere-harness-cut output))
    (`(err (exit ,code ,output ,error))
     (mestiere-harness-cut (format "It failed (%d).\n%s%s" code output error)))
    (`(err ,reason) (format "It could not be done: %S" reason))))

(defun mestiere-harness--found (result folder)
  "What the model is told of RESULT, of a search of ripgrep in FOLDER.
That it ends with 1 and prints nothing is its way to say that nothing is there.
The names of the files are relative to FOLDER: each is at the beginning of its
line, and what is after it is of the file, and is left as it is."
  (pcase result
    (`(err (exit 1 "" "")) "Nothing found.")
    (_ (replace-regexp-in-string
        (concat "^" (regexp-quote (file-name-as-directory (file-truename folder))))
        "" (mestiere-harness--told result) t t))))

(defun mestiere-harness--within (arguments folder then)
  "The plan THEN gives of the path in ARGUMENTS, if it is inside FOLDER.
A path outside is an error the model is told, and no plan."
  (let ((path (alist-get 'path arguments)))
    (if-let* ((file (mestiere-harness-inside folder path)))
        (sinopia-ok (funcall then file))
      (sinopia-err (format "%s is not inside the folder you work in." path)))))

(defun mestiere-harness-read-file (arguments folder)
  "The plan of the tool read_file: the text of the file the ARGUMENTS name."
  (mestiere-harness--within
   arguments folder
   (lambda (file)
     (list (sinopia-effect-read
            file (lambda (read)
                   (list (sinopia-effect-out
                          (pcase read
                            (`(ok ,text) (mestiere-harness-cut text))
                            (_ (format "No file %s." (alist-get 'path arguments))))))))))))

(defun mestiere-harness-list-files (arguments folder)
  "The plan of the tool list_files: the files under the path the ARGUMENTS name.
As git sees them, without what it ignores: rg --files."
  (mestiere-harness--within
   arguments folder
   (lambda (file)
     (list (sinopia-effect-ask (list "rg" "--files" "--sort" "path" file)
                               (lambda (result)
                                 (list (sinopia-effect-out
                                        (mestiere-harness--found result folder)))))))))

(defun mestiere-harness-search (arguments folder)
  "The plan of the tool search: the lines that match the pattern of ARGUMENTS.
Under the path they name, or the whole folder: rg -n."
  (let ((pattern (alist-get 'pattern arguments)))
    (if (not (and (stringp pattern) (not (string-empty-p pattern))))
        (sinopia-err "Say a pattern to search.")
      (mestiere-harness--within
       arguments folder
       (lambda (file)
         (list (sinopia-effect-ask (list "rg" "-n" "--sort" "path" "--" pattern file)
                                   (lambda (result)
                                     (list (sinopia-effect-out
                                            (mestiere-harness--found result folder)))))))))))

(defun mestiere-harness--schema (properties required)
  "The schema of arguments with PROPERTIES, (NAME . DESCRIPTION), REQUIRED names."
  `((type . "object")
    (properties . ,(seq-map (pcase-lambda (`(,name . ,description))
                              `(,name (type . "string") (description . ,description)))
                            properties))
    (required . ,(vconcat required))))

(defconst mestiere-harness-tools-reading
  (list (mestiere-tool "read_file" "Read a file of the folder you work in."
                       (mestiere-harness--schema
                        '((path . "The file, relative to the folder.")) '("path"))
                       #'mestiere-harness-read-file)
        (mestiere-tool "list_files" "List the files of the folder, or of a folder in it."
                       (mestiere-harness--schema
                        '((path . "A folder, relative to the folder; the whole folder if not given."))
                        nil)
                       #'mestiere-harness-list-files)
        (mestiere-tool "search" "Search the lines of the files that match a regular expression."
                       (mestiere-harness--schema
                        '((pattern . "A regular expression, as ripgrep takes it.")
                          (path . "A file or a folder to search in; the whole folder if not given."))
                        '("pattern"))
                       #'mestiere-harness-search))
  "The tools that read the folder a garzone works in, and change nothing.")

(defun mestiere-harness-write-file (arguments folder)
  "The plan of the tool write_file: the file of the ARGUMENTS, with their content.
A folder that is not there is made first, with mkdir -p, which is asked too."
  (let ((content (alist-get 'content arguments)))
    (if (not (stringp content))
        (sinopia-err "Say the content to write.")
      (mestiere-harness--within
       arguments folder
       (lambda (file)
         (let ((written (list (sinopia-effect-write file content)
                              (sinopia-effect-out (format "Written %s." (alist-get 'path arguments)))))
               (parent (file-name-directory file)))
           ;; A write that fails after a command fails where nobody hears it: it is seen before.
           (when (or (file-directory-p file)
                     (and (file-directory-p parent) (not (file-writable-p file))))
             (error "%s cannot be written" (alist-get 'path arguments)))
           (list (sinopia-effect-ask
                  (list "test" "-d" parent)
                  (lambda (there)
                    (if (eq (car there) 'ok)
                        written
                      (list (sinopia-effect-run
                             (list "mkdir" "-p" parent)
                             (lambda (made)
                               (if (eq (car made) 'ok)
                                   written
                                 (list (sinopia-effect-out (mestiere-harness--told made)))))))))))))))))

(defun mestiere-harness-edit (text old new)
  "TEXT with OLD, which must be there once, made NEW: (ok TEXT), or (err WHY)."
  (let ((at (string-search old text)))
    (cond ((string-empty-p old) (sinopia-err "Say the text to replace."))
          ((not at) (sinopia-err "The text to replace is not in the file."))
          ((string-search old text (1+ at))
           (sinopia-err "The text to replace is there more than once: say more of it."))
          (t (sinopia-ok (concat (substring text 0 at) new (substring text (+ at (length old)))))))))

(defun mestiere-harness-edit-file (arguments folder)
  "The plan of the tool edit_file: in the file the ARGUMENTS name, old made new."
  (let ((old (alist-get 'old arguments))
        (new (alist-get 'new arguments)))
    (if (not (and (stringp old) (stringp new)))
        (sinopia-err "Say old, the text to replace, and new, what it becomes.")
      (mestiere-harness--within
       arguments folder
       (lambda (file)
         (list (sinopia-effect-read
                file (lambda (read)
                       (pcase (pcase read
                                (`(ok ,text) (mestiere-harness-edit text old new))
                                (_ (sinopia-err (format "No file %s." (alist-get 'path arguments)))))
                         (`(ok ,text)
                          (list (sinopia-effect-write file text)
                                (sinopia-effect-out
                                 (format "Edited %s." (alist-get 'path arguments)))))
                         (`(err ,why) (list (sinopia-effect-out why))))))))))))

(defun mestiere-harness-run-command (arguments _folder)
  "The plan of the tool run: the command of the ARGUMENTS, a list of strings.
It runs in the folder, with no shell: a pipe or a redirection is sh -c.  A
command given as one string is split at its spaces, a text in double quotes
one word, and run without a shell: a small model often says it so."
  (let ((command (pcase (alist-get 'command arguments)
                   ((and (pred stringp) line) (split-string-and-unquote line))
                   (list list))))
    (if (not (and (consp command) (seq-every-p #'stringp command)))
        (sinopia-err "Say the command as a list of strings: the program and its arguments.")
      (sinopia-ok (list (sinopia-effect-run
                         command (lambda (result)
                                   (list (sinopia-effect-out (mestiere-harness--told result))))))))))

(defconst mestiere-harness-tools-changing
  (list (mestiere-tool "write_file" "Write a file of the folder, whole: made if it is not there."
                       (mestiere-harness--schema
                        '((path . "The file, relative to the folder.")
                          (content . "All of its text."))
                        '("path" "content"))
                       #'mestiere-harness-write-file)
        (mestiere-tool "edit_file"
                       "Replace a text of a file of the folder, which must be there once."
                       (mestiere-harness--schema
                        '((path . "The file, relative to the folder.")
                          (old . "The text to replace, as it is, with enough around it to be once.")
                          (new . "What it becomes."))
                        '("path" "old" "new"))
                       #'mestiere-harness-edit-file)
        (mestiere-tool "run" "Run a command in the folder, without a shell."
                       '((type . "object")
                         (properties
                          (command (type . "array") (items (type . "string"))
                                   (description . "The program and its arguments, as [\"make\", \"test\"].")))
                         (required . ["command"]))
                       #'mestiere-harness-run-command))
  "The tools that change the folder: each change is asked first.")

(defconst mestiere-harness-lettore
  (mestiere-harness
   (concat "You answer questions about the code in the folder you work in.  You can list, "
           "search and read its files with your tools; you cannot change anything.  Look "
           "before you answer, say in which file you found what you say, and be brief.")
   mestiere-harness-tools-reading)
  "The reader: it answers on the code, and changes nothing, so it never asks.")

(defconst mestiere-harness-operaio
  (mestiere-harness
   (concat "You work on the code in the folder you work in.  With your tools you can list, "
           "search and read its files, write and edit them, and run commands.  The user is "
           "asked before each write and each command, and may say no: then do not insist, "
           "ask why or do otherwise.  Read before you change, change little, and run the tests "
           "after, if there are any.  At the end say briefly what you did.")
   (append mestiere-harness-tools-reading mestiere-harness-tools-changing))
  "The worker: it reads, writes and runs in its folder; each change is asked.")

(defun mestiere-harness--word (word)
  "WORD of a command as it is read in a question: one word, whatever is in it.
In double quotes if it is empty or has a space, a quote or what does not show."
  (if (string-match-p "\\`[^\0-\s\"\x7f-\xa0]+\\'" word)
      word
    (let ((print-escape-newlines t)
          (print-escape-control-characters t))
      (prin1-to-string (substring-no-properties word)))))

(defun mestiere-harness--through (effect function)
  "EFFECT, with the plan it goes on with, if it does, passed through FUNCTION.
Whether it does Sinopia says, in `sinopia-effect-kinds'."
  (pcase (assq (car effect) sinopia-effect-kinds)
    (`(,tag ,_ k)
     (pcase-let ((`(,_ ,what ,k) effect))
       (list tag what (lambda (answer) (funcall function (funcall k answer))))))
    (_ effect)))

(defun mestiere-harness-question (effect)
  "What the user is asked before EFFECT, one that changes the world: a line.
Two commands are never the same line: what always is said to is known by it.  Of
a change that is neither a write nor a command, all that it is given is said."
  (pcase effect
    (`(write ,path ,_) (format "write %s" path))
    (`(,(or 'run 'live) ,command ,_)
     (concat "run " (mapconcat #'mestiere-harness--word (sinopia-effect--argv command) " ")))
    (`(,tag . ,given)
     (let ((given (if (memq 'k (assq tag sinopia-effect-kinds)) (butlast given) given))
           (print-escape-newlines t))
       (mapconcat (lambda (one)
                    (if (stringp one) (mestiere-harness--word one) (prin1-to-string one)))
                  (cons tag given) " ")))))

(defconst mestiere-harness-runners
  '("sh" "bash" "dash" "zsh" "ksh" "fish" "env" "sudo" "xargs" "nix" "python" "perl" "ruby"
    "node" "emacs")
  "The programs that run whatever they are told: leave for one is for a command.")

(defun mestiere-harness-always-of (question)
  "What saying always to QUESTION gives leave for: every write, or one program.
Of a program that runs others, `mestiere-harness-runners', only that command;
and of a change that is neither, only that change.  QUESTION is as
`mestiere-harness-question' gives it."
  ;; shortcut: the runners are a list, and one that is not there is a program like the others;
  ;; leave for the whole command, always, if the list is found short.
  (cond ((string-prefix-p "write " question) "write")
        ((string-prefix-p "run " question)
         (pcase-let ((`(,_ ,program . ,_) (split-string-and-unquote question " +")))
           (if (member (string-trim-right (file-name-nondirectory program) "[0-9.]+")
                       mestiere-harness-runners)
               question
             (concat "run " (mestiere-harness--word program)))))
        (t question)))

(defun mestiere-harness-guard (plan always)
  "PLAN, with a question to the user before each change it makes.
What a change is Sinopia says, with `sinopia-effect-kind': so none is let
through because a list here forgot it, and what is not an effect is refused.  A
change is done after a yes; after a no it is not, the model is told, and the
plan ends there: what follows was written for a change that was made.  ALWAYS is
what the user said always to, as `mestiere-harness-always-of' gives it: that
is done without asking, and so is what the user says always to on the way."
  ;; shortcut: what is said always to inside what a reading goes on with is not known to what
  ;; follows that reading: it is asked again, never less; when a tool needs it.
  (pcase plan
    ('nil nil)
    (`(,effect . ,rest)
     ;; What an effect goes on with is guarded too: a change after it is asked.
     (let ((done (lambda (always)
                   (cons (mestiere-harness--through
                          effect (lambda (plan) (mestiere-harness-guard plan always)))
                         (mestiere-harness-guard rest always)))))
       (if (not (eq (sinopia-effect-kind effect) 'changes))
           (funcall done always)
         (let* ((question (mestiere-harness-question effect))
                (key (mestiere-harness-always-of question)))
           (if (member key always)
               (funcall done always)
             (list (sinopia-effect-prompt
                    (concat question "\n")
                    (lambda (answer)
                      (pcase answer
                        (`(ok "y") (funcall done always))
                        (`(ok "a") (funcall done (cons key always)))
                        (_ (list (sinopia-effect-out (format "The user said no to: %s\n" question))
                                 (sinopia-effect-exit 1))))))))))))))

(defun mestiere-harness-system (harness folder agents)
  "What the model is told first: the prompt of HARNESS, FOLDER, and AGENTS.
AGENTS is the text of AGENTS.md of the folder, or nil."
  (concat (nth 1 harness)
          (format "\n\nThe folder you work in is %s." folder)
          (if agents (concat "\n\nThe instructions of the project, AGENTS.md:\n\n" agents) "")))

(defun mestiere-harness-request (model messages key)
  "What is sent to MODEL for MESSAGES: (URL HEADERS BODY).
MESSAGES are those of the conversation, as the model wants them.  KEY, if
given, is the secret that opens the service, a `sinopia-secret': HEADERS has it
as it is, and who sends them opens it.  BODY is a string of UTF-8."
  (pcase-let ((`(model ,url ,name (harness ,_ ,tools)) model))
    (list (concat (string-remove-suffix "/" url) "/chat/completions")
          (append '(("Content-Type" . "application/json"))
                  (and key (list (cons "Authorization" key))))
          (encode-coding-string
           (json-serialize
            `((model . ,name)
              (messages . ,(vconcat messages))
              (stream . :false)
              ,@(and tools
                     `((tools . ,(vconcat
                                  (seq-map (pcase-lambda (`(tool ,name ,description ,schema ,_))
                                             `((type . "function")
                                               (function (name . ,name)
                                                         (description . ,description)
                                                         (parameters . ,schema))))
                                           tools)))))))
           'utf-8))))

(defun mestiere-harness--open (headers)
  "HEADERS as they are sent, with the secret in them as its text."
  (seq-map (pcase-lambda (`(,name . ,value))
             (cons name (if (sinopia-secret-p value)
                            (concat "Bearer " (sinopia-secret-text value))
                          value)))
           headers))

(defun mestiere-harness-read (answer)
  "What ANSWER of the model says: (EVENTS CALLS MESSAGE), or (err TEXT).
ANSWER is the JSON of the chat completion, parsed into alists and lists.
EVENTS are the `mestiere-told' of its text and of the tools it uses; CALLS
each (ID NAME ARGUMENTS), ARGUMENTS the JSON text; MESSAGE is the answer as
it goes back into the conversation.  What the model thinks is not read."
  (pcase (alist-get 'message (car (alist-get 'choices answer)))
    ('nil (sinopia-err (format "The model answered no message: %s"
                               (or (alist-get 'message (alist-get 'error answer))
                                   (mestiere-brief (format "%S" answer))))))
    (message
     (let* ((text (or (alist-get 'content message) ""))
            (calls (seq-map (lambda (call)
                              (let ((function (alist-get 'function call)))
                                (list (alist-get 'id call) (alist-get 'name function)
                                      (or (alist-get 'arguments function) "{}"))))
                            (alist-get 'tool_calls message))))
       (sinopia-ok
        (list (append (and (not (string-blank-p text))
                           (list (mestiere-told-reply (string-trim text))))
                      (seq-map (pcase-lambda (`(,_ ,name ,arguments))
                                 (mestiere-told-use name (if (equal arguments "{}") "" arguments)))
                               calls))
              calls
              `((role . "assistant") (content . ,text)
                ,@(and calls
                       `((tool_calls . ,(vconcat
                                         (seq-map (pcase-lambda (`(,id ,name ,arguments))
                                                    `((id . ,id) (type . "function")
                                                      (function (name . ,name)
                                                                (arguments . ,arguments))))
                                                  calls))))))))))))

(defun mestiere-harness-plan (harness call folder)
  "The plan of CALL, (ID NAME ARGUMENTS), with HARNESS, in FOLDER.
\(ok PLAN), or (err TEXT): a tool the harness has not, or arguments that are no
JSON, are an error the model is told."
  (pcase-let ((`(,_ ,name ,arguments) call)
              (`(harness ,_ ,tools) harness))
    (pcase (seq-find (lambda (tool) (equal (nth 1 tool) name)) tools)
      ('nil (sinopia-err (format "You have no tool %s." name)))
      (`(tool ,_ ,_ ,_ ,plan)
       (pcase (sinopia-try (lambda () (json-parse-string arguments :object-type 'alist :array-type 'list
                                                         :null-object nil :false-object nil)))
         (`(ok ,(and parsed (pred listp) (guard (seq-every-p #'consp parsed))))
          (pcase (sinopia-try (lambda () (funcall plan parsed folder)))
            (`(ok ,planned) planned)
            (`(err ,failure) (sinopia-err (format "%s cannot be done so: %s" name
                                                  (error-message-string failure))))))
         (_ (sinopia-err (format "The arguments of %s are no JSON object: %s" name arguments))))))))

(provide 'mestiere-harness)
;;; mestiere-harness.el ends here
