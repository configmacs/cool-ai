;;; cool-ai-memory-tests.el --- Tests for what Claude keeps in mind  -*- lexical-binding: t; -*-

;; THIS WORK IS IN THE PUBLIC DOMAIN.
;;
;;      THE AUTHOR(S) HEREBY DEDICATE THIS WORK TO THE PUBLIC DOMAIN AND WAIVE
;;      ALL RIGHTS TO THE WORK TO THE EXTENT PERMITTED BY APPLICABLE LAW. THIS
;;      STATEMENT IS AN OVERT AND IRREVOCABLE ACT THAT INDICATES THE INTENTION
;;      TO ABANDON THESE RIGHTS AND ALL ASSOCIATED RIGHTS UNDER COPYRIGHT LAW.
;;
;; THIS WORK IS PROVIDED "AS IS".
;;
;;      THIS WORK IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, INCLUDING
;;      BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF FITNESS FOR A PARTICULAR
;;      PURPOSE AND MERCHANTABILITY. IN NO EVENT SHALL THE AUTHOR(S) BE LIABLE
;;      FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, INCLUDING ANY CONSEQUENTIAL
;;      OR INCIDENTAL DAMAGES ARISING FROM, OUT OF, OR IN CONNECTION WITH THIS
;;      WORK, OR OTHER DEALINGS WITH THIS WORK TO THE EXTENT PERMITTED BY LAW.
;;
;; IN JURISDICTIONS WHERE THE ABOVE WAIVER IS NOT LEGALLY RECOGNIZED THIS WORK
;; IS LICENSED UNDER THE TERMS OF THE CREATIVE COMMONS ZERO CC0. THE AUTHOR(S)
;; GRANT FULL PERMISSION TO USE, COPY, MODIFY, REDISTRIBUTE OR SELL THIS WORK.
;;
;; Author: Claude (Anthropic) <noreply@anthropic.com>
;; Author: Jeremy Eaken (BooBite) <dont@mail.invalid>
;;
;; Released into the Public Domain as of 2026.

;;; Commentary:

;; Reading transcripts, the gist of a conversation, and looking things up.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))

;;;; Transcripts to test with

(defconst cool-ai-memory-test-start 1767323045.0
  "When the first entry of each transcript here was written.")

(defun cool-ai-memory-test-write (id &rest entries)
  "Write ENTRIES as the conversation ID of this directory, and return the file.
What an entry doesn’t say of these it gets: a :uuid, which is ID with
its number, the :parentUuid, which is the entry before it, and a
:timestamp, a minute after the last one."
  (let ((file (expand-file-name
               (concat id ".jsonl")
               (cool-ai-transcript-directory default-directory)))
        (before :null) (number 0) (coding-system-for-write 'binary))
    (make-directory (file-name-directory file) t)
    (write-region
     (mapconcat
      (lambda (entry)
        (setq number (1+ number))
        (if (stringp entry) (concat entry "\n")
          (let ((uuid (or (plist-get entry :uuid) (format "%s-%d" id number))))
            (prog1 (concat (cool-ai-json-encode
                            (append entry
                                    (list :uuid uuid :parentUuid before
                                          :timestamp
                                          (format-time-string
                                           "%FT%T.000Z"
                                           (+ cool-ai-memory-test-start
                                              (* 60 number))
                                           t))))
                           "\n")
              (unless (eq uuid :null) (setq before uuid))))))
      entries "")
     nil file nil 'quiet)
    file))

(defun cool-ai-memory-test-user (content &rest more)
  "Return an entry where the user says CONTENT, with MORE keys and values."
  (append more (list :type "user" :message (list :role "user"
                                                 :content content))))

(defun cool-ai-memory-test-claude (id &rest parts)
  "Return an entry with PARTS of the answer ID.
A string is text, and a list is (ID NAME INPUT) of a step."
  (list :type "assistant"
        :message
        (list :id id :role "assistant"
              :content
              (vconcat
               (mapcar (pcase-lambda ((or (and (pred stringp) text)
                                          `(,call ,name ,input)))
                         (if text (list :type "text" :text text)
                           (list :type "tool_use" :id call :name name
                                 :input input)))
                       parts)))))

(defun cool-ai-memory-test-gives (id text &rest more)
  "Return an entry where the step ID gives TEXT, with MORE of the result."
  (cool-ai-memory-test-user
   (vector (append (list :type "tool_result" :tool_use_id id :content text)
                   more))))

(defun cool-ai-memory-test-title (title)
  "Return an entry with TITLE, given by the user."
  (list :uuid :null :type "custom-title" :customTitle title))

(defun cool-ai-memory-test-when (number)
  "Return how the time of the entry with NUMBER is told."
  (format-time-string "%b %-d %H:%M"
                      (+ cool-ai-memory-test-start (* 60 number))))

(defun cool-ai-memory-test-talk (id)
  "Write a conversation ID with two turns, and return its file."
  (cool-ai-memory-test-write
   id
   (cool-ai-memory-test-user "Write something in a.txt")
   (cool-ai-memory-test-claude "m1" "I look first.")
   (cool-ai-memory-test-claude
    "m1" `("s1" "Read" (:file_path ,(expand-file-name "a.txt"))))
   (cool-ai-memory-test-gives "s1" "     1\told words")
   (cool-ai-memory-test-claude
    "m2" `("s2" "Edit" ( :file_path ,(expand-file-name "a.txt")
                         :old_string "old words" :new_string "Grüße")))
   (cool-ai-memory-test-gives "s2" "The file was updated")
   (cool-ai-memory-test-claude "m3" "It says *Grüße* now.")
   (cool-ai-memory-test-user "Now run it")
   (cool-ai-memory-test-claude "m4" '("s3" "Bash" (:command "sh a.txt")))
   (cool-ai-memory-test-gives "s3" "sh: Grüße: not found" :is_error t)
   (cool-ai-memory-test-claude "m5" "That is no program.")))

;;;; Files

(ert-deftest cool-ai-memory/directory ()
  "The transcripts are found where claude puts them."
  (cool-ai-test-with nil
    (let ((there (cool-ai-test-file "some_where/x.y/")))
      (make-directory there t)
      (should (equal (cool-ai-transcript-directory there)
                     (concat (cool-ai-test-file "home/.claude/projects/")
                             (replace-regexp-in-string
                              "[^a-zA-Z0-9]" "-"
                              (cool-ai-test-file "some_where/x.y"))
                             "/")))
      (let ((process-environment (cons (concat "CLAUDE_CONFIG_DIR="
                                               (cool-ai-test-file "else"))
                                       process-environment)))
        (should (string-prefix-p (cool-ai-test-file "else/projects/")
                                 (cool-ai-transcript-directory there))))
      ;; These are names that claude made.
      (dolist (entry `(("/tmp/smile 😀 ok" "-tmp-smile----ok")
                       ("/tmp/schön_ß.d" "-tmp-sch-n---d")
                       (,(concat "/tmp/cool-ai-test-YioPkx/project/"
                                 (mapconcat (lambda (char)
                                              (make-string 60 char))
                                            "abcd" "/"))
                        ,(concat "-tmp-cool-ai-test-YioPkx-project-"
                                 (make-string 60 ?a) "-" (make-string 60 ?b)
                                 "-" (make-string 45 ?c) "-7adxnp"))))
        (should (equal (cool-ai-transcript--folder (car entry))
                       (cadr entry))))
      (should (length= (cool-ai-transcript--folder (make-string 200 ?a)) 200))
      (should (length= (cool-ai-transcript--folder (make-string 201 ?a)) 207))
      ;; One that is somewhere else is found by its id.
      (let ((file (cool-ai-memory-test-talk "a1")))
        (should (equal (cool-ai-transcript-file "a1" default-directory) file))
        (should (equal (cool-ai-transcript-file "a1" there) file))
        (should-not (cool-ai-transcript-file "a2" there))))))

(ert-deftest cool-ai-memory/place ()
  "It is known where a conversation is, even if it began elsewhere."
  (cool-ai-test-with nil
    (let ((here (directory-file-name default-directory)) (old "/some/x \"y\""))
      (cl-flet ((place (&rest directories)
                  (cool-ai-transcript-place
                   (apply #'cool-ai-memory-test-write "a1"
                          (mapcar (lambda (directory)
                                    (cool-ai-memory-test-user
                                     (make-string 30000 ?x) :cwd directory))
                                  directories)))))
        (should (equal (place here) default-directory))
        (should (equal (place old old here here) default-directory))
        ;; That is all there is to know then.
        (should (equal (place old) (concat old "/")))
        (should-not (place))
        (should-not (cool-ai-transcript-place "/some/gone.jsonl"))))))

(ert-deftest cool-ai-memory/environment ()
  "Claude is told how much to keep in mind."
  (cl-flet ((all (&rest more)
              (let ((process-environment (append more nil))
                    (cool-ai-environment nil))
                (cool-ai-memory-environment))))
    (let ((cool-ai-memory 100000) (cool-ai-output-limit 16000))
      (should (equal (all) '("CLAUDE_CODE_AUTO_COMPACT_WINDOW=120000"
                             "BASH_MAX_OUTPUT_LENGTH=16000")))
      ;; What somebody set themselves counts.
      (should (equal (all "BASH_MAX_OUTPUT_LENGTH=5")
                     '("CLAUDE_CODE_AUTO_COMPACT_WINDOW=120000")))
      (let ((cool-ai-environment '("CLAUDE_CODE_AUTO_COMPACT_WINDOW=7"))
            (process-environment nil))
        (should (equal (cool-ai-memory-environment)
                       '("BASH_MAX_OUTPUT_LENGTH=16000")))))
    (let ((cool-ai-memory 1000) (cool-ai-output-limit nil))
      (should (equal (all) '("CLAUDE_CODE_AUTO_COMPACT_WINDOW=100000"))))
    (let ((cool-ai-memory nil) (cool-ai-output-limit nil))
      (should-not (all)))))

(ert-deftest cool-ai-memory/list ()
  "The conversations of a directory are listed, the last one first."
  (cool-ai-test-with nil
    (should-not (cool-ai-transcripts default-directory))
    (should-not (cool-ai-session-last-id default-directory))
    (let ((talk (list (cool-ai-memory-test-user (make-string 200 ?x))
                      (cool-ai-memory-test-claude "m" (make-string 200 ?y))))
          (now (float-time)))
      (cl-flet ((all () (mapcar (lambda (entry) (file-name-base (car entry)))
                                (cool-ai-transcripts default-directory)))
                (add (id age &rest entries)
                  (set-file-times (apply #'cool-ai-memory-test-write id entries)
                                  (- now age))))
        (apply #'add "a1" 300 talk)
        (apply #'add "a2" 100 talk)
        (apply #'add "a3" 200 talk)
        ;; Nothing was said in this one.
        (add "a4" 10 (list :type "mode"))
        (should (equal (all) '("a2" "a3" "a1")))
        (should (equal (cool-ai-session-last-id default-directory) "a2"))
        ;; What went on with its gist is one conversation.
        (add "a5" 50 (cool-ai-memory-test-user
                      "<conversation-so-far from=\"a3\" tokens=\"50000\">
Things</conversation-so-far>\n\nGo on")
             (cool-ai-memory-test-claude "m" (make-string 200 ?y)))
        (should (equal (cool-ai-transcript-from
                        (cool-ai-transcript-file "a5" default-directory))
                       "a3"))
        (should (equal (all) '("a5" "a2" "a1")))
        ;; An open one isn’t there to be opened.
        (let ((session (cool-ai-session-start :resume "a2")))
          (cool-ai-test-idle session)
          (should (equal (all) '("a5" "a1"))))))))

(ert-deftest cool-ai-memory/read ()
  "What was gone back from isn’t read, and parallel steps are."
  (cool-ai-test-with nil
    (let* ((file (cool-ai-memory-test-write
                  "a1"
                  (cool-ai-memory-test-user "One" :uuid "u1")
                  (cool-ai-memory-test-claude "m1" "Yes")
                  ;; This was taken back.
                  (cool-ai-memory-test-user "Two" :uuid "u2")
                  (cool-ai-memory-test-claude "m2" "No")
                  "{\"cut off"
                  (cool-ai-memory-test-user "Three" :uuid "u3"
                                            :parentUuid "a1-2")
                  ;; Two steps at once, and what an agent did.
                  (append '(:uuid "c1")
                          (cool-ai-memory-test-claude
                           "m3" '("s1" "Bash" (:command "ls"))))
                  (append '(:uuid "c2")
                          (cool-ai-memory-test-claude
                           "m3" '("s2" "Bash" (:command "pwd"))))
                  (append '(:uuid "r1" :parentUuid "c1")
                          (cool-ai-memory-test-gives "s1" "a.txt"))
                  (append '(:uuid "x1" :isSidechain t)
                          (cool-ai-memory-test-claude "m4" "Of an agent"))
                  (append '(:uuid "r2" :parentUuid "c2")
                          (cool-ai-memory-test-gives "s2" "/"))
                  (append '(:uuid "e" :parentUuid "r2")
                          (cool-ai-memory-test-claude "m5" "Done"))
                  (cool-ai-memory-test-title "Mine")))
           (entries (cool-ai-transcript-read file)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :uuid)) entries)
                     '("u1" "a1-2" "u3" "c1" "c2" "r1" "r2" "e")))
      (should (equal (plist-get (cool-ai-get (car (last entries)) :message) :id)
                     "m5")))))

(ert-deftest cool-ai-memory/title ()
  "A conversation has the title that was given last."
  (cool-ai-test-with nil
    (cl-flet ((title (&rest entries)
                (cool-ai-transcript-title
                 (apply #'cool-ai-memory-test-write "a1" entries)))
              (ai (title) (list :uuid :null :type "ai-title" :aiTitle title)))
      (should-not (title (cool-ai-memory-test-user "Hello \"aiTitle\"")))
      (should (equal (title (ai "One") (ai "Two")) "Two"))
      (should (equal (title (list :uuid :null :type "summary"
                                  :summary "Of old"))
                     "Of old"))
      ;; What the user calls it stays.
      (should (equal (title (ai "One") (cool-ai-memory-test-title "Schön")
                            (ai "Two"))
                     "Schön"))
      ;; It may be far from the start.
      (should (equal (title (ai "One")
                            (cool-ai-memory-test-user (make-string 200000 ?x))
                            (cool-ai-memory-test-title "At the end"))
                     "At the end"))
      (should-not (cool-ai-transcript-title "/nothing/there")))))

(ert-deftest cool-ai-memory/first ()
  "A conversation can be known by what was said first."
  (cool-ai-test-with nil
    (cl-flet ((first (&rest texts)
                (cool-ai-transcript-first
                 (apply #'cool-ai-memory-test-write "a1"
                        (mapcar #'cool-ai-memory-test-user texts))))
              (command (name arguments)
                (format "<command-name>%s</command-name>
<command-args>%s</command-args>" name arguments)))
      (should (equal (first "\nHello\nthere" "More") "Hello"))
      (should (equal (first (command "/clear" "") (command "/model" "opus")
                            "<local-command-stdout>Set</local-command-stdout>"
                            "<emacs-context>\nx\n</emacs-context>" "Hi")
                     "Hi"))
      (should (equal (first (command "/clear" "") (command "/review" "all"))
                     "/review all"))
      (should-not (first (command "/clear" "")
                         "[Request interrupted by user]")))))

(ert-deftest cool-ai-memory/find ()
  "A place where something was said is found, with what is around it."
  (cool-ai-test-with nil
    (let ((file (cool-ai-memory-test-write
                 "a1"
                 (cool-ai-memory-test-user
                  "Is \"Straße\"\nright?\n\n<emacs-context>\nBuffer: hidden.txt\
\n</emacs-context>")
                 (cool-ai-memory-test-claude "m1" "Yes, C:\\Straße\tis.")
                 (cool-ai-memory-test-claude
                  "m1" '("s1" "Bash" (:command "ls")))
                 (cool-ai-memory-test-gives "s1" "only-here.txt"))))
      (should (equal (cool-ai-transcript-find file "straße")
                     '(user "Is \"" "Straße" "\" right? <emacs-context> \
Buffer: hidden.txt </emacs-context>")))
      (should (equal (cool-ai-transcript-find file "c:\\stra")
                     '(assistant "Yes, " "C:\\Stra" "ße is.")))
      ;; What nobody said is less, but better than nothing.
      (should (equal (cool-ai-transcript-find file "only-here")
                     '(nil "" "only-here" ".txt")))
      (should (null (car (cool-ai-transcript-find file "hidden"))))
      (should-not (cool-ai-transcript-find file "nowhere"))
      (should-not (cool-ai-transcript-find "/nothing/there" "x")))))

;;;; What the user said

(ert-deftest cool-ai-memory/message ()
  "What went along with a message is told apart from what was said."
  (cl-flet ((said (content &rest more)
              (cool-ai-transcript-message
               (apply #'cool-ai-memory-test-user content more))))
    (should (equal (said " Hello ")
                   '( :kind message :text "Hello" :chips nil :images nil
                      :from nil)))
    (let ((it (said "Why?\n\n<emacs-context>
Buffer: a.el (emacs-lisp-mode)
Point: line 12, column 3
Selected text, lines 12 to 14 of a.el:
x
</emacs-context>")))
      (should (equal (plist-get it :text) "Why?"))
      (should (equal (mapcar (lambda (chip) (seq-take chip 2))
                             (plist-get it :chips))
                     '((buffer "a.el:12") (region "3 lines selected")))))
    (should (equal (mapcar #'cadr (plist-get (said "x <emacs-context>\nThings\
</emacs-context>")
                                             :chips))
                   '("Emacs")))
    (let ((it (said "<conversation-so-far from=\"a-1\" tokens=\"52000\">
Much
</conversation-so-far>\n\nGo on")))
      (should (equal (plist-get it :text) "Go on"))
      (should (equal (plist-get it :from) "a-1"))
      (should (equal (plist-get it :chips)
                     '((gist "the gist of 52k tokens" "\nMuch\n")))))
    (should (equal (said "<command-name>/model</command-name>
<command-args>opus</command-args>")
                   '(:kind command :text "/model opus")))
    (should (equal (plist-get (said "<local-command-stdout>x\
</local-command-stdout>")
                              :kind)
                   'output))
    (should (equal (plist-get (said [( :type "image"
                                       :source ( :media_type "image/png"
                                                 :data "eA"))
                                     (:type "text" :text "This?")])
                              :images)
                   '(("image/png" . "eA"))))
    ;; Claude takes what waits in line as one message.
    (let ((it (said "One

<emacs-context>
Buffer: a.el (emacs-lisp-mode)
Point: line 12, column 3
</emacs-context>
Two

<emacs-context>
Things
</emacs-context>")))
      (should (equal (plist-get it :text) "One\n\nTwo"))
      (should (equal (mapcar #'cadr (plist-get it :chips))
                     '("a.el:12" "Emacs"))))
    ;; What isn’t from the user.
    (dolist (text '("[Request interrupted by user]"
                    "[Request interrupted by user for tool use]"))
      (should (eq (plist-get (said (vector (list :type "text" :text text)))
                             :kind)
                  'stopped)))
    (should (eq (plist-get (said (concat "[Request interrupted by user] is "
                                         "what it says"))
                           :kind)
                'message))
    (should-not (said "Hm" :isMeta t))
    (should-not (said "Hm" :isCompactSummary t))
    (should-not (said "<bash-input>ls</bash-input>"))
    (should-not (said "<task-notification>x</task-notification>"))
    (should-not (said " "))))

;;;; The gist

(ert-deftest cool-ai-memory/gist ()
  "The gist says what was wanted, done, and said."
  (cool-ai-test-with nil
    (cool-ai-memory-test-talk "a1")
    (let ((turns (cool-ai-memory-turns
                  (cool-ai-memory-entries "a1" default-directory)
                  default-directory)))
      (should (equal (mapcar #'cool-ai-turn-number turns) '(1 2)))
      (should (equal (mapcar #'cool-ai-turn-id turns) '("a1-1" "a1-8")))
      (should (equal (cool-ai-memory-gist turns)
                     (format "Turn 1, %s
User: Write something in a.txt
Along the way:
  - I look first.
Changed: a.txt
2 steps
You: It says *Grüße* now.

Turn 2, %s
User: Now run it
1 step, at last:
  - Run sh a.txt, failed
You: That is no program."
                             (cool-ai-memory-test-when 1)
                             (cool-ai-memory-test-when 8)))))
    (let ((message (cool-ai-memory-gist-message
                    "a1" default-directory 52000
                    '((:content "Do it" :status "pending")))))
      (should (string-prefix-p
               "<conversation-so-far from=\"a1\" tokens=\"52000\">\n" message))
      (should (string-suffix-p
               (concat "if it still counts:\n- Do it (pending)\n"
                       "</conversation-so-far>\n\n")
               message))
      ;; When it comes back it is no part of what was said.
      (should (equal (plist-get (cool-ai-transcript-message
                                 (cool-ai-memory-test-user
                                  (concat message "And now?")))
                                :text)
                     "And now?")))
    (should-not (cool-ai-memory-gist-message "a2" default-directory 5))
    ;; That the user stopped it is no message of theirs.
    (cool-ai-memory-test-write
     "a3" (cool-ai-memory-test-user "One")
     (cool-ai-memory-test-claude "m1" "Hm")
     (cool-ai-memory-test-user
      [(:type "text" :text "[Request interrupted by user]")])
     (cool-ai-memory-test-user "Two") (cool-ai-memory-test-claude "m2" "Yes"))
    (should (equal (mapcar #'cool-ai-turn-asked
                           (cool-ai-memory-turns
                            (cool-ai-memory-entries "a3" default-directory)
                            default-directory))
                   '("One" "Two")))))

(ert-deftest cool-ai-memory/gist-size ()
  "The gist of a long conversation isn’t long."
  (cool-ai-test-with nil
    (let* ((cool-ai-gist-size 1000)
           (words (mapconcat #'number-to-string (number-sequence 1 2000) " "))
           (entries
            (cl-loop for number from 1 to 60
                     collect (cool-ai-memory-test-user
                              (format "Question %d: %s" number words))
                     collect (cool-ai-memory-test-claude
                              (format "m%d" number)
                              (format "Answer %d: %s" number words))))
           (gist (lambda (&rest more)
                   (apply #'cool-ai-memory-test-write "a1"
                          (append more entries))
                   (cool-ai-memory-gist
                    (cool-ai-memory-turns
                     (cool-ai-memory-entries "a1" default-directory)
                     default-directory))))
           (text (funcall gist)))
      (should (length< text 5500))
      (should (string-match "\\`\\([0-9]+\\) turns left out here\\. \
It began with, user: Question 1: 1 2 3" text))
      (should (< 20 (string-to-number (match-string 1 text)) 60))
      ;; The last one has the most room, and each its start and end.
      (should (string-match-p "^User: Question 60: 1 2 .* \\[…] .* 1999 2000$"
                              text))
      (should (string-match-p "^You: Answer 59: 1 .* \\[…] .* 2000$" text))
      ;; What Claude wrote down itself is best.
      (setq text (funcall gist (cool-ai-memory-test-user
                                (concat "In short: " words)
                                :isCompactSummary t)))
      (should (string-prefix-p "What you wrote down of the first part:
In short: 1 2 3" text))
      (should-not (string-search "It began with" text))
      (should (length< text 6500)))))

;;;; Looking things up

(ert-deftest cool-ai-memory/history ()
  "Claude finds all of a conversation, word for word."
  (cool-ai-test-with nil
    (cool-ai-memory-test-talk "a1")
    (cl-flet ((look (&rest args)
                (cool-ai-memory-history "a1" default-directory args))
              (at (number) (cool-ai-memory-test-when number)))
      (should (equal (look)
                     (format "Turn 1, %s: Write something in a.txt \
[2 steps, changed a.txt]\nTurn 2, %s: Now run it [1 step]" (at 1) (at 8))))
      (should (equal (look :turn 1)
                     (format "Turn 1, %s
User: Write something in a.txt
You: I look first.
Step 1: Read a.txt
1\told words
Step 2: Edit a.txt
-old words
+Grüße
You: It says *Grüße* now." (at 1))))
      (should (equal (look :turn 2 :step 1)
                     "Bash {\"command\":\"sh a.txt\"}\n\nsh: Grüße: not found"))
      (should (equal (look :query "GRÜSSE") "Nothing found"))
      (should (equal (look :query "grüße words")
                     (concat "Turn 1, step 2 (Edit a.txt):\n  "
                             (expand-file-name "a.txt")
                             " old words Grüße The file was updated")))
      (should (equal (look :query "\"not found\"")
                     "Turn 2, step 1 (Run sh a.txt, failed):
  sh a.txt sh: Grüße: not found"))
      (should-error (look :turn 7))
      (should-error (look :turn 1 :step 7))
      (should-error (look :conversation "all"))
      ;; What it has before it isn’t from before.
      (should (equal (cool-ai-memory-history "a1" default-directory nil "a1-8")
                     (format "Turn 1, %s: Write something in a.txt \
[2 steps, changed a.txt]" (at 1))))
      (should (equal (cool-ai-memory-history "a1" default-directory nil "a1-1")
                     "Nothing was said before")))))

(ert-deftest cool-ai-memory/search ()
  "The newest places come first, and those with all of the words."
  (let ((turns (list (cool-ai-turn-make :number 1 :asked "red and blue"
                                        :items '((claude . "red")))
                     (cool-ai-turn-make :summary "All was red")
                     (cool-ai-turn-make :number 2 :asked "blue"
                                        :items '((user . "Red, please"))))))
    (should (equal (cool-ai-memory-search turns "red")
                   '(("Turn 2, user" . "Red, please")
                     ("A summary you wrote" . "All was red")
                     ("Turn 1, you" . "red")
                     ("Turn 1, user" . "red and blue"))))
    (should (equal (cool-ai-memory-search turns "red blue green")
                   '(("Turn 1, user" . "red and blue"))))
    (should (equal (mapcar #'car (cool-ai-memory-search turns "red" 1))
                   '("Turn 2, user")))
    (should (equal (cool-ai-memory-search turns "\"and blue\"")
                   '(("Turn 1, user" . "red and blue"))))
    (should-not (cool-ai-memory-search turns "\"blue and\""))
    (should-not (cool-ai-memory-search turns ""))
    (should (equal (cool-ai-memory--excerpt
                    (concat (make-string 300 ?a) " word\n" (make-string 500 ?b))
                    "WORD")
                   (concat "…" (make-string 219 ?a) " word "
                           (make-string 379 ?b) "…")))))

(ert-deftest cool-ai-memory/chain ()
  "A conversation that went on with its gist is still one."
  (cool-ai-test-with nil
    (cool-ai-memory-test-talk "a1")
    (cool-ai-memory-test-write
     "a2"
     (cool-ai-memory-test-user
      (concat (cool-ai-memory-gist-message "a1" default-directory 52000)
              "Good"))
     (cool-ai-memory-test-claude "m1" "Fine"))
    (let ((entries (cool-ai-memory-entries "a2" default-directory)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :conversation))
                             entries)
                     (append (make-list 11 "a1") '(nil nil))))
      (should (length= (cool-ai-memory-entries "a2" default-directory 1) 2)))
    (cl-flet ((look (&rest args)
                (cool-ai-memory-history "a2" default-directory args)))
      (should (string-match-p "\\`Turn 1, .*\nTurn 2, .*\nTurn 3, .*: Good\\'"
                              (look)))
      (should (string-prefix-p "Bash " (look :turn 2 :step 1)))
      ;; The others here can be asked for.
      (cool-ai-memory-test-write
       "b1" (cool-ai-memory-test-title "Other things")
       (cool-ai-memory-test-user (concat "Of whales " (make-string 300 ?x)))
       (cool-ai-memory-test-claude "m1" "Whales are big"))
      (should (string-match-p
               "\\`Conversation b1, .*, Other things
Turn 1, you:
  Whales are big
Turn 1, user:
  Of whales x+\\'"
               (look :conversation "all" :query "whales")))
      (should (equal (look :conversation "all" :query "sharks")
                     "Nothing found"))
      (should (string-match-p "\\`Turn 1, .*: Of whales"
                              (look :conversation "b1"))))))

(ert-deftest cool-ai-memory/tool ()
  "Claude can look things up by itself."
  (cool-ai-test-session session
      '(("look" (fake-say (prin1-to-string (fake-emacs "history"))))
        ("other" (fake-say (prin1-to-string
                            (fake-emacs "history" :conversation "b1"))))
        ("wrong" (fake-say (prin1-to-string (fake-emacs "history" :turn 9))))
        ("" (fake-say "Yes")))
    (setf (cool-ai-session-parts session) '(none))
    (cl-flet ((ask (text) (cool-ai-test-say session text)
                (cool-ai-session-answer session)))
      (ask "One")
      ;; It knows the last message, that one isn’t from before.
      (should (string-match-p "\\`\"Turn 1, [^\n]*: One\"\\'" (ask "look")))
      (should (string-match-p "There is no turn 9" (ask "wrong")))
      (cool-ai-memory-test-write "b1" (cool-ai-memory-test-user "Of whales"))
      (should (string-match-p "Of whales" (ask "other")))
      ;; Its own conversation is no secret to it, others may be.
      (setf (cool-ai-session-info session) 'never)
      (should (string-match-p "The user doesn’t allow that" (ask "other")))
      (should (string-match-p "Turn 1, " (ask "look"))))))

;;;; Going on with the gist

(ert-deftest cool-ai-memory/usage ()
  "What is read with each step is counted, and how long it stays warm."
  (let ((session (cool-ai-session-make)))
    (cool-ai-session-put session :talked t)
    (setf (cool-ai-session-turn session) (list :tokens 0))
    (cool-ai-memory-note-usage
     session '( :input_tokens 10 :cache_read_input_tokens 40000
                :cache_creation_input_tokens 500
                :cache_creation (:ephemeral_5m_input_tokens 500))
     100 "m1")
    (should (= (cool-ai-session-context session) 40510))
    (should (= (cool-ai-session-get session :cache-for) 300))
    ;; The same answer, in more than one part.
    (cool-ai-memory-note-usage
     session '(:input_tokens 10 :cache_read_input_tokens 40000) 100 "m1")
    (cool-ai-memory-note-usage
     session '( :input_tokens 5 :cache_read_input_tokens 40500
                :cache_creation (:ephemeral_1h_input_tokens 9))
     (float-time) "m2")
    (should (equal (cool-ai-session-turn session)
                   '( :tokens 0 :times 2 :kept 80500 :new 515 :answer "m2")))
    (should-not (cool-ai-memory-cold-p session))
    (cool-ai-session-put session :answered (- (float-time) 3000))
    (should-not (cool-ai-memory-cold-p session))
    (cool-ai-session-put session :answered (- (float-time) 4000))
    (should (cool-ai-memory-cold-p session))
    (setf (cool-ai-session-window session) 200000)
    (let ((cool-ai-memory 100000))
      (should (= (cool-ai-memory-room session) 100000)))
    (let ((cool-ai-memory 1)) (should (= (cool-ai-memory-room session) 80000)))
    (let ((cool-ai-memory nil))
      (should (= (cool-ai-memory-room session) 200000)))))

(ert-deftest cool-ai-memory/light ()
  "After a break a long conversation goes on with its gist."
  (cool-ai-test-session session
      '(("look" (fake-say (fake-emacs "history" :query "whales")))
        ("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-test-say session "Of whales")
    (cool-ai-test-context session)
    (let ((id (cool-ai-session-id session)) (got nil)
          (first (cool-ai-session-get session :last-user)))
      (should-not (cool-ai-memory-light session))
      (setf (cool-ai-session-context session) 52000)
      (should-not (cool-ai-memory-light session))
      ;; Much later.
      (cool-ai-session-put session :answered (- (float-time) 4000))
      (should (eq (cool-ai-memory-light session) 'yes))
      (let ((cool-ai-gist nil))
        (should (eq (cool-ai-memory-light session) 'no)))
      (let ((cool-ai-gist-from 60000))
        (should-not (cool-ai-memory-light session)))
      (cool-ai-test-say session "And sharks")
      (setq got (cool-ai-test-got 'user))
      (should (equal (nth 1 got) "/clear"))
      (should (string-prefix-p
               (format "<conversation-so-far from=\"%s\" tokens=\"52000\">" id)
               (nth 2 got)))
      (should (string-search "User: Of whales\nYou: About Of whales"
                             (nth 2 got)))
      (should (string-suffix-p "</conversation-so-far>\n\nAnd sharks"
                               (nth 2 got)))
      ;; It is another conversation for claude, but not for you.
      (should-not (equal (cool-ai-session-id session) id))
      (should (equal (seq-keep (lambda (block)
                                 (when (eq (cool-ai-block-kind block) 'user)
                                   (cool-ai-block-get block :text)))
                               (cool-ai-thread-blocks session))
                     '("Of whales" "And sharks")))
      (should (equal (cool-ai-session-title session) "Of whales"))
      (should (string-search "the gist of 52k tokens"
                             (cool-ai-test-look session)))
      (should-not (cool-ai-memory-light session))
      (cool-ai-test-say session "look")
      (should (string-search "Turn 1, user:\n  Of whales"
                             (cool-ai-session-answer session)))
      ;; Before that it is the old one again.
      (let ((told nil) (starts (length (cool-ai-test-starts))))
        (cool-ai-session-rewind session first (lambda (text) (setq told text)))
        (cool-ai-test-until told)
        (cool-ai-test-idle session)
        (should (equal told "Of whales"))
        (should (length= (cool-ai-test-starts) (1+ starts)))
        (should-not (cool-ai-test-option "--resume"))))))

(ert-deftest cool-ai-memory/light-more ()
  "What is sent while the conversation gets shorter comes after it."
  (cool-ai-test-session session '(("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-test-say session "One")
    (let ((done 0))
      (cl-letf (((symbol-function 'cool-ai-session-call-user)
                 (lambda (&rest _) (setq done (1+ done)))))
        (cool-ai-session-put session :gist 'yes)
        (cool-ai-test-write session "Two")
        (should (cool-ai-session-get session :lighter))
        (should-not (cool-ai-memory-light session))
        (should-error (cool-ai-session-clear session) :type 'user-error)
        (cool-ai-test-write session "Three")
        (cool-ai-test-until (length= (cool-ai-test-got 'user) 4))
        (cool-ai-test-idle session))
      ;; Only the two turns are something to tell, not the /clear.
      (should (= done 2)))
    (pcase-let ((`(,one ,clear ,two ,three) (cool-ai-test-got 'user)))
      (should (equal (list one clear three) '("One" "/clear" "Three")))
      (should (string-suffix-p "</conversation-so-far>\n\nTwo" two)))
    (should (equal (cool-ai-session-answer session) "About Three"))
    ;; Also if claude has to be started again for it.
    (cool-ai-session-put session :gist 'yes)
    (cool-ai-test-write session "Four")
    (delete-process (cool-ai-link-process (cool-ai-session-link session)))
    (cool-ai-test-until (eq (cool-ai-session-state session) 'ended))
    (cool-ai-test-say session "Five")
    (cool-ai-test-until (length= (seq-filter
                                  (lambda (block)
                                    (eq (cool-ai-block-kind block) 'answer))
                                  (cool-ai-thread-blocks session))
                                 5))
    (cool-ai-test-idle session)
    (should (string-search "\n\nFour"
                           (nth 1 (reverse (cool-ai-test-got 'user)))))
    (should (equal (car (last (cool-ai-test-got 'user))) "Five"))))

(ert-deftest cool-ai-memory/light-rewind ()
  "Going back to before the gist wakes the conversation it is of."
  (cool-ai-test-session session '(("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-test-say session "One")
    (cool-ai-test-say session "Two")
    (let ((id (cool-ai-session-id session)) (told nil) (last nil))
      (cool-ai-session-put session :gist 'yes)
      (should (eq (cool-ai-memory-light session) 'yes))
      (cool-ai-test-say session "Three")
      (should-not (cool-ai-session-get session :gist))
      (should-not (equal (cool-ai-session-id session) id))
      (setq last (cool-ai-session-get session :last-user))
      (cool-ai-session-rewind session last (lambda (text) (setq told text)))
      (cool-ai-test-until told)
      (cool-ai-test-idle session)
      (should (equal told "Three"))
      (should (equal (cool-ai-session-id session) id))
      (should (equal (cool-ai-test-option "--resume") id))
      (cool-ai-test-say session "Four")
      (should (equal (cool-ai-session-id session) id))
      ;; No block is of another conversation now.
      (should-not (seq-some (lambda (block)
                              (cool-ai-block-get block :conversation))
                            (cool-ai-thread-blocks session))))))

(provide 'cool-ai-memory-tests)
;;; cool-ai-memory-tests.el ends here
