;;; cool-ai-cards-tests.el --- Tests for the decisions  -*- lexical-binding: t; -*-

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

;; What Claude asks before it goes on: how the cards look, what their buttons,
;; keys and the composer answer, and what becomes of more than one of them.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))

(defun cool-ai-cards-test-text (session)
  "Return the lines of the card that SESSION shows, without the rail."
  (let ((rail " ┃"))
    (mapcar (lambda (line) (string-remove-prefix
                            " " (string-remove-prefix rail line)))
            (seq-take-while
             (lambda (line) (string-prefix-p rail line))
             (seq-drop-while
              (lambda (line) (not (string-prefix-p rail line)))
              (cool-ai-test-lines
               session (marker-position (cool-ai-session-dock session))))))))

(defun cool-ai-cards-test-buttons (session)
  "Return the buttons of the card that SESSION shows, each with its key."
  (cool-ai-thread-flush session)
  (mapcar (lambda (entry) (concat (nth 0 entry) " " (nth 1 entry)))
          (cool-ai-card-buttons (car (cool-ai-session-cards session)))))

(defun cool-ai-cards-test-reply ()
  "Return the last answer that claude got from Emacs."
  (car (last (cool-ai-test-replies))))

(defun cool-ai-cards-test-steps (session)
  "Return (STATE . NOTE) for each step in SESSION, in order."
  (mapcan (lambda (block)
            (mapcar (lambda (step)
                      (cons (cool-ai-step-state step) (cool-ai-step-note step)))
                    (cool-ai-block-steps block)))
          (cool-ai-thread-blocks session)))

(defun cool-ai-cards-test-notes (session)
  "Return the texts of the notes in the thread of SESSION."
  (cl-loop for block in (cool-ai-thread-blocks session)
           when (eq (cool-ai-block-kind block) 'note)
           collect (substring-no-properties (cool-ai-block-get block :text))))

(defun cool-ai-cards-test-at ()
  "Return the key of the button that point is on, or nil."
  (when-let* ((id (get-text-property (point) 'cool-ai-id)))
    (string-remove-prefix "cool-ai-card-" (symbol-name id))))

(defconst cool-ai-cards-test-rule
  '( :type "addRules" :rules [(:toolName "Bash" :ruleContent "npm test:*")]
     :behavior "allow" :destination "localSettings")
  "A change of the rules that claude suggests.")

;;;; May this tool be used?

(ert-deftest cool-ai-cards/permit ()
  "Claude waits for a yes before it uses a tool."
  (cool-ai-test-session session
      '(("." (fake-use "Bash" '(:command "npm test" :description "Test it")
                       "All fine" :ask '(:decision_reason "It runs code"))
         (fake-say "Right.")))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session 'permit)
    (should (equal (cool-ai-cards-test-text session)
                   '("Run this command?" "" " npm test" "Test it"
                     "It runs code" "" "[y Yes]  [n No…]  [e Change it]")))
    (should (equal (cool-ai-test-hint session) "┃ Or say what to do instead"))
    (should (string-search "Waiting for you" (cool-ai-test-look session)))
    (should (equal (cool-ai-cards-test-steps session) '((waiting))))
    (cool-ai-test-press session "Yes")
    (should-not (cool-ai-session-cards session))
    (should-not (cool-ai-cards-test-text session))
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply) '(:behavior "allow")))
    (should (equal (cool-ai-cards-test-steps session) '((done))))
    (should (equal (cool-ai-session-answer session) "Right."))))

(ert-deftest cool-ai-cards/looks ()
  "Each tool says what it is about."
  (cool-ai-test-session session nil
    (write-region "one\ntwo\nthree\n" nil "a.txt" nil 'quiet)
    (cool-ai-test-answers
     `(("." ,@(mapcar
               (pcase-lambda (`(,name ,input . ,more))
                 `(fake-use ,name ',input "ok" :ask ',(or more t)))
               `(("Bash" (:command "sleep 9" :run_in_background t))
                 ("Edit" ( :file_path ,(expand-file-name "a.txt")
                           :old_string "two" :new_string "2"))
                 ("Write" ( :file_path ,(expand-file-name "b.txt")
                            :content "x\ny\n")
                  :blocked_path "/other/b.txt" :agent_id "a1")
                 ("Write" ( :file_path ,(expand-file-name "a.txt")
                            :content "one\n"))
                 ("Read" (:file_path "/other/c.txt"))
                 ("WebFetch" (:url "https://example.org" :prompt "What is it?"))
                 ("WebSearch" (:query "emacs 31"))
                 ("EnterPlanMode" nil)
                 ("mcp__my_files__copy_it"
                  (:from "a\nb" :to "c" :options (:force t :parts [1 2])))
                 ("TodoRead" nil))))))
    (cool-ai-test-write session "Go")
    (dolist (look
             '(("Run this beside?" "" " sleep 9" ""
                "[y Yes]  [n No…]  [e Change it]")
               ("Edit a.txt? +1 −1" "" "1   one" "2 − two" "2 + 2" "3   three"
                "" "[y Yes]  [n No…]  [e Change it]")
               ("Create b.txt? +2" "" "1 + x" "2 + y"
                "An agent of Claude asks this."
                "/other/b.txt is outside of where Claude works."
                "" "[y Yes]  [n No…]  [e Change it]")
               ("Rewrite a.txt? −2" "" "1   one" "2 − two" "3 − three"
                "" "[y Yes]  [n No…]  [e Change it]")
               ("Read /other/c.txt?" "" "[y Yes]  [n No…]")
               ("Read this page?" "" "https://example.org" "What is it?" ""
                "[y Yes]  [n No…]")
               ("Search the web?" "" "emacs 31" "" "[y Yes]  [n No…]")
               ("Look around and make a plan first?" "" "[y Yes]  [n No…]")
               ("Use copy it of my files?" "" "from" "a" "b" "to  c"
                "options  {\"force\":true,\"parts\":[1,2]}"
                "" "[y Yes]  [n No…]")
               ("Todoread?" "" "[y Yes]  [n No…]")))
      (let ((card (cool-ai-test-card session 'permit)))
        (should (equal (cool-ai-cards-test-text session) look))
        (cool-ai-test-press session "Yes")
        (cool-ai-test-until
         (not (eq card (car (cool-ai-session-cards session)))))))
    (cool-ai-test-idle session)
    (should (equal (delete-dups (cool-ai-cards-test-steps session))
                   '((done))))))

(ert-deftest cool-ai-cards/long ()
  "What is too long for a card is cut, and a button shows the rest."
  (cool-ai-test-session session
      `(("." (fake-use "Bash" '(:command ,(mapconcat #'number-to-string
                                                     (number-sequence 1 60)
                                                     "\n"))
                       "ok" :ask t)))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    (let* ((text (cool-ai-cards-test-text session))
           (room (cool-ai-card--room session)))
      (should (member (format " %d" room) text))
      (should-not (member (format " %d" (1+ room)) text))
      (cool-ai-test-button (format "%d lines more" (- 60 room)))
      (should (member " 60" (cool-ai-cards-test-text session))))
    (cool-ai-test-press session "Yes")
    (cool-ai-test-idle session)))

(ert-deftest cool-ai-cards/honest ()
  "A card shows the characters that could hide something."
  (let ((shown (cool-ai-card--honest
                (propertize "rm a\u202eb\u200b\U000e0041" 'help-echo "x"))))
    (should (equal (substring-no-properties shown)
                   "rm a<U+202E>b<U+200B><U+E0041>"))
    (should (equal (get-text-property 6 'help-echo shown) "x"))
    (should (eq (get-text-property 6 'face shown) 'cool-ai-bad))
    (should-not (get-text-property 0 'face shown)))
  (should (equal (cool-ai-card--honest "Grüße, 你好 → ∑") "Grüße, 你好 → ∑"))
  (cool-ai-test-session session
      '(("." (fake-use "Write" '(:file_path "/x/a\u202etxt" :content "b\u200bc")
                       "ok" :ask t)))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    (should (equal (take 3 (cool-ai-cards-test-text session))
                   '("Create /x/a<U+202E>txt? +1" "" "1 + b<U+200B>c")))
    (cool-ai-session-stop session)
    (cool-ai-test-idle session)))

(ert-deftest cool-ai-cards/refuse ()
  "Who says no can say what to do instead."
  (cool-ai-test-session session
      '(("." (let ((answer (fake-use "Bash" '(:command "make") "ok" :ask t)))
               (fake-say (plist-get answer :message)))))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    (cool-ai-test-press session "No…")
    (should (equal (cool-ai-cards-test-text session)
                   '("Run this command?" "" " make" ""
                     "[n Just no]  [b Back]")))
    (should (equal (cool-ai-test-hint session)
                   "┃ What should Claude do instead? RET alone just says no"))
    (should (= (point) (point-max)))
    (cool-ai-test-press session "Back")
    (should (equal (cool-ai-cards-test-buttons session)
                   '("y Yes" "n No…" "e Change it")))
    (should (equal (cool-ai-cards-test-at) "y"))
    (cool-ai-test-press session "No…")
    (cool-ai-test-write session "Yes, but with ninja")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply)
                   '(:behavior "deny" :message "The user said no to this, so \
nothing was done. They say:\nYes, but with ninja")))
    (should (equal (cool-ai-cards-test-steps session)
                   '((denied . "you said no"))))
    (should (equal (cool-ai-cards-test-notes session) '("Yes, but with ninja")))
    (should (string-suffix-p "with ninja" (cool-ai-session-answer session)))
    ;; Without words Claude stops.
    (dolist (way '(button return))
      (cool-ai-test-write session "Again")
      (cool-ai-test-card session)
      (cool-ai-test-press session "No…")
      (if (eq way 'button) (cool-ai-test-press session "Just no")
        (cool-ai-test-write session ""))
      (cool-ai-test-idle session)
      (let ((reply (cool-ai-cards-test-reply)))
        (should (equal (plist-get reply :behavior) "deny"))
        (should (eq (plist-get reply :interrupt) t))
        (should (string-search "wait for what they say"
                               (plist-get reply :message))))
      (should (equal (car (last (cool-ai-cards-test-notes session)))
                     "Stopped")))))

(ert-deftest cool-ai-cards/say ()
  "What is written in the composer answers the card."
  (cool-ai-test-session session
      '(("." (fake-use "Bash" '(:command "make") "ok" :ask t)
         (fake-say "Right.")))
    (dolist (word '("y" "Yes" "ok." "Go ahead!" "sure"))
      (cool-ai-test-write session "Go")
      (cool-ai-test-card session)
      (cool-ai-test-write session word)
      (cool-ai-test-idle session)
      (should (equal (cons word (cool-ai-cards-test-reply))
                     (cons word '(:behavior "allow")))))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    ;; That is no word for yes.
    (cool-ai-test-write session "yes or no?")
    (cool-ai-test-idle session)
    (should (string-suffix-p "\nyes or no?"
                             (plist-get (cool-ai-cards-test-reply) :message)))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    ;; Nothing at all goes to the card, and there RET is a yes.
    (cool-ai-test-write session "")
    (should (cool-ai-session-cards session))
    (cool-ai-test-write session "No!")
    (cool-ai-test-idle session)
    (should (eq (plist-get (cool-ai-cards-test-reply) :interrupt) t))
    ;; A command is a command.
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    (cool-ai-test-write session "/rename Making")
    (should (cool-ai-session-cards session))
    (should (equal (cool-ai-session-title session) "Making"))
    (cool-ai-test-press session "Yes")
    (cool-ai-test-idle session)))

(ert-deftest cool-ai-cards/early ()
  "What was typed before a card came isn’t for the card."
  (cool-ai-test-session session
      '(("." (fake-use "Bash" '(:command "make") "ok" :ask t)
         (fake-say "Right.")))
    (cool-ai-test-write session "Go")
    (let ((card (cool-ai-test-card session))
          (early "This just came, look at it first"))
      (should (equal (cool-ai-test-saying
                       (setf (cool-ai-card-since card) (float-time))
                       (cool-ai-test-write session "And then test it"))
                     early))
      (should (equal (cool-ai-session-cards session) (list card)))
      (should (equal (cool-ai-dock-input session) "And then test it"))
      (cool-ai-dock-set-input session "")
      ;; The keys of the buttons are letters like any other then.
      (cool-ai-card-goto session)
      (should (equal (cool-ai-test-saying
                       (setf (cool-ai-card-since card) (float-time))
                       (cool-ai-test-keys "y"))
                     early))
      (should (equal (cool-ai-session-cards session) (list card)))
      (should (equal (cool-ai-dock-input session) "y"))
      (cool-ai-dock-set-input session "")
      (cool-ai-test-ready session)
      (cool-ai-card-goto session)
      (cool-ai-test-keys "y"))
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply) '(:behavior "allow")))))

(ert-deftest cool-ai-cards/always ()
  "A yes can be for more than this once."
  (cool-ai-test-session session
      `(("more" (fake-use "Bash" '(:command "npm test") "ok" :ask
                          '(:permission_suggestions
                            [,cool-ai-cards-test-rule
                             ( :type "addDirectories" :directories ["/other/"]
                               :destination "session")
                             ( :type "setMode" :mode "acceptEdits"
                               :destination "session")])))
        ("long" (fake-use "Bash" '(:command "x") "ok" :ask
                          '(:permission_suggestions
                            [( :type "addRules" :destination "session"
                               :rules [(:toolName "Bash" :ruleContent
                                                  ,(make-string 50 ?x))
                                       ( :toolName "Bash"
                                         :ruleContent "ls")])])))
        ("never" (fake-use "Bash" '(:command "x") "ok" :ask
                           '( :suppress_always_allow_rule t
                              :permission_suggestions
                              [,cool-ai-cards-test-rule]))))
    (cool-ai-test-write session "more")
    (cool-ai-test-card session)
    (should (equal (seq-drop (cool-ai-cards-test-text session) 4)
                   '("[y Yes]  [a Always: npm test … here]  [n No…]  \
[e Change it]  [r Rule…]"
                     "[d Yes, and work in /other/ too]"
                     "[f Yes, and edit freely, work in /other/ too]")))
    (cool-ai-test-press session "Always: npm test … here")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply)
                   `( :behavior "allow"
                      :updatedPermissions [,cool-ai-cards-test-rule])))
    (cool-ai-test-write session "more")
    (cool-ai-test-card session)
    (cool-ai-test-press session "Yes, and work in /other/ too")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-get (cool-ai-cards-test-reply)
                                :updatedPermissions 0 :directories)
                   ["/other/"]))
    (should (cool-ai-session-inside-p session "/other/x"))
    ;; Where it works already isn’t offered again.
    (cool-ai-test-write session "more")
    (cool-ai-test-card session)
    (should (equal (cool-ai-cards-test-buttons session)
                   '("y Yes" "a Always: npm test … here" "n No…" "e Change it"
                     "r Rule…" "f Yes, and edit freely")))
    (cool-ai-test-press session "Yes, and edit freely")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply)
                   '( :behavior "allow" :updatedPermissions
                      [( :type "setMode" :mode "acceptEdits"
                         :destination "session")])))
    (should (equal (cool-ai-session-permission-mode session) "acceptEdits"))
    (should (string-search "Edit freely" (cool-ai-test-look session)))
    (cool-ai-test-write session "more")
    (cool-ai-test-card session)
    (should-not (seq-some (lambda (label) (string-prefix-p "f " label))
                          (cool-ai-cards-test-buttons session)))
    (cool-ai-test-press session "Yes")
    (cool-ai-test-idle session)
    ;; What the button has no place for is above it.
    (cool-ai-test-write session "long")
    (cool-ai-test-card session)
    (should (member (concat "a is for all of this: " (make-string 50 ?x)
                            ", ls in this session")
                    (cool-ai-cards-test-text session)))
    (should (member (concat "a Always: " (make-string 43 ?x) "…")
                    (cool-ai-cards-test-buttons session)))
    (cool-ai-test-press session "Yes")
    (cool-ai-test-idle session)
    (cool-ai-test-write session "never")
    (cool-ai-test-card session)
    (should (equal (cool-ai-cards-test-buttons session)
                   '("y Yes" "n No…" "e Change it")))
    (cool-ai-test-press session "Yes")
    (cool-ai-test-idle session)))

(ert-deftest cool-ai-cards/rules ()
  "Rules and what they change are said in words."
  (pcase-dolist (`(,tool ,content ,says)
                 '(("Bash" "npm test:*" "npm test …") ("Bash" "ls" "ls")
                   ("Bash" "git log *" "git log …") ("Bash" nil "Bash")
                   ("WebFetch" "domain:gnu.org" "pages of gnu.org")
                   ("Read" "//tmp/a/**" "read /tmp/a/")
                   ("Read" "~/x" "read ~/x") ("Edit" "/src/**" "change /src/")
                   ("Skill" "deploy" "Skill deploy")
                   ("mcp__files__copy" nil "copy of files")))
    (should (equal (cool-ai-card--rule-says
                    (list :toolName tool :ruleContent (or content :null)))
                   says))
    (should (equal (cool-ai-card--rule-text
                    (list :toolName tool :ruleContent (or content :null)))
                   (if content (format "%s(%s)" tool content) tool))))
  (pcase-dolist (`(,update ,text)
                 `((,cool-ai-cards-test-rule "npm test … here")
                   (( :type "addRules" :destination "userSettings"
                      :rules [(:toolName "Read" :ruleContent "~/x")
                              (:toolName "WebSearch")])
                    "read ~/x, WebSearch everywhere")
                   (( :type "setMode" :mode "acceptEdits") "edit freely")
                   (( :type "addDirectories" :directories ["/a/" "/b/"])
                    "work in /a/, /b/ too")
                   (( :type "somethingNew") "somethingNew")))
    (should (equal (cool-ai-card--update-text update) text))))

(ert-deftest cool-ai-cards/own-rule ()
  "The user can say what is allowed from now on."
  (cool-ai-test-session session
      `(("." (fake-use "Bash" '(:command "npm test") "ok" :ask
                       '(:permission_suggestions [,cool-ai-cards-test-rule]))))
    (pcase-dolist (`(,text ,rule)
                   '((" Bash(npm *) " (:toolName "Bash" :ruleContent "npm *"))
                     ("WebSearch" (:toolName "WebSearch"))
                     ("Bash(echo (a))"
                      (:toolName "Bash" :ruleContent "echo (a)"))))
      (cool-ai-test-write session "Go")
      (cool-ai-test-card session)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_ initial)
                   (should (equal initial "Bash(npm test:*)"))
                   text))
                ((symbol-function 'cool-ai-pick)
                 (lambda (_ choices) (nth 1 (assoc "everywhere" choices)))))
        (cool-ai-test-press session "Rule…"))
      (cool-ai-test-idle session)
      (should (equal (cool-ai-cards-test-reply)
                     `( :behavior "allow" :updatedPermissions
                        [( :type "addRules" :rules [,rule] :behavior "allow"
                           :destination "userSettings")]))))
    ;; Claude may have stopped waiting in the meantime.
    (cool-ai-test-write session "Go")
    (let ((id (cool-ai-card-id (cool-ai-test-card session)))
          (count (length (cool-ai-test-replies))))
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) (cool-ai-card-cancel session id) "Bash"))
                ((symbol-function 'cool-ai-pick) (lambda (&rest _) "session")))
        (should-error (cool-ai-test-press session "Rule…") :type 'user-error))
      (cool-ai-test-pause 0.1)
      (should (= (length (cool-ai-test-replies)) count)))))

(ert-deftest cool-ai-cards/change ()
  "What Claude wants to do can be changed before it is done."
  (cool-ai-test-session session
      '(("." (fake-use "Bash" '(:command "make" :description "Make it")
                       (lambda (input) (plist-get input :command))
                       :ask t)))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    ;; The mode for shell scripts says something about each of them.
    (cool-ai-test-saying (cool-ai-test-press session "Change it"))
    (should (equal (buffer-name) "*cool-ai change*"))
    (should (derived-mode-p 'sh-mode))
    (should (equal (buffer-string) "make"))
    (should (string-search "This is done in place of what Claude wanted"
                           (string-join header-line-format)))
    (insert "time ")
    (cool-ai-test-keys "C-c C-c")
    (should-not (get-buffer "*cool-ai change*"))
    (should (eq (current-buffer) (cool-ai-session-buffer session)))
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply)
                   '( :behavior "allow" :updatedInput
                      (:command "time make" :description "Make it"))))
    (should (string-search "Run time make" (cool-ai-test-look session)))
    ;; Or it stays as it was.
    (cool-ai-test-write session "Go")
    (let ((card (cool-ai-test-card session)))
      (cool-ai-test-saying (cool-ai-test-press session "Change it"))
      (insert "time ")
      (cool-ai-test-keys "C-c C-k")
      (should-not (get-buffer "*cool-ai change*"))
      (should (equal (cool-ai-session-cards session) (list card)))
      ;; Nothing that was written gets lost when Claude waits no more.
      (cool-ai-test-saying (cool-ai-test-press session "Change it"))
      (insert "nice ")
      (cool-ai-card-cancel session (cool-ai-card-id card))
      (should-error (cool-ai-text-done) :type 'user-error)
      (should (equal (buffer-name) "*cool-ai change*"))
      (should (equal (buffer-string) "nice make"))
      (should (equal (last (cool-ai-cards-test-steps session))
                     '((running)))))))

(ert-deftest cool-ai-cards/unsaved ()
  "A card says if a file that Claude changes has changes in Emacs."
  (cool-ai-test-session session nil
    (let ((file (expand-file-name "a.txt")))
      (write-region "one\n" nil file nil 'quiet)
      (cool-ai-test-answers
       `(("." (fake-use "Edit" '( :file_path ,file :old_string "one"
                                  :new_string "two")
                        "ok" :ask t))))
      (with-current-buffer (find-file-noselect file) (insert "zero\n"))
      (cool-ai-test-write session "Go")
      (cool-ai-test-card session)
      (should (member "a.txt has changes that aren’t saved yet."
                      (cool-ai-cards-test-text session)))
      (should (member "s Save the buffer first"
                      (cool-ai-cards-test-buttons session)))
      (let ((inhibit-message t))
        (cool-ai-test-press session "Save the buffer first"))
      (should-not (buffer-modified-p (find-buffer-visiting file)))
      (should-not (member "s Save the buffer first"
                          (cool-ai-cards-test-buttons session)))
      ;; The lines have other numbers now.
      (should (member "2 − one" (cool-ai-cards-test-text session)))
      ;; It keeps an eye on that.
      (with-current-buffer (find-buffer-visiting file) (insert "more\n"))
      (cool-ai-thread-touch session)
      (should (member "s Save the buffer first"
                      (cool-ai-cards-test-buttons session)))
      (should (equal (cool-ai-test-saying
                       (cool-ai-test-press session "Yes")
                       (cool-ai-test-idle session))
                     "a.txt has unsaved changes, and Claude changed the \
file")))))

(ert-deftest cool-ai-cards/default-to-no ()
  "Where no is the usual answer it comes first, but yes is still a yes."
  (cool-ai-test-session session
      '(("." (fake-use "Bash" '(:command "rm -rf x") "ok" :ask
                       '(:default_to_no t))))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    (should (equal (cool-ai-cards-test-buttons session)
                   '("n No…" "y Yes" "e Change it")))
    (cool-ai-card-goto session)
    (should (equal (cool-ai-cards-test-at) "n"))
    (cool-ai-test-write session "yes")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply) '(:behavior "allow")))))

;;;; Coming and going

(ert-deftest cool-ai-cards/several ()
  "There is one card at a time, and Claude can take each of them back."
  (cool-ai-test-session session
      '(("." (dolist (name '("one" "two" "three" "four"))
               (let ((id (fake-call "Read" (list :file_path name))))
                 (fake-send :type "control_request" :request_id name
                            :request (list :subtype "can_use_tool"
                                           :tool_name "Read" :tool_use_id id
                                           :input (list :file_path name)))))
         (fake-hang)
         (fake-send :type "control_cancel_request" :request_id "three")
         (fake-hang)
         (fake-send :type "control_cancel_request" :request_id "two")
         (fake-hang)))
    (cool-ai-test-write session "Go")
    (cool-ai-test-until (length= (cool-ai-session-cards session) 4))
    (cl-flet ((title () (car (cool-ai-cards-test-text session)))
              (states () (mapcar #'car (cool-ai-cards-test-steps session))))
      (should (equal (title) "Read one? 3 more after this"))
      (should (equal (states) '(waiting waiting waiting waiting)))
      (should-not (cool-ai-card-since (nth 1 (cool-ai-session-cards session))))
      (cool-ai-test-press session "Yes")
      (should (equal (title) "Read two? 2 more after this"))
      ;; A new one, that nobody looked at yet.
      (should (cool-ai-test-saying (cool-ai-card-early-p session)))
      (should (equal (states) '(running waiting waiting waiting)))
      (cool-ai-test-go session)
      (cool-ai-test-until (length= (cool-ai-session-cards session) 2))
      (should (equal (title) "Read two? 1 more after this"))
      (cool-ai-test-go session)
      (cool-ai-test-until (length= (cool-ai-session-cards session) 1))
      (should (equal (title) "Read four?"))
      (should (equal (states) '(running running running waiting)))
      ;; With Claude stopped nobody waits for the rest.
      (cool-ai-session-stop session)
      (should-not (cool-ai-session-cards session))
      (cool-ai-test-idle session)
      (should-not (cl-intersection '(running waiting) (states))))))

(ert-deftest cool-ai-cards/arrive ()
  "A card gets the keys, unless something else is being written."
  (cool-ai-test-session session
      '(("." (fake-use "Bash" '(:command "make") "ok" :ask t)))
    (let ((later nil))
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (_time _repeat function &rest _)
                   (setq later function))))
        (cool-ai-test-write session "Go")
        (cool-ai-test-card session)
        (goto-char (point-max))
        (funcall later)
        (should (equal (cool-ai-cards-test-at) "y"))
        (cool-ai-test-press session "Yes")
        ;; When it is gone, the composer has them again.
        (should (= (point) (point-max)))
        (cool-ai-test-idle session)
        (cool-ai-test-write session "Go")
        (cool-ai-test-card session)
        (cool-ai-dock-set-input session "And th")
        (funcall later)
        (should (= (point) (point-max)))
        (cool-ai-dock-set-input session "")
        ;; Who reads further up isn’t taken away from there.
        (goto-char (point-min))
        (set-window-point nil (point))
        (funcall later)
        (should (= (point) (point-min)))
        (cool-ai-test-press session "Yes")
        (should (= (point) (point-min)))
        (cool-ai-test-idle session)
        ;; It came late.
        (funcall later)
        (should (= (point) (point-min)))))))

(ert-deftest cool-ai-cards/keys ()
  "The buttons have keys, and point goes from one to the other."
  (cool-ai-test-session session
      '(("." (fake-use "Bash" '(:command "make") "ok" :ask t)
         (fake-say "Right.")))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    (cl-flet ((after (keys)
                (cool-ai-test-keys keys)
                (if (= (point) (point-max)) 'composer (cool-ai-cards-test-at))))
      (cool-ai-card-goto session)
      (should (equal (after "TAB") "n"))
      (should (equal (after "<right>") "e"))
      (should (equal (after "<backtab>") "n"))
      (should (equal (after "C-p") "y"))
      (should (equal (after "C-u 2 C-n") "e"))
      (should (eq (after "TAB") 'composer))
      ;; RET alone goes to the usual one.
      (should (equal (after "RET") "y"))
      ;; Other letters are for the composer.
      (should (eq (after "h i") 'composer))
      (should (equal (cool-ai-dock-input session) "hi"))
      (cool-ai-dock-set-input session "")
      (cool-ai-card-goto session)
      (cool-ai-test-keys "TAB RET")
      (should (equal (cool-ai-cards-test-buttons session)
                     '("n Just no" "b Back")))
      (cool-ai-card-goto session)
      (cool-ai-test-keys "b")
      (cool-ai-test-keys "y")
      (should-not (cool-ai-session-cards session)))
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply) '(:behavior "allow")))))

(ert-deftest cool-ai-cards/elsewhere ()
  "Yes and no can be said from any buffer."
  (cool-ai-test-session session
      '(("ask" (fake-use "AskUserQuestion"
                         '(:questions [( :question "Which?" :header "Which"
                                         :options [(:label "A") (:label "B")])])
                         "ok" :ask t)
         (fake-say "Right."))
        ("." (fake-use "Bash" '(:command "make") "ok" :ask t)
         (fake-say "Right.")))
    (should-error (cool-ai-yes) :type 'user-error)
    (should-error (cool-ai-no "x") :type 'user-error)
    (with-temp-buffer
      (cool-ai-test-write session "Go")
      (cool-ai-test-card session)
      (cool-ai-yes)
      (cool-ai-test-idle session)
      (should (equal (cool-ai-cards-test-reply) '(:behavior "allow")))
      (cool-ai-test-write session "Go")
      (cool-ai-test-card session)
      (cool-ai-no "Test it")
      (cool-ai-test-idle session)
      (should (string-suffix-p "They say:\nTest it"
                               (plist-get (cool-ai-cards-test-reply) :message)))
      (cool-ai-test-write session "Go")
      (cool-ai-test-card session)
      (cool-ai-no " ")
      (cool-ai-test-idle session)
      (should (eq (plist-get (cool-ai-cards-test-reply) :interrupt) t))
      ;; A question has more than one yes, so it goes there.
      (cool-ai-test-write session "ask")
      (cool-ai-test-card session)
      (save-window-excursion
        (cool-ai-yes)
        (should (eq (window-buffer) (cool-ai-session-buffer session)))
        (with-current-buffer (window-buffer)
          (should (equal (cool-ai-cards-test-at) "1"))))
      ;; No isn’t the answer to it.
      (cool-ai-no)
      (cool-ai-test-idle session)
      (should (string-search "Go on with what seems best to you"
                             (plist-get (cool-ai-cards-test-reply) :message)))
      (cool-ai-test-write session "ask")
      (cool-ai-test-card session)
      (cool-ai-no "Look it up")
      (cool-ai-test-idle session)
      (should (equal (cool-ai-cards-test-reply)
                     '( :behavior "deny" :message "The user said no to this, \
so nothing was done. They say:\nLook it up"))))))

;;;; Questions

(defconst cool-ai-cards-test-questions
  '[( :question "Which color?" :header "Color" :multiSelect :false
      :options [(:label "Red" :description "Warm")
                (:label "Blue" :description "Cold" :preview "It is **blue**")])
    ( :question "What else?" :header "Extras" :multiSelect t
      :options [(:label "Tests" :description "Many") (:label "Docs")])]
  "Questions that Claude asks.")

(ert-deftest cool-ai-cards/question ()
  "A question is answered by a button, a number or in one’s own words."
  (cool-ai-test-session session
      `(("." (fake-use "AskUserQuestion"
                       '(:questions [,(aref cool-ai-cards-test-questions 0)])
                       "ok" :ask t)
         (fake-say "Right.")))
    (cl-flet ((ask () (cool-ai-test-write session "Go")
                (cool-ai-test-card session 'questions))
              (answered () (cool-ai-test-idle session)
                (cool-ai-get (cool-ai-cards-test-reply) :updatedInput)))
      (ask)
      (should (equal (cool-ai-cards-test-text session)
                     '("Which color?" "" "1 ○ Red" "    Warm" "2 ○ Blue"
                       "    Cold" ""
                       "[n Don’t answer]  or write your own answer")))
      (should (equal (cool-ai-test-hint session)
                     "┃ Or write your own answer"))
      ;; What is behind an answer shows when point is on it.
      (cool-ai-card-goto session)
      (should (equal (cool-ai-cards-test-at) "1"))
      (should-not (member "It is blue" (cool-ai-cards-test-text session)))
      (cool-ai-test-keys "TAB")
      (should (equal (cool-ai-cards-test-at) "2"))
      (should (member "It is blue" (cool-ai-cards-test-text session)))
      (cool-ai-test-keys "RET")
      (should (equal (answered)
                     `( :questions [,(aref cool-ai-cards-test-questions 0)]
                        :answers (:Which\ color? "Blue")
                        :annotations
                        (:Which\ color? (:preview "It is **blue**")))))
      (ask)
      (cool-ai-test-write session "1")
      (should (equal (plist-get (answered) :answers)
                     '(:Which\ color? "Red")))
      (ask)
      ;; A yes is an answer like others here.
      (cool-ai-test-write session "Yes")
      (should (equal (plist-get (answered) :answers)
                     '(:Which\ color? "Yes")))
      (ask)
      (cool-ai-test-press session "Don’t answer")
      (cool-ai-test-idle session)
      (let ((reply (cool-ai-cards-test-reply)))
        (should (equal (plist-get reply :behavior) "deny"))
        (should-not (plist-get reply :interrupt)))
      (should (equal (cool-ai-session-answer session) "Right.")))))

(ert-deftest cool-ai-cards/questions ()
  "Several questions come one after the other, and all answers at the end."
  (cool-ai-test-session session
      `(("." (fake-use "AskUserQuestion"
                       '(:questions ,cool-ai-cards-test-questions) "ok" :ask t)
         (fake-say "Right.")))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session)
    (should (equal (nth 2 (cool-ai-cards-test-text session))
                   "● Color   ○ Extras"))
    (cool-ai-test-press session "Red")
    (should (equal (cool-ai-cards-test-text session)
                   '("What else?" "" "✓ Color   ● Extras" ""
                     "1 ☐ Tests" "    Many" "2 ☐ Docs" ""
                     "[y Done]  [n Don’t answer]  any number of them")))
    ;; None at all is no answer.
    (should (equal (cool-ai-test-saying (cool-ai-test-press session "Done"))
                   "Choose at least one, or write an answer"))
    (cool-ai-test-press session "Docs")
    (cool-ai-test-press session "Tests")
    (cool-ai-test-press session "Docs")
    (should (member "1 ☑ Tests" (cool-ai-cards-test-text session)))
    (should (member "2 ☐ Docs" (cool-ai-cards-test-text session)))
    ;; What is written is one more of them.
    (cool-ai-test-ready session)
    (cool-ai-test-write session "Examples")
    (should (equal (cool-ai-cards-test-text session)
                   '("Are these your answers?" "" "✓ Color   ✓ Extras" ""
                     "Which color?" "→ Red" "What else?" "→ Tests, Examples" ""
                     "[y Send them]  [b Back]  [n Don’t answer]")))
    (should (equal (cool-ai-test-hint session) "┃ Choose above"))
    ;; There is nothing to answer here, so that isn’t lost.
    (cool-ai-test-ready session)
    (should (equal (cool-ai-test-saying (cool-ai-test-write session "Hm"))
                   "Press one of the buttons above"))
    (should (equal (cool-ai-dock-input session) "Hm"))
    (cool-ai-dock-set-input session "")
    (cool-ai-test-press session "Back")
    (should (member "→ Examples" (cool-ai-cards-test-text session)))
    (cool-ai-test-ready session)
    (cool-ai-test-write session "Pictures")
    (should (member "→ Tests, Pictures" (cool-ai-cards-test-text session)))
    ;; Each can be changed.
    (cool-ai-test-button "✓ Color")
    (should (equal (car (cool-ai-cards-test-text session)) "Which color?"))
    (should (member "1 ● Red" (cool-ai-cards-test-text session)))
    (cool-ai-test-ready session)
    (cool-ai-test-write session "Green")
    (should (equal (car (cool-ai-cards-test-text session))
                   "Are these your answers?"))
    (cool-ai-test-ready session)
    (cool-ai-test-write session "ok")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply)
                   `( :behavior "allow" :updatedInput
                      ( :questions ,cool-ai-cards-test-questions
                        :answers ( :Which\ color? "Green"
                                   :What\ else? "Tests, Pictures")))))))

;;;; Plans

(ert-deftest cool-ai-cards/plan ()
  "A plan is read and approved before Claude goes on."
  (cool-ai-test-session (session :mode "plan")
      '(("." (let ((answer (fake-use
                            "ExitPlanMode"
                            '( :plan "# The plan\n\n1. Look\n2. Do *it*"
                               :allowedPrompts [(:prompt "run the tests")])
                            "ok" :ask t)))
               (fake-say (or (plist-get answer :message) "Right.")))))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session 'plan)
    (should (equal (cool-ai-cards-test-text session)
                   '("The plan is ready. Shall I go on?" "" "It includes"
                     "• run the tests" ""
                     "[y Yes, edit freely]  [a Yes, ask me each time]  \
[o Yes, on its own]"
                     "[e Change the plan]  [n Not yet…]")))
    (should (equal (cool-ai-test-hint session)
                   "┃ Or say what should change in the plan"))
    ;; The plan is in the thread, all of it.
    (should (string-search "Plan ready" (cool-ai-test-look session)))
    (should (member " │  2. Do it" (cool-ai-test-lines session)))
    (cool-ai-test-write session "Test it too")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-session-answer session)
                   "The user doesn’t approve the plan yet. They say:\n\
Test it too"))
    (should (equal (cool-ai-cards-test-steps session) '((denied . "not yet"))))
    (should (equal (cool-ai-session-permission-mode session) "plan"))
    (pcase-dolist (`(,label ,mode)
                   '(("Yes, edit freely" "acceptEdits")
                     ("Yes, ask me each time" "default")
                     ("Yes, on its own" "auto")))
      (cool-ai-test-write session "Go")
      (cool-ai-test-card session 'plan)
      (cool-ai-test-press session label)
      (should (equal (cool-ai-session-permission-mode session) mode))
      (cool-ai-test-idle session)
      (should (equal (cool-ai-cards-test-reply)
                     `( :behavior "allow" :updatedPermissions
                        [( :type "setMode" :mode ,mode
                           :destination "session")]))))
    ;; It can be changed first.
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session 'plan)
    (cool-ai-test-press session "Change the plan")
    (should (equal (buffer-name) "*cool-ai plan*"))
    (goto-char (point-max))
    (insert "\n3. Test it")
    (cool-ai-test-keys "C-c C-c")
    (should (member " │  3. Test it" (cool-ai-test-lines session)))
    (cool-ai-test-press session "Yes, ask me each time")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-get (cool-ai-cards-test-reply) :updatedInput :plan)
                   "# The plan\n\n1. Look\n2. Do *it*\n3. Test it"))))

(ert-deftest cool-ai-cards/plan-file ()
  "A plan that claude wrote to a file is asked for."
  (cool-ai-test-session session
      '((get_plan (list :exists t :plan "# From a file"))
        ("." (fake-use "ExitPlanMode" nil "ok" :ask t)))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session 'plan)
    (cool-ai-test-until (string-search "From a file"
                                       (cool-ai-test-look session)))
    (cool-ai-test-press session "Yes, ask me each time")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply)
                   '( :behavior "allow" :updatedPermissions
                      [( :type "setMode" :mode "default"
                         :destination "session")])))))

;;;; Forms of servers

(ert-deftest cool-ai-cards/form ()
  "The composer fills in a form, one field after the other."
  (cool-ai-test-session session
      '(("." (fake-say
              (format "%S"
                      (fake-request
                       :subtype "elicitation" :mcp_server_name "shop"
                       :message "Where shall it go?" :requested_schema
                       '( :type "object" :required ["name" "count"]
                          :properties
                          ( :name ( :type "string" :title "Your name"
                                    :description "As on the door" :minLength 2)
                            :count (:type "integer" :minimum 1 :maximum 5)
                            :gift (:type "boolean" :default :false)
                            :size ( :type "string" :enum ["l" "s"]
                                    :enumNames ["Big one" "Small one"])
                            :tags ( :type "array"
                                    :items (:type "string"))
                            :note (:type "string"))))))))
    (cl-flet ((text () (cool-ai-cards-test-text session))
              (hint () (cool-ai-test-hint session))
              (say (text) (cool-ai-test-saying
                            (cool-ai-test-write session text))))
      (cool-ai-test-write session "Go")
      (cool-ai-test-card session 'form)
      (should (equal (text)
                     '("shop wants to know something" "" "Where shall it go?" ""
                       "▸ Your name  …" "  count  …" "  gift  no" "  size  …"
                       "  tags  …" "  note  …" "" "[y Send]  [n Decline]")))
      (should (equal (hint) "┃ Your name   As on the door"))
      (should (equal (say "") "Your name is needed"))
      (should (equal (say "J") "At least 2 characters"))
      ;; What was written can be made right.
      (should (equal (cool-ai-dock-input session) "J"))
      (say "Jo")
      (should (equal (seq-subseq (text) 4 6) '("  Your name  Jo" "▸ count  …")))
      (should (equal (hint) "┃ count   1 to 5"))
      (should (equal (say "many") "This has to be a number"))
      (should (equal (say "9") "At most 5"))
      ;; The form knows what is still missing.
      (cool-ai-dock-set-input session "")
      (should (equal (cool-ai-test-saying (cool-ai-test-press session "Send"))
                     "count is needed"))
      (say "3")
      ;; Where there are only a few choices they are in the menu.
      (should (equal (seq-subseq (text) 5 7) '("  count  3" "▸ gift  no")))
      (should (equal (mapcar #'car (plist-get (cool-ai-session-menu session)
                                              :items))
                     '("yes" "no")))
      (should (= (plist-get (cool-ai-session-menu session) :index) 1))
      (cool-ai-test-keys "<up> RET")
      (should (equal (seq-subseq (text) 6 8) '("  gift  yes" "▸ size  …")))
      (should (equal (mapcar #'car (plist-get (cool-ai-session-menu session)
                                              :items))
                     '("nothing" "Big one" "Small one")))
      (cool-ai-test-keys "s m a RET")
      (should (equal (seq-subseq (text) 7 9)
                     '("  size  Small one" "▸ tags  …")))
      (should (equal (hint) "┃ tags   With commas between them"))
      (say "new, blue")
      (should (equal (seq-subseq (text) 8 10)
                     '("  tags  new, blue" "▸ note  …")))
      ;; RET alone leaves a field as it is.
      (say "")
      (should (equal (seq-subseq (text) 9 10) '("  note  …")))
      (should (equal (hint) "┃ RET sends it"))
      (should (equal (say "wait") "RET alone sends the form"))
      (should (equal (cool-ai-dock-input session) "wait"))
      ;; Any of them can be changed again.
      (cool-ai-test-button "Your name")
      (cool-ai-dock-set-input session "")
      (say "Joe")
      (should (equal (cool-ai-cards-test-text session)
                     '("shop wants to know something" "" "Where shall it go?" ""
                       "  Your name  Joe" "▸ count  3" "  gift  yes"
                       "  size  Small one" "  tags  new, blue" "  note  …" ""
                       "[y Send]  [n Decline]")))
      (cool-ai-test-press session "Send")
      (cool-ai-test-idle session)
      (should (equal (cool-ai-cards-test-reply)
                     '( :action "accept" :content
                        ( :gift t :name "Joe" :count 3 :size "s"
                          :tags ["new" "blue"]))))
      (cool-ai-test-write session "Go")
      (cool-ai-test-card session 'form)
      (cool-ai-test-press session "Decline")
      (cool-ai-test-idle session)
      (should (equal (cool-ai-cards-test-reply) '(:action "decline"))))))

(ert-deftest cool-ai-cards/form-page ()
  "A server can send the user to a page."
  (cool-ai-test-session session
      '(("." (fake-request :subtype "elicitation" :mcp_server_name "shop"
                           :display_name "The Shop" :mode "url"
                           :url "https://example.org/a\u202eb"
                           :message "Log in there")))
    (cool-ai-test-write session "Go")
    (cool-ai-test-card session 'form)
    (should (equal (cool-ai-cards-test-text session)
                   '("The Shop wants to know something" "" "Log in there"
                     "https://example.org/a<U+202E>b" ""
                     "[o Open the page]  [y Done]  [n Decline]")))
    (should (equal (cool-ai-test-hint session) "┃ Choose above"))
    (let ((opened nil))
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (push url opened))))
        (cool-ai-test-press session "Open the page"))
      (should (equal opened '("https://example.org/a\u202eb"))))
    (should (equal (cool-ai-test-saying (cool-ai-test-write session "Hm"))
                   "Press one of the buttons above"))
    (cool-ai-test-write session "yes")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-cards-test-reply) '(:action "accept")))))

(ert-deftest cool-ai-cards/field-value ()
  "What is written in a field becomes what the server wants, or is wrong."
  (pcase-dolist
      (`(,schema ,text ,value)
       '(((:type "string") "a b" ("a b"))
         ((:type "string" :maxLength 2) "abc" "At most 2 characters")
         ((:type "number") "-1.5" (-1.5)) ((:type "number") ".5" (0.5))
         ((:type "number") "1e" "This has to be a number")
         ((:type "integer") "1.5" "This has to be a number")
         ((:type "integer" :minimum 3) "2" "At least 3")
         ((:type "boolean") "YES" (t)) ((:type "boolean") "n" (:false))
         ((:type "boolean") "maybe" "One of these: yes, no")
         ((:type "string" :enum ["red" "blue"]) "bl" ("blue"))
         ((:type "string" :oneOf [(:const "r" :title "Red") (:const "b")])
          "red" ("r"))
         ((:type "string" :oneOf [(:const "r" :title "Red") (:const "b")])
          "green" "One of these: Red, b")
         ((:type "array" :items (:type "string")) "a, b ,c" (["a" "b" "c"]))
         ((:type "array" :items (:type "string" :enum ["one" "two"]))
          "two,ONE" (["two" "one"]))
         ((:type "array" :items (:anyOf [(:const 1 :title "one")
                                         (:const 2 :title "two")]))
          "two, three" "Some of these: one, two")))
    (should (equal (list schema text (cool-ai-card--field-value schema text))
                   (list schema text value)))))

;;;; The tools of Emacs

(ert-deftest cool-ai-cards/emacs ()
  "Emacs asks before Claude runs code in it."
  (cool-ai-test-session session
      '(("look" (fake-say (fake-emacs "describe" :name "car")))
        ("private" (fake-say (fake-emacs "read_buffer" :buffer "secret.txt")))
        ("stop" (fake-emacs "eval" :code "(error \"No!\")") (fake-hang))
        ("." (fake-say (fake-emacs "eval" :code "(+ 1 2)" :description "Count"
                                   :buffer "*scratch*"))))
    (cl-flet ((heard () (cool-ai-test-idle session)
                (cool-ai-session-answer session)))
      ;; It may look.
      (cool-ai-test-write session "look")
      (should (string-search "Return the car of LIST" (heard)))
      (cool-ai-test-write session "run")
      (cool-ai-test-card session 'emacs)
      (should (equal (cool-ai-cards-test-text session)
                     '("Run this Lisp in your Emacs?" "" " (+ 1 2)" "Count"
                       "In the buffer *scratch*" ""
                       "[y Yes]  [a Always in this session]  [n No…]  \
[e Change it]")))
      (cool-ai-test-press session "Yes")
      (should (equal (heard) "3"))
      (cool-ai-test-write session "run")
      (cool-ai-test-card session 'emacs)
      (cool-ai-test-press session "Change it")
      (should (derived-mode-p 'emacs-lisp-mode))
      (erase-buffer)
      (insert "(* 6 7)")
      (cool-ai-text-done)
      (should (equal (heard) "42"))
      (cool-ai-test-write session "run")
      (cool-ai-test-card session 'emacs)
      (cool-ai-test-write session "Count with your fingers")
      (should (string-suffix-p "They say:\nCount with your fingers" (heard)))
      ;; Without words it stops.
      (cool-ai-test-write session "stop")
      (cool-ai-test-card session 'emacs)
      (cool-ai-test-write session "no")
      (cool-ai-test-idle session)
      (should (equal (car (last (cool-ai-cards-test-notes session))) "Stopped"))
      (should (cool-ai-test-got "interrupt"))
      (cool-ai-test-write session "run")
      (cool-ai-test-card session 'emacs)
      (cool-ai-test-press session "Always in this session")
      (should (equal (heard) "3"))
      (should (eq (cool-ai-session-code session) 'always))
      (should (eq (default-value 'cool-ai-emacs-code) 'ask))
      (cool-ai-test-write session "run")
      (should (equal (heard) "3"))
      ;; A plan is made without running anything.
      (cool-ai-session-set-mode session "plan")
      (cool-ai-test-write session "run")
      (cool-ai-test-card session 'emacs)
      (cool-ai-session-stop session)
      (cool-ai-test-idle session)
      (should (equal (cool-ai-get (cool-ai-cards-test-reply)
                                  :mcp_response :result :content 0 :text)
                     "The user stopped this"))
      (cool-ai-session-set-mode session "default")
      (setf (cool-ai-session-code session) 'never)
      (cool-ai-test-write session "run")
      (should (equal (heard) "The user doesn’t allow running code in Emacs"))
      ;; What is private is asked about each time.
      (with-current-buffer (get-buffer-create "secret.txt") (insert "1234"))
      (cool-ai-test-write session "private")
      (cool-ai-test-card session 'emacs)
      (should (equal (cool-ai-cards-test-text session)
                     '("Let Claude look at Emacs: Read buffer secret.txt?" ""
                       "buffer  secret.txt"
                       "This is something private, as ‘cool-ai-emacs-private’ \
says." ""
                       "[y Yes]  [n No…]")))
      (cool-ai-test-press session "Yes")
      (should (string-search "1234" (heard)))
      (setf (cool-ai-session-info session) 'never)
      (cool-ai-test-write session "look")
      (should (equal (heard) "The user doesn’t allow looking at Emacs"))
      (setf (cool-ai-session-info session) 'ask)
      (cool-ai-test-write session "look")
      (cool-ai-test-card session 'emacs)
      (should (equal (car (cool-ai-cards-test-text session))
                     "Let Claude look at Emacs: Look up car?"))
      (cool-ai-test-press session "Always in this session")
      (should (string-search "Return the car of LIST" (heard)))
      (should (eq (cool-ai-session-info session) 'always)))))

;;;; What Emacs asks

(ert-deftest cool-ai-cards/choose ()
  "Emacs asks with cards too."
  (cool-ai-test-session session '(("." (fake-say "Heard.")))
    (let ((chosen nil))
      (cl-flet ((ask ()
                  (setq chosen nil)
                  (cool-ai-card-choose
                   session "Do it?" "It can’t be undone.\n"
                   (list (list "Yes, now" (lambda () (setq chosen 'yes)))
                         (list "Later" (lambda () (setq chosen 'later)))
                         (list "No" (lambda () (setq chosen 'no)))))
                  (cool-ai-test-ready session)))
        (ask)
        (should (equal (cool-ai-cards-test-text session)
                       '("Do it?" "" "It can’t be undone." ""
                         "[y Yes, now]  [1 Later]  [n No]")))
        (should (equal (cool-ai-test-hint session) "┃ Choose above"))
        (cool-ai-test-press session "Later")
        (should (eq chosen 'later))
        (should-not (cool-ai-session-cards session))
        (ask)
        (cool-ai-test-write session "ok")
        (should (eq chosen 'yes))
        (ask)
        (cool-ai-test-write session "1")
        (should (eq chosen 'later))
        (ask)
        (cool-ai-no)
        (should (eq chosen 'no))
        (ask)
        (cool-ai-test-write session "no")
        (should-not (cool-ai-session-cards session))
        ;; Something else than an answer is a message.
        (ask)
        (cool-ai-test-write session "What does it do?")
        (cool-ai-test-idle session)
        (should-not chosen)
        (should-not (cool-ai-session-cards session))
        (should (equal (cool-ai-session-answer session) "Heard."))))))

;;;; Texts to change

(ert-deftest cool-ai-cards/text ()
  "A text goes back when it is done, and stays when that went wrong."
  (cool-ai-test-with nil
    (let ((got nil) (home (window-buffer)))
      (cool-ai-text-edit "thing" "Some text" nil "For what"
                         (lambda (text)
                           (when (equal text "bad") (error "That is bad"))
                           (setq got text))
                         "Take it")
      (should (equal (buffer-name) "*cool-ai thing*"))
      (should (eq major-mode 'text-mode))
      (should cool-ai-text-mode)
      (should-not (buffer-modified-p))
      (should (= (point) (point-min)))
      (let ((line (string-replace "\u00a0" " "
                                  (string-join header-line-format))))
        (dolist (part '("For what." "C-c C-c Take it" "C-c C-k Leave it"))
          (should (string-search part line))))
      (erase-buffer)
      (insert "bad")
      (should-error (cool-ai-text-done))
      (should (equal (buffer-name) "*cool-ai thing*"))
      (should (equal (buffer-string) "bad"))
      (erase-buffer)
      (insert "good")
      (cool-ai-text-done)
      (should (equal got "good"))
      (should-not (get-buffer "*cool-ai thing*"))
      (should (eq (window-buffer) home))
      ;; That is for these texts only.
      (with-temp-buffer
        (should-error (cool-ai-text-done) :type 'user-error)))))

(provide 'cool-ai-cards-tests)
;;; cool-ai-cards-tests.el ends here
