;;; cool-ai-core-tests.el --- Tests of the link and of Lisp  -*- lexical-binding: t; -*-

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

;; Tests of what is in core/: cool-ai-claude and cool-ai-lisp.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))

;;;; JSON

(ert-deftest cool-ai-core/get ()
  "Values are found by keys and numbers, and null and false are nil."
  (let ((object (cool-ai-json-decode
                 "{\"a\":{\"b\":[1,{\"c\":\"x\"}]},\"n\":null,\"f\":false}")))
    (should (equal (cool-ai-get object :a :b 1 :c) "x"))
    (should (equal (cool-ai-get object :a :b 0) 1))
    (should-not (cool-ai-get object :a :b 2))
    (should-not (cool-ai-get object :a :b -1))
    (should-not (cool-ai-get object :a :b :c))
    (should-not (cool-ai-get object :a :z :c))
    (should-not (cool-ai-get object :n))
    (should-not (cool-ai-get object :f))
    (should-not (cool-ai-get object :n :deeper))
    (should-not (cool-ai-get nil :a))))

(ert-deftest cool-ai-core/json ()
  "What is encoded comes back the same, and is bytes."
  (let ((object '( :text "Grüße, 世界 🎉\n\t\"\\" :list [1 2.5 "x"] :empty nil
                   :yes t :no :false :null :null)))
    (should-not (multibyte-string-p (cool-ai-json-encode object)))
    (should (equal (cool-ai-json-decode (cool-ai-json-encode object)) object)))
  (should-not (cool-ai-json-decode "no json {")))

(ert-deftest cool-ai-core/json-clean ()
  "Characters that JSON can’t hold don’t stop a message."
  (let* ((text (string ?a #xd800 ?b (unibyte-char-to-multibyte #xff) ?c))
         (back (cool-ai-json-decode
                (cool-ai-json-encode (list :a (vector text) :b "é")))))
    (should (equal (cool-ai-get back :a 0) "a\xfffd\ b\xfffd\ c"))
    (should (equal (cool-ai-get back :b) "é"))))

(ert-deftest cool-ai-core/uuid ()
  "Ids look like those of claude, and none comes twice."
  (let ((ids (cl-loop repeat 200 collect (cool-ai-uuid))))
    (dolist (id ids)
      (should (string-match-p
               (rx bos (= 8 hex) "-" (= 4 hex) "-4" (= 3 hex) "-"
                   (any "89ab") (= 3 hex) "-" (= 12 hex) eos)
               id)))
    (should (= (length (delete-dups ids)) 200))))

;;;; Files

(ert-deftest cool-ai-core/true-name ()
  "The names of files are real, whatever link leads to them."
  (cool-ai-test-with nil
    (let ((cool-ai--true-names (make-hash-table :test #'equal))
          (real (cool-ai-test-file "real/file.txt" "x")))
      (make-symbolic-link "real" (cool-ai-test-file "link"))
      (should (equal (cool-ai-true-name (cool-ai-test-file "link/file.txt"))
                     real))
      (should (equal (cool-ai-true-directory (cool-ai-test-file "link"))
                     (file-name-directory real)))
      (should (equal (cool-ai-true-name "/ssh:nowhere:/a") "/ssh:nowhere:/a"))
      (with-current-buffer (find-file-noselect
                            (cool-ai-test-file "link/file.txt"))
        (should (equal (cool-ai-buffer-file) real)))
      (with-temp-buffer (should-not (cool-ai-buffer-file))))))

(ert-deftest cool-ai-core/config-directory ()
  "Claude keeps its things where its variable says."
  (cool-ai-test-with nil
    (should (equal (cool-ai-config-directory)
                   (cool-ai-test-file "home/.claude/")))
    (let ((cool-ai-environment '("CLAUDE_CONFIG_DIR=/else/where")))
      (should (equal (cool-ai-config-directory) "/else/where/")))))

(ert-deftest cool-ai-core/program ()
  "The command is found by its name, in ‘exec-path’ and at home."
  (cool-ai-test-with nil
    (let ((file (cool-ai-test-file "home/.local/bin/clod" "#!/bin/sh\n"))
          (cool-ai-program "clod"))
      (should-not (cool-ai-program))
      (should-error (cool-ai-link-start) :type 'user-error)
      (set-file-modes file #o755)
      (should (equal (file-truename (cool-ai-program)) file))
      (let ((exec-path (list (file-name-directory file))))
        (should (equal (cool-ai-program) file)))
      (let ((cool-ai-program "/not/there")) (should-not (cool-ai-program))))))

;;;; The pipe

(ert-deftest cool-ai-core/filter ()
  "Lines come whole and in order, however the output is cut."
  (let* ((got nil)
         (link (cool-ai-link--make
                :handler (lambda (_link kind data)
                           (push (list kind (plist-get data :n)) got))))
         (bytes (encode-coding-string
                 (concat "{\"type\":\"x\",\"n\":\"ü1\"}\n\nnot json\n"
                         "{\"type\":\"x\",\"n\":\"世2\"}\n"
                         "{\"type\":\"x\",\"n\":3}")
                 'utf-8)))
    (dolist (byte (append bytes nil))
      (cool-ai-link--filter link (unibyte-string byte)))
    (should (equal (reverse got) '((message "ü1") (message "世2"))))
    (cool-ai-link--filter link "\n{\"type\":\"x\",\"n\":4}\n")
    (should (equal (reverse got) '((message "ü1") (message "世2")
                                   (message 3) (message 4))))))

(ert-deftest cool-ai-core/filter-again ()
  "A handler that waits doesn’t mix up the order, and one that fails
stops nothing."
  (let* ((got nil) link)
    (setq link (cool-ai-link--make
                :handler
                (lambda (_link _kind data)
                  (let ((n (plist-get data :n)) (debug-on-error nil))
                    (push n got)
                    (when (= n 1)
                      (cool-ai-link--filter link "{\"type\":\"x\",\"n\":3}\n"))
                    (when (= n 2) (error "No"))))))
    (let ((inhibit-message t))
      (cool-ai-link--filter
       link "{\"type\":\"x\",\"n\":1}\n{\"type\":\"x\",\"n\":2}\n"))
    (should (equal (reverse got) '(1 2 3)))))

(ert-deftest cool-ai-core/link ()
  "A link starts, sends, asks and ends."
  (cool-ai-test-with '(("hello" (fake-say "Hello **you**, wörld!"))
                       (get_plan '(:plan "Do it"))
                       (stop_task (error "No such task")))
    (let* ((got nil) (ready 'no) (exit nil)
           (link (cool-ai-link-start
                  :arguments '("--model" "sonnet")
                  :handler (lambda (_link kind data)
                             (if (eq kind 'exit) (setq exit data)
                               (push (cons kind data) got)))
                  :ready (lambda (_link error) (setq ready error)))))
      (should (cool-ai-link-live-p link))
      (cool-ai-test-until (null ready))
      (should (equal (cool-ai-get (cool-ai-link-info link) :models 1 :value)
                     "sonnet"))
      (should (equal (cool-ai-test-option "--model") "sonnet"))
      ;; A message, and what comes back.
      (let ((id (cool-ai-link-send link "hello you")))
        (cool-ai-test-until (equal (cool-ai-get (cdar got) :state) "completed"))
        (should (equal (cool-ai-get (cdar got) :command_uuid) id))
        (should (equal (cool-ai-get (cdr (nth 1 got)) :type) "result")))
      (should (equal (cool-ai-test-got 'user) '("hello you")))
      (should (equal (cool-ai-get (cool-ai-link-init link) :model)
                     "claude-opus-5-6"))
      (should (equal (cool-ai-link-session-id link)
                     (cool-ai-get (cool-ai-link-init link) :session_id)))
      (should (equal "Hello **you**, wörld!"
                     (mapconcat (lambda (entry)
                                  (or (cool-ai-get (cdr entry)
                                                   :event :delta :text)
                                      ""))
                                (reverse got) "")))
      ;; Requests.
      (let ((answers nil))
        (cool-ai-link-request link '(:subtype "get_plan")
                              (lambda (&rest answer) (push answer answers)))
        (cool-ai-link-request link '(:subtype "stop_task")
                              (lambda (&rest answer) (push answer answers)))
        (cool-ai-test-until (= (length answers) 2))
        (should (equal (reverse answers)
                       '(((:plan "Do it") nil) (nil "No such task")))))
      ;; The end.
      (cool-ai-link-close link)
      (cool-ai-test-until exit)
      (should (equal (plist-get exit :code) 0))
      (should (plist-get exit :expected))
      (should-not (cool-ai-link-live-p link))
      (should-not (buffer-live-p (cool-ai-link-errors link)))
      (let ((answer nil))
        (cool-ai-link-request link '(:subtype "get_plan")
                              (lambda (&rest all) (setq answer all)))
        (should (equal answer '(nil "Claude isn’t running")))))))

(ert-deftest cool-ai-core/link-dies ()
  "When claude ends by itself, all who wait for something are told why."
  (cool-ai-test-with '((get_plan (message "Out of paper") (kill-emacs 3)))
    (let* ((exit nil) (answer nil)
           (link (cool-ai-link-start
                  :handler (lambda (_link kind data)
                             (when (eq kind 'exit) (setq exit data))))))
      (cool-ai-link-request link '(:subtype "get_plan")
                            (lambda (&rest all) (setq answer all)))
      (cool-ai-test-until exit)
      (should (equal (plist-get exit :code) 3))
      (should (equal (plist-get exit :text) "Out of paper"))
      (should-not (plist-get exit :expected))
      (should (equal answer '(nil "Out of paper"))))))

(ert-deftest cool-ai-core/environment ()
  "Claude gets the variables of the user, but not those of another claude."
  (cool-ai-test-with '(("hello" (fake-say "Hello!")))
    (let* ((process-environment
            (append '("CLAUDECODE=1" "CLAUDE_CODE_SSE_PORT=2"
                      "CLAUDE_CODE_OTHER=3")
                    process-environment))
           (cool-ai-environment '("BASH_MINE=4"))
           (link (cool-ai-link-start :environment '("MAX_THINKING_TOKENS=0"))))
      (cool-ai-test-until (cool-ai-test-starts))
      (let ((variables (nth 3 (car (cool-ai-test--received)))))
        (dolist (name '("CLAUDE_CODE_OTHER=3" "BASH_MINE=4"
                        "MAX_THINKING_TOKENS=0"))
          (should (member name variables)))
        (dolist (name '("CLAUDECODE=1" "CLAUDE_CODE_SSE_PORT=2"))
          (should-not (member name variables))))
      (cool-ai-link-close link t))))

(ert-deftest cool-ai-core/log ()
  "What is said is kept if the user wants that."
  (cool-ai-test-with '(("hello" (fake-say "Héllo!")))
    (when (get-buffer cool-ai-log-buffer) (kill-buffer cool-ai-log-buffer))
    (cool-ai-query "hello")
    (should-not (get-buffer cool-ai-log-buffer))
    (let ((cool-ai-log t)) (cool-ai-query "hello wörld"))
    (with-current-buffer cool-ai-log-buffer
      (goto-char (point-min))
      (should (re-search-forward "^[0-9:.]+ > .*hello wörld"))
      (should (re-search-forward "^[0-9:.]+ < .*Héllo!")))
    ;; The command turns it on, and shows it.
    (let ((cool-ai-log nil))
      (cool-ai-log)
      (should cool-ai-log)
      (should (equal (buffer-name (window-buffer)) cool-ai-log-buffer)))))

;;;; Tools

(ert-deftest cool-ai-core/tools ()
  "Claude gets a list of the tools of Emacs, and can use them."
  (cool-ai-test-with
      '(("sum" (fake-say (fake-emacs "sum" :numbers [1 2 3])))
        ("late" (fake-say (fake-emacs "late")))
        ("broken" (fake-say (fake-emacs "broken")))
        ("missing" (fake-say (fake-emacs "missing"))))
    (let* ((tools
            (list (list :name "sum" :description "Add" :read-only t
                        :schema '( :type "object"
                                   :properties (:numbers (:type "array")))
                        :function
                        (lambda (arguments done _id)
                          (let ((numbers (plist-get arguments :numbers)))
                            (funcall done (format "%d" (seq-reduce #'+ numbers
                                                                   0))))
                          ;; Only the first answer counts.
                          (funcall done "again")))
                  (list :name "late" :description "Take time"
                        :function (lambda (_arguments done _id)
                                    (run-at-time 0.05 nil done "done")))
                  (list :name "broken" :description "Fail"
                        :function (lambda (&rest _) (error "It broke")))))
           (text nil)
           (link (cool-ai-link-start
                  :tools tools :instructions "Use them well."
                  :handler (lambda (_link _kind data)
                             (when (equal (cool-ai-get data :type) "assistant")
                               (setq text (cool-ai-get data :message :content 0
                                                       :text))))))
           (list nil))
      (setq list (cool-ai-test-until
                  (cl-loop for (_ kind list) in (cool-ai-test--received)
                           when (eq kind 'tools) return list)))
      (should (equal (mapcar (lambda (tool) (cool-ai-get tool :name)) list)
                     '("sum" "late" "broken")))
      (should (cool-ai-get list 0 :annotations :readOnlyHint))
      (should-not (cool-ai-get list 1 :annotations :readOnlyHint))
      (should (equal (cool-ai-get list 1 :inputSchema :type) "object"))
      (should (seq-some (lambda (reply)
                          (equal (cool-ai-get reply :mcp_response :result
                                              :instructions)
                                 "Use them well."))
                        (cool-ai-test-replies)))
      (pcase-dolist (`(,ask . ,answer)
                     '(("sum" . "6") ("late" . "done") ("broken" . "It broke")
                       ("missing" . "Emacs has no tool named missing")))
        (setq text nil)
        (cool-ai-link-send link ask)
        (cool-ai-test-until text)
        (should (equal text answer)))
      (let ((failed (cl-loop for reply in (cool-ai-test-replies)
                             for result = (cool-ai-get reply :mcp_response
                                                       :result)
                             when (cool-ai-get result :content)
                             collect (cool-ai-get result :isError))))
        (should (equal failed '(nil nil t t))))
      (cool-ai-link-close link t))))

(ert-deftest cool-ai-core/unknown-request ()
  "A request that Emacs doesn’t know gets an answer all the same."
  (cool-ai-test-with
      '(("ask" (let ((dance (fake-request :subtype "dance"))
                     (bash (fake-request :subtype "can_use_tool"
                                         :tool_name "Bash" :input nil)))
                 (fake-say (format "%s|%s" (fake-get dance :error)
                                   (fake-get bash :message))))))
    (should (equal (cool-ai-query "ask")
                   "Emacs doesn’t know this request|Answer without this"))))

;;;; Lisp

(ert-deftest cool-ai-core/query ()
  "Lisp asks and gets the answer, from the model that the level says."
  (cool-ai-test-with '(("fish" (fake-say "A cod."))
                       ("fail" (fake-fail "No fish today")))
    (let ((cool-ai-levels '(("small" "low") ("big" "high") ("best" "max"))))
      (should (equal (cool-ai-query "Name a fish") "A cod."))
      (should (equal (cool-ai-test-option "--model") "small"))
      (should (equal (cool-ai-test-option "--tools") ""))
      (should (member "--no-session-persistence" (car (cool-ai-test-starts))))
      (pcase-dolist (`(,effort ,model ,level)
                     '((0 "small" "low") (0.3 "small" "low") (0.4 "big" "high")
                       (0.7 "best" "max") (1 "best" "max")))
        (should (equal (cool-ai-eff effort "Name a fish") "A cod."))
        (should (equal (cool-ai-test-option "--model") model))
        (should (equal (cool-ai-test-option "--effort") level)))
      (should (string-match-p "No fish today"
                              (cadr (should-error (cool-ai-query "fail")))))
      (should-error (cool-ai-eff 2 "Name a fish"))
      (should-error (cool-ai-eff "1" "Name a fish"))
      (should-error (cool-ai-query 'fish)))
    (let ((cool-ai-levels nil))
      (should (equal (cool-ai-query "Name a fish") "A cod."))
      (should-not (cool-ai-test-option "--model")))))

(ert-deftest cool-ai-core/y-n ()
  "A question gets y or n."
  (cool-ai-test-with '(("yes" (fake-say "Yes."))
                       ("quoted" (fake-say "“y”"))
                       ("no" (fake-say "N")))
    (should (equal (cool-ai-y-n "yes?") "y"))
    (should (equal (cool-ai-y-n "quoted?") "y"))
    (should (equal (cool-ai-y-n "no?") "n"))))

(ert-deftest cool-ai-core/rate ()
  "How hard something is comes back as a number from 0 to 1."
  (cool-ai-test-with '(("hard" (fake-say "85"))
                       ("over" (fake-say "About 250."))
                       ("odd" (fake-say "I can’t say"))
                       ("fail" (fake-fail "No")))
    (should (= (cool-ai-get-eff "hard") 0.85))
    (should (= (cool-ai-get-eff "over") 1))
    (should (eql (cool-ai-get-eff "odd") 0))
    (should (eql (cool-ai-get-eff "fail") 0))
    (should (eql (cool-ai-get-eff "  ") 0))
    (let ((got nil))
      (cool-ai-rate "hard" (lambda (&rest all) (setq got all)))
      (should-not got)
      (cool-ai-test-until got)
      (should (equal got '(0.85 nil))))))

(ert-deftest cool-ai-core/later ()
  "Emacs doesn’t wait for what is asked for later."
  (cool-ai-test-with '(("fish" (fake-say "A *cod*."))
                       ("fail" (fake-fail "No fish today")))
    (let ((got nil) (inhibit-message t))
      (should-not (cool-ai-later "fish" (lambda (answer) (setq got answer))
                                 :system "You sell fish."))
      (should-not got)
      (cool-ai-test-until (equal got "A *cod*."))
      (should (equal (cool-ai-test-option "--system-prompt") "You sell fish."))
      (cool-ai-later "fail" (lambda (_) (setq got 'wrong)))
      (cool-ai-test-until (with-current-buffer (messages-buffer)
                            (save-excursion
                              (goto-char (point-max))
                              (search-backward "No fish today" nil t))))
      (should-not (eq got 'wrong)))))

(ert-deftest cool-ai-core/message ()
  "The echo area can show an answer too."
  (cool-ai-test-with '(("fish" (fake-say "A *cod*.\n")))
    (let ((said (cool-ai-test-saying
                  (cool-ai-message "fish")
                  (cool-ai-test-until
                   (with-current-buffer (messages-buffer)
                     (save-excursion
                       (goto-char (point-max))
                       (search-backward "A cod." nil t)))))))
      (should (equal said "Asking…\nA cod.")))))

(ert-deftest cool-ai-core/logged-out ()
  "Without a login it says which command of Emacs helps."
  (cool-ai-test-with '(("" (fake-assistant '( :type "text"
                                              :text "Please run /login")
                                           :error "authentication_failed")
                        (fake-done :is_error t :result "Please run /login")
                        (throw 'fake-interrupt 'done)))
    (should (equal (cadr (should-error (cool-ai-query "Hello")))
                   (concat "cool-ai: Claude isn’t logged in, "
                           "M-x cool-ai-login does that")))))

(ert-deftest cool-ai-core/keep ()
  "One claude can be asked more than once."
  (cool-ai-test-with '(("one" (fake-say "1")) ("two" (fake-say "2")))
    (let* ((got nil) (texts nil)
           (link (cool-ai-link-ask "one" (lambda (answer _) (push answer got))
                                   :keep t)))
      (cool-ai-test-until got)
      (should (cool-ai-link-live-p link))
      (cool-ai-link-ask "two" (lambda (answer _) (push answer got)) :link link
                        :on-text (lambda (text) (push text texts)))
      (cool-ai-test-until (cdr got))
      (should (equal got '("2" "1")))
      (should (equal texts '("2")))
      (should (= (length (cool-ai-test-starts)) 1))
      (cool-ai-link-close link t))))

(provide 'cool-ai-core-tests)
;;; cool-ai-core-tests.el ends here
