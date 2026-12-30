;;; cool-ai-session-tests.el --- Tests of what sessions do  -*- lexical-binding: t; -*-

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

;; What a session does: how it starts, what it sends, what it makes of what
;; claude says, the messages in line, other models and modes, how it goes back,
;; and how it goes on with an old conversation.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))

(defun cool-ai-session-test-start (&rest arguments)
  "Start a session with ARGUMENTS, wait until it is there, and return it."
  (let ((session (apply #'cool-ai-session-start arguments)))
    (cool-ai-test-until (eq (cool-ai-session-state session) 'idle))
    session))

(defun cool-ai-session-test-anew (session)
  "Kill SESSION, and return a new one that goes on with its conversation."
  (let ((id (cool-ai-session-id session))
        (directory (cool-ai-session-directory session)))
    (kill-buffer (cool-ai-session-buffer session))
    (cool-ai-session-test-start :resume id :directory directory)))

(defun cool-ai-session-test-kinds (session)
  "Return what kinds of blocks there are in the thread of SESSION."
  (mapcar #'cool-ai-block-kind (cool-ai-thread-blocks session)))

(defun cool-ai-session-test-blocks (session kind)
  "Return the blocks of KIND in the thread of SESSION."
  (seq-filter (lambda (block) (eq (cool-ai-block-kind block) kind))
              (cool-ai-thread-blocks session)))

(defun cool-ai-session-test-texts (session kind)
  "Return the texts of the blocks of KIND in the thread of SESSION."
  (mapcar (lambda (block)
            (substring-no-properties (cool-ai-block-get block :text)))
          (cool-ai-session-test-blocks session kind)))

(defun cool-ai-session-test-states (session)
  "Return the states of the steps in SESSION, in order."
  (mapcan (lambda (block)
            (mapcar #'cool-ai-step-state (cool-ai-block-steps block)))
          (cool-ai-session-test-blocks session 'steps)))

(defmacro cool-ai-session-test-hearing (session &rest body)
  "Run BODY with functions by which SESSION hears what claude says.
‘hear’ gets a message as keys and values, ‘event’ one of the model, and
‘end’ returns the last block."
  (declare (indent 1) (debug t))
  `(cl-flet* ((hear (&rest message)
                (cool-ai-session--message ,session message))
              (event (&rest event) (hear :type "stream_event" :event event))
              (end () (cool-ai-session-blocks ,session)))
     (ignore #'event #'end)
     ,@body))

;;;; Starting

(ert-deftest cool-ai-session/start ()
  "A session has a buffer of its own, and a claude that knows of Emacs."
  (cool-ai-test-session session nil
    (should (equal (buffer-name) "*cool-ai<1>*"))
    (should (derived-mode-p 'cool-ai-session-mode))
    (should (eq cool-ai-this-session session))
    (should (equal default-directory (cool-ai-test-file "project/")))
    (should (equal (cool-ai-session-directory session) default-directory))
    (should (equal (cool-ai-live-sessions) (list session)))
    (should (equal (cool-ai-session-test-kinds session) '(head)))
    (let* ((start (car (cool-ai-test--received)))
           (arguments (nth 2 start)))
      (should (member "--permission-prompt-tool=stdio" arguments))
      (should (string-search "mcp__emacs__eval"
                             (cool-ai-test-option "--allowedTools")))
      (should (string-search "Emacs"
                             (cool-ai-test-option "--append-system-prompt")))
      ;; What nobody asked for is up to claude.
      (should-not (seq-intersection
                   arguments
                   '("--model" "--effort" "--permission-mode" "--tools"
                     "--system-prompt" "--add-dir" "--resume" "--fork-session"
                     "--allow-dangerously-skip-permissions")))
      (should (member "CLAUDE_CODE_ENABLE_SDK_FILE_CHECKPOINTING=true"
                      (nth 3 start))))
    (let ((request (car (cool-ai-test-got "initialize"))))
      (should (equal (plist-get request :sdkMcpServers) ["emacs"]))
      (should (eq (plist-get request :promptSuggestions) :false)))
    ;; Claude says which model that is, and how much of the plan is used.
    (cool-ai-test-until (equal (cool-ai-session-effort-name session) "high"))
    (should (equal (cool-ai-session-model-name session) "Opus 5.6"))
    (cool-ai-test-until (assoc "five_hour" (cool-ai-session-limits session)))
    (should (= (plist-get (cdr (assoc "five_hour"
                                      (cool-ai-session-limits session)))
                          :used)
               0.42))
    (let ((other (cool-ai-session-test-start)))
      (should (equal (buffer-name (cool-ai-session-buffer other))
                     "*cool-ai<2>*"))
      (should (equal (cool-ai-live-sessions) (list other session)))
      (kill-buffer (cool-ai-session-buffer other))
      (should (equal (cool-ai-live-sessions) (list session))))))

(ert-deftest cool-ai-session/start-options ()
  "Sessions start with what the options say."
  (cool-ai-test-with nil
    (let ((cool-ai-default-model "sonnet") (cool-ai-default-effort "low")
          (cool-ai-default-mode "plan")
          (cool-ai-system-prompt "You are a fish.")
          (cool-ai-instructions "Be kind.") (cool-ai-suggestions t)
          (cool-ai-default-directories (list (cool-ai-test-file "home")))
          (cool-ai-arguments '("--betas" "new"))
          (cool-ai-environment '("CLAUDE_OWN=1")))
      (cool-ai-session-test-start)
      (should (equal (cool-ai-test-option "--model") "sonnet"))
      (should (equal (cool-ai-test-option "--effort") "low"))
      (should (equal (cool-ai-test-option "--permission-mode") "plan"))
      (should (equal (cool-ai-test-option "--system-prompt") "You are a fish."))
      (should (string-suffix-p
               "\n\nBe kind." (cool-ai-test-option "--append-system-prompt")))
      (should (equal (cool-ai-test-option "--add-dir")
                     (cool-ai-test-file "home/")))
      (should (equal (cool-ai-test-option "--betas") "new"))
      (should (member "CLAUDE_OWN=1" (nth 3 (car (cool-ai-test--received)))))
      (should (eq t (plist-get (car (cool-ai-test-got "initialize"))
                               :promptSuggestions))))))

(ert-deftest cool-ai-session/start-arguments ()
  "Who starts a session can say how, whatever the options are."
  (cool-ai-test-with nil
    (let* ((cool-ai-default-model "sonnet") (cool-ai-default-auto t)
           (count 0)
           (cool-ai-session-hook (lambda () (cl-incf count)))
           (session (cool-ai-session-test-start
                     :model "haiku" :effort "max" :mode "bypassPermissions"
                     :system "Hm." :tools '("Read" "Grep") :title "Look"
                     :info 'never :code 'never :parts '(buffer))))
      (should (= count 1))
      (should (equal (cool-ai-test-option "--model") "haiku"))
      (should (equal (cool-ai-test-option "--effort") "max"))
      (should (equal (cool-ai-test-option "--permission-mode")
                     "bypassPermissions"))
      (should (member "--allow-dangerously-skip-permissions"
                      (car (cool-ai-test-starts))))
      (should (equal (cool-ai-test-option "--system-prompt") "Hm."))
      (should (equal (cool-ai-test-option "--tools") "Read,Grep"))
      (should (string-prefix-p "Read,Grep,mcp__emacs__"
                               (cool-ai-test-option "--allowedTools")))
      (should-not (cool-ai-session-auto session))
      (should (equal (cool-ai-session-label session) "Look"))
      (should (eq (cool-ai-session-info session) 'never))
      (should (eq (cool-ai-session-code session) 'never))
      (should (equal (cool-ai-session-parts session) '(buffer))))))

(ert-deftest cool-ai-session/start-directory ()
  "A session works in the root of the project, if that is wanted."
  (cool-ai-test-with '(("" (fake-say default-directory)))
    (let* ((root default-directory) (deep (expand-file-name "a/b/" root)))
      (make-directory (expand-file-name ".git" root))
      (make-directory deep t)
      (should (equal (cool-ai-session--directory deep) root))
      (let ((default-directory deep))
        (should (equal (cool-ai-session--directory nil) root)))
      (let ((cool-ai-project-root nil))
        (should (equal (cool-ai-session--directory deep) deep)))
      (let ((session (cool-ai-session-test-start :directory deep :exact t)))
        (should (equal (cool-ai-session-directory session) deep))
        (cool-ai-test-say session "Where?")
        (should (equal (cool-ai-session-answer session) deep)))
      (dolist (exact '(nil t))
        (should-error (cool-ai-session-start :directory "/ssh:there:/tmp/"
                                             :exact exact)
                      :type 'user-error))
      (should-error (cool-ai-session-start
                     :directory (expand-file-name "nowhere" root))
                    :type 'user-error)
      ;; What didn't start leaves nothing.
      (should (length= (cool-ai-live-sessions) 1)))))

(ert-deftest cool-ai-session/start-waits ()
  "What is said while claude starts isn’t lost, and stays in order."
  (cool-ai-test-with '(("" (fake-say (concat "About " fake-said))))
    (let ((session (cool-ai-session-start)))
      (should (eq (cool-ai-session-state session) 'starting))
      (cool-ai-session-send session "one" :context nil)
      (cool-ai-session-send session "two" :context nil)
      (cool-ai-test-idle session)
      (should (equal (cool-ai-test-got 'user) '("one" "two")))
      ;; Claude finds both of them when it is there, so they are one for it.
      (should (equal (cool-ai-session-test-texts session 'user)
                     '("one\n\ntwo")))
      (should (equal (cool-ai-session-test-texts session 'answer)
                     '("About one\ntwo"))))))

(ert-deftest cool-ai-session/no-program ()
  "Without a claude the session says how to get it."
  (cool-ai-test-with nil
    (let* ((cool-ai-program "claude-that-is-nowhere") (done nil)
           (session (cool-ai-session-start)))
      (should (eq (cool-ai-session-state session) 'ended))
      (with-current-buffer (cool-ai-session-buffer session)
        (should (string-search "How to install it, or set cool-ai-program to"
                               (cool-ai-test-look session)))
        (cl-letf (((symbol-function 'browse-url)
                   (lambda (url &rest _) (push url done)))
                  ((symbol-function 'customize-option)
                   (lambda (option) (push option done))))
          (cool-ai-test-button "How to install it")
          (cool-ai-test-button "cool-ai-program"))
        (should (equal done '(cool-ai-program
                              "https://code.claude.com/docs/en/setup")))))))

;;;; Sending

(ert-deftest cool-ai-session/send ()
  "What goes along with a message is what changed since the last one."
  (cool-ai-test-session session '(("" (fake-say "Yes")))
    (cool-ai-test-file "project/a.el" "(one)\n(two)\n(three)\n")
    (let ((window (split-window)))
      (with-selected-window window (find-file "a.el"))
      (cool-ai-test-say session "First")
      (cool-ai-test-say session "Second")
      (with-selected-window window (forward-line 2))
      (cool-ai-test-say session "Third")
      (with-selected-window window (goto-char (point-min)))
      (cool-ai-session-send session "Fourth" :context nil)
      (cool-ai-test-idle session)
      (setf (cool-ai-session-parts session) '(none))
      (cool-ai-test-say session "Fifth"))
    (let ((got (cool-ai-test-got 'user)))
      (should (string-match-p "\\`First\n\n<emacs-context>\nBuffer: a\\.el "
                              (nth 0 got)))
      (should (string-suffix-p "\n</emacs-context>" (nth 0 got)))
      (should (equal (nth 1 got) "Second"))
      (should (string-search "Point: line 3 of 4" (nth 2 got)))
      (should (equal (nthcdr 3 got) '("Fourth" "Fifth"))))
    (should (equal (cool-ai-session-test-texts session 'user)
                   '("First" "Second" "Third" "Fourth" "Fifth")))
    ;; What went along shows at the message.
    (should (string-search "▸ a.el:1" (cool-ai-test-look session)))))

(ert-deftest cool-ai-session/send-images ()
  "Pictures go along with the text, or alone."
  (let ((image '(:type "image" :source ( :type "base64" :media_type "image/png"
                                         :data "iVBORw0KGgo="))))
    (cool-ai-test-session session '(("" (fake-say "A cat")))
      (dolist (text '("What is this?" ""))
        (cool-ai-session-send session text :context nil
                              :images '(("image/png" . "iVBORw0KGgo=")))
        (cool-ai-test-idle session))
      (should (equal (cool-ai-test-got 'user)
                     (list (vector image '(:type "text" :text "What is this?"))
                           (vector image)))))))

(ert-deftest cool-ai-session/title ()
  "A short message is a title itself, for a long one Claude finds one."
  (cool-ai-test-session session '(("" (fake-say "Yes")))
    (should (equal (cool-ai-session-label session) "project"))
    (cool-ai-test-say session "Hello\nHow are you?")
    (should (equal (cool-ai-session-label session) "Hello"))
    (cool-ai-session-clear session)
    (cool-ai-test-until (null (cool-ai-session-title session)))
    (should-not (cool-ai-test-got "generate_session_title"))
    (let ((text (concat "This is " (string-join (make-list 20 "very") " "))))
      (cool-ai-test-say session text)
      (cool-ai-test-until (equal (cool-ai-session-title session)
                                 "A Title From Claude"))
      (cool-ai-test-say session text)
      (should (equal (cool-ai-test-got "generate_session_title")
                     `(( :subtype "generate_session_title"
                         :description ,text :persist t)))))
    ;; The user knows better.
    (cool-ai-session-rename session "Mine")
    (should (equal (cool-ai-session-label session) "Mine"))
    (cool-ai-test-until (cool-ai-test-got "rename_session"))
    (should (equal (plist-get (car (cool-ai-test-got "rename_session")) :title)
                   "Mine"))))

;;;; What claude says

(ert-deftest cool-ai-session/stream ()
  "An answer shows while it is written."
  (cool-ai-test-session session nil
    (cool-ai-session-test-hearing session
      (cl-flet ((text () (cool-ai-block-get (end) :text)))
        (event :type "message_start" :message '(:id "m1" :usage nil))
        (should (cool-ai-session-busy-p session))
        (should (equal (cool-ai-session-activity session) "Thinking"))
        (event :type "content_block_start" :index 0
               :content_block '(:type "thinking" :thinking ""))
        (event :type "content_block_delta" :index 0
               :delta '(:type "thinking_delta" :thinking "Let me "))
        (event :type "content_block_delta" :index 0
               :delta '(:type "thinking_delta" :thinking "see"))
        (should (eq (cool-ai-block-kind (end)) 'thinking))
        (should (equal (text) "Let me see"))
        (should-not (cool-ai-block-get (end) :ended))
        (event :type "content_block_stop" :index 0)
        (should (cool-ai-block-get (end) :ended))
        (event :type "content_block_start" :index 1
               :content_block '(:type "text" :text ""))
        (event :type "content_block_delta" :index 1
               :delta '(:type "text_delta" :text "It is *go"))
        (should (equal (cool-ai-session-activity session) "Writing"))
        (should (string-search "It is *go" (cool-ai-test-look session)))
        ;; When it is whole, that takes its place.
        (hear :type "assistant" :uuid "u1"
              :message '( :id "m1"
                          :content [(:type "text" :text "It is *good*.")]))
        (should (equal (text) "It is *good*."))
        (should (equal (cool-ai-block-get (end) :uuid) "u1"))
        ;; What wasn’t streamed is just there.
        (hear :type "assistant" :uuid "u2"
              :message '(:id "m2" :content [(:type "text" :text "More")
                                            (:type "text" :text " ")]))
        (should (equal (cool-ai-session-test-kinds session)
                       '(head thinking answer answer)))
        (should (equal (cool-ai-session-answer session)
                       "It is *good*.\n\nMore"))
        (event :type "message_delta" :usage '(:output_tokens 20))
        (hear :type "result" :total_cost_usd 0.5)
        (should (eq (cool-ai-session-state session) 'idle))
        (should (= (cool-ai-session-cost session) 0.5))
        (should (eq (cool-ai-block-kind (end)) 'turn))
        (should (= (cool-ai-block-get (end) :tokens) 20))))))

(ert-deftest cool-ai-session/step ()
  "A step shows as soon as it is clear what it is about."
  (cool-ai-test-session session nil
    (cool-ai-session-test-hearing session
      (cl-flet* ((step (id) (car (gethash id (cool-ai-session-steps session))))
                 (state (id) (cool-ai-step-state (step id)))
                 (use (id)
                   (hear :type "assistant" :uuid id
                         :message
                         `( :id "m1"
                            :content [( :type "tool_use" :id ,id :name "Bash"
                                        :input (:command "make test"))])))
                 (give (id content &optional failed)
                   (hear :type "user"
                         :message
                         `( :content [( :type "tool_result" :tool_use_id ,id
                                        :content ,content
                                        :is_error ,failed)]))))
        (event :type "message_start" :message '(:id "m1"))
        (event :type "content_block_start" :index 0
               :content_block '( :type "tool_use" :id "t1" :name "Bash"
                                 :input nil))
        (should (eq (state "t1") 'writing))
        (event :type "content_block_delta" :index 0
               :delta '( :type "input_json_delta"
                         :partial_json "{\"command\": \"make te"))
        (should (string-search "make te" (cool-ai-test-look session)))
        (use "t1")
        (should (eq (state "t1") 'running))
        (should (string-search "make test" (cool-ai-session-activity session)))
        (give "t1" "All is well")
        (should (eq (state "t1") 'done))
        (should (equal (cool-ai-step-output (step "t1")) "All is well"))
        (should (equal (cool-ai-session-activity session) "Thinking"))
        (use "t2")
        (give "t2" "No such target" t)
        (should (eq (state "t2") 'failed))
        ;; What Claude is told when the user stops it isn’t for them.
        (use "t3")
        (give "t3" "The user doesn't want to proceed with this tool use. Hm." t)
        (should (eq (state "t3") 'stopped))
        (should (equal (cool-ai-step-output (step "t3")) ""))
        ;; There may be pictures.
        (use "t4")
        (give "t4" [(:type "text" :text "One")
                    (:type "image" :source (:media_type "image/png" :data "x"))
                    (:type "text" :text "Two")])
        (should (equal (cool-ai-step-output (step "t4")) "One\nTwo"))
        (should (equal (cool-ai-step-images (step "t4"))
                       '(("image/png" . "x"))))
        (use "t5")
        (hear :type "system" :subtype "permission_denied" :tool_use_id "t5"
              :decision_reason "A rule says no")
        (give "t5" "Not allowed" t)
        (should (eq (state "t5") 'denied))
        (should (equal (cool-ai-step-note (step "t5")) "A rule says no"))
        ;; At the end nothing runs any more.
        (use "t6")
        (hear :type "result")
        (should (eq (state "t6") 'stopped))
        (should (= (cool-ai-block-get (end) :steps) 6))))))

(ert-deftest cool-ai-session/files ()
  "What Claude does to files shows in their buffers, and after the turn."
  (cool-ai-test-session session
      '(("edit"
         (let ((file (expand-file-name "a.txt")))
           (fake-use "Edit"
                     (list :file_path file :old_string "two"
                           :new_string "zwei\ndrei")
                     (lambda (_)
                       (write-region "one\nzwei\ndrei\n" nil file nil 'quiet)
                       "Edited")
                     :data (list :filePath file :originalFile "one\ntwo\n"
                                 :structuredPatch
                                 [( :oldStart 1 :oldLines 2 :newStart 1
                                    :newLines 3
                                    :lines [" one" "-two" "+zwei" "+drei"])])))
         (fake-say "Edited"))
        ("write"
         (let ((file (expand-file-name "b.txt")))
           (fake-use "Write" (list :file_path file :content "new\n")
                     (lambda (_) (write-region "new\n" nil file nil 'quiet)
                       "Written")
                     :data (list :type "create" :filePath file :content "new\n"
                                 :structuredPatch []))
           (fake-use "Write" (list :file_path file :content "new\nmore\n")
                     (lambda (_)
                       (write-region "new\nmore\n" nil file nil 'quiet)
                       "Written")
                     :data (list :type "update" :filePath file
                                 :originalFile "new\n"
                                 :structuredPatch
                                 [( :oldStart 1 :oldLines 1 :newStart 1
                                    :newLines 2 :lines [" new" "+more"])]))))
        ("shell"
         (fake-use "Bash" '(:command "sed -i s/one/uno/ *.txt")
                   (lambda (_)
                     ;; A shell doesn’t care for locks.
                     (let ((create-lockfiles nil))
                       (dolist (file '("c.txt" "../home/d.txt" "a.txt"))
                         (write-region "uno\n" nil file nil 'quiet)))
                     ""))))
    (let* ((file (cool-ai-test-file "project/a.txt" "one\ntwo\n"))
           (new (cool-ai-test-file "project/b.txt"))
           (buffer (progn (set-file-times file (time-subtract nil 10))
                          (find-file-noselect file)))
           (text (lambda () (with-current-buffer buffer (buffer-string)))))
      (cool-ai-test-say session "edit")
      (should (equal (funcall text) "one\nzwei\ndrei\n"))
      (let ((entry (car (cool-ai-session-files session))))
        (should (equal (car entry) file))
        (should (equal (plist-get (cdr entry) :original) "one\ntwo\n"))
        (should-not (plist-get (cdr entry) :created))
        (should (length= (plist-get (cdr entry) :steps) 1)))
      (let ((turn (car (cool-ai-session-test-blocks session 'turn))))
        (should (equal (cool-ai-block-get turn :files) (list file)))
        (should (= (cool-ai-block-get turn :added) 2))
        (should (= (cool-ai-block-get turn :removed) 1)))
      (should (string-search "\n1 step · a.txt +2 −1 · "
                             (cool-ai-test-look session)))
      ;; A new file, and then more of it.
      (cool-ai-test-say session "write")
      (let ((entry (assoc new (cool-ai-session-files session))))
        (should (plist-get (cdr entry) :created))
        (should (= (plist-get (cdr entry) :added) 2))
        (should (length= (plist-get (cdr entry) :steps) 2)))
      ;; What a command changes shows at the end of the turn, unless there is
      ;; something in the buffer that isn’t saved, or it is somewhere else.
      (set-file-times file (time-subtract nil 10))
      (with-current-buffer buffer (revert-buffer t t))
      (let ((others (mapcar (lambda (name)
                              (let ((file (cool-ai-test-file name "one\n")))
                                (set-file-times file (time-subtract nil 10))
                                (find-file-noselect file)))
                            '("project/c.txt" "home/d.txt"))))
        (with-current-buffer (car others) (insert "mine "))
        (cool-ai-test-say session "shell")
        (cool-ai-test-until (equal (funcall text) "uno\n"))
        (cool-ai-test-pause 0.3)
        (should (equal (mapcar (lambda (buffer)
                                 (with-current-buffer buffer (buffer-string)))
                               others)
                       '("mine one\n" "one\n")))
        (with-current-buffer (car others) (set-buffer-modified-p nil)))
      (should (length= (cool-ai-session-files session) 2)))))

(ert-deftest cool-ai-session/todos ()
  "The checklist follows what Claude does to it."
  (cool-ai-test-session session nil
    (cool-ai-session-test-hearing session
      (let ((count 0))
        (cl-flet ((use (name input result)
                    (let ((id (format "t%d" (cl-incf count))))
                      (hear :type "assistant" :uuid id
                            :message `( :id ,id
                                        :content [( :type "tool_use" :id ,id
                                                    :name ,name
                                                    :input ,input)]))
                      (hear :type "user" :tool_use_result result
                            :message `( :content [( :type "tool_result"
                                                    :tool_use_id ,id
                                                    :content "ok")]))))
                  (all ()
                    (mapcar (lambda (item)
                              (list (plist-get item :content)
                                    (plist-get item :status)))
                            (cool-ai-session-todos session))))
          (use "TodoWrite"
               '(:todos [(:content "Look" :status "completed")
                         (:content "Fix" :status "in_progress"
                                   :activeForm "Fixing")])
               nil)
          (should (equal (all) '(("Look" "completed") ("Fix" "in_progress"))))
          (should (string-search "Fixing" (cool-ai-test-look session)))
          (use "TodoWrite" '(:todos []) nil)
          (should-not (all))
          ;; There are tools for one at a time too.
          (use "TaskCreate" '(:subject "One" :activeForm "Doing one")
               '(:task (:id "1" :subject "One")))
          (use "TaskCreate" '(:subject "Two") '(:task (:id "2" :subject "Two")))
          (should (equal (all) '(("One" "pending") ("Two" "pending"))))
          (use "TaskUpdate" '(:taskId "1" :status "completed") nil)
          (use "TaskUpdate" '(:taskId "2" :subject "Second") nil)
          (should (equal (all) '(("One" "completed") ("Second" "pending"))))
          (use "TaskUpdate" '(:taskId "1" :status "deleted") nil)
          (should (equal (all) '(("Second" "pending"))))
          (use "TaskList" nil
               '(:tasks [(:id "7" :subject "Seven" :status "in_progress")]))
          (should (equal (all) '(("Seven" "in_progress")))))))))

;;;; When something goes wrong

(ert-deftest cool-ai-session/errors ()
  "What went wrong is told, with what can be done about it."
  (cool-ai-test-session session
      '(("fail" (fake-fail "First" "Second"))
        ("login" (fake-assistant '(:type "text" :text "Please log in")
                                 :error "authentication_failed"))
        ("money" (fake-assistant '(:type "text" :text "No credit")
                                 :error "billing_error")))
    (cool-ai-test-say session "fail")
    (cool-ai-test-say session "login")
    (cool-ai-test-say session "money")
    (should (equal (cool-ai-session-test-texts session 'note)
                   '("First\nSecond" "Claude isn’t logged in. [Log\u00a0in]"
                     "There is something with your plan or credit")))
    (should (equal (mapcar (lambda (block) (cool-ai-block-get block :failed))
                           (cool-ai-session-test-blocks session 'answer))
                   '(t t)))
    (let ((done nil))
      (cl-letf (((symbol-function 'make-term)
                 (lambda (&rest all)
                   (setq done all)
                   (get-buffer-create "*cool-ai-login*"))))
        (cool-ai-test-button "Log in")
        (should (equal done (list "cool-ai-login" cool-ai-program nil
                                  "auth" "login")))))))

(ert-deftest cool-ai-session/stop ()
  "Claude stops when the user says so, and goes on with the next message."
  (cool-ai-test-session session
      '(("hang" (fake-say "Well") (fake-call "Bash" '(:command "sleep 100"))
         (fake-hang))
        ("ask" (fake-use "Bash" '(:command "rm x") "ok" :ask t))
        ("" (fake-say "Yes")))
    (should (equal (cool-ai-test-saying (cool-ai-session-stop session))
                   "Claude isn’t doing anything"))
    (should-not (cool-ai-test-got "interrupt"))
    (cool-ai-test-write session "hang")
    (cool-ai-test-until (equal (cool-ai-session-test-states session)
                               '(running)))
    (cool-ai-session-stop session)
    (cool-ai-test-idle session)
    (should (equal (cool-ai-session-test-states session) '(stopped)))
    (should (equal (cool-ai-session-test-texts session 'note) '("Stopped")))
    ;; A card goes away with it.
    (cool-ai-test-write session "ask")
    (cool-ai-test-card session 'permit)
    (cool-ai-session-stop session)
    (should-not (cool-ai-session-cards session))
    (cool-ai-test-idle session)
    (cool-ai-test-say session "Still there?")
    (should (equal (cool-ai-session-answer session) "Yes"))
    (should (length= (cool-ai-test-starts) 1))))

(ert-deftest cool-ai-session/stop-early ()
  "What is stopped before claude has begun with it is stopped then."
  (cool-ai-test-session session
      ;; It hears of that first.
      '((interrupt (setq told t) (fake-default "interrupt"))
        (begin (while (and (equal (fake-text (car fake-line)) "early")
                           (not (bound-and-true-p told)))
                 (fake-hear)))
        ("early" (fake-say "Well") (fake-hang))
        ("" (fake-say "Yes")))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-test-write session "early")
    (cool-ai-session-stop session)
    (cool-ai-test-idle session)
    (should (length= (cool-ai-test-got "interrupt") 2))
    (should (equal (cool-ai-session-test-texts session 'note) '("Stopped")))
    ;; That was for this one only.
    (cool-ai-test-say session "And now?")
    (should (equal (cool-ai-session-answer session) "Yes"))
    (should (length= (cool-ai-test-got "interrupt") 2))
    (should (length= (cool-ai-session-test-blocks session 'note) 1))))

(ert-deftest cool-ai-session/stop-late ()
  "Only what was stopped is said to be."
  (cool-ai-test-session session nil
    (cool-ai-session-test-hearing session
      (cl-flet ((stops (&rest result)
                  (cool-ai-session--begin session)
                  (cool-ai-session-stop session)
                  (apply #'hear :type "result" result))
                (notes () (cool-ai-session-test-texts session 'note)))
        ;; Claude was done before it heard of that.
        (stops :subtype "success" :is_error :false)
        (should-not (notes))
        (stops :subtype "error_during_execution" :is_error t
               :errors ["[ede_diagnostic] stop_reason=null"])
        (should (equal (notes) '("Stopped")))
        ;; It doesn’t count for the next one.
        (cool-ai-session--begin session)
        (hear :type "result" :subtype "error_during_execution" :is_error t
              :errors ["Broken"])
        (should (equal (notes) '("Stopped" "Broken")))))))

(ert-deftest cool-ai-session/exit ()
  "When claude dies the session says so, and another goes on."
  (cool-ai-test-session session
      '(("die" (fake-call "Bash" '(:command "sleep 9")) (message "Oh no")
         (kill-emacs 3))
        ("" (fake-say "I am back")))
    (cool-ai-test-write session "die")
    (cool-ai-test-until (eq (cool-ai-session-state session) 'ended))
    (should (equal (cool-ai-session-test-texts session 'note)
                   '("Oh no (exit code 3)")))
    (should (equal (cool-ai-session-test-states session) '(stopped)))
    (cool-ai-test-say session "And now?")
    (should (equal (cool-ai-session-answer session) "I am back"))
    (should (equal (cool-ai-test-option "--resume")
                   (cool-ai-session-id session)))))

(ert-deftest cool-ai-session/restart ()
  "Claude starts again when it can, and knows what was said."
  (cool-ai-test-session session
      '(("wait" (fake-use "Bash" '(:command "x") "ok" :ask t))
        ("" (fake-say "Yes")))
    (cl-flet ((beside (&rest tasks)
                (cool-ai-session--message
                 session (list :type "system"
                               :subtype "background_tasks_changed"
                               :tasks (vconcat tasks)))))
      ;; Nothing was said, so there is nothing to go on with.
      (cool-ai-session-restart session)
      (cool-ai-test-idle session)
      (should (length= (cool-ai-test-starts) 2))
      (should-not (cool-ai-test-option "--resume"))
      (cool-ai-test-say session "Hello")
      (cool-ai-session-restart session)
      (cool-ai-test-idle session)
      (should (length= (cool-ai-test-starts) 3))
      (should (equal (cool-ai-test-option "--resume")
                     (cool-ai-session-id session)))
      ;; It waits until Claude is done,
      (cool-ai-test-write session "wait")
      (cool-ai-test-card session)
      (should (equal (cool-ai-test-saying (cool-ai-session-restart session))
                     "That counts once Claude is done"))
      (should (cool-ai-session-busy-p session))
      (cool-ai-test-press session "Yes")
      (cool-ai-test-until (length= (cool-ai-test-starts) 4))
      (cool-ai-test-idle session)
      ;; and until what runs beside is done, unless the user says no to that.
      (beside '(:task_id "b1" :task_type "local_bash" :description "make"))
      (cool-ai-session-restart session)
      (should (string-search "it ends what is running beside"
                             (cool-ai-test-look session)))
      (cool-ai-test-card session 'choice)
      (cool-ai-test-press session "No, once all is done")
      (cool-ai-test-pause 0.5)
      (should (length= (cool-ai-test-starts) 4))
      (beside)
      (cool-ai-test-until (length= (cool-ai-test-starts) 5))
      (cool-ai-test-idle session)
      (beside '(:task_id "b1" :task_type "local_bash" :description "make")
              '(:task_id "b2" :task_type "local_bash" :description "make"))
      (cool-ai-session-restart session)
      (should (string-search "it ends 2 tasks running beside"
                             (cool-ai-test-look session)))
      (cool-ai-test-card session 'choice)
      (cool-ai-test-press session "Yes, now")
      (cool-ai-test-until (length= (cool-ai-test-starts) 6)))))

(ert-deftest cool-ai-session/restart-quick ()
  "What was changed just before claude starts again is no error."
  (cool-ai-test-session session '(("" (fake-say "Yes")))
    (cool-ai-test-say session "Hello")
    (cool-ai-session-set-model session "sonnet")
    (cool-ai-session-set-effort session "low")
    (cool-ai-session-set-mode session "plan")
    (cool-ai-session-restart session)
    (cool-ai-test-idle session)
    (cool-ai-test-pause 0.2)
    (should (length= (cool-ai-test-starts) 2))
    (should (equal (mapcar #'cool-ai-test-option
                           '("--model" "--effort" "--permission-mode"))
                   '("sonnet" "low" "plan")))
    (should-not (cool-ai-session-test-texts session 'note))))

(ert-deftest cool-ai-session/start-fails ()
  "When claude doesn’t start it says why, once."
  (cool-ai-test-with '((initialize (message "No such option") (kill-emacs 2)))
    (let ((session (cool-ai-session-start)))
      (cool-ai-test-until (eq (cool-ai-session-state session) 'ended))
      (should (equal (cool-ai-session-test-texts session 'note)
                     '("No such option (exit code 2)")))
      ;; What is written then waits for one that does.
      (cool-ai-test-answers '(("" (fake-say "Here I am"))))
      (cool-ai-test-say session "Are you there?")
      (should (equal (cool-ai-session-answer session) "Here I am")))))

(ert-deftest cool-ai-session/close ()
  "Claude ends with the buffer of its session."
  (cool-ai-test-session session '(("" (fake-say "Yes")))
    (cool-ai-test-say session "Hello")
    (let ((process (cool-ai-link-process (cool-ai-session-link session))))
      (should (process-live-p process))
      (kill-buffer (cool-ai-session-buffer session))
      (should-not (cool-ai-live-sessions))
      (cool-ai-test-until (not (process-live-p process)))
      (should (zerop (process-exit-status process))))))

;;;; Messages in line

(ert-deftest cool-ai-session/queue ()
  "What is said while Claude works waits in line, and can be taken back."
  (cool-ai-test-session session
      '(("wait" (fake-use "Bash" '(:command "x") "ok" :ask t)
         (fake-say "Well"))
        ("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (cl-flet ((line () (mapcar (lambda (entry) (plist-get entry :text))
                               (cool-ai-session-queue session)))
              (back (number)
                (let ((told nil))
                  (cool-ai-session-rewind
                   session
                   (nth number (cool-ai-session-test-blocks session 'user))
                   (lambda (text) (setq told text)))
                  (cool-ai-test-until told))))
      (cool-ai-test-write session "wait")
      (cool-ai-test-card session)
      (dolist (text '("one" "two" "three"))
        (cool-ai-session-send session text))
      (should (equal (line) '("one" "two" "three")))
      (should (equal (cool-ai-session-test-texts session 'user) '("wait")))
      (let ((shown (cool-ai-test-look session)))
        (should (string-search "one" shown))
        (should (string-search "three" shown)))
      (cool-ai-session-unqueue session (nth 1 (cool-ai-session-queue session))
                               t)
      (cool-ai-test-until (equal (line) '("one" "three")))
      (should (equal (cool-ai-dock-input session) "two"))
      (cool-ai-dock-set-input session "")
      ;; A picture comes back too.
      (cool-ai-session-send session "see" :images '(("image/png" . "QUJD")))
      (cool-ai-session-unqueue session (nth 2 (cool-ai-session-queue session))
                               t)
      (cool-ai-test-until (equal (line) '("one" "three")))
      (should (equal (cool-ai-dock-input session) "see"))
      (should (equal (cool-ai-session-attachments session)
                     '((:name "picture 1" :type "image/png" :data "QUJD"))))
      (setf (cool-ai-session-attachments session) nil)
      (cool-ai-dock-set-input session "")
      ;; What claude has taken by now isn’t in line any more.
      (should (equal (cool-ai-test-saying
                       (cool-ai-session-unqueue
                        session '(:id "gone" :text "gone") t)
                       (cool-ai-test-pause 0.3))
                     "It is too late for that"))
      (should (equal (line) '("one" "three")))
      (should (equal (cool-ai-dock-input session) ""))
      (cool-ai-test-press session "Yes")
      (cool-ai-test-idle session)
      ;; Claude gets them with what the step gave, each on its own.
      (should (equal (cool-ai-session-test-kinds session)
                     '(head user steps user user answer turn)))
      (should (equal (cool-ai-session-test-texts session 'user)
                     '("wait" "one" "three")))
      (should (equal (back 2) "three"))
      (should (equal (cool-ai-session-test-kinds session)
                     '(head user steps user)))
      (cool-ai-test-say session "four")
      (should (length= (cool-ai-test-starts) 1))
      ;; They are the same later.
      (setq session (cool-ai-session-test-anew session))
      (should (equal (cool-ai-session-test-texts session 'user)
                     '("wait" "one" "four")))
      (should (equal (back 1) "one"))
      (should (equal (cool-ai-session-test-kinds session) '(head user steps)))
      (should (length= (cool-ai-test-starts) 2)))))

(ert-deftest cool-ai-session/queue-begins ()
  "Claude is at work as soon as it took a message out of the line."
  (cool-ai-test-session session nil
    (dolist (state '("cancelled" "started"))
      (setf (cool-ai-session-queue session) (list (list :id "a" :text "One")))
      (cool-ai-session--message
       session (list :type "command_lifecycle" :state "queued"
                     :command_uuid "a"))
      (should (cool-ai-session-queue session))
      (should-not (cool-ai-session-busy-p session))
      (cool-ai-session--message
       session (list :type "command_lifecycle" :state state :command_uuid "a"))
      (should-not (cool-ai-session-queue session)))
    (should (cool-ai-session-busy-p session))
    (should (equal (mapcar (lambda (block) (cool-ai-block-get block :text))
                           (cool-ai-session-test-blocks session 'user))
                   '("One")))
    (cool-ai-session--message session '(:type "result" :subtype "success"))
    (should-not (cool-ai-session-busy-p session))))

(ert-deftest cool-ai-session/queue-joined ()
  "What still waits when a turn ends is one message for claude, so it is here."
  (cool-ai-test-session session
      '(("wait" (fake-say "Well") (fake-hang))
        ("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-test-write session "wait")
    (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
    (cool-ai-session-send session "one" :images '(("image/png" . "eA")))
    (cool-ai-session-send session "two")
    (let ((ids (mapcar (lambda (entry) (plist-get entry :id))
                       (cool-ai-session-queue session)))
          (block nil) (told nil))
      (cool-ai-test-go session)
      (cool-ai-test-idle session)
      (should (equal (cool-ai-session-test-texts session 'user)
                     '("wait" "one\n\ntwo")))
      (should (equal (cool-ai-session-test-texts session 'answer)
                     '("Well" "About one\ntwo")))
      (setq block (nth 1 (cool-ai-session-test-blocks session 'user)))
      (should (equal (cool-ai-block-get block :images) '(("image/png" . "eA"))))
      ;; To hear of that again changes nothing.
      (cool-ai-session--join session (vconcat ids))
      (should (equal (cool-ai-block-get block :text) "one\n\ntwo"))
      ;; Claude forgets both of them, or none.
      (cool-ai-session-rewind session block (lambda (text) (setq told text)))
      (should (equal (cool-ai-test-until told) "one\n\ntwo"))
      (should (equal (mapcar (lambda (request)
                               (plist-get request :target_message_uuid))
                             (cool-ai-test-got "rewind_conversation"))
                     (last ids)))
      (should (equal (cool-ai-session-test-texts session 'user) '("wait")))
      (should (length= (cool-ai-test-starts) 1)))))

(ert-deftest cool-ai-session/queue-now ()
  "A message in line can come at once, in place of what Claude does."
  (cool-ai-test-session session
      '(("wait" (fake-say "Well") (fake-hang))
        ("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-test-write session "wait")
    (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
    (cool-ai-session-send session "one")
    (cool-ai-session-send session "two")
    (cool-ai-session-send-queued session
                                 (nth 1 (cool-ai-session-queue session)))
    (cool-ai-test-idle session)
    ;; The others come along.
    (should (equal (cool-ai-session-test-texts session 'user)
                   '("wait" "one\n\ntwo")))
    (should (equal (cool-ai-session-answer session) "About one\ntwo"))
    ;; That is no reason to say that something was stopped.
    (should-not (cool-ai-session-test-blocks session 'note))
    ;; When claude has begun with it already, then nothing is to be stopped.
    (cool-ai-test-write session "wait")
    (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
    (cool-ai-session-send-queued session '(:id "gone" :text "three"))
    (cool-ai-test-until (length= (cool-ai-test-got "interrupt") 2))
    (cool-ai-test-go session)
    (cool-ai-test-idle session)
    (should-not (cool-ai-session-test-blocks session 'note))))

;;;; What claude says by itself

(ert-deftest cool-ai-session/system ()
  "What claude tells about the state of things shows."
  (cool-ai-test-session session nil
    (cool-ai-session-test-hearing session
      (cl-flet ((system (subtype &rest more)
                  (apply #'hear :type "system" :subtype subtype more))
                (note () (car (last (cool-ai-session-test-texts session
                                                                'note)))))
        (system "init" :session_id "abc" :permissionMode "plan"
                :model "claude-sonnet-5-6")
        (should (equal (cool-ai-session-id session) "abc"))
        (should (equal (cool-ai-session-permission-mode session) "plan"))
        (should (equal (cool-ai-session-model-name session) "Sonnet 5.6"))
        (system "status" :status "compacting" :permissionMode "default")
        (should (cool-ai-session-busy-p session))
        (should (equal (cool-ai-session-permission-mode session) "default"))
        (should (string-search "Making the conversation shorter"
                               (cool-ai-test-look session)))
        (system "compact_boundary"
                :compact_metadata '(:pre_tokens 150000 :post_tokens 12000))
        (should (equal (note) "The conversation was made shorter: \
150k tokens are 12k now"))
        (system "status" :status :null :compact_error "Too short")
        (should (equal (note) "Too short"))
        (system "api_retry" :error "overloaded" :retry_delay_ms 2000
                :attempt 1 :max_retries 10)
        (should (equal (cool-ai-session-activity session)
                       "No answer (overloaded), trying again in 2.0s, 1 of 10"))
        (hear :type "result")
        (system "notification" :text "Do *look*" :priority "high")
        (should (equal (note) "Do look"))
        (should (eq (cool-ai-block-get (end) :face) 'cool-ai-warn))
        (system "informational" :content "Just so")
        (should-not (cool-ai-block-get (end) :face))
        (system "memory_recall"
                :memories [(:path "/tmp/one.md") (:path "/tmp/two.md")])
        (should (equal (note) "Remembered /tmp/one.md, /tmp/two.md"))
        (system "hook_response" :outcome "success" :hook_name "check")
        (system "hook_response" :outcome "error" :hook_name "check"
                :stderr "No such file\n")
        (should (equal (note) "The hook check failed: No such file"))
        (system "model_refusal_fallback")
        (should (equal (note) "Another model goes on"))
        (system "something_new" :text "Hm")
        (should (equal (note) "Another model goes on"))
        (system "commands_changed" :commands [(:name "fresh")])
        (should (equal (cool-ai-get (cool-ai-link-info
                                     (cool-ai-session-link session))
                                    :commands 0 :name)
                       "fresh"))))))

(ert-deftest cool-ai-session/other-messages ()
  "The same for what isn’t about the system."
  (cool-ai-test-session session nil
    (cool-ai-session-test-hearing session
      (cl-flet ((note () (car (last (cool-ai-session-test-texts session
                                                                'note))))
                (out (text)
                  (hear :type "user" :message
                        (list :content (format "<local-command-stdout>%s\
</local-command-stdout>" text)))))
        ;; What commands of claude print.
        (out "Compacted")
        (should (equal (note) "Compacted"))
        (out "Set model to opus")
        (out "")
        (should (equal (note) "Compacted"))
        (out "\e[1mBold\e[0m\nand not")
        (should (equal (note) "Bold\nand not"))
        ;; It is Markdown, but lines are lines.
        (out "Cost:   $0.01\nTime:   1s\n\n*All* of it")
        (should (equal (note) "Cost:   $0.01\nTime:   1s\n\nAll of it"))
        (hear :type "assistant" :uuid "a7" :local_command_source "/cost"
              :message '( :id "m7" :model "<synthetic>"
                          :content [( :type "text"
                                      :text "Cost:  $1\nTime:  2s")]))
        (should (string-search "Cost:  $1\nTime:  2s"
                               (cool-ai-test-look session)))
        ;; What was said elsewhere.
        (hear :type "user" :isReplay t :uuid "u7"
              :message '(:content [(:type "text" :text "From my phone")]))
        (hear :type "user" :isReplay t :uuid "u7"
              :message '(:content [(:type "text" :text "From my phone")]))
        (should (equal (cool-ai-session-test-texts session 'user)
                       '("From my phone")))
        (hear :type "auth_status" :error "Expired")
        (should (equal (note) "Expired"))
        (hear :type "active_goal" :value "Be done")
        (should (equal (cool-ai-session-get session :goal) "Be done"))
        (hear :type "prompt_suggestion" :suggestion "Run the tests")
        (should (equal (cool-ai-session-suggestion session) "Run the tests"))
        (should (string-suffix-p "Run the tests   TAB"
                                 (cool-ai-test-hint session)))
        (cool-ai-session--begin session)
        (should-not (cool-ai-session-suggestion session))
        (should (string-suffix-p "Say more while Claude works"
                                 (cool-ai-test-hint session)))
        (hear :type "result")
        (hear :type "rate_limit_event"
              :rate_limit_info '( :rateLimitType "seven_day" :utilization 0.8
                                  :resetsAt 1900000000 :status "allowed"))
        (should (equal (cdr (assoc "seven_day"
                                   (cool-ai-session-limits session)))
                       '(:used 0.8 :resets 1900000000 :status "allowed")))
        (hear :type "rate_limit_event"
              :rate_limit_info '( :rateLimitType "five_hour" :utilization 1
                                  :resetsAt 1900000000 :status "rejected"))
        (should (equal (note)
                       (concat "The limit of your plan is reached, until "
                               (format-time-string "%H:%M" 1900000000))))
        ;; Nobody knows what else there will be.
        (hear :type "from_the_future" :text "Hm")))))

(ert-deftest cool-ai-session/tasks ()
  "What runs beside the conversation shows until it is done."
  (cool-ai-test-session session nil
    (cool-ai-session-test-hearing session
      (cl-flet ((task (subtype id &rest more)
                  (apply #'hear :type "system" :subtype subtype :task_id id
                         more))
                (all () (mapcar #'car (cool-ai-session-tasks session)))
                (step (id) (car (gethash id (cool-ai-session-steps session)))))
        (hear :type "assistant" :uuid "u1"
              :message '( :id "m1"
                          :content [( :type "tool_use" :id "t1" :name "Bash"
                                      :input ( :command "make"
                                               :run_in_background t))]))
        (hear :type "user" :tool_use_result '(:backgroundTaskId "b1")
              :message '(:content [( :type "tool_result" :tool_use_id "t1"
                                     :content "Runs")]))
        (should (cool-ai-step-background (step "t1")))
        (should (equal (cool-ai-step-task (step "t1")) "b1"))
        (hear :type "system" :subtype "background_tasks_changed"
              :tasks [( :task_id "b1" :task_type "local_bash"
                        :description "Build it")
                      (:task_id "b2" :task_type "watch" :ambient t)])
        (should (equal (all) '("b1")))
        (hear :type "result")
        (should (string-search "Build it" (cool-ai-test-look session)))
        (task "task_started" "b1" :tool_use_id "t1")
        (task "task_progress" "b1" :usage '(:tool_uses 3 :total_tokens 500)
              :summary "Half of it")
        (should (equal (cool-ai-step-progress (step "t1"))
                       '(:steps 3 :tokens 500 :text "Half of it")))
        (task "task_notification" "b1" :status "completed"
              :summary "It *works*")
        (should-not (all))
        (should (equal (cool-ai-session-test-texts session 'note)
                       '("Done: It works")))
        (task "task_notification" "b3" :status "failed" :summary "No")
        (task "task_notification" "b4" :status "completed" :summary "Hidden"
              :skip_transcript t)
        (should (equal (cool-ai-session-test-texts session 'note)
                       '("Done: It works" "Failed: No")))))))

(ert-deftest cool-ai-session/call-user ()
  "The user is told of what they don’t see."
  (cool-ai-test-session session '(("" (fake-say "Yes")))
    (let ((called nil) (focus t) (cool-ai-notify t))
      (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) focus))
                ((symbol-function 'executable-find)
                 (lambda (program &rest _) (concat "/bin/" program)))
                ((symbol-function 'call-process)
                 (lambda (program &rest all) (push (cons program all) called))))
        (cool-ai-test-say session "Hello")
        (should-not (cool-ai-session-unseen session))
        ;; Emacs is there, but shows something else.
        (switch-to-buffer "*scratch*")
        (let ((inhibit-message t)) (cool-ai-test-say session "Hello"))
        (should (equal (cool-ai-session-unseen session) "done"))
        (should-not called)
        (setq focus nil)
        (let ((inhibit-message t)) (cool-ai-test-say session "Hello"))
        (should (equal called
                       '(("/bin/notify-send" nil 0 nil "--app-name=Emacs"
                          "Claude: done" "Hello"))))))))

(ert-deftest cool-ai-session/hooks ()
  "Others can follow what goes on."
  (cool-ai-test-session session '(("" (fake-say "Yes")))
    (let* ((turns nil) (changes 0)
           (cool-ai-turn-hook
            (list (lambda () (push cool-ai-this-session turns))))
           (cool-ai-change-functions
            (list (lambda (it) (when (eq it session) (cl-incf changes))))))
      (cool-ai-test-say session "Hello")
      (should (equal turns (list session)))
      (cool-ai-test-until (> changes 0))
      (cool-ai-test-pause 0.3)
      ;; When nothing changes nobody is called.
      (setq changes 0)
      (cool-ai-thread-touch session)
      (cool-ai-thread-flush session)
      (cool-ai-test-pause 0.3)
      (should (zerop changes)))))

;;;; Which one is meant

(ert-deftest cool-ai-session/current ()
  "The session that is meant is the one here, or that works here."
  (cool-ai-test-with nil
    (should-not (cool-ai-current))
    (should-error (cool-ai-current t) :type 'user-error)
    (let* ((one (cool-ai-test-file "one/a/x" ""))
           (two (cool-ai-test-file "two/x" ""))
           (first (cool-ai-session-test-start
                   :directory (file-name-directory one) :exact t))
           (second (cool-ai-session-test-start
                    :directory (file-name-directory two) :exact t)))
      (should (eq (cool-ai-current) second))
      (cool-ai-session-use first)
      (should (eq (cool-ai-current) first))
      (with-current-buffer (cool-ai-session-buffer second)
        (should (eq (cool-ai-current) second)))
      (let ((default-directory (file-name-directory two)))
        (should (eq (cool-ai-current) second)))
      (setf (cool-ai-session-directories first)
            (list (directory-file-name (file-name-directory two))))
      (let ((default-directory (file-name-directory two)))
        (should (eq (cool-ai-current) first)))
      (should (cool-ai-session-inside-p first one))
      (should-not (cool-ai-session-inside-p second one)))))

;;;; Settings

(ert-deftest cool-ai-session/model-name ()
  "Models are called what people call them."
  (should (equal (mapcar #'cool-ai-model-name
                         '("claude-opus-5-6" "claude-sonnet-5-6[1m]"
                           "claude-haiku-5-5-20260101" "claude-opus-4-20250514"
                           "claude-fable-5" "opus"))
                 '("Opus 5.6" "Sonnet 5.6" "Haiku 5.5" "Opus 4" "Fable 5"
                   "Opus"))))

(ert-deftest cool-ai-session/model ()
  "Another model and effort count from the next message on."
  (cool-ai-test-session session '(("" (fake-say fake-model)))
    (cl-flet ((notes () (cool-ai-session-test-texts session 'note)))
      (cool-ai-session-set-model session "haiku")
      (cool-ai-test-until (equal (cool-ai-get (cool-ai-session-get session
                                                                   :applied)
                                              :model)
                                 "claude-haiku-5-5"))
      (should (equal (cool-ai-session-model-name session) "Haiku 5.5"))
      (cool-ai-test-say session "Who?")
      (should (equal (cool-ai-session-answer session) "claude-haiku-5-5"))
      ;; There was nothing before that.
      (should-not (notes))
      (cool-ai-session-set-model session nil)
      (cool-ai-test-until (notes))
      (should (equal (notes) '("Opus 5.6 answers from here on")))
      (setf (cool-ai-session-context session) 50000)
      (cool-ai-session-set-model session "sonnet")
      (cool-ai-test-until (cdr (notes)))
      (should (equal (nth 1 (notes))
                     "Sonnet 5.6 answers from here on, it reads all 50k tokens \
anew once"))
      (should (equal (mapcar (lambda (request) (plist-get request :model))
                             (cool-ai-test-got "set_model"))
                     '("haiku" :null "sonnet")))
      (should (equal (cool-ai-test-saying
                       (cool-ai-session-set-effort session "max")
                       (cool-ai-test-pause 0.3))
                     "Claude works with another effort now, it reads all 50k \
tokens anew once"))
      (should (equal (cool-ai-session-effort-name session) "max"))
      (should (equal (plist-get (car (cool-ai-test-got "apply_flag_settings"))
                                :settings)
                     '(:effortLevel "max")))
      (cool-ai-test-answers '((set_model (error "No such model"))))
      (cool-ai-session-set-model session "gone")
      (cool-ai-test-until (nth 2 (notes)))
      (should (equal (nth 2 (notes)) "No such model")))))

(ert-deftest cool-ai-session/adopt ()
  "What claude’s own commands change counts here too."
  (cool-ai-test-session session
      '(("/model sonnet" (setq fake-model "claude-sonnet-5-6")
         (fake-command "model" "Sonnet it is"))
        ("/model other" (setq fake-model "claude-other-9")
         (fake-command "model" "That one is new"))
        ("/model default" (setq fake-model "claude-opus-5-6")
         (fake-command "model" "As usual"))
        ("/effort low" (setq fake-effort "low")
         (fake-command "effort" "Low it is"))
        ("/cost" (fake-command "cost" "Nothing yet")))
    (setf (cool-ai-session-parts session) '(none))
    (cl-flet ((try (command answer &rest values)
                (cool-ai-test-say session command)
                (cool-ai-test-until
                 (equal (list (cool-ai-session-model session)
                              (cool-ai-session-model-name session)
                              (cool-ai-session-effort session))
                        values))
                (should (equal (cool-ai-session-answer session) answer))))
      (try "//cost" "Nothing yet" nil "Opus 5.6" nil)
      (setf (cool-ai-session-auto session) t)
      (try "//model sonnet" "Sonnet it is" "sonnet" "Sonnet 5.6" nil)
      (should-not (cool-ai-session-auto session))
      (try "//effort low" "Low it is" "sonnet" "Sonnet 5.6" "low")
      (try "//model other" "That one is new"
           "claude-other-9" "Other 9" "low")
      (try "//model default" "As usual" nil "Opus 5.6" "low")
      ;; None of that is a turn.
      (should-not (cool-ai-session-test-blocks session 'turn)))))

(ert-deftest cool-ai-session/auto ()
  "The model can be picked by how hard something is."
  (cool-ai-test-with
      '(("" (fake-say (cond ((null (fake-option "--system-prompt"))
                             (concat fake-model " " fake-effort))
                            ((string-search "hard" fake-said) "95")
                            (t "5")))))
    (let* ((cool-ai-levels '(("haiku" "low") ("sonnet" "medium")))
           (session (cool-ai-session-test-start :auto t)))
      (setf (cool-ai-session-parts session) '(none))
      (cool-ai-test-say session "Something hard")
      (should (equal (cool-ai-session-answer session)
                     "claude-sonnet-5-6 medium"))
      (cool-ai-test-say session "Hello")
      (should (equal (cool-ai-session-answer session) "claude-haiku-5-5 low"))
      (should (length= (cool-ai-test-starts) 3))
      ;; With a long conversation another model would have to read all of it.
      (cool-ai-test-context session)
      (let ((cool-ai-auto-until 1000))
        (cool-ai-test-say session "Something hard")
        (should (equal (cool-ai-session-answer session)
                       "claude-haiku-5-5 low"))
        (should (length= (cool-ai-test-starts) 3)))
      ;; Who picks one wants that one.
      (cool-ai-session-set-model session "sonnet")
      (should-not (cool-ai-session-auto session))
      (should-not (cool-ai-session-test-blocks session 'note)))))

(ert-deftest cool-ai-session/mode ()
  "The permission mode can be changed at any time."
  (cool-ai-test-session session '(("" (fake-say fake-mode)))
    (cl-flet ((mode () (cool-ai-session-permission-mode session)))
      (should (equal (mode) "default"))
      (dolist (mode '("acceptEdits" "plan" "auto" "default" "acceptEdits"))
        (cool-ai-session-next-mode session)
        (should (equal (mode) mode)))
      (cool-ai-test-say session "Which?")
      (should (equal (cool-ai-session-answer session) "acceptEdits"))
      (should (equal (mapcar (lambda (request) (plist-get request :mode))
                             (cool-ai-test-got "set_permission_mode"))
                     '("acceptEdits" "plan" "auto" "default" "acceptEdits")))
      ;; Without limits it can break things, so that is asked first.
      (cool-ai-session-set-mode session "bypassPermissions")
      (cool-ai-test-card session 'choice)
      (cool-ai-test-press session "No")
      (should (equal (mode) "acceptEdits"))
      (cool-ai-session-set-mode session "bypassPermissions")
      (cool-ai-test-card session 'choice)
      (should (length= (cool-ai-test-starts) 1))
      (cool-ai-test-press session "Yes, no limits")
      (cool-ai-test-until (length= (cool-ai-test-starts) 2))
      (cool-ai-test-idle session)
      (should (equal (mode) "bypassPermissions"))
      (should (equal (cool-ai-test-option "--permission-mode")
                     "bypassPermissions"))
      (should (member "--allow-dangerously-skip-permissions"
                      (car (last (cool-ai-test-starts)))))
      (should (equal (cool-ai-test-option "--resume")
                     (cool-ai-session-id session))))))

(ert-deftest cool-ai-session/system-prompt ()
  "What Claude is told first can be changed in the middle."
  (cool-ai-test-session session '(("" (fake-say "Yes")))
    (cool-ai-test-say session "Hello")
    (cool-ai-session-set-system session "You are a fish.")
    (cool-ai-test-until (length= (cool-ai-test-starts) 2))
    (cool-ai-test-idle session)
    (should (equal (cool-ai-test-option "--system-prompt") "You are a fish."))
    ;; Else it would keep what it was told the first time.
    (should (seq-some (lambda (variable)
                        (string-prefix-p
                         "CLAUDE_CODE_FORCE_PROMPT_REFRESH_VERSION=" variable))
                      (nth 3 (seq-find (lambda (form)
                                         (and (eq (nth 1 form) 'start)
                                              (member "--resume" (nth 2 form))))
                                       (cool-ai-test--received)))))
    (cool-ai-session-set-system session nil)
    (cool-ai-test-until (length= (cool-ai-test-starts) 3))
    (cool-ai-test-idle session)
    (should-not (cool-ai-test-option "--system-prompt"))
    (should (equal (cool-ai-session-test-texts session 'note)
                   '("Claude is told your words first now"
                     "Claude is told its own words first now")))))

(ert-deftest cool-ai-session/directory ()
  "A session can go on elsewhere, if the files there can be trusted."
  (cool-ai-test-session session
      '((set_cwd (let ((path (fake-get fake-asked :path)))
                   (cond ((string-suffix-p "broken" path) (error "It broke"))
                         ((and (string-suffix-p "deep" path)
                               (not (fake-get fake-asked :trust_accepted)))
                          (list :status "needs_trust" :directory
                                (directory-file-name
                                 (file-name-parent-directory path))))
                         (t (fake-default "set_cwd")))))
        ("" (fake-say default-directory)))
    (let ((there (cool-ai-test-file "there/"))
          (deep (cool-ai-test-file "x/deep/")))
      (make-directory there t)
      (make-directory deep t)
      (cool-ai-session-set-directory session there)
      (cool-ai-test-until (equal (cool-ai-session-directory session) there))
      (should (equal default-directory there))
      ;; The top says where that is.
      (should-not (cool-ai-session-test-blocks session 'note))
      (should (string-search (abbreviate-file-name there)
                             (cool-ai-test-look session)))
      (cool-ai-test-say session "Where?")
      (should (equal (cool-ai-session-answer session) there))
      (should (length= (cool-ai-session-test-blocks session 'turn) 1))
      (cool-ai-session-set-directory session deep)
      (cool-ai-test-card session 'choice)
      (should (string-search (format "Do you trust the files in %s?"
                                     (abbreviate-file-name
                                      (cool-ai-test-file "x")))
                             (cool-ai-test-look session)))
      (cool-ai-test-press session "Yes, work there")
      (cool-ai-test-until (equal (cool-ai-session-directory session) deep))
      (should (equal (car (last (cool-ai-test-got "set_cwd")))
                     (list :subtype "set_cwd" :path (directory-file-name deep)
                           :trust_accepted t
                           :trusted_directory (cool-ai-test-file "x"))))
      (should (equal (cool-ai-session-test-texts session 'note)
                     (list (concat "Works in " (abbreviate-file-name
                                                (directory-file-name deep))
                                   " now"))))
      ;; Claude says then that something is over, but that was no turn.
      (should (length= (cool-ai-session-test-blocks session 'turn) 1))
      ;; Where that doesn’t work it says why, and stays where it is.
      (dolist (name '("gone" "broken"))
        (cool-ai-session-set-directory session (cool-ai-test-file name)))
      (cool-ai-test-until (length= (cool-ai-session-test-blocks session 'note)
                                   3))
      (should (equal (cdr (cool-ai-session-test-texts session 'note))
                     (list (format "Couldn't find a directory at %s."
                                   (cool-ai-test-file "gone"))
                           "It broke")))
      (should (equal (cool-ai-session-directory session) deep))
      (dolist (function '(cool-ai-session-set-directory
                          cool-ai-session-add-directory))
        (should-error (funcall function session "/ssh:nobody@nowhere:/tmp/")
                      :type 'user-error))
      ;; It can have more than one.
      (cool-ai-session-add-directory session there)
      (cool-ai-test-until (length= (cool-ai-test-starts) 2))
      (cool-ai-test-idle session)
      (should (equal (cool-ai-test-option "--add-dir")
                     (directory-file-name there)))
      (should (cool-ai-session-inside-p session
                                        (expand-file-name "x" there))))))

(ert-deftest cool-ai-session/shell ()
  "Commands of the user run where the session works, and Claude knows."
  (cool-ai-test-session session '(("" (fake-say "Yes")))
    (cool-ai-session-shell session "echo one; echo two; pwd")
    (let ((block (cool-ai-session-blocks session)))
      (should (eq (cool-ai-block-kind block) 'steps))
      (cool-ai-test-until (equal (cool-ai-session-test-states session) '(done)))
      (should (equal (cool-ai-step-output (car (cool-ai-block-steps block)))
                     (format "one\ntwo\n%s\n"
                             (directory-file-name default-directory)))))
    (should (string-search "two" (cool-ai-test-look session)))
    (cool-ai-session-shell session "echo No >&2; exit 3")
    (cool-ai-test-until (equal (cool-ai-session-test-states session)
                               '(done failed)))
    (cool-ai-test-until (length= (cool-ai-test-got 'user) 2))
    (should (string-prefix-p "<bash-input>echo one; echo two; pwd</bash-input>
<bash-stdout>one\ntwo\n"
                             (car (cool-ai-test-got 'user))))
    ;; It is only told about that, and says nothing to it.
    (cool-ai-test-pause 0.2)
    (should (eq (cool-ai-session-state session) 'idle))
    (should-not (cool-ai-session-test-blocks session 'answer))
    (should (seq-every-p (lambda (form)
                           (eq (plist-get (nth 2 form) :shouldQuery) :false))
                         (seq-filter (lambda (form)
                                       (and (eq (nth 1 form) 'got)
                                            (equal
                                             (plist-get (nth 2 form) :type)
                                             "user")))
                                     (cool-ai-test--received))))))

;;;; Going back

(defconst cool-ai-session-test-numbers
  '(("" (fake-say (concat "About " fake-said))))
  "Answers for a talk where each answer says what it is about.")

(defun cool-ai-session-test-talk (session &rest texts)
  "Say TEXTS in SESSION, one after the other, and nothing of Emacs."
  (setf (cool-ai-session-parts session) '(none))
  (dolist (text texts) (cool-ai-test-say session text)))

(ert-deftest cool-ai-session/clear ()
  "A new conversation starts in the same buffer, with the same claude."
  (cool-ai-test-session session
      '(("wait" (fake-use "Bash" '(:command "x") "ok" :ask t))
        ("" (fake-say "Yes")))
    (cool-ai-test-say session "Hello")
    (let ((id (cool-ai-session-id session)))
      (should (= (cool-ai-session-cost session) 0.01))
      (cool-ai-session-clear session)
      (cool-ai-test-until (not (equal (cool-ai-session-id session) id)))
      (cool-ai-test-until (cool-ai-session-cost session))
      (should (equal (cool-ai-session-test-kinds session) '(head)))
      (should-not (cool-ai-session-title session))
      ;; The money is gone all the same.
      (should (= (cool-ai-session-cost-before session) 0.01))
      ;; Claude knows nothing of Emacs any more, so it is told again.
      (cool-ai-test-say session "Again")
      (should (string-search "<emacs-context>"
                             (car (last (cool-ai-test-got 'user)))))
      (should (length= (cool-ai-test-starts) 1)))
    (cool-ai-test-write session "wait")
    (cool-ai-test-card session)
    (should-error (cool-ai-session-clear session) :type 'user-error)))

(ert-deftest cool-ai-session/rewind ()
  "Claude forgets a message and all after it."
  (cool-ai-test-session session cool-ai-session-test-numbers
    (cool-ai-session-test-talk session "one" "two" "three")
    (pcase-let ((`(,one ,two ,three)
                 (cool-ai-session-test-blocks session 'user))
                (told nil))
      (cool-ai-session-rewind session two (lambda (text) (setq told text)))
      (cool-ai-test-until told)
      (should (equal told "two"))
      ;; It can only take back the last one, so that is done step by step.
      (should (equal (mapcar (lambda (request)
                               (plist-get request :target_message_uuid))
                             (cool-ai-test-got "rewind_conversation"))
                     (list (cool-ai-block-get three :id)
                           (cool-ai-block-get two :id))))
      (should (equal (cool-ai-session-test-kinds session)
                     '(head user answer turn)))
      (should (length= (cool-ai-test-starts) 1))
      (cool-ai-test-say session "four")
      (should (equal (cool-ai-session-test-texts session 'user)
                     '("one" "four")))
      ;; When it can’t, another one goes on from there.
      (cool-ai-test-answers (cons '(rewind_conversation nil)
                                  cool-ai-session-test-numbers))
      (setq told nil)
      (cool-ai-session-rewind session (nth 1 (cool-ai-session-test-blocks
                                              session 'user))
                              (lambda (text) (setq told text)))
      (cool-ai-test-until told)
      (cool-ai-test-idle session)
      (should (length= (cool-ai-test-starts) 2))
      (should (equal (cool-ai-test-option "--resume")
                     (cool-ai-session-id session)))
      (should (equal (cool-ai-test-option "--resume-session-at")
                     (cool-ai-block-get
                      (car (cool-ai-session-test-blocks session 'answer))
                      :uuid)))
      ;; Before the first message there is nothing.
      (setq told nil)
      (cool-ai-session-rewind session one (lambda (text) (setq told text)))
      (cool-ai-test-until told)
      (cool-ai-test-idle session)
      (should (length= (cool-ai-test-starts) 3))
      (should-not (cool-ai-test-option "--resume"))
      (should-not (cool-ai-session-title session))
      (should (equal (cool-ai-session-test-kinds session) '(head))))))

(ert-deftest cool-ai-session/ask-rewind ()
  "Files can go back along with the talk, or alone."
  (cool-ai-test-session session
      '((rewind_files
         (unless (fake-get fake-asked :dry_run)
           (write-region "old\n" nil "a.txt" nil 'quiet))
         '(:canRewind t :filesChanged ["a.txt"]))
        ("edit" (fake-use "Edit" (list :file_path (expand-file-name "a.txt")
                                       :old_string "old" :new_string "new")
                          (lambda (_)
                            (write-region "new\n" nil "a.txt" nil 'quiet) "ok")
                          :data (list :filePath (expand-file-name "a.txt")
                                      :structuredPatch
                                      [( :oldStart 1 :oldLines 1 :newStart 1
                                         :newLines 1 :lines ["-old" "+new"])])))
        ("" (fake-say "Yes")))
    (let ((file (cool-ai-test-file "project/a.txt" "old\n")))
      (cl-flet ((text () (with-temp-buffer (insert-file-contents file)
                                           (buffer-string)))
                (ask (label)
                  (cool-ai-session-ask-rewind
                   session (car (last (cool-ai-session-test-blocks session
                                                                   'user))))
                  (cool-ai-test-card session 'choice)
                  (should (string-search "Since then Claude changed a.txt."
                                         (cool-ai-test-look session)))
                  (cool-ai-test-press session label)))
        (cool-ai-session-test-talk session "Hello" "edit")
        (should (equal (text) "new\n"))
        (ask "No")
        (should-not (cool-ai-test-got "rewind_conversation"))
        (ask "Only the files")
        (cool-ai-test-until (cool-ai-session-test-blocks session 'note))
        (should (equal (text) "old\n"))
        (should (equal (cool-ai-session-test-texts session 'note)
                       '("Took back the changes in a.txt")))
        (should-not (cool-ai-session-files session))
        (should (equal (cool-ai-session-test-texts session 'user)
                       '("Hello" "edit")))
        (cool-ai-session-test-talk session "edit")
        (ask "Only the talk")
        (cool-ai-test-until (equal (cool-ai-dock-input session) "edit"))
        (should (equal (text) "new\n"))
        (should (equal (cool-ai-session-test-texts session 'user)
                       '("Hello" "edit")))
        (cool-ai-dock-set-input session "")
        (ask "Talk and files")
        (cool-ai-test-until (equal (cool-ai-dock-input session) "edit"))
        (should (equal (text) "old\n"))
        (should (equal (cool-ai-session-test-texts session 'user)
                       '("Hello")))
        ;; Also what a message changed that isn’t there any more.
        (should-not (cool-ai-session-files session))
        ;; The one about the first time went with what it was about.
        (should (equal (cool-ai-session-test-texts session 'note)
                       '("Took back the changes in a.txt")))))))

(ert-deftest cool-ai-session/fork ()
  "Another session goes on from some message, and this one stays."
  (cool-ai-test-session session cool-ai-session-test-numbers
    (should-error (cool-ai-session-fork session) :type 'user-error)
    (cool-ai-session-test-talk session "one" "two")
    (setf (cool-ai-session-model session) "sonnet")
    (let* ((id (cool-ai-session-id session))
           (users (cool-ai-session-test-blocks session 'user))
           (new (cool-ai-session-fork session (nth 1 users))))
      (cool-ai-test-idle new)
      (should (equal (cool-ai-test-option "--resume") id))
      (should (member "--fork-session" (car (last (cool-ai-test-starts)))))
      (should (equal (cool-ai-test-option "--model") "sonnet"))
      (should (equal (cool-ai-test-option "--resume-session-at")
                     (cool-ai-block-get
                      (car (cool-ai-session-test-blocks session 'answer))
                      :uuid)))
      (should (equal (cool-ai-session-test-texts new 'user) '("one")))
      (should (equal (cool-ai-dock-input new) "two"))
      (cool-ai-dock-set-input new "")
      (cool-ai-session-test-talk new "three")
      (should-not (equal (cool-ai-session-id new) id))
      (should (equal (cool-ai-session-test-texts new 'answer)
                     '("About one" "About three")))
      (should (equal (cool-ai-session-test-texts session 'user) '("one" "two")))
      ;; From before the first message that is a new conversation.
      (setq new (cool-ai-session-fork session (car users)))
      (cool-ai-test-idle new)
      (should-not (cool-ai-test-option "--resume"))
      (should (equal (cool-ai-dock-input new) "one"))
      ;; And without a message it has all of it.
      (setq new (cool-ai-session-fork session))
      (cool-ai-test-idle new)
      (should (equal (cool-ai-session-test-texts new 'user) '("one" "two"))))))

(ert-deftest cool-ai-session/fork-settings ()
  "What goes on in a second session may do as much there, and no more."
  (cool-ai-test-session (session :tools '("Read" "WebFetch") :info 'never
                                 :code 'never :parts '(none) :auto t
                                 :directories '("/one" "/two")
                                 :system "You are a tree." :told 7)
      cool-ai-session-test-numbers
    (setf (cool-ai-session-auto session) nil)
    (cool-ai-session-test-talk session "one")
    (setf (cool-ai-session-auto session) t)
    (cool-ai-session-send session "see" :images '(("image/png" . "QUJD")))
    (cool-ai-test-idle session)
    (let* ((users (cool-ai-session-test-blocks session 'user))
           (new (cool-ai-session-fork session (nth 1 users)))
           (start (progn (cool-ai-test-idle new)
                         (car (last (cool-ai-test-starts))))))
      (should (equal (cool-ai-test-option "--tools" start) "Read,WebFetch"))
      (should (equal (cool-ai-test-option "--system-prompt" start)
                     "You are a tree."))
      (should (equal (cl-loop for (name value) on start
                              when (equal name "--add-dir") collect value)
                     '("/one" "/two")))
      (should (equal (cool-ai-session-parts new) '(none)))
      (should (eq (cool-ai-session-info new) 'never))
      (should (eq (cool-ai-session-code new) 'never))
      (should (cool-ai-session-auto new))
      ;; Claude wouldn’t use other words in an old conversation without this.
      (should (cl-loop for (_ kind _ environment) in (cool-ai-test--received)
                       when (eq kind 'start) count
                       (member "CLAUDE_CODE_FORCE_PROMPT_REFRESH_VERSION=7"
                               environment)
                       into count finally return (= count 2)))
      ;; The message comes back with its picture.
      (should (equal (cool-ai-dock-input new) "see"))
      (should (equal (cool-ai-session-attachments new)
                     '((:name "picture 1" :type "image/png" :data "QUJD"))))
      ;; What is changed there doesn’t change this one.
      (cool-ai-session-add-directory new (cool-ai-test-file "home"))
      (should (length= (cool-ai-session-directories new) 3))
      (should (length= (cool-ai-session-directories session) 2)))))

(defun cool-ai-session-test-more (session count)
  "Wait until claude was told COUNT things in SESSION, and is done."
  (cool-ai-test-until (length= (cool-ai-test-got 'user) count))
  (cool-ai-test-idle session))

(ert-deftest cool-ai-session/again ()
  "A message can be asked again."
  (cool-ai-test-session session
      '(("" (fake-say (format "%s: %s" fake-said (cl-incf fake-count 1000)))))
    (should-error (cool-ai-session-again session) :type 'user-error)
    (cool-ai-session-test-talk session "one" "two")
    (let ((before (cool-ai-session-answer session)))
      (cool-ai-session-again session)
      (cool-ai-session-test-more session 3)
      (should (equal (cool-ai-session-test-texts session 'user) '("one" "two")))
      (should (string-prefix-p "two: " (cool-ai-session-answer session)))
      (should-not (equal (cool-ai-session-answer session) before)))
    ;; What came after an older one would be lost, so that is asked first.
    (cool-ai-session-again session (car (cool-ai-session-test-blocks session
                                                                     'turn)))
    (cool-ai-test-card session 'choice)
    (cool-ai-test-press session "Yes")
    (cool-ai-session-test-more session 4)
    (should (equal (cool-ai-session-test-texts session 'user) '("one")))
    (cool-ai-session-test-talk session "two")
    (cool-ai-session-again session (car (cool-ai-session-test-blocks session
                                                                     'turn)))
    (cool-ai-test-card session 'choice)
    (cool-ai-test-press session "In a second session")
    (should (length= (cool-ai-live-sessions) 2))
    (should (equal (cool-ai-session-test-texts session 'user) '("one" "two")))))

(ert-deftest cool-ai-session/message-menu ()
  "The buttons at a message do what they say."
  (cool-ai-test-session session cool-ai-session-test-numbers
    (cool-ai-session-test-talk session "one" "two")
    (let ((kill-ring nil) (interprogram-cut-function nil) (inhibit-message t))
      (cool-ai-session-message-menu
       session (car (cool-ai-session-test-blocks session 'user)) 'copy)
      (should (equal (current-kill 0) "one"))
      (cool-ai-session-message-menu
       session (car (cool-ai-session-test-blocks session 'turn)) 'copy)
      (should (equal (current-kill 0) "About one")))
    (cool-ai-session-message-menu
     session (nth 1 (cool-ai-session-test-blocks session 'user)) 'fork)
    (should (length= (cool-ai-live-sessions) 2))
    (should-not (eq (current-buffer) (cool-ai-session-buffer session)))
    (should (equal (cool-ai-dock-input cool-ai-this-session) "two"))))

;;;; Old conversations

(ert-deftest cool-ai-session/resume ()
  "An old conversation shows as it was, and goes on."
  (cool-ai-test-with
      '(("look" (fake-think "Hm") (fake-use "Bash" '(:command "ls") "a\nb")
         (fake-use "Bash" '(:command "rm c") "No" :failed t)
         (fake-say "There are *two*."))
        ("" (fake-say (concat "About " fake-said))))
    (let* ((session (cool-ai-session-test-start)) (id nil))
      (cool-ai-session-test-talk session "one" "look")
      (setq id (cool-ai-session-id session))
      (kill-buffer (cool-ai-session-buffer session))
      (setq session (cool-ai-session-start :resume id))
      ;; That is there before claude is.
      (should (eq (cool-ai-session-state session) 'starting))
      (should (equal (cool-ai-session-test-kinds session)
                     '(head user answer user thinking steps steps answer)))
      (should (equal (cool-ai-session-test-texts session 'user)
                     '("one" "look")))
      (should (equal (cool-ai-session-test-texts session 'answer)
                     '("About one" "There are *two*.")))
      (should (equal (cool-ai-session-test-states session) '(done failed)))
      (should (string-search "There are two." (cool-ai-test-look session)))
      (should (eq (cool-ai-session-with-id id) session))
      (cool-ai-test-idle session)
      (cool-ai-session-test-talk session "three")
      (should (equal (cool-ai-session-id session) id))
      (should (equal (cool-ai-session-answer session) "About three"))
      ;; The last one there can be had without knowing its id.
      (kill-buffer (cool-ai-session-buffer session))
      (setq session (cool-ai-session-test-start :continue t))
      (should (equal (cool-ai-test-option "--resume") id))
      (should (equal (cool-ai-session-test-texts session 'user)
                     '("one" "look" "three")))
      ;; When there is much of it, the first part is left out.
      (kill-buffer (cool-ai-session-buffer session))
      (let ((cool-ai-replay-limit 3))
        (setq session (cool-ai-session-test-start :resume id))
        (should (string-match-p "\\`[0-9]+ older entries aren’t shown"
                                (car (cool-ai-session-test-texts session
                                                                 'note))))
        (should (equal (cool-ai-session-test-texts session 'user)
                       '("three")))))))

(ert-deftest cool-ai-session/resume-stopped ()
  "What was stopped is no message of the user later on."
  (cool-ai-test-session session
      '(("hang" (fake-say "Well") (fake-hang))
        ("ask" (fake-use "Bash" '(:command "rm x") "ok" :ask t)))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-test-write session "hang")
    (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
    (cool-ai-session-stop session)
    (cool-ai-test-idle session)
    (cool-ai-test-write session "ask")
    (cool-ai-test-card session)
    (cool-ai-session-stop session)
    (cool-ai-test-idle session)
    (let ((session (cool-ai-session-test-anew session)) (told nil))
      (should (equal (cool-ai-session-test-kinds session)
                     '(head user answer note user steps note)))
      (should (equal (cool-ai-session-test-texts session 'user)
                     '("hang" "ask")))
      (should (equal (cool-ai-session-test-texts session 'note)
                     '("Stopped" "Stopped")))
      (should (equal (cool-ai-session-test-states session) '(stopped)))
      ;; Claude can forget them all the same.
      (cool-ai-session-rewind session
                              (car (cool-ai-session-test-blocks session 'user))
                              (lambda (text) (setq told text)))
      (should (equal (cool-ai-test-until told) "hang"))
      (should (length= (cool-ai-test-got "rewind_conversation") 2))
      (should (equal (cool-ai-session-test-kinds session) '(head))))))

(ert-deftest cool-ai-session/text ()
  "All of a conversation can be had as Markdown."
  (cool-ai-test-session session
      '(("look" (fake-use "Bash" '(:command "ls" :description "List them") "a")
         (fake-say "Let me see.")
         (fake-use "Edit" (list :file_path (expand-file-name "a.txt")
                                :old_string "x" :new_string "y")
                   "ok")
         (fake-use "Bash" '(:command "make") "No" :failed t)
         (fake-say "There is\n\n- one"))
        ("" (fake-say "Yes")))
    (cool-ai-session-test-talk session "look" "Sure?")
    (should (equal (cool-ai-session-text session)
                   "# look

## You

look

## Claude

- *Run* `ls` List them (1 line)

Let me see.

- *Edit* `a.txt` (+1 −1)
- *Run* `make` (failed)

There is

- one

## You

Sure?

## Claude

Yes
"))))

(provide 'cool-ai-session-tests)
;;; cool-ai-session-tests.el ends here
