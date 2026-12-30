;;; cool-ai-panels-tests.el --- Tests of what is shown beside a session  -*- lexical-binding: t; -*-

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

;; The panels: how they are shown and filled, and what is in each of them.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))

(defun cool-ai-panels-test-lines (&optional from to)
  "Return the lines of this panel that aren’t empty, without what indents them.
With FROM only those from the first that starts with that on, and up
to the next one that starts with TO."
  (let ((lines (seq-remove #'string-empty-p
                           (mapcar #'string-trim
                                   (cool-ai-test-lines (current-buffer))))))
    (when from
      (setq lines (seq-drop-while (lambda (line)
                                    (not (string-prefix-p from line)))
                                  lines)))
    (if (null to) lines
      (cons (car lines)
            (seq-take-while (lambda (line) (not (string-prefix-p to line)))
                            (cdr lines))))))

(defun cool-ai-panels-test-open (function &rest arguments)
  "Call FUNCTION with ARGUMENTS and wait until its panel is filled."
  (apply function arguments)
  (set-buffer (window-buffer))
  (should (derived-mode-p 'cool-ai-panel-mode))
  (cool-ai-panels-test-wait))

(defun cool-ai-panels-test-wait ()
  "Wait until this panel has all that it asked for."
  (cool-ai-test-until (not (string-search "One moment…" (cool-ai-test-look)))))

;;;; Panels

(ert-deftest cool-ai-panels/open ()
  "A panel has buttons, and keys for them."
  (cool-ai-test-session session nil
    (let* ((count 0) (pressed nil)
           (draw (lambda ()
                   (concat "Some words\n"
                           (cool-ai-link-text
                            "one" (lambda () (push 1 pressed)) "Help")
                           "\n"
                           (cool-ai-link-text
                            "two" (cool-ai-panel--do
                                   (lambda () (push 2 pressed)))
                            "Help")
                           (format "\nNumber %d\n" (cl-incf count))))))
      (cool-ai-panel-open "Try It" session draw nil '(:some "data"))
      (should (equal (buffer-name (window-buffer)) "*cool-ai try it*"))
      (set-buffer (window-buffer))
      (should (derived-mode-p 'cool-ai-panel-mode))
      (should buffer-read-only)
      (should (eq cool-ai-this-session session))
      (should (equal (cool-ai-panel-get :some) "data"))
      (should (equal default-directory (cool-ai-session-directory session)))
      (should (equal (cool-ai-panels-test-lines)
                     '("Some words" "one" "two" "Number 1")))
      ;; It begins at the first button.
      (should (looking-at-p "one"))
      (cool-ai-test-keys "RET")
      (should (equal pressed '(1)))
      (cool-ai-test-keys "TAB")
      (should (looking-at-p "two"))
      (cool-ai-test-keys "RET")
      (should (equal pressed '(2 1)))
      ;; After that one it is drawn anew, and point stays.
      (should (member "Number 2" (cool-ai-panels-test-lines)))
      (should (looking-at-p "two"))
      (cool-ai-test-keys "<backtab>")
      (should (looking-at-p "one"))
      (cool-ai-test-keys "g")
      (should (member "Number 3" (cool-ai-panels-test-lines)))
      (revert-buffer)
      (should (member "Number 4" (cool-ai-panels-test-lines)))
      ;; The line at the top says whose it is, and has a way out.
      (setf (cool-ai-session-title session) "100% mine")
      (let ((line (cool-ai-panel--header)))
        (should (string-match-p "\\` *Try It +100%% mine .*close *\\'"
                                (replace-regexp-in-string
                                 "[ \u00a0]+" " "
                                 (substring-no-properties line)))))
      (cool-ai-test-keys "q")
      (should (eq (window-buffer) (cool-ai-session-buffer session))))))

(ert-deftest cool-ai-panels/place ()
  "A panel is shown where there is room for it."
  (cool-ai-test-session session nil
    (let ((alone (lambda (width height)
                   (switch-to-buffer (cool-ai-session-buffer session))
                   (delete-other-windows)
                   (set-frame-size nil width height)))
          (names (lambda ()
                   (mapcar (lambda (window)
                             (buffer-name (window-buffer window)))
                           (window-list nil nil (frame-first-window)))))
          (own (buffer-name)))
      ;; Beside the session if that is wide,
      (funcall alone 160 24)
      (cool-ai-help)
      (should (equal (funcall names) (list own "*cool-ai help*")))
      (should (eq (window-in-direction 'left)
                  (get-buffer-window own)))
      (should (< 50 (window-total-width) 91))
      ;; where the next one takes its place,
      (cool-ai-settings)
      (should (equal (funcall names) (list own "*cool-ai settings*")))
      ;; or in a window that is there already,
      (funcall alone 160 24)
      (split-window-right)
      (cool-ai-help)
      (should (equal (funcall names) (list own "*cool-ai help*")))
      ;; or below, or in its place.
      (funcall alone 80 50)
      (cool-ai-help)
      (should (equal (funcall names) (list own "*cool-ai help*")))
      (should (eq (window-in-direction 'above) (get-buffer-window own)))
      (funcall alone 80 24)
      (cool-ai-help)
      (should (equal (funcall names) '("*cool-ai help*")))
      ;; One that only has this buffer is left alone.
      (funcall alone 80 24)
      (set-window-dedicated-p nil t)
      (cool-ai-help)
      (should (get-buffer-window own))
      (set-window-dedicated-p (get-buffer-window own) nil))))

(ert-deftest cool-ai-panels/redraw ()
  "What the user looks at stays where it is when a panel is drawn anew."
  (cool-ai-test-with nil
    (let ((lines (mapcar #'number-to-string (number-sequence 1 60))))
      (cool-ai-panel-open "Long" nil
                          (lambda () (concat (string-join lines "\n") "\n")))
      (goto-char (point-min))
      (search-forward "39")
      (cool-ai-test-keys "C-n")
      (set-window-start nil (save-excursion (forward-line -5) (point)))
      (let ((start (window-start)))
        (setq lines (cons "Longer than before" (cdr lines)))
        (cool-ai-panel-redraw)
        (should (equal (buffer-substring (line-beginning-position)
                                         (line-end-position))
                       "40"))
        (should (looking-back "40" 1))
        (should (= (- (window-start) start)
                   (- (length "Longer than before") 1))))
      ;; It may be shorter than that then.
      (setq lines '("1" "2"))
      (cool-ai-panel-redraw)
      (should (equal (cool-ai-panels-test-lines) '("1" "2"))))))

(ert-deftest cool-ai-panels/ask ()
  "What claude says fills a panel, as soon as it is there."
  (cool-ai-test-with
      '((list_permission_rules
         (when (equal (fake-option "--model") "sonnet") (sleep-for 0.4))
         (list :state (list :rules (vector (list :behavior "allow"
                                                 :source "userSettings"
                                                 :rule (fake-option
                                                        "--model")))))))
    (let ((session (cool-ai-session-start :model "haiku"))
          (other nil))
      (switch-to-buffer (cool-ai-session-buffer session))
      ;; Claude only starts yet.
      (cool-ai-rules)
      (should (member "One moment…" (cool-ai-panels-test-lines)))
      ;; Looking again doesn’t mean to ask again.
      (cool-ai-test-keys "g g")
      (should (length= (cool-ai-session-get session :waiting) 1))
      (cool-ai-panels-test-wait)
      (should (string-prefix-p "● haiku"
                               (nth 1 (cool-ai-panels-test-lines
                                       "Done without asking"))))
      ;; An answer that comes late isn’t shown for another session.
      (setq other (cool-ai-session-start :model "sonnet"))
      (cool-ai-test-until (eq (cool-ai-session-state other) 'idle))
      (switch-to-buffer (cool-ai-session-buffer other))
      (cool-ai-rules)
      (switch-to-buffer (cool-ai-session-buffer session))
      (cool-ai-panels-test-open #'cool-ai-rules)
      (cool-ai-test-pause 0.6)
      (should (string-prefix-p "● haiku"
                               (nth 1 (cool-ai-panels-test-lines
                                       "Done without asking"))))
      ;; What went wrong is said, and what was known stays.
      (cool-ai-test-answers '((list_permission_rules (error "It broke"))))
      (cool-ai-test-keys "g")
      (cool-ai-test-until (string-search "It broke" (cool-ai-test-look)))
      (should (string-search "● haiku" (cool-ai-test-look))))))

(ert-deftest cool-ai-panels/ended ()
  "Claude starts again for who wants to look, but not for a panel."
  (cool-ai-test-with
      '((initialize (sleep-for 0.2) (message "It broke") (kill-emacs 3)))
    (let ((session (cool-ai-session-start)))
      (switch-to-buffer (cool-ai-session-buffer session))
      (cool-ai-test-until (eq (cool-ai-session-state session) 'ended))
      ;; Both are seen, so the panel follows.
      (set-frame-size nil 160 24)
      (cool-ai-rules)
      (should (get-buffer-window (cool-ai-session-buffer session)))
      (cool-ai-test-until (string-search "Claude ended" (cool-ai-test-look)))
      (cool-ai-test-pause 0.8)
      (should (length= (cool-ai-test-starts) 2))
      (should (string-search "Claude ended" (cool-ai-test-look)))
      (cool-ai-test-answers
       '((list_permission_rules
          '(:state (:rules [(:behavior "deny" :source "session"
                                       :rule "WebFetch")])))))
      (cool-ai-test-keys "g")
      (should (string-search "One moment…" (cool-ai-test-look)))
      (cool-ai-panels-test-wait)
      (should (length= (cool-ai-test-starts) 3))
      (should-not (string-search "Claude ended" (cool-ai-test-look)))
      (should (string-search "● WebFetch  this session" (cool-ai-test-look))))))

(ert-deftest cool-ai-panels/follow ()
  "A panel that is seen shows what changes."
  (cool-ai-test-session session nil
    (cool-ai-panels-test-open #'cool-ai-rules)
    (should (string-prefix-p "Ask first: Claude asks before"
                             (car (cool-ai-panels-test-lines))))
    (cool-ai-session-set-mode session "acceptEdits")
    (cool-ai-test-until (string-prefix-p "Edit freely: Files are changed"
                                         (car (cool-ai-panels-test-lines))))
    ;; That asks the web each time, so it doesn’t.
    (cool-ai-show session)
    (cool-ai-panels-test-open #'cool-ai-usage)
    (let ((count (length (cool-ai-test-got "get_usage"))))
      (cool-ai-session-set-mode session "plan")
      (cool-ai-test-pause 0.7)
      (should (length= (cool-ai-test-got "get_usage") count)))))

(ert-deftest cool-ai-panels/look ()
  "The panels follow the options for the look too."
  (cool-ai-test-with nil
    (cool-ai-help)
    (let ((cool-ai-line-spacing 0.5))
      (with-temp-buffer (run-hooks 'cool-ai-look-hook))
      (should (equal line-spacing 0.5)))))

;;;; Settings

(ert-deftest cool-ai-panels/settings-new ()
  "Without a session the settings are those of new ones."
  (cool-ai-test-with nil
    (cool-ai-test-saving
      (cool-ai-settings)
      (should (equal (car (cool-ai-panels-test-lines))
                     "This is for new sessions."))
      (dolist (try '(("Sonnet" cool-ai-default-model "sonnet")
                     ("xhigh" cool-ai-default-effort "xhigh")
                     ("as each message needs" cool-ai-default-auto t)
                     ("edit freely" cool-ai-default-mode "acceptEdits")
                     ("never" cool-ai-emacs-info never)
                     ("ask me" cool-ai-emacs-code ask 2)
                     ("told at the start" cool-ai-tell-setup nil)
                     ("200k" cool-ai-memory 200000)
                     ("wide" cool-ai-width 150)
                     ("the talk" cool-ai-zoom 1)
                     ("with line numbers" cool-ai-diff-numbers nil)
                     ("when Claude is done" cool-ai-notify t)))
        (pcase-let* ((`(,label ,option ,value ,number) try))
          (when (eq option 'cool-ai-diff-numbers) (setq cool-ai-diff-numbers t))
          (cool-ai-test-button label number)
          (should (equal (default-value option) value))
          (should (equal (assoc option (cool-ai-test-saved))
                         (cons option value)))))
      ;; It shows what was chosen.
      (should (equal (cool-ai-panels-test-lines "Model" "By message")
                     '("Model         ○ usual  ○ Opus  ● Sonnet  ○ Haiku"
                       "Effort        ○ usual  ○ low  ○ medium  ○ high  \
● xhigh  ○ max")))
      ;; And there it works.
      (let ((session (cool-ai-session-start)))
        (should (equal (list (cool-ai-session-model session)
                             (cool-ai-session-effort session)
                             (cool-ai-session-auto session)
                             (cool-ai-session-permission-mode session)
                             (cool-ai-session-info session)
                             (cool-ai-session-code session)
                             (cool-ai-session-zoom session))
                       '("sonnet" "xhigh" t "acceptEdits" never ask 1)))))))

(ert-deftest cool-ai-panels/settings-session ()
  "In a session the settings are its own, and can be kept for new ones."
  (cool-ai-test-session session '(("" (fake-say "Yes")))
    (cool-ai-test-saving
      (cool-ai-test-say session "Hello")
      (cool-ai-settings)
      (should-not (string-search "This is for new" (cool-ai-test-look)))
      (cool-ai-test-button "Sonnet")
      (cool-ai-test-until (equal (cool-ai-session-model-name session)
                                 "Sonnet 5.6"))
      (should-not cool-ai-default-model)
      (cool-ai-test-button "keep")
      (should (equal cool-ai-default-model "sonnet"))
      (should-not (string-search "keep" (cool-ai-test-look)))
      (cool-ai-test-button "low")
      (cool-ai-test-button "plan first")
      (cool-ai-test-until (and (equal (cool-ai-session-permission-mode session)
                                      "plan")
                               (equal (cool-ai-session-effort-name session)
                                      "low")))
      (should-not cool-ai-default-mode)
      ;; Where the user is.
      (let ((parts (copy-sequence (cool-ai-session-parts session))))
        (should (memq 'buffer parts))
        (cool-ai-test-button "● buffer")
        (should-not (memq 'buffer (cool-ai-session-parts session)))
        (should (memq 'buffer cool-ai-context))
        (cool-ai-test-button "○ buffer")
        (should (seq-set-equal-p (remq 'none (cool-ai-session-parts session))
                                 parts)))
      ;; Other directories, which claude has to start again for.
      (let ((other (cool-ai-test-file "other")))
        (make-directory other)
        (cl-letf (((symbol-function 'read-directory-name)
                   (lambda (&rest _) (file-name-as-directory other))))
          (cool-ai-test-button "add one"))
        (should (string-prefix-p
                 other (string-remove-prefix
                        "And in        "
                        (car (cool-ai-panels-test-lines "And in")))))
        (cool-ai-test-until (length= (cool-ai-test-starts) 2))
        (cool-ai-test-until (eq (cool-ai-session-state session) 'idle))
        (should (equal (cool-ai-test-option "--add-dir") other))
        (cool-ai-test-button "remove")
        (cool-ai-test-until (length= (cool-ai-test-starts) 3))
        (cool-ai-test-until (eq (cool-ai-session-state session) 'idle))
        (should-not (cool-ai-test-option "--add-dir"))
        (should-not (cool-ai-session-directories session)))
      ;; It has to for what it keeps in mind too.
      (cool-ai-test-button "80k tokens")
      (should (equal cool-ai-memory 80000))
      (cool-ai-test-until (length= (cool-ai-test-starts) 4))
      (cool-ai-test-until (eq (cool-ai-session-state session) 'idle))
      ;; Other panels are a click away.
      (cool-ai-test-button "rules")
      (should (equal (buffer-name (window-buffer)) "*cool-ai rules*")))))

(ert-deftest cool-ai-panels/save-fails ()
  "What can’t be saved is set all the same, and the user is told."
  (cl-letf ((cool-ai-zoom 2)
            ((symbol-function 'customize-save-variable)
             (lambda (option value)
               (set-default option value)
               (error "No room for it"))))
    (should (equal (cool-ai-test-saying (cool-ai-panel--save 'cool-ai-zoom 3))
                   "This isn’t saved: No room for it"))
    (should (= cool-ai-zoom 3))))

;;;; Usage

(ert-deftest cool-ai-panels/usage ()
  "It shows how full the conversation is, and what the plan has left."
  (cool-ai-test-session session
      '((get_context_usage
         '( :totalTokens 60000 :maxTokens 200000 :categories
            [(:kind "used" :name "System prompt" :tokens 3000)
             (:kind "used" :name "Messages" :tokens 45000)
             (:kind "free" :name "Free space" :tokens 140000)]))
        (get_usage
         (list :subscription_type "max" :rate_limits
               (list :five_hour (list :utilization 41.6
                                      :resets_at (fake-in 3600))
                     :seven_day (list :utilization 7
                                      :resets_at (fake-in 400000))
                     :model_scoped (vector (list :display_name "Opus"
                                                 :utilization 12
                                                 :resets_at :null)))
               :session '( :total_cost_usd 0.25 :total_api_duration_ms 61000
                           :model_usage
                           ( :claude-opus-5-6
                             ( :inputTokens 1000 :cacheCreationInputTokens 2000
                               :cacheReadInputTokens 50000 :outputTokens 700
                               :costUSD 0.25)))))
        ("" (fake-say "Yes")))
    (let ((cool-ai-memory 100000))
      (cool-ai-test-say session "Hello")
      (cool-ai-panels-test-open #'cool-ai-usage)
      (let ((lines (cool-ai-panels-test-lines)))
        (cl-flet ((line (start)
                    (replace-regexp-in-string
                     "[━─ ]*[━─][━─ ]*" " ~ "
                     (or (seq-find (lambda (line) (string-prefix-p start line))
                                   lines)
                         (ert-fail (list "No such line" start lines))))))
          (should (equal (line "The conversation")
                         "The conversation 60k of 100k tokens"))
          (should (seq-some (lambda (line) (string-suffix-p " 60%" line))
                            lines))
          (should (string-suffix-p " 45k" (line "● Messages")))
          (should-not (string-search "Free space" (cool-ai-test-look)))
          (should (equal (line "Your plan") "Your plan Max"))
          (should (string-match-p "42%   anew at [0-9]+:[0-9]+\\'"
                                  (line "5 hours")))
          (should (string-match-p "7%   anew on [[:alpha:]]+ at [0-9:]+\\'"
                                  (line "7 days")))
          (should (string-suffix-p "12%" (line "Opus ")))
          (should (string-match-p "\\$0\\.25   what it would cost"
                                  (line "Worth")))
          (should (equal (line "Claude worked") "Claude worked 1m 1s"))
          (should (string-suffix-p "$0.25   3.0k in, 50k kept, 700 out"
                                   (line "Opus 5.6")))))
      ;; The gist is a click away, and the button says what the next one does.
      (cool-ai-test-button "Go on with the gist")
      (should (eq (cool-ai-memory-light session) 'yes))
      (should (string-search "Go on with all of it"
                             (string-replace "\u00a0" " "
                                             (cool-ai-test-look)))))))

(ert-deftest cool-ai-panels/usage-nothing ()
  "Without a plan there are no limits to show."
  (cool-ai-test-session session
      '((get_usage '( :subscription_type :null :rate_limits_available :false
                      :rate_limits :null :session (:total_cost_usd 0))))
    (cool-ai-panels-test-open #'cool-ai-usage)
    (should (member "There is nothing known about limits."
                    (cool-ai-panels-test-lines)))))

;;;; Changes

(defun cool-ai-panels-test-notes (session)
  "Return the texts of the notes in the thread of SESSION."
  (cl-loop for block in (cool-ai-thread-blocks session)
           when (eq (cool-ai-block-kind block) 'note)
           collect (substring-no-properties (cool-ai-block-get block :text))))

(defconst cool-ai-panels-test-numbers
  (mapconcat (lambda (number) (format "line %d\n" number))
             (number-sequence 1 30) "")
  "What the file has that is changed in these tests.")

(defmacro cool-ai-panels-test-changes (session &rest body)
  "Run BODY in the panel with what Claude changed in SESSION.
That is lines 2, 15 and 29 of the file a.txt, all of b.txt, which has
no newline at the end, and the new file c.txt."
  (declare (indent 1) (debug t))
  `(cool-ai-test-session ,session
       '(("" (cl-flet ((change (name new &optional kind)
                         (let ((old (and (file-exists-p name)
                                         (with-temp-buffer
                                           (insert-file-contents name)
                                           (buffer-string))))
                               (file (expand-file-name name)))
                           (fake-use (if old "Edit" "Write")
                                     (list :file_path file :content new)
                                     (lambda (_)
                                       (write-region new nil file nil 'quiet)
                                       "Done")
                                     :data (append
                                            (list :type (if old "update"
                                                          "create")
                                                  :filePath file
                                                  :structuredPatch [])
                                            (when old
                                              (list :originalFile old)))))))
               (let ((text (with-temp-buffer (insert-file-contents "a.txt")
                                             (buffer-string))))
                 (dolist (pair '(("line 2\n" . "") ("line 15" . "fifteen")
                                 ("line 29\n" . "line 29\nmore\n")))
                   (setq text (string-replace (car pair) (cdr pair) text)))
                 (change "a.txt" text))
               (change "b.txt" "one\ntwo\nzwei\n")
               (change "c.txt" "new\n"))))
     (cool-ai-test-file "project/a.txt" cool-ai-panels-test-numbers)
     (cool-ai-test-file "project/b.txt" "one\ntwo")
     (cool-ai-test-say ,session "Change them")
     (cool-ai-changes)
     (cl-flet* ((text (name)
                  (with-temp-buffer
                    (insert-file-contents
                     (cool-ai-test-file (concat "project/" name)))
                    (buffer-string)))
                (files () (mapcar (lambda (entry)
                                    (file-name-nondirectory (car entry)))
                                  (cool-ai-session-files ,session)))
                (press (label number)
                  (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                            ((symbol-function 'yes-or-no-p)
                             (lambda (&rest _) t)))
                    (cool-ai-test-button label number))))
       (ignore #'text #'files #'press)
       ,@body)))

(ert-deftest cool-ai-panels/changes ()
  "It shows what Claude did to each file, and can put them back."
  (cool-ai-panels-test-changes session
    (should (equal (seq-filter (lambda (line)
                                 (string-match-p "\\`[abc]\\.txt\\|\\`line "
                                                 line))
                               (cool-ai-panels-test-lines))
                   '("a.txt  +2 −2 compare  take back"
                     "line 2 take back" "line 14 take back" "line 29 take back"
                     "b.txt  +2 −1 compare  take back"
                     "c.txt  +1 compare  take back")))
    ;; One of the changes.
    (press "take back" 3)
    (should (equal (text "a.txt")
                   (string-replace "line 2\n" ""
                                   (string-replace
                                    "line 29\n" "line 29\nmore\n"
                                    cool-ai-panels-test-numbers))))
    (should (equal (cool-ai-panels-test-notes session)
                   '("You took back a change in a.txt")))
    (should (length= (files) 3))
    ;; The rest of them.
    (press "take back" 2)
    (press "take back" 1)
    (should (equal (text "a.txt") cool-ai-panels-test-numbers))
    (should (equal (files) '("c.txt" "b.txt")))
    (press "take back" 1)
    (should (equal (text "b.txt") "one\ntwo"))
    (press "take back" 1)
    (should-not (file-exists-p (cool-ai-test-file "project/c.txt")))
    (should-not (files))
    (should (equal (car (cool-ai-panels-test-lines))
                   "Claude edited no files."))))

(ert-deftest cool-ai-panels/changes-commands ()
  "It says so when commands may have changed files too."
  (cool-ai-test-session session
      '(("ls" (fake-use "Bash" '(:command "ls -l") "a.txt"))
        ("sed" (fake-use "Bash" '(:command "sed -i s/a/b/ a.txt") ""))
        ("edit" (let ((file (expand-file-name "a.txt")))
                  (fake-use "Write" (list :file_path file :content "a\n")
                            "Written"
                            :data (list :type "create" :filePath file
                                        :content "a\n" :structuredPatch [])))))
    (let ((lines (lambda ()
                   (cool-ai-changes)
                   (seq-difference (cool-ai-panels-test-lines)
                                   '("all changes of the project")))))
      (cool-ai-test-say session "ls")
      (should (equal (funcall lines) '("Claude edited no files.")))
      (cool-ai-test-say session "sed")
      (should (equal (funcall lines)
                     '("Claude edited no files."
                       "What its commands changed doesn’t show here.")))
      (cool-ai-test-file "project/a.txt" "a\n")
      (cool-ai-test-say session "edit")
      (should (string-prefix-p "a.txt" (car (funcall lines))))
      (should (member "What its commands changed doesn’t show here."
                      (funcall lines)))
      ;; Not when it is about some files.
      (cool-ai-changes (list (cool-ai-test-file "project/a.txt")))
      (should-not (string-search "What its commands" (cool-ai-test-look))))))

(ert-deftest cool-ai-panels/changes-ends ()
  "A change at the end of a file goes back with its newline, or without."
  (dolist (try '(("a\nb\nc\nd\ne\nf\ng\nh\ni" . "A\nb\nc\nd\ne\nf\ng\nh\ni\n")
                 ("a\nb\nc\nd\ne\nf\ng\nh\ni\n" . "A\nb\nc\nd\ne\nf\ng\nh\ni")
                 ("a\nb\nc\nd\ne\nf\ng\nh\ni" . "A\nb\nc\nd\ne\nf\ng\nh\nI")
                 ("a\nb\nc\nd\ne\nf\ng\nh\ni"
                  . "A\nb\nc\nd\ne\nf\ng\nh\ni\nj\n")
                 ("a\nb\nc\nd\ne\nf\ng\nh\ni\nj" . "A\nb\nc\nd\ne\nf\ng\nh\n")
                 ("a\nb\nc\nd\ne\nf\ng\nh\n\n" . "\nb\nc\nd\ne\nf\ng\nh\ni")
                 ;; It has nothing to do with what the lines begin with.
                 ("a\n-b\n+c\n d\n\\e\n-f\n+g\n h\n-i"
                  . "A\n-b\n+c\n d\n\\e\n-f\n+g\n h\n+i\n")))
    (dolist (order '(1 2))
      (cool-ai-test-session session nil
        (let* ((file (cool-ai-test-file "project/a.txt" (cdr try)))
               (text (lambda () (with-temp-buffer (insert-file-contents file)
                                                  (buffer-string)))))
          (push (list file :original (car try) :steps nil)
                (cool-ai-session-files session))
          (cool-ai-changes)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            ;; The first one is that for the whole file.
            (cool-ai-test-button "take back" (1+ order))
            (should-not (equal (funcall text) (car try)))
            (should (cool-ai-session-files session))
            ;; One that is left alone has no button of its own.
            (let ((entry (car (cool-ai-session-files session))))
              (cool-ai-panel--take-back-one
               session entry (aref (cool-ai-panel--file-hunks entry) 0))))
          (should (equal (funcall text) (car try)))
          (should-not (cool-ai-session-files session)))))))

(ert-deftest cool-ai-panels/changes-careful ()
  "Nothing is taken back that the user or somebody else changed since."
  (cool-ai-panels-test-changes session
    (let ((file (cool-ai-test-file "project/a.txt")) (before (text "a.txt")))
      ;; There is something in a buffer that isn’t saved.
      (with-current-buffer (find-file-noselect file) (insert "Mine"))
      (dolist (number '(1 2))
        (should (equal (cadr (should-error (press "take back" number)
                                           :type 'user-error))
                       "a.txt has unsaved changes")))
      (with-current-buffer (find-buffer-visiting file)
        (set-buffer-modified-p nil)
        (kill-buffer))
      (should (equal (text "a.txt") before))
      ;; The file isn’t what the panel shows any more.
      (write-region "Other\n" nil file nil 'quiet)
      (should (equal (cadr (should-error (press "take back" 2)
                                         :type 'user-error))
                     "The file has changed, press g to look again"))
      (should (equal (text "a.txt") "Other\n"))
      (cool-ai-test-keys "g")
      (should (string-prefix-p "a.txt  +1 −30"
                               (car (cool-ai-panels-test-lines))))
      ;; Whoever says no keeps it.
      (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
        (cool-ai-test-button "take back" 1))
      (should (equal (text "a.txt") "Other\n"))
      (should (length= (files) 3)))))

(ert-deftest cool-ai-panels/changes-dos ()
  "A file keeps its encoding and line ends when something is taken back."
  (cool-ai-test-session session nil
    (let ((file (cool-ai-test-file "project/a.txt"))
          (raw (lambda (file)
                 (with-temp-buffer
                   (set-buffer-multibyte nil)
                   (insert-file-contents-literally file)
                   (buffer-string)))))
      (let ((coding-system-for-write 'iso-latin-1-dos))
        (write-region "eins\nzwei\nfünf\nx\nx\nx\nx\nx\nx\nund\n" nil file nil
                      'quiet))
      (push (list file :original "one\r\nzwei\r\nfünf\r\nx\r\nx\r\nx\r\nx\r\n\
x\r\nx\r\nand\r\n")
            (cool-ai-session-files session))
      (cool-ai-changes)
      (should (string-prefix-p "a.txt  +2 −2"
                               (car (cool-ai-panels-test-lines))))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (cool-ai-test-button "take back" 2)
        (should (equal (funcall raw file)
                       "one\r\nzwei\r\nf\374nf\r\nx\r\nx\r\nx\r\nx\r\nx\r\nx\
\r\nund\r\n"))
        (cool-ai-test-button "take back" 1))
      (should (equal (funcall raw file)
                     "one\r\nzwei\r\nf\374nf\r\nx\r\nx\r\nx\r\nx\r\nx\r\nx\r\n\
and\r\n")))))

(ert-deftest cool-ai-panels/changes-some ()
  "Only some of the files can be shown, and compared with what they were."
  (cool-ai-panels-test-changes session
    (cool-ai-changes (list (cool-ai-test-file "project/b.txt")))
    (should (equal (seq-filter (lambda (line) (string-search "compare" line))
                               (cool-ai-panels-test-lines))
                   '("b.txt  +2 −1 compare  take back")))
    (let ((compared nil))
      (cl-letf (((symbol-function 'ediff-buffers)
                 (lambda (&rest buffers)
                   (setq compared
                         (mapcar (lambda (buffer)
                                   (with-current-buffer buffer
                                     (list (buffer-name) (buffer-string)
                                           buffer-read-only)))
                                 buffers)))))
        (cool-ai-test-button "compare")
        (should (equal compared '(("b.txt before" "one\ntwo" t)
                                  ("b.txt" "one\ntwo\nzwei\n" nil))))))
    (cool-ai-test-button "all files of the session")
    (should (length= (seq-filter (lambda (line) (string-search "compare" line))
                                 (cool-ai-panels-test-lines))
                     3))
    ;; Version control knows of more than that.
    (let ((directory nil))
      (cl-letf (((symbol-function 'vc-root-diff)
                 (lambda (&rest _) (setq directory default-directory))))
        (cool-ai-test-button "all changes of the project"))
      (should (equal directory (cool-ai-session-directory session))))))

;;;; Tasks

(ert-deftest cool-ai-panels/tasks ()
  "What runs beside shows with what it writes, as long as it goes on."
  (cool-ai-test-session session
      '(("run" (fake-system "background_tasks_changed" :tasks
                            [( :task_id "b1" :task_type "local_bash"
                               :description "make all")
                             ( :task_id "b2" :task_type "local_bash"
                               :description "make test")])
         (fake-say "They run"))
        ("done" (fake-system "background_tasks_changed" :tasks []))
        (get_task_output
         (let ((id (fake-get fake-asked :task_id)))
           (list :task_id id :truncated (if (equal id "b2") t :false)
                 :output (if (file-exists-p id)
                             (with-temp-buffer (insert-file-contents id)
                                               (buffer-string))
                           "")))))
    (cool-ai-panels-test-open #'cool-ai-tasks)
    (should (equal (cool-ai-panels-test-lines) '("Nothing runs beside.")))
    (cool-ai-show session)
    (cool-ai-test-say session "run")
    (cool-ai-panels-test-open #'cool-ai-tasks)
    (should (equal (cool-ai-panels-test-lines)
                   '("◉ make all  0s stop" "● make test  0s stop"
                     "What it wrote so far" "Nothing.")))
    ;; It looks again by itself.
    (cool-ai-test-file "project/b1" "\e[32mcc\e[0m a.c\n")
    (cool-ai-test-until (member "cc a.c" (cool-ai-panels-test-lines)))
    (cool-ai-test-file "project/b2" "test 9\n")
    (cool-ai-test-button "make test")
    (set-buffer (window-buffer))
    (cool-ai-test-until (member "test 9" (cool-ai-panels-test-lines)))
    (should (equal (mapcar (lambda (line)
                             (replace-regexp-in-string "  [0-9]s" "" line))
                           (cool-ai-panels-test-lines))
                   '("● make all stop" "◉ make test stop"
                     "What it wrote so far" "The beginning isn’t shown."
                     "test 9")))
    (cool-ai-test-button "stop" 2)
    (cool-ai-test-until (cool-ai-test-got "stop_task"))
    (should (equal (plist-get (car (cool-ai-test-got "stop_task")) :task_id)
                   "b2"))
    ;; Once all is over what was written stays.
    (cool-ai-test-write session "done")
    (cool-ai-test-until (member "What it wrote" (cool-ai-panels-test-lines)))
    (should (equal (cool-ai-panels-test-lines)
                   '("Nothing runs beside." "What it wrote"
                     "The beginning isn’t shown." "test 9")))
    (cool-ai-test-until (null (buffer-local-value
                               'cool-ai-panel--timer (current-buffer))))))

;;;; Sessions

(defun cool-ai-panels-test-talk (directory &rest texts)
  "Say TEXTS in a session in DIRECTORY, end it, and return its id."
  (make-directory directory t)
  (let ((session (cool-ai-session-start :directory directory :exact t)))
    (setf (cool-ai-session-parts session) '(none))
    (dolist (text texts) (cool-ai-test-say session text))
    (prog1 (cool-ai-session-id session)
      (kill-buffer (cool-ai-session-buffer session)))))

(ert-deftest cool-ai-panels/sessions ()
  "It shows the open sessions, and the old conversations here and elsewhere."
  (cool-ai-test-with '(("" (fake-say (concat "About " (car (split-string
                                                            fake-said "\n"))))))
    (let* ((here default-directory)
           (deep (cool-ai-test-file (concat "deep/" (make-string 200 ?x) "/")))
           (odd (cool-ai-test-file "a \"b\"/"))
           (cats (cool-ai-panels-test-talk here "Cats" "and dogs"))
           (birds (cool-ai-panels-test-talk here "Birds"))
           (session (cool-ai-session-start)))
      (cool-ai-panels-test-talk deep "Fish")
      (cool-ai-panels-test-talk odd "Ants")
      (switch-to-buffer (cool-ai-session-buffer session))
      (cool-ai-test-until (eq (cool-ai-session-state session) 'idle))
      (cool-ai-sessions)
      (should (equal (seq-take (cool-ai-panels-test-lines "Open" "In ") 2)
                     '("Open new" "● New conversation  project end")))
      (should (equal (mapcar (lambda (line)
                               (replace-regexp-in-string
                                "  \\(just now\\|[0-9]+.*? ago\\)" "" line))
                             (cool-ai-panels-test-lines "In " "Elsewhere"))
                     (list (concat "In " (cool-ai-look-path
                                          here (cool-ai-panel--room 12))
                                   " search")
                           "Birds fork  delete" "Cats fork  delete")))
      (should (length= (cool-ai-panels-test-lines "Elsewhere") 3))
      ;; What is elsewhere is a click away.
      (let ((name (cool-ai-look-path odd (cool-ai-panel--room 14))))
        (cool-ai-test-button name))
      (should (string-prefix-p "Ants" (nth 1 (cool-ai-panels-test-lines
                                              "In "))))
      (should (member (concat (string-trim
                               (cool-ai-look-path here
                                                  (cool-ai-panel--room 14))))
                      (mapcar (lambda (line) (car (split-string line "  ")))
                              (cool-ai-panels-test-lines "Elsewhere"))))
      (cool-ai-test-button (cool-ai-look-path deep (cool-ai-panel--room 14)))
      (should (string-prefix-p "Fish" (nth 1 (cool-ai-panels-test-lines
                                              "In "))))
      ;; The session where nothing was said makes room for it.
      (cool-ai-test-button "Fish")
      (set-buffer (window-buffer))
      (should-not (cool-ai-session-live-p session))
      (setq session cool-ai-this-session)
      (should (equal (cool-ai-session-directory session) deep))
      (cool-ai-test-idle session)
      (cool-ai-test-say session "More")
      (should (equal (cool-ai-session-answer session) "About More"))
      ;; Delete one, and go on from another one without a change to it.
      (cool-ai-sessions)
      (should (equal (car (cool-ai-panels-test-lines "● "))
                     "● Fish  xxxxxxxxxxxxxxxxxxx…  done end"))
      (cool-ai-test-button (cool-ai-look-path here (cool-ai-panel--room 14)))
      (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
        (cool-ai-test-button "delete"))
      (should (cool-ai-transcript-file birds here))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (prompt)
                   (equal prompt "Delete “Birds” for good? "))))
        (cool-ai-test-button "delete"))
      (should-not (cool-ai-transcript-file birds here))
      (should (string-prefix-p "Cats" (nth 1 (cool-ai-panels-test-lines
                                              "In "))))
      (cool-ai-test-button "fork")
      (set-buffer (window-buffer))
      (let ((fork cool-ai-this-session))
        (cool-ai-test-say fork "Mice")
        (should-not (equal (cool-ai-session-id fork) cats))
        (should (member "--fork-session" (car (last (cool-ai-test-starts)))))
        ;; One that was opened since can’t be deleted.
        (cool-ai-sessions)
        (save-window-excursion (save-current-buffer
                                 (cool-ai-dock-go-on cats here)))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
          (should (string-prefix-p
                   "It is open, end it first: *cool-ai"
                   (cadr (should-error (cool-ai-test-button "delete")
                                       :type 'user-error)))))
        (cool-ai-panel-reload)
        (cool-ai-test-button "end" 3)
        (should (length= (cool-ai-live-sessions) 2))))))

(ert-deftest cool-ai-panels/sessions-many ()
  "Of many conversations only some show at first."
  (cool-ai-test-session session nil
    (let ((folder (cool-ai-transcript-directory default-directory)))
      (dotimes (number 65)
        (let ((file (expand-file-name (format "%03d.jsonl" number) folder)))
          (make-directory folder t)
          (write-region
           (concat (cool-ai-json-encode
                    (list :type "user" :uuid (format "u%d" number) :cwd "/x"
                          :message (list :role "user" :content
                                         (format "Number %d %s" number
                                                 (make-string 300 ?x)))))
                   "\n")
           nil file nil 'quiet)
          (set-file-times file (+ 1000000 number))))
      (cl-flet ((count () (length (seq-filter
                                   (lambda (line)
                                     (string-prefix-p "Number " line))
                                   (cool-ai-panels-test-lines)))))
        (cool-ai-sessions)
        (should (= (count) 20))
        (should (string-prefix-p "Number 64 " (nth 1 (cool-ai-panels-test-lines
                                                      "In "))))
        (cool-ai-test-button "… 45 conversations more")
        (should (= (count) 60))
        (cool-ai-test-button "… 5 conversations more")
        (should (= (count) 65))))))

(ert-deftest cool-ai-panels/search ()
  "What was said is found wherever that was."
  (cool-ai-test-with '(("" (fake-say (concat "About **" fake-said "** then"))))
    (let ((here default-directory) (there (cool-ai-test-file "there/")))
      (cool-ai-panels-test-talk here "Cats" "Wo ist \"Müller\"?")
      (cool-ai-panels-test-talk there "Dogs" "a\\b")
      (setq default-directory here)
      (switch-to-buffer "*scratch*")
      (setq default-directory here)
      (cl-flet ((found () (mapcar (lambda (line)
                                    (replace-regexp-in-string
                                     "  \\(just now\\|[0-9]+.*? ago\\) .*" ""
                                     line))
                                  (cool-ai-panels-test-lines "With"
                                                             "Elsewhere"))))
        (cool-ai-search "CATS")
        (should (equal (found) '("With “CATS” search" "Cats" "You  Cats")))
        (cool-ai-search "about")
        (should (equal (found)
                       '("With “about” search" "Dogs" "Claude  About Dogs then"
                         "Cats" "Claude  About Cats then")))
        ;; It is JSON in the files.
        (cool-ai-search "ist \"müller")
        (should (equal (found)
                       '("With “ist \"müller” search" "Cats"
                         "You  Wo ist \"Müller\"?")))
        (cool-ai-search "a\\b")
        (should (equal (found) '("With “a\\b” search" "Dogs" "You  a\\b")))
        (should-error (cool-ai-search "nobody said this") :type 'user-error)
        (should-error (cool-ai-search " ") :type 'user-error)
        ;; One found goes on where it was.
        (cool-ai-test-button "Dogs")
        (set-buffer (window-buffer))
        (should (equal (cool-ai-session-directory cool-ai-this-session)
                       there))
        (cool-ai-test-idle cool-ai-this-session)))))

(ert-deftest cool-ai-panels/excerpt ()
  "What is around a place that was found fits in a line."
  (let ((before (concat (make-string 100 ?a) " ")) (match "MATCH")
        (after (concat " " (make-string 100 ?z))))
    (dolist (width '(12 40 80 300))
      (dolist (place (list (list before match after) (list "" match after)
                           (list before match "") (list "" match "")
                           (list "ü" match (make-string 90 ?漢))))
        (let ((text (cool-ai-panel--excerpt place width)))
          (should (string-search match text))
          (should (<= (string-width text) (max width (length match)))))))
    (should (equal (substring-no-properties
                    (cool-ai-panel--excerpt (list before match after) 25))
                   "…aaaa MATCH zzzzzzzzzzzz…"))
    (should (equal (substring-no-properties
                    (cool-ai-panel--excerpt '("  one **two** " "x" " y") 40))
                   "one two x y"))))

;;;; Files with settings

(defun cool-ai-panels-test-read (name)
  "Return the text of the file NAME of this test."
  (with-temp-buffer
    (insert-file-contents (cool-ai-test-file name))
    (buffer-string)))

(ert-deftest cool-ai-panels/settings-file ()
  "A rule goes into the settings, and nothing else in there changes."
  (cool-ai-test-with nil
    (let* ((file (cool-ai-test-file
                  "conf/settings.json"
                  "{\"zeta\": null, \"env\": {\"A\": \"ä\\u20ac\"}, \"off\": \
false, \"on\": true, \"none\": {}, \"list\": [], \"number\": 1.5, \"big\": \
12345678901234567890, \"permissions\": {\"defaultMode\": \"plan\", \"allow\": \
[\"Read\"]}, \"hooks\": {\"Stop\": [{\"hooks\": []}]}, \"alpha\": \"\\n\"}"))
           (parse (lambda ()
                    (json-parse-string (cool-ai-panels-test-read
                                        "conf/settings.json")
                                       :object-type 'alist)))
           (before (funcall parse))
           (add (lambda (rule)
                  (cool-ai-settings-change
                   file (lambda (settings)
                          (cool-ai-settings--rules
                           settings "allow"
                           (lambda (rules) (append rules (list rule)))))))))
      (funcall add "Bash(grep \"ü\" *)")
      (let ((after (funcall parse)))
        ;; In the same order too.
        (should (equal (mapcar #'car after) (mapcar #'car before)))
        (should (equal (assq-delete-all 'permissions (copy-tree after))
                       (assq-delete-all 'permissions (copy-tree before))))
        (should (equal (alist-get 'permissions after)
                       '((defaultMode . "plan")
                         (allow . ["Read" "Bash(grep \"ü\" *)"])))))
      (should (string-suffix-p "\n}\n" (cool-ai-panels-test-read
                                        "conf/settings.json")))
      ;; It works where there is nothing yet, or no more than an empty file.
      (dolist (name '("new/settings.json" "empty.json"))
        (setq file (cool-ai-test-file name (and (equal name "empty.json")
                                                " \n")))
        (funcall add "Read")
        (should (equal (json-parse-string (cool-ai-panels-test-read name)
                                          :object-type 'alist)
                       '((permissions . ((allow . ["Read"])))))))
      ;; One that can’t be read stays as it is.
      (setq file (cool-ai-test-file "broken.json" "{\"a\": 1,}"))
      (should (string-suffix-p "broken.json isn’t right in line 1, correct it"
                               (cadr (should-error (funcall add "Read")
                                                   :type 'user-error))))
      (should (equal (cool-ai-panels-test-read "broken.json") "{\"a\": 1,}"))
      ;; A buffer with it follows, if nothing is lost by that.
      (setq file (cool-ai-test-file "open.json" "{}"))
      (let ((buffer (find-file-noselect file)))
        (funcall add "Read")
        (should (string-search "\"Read\"" (with-current-buffer buffer
                                            (buffer-string))))
        (with-current-buffer buffer (insert "Mine"))
        (should-error (funcall add "Edit") :type 'user-error)
        (should (string-prefix-p "Mine" (with-current-buffer buffer
                                          (buffer-string))))
        (should-not (string-search "Edit"
                                   (cool-ai-panels-test-read "open.json")))
        (with-current-buffer buffer
          (set-buffer-modified-p nil)
          (kill-buffer)))
      ;; Links are followed, not replaced.
      (setq file (cool-ai-test-file "linked/settings.json"))
      (make-directory (file-name-directory file) t)
      (make-symbolic-link (cool-ai-test-file "empty.json") file)
      (funcall add "Glob")
      (should (file-symlink-p file))
      (should (string-search "Glob" (cool-ai-panels-test-read
                                     "empty.json"))))))

(ert-deftest cool-ai-panels/rules ()
  "Rules show with where they come from, and can be added and removed."
  (cool-ai-test-session session
      '((list_permission_rules
         '(:state
           (:rules [( :rule "Bash(git log *)" :behavior "allow"
                      :source "projectSettings")
                    ( :rule "mcp__emacs__state" :behavior "allow"
                      :source "cliArg")
                    ( :rule "Edit" :behavior "allow" :source "session")
                    ( :rule "Bash(rm *)" :behavior "ask"
                      :source "userSettings" :notInEffect t)
                    ( :rule "Read(.env)" :behavior "deny"
                      :source "policySettings")]))))
    (cool-ai-test-file "project/.claude/settings.json"
                       "{\"permissions\": {\"allow\": [\"Bash(git log *)\"]}}")
    (cool-ai-panels-test-open #'cool-ai-rules)
    (should (string-prefix-p "Ask first: "
                             (car (cool-ai-panels-test-lines))))
    (should (equal (cool-ai-panels-test-lines "Done" "Files")
                   '("Done without asking add one"
                     "● Bash(git log *)  this project remove"
                     "● Edit  this session"
                     "Always asked about add one"
                     "● Bash(rm *)  everywhere, without effect remove"
                     "Never done add one"
                     "● Read(.env)  the administrator")))
    (should (equal (mapcar (lambda (line) (car (split-string line "  +")))
                           (cool-ai-panels-test-lines "here "))
                   '("here" "this project" "everywhere")))
    ;; One goes at once, before claude noticed. What claude was asked before
    ;; that, or right after, doesn’t bring it back.
    (let ((asked (length (cool-ai-test-got "list_permission_rules")))
          (left '("Done without asking add one" "● Edit  this session")))
      (cool-ai-panel-reload)
      (cool-ai-test-button "remove")
      (should (equal (cool-ai-panels-test-lines "Done" "Always") left))
      (cool-ai-panel-reload)
      (cool-ai-test-until (length> (cool-ai-test-got "list_permission_rules")
                                   (1+ asked)))
      (cool-ai-test-pause 0.1)
      (should (equal (cool-ai-panels-test-lines "Done" "Always") left))
      ;; Then it asks claude, which still says the same here.
      (cool-ai-test-until (member "● Bash(git log *)  this project remove"
                                  (cool-ai-panels-test-lines)))
      (should (length> (cool-ai-test-got "list_permission_rules")
                       (+ asked 2))))
    (should (equal (json-parse-string
                    (cool-ai-panels-test-read "project/.claude/settings.json")
                    :object-type 'plist)
                   '(:permissions (:allow []))))
    ;; Another one, for me in this directory.
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) " WebFetch(domain:gnu.org) "))
              ((symbol-function 'cool-ai-pick)
               (lambda (prompt choices)
                 (should (string-search "WebFetch(domain:gnu.org)" prompt))
                 (cadr (car choices)))))
      (cool-ai-test-button "add one" 3))
    (should (equal (cool-ai-panels-test-lines "Never" "Files")
                   '("Never done add one" "● Read(.env)  the administrator"
                     "● WebFetch(domain:gnu.org)  here remove")))
    (should (equal (json-parse-string
                    (cool-ai-panels-test-read
                     "project/.claude/settings.local.json")
                    :object-type 'plist)
                   '(:permissions (:deny ["WebFetch(domain:gnu.org)"]))))
    ;; Who writes nothing, or picks no place, adds nothing.
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) " ")))
      (should-error (cool-ai-test-button "add one") :type 'user-error))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Edit"))
              ((symbol-function 'cool-ai-pick) #'ignore))
      (cool-ai-test-button "add one"))
    (should (equal (cool-ai-panels-test-lines "Done" "Always")
                   '("Done without asking add one"
                     "● Bash(git log *)  this project remove"
                     "● Edit  this session")))
    ;; The files are a click away.
    (save-window-excursion
      (cool-ai-test-button (cool-ai-look-path
                            (cool-ai-test-file
                             "project/.claude/settings.local.json")
                            (cool-ai-panel--room 14)))
      (with-current-buffer (window-buffer)
        (should (equal buffer-file-name
                       (cool-ai-test-file
                        "project/.claude/settings.local.json")))
        (kill-buffer)))))

(ert-deftest cool-ai-panels/rules-trust ()
  "The user is told why the rules of a project have no effect."
  (cool-ai-test-session session
      '((list_permission_rules
         (message "Ignoring 1 permissions.allow entry from \
.claude/settings.json: this workspace has not been trusted. Run it there.")
         '(:state (:rules []))))
    (cool-ai-panels-test-open #'cool-ai-rules)
    (cool-ai-test-until
     (progn (cool-ai-panel-redraw)
            (string-search "never asked you if you trust this directory"
                           (cool-ai-test-look))))))

;;;; Servers

(ert-deftest cool-ai-panels/servers ()
  "Servers show with their state, and can be turned off or removed."
  (cool-ai-test-session session
      '((mcp_status
         (let ((later (file-exists-p (fake-file "later"))))
           (list
            :mcpServers
            (vector
             '(:name "emacs" :status "connected" :tools [(:name "state")])
             (list :name "files" :status (if later "connected" "pending")
                   :scope "local" :config '( :command "/bin/files"
                                             :args ["--all" "x"])
                   :tools (if later [(:name "list") (:name "get")] []))
             '( :name "web" :status "needs-auth" :scope "user"
                :config (:url "https://example.org/mcp") :tools [])
             '( :name "bad" :status "failed" :error "It is\nbroken\n"
                :scope "project" :config (:command "nope") :tools [])
             '( :name "idle" :status "disabled" :scope "dynamic"
                :config (:command "idle") :tools [])))))
        (mcp_toggle nil) (mcp_reconnect nil)
        (mcp (if (member "bad" fake-arguments)
                 (progn (princ "It isn’t there\n") (kill-emacs 1))
               "Removed\nit")))
    (cool-ai-panels-test-open #'cool-ai-servers)
    (should (equal (cool-ai-panels-test-lines)
                   '("They give Claude more tools. add one"
                     "● files  one moment turn off  remove"
                     "/bin/files --all x, here"
                     "● web  you have to log in log in  turn off  remove"
                     "https://example.org/mcp, everywhere"
                     "● bad  failed again  turn off  remove" "It is" "broken"
                     "nope, this project"
                     "○ idle  off turn on" "idle")))
    ;; It looks again until that one has started.
    (cool-ai-test-file "later" "")
    (cool-ai-test-until (member "● files  2 tools turn off  remove"
                                (cool-ai-panels-test-lines)))
    (cool-ai-test-until (null (buffer-local-value 'cool-ai-panel--timer
                                                  (current-buffer))))
    (should-not (member "list, get" (cool-ai-panels-test-lines)))
    (cool-ai-test-button "files")
    (should (member "list, get" (cool-ai-panels-test-lines)))
    (cool-ai-test-button "files")
    (should-not (member "list, get" (cool-ai-panels-test-lines)))
    ;; What claude is asked to do.
    (cool-ai-test-button "turn off")
    (cool-ai-test-button "turn on")
    (cool-ai-test-button "again")
    (cool-ai-test-until (cool-ai-test-got "mcp_reconnect"))
    (should (equal (mapcar (lambda (request) (list (plist-get request
                                                              :serverName)
                                                   (plist-get request
                                                              :enabled)))
                           (cool-ai-test-got "mcp_toggle"))
                   '(("files" :false) ("idle" t))))
    (should (equal (mapcar (lambda (request) (plist-get request :serverName))
                           (cool-ai-test-got "mcp_reconnect"))
                   '("bad")))
    ;; To log in takes a program of its own.
    (cool-ai-test-button "log in")
    (cool-ai-test-until (length= (cool-ai-test-got "mcp_reconnect") 2))
    (should (equal (car (last (cool-ai-test-starts))) '("mcp" "login" "web")))
    (should (equal (plist-get (cadr (cool-ai-test-got "mcp_reconnect"))
                              :serverName)
                   "web"))
    ;; Away with it.
    (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
      (cool-ai-test-button "remove"))
    (let ((starts (length (cool-ai-test-starts))) (asked nil) (said nil))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (prompt) (push prompt asked) t)))
        (cool-ai-test-button "remove" 3)
        (setq said (cool-ai-test-saying
                     (cool-ai-test-until (length= (cool-ai-test-starts)
                                                  (1+ starts)))
                     (cool-ai-test-pause 0.2)))
        (should (equal said "It isn’t there"))
        ;; It didn’t work, so there is no need to start again.
        (should (length= (cool-ai-test-starts) (1+ starts)))
        (cool-ai-test-button "remove")
        (cool-ai-test-until (length= (cool-ai-test-starts) (+ starts 3)))
        (cool-ai-test-idle session))
      (should (equal asked
                     '("Remove the server files, set up here? "
                       "Remove the server bad, set up for this project? ")))
      (should (equal (seq-filter (lambda (arguments)
                                   (equal (cadr arguments) "remove"))
                                 (cool-ai-test-starts))
                     '(("mcp" "remove" "--scope" "project" "bad")
                       ("mcp" "remove" "--scope" "local" "files")))))))

(ert-deftest cool-ai-panels/add-server ()
  "A server is an address on the web, or a command."
  (cool-ai-test-session session '((mcp "Added it"))
    (cool-ai-add-server "web" "https://example.org/mcp" "user")
    (cool-ai-test-until (length= (cool-ai-test-starts) 3))
    (cool-ai-test-idle session)
    (cool-ai-add-server "files" "npx -y \"a b\" --x" "local")
    (cool-ai-test-until (length= (cool-ai-test-starts) 5))
    (cool-ai-test-idle session)
    (should (equal (seq-filter (lambda (arguments)
                                 (equal (car arguments) "mcp"))
                               (cool-ai-test-starts))
                   '(("mcp" "add" "--scope" "user" "--transport" "http" "web"
                      "https://example.org/mcp")
                     ("mcp" "add" "--scope" "local" "files" "--"
                      "npx" "-y" "a b" "--x"))))))

;;;; What Claude knows

(ert-deftest cool-ai-panels/memory ()
  "It shows the files that claude reads, and what it wrote down itself."
  (cool-ai-test-session session
      '((get_memory_dialog
         (list :files
               (vector (list :label "Project" :exists t
                             :path (expand-file-name "CLAUDE.md"))
                       (list :label "For me" :exists :false
                             :path (expand-file-name "new/CLAUDE.local.md")))
               :folders (vector (list :path (expand-file-name "notes/"))
                                (list :path (expand-file-name "none/"))))))
    (cool-ai-test-file "project/CLAUDE.md" "Be nice.\n")
    (cool-ai-test-file "project/notes/one.md" "1\n")
    (cool-ai-test-file "project/notes/two.txt" "2\n")
    (cool-ai-panels-test-open #'cool-ai-memory)
    (cl-flet ((path (name) (cool-ai-look-path
                            (cool-ai-test-file (concat "project/" name))
                            (cool-ai-panel--room 18))))
      (should (equal (cool-ai-panels-test-lines "Files")
                     (list "Files" "● Project" (path "CLAUDE.md") "○ For me"
                           (concat (path "new/CLAUDE.local.md")
                                   ", not there yet")
                           "What it wrote down itself"
                           (cool-ai-look-path
                            (cool-ai-test-file "project/notes/")
                            (cool-ai-panel--room))
                           "one.md" "nothing yet"))))
    (save-window-excursion
      (cool-ai-test-button "For me")
      (with-current-buffer (window-buffer)
        (should (equal buffer-file-name
                       (cool-ai-test-file "project/new/CLAUDE.local.md")))
        (insert "Me")
        (let ((inhibit-message t)) (save-buffer))
        (kill-buffer)))
    (should (equal (cool-ai-panels-test-read "project/new/CLAUDE.local.md")
                   "Me"))))

(ert-deftest cool-ai-panels/skills ()
  "It shows what claude can do, and a click begins to write that."
  (cool-ai-test-session session
      `((get_skills_dialog
         '(:skills [( :name "release" :source "projectSettings"
                      :description
                      ,(concat "Make a release" (make-string 300 ?x)
                               "\nand more"))
                    (:name "greet" :source "userSettings" :description "Hi")])))
    (cool-ai-test-file "project/.claude/skills/release/SKILL.md" "# Release\n")
    (cool-ai-panels-test-open #'cool-ai-skills)
    (let ((lines (cool-ai-panels-test-lines)))
      (should (equal (car lines) "Skills"))
      (should (equal (nth 1 lines) "release open"))
      (should (member "greet" lines))
      (should (equal (seq-drop-while (lambda (line) (not (equal line "Agents")))
                                     lines)
                     '("Agents" "Claude lets them do parts of the work."
                       "Explore" "Looks around in the code"
                       "Plan" "Makes plans"))))
    (save-window-excursion
      (cool-ai-test-button "open")
      (with-current-buffer (window-buffer)
        (should (equal (buffer-string) "# Release\n"))
        (kill-buffer)))
    (cool-ai-test-button "release")
    (should (equal (cool-ai-dock-input session) "/release "))
    (should (eq (window-buffer) (cool-ai-session-buffer session)))
    (cool-ai-skills)
    (cool-ai-test-button "Explore")
    (should (equal (cool-ai-dock-input session) "Use the agent Explore to "))))

(ert-deftest cool-ai-panels/hooks ()
  "It shows what runs along, and says so if nothing does."
  (cool-ai-test-session session
      '((get_hooks_listing
         (if (file-exists-p "none") '(:hooks [] :eventCatalog [])
           '( :hooks [( :event "PostToolUse" :matcher "Edit" :sourceLabel "User"
                        :displayText "make fmt")
                      ( :event "Odd" :matcher "" :sourceLabel "Project"
                        :commandText "true")]
              :eventCatalog [( :name "PostToolUse"
                               :summary "After a tool was used")]))))
    (cool-ai-panels-test-open #'cool-ai-hooks)
    (should (equal (cool-ai-panels-test-lines nil "Files with hooks")
                   '("Hooks" "After a tool was used  Edit  User" "make fmt"
                     "Odd  Project" "true")))
    (should (length= (cool-ai-panels-test-lines "here ") 3))
    (cool-ai-test-file "project/none" "")
    (cool-ai-test-keys "g")
    (cool-ai-test-until (string-prefix-p "None. A hook is a command"
                                         (nth 1 (cool-ai-panels-test-lines))))))

;;;; Help

(ert-deftest cool-ai-panels/help ()
  "The help shows without a session too, and says what is true."
  (cool-ai-test-with nil
    (cool-ai-help)
    (let ((text (string-replace "\u00a0" " " (cool-ai-test-look))))
      (should (string-search
               (concat "cool-ai is ALPHA software. Things will change and it \
may be unstable. This is version " cool-ai-version ".")
               (replace-regexp-in-string "[ \n]+" " " text)))
      (pcase-dolist (`(,command ,_) cool-ai-panel--help-commands)
        (should (string-search command text))
        (should (commandp (intern (string-remove-prefix "M-x " command)))))))
  ;; Each key does something in a session.
  (cool-ai-test-session session nil
    (goto-char (point-max))
    (pcase-dolist (`(,_ . ,rows) cool-ai-panel--help)
      (pcase-dolist (`(,keys ,_) rows)
        (dolist (key (split-string keys "  +"))
          (unless (member key '("/" "//" "@" "!" "y" "n" "a" "1-9"))
            ;; Some have other names for people.
            (let ((command (key-binding
                            (key-parse
                             (pcase key
                               ("C-RET" "C-<return>") ("S-TAB" "<backtab>")
                               ("C-d C-d" "C-d") (_ key))))))
              (ert-info (key :prefix "Key: ")
                (should (commandp command))
                (should (string-prefix-p "cool-ai-"
                                         (symbol-name command)))))))))
    (dolist (key '("S-<return>" "M-RET"))
      (should (eq (key-binding (key-parse key)) 'cool-ai-newline)))))

(provide 'cool-ai-panels-tests)
;;; cool-ai-panels-tests.el ends here
