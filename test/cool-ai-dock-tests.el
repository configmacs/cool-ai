;;; cool-ai-dock-tests.el --- Tests of the composer and commands  -*- lexical-binding: t; -*-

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

;; What is around the thread: the line at the top, the dock, the composer with
;; its menu, and the commands. Most of it is done with keys, as by a user.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))

(defun cool-ai-dock-test-top ()
  "Return the line at the top of this buffer, as the user sees it."
  (string-trim
   (replace-regexp-in-string
    "[ \u00a0]+" " " (string-replace "%%" "%" (substring-no-properties
                                               (cool-ai-dock--header))))))

(defun cool-ai-dock-test-click (session label)
  "Click on LABEL in the line at the top of SESSION."
  (let ((line (cool-ai-in-session session (cool-ai-dock--header))))
    (cool-ai-test--press
     (cool-ai-session-buffer session)
     (get-text-property (string-search label line) 'cool-ai-action line))))

(defun cool-ai-dock-test-lines (session)
  "Return the lines of the dock of SESSION that aren’t empty."
  (cool-ai-thread-flush session)
  (seq-remove #'string-blank-p
              (cool-ai-test-lines
               session (marker-position (cool-ai-session-dock session))
               (marker-position (cool-ai-session-input session)))))

(defun cool-ai-dock-test-chips (session)
  "Return the last line of the dock of SESSION, with the chips."
  (string-trim (car (last (cool-ai-dock-test-lines session)))))

(defun cool-ai-dock-test-menu (session)
  "Return the labels in the menu of SESSION, or nil if it is closed."
  (mapcar #'car (plist-get (cool-ai-session-menu session) :items)))

(defun cool-ai-dock-test-chosen (session)
  "Return the label that is chosen in the menu of SESSION."
  (nth (plist-get (cool-ai-session-menu session) :index)
       (cool-ai-dock-test-menu session)))

(defun cool-ai-dock-test-type (text &optional keys)
  "Type TEXT as it is, and then KEYS, as for ‘kbd’."
  (execute-kbd-macro (vconcat text (kbd (or keys "")))))

(defun cool-ai-dock-test-messages (session)
  "Return what the user said in the thread of SESSION."
  (cl-loop for block in (cool-ai-thread-blocks session)
           when (eq (cool-ai-block-kind block) 'user)
           collect (substring-no-properties (cool-ai-block-get block :text))))

(defun cool-ai-dock-test-block (session kind)
  "Return the last block of KIND in the thread of SESSION."
  (seq-find (lambda (block) (eq (cool-ai-block-kind block) kind))
            (reverse (cool-ai-thread-blocks session))))

(defun cool-ai-dock-test-last (what)
  "Return the last thing claude was told of WHAT."
  (car (last (cool-ai-test-got what))))

(defmacro cool-ai-dock-test-beside (text &rest body)
  "Run BODY with the buffer a.el above the session, which has TEXT.
Point is at the end of the text there, and the session stays selected."
  (declare (indent 1) (debug t))
  `(let ((window (selected-window)))
     (with-selected-window (split-window nil nil 'above)
       (switch-to-buffer "a.el")
       (insert ,text))
     (select-window window)
     (set-buffer (window-buffer))
     ,@body))

;;;; Starting

(ert-deftest cool-ai-dock/start ()
  "M-x cool-ai shows a new session that works where the user is."
  (cool-ai-test-with nil
    (find-file (cool-ai-test-file "project/a.el" "(one)\n"))
    (cool-ai-test-keys "M-x cool-ai RET")
    (should (equal (buffer-name (window-buffer)) "*cool-ai<1>*"))
    (set-buffer (window-buffer))
    (let ((session cool-ai-this-session))
      (should (equal (cool-ai-session-directory session)
                     (cool-ai-test-file "project/")))
      (should (cool-ai-dock-in-input-p))
      (cool-ai-test-until (eq (cool-ai-session-state session) 'idle))
      (should (equal (seq-take (cool-ai-test-lines session) 4)
                     (list "" "   Claude"
                           (concat "   in " (cool-ai-test-file "project/"))
                           (concat "   " cool-ai-look-alpha))))
      (should (string-search "ALPHA" cool-ai-look-alpha))
      ;; With a prefix argument it asks where to work.
      (make-directory (cool-ai-test-file "other"))
      (execute-kbd-macro
       (vconcat (kbd "C-u M-x cool-ai RET C-a C-k")
                (cool-ai-test-file "other") (kbd "RET")))
      (set-buffer (window-buffer))
      (should-not (eq cool-ai-this-session session))
      (should (equal (cool-ai-session-directory cool-ai-this-session)
                     (cool-ai-test-file "other/"))))
    ;; Code that starts one gets the buffer.
    (should (eq (cool-ai) (window-buffer)))))

(ert-deftest cool-ai-dock/old ()
  "At the top of a new session are the last conversations, to go on with."
  (cool-ai-test-session first '(("." (fake-say "Right.")))
    (cool-ai-test-say first "What is this?")
    (kill-buffer)
    (let ((default-directory (cool-ai-test-file "project/")) (later nil))
      (cl-letf* ((real (symbol-function 'run-with-idle-timer))
                 ((symbol-function 'run-with-idle-timer)
                  (lambda (seconds repeat function &rest arguments)
                    (push (cons function arguments) later)
                    (apply real seconds repeat function arguments))))
        (cool-ai))
      (let ((session cool-ai-this-session) (buffer (current-buffer)))
        (should (equal (assq 'cool-ai-dock-show-old later)
                       (list 'cool-ai-dock-show-old session)))
        (cool-ai-dock-show-old session)
        (should (equal (seq-subseq (cool-ai-test-lines session) 4 8)
                       '("" "   Go on with" "   What is this?  just now"
                         "   All of them")))
        ;; The one where nothing was said makes room for it.
        (cool-ai-test-until (eq (cool-ai-session-state session) 'idle))
        (cool-ai-test-button "What is this?")
        (should-not (buffer-live-p buffer))
        (should (equal (cool-ai-dock-test-messages cool-ai-this-session)
                       '("What is this?")))))))

(ert-deftest cool-ai-dock/ask ()
  "What is asked elsewhere goes to the session used last, which shows then."
  (cool-ai-test-with '(("." (fake-say "Right.")))
    (switch-to-buffer "a.el")
    (insert "(one)\n")
    (delete-other-windows)
    (cool-ai-test-keys "M-x cool-ai-ask RET What SPC now? RET")
    (let ((session (car (cool-ai-live-sessions))))
      (should (equal (buffer-name (window-buffer)) "a.el"))
      (should (get-buffer-window (cool-ai-session-buffer session)))
      (cool-ai-test-until (cool-ai-test-got 'user))
      (should (string-prefix-p "What now?\n\n<emacs-context>\nBuffer: a.el"
                               (cool-ai-dock-test-last 'user)))
      (cool-ai-test-idle session)
      (set-buffer "a.el")
      (should (eq (cool-ai-ask "And then?") session))
      (cool-ai-test-idle session)
      (should (equal (cool-ai-dock-test-messages session)
                     '("What now?" "And then?")))
      (should (length= (window-list) 2)))))

(ert-deftest cool-ai-dock/switch ()
  "All sessions have their turn when the user goes from one to the next."
  (cool-ai-test-with nil
    (let ((home (current-buffer)) (names nil))
      (dotimes (_ 3)
        (set-buffer home)
        (cool-ai))
      (dotimes (_ 4)
        (cool-ai-switch)
        (push (buffer-name) names))
      (should (equal (reverse names) '("*cool-ai<1>*" "*cool-ai<2>*"
                                       "*cool-ai<3>*" "*cool-ai<1>*")))
      ;; From elsewhere it is the one used last.
      (switch-to-buffer home)
      (cool-ai-switch)
      (should (equal (buffer-name) "*cool-ai<1>*"))
      (kill-buffer "*cool-ai<2>*")
      (kill-buffer "*cool-ai<3>*")
      (should (equal (cadr (should-error (cool-ai-switch) :type 'user-error))
                     "There is no other session"))
      ;; Without any it starts one.
      (kill-buffer)
      (switch-to-buffer home)
      (cool-ai-switch)
      (should (equal (buffer-name) "*cool-ai<1>*")))))

;;;; The line at the top

(ert-deftest cool-ai-dock/top ()
  "The line at the top says as much of the session as there is room for."
  (cool-ai-test-session session '(("." (fake-say "Right.")))
    (cool-ai-test-until
     (and (equal (cool-ai-session-effort-name session) "high")
          (cool-ai-session-limits session)))
    (should (equal (cool-ai-dock-test-top)
                   "● project Opus 5.6 high look ● run ◐ 5h 42% settings help"))
    (cool-ai-test-say session "Hello")
    (cool-ai-test-context session)
    (cool-ai-test-until (cool-ai-session-limits session))
    (unwind-protect
        ;; What matters least goes first.
        (pcase-dolist (`(,width ,text)
                       '((160 "● Hello Opus 5.6 high look ● run ◐ ━━━━━━━━ 24k \
5h 42% $0.01 settings help")
                         (80 "● Hello Opus 5.6 high look ● run ◐ ━━━━━━━━ 24k \
settings help")
                         (60 "● Hello Opus 5.6 high ━━━━━━━━ 24k")
                         (40 "● Hello Opus 5.6 high")
                         (20 "● Hello")))
          (set-frame-size nil width 24)
          (should (equal (cool-ai-dock-test-top) text))
          (should (<= (string-width text) width)))
      (set-frame-size nil 80 24))
    ;; What is nearly used up matters more.
    (setf (cool-ai-session-limits session) '(("five_hour" :used 0.85)))
    (should (string-search "24k 5h 85%" (cool-ai-dock-test-top)))
    (setf (cool-ai-session-auto session) t)
    (should (string-search "AUTO Opus 5.6" (cool-ai-dock-test-top)))
    ;; A percent sign would stand for something else there.
    (cool-ai-rename "100% sure")
    (should (string-search "100%% sure" (cool-ai-dock--header)))))

(ert-deftest cool-ai-dock/top-dot ()
  "The dot in the line at the top shows whether Claude waits for the user."
  (cool-ai-test-session session
      '(("ask" (fake-use "Bash" '(:command "make") "ok" :ask t)
         (fake-say "Made.")))
    (cl-flet ((dot () (let ((dot (cool-ai-dock-state-dot session)))
                        (list (substring-no-properties dot)
                              (get-text-property 0 'help-echo dot)))))
      (should (equal (dot) '("●" "Claude is ready")))
      (cool-ai-test-write session "ask")
      (should (equal (dot) '("●" "Claude works")))
      (cool-ai-test-card session)
      (should (equal (dot) '("◆" "Claude waits for you")))
      (cool-ai-test-press session "Yes")
      (cool-ai-test-idle session)
      (delete-process (cool-ai-link-process (cool-ai-session-link session)))
      (cool-ai-test-until (eq (cool-ai-session-state session) 'ended))
      (should (equal (dot) '("●" "Claude ended")))
      (should (equal (cool-ai-test-hint session)
                     "┃ Claude ended. Write on, and it comes back")))))

(ert-deftest cool-ai-dock/top-click ()
  "What the line at the top says can be changed with a click on it."
  (cool-ai-test-session session nil
    (cool-ai-test-until (equal (cool-ai-session-effort-name session) "high"))
    (pcase-dolist (`(,label ,command)
                   '(("Opus 5.6" "/model ") ("high" "/effort ")
                     ("look" "/look ") ("run" "/run ")))
      (cool-ai-dock-test-click session label)
      (should (equal (cool-ai-dock-input session) command))
      (should (cool-ai-dock-test-menu session))
      (cool-ai-dock-menu-close)
      (should (equal (cool-ai-dock-input session) "")))
    (let ((called nil))
      (cl-letf (((symbol-function 'cool-ai-settings)
                 (lambda () (push 'settings called)))
                ((symbol-function 'cool-ai-help)
                 (lambda () (push 'help called))))
        (cool-ai-dock-test-click session "settings")
        (cool-ai-dock-test-click session "help"))
      (should (equal called '(help settings))))
    ;; With more below it leads to the end.
    (cool-ai-session-put session :below t)
    (should (string-search "↓ go to the end" (cool-ai-dock-test-top)))
    (goto-char (point-min))
    (cool-ai-dock-test-click session "↓ go to the end")
    (should (cool-ai-dock-in-input-p))
    (cool-ai-dock--after-command)
    (should-not (string-search "↓" (cool-ai-dock-test-top)))))

;;;; The dock

(ert-deftest cool-ai-dock/checklist ()
  "The checklist of Claude shows until all of it is done."
  (cool-ai-test-session session
      '(("plan"
         (fake-use "TodoWrite"
                   '(:todos [(:content "Look" :status "completed")
                             ( :content "Write" :status "in_progress"
                               :activeForm "Writing")
                             (:content "Test" :status "pending")])
                   "ok")
         (fake-say "Two are left."))
        ("done"
         (fake-use "TodoWrite" '(:todos [(:content "Look" :status "completed")])
                   "ok")
         (fake-say "Done.")))
    (cool-ai-test-say session "plan")
    (should (equal (butlast (cool-ai-dock-test-lines session))
                   '(" ▾ Plan  ━━━╸━━━━━━ 1 of 3" "   ✓ Look" "   ◐ Write"
                     "   ○ Test")))
    ;; The first one is the step in the thread.
    (cool-ai-test-button "Plan" 2)
    (should (equal (butlast (cool-ai-dock-test-lines session))
                   '(" ▸ Plan  ━━━╸━━━━━━ 1 of 3")))
    (cool-ai-test-say session "done")
    (should-not (butlast (cool-ai-dock-test-lines session)))))

(ert-deftest cool-ai-dock/in-line ()
  "A message in line shows in the dock, and can be changed there."
  (cool-ai-test-session session
      '(("wait" (fake-say "Well") (fake-hang)) ("." (fake-say "Right.")))
    (cool-ai-test-write session "wait")
    (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
    (dolist (text '("One\nof two lines" "Two" "Three"))
      (cool-ai-test-write session text))
    (should (equal (seq-take (cool-ai-dock-test-lines session) 3)
                   '(" ◌ Next One now  edit  remove"
                     " ◌ Next Two now  edit  remove"
                     " ◌ Next Three now  edit  remove")))
    (should (equal (cool-ai-test-hint session)
                   "┃ Say more while Claude works"))
    (cool-ai-test-button "remove")
    (cool-ai-test-until (length= (cool-ai-session-queue session) 2))
    ;; The first one is for the message that Claude has already.
    (cool-ai-test-button "edit" 2)
    (cool-ai-test-until (length= (cool-ai-session-queue session) 1))
    (should (equal (cool-ai-dock-input session) "Two"))
    (cool-ai-test-button "now")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-dock-test-messages session) '("wait" "Three")))))

(ert-deftest cool-ai-dock/beside ()
  "What runs beside shows in the dock, and can be stopped there."
  (cool-ai-test-session session
      '(("run" (fake-system "background_tasks_changed" :tasks
                            [( :task_id "b1" :task_type "local_bash"
                               :description "Build all of it")])
         (fake-say "It runs."))
        (stop_task (fake-system "background_tasks_changed" :tasks []) nil))
    (cool-ai-test-say session "run")
    (should (equal (butlast (cool-ai-dock-test-lines session))
                   '(" ● Runs beside  Build all of it  0s output  stop")))
    (cool-ai-test-button "stop")
    (cool-ai-test-until (null (cool-ai-session-tasks session)))
    (should (equal (plist-get (cool-ai-dock-test-last "stop_task") :task_id)
                   "b1"))
    (should-not (butlast (cool-ai-dock-test-lines session)))
    (let ((asked nil))
      (cl-letf (((symbol-function 'cool-ai-panel-task-output)
                 (lambda (_ id) (setq asked id))))
        (cool-ai-test-say session "run")
        (cool-ai-test-button "output")
        (should (equal asked "b1"))))
    ;; What runs now can go beside too, so that Claude goes on.
    (cool-ai-beside)
    (cool-ai-test-until (cool-ai-test-got "background_tasks"))))

(ert-deftest cool-ai-dock/state ()
  "The dock says what Claude does as long as it does something."
  (cool-ai-test-with '(("think" (fake-think "Hm.") (fake-hang)))
    (let ((session (cool-ai-session-start)))
      (switch-to-buffer (cool-ai-session-buffer session))
      (should (equal (car (cool-ai-dock-test-lines session))
                     " ●  Starting Claude"))
      (cool-ai-test-until (eq (cool-ai-session-state session) 'idle))
      (should (length= (cool-ai-dock-test-lines session) 1))
      (cool-ai-test-write session "think")
      (cool-ai-test-until (equal (cool-ai-session-activity session) "Thinking"))
      (should (string-match-p
               "\\` ●  Thinking  [01]s\\(  [0-9]+ tokens\\)? stop\\'"
               (car (cool-ai-dock-test-lines session))))
      (cool-ai-test-button "stop")
      (cool-ai-test-idle session)
      (should (length= (cool-ai-dock-test-lines session) 1)))))

(ert-deftest cool-ai-dock/chips ()
  "The chips say what goes along with a message, a click changes that."
  (cool-ai-test-session session '(("." (fake-say "Right.")))
    (cool-ai-dock-test-beside "one\ntwo\nthree"
      (cool-ai-dock-look-around session)
      (should (equal (cool-ai-dock-test-chips session)
                     "◉ a.el:3  + file Ask first"))
      (cool-ai-test-button "◉ a.el:3")
      (should (equal (cool-ai-dock-test-chips session)
                     "○ a.el:3  + file Ask first"))
      (cool-ai-test-say session "One")
      (should (equal (cool-ai-dock-test-last 'user) "One"))
      (cool-ai-test-button "○ a.el:3")
      (should (equal (cool-ai-dock-test-chips session)
                     "◉ a.el:3  + file Ask first"))
      (cool-ai-test-say session "Two")
      (should (string-search "Buffer: a.el" (cool-ai-dock-test-last 'user)))
      ;; What is the same as before needn’t be told again.
      (cool-ai-test-say session "Three")
      (should (equal (cool-ai-dock-test-last 'user) "Three"))
      ;; The chips follow what happens in the other buffer.
      (with-selected-window (get-buffer-window "a.el")
        (setq-local transient-mark-mode t)
        (goto-char (point-min))
        (push-mark (pos-eol 2) t t))
      (cool-ai-dock--watch)
      (should (equal (cool-ai-dock-test-chips session)
                     "◉ a.el:1  ◉ 2 lines selected  + file Ask first"))
      (cl-letf (((symbol-function 'cool-ai-emacs-problems)
                 (lambda (&rest _) '((1 "error" "No") (2 "warning" "Hm")))))
        (cool-ai-dock--watch))
      (should (equal (cool-ai-dock-test-chips session)
                     "◉ a.el:1  ◉ 2 lines selected  ◉ 2 problems  + file \
Ask first"))
      (with-selected-window (get-buffer-window "a.el") (deactivate-mark))
      (cool-ai-dock--watch)
      (should (equal (cool-ai-dock-test-chips session)
                     "◉ a.el:1  + file Ask first"))
      ;; The rest of the screen is told only to who wants that.
      (with-selected-window (split-window (get-buffer-window "a.el") nil t)
        (switch-to-buffer "b.el"))
      (cool-ai-test-write session "/tell screen")
      (should (equal (cool-ai-dock-test-chips session)
                     "◉ b.el:1  ◉ 1 more on the screen  + file Ask first"))
      ;; All of them can be off.
      (cool-ai-test-button "◉ b.el:1")
      (cool-ai-test-button "◉ 1 more on the screen")
      (cool-ai-test-say session "Four")
      (should (equal (cool-ai-dock-test-last 'user) "Four")))))

(ert-deftest cool-ai-dock/watch ()
  "Nothing looks around in Emacs any more when the last session is closed."
  (cool-ai-test-session session nil
    (should (timerp cool-ai-dock--watcher))
    (cool-ai-dock--watch)
    (should (timerp cool-ai-dock--watcher))
    (kill-buffer (cool-ai-session-buffer session))
    (let ((timer cool-ai-dock--watcher))
      (cool-ai-dock--watch)
      (should-not cool-ai-dock--watcher)
      (should-not (memq timer timer-idle-list)))
    (cool-ai-session-start :directory (cool-ai-test-file "project"))
    (should (memq cool-ai-dock--watcher timer-idle-list))))

(ert-deftest cool-ai-dock/buttons ()
  "The dock has buttons to name a file and to change the mode."
  (cool-ai-test-session session nil
    (cool-ai-dock-test-type "See")
    (cool-ai-test-button "+ file")
    (should (equal (cool-ai-dock-input session) "See @"))
    (should (cool-ai-dock-in-input-p))
    (cool-ai-dock-set-input session "")
    (cool-ai-test-button "Ask first")
    (should (equal (cool-ai-dock-input session) "/mode "))
    (should (equal (cool-ai-dock-test-chosen session) "Ask first"))
    (cool-ai-test-keys "<down> RET")
    (cool-ai-test-until (equal (cool-ai-session-permission-mode session)
                               "acceptEdits"))
    (should (string-suffix-p "Edit freely" (cool-ai-dock-test-chips session)))
    (cool-ai-test-keys "<backtab>")
    (cool-ai-test-until (equal (cool-ai-session-permission-mode session)
                               "plan"))))

;;;; Sending

(ert-deftest cool-ai-dock/send ()
  "RET sends what is in the composer, and leaves it empty."
  (cool-ai-test-session session '(("." (fake-say "Right.")))
    (should (equal (cool-ai-test-hint session)
                   "┃ What shall we do?   / commands   @ files   ! shell"))
    (should (equal (cool-ai-test-saying (cool-ai-test-keys "RET"))
                   "Write something first"))
    (cool-ai-dock-test-type "  Hello you ")
    (should (equal (cool-ai-test-hint session) ""))
    (cool-ai-test-keys "RET")
    (should (equal (cool-ai-dock-input session) ""))
    (should (cool-ai-dock-in-input-p))
    (cool-ai-test-idle session)
    (should (equal (cool-ai-test-hint session) "┃ Go on"))
    ;; Only a whole word after the slash can be a command.
    (cool-ai-dock-test-type "/etc/hosts is odd" "RET")
    (cool-ai-test-idle session)
    (cool-ai-dock-test-type "Two" "S-<return> l i n e s M-RET")
    (cool-ai-dock-test-type "and" "C-j more RET")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-dock-test-messages session)
                   '("Hello you" "/etc/hosts is odd" "Two\nlines\nand\nmore")))
    (should (equal cool-ai-history '("Two\nlines\nand\nmore" "/etc/hosts is odd"
                                     "Hello you")))
    ;; From the thread too, that leads back to the composer.
    (cool-ai-dock-test-type "Three")
    (goto-char (point-min))
    (cool-ai-newline)
    (should (equal (cool-ai-dock-input session) "Three\n"))
    (goto-char (point-min))
    (cool-ai-stop-or-send)
    (should (cool-ai-dock-in-input-p))
    (cool-ai-test-idle session)
    (should (length= (cool-ai-dock-test-messages session) 4))))

(ert-deftest cool-ai-dock/send-shell ()
  "What is after an exclamation mark is for a shell."
  (cool-ai-test-session session '(("." (fake-say "Right.")))
    (let ((ran nil))
      (cl-letf (((symbol-function 'cool-ai-session-shell)
                 (lambda (_ command) (push command ran))))
        (cool-ai-dock-test-type "! ls -a" "RET")
        (cool-ai-dock-test-type "!make" "RET"))
      (should (equal ran '("make" "ls -a")))
      (should (equal cool-ai-history '("!make" "! ls -a"))))))

(ert-deftest cool-ai-dock/send-slashes ()
  "Two slashes give Claude a command as it is, also one that Emacs has."
  (cool-ai-test-session session '(("." (fake-say "Right.")))
    (cool-ai-dock-test-type "//model sonnet" "RET")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-test-got 'user) '("/model sonnet")))
    ;; It is only text if Claude has no such command.
    (cool-ai-dock-test-type "//tmp is full" "RET")
    (cool-ai-test-idle session)
    (should (string-prefix-p "/tmp is full\n\n<emacs-context>"
                             (cool-ai-dock-test-last 'user)))
    (should (equal cool-ai-history '("//tmp is full" "//model sonnet")))
    ;; Nobody knows its commands before it is there.
    (let ((other (cool-ai-session-start)))
      (cool-ai-test-write other "//own thing")
      (cool-ai-test-idle other)
      (should (equal (cool-ai-dock-test-last 'user) "/own thing")))))

(ert-deftest cool-ai-dock/send-now ()
  "What can’t wait stops what Claude does, C-c C-c only stops it."
  (cool-ai-test-session session
      '(("wait" (fake-say "Well") (fake-hang)) ("." (fake-say "Right.")))
    (cool-ai-test-write session "wait")
    (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
    (cool-ai-dock-test-type "Do this" "C-<return>")
    (cool-ai-test-idle session)
    (should (equal (cool-ai-dock-test-messages session) '("wait" "Do this")))
    (should (length= (cool-ai-test-got "interrupt") 1))
    (cool-ai-dock-test-type "wait" "C-c C-c")
    (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
    (should (cool-ai-session-busy-p session))
    (cool-ai-dock-test-type "Later" "C-c C-c")
    (cool-ai-test-idle session)
    (should (length= (cool-ai-test-got "interrupt") 2))
    (should (equal (cool-ai-dock-input session) "Later"))))

(ert-deftest cool-ai-dock/suggestion ()
  "What Claude thinks the user could say next is one key away."
  (cool-ai-test-session session
      '(("Hello" (fake-say "Right.")
         (fake-send :type "prompt_suggestion" :suggestion "Run the tests"))
        ("." (fake-say "Fine.")))
    (cool-ai-test-say session "Hello")
    (cool-ai-test-until (cool-ai-session-suggestion session))
    (should (equal (cool-ai-test-hint session) "┃ Run the tests   TAB"))
    (cool-ai-test-keys "TAB")
    (should (equal (cool-ai-dock-input session) "Run the tests"))
    (cool-ai-test-keys "RET")
    (should-not (cool-ai-session-suggestion session))
    (cool-ai-test-idle session)
    (should (equal (cool-ai-test-hint session) "┃ Go on"))))

;;;; Commands

(ert-deftest cool-ai-dock/commands ()
  "Each command of the composer does something, and has one name in the menu."
  (let ((names (mapcar #'car cool-ai-commands)) (seen nil))
    (should (equal names (delete-dups (copy-sequence names))))
    (pcase-dolist (`(,name ,function ,help ,argument ,choices) cool-ai-commands)
      (ert-info (name :prefix "/")
        (should (commandp function))
        (should (string-match-p "\\`[a-z-]+\\'" name))
        ;; What is said after the name has to get there.
        (when argument (should-not (eq (cdr (func-arity function)) 0)))
        (when choices (should argument) (should (functionp choices)))
        (when help
          (should (length< help 45))
          (should-not (memq function seen))
          (push function seen))
        ;; Another name leads to the one that has a help.
        (should (nth 2 (cool-ai-dock--entry name)))
        (should (eq (nth 1 (cool-ai-dock--entry name)) function))))))

(ert-deftest cool-ai-dock/command ()
  "A command is known by the start of its name, if that is clear."
  (cool-ai-test-session session '(("." (fake-say "Right.")))
    (cl-flet ((try (text)
                (cool-ai-test-saying (cool-ai-test-write session text))))
      (should (equal (try "/eff low") "The effort is low now"))
      (should (equal (try "/EFFORT max") "The effort is max now"))
      (should (equal (cool-ai-dock-input session) ""))
      ;; What isn’t clear stays there to be changed.
      (should (equal (try "/re x") "More than one command starts with /re"))
      (should (equal (cool-ai-dock-input session) "/re x"))
      (should (equal (try "/nothing at all")
                     (concat "There is no command /nothing, // in front says "
                             "it to Claude")))
      (should (equal (cool-ai-dock-input session) "/nothing at all"))
      (should-not (cool-ai-test-got 'user))
      (try "/rename Some  title ")
      (should (equal (cool-ai-session-title session) "Some  title"))
      ;; Another name does the same.
      (let ((shown nil))
        (cl-letf (((symbol-function 'cool-ai-usage)
                   (lambda () (interactive) (push this-command shown))))
          (try "/cost")
          (try "/context "))
        (should (length= shown 2)))
      ;; What Claude has goes there as it is.
      (cool-ai-test-say session "/deploy here  now")
      (cool-ai-test-say session "/dep")
      (should (equal (cool-ai-test-got 'user) '("/deploy here  now" "/deploy")))
      (cool-ai-test-say session "Hello")
      (cool-ai-compact "the names")
      (cool-ai-test-idle session)
      (should (equal (cool-ai-dock-test-last 'user) "/compact the names")))
    ;; As long as it starts nobody knows what it has.
    (let ((other (cool-ai-session-start)))
      (cool-ai-test-write other "/own thing")
      (cool-ai-test-idle other)
      (should (equal (cool-ai-dock-test-last 'user) "/own thing")))))

(ert-deftest cool-ai-dock/command-arguments ()
  "What comes after a command is one of its choices, or a part of one."
  (cool-ai-test-session session nil
    (cl-flet ((try (text)
                (cool-ai-test-saying (cool-ai-test-write session text)))
              (fail (text)
                (prog1 (cadr (should-error (cool-ai-test-write session text)
                                           :type 'user-error))
                  ;; It only needs a change.
                  (should (equal (cool-ai-dock-input session) text))
                  (cool-ai-dock-set-input session ""))))
      (try "/model son")
      (should (equal (cool-ai-session-model session) "sonnet"))
      (try "/model USUAL")
      (should-not (cool-ai-session-model session))
      (should (equal (try "/model auto") "Each message picks its model now"))
      (should (cool-ai-session-auto session))
      (should (equal (fail "/model o") "/model o could be sonnet, auto"))
      ;; Claude may know more models than it says.
      (try "/model claude-next-1")
      (should (equal (cool-ai-session-model session) "claude-next-1"))
      (should-not (cool-ai-session-auto session))
      (should (equal (try "/look never") "Claude may look at Emacs: never"))
      (should (eq (cool-ai-session-info session) 'never))
      (should (equal (fail "/look maybe") "/look can’t be maybe"))
      (should (equal (try "/run al") "Claude may run Lisp in Emacs: always"))
      (should (eq (cool-ai-session-code session) 'always))
      (should (equal (try "/zoom every") "Everything"))
      (should (= (cool-ai-session-zoom session) 3))
      (try "/mode edit")
      (cool-ai-test-until (equal (cool-ai-session-permission-mode session)
                                 "acceptEdits"))
      ;; Without one the menu opens.
      (try "/effort")
      (should (equal (cool-ai-dock-input session) "/effort "))
      (should (member "medium" (cool-ai-dock-test-menu session)))
      (should (equal (cadr (should-error (cool-ai-test-write session "/rewind")
                                         :type 'user-error))
                     "You said nothing yet")))))

;;;; The menu

(ert-deftest cool-ai-dock/menu ()
  "A slash opens a menu with the commands, which keys go through."
  (cool-ai-test-session session '(("." (fake-say "Right.")))
    (cool-ai-test-keys "/")
    (let ((names (cool-ai-dock-test-menu session)))
      (should (equal (seq-take names 3) '("/help" "/settings" "/model")))
      ;; Claude’s own ones come after those of Emacs, and none is there twice.
      (should (member "/deploy" names))
      (should (member "/compact" names))
      (should (equal names (delete-dups (copy-sequence names))))
      ;; Other names lead to the same, they need no line.
      (should-not (member "/undo" names))
      (let ((lines (cool-ai-dock-test-lines session)))
        (should (equal (nth 1 lines) " ▸ /help      Keys and commands"))
        (should (equal (nth 3 lines)
                       "   /model     [model]  Which model answers"))
        (should (equal (car (last lines))
                       (format "   1 of %d" (length names))))
        (should (length= lines (+ 1 cool-ai-menu-lines 1))))
      (let ((cool-ai-menu-lines 3))
        (cool-ai-thread-touch session)
        (should (length= (cool-ai-dock-test-lines session) 5)))
      ;; It goes on at the other end.
      (cool-ai-test-keys "<down> C-n M-n")
      (should (equal (cool-ai-dock-test-chosen session) (nth 3 names)))
      (cool-ai-test-keys "<up> C-p M-p <up>")
      (should (equal (cool-ai-dock-test-chosen session) (car (last names)))))
    ;; Those that begin so come first, then those that have it inside.
    (cool-ai-test-keys "m o")
    (should (equal (cool-ai-dock-test-menu session)
                   '("/model" "/mode" "/memory")))
    (cool-ai-test-keys "C-g")
    (should-not (cool-ai-dock-test-menu session))
    (should (equal (cool-ai-dock-input session) "/mo"))
    ;; It stays closed until something else is written.
    (cool-ai-test-keys "C-SPC C-l")
    (should-not (cool-ai-dock-test-menu session))
    (cool-ai-test-keys "d")
    (should (equal (cool-ai-dock-test-menu session) '("/model" "/mode")))
    (cool-ai-test-keys "<escape>")
    (should-not (cool-ai-dock-test-menu session))
    ;; A text that only has a slash is no command.
    (cool-ai-test-keys "C-c C-u")
    (cool-ai-dock-test-type "a /mo")
    (should-not (cool-ai-dock-test-menu session))))

(ert-deftest cool-ai-dock/menu-take ()
  "RET does what is chosen in the menu, TAB only writes it."
  (cool-ai-test-session session '(("." (fake-say "Right.")))
    (cool-ai-dock-test-type "/copy")
    (should (equal (cool-ai-test-saying
                     (should-error (cool-ai-test-keys "RET") :type 'user-error))
                   ""))
    (cool-ai-dock-set-input session "")
    (cool-ai-test-say session "Hello")
    (let ((kill-ring nil) (interprogram-cut-function nil))
      (cool-ai-dock-test-type "/cop" "RET")
      (should (equal (car kill-ring) "Right.")))
    (should (equal (cool-ai-dock-input session) ""))
    (should (equal (car cool-ai-history) "/copy"))
    ;; What needs more to be said is only written, and then has its own menu.
    (cool-ai-dock-test-type "/zo" "RET")
    (should (equal (cool-ai-dock-input session) "/zoom "))
    (should (equal (cool-ai-dock-test-menu session)
                   '("talk" "steps" "everything")))
    ;; What is so now is chosen.
    (should (equal (cool-ai-dock-test-chosen session) "steps"))
    (should (string-search "What Claude does too (now)"
                           (cool-ai-test-look session)))
    (cool-ai-test-keys "<down> RET")
    (should (= (cool-ai-session-zoom session) 3))
    (should (equal (cool-ai-dock-input session) ""))
    (should (equal (car cool-ai-history) "/zoom everything"))
    (cool-ai-dock-test-type "/ren" "TAB My SPC name")
    (should (equal (cool-ai-dock-input session) "/rename My name"))
    (should-not (cool-ai-dock-test-menu session))
    (cool-ai-test-keys "RET")
    (should (equal (cool-ai-session-title session) "My name"))
    ;; A line can be clicked too.
    (cool-ai-dock-test-type "/zoom ")
    (cool-ai-test-button "talk")
    (should (= (cool-ai-session-zoom session) 1))
    ;; With point in front only that is what it is about.
    (cool-ai-dock-test-type "/zoom ev" "C-a")
    (should-not (cool-ai-dock-test-menu session))))

(ert-deftest cool-ai-dock/menu-files ()
  "An @ opens a list of the files, those that are open come first."
  (cool-ai-test-session session
      '((file_suggestions
         (list :suggestions
               (vconcat (seq-filter
                         (lambda (file)
                           (string-search (or (fake-get fake-asked :query) "")
                                          (plist-get file :path)))
                         '((:path "src/") (:path "src/main.c") (:path "open.c")
                           (:path "notes.txt") (:path "notes.txt~"))))))
        ("." (fake-say "Right.")))
    (cool-ai-test-file "project/open.c" "int x;\n")
    (cool-ai-test-file "project/src/main.c" "int y;\n")
    (cool-ai-test-file "project/src/two words.c" "int z;\n")
    (cool-ai-test-file "project/src/.hidden" "\n")
    (with-current-buffer (find-file-noselect
                          (cool-ai-test-file "project/open.c"))
      (insert "//\n"))
    (cl-flet ((menu (count)
                (cool-ai-test-until
                 (length= (cool-ai-dock-test-menu session) count))
                (cool-ai-dock-test-menu session)))
      (cool-ai-dock-test-type "See @")
      (should (equal (menu 4) '("open.c" "src/" "src/main.c" "notes.txt")))
      (should (string-search "open.c      open, with unsaved changes"
                             (cool-ai-test-look session)))
      (cool-ai-test-keys "m a")
      (should (equal (menu 1) '("src/main.c")))
      (cool-ai-test-keys "TAB")
      (should (equal (cool-ai-dock-input session) "See @src/main.c "))
      (should-not (cool-ai-dock-test-menu session))
      ;; In the middle of a word it is no file.
      (cool-ai-dock-test-type "me@")
      (should-not (cool-ai-dock-test-menu session))
      (cool-ai-dock-test-type " (@")
      (menu 4)
      ;; RET takes it too, and sends nothing.
      (cool-ai-test-keys "<down> RET")
      (should (string-suffix-p "me@ (@src/" (cool-ai-dock-input session)))
      (should-not (cool-ai-test-got 'user))
      ;; After a folder it goes on with what is in it.
      (cool-ai-dock-set-input session "")
      (cool-ai-dock-test-type "@./sr" "TAB")
      (should (equal (cool-ai-dock-input session) "@./src/"))
      (should (equal (menu 2) '("./src/main.c" "./src/two words.c")))
      (cool-ai-test-keys "<down> TAB")
      (should (equal (cool-ai-dock-input session) "@\"./src/two words.c\" "))
      (cool-ai-dock-set-input session "")
      (cool-ai-dock-test-type "@./src/.")
      (should (equal (menu 1) '("./src/.hidden")))
      ;; Any place on this machine will do.
      (cool-ai-dock-set-input session "")
      (cool-ai-dock-test-type (concat "@" (cool-ai-test-file "project/no")))
      (should-not (cool-ai-dock-test-menu session))
      (cool-ai-dock-set-input session "")
      (cool-ai-dock-test-type (concat "@" (cool-ai-test-file "project/op")))
      (should (equal (menu 1) (list (cool-ai-test-file "project/open.c"))))
      ;; Without claude there are only the open ones.
      (cool-ai-dock-set-input session "")
      (delete-process (cool-ai-link-process (cool-ai-session-link session)))
      (cool-ai-test-until (eq (cool-ai-session-state session) 'ended))
      (should (equal (cool-ai-test-saying (cool-ai-dock-test-type "@")) ""))
      (should (equal (menu 1) '("open.c"))))))

(ert-deftest cool-ai-dock/pick ()
  "A command chooses in the menu if the composer is empty, else it asks."
  (cool-ai-test-session session nil
    (cool-ai-test-keys "C-c C-e")
    (should (equal (cool-ai-dock-input session) "/effort "))
    (should (member "xhigh" (cool-ai-dock-test-menu session)))
    ;; That goes away again with the menu.
    (cool-ai-test-keys "C-g")
    (should (equal (cool-ai-dock-input session) ""))
    (should-not (cool-ai-dock-test-menu session))
    (cool-ai-test-keys "C-c C-e x")
    (should (equal (cool-ai-dock-test-menu session) '("xhigh" "max")))
    (cool-ai-test-keys "C-g")
    (should (equal (cool-ai-dock-input session) ""))
    ;; What the user wrote stays.
    (cool-ai-test-keys "/ e f f o r t SPC C-g")
    (should (equal (cool-ai-dock-input session) "/effort "))
    (cool-ai-dock-set-input session "My text")
    (let ((inhibit-message t))
      (cl-letf (((symbol-function 'cool-ai-pick)
                 (lambda (prompt choices)
                   (should (equal prompt "Effort"))
                   (nth 1 (assoc "low" choices)))))
        (cool-ai-test-keys "C-c C-e")))
    (should (equal (cool-ai-dock-input session) "My text"))
    (should (equal (cool-ai-session-effort session) "low"))
    ;; From another buffer too.
    (cool-ai-dock-set-input session "")
    (with-temp-buffer
      (cl-letf (((symbol-function 'cool-ai-pick)
                 (lambda (_ choices) (nth 1 (assoc "high" choices)))))
        (let ((inhibit-message t)) (call-interactively #'cool-ai-effort))))
    (should (equal (cool-ai-session-effort session) "high"))))

(ert-deftest cool-ai-dock/all-commands ()
  "One command shows all others, in the menu or in a panel."
  (cool-ai-test-session session nil
    (cool-ai-commands)
    (should (equal (cool-ai-dock-input session) "/"))
    (should (member "/help" (cool-ai-dock-test-menu session)))
    (let ((helped nil))
      (cl-letf (((symbol-function 'cool-ai-help) (lambda () (setq helped t))))
        (cool-ai-commands))
      (should helped))
    ;; It leads to the session from elsewhere.
    (cool-ai-dock-set-input session "")
    (switch-to-buffer "a.el")
    (cool-ai-commands)
    (should (eq (window-buffer) (cool-ai-session-buffer session)))
    (should (cool-ai-dock-test-menu session))))

;;;; What was written before

(ert-deftest cool-ai-dock/history ()
  "What was written before comes back with keys, and so does the draft."
  (cool-ai-test-session session '(("." (fake-say "Right.")))
    (dolist (text '("one" "two" "one" "three\nlines"))
      (cool-ai-test-say session text))
    ;; The same text is there only once, where it was used last.
    (should (equal cool-ai-history '("three\nlines" "one" "two")))
    (cool-ai-dock-test-type "draft")
    (cl-flet ((try (keys)
                (cool-ai-test-keys keys)
                (cool-ai-dock-input session)))
      (should (equal (try "M-p") "three\nlines"))
      ;; The arrows go through the lines of it first.
      (should (equal (try "<up>") "three\nlines"))
      (should (equal (try "<up>") "one"))
      (should (equal (try "<up>") "two"))
      (should (equal (cool-ai-test-saying (cool-ai-test-keys "<up>"))
                     "Nothing before that"))
      (should (equal (try "<down>") "one"))
      (should (equal (try "M-n M-n") "draft"))
      (should (equal (cool-ai-test-saying (cool-ai-test-keys "M-n"))
                     "Nothing after that"))
      (should (equal (cool-ai-dock-input session) "draft"))
      (should (equal (try "C-u 3 M-p") "two"))
      ;; All that was written can be searched too, it goes on from there.
      (should (equal (try "M-r o n TAB RET") "one"))
      (should (equal (try "M-p") "two"))
      (should (equal (try "M-n M-n M-n") "draft"))
      (should (equal (try "M-r t w TAB RET") "two"))
      (should (equal (try "M-n M-n M-n") "draft"))
      ;; Without a choice nothing is lost.
      (should (equal (try "M-r RET") "draft")))
    (cool-ai-test-say session "four")
    ;; For a command from there no menu opens, that would take the arrows.
    (let ((cool-ai-history '("/zoom talk" "/model")))
      (cool-ai-test-keys "<up> <up>")
      (should (equal (cool-ai-dock-input session) "/model"))
      (should-not (cool-ai-dock-test-menu session))
      (cool-ai-test-keys "<down> <down>")
      (should (equal (cool-ai-dock-input session) "")))
    (let ((cool-ai-history nil))
      (should (equal (cadr (should-error (call-interactively #'cool-ai-history)
                                         :type 'user-error))
                     "You wrote nothing yet")))
    (let ((cool-ai-history-length 2))
      (cool-ai-test-say session "five")
      (should (equal cool-ai-history '("five" "four"))))
    (should (string-search "cool-ai-history"
                           (with-output-to-string
                             (require 'savehist)
                             (prin1 savehist-additional-variables))))))

;;;; Files and pictures

(ert-deftest cool-ai-dock/attach ()
  "A file goes along by its name, and a picture as it is."
  (cool-ai-test-session session '(("" (fake-say "Right.")))
    (setf (cool-ai-session-parts session) '(none))
    (let ((name (cool-ai-test-file "project/a b.txt" "text"))
          (coding-system-for-write 'no-conversion))
      (write-region "\211PNG\r\n" nil (cool-ai-test-file "home/p.PNG") nil
                    'quiet)
      (cool-ai-attach name)
      (cool-ai-attach (cool-ai-test-file "home/p.PNG"))
      (cool-ai-attach name)
      (should (equal (cool-ai-dock-test-chips session)
                     "○ buffer  ▣ a b.txt ✕  ▣ p.PNG ✕  ▣ a b.txt ✕  + file \
Ask first"))
      (cool-ai-test-button "▣ a b.txt ✕" 2)
      (cool-ai-test-say session "Look")
      (should (equal (cool-ai-dock-test-last 'user)
                     (vector (list :type "image"
                                   :source (list :type "base64"
                                                 :media_type "image/png"
                                                 :data "iVBORw0K"))
                             (list :type "text"
                                   :text "Look\n@\"a b.txt\""))))
      (should-not (cool-ai-session-attachments session))
      ;; Without a word it is enough by itself.
      (cool-ai-attach (cool-ai-test-file "project/c.txt" "text"))
      (cool-ai-test-keys "RET")
      (cool-ai-test-idle session)
      (should (equal (cool-ai-dock-test-last 'user) "@c.txt"))
      (cool-ai-attach (cool-ai-test-file "home/p.PNG"))
      (cool-ai-test-keys "RET")
      (cool-ai-test-idle session)
      (should (length= (cool-ai-dock-test-last 'user) 1))
      ;; One that is dropped here does the same.
      (require 'dnd)
      (should (eq (cool-ai-dock--drop (concat "file://" (url-encode-url name))
                                      'copy)
                  'private))
      (should (equal (plist-get (car (cool-ai-session-attachments session))
                                :file)
                     name)))))

(ert-deftest cool-ai-dock/paste ()
  "A picture in the clipboard goes along with the message."
  (cool-ai-test-session session '(("" (fake-say "Right.")))
    (should (equal (cadr (should-error (cool-ai-paste-image) :type 'user-error))
                   "There is no picture in the clipboard"))
    (let ((targets [TARGETS image/png]) (kill-ring '("text"))
          (interprogram-paste-function nil))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'gui-get-selection)
                 (lambda (_ type)
                   (if (eq type 'TARGETS) targets
                     (should (eq type 'image/png))
                     (string-to-multibyte "\211PNG\r\n")))))
        (call-interactively #'cool-ai-yank)
        (should (equal (cool-ai-session-attachments session)
                       '((:name "picture" :type "image/png" :data "iVBORw0K"))))
        ;; Text goes before a picture of it.
        (setq targets [TARGETS UTF8_STRING image/png])
        (call-interactively #'cool-ai-yank)))
    (should (equal (cool-ai-dock-input session) "text"))
    (should (length= (cool-ai-session-attachments session) 1))))

(ert-deftest cool-ai-dock/edit ()
  "A message can be written again, and what came after it goes."
  (cool-ai-test-session session '(("wait" (fake-say "Well") (fake-hang))
                                  ("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-session-send session "one" :images '(("image/png" . "QUJD")))
    (cool-ai-test-idle session)
    (cool-ai-test-say session "two")
    (cool-ai-test-button "edit")
    (should (equal (cool-ai-dock-input session) "one"))
    (should (string-prefix-p "✎ one ✕  ○ buffer  ▣ picture 1 ✕"
                             (cool-ai-dock-test-chips session)))
    ;; Nothing has changed until that is sent.
    (should (equal (cool-ai-dock-test-messages session) '("one" "two")))
    (cool-ai-test-button "✎ one ✕")
    (should (equal (cool-ai-dock-input session) ""))
    (should (string-prefix-p "○ buffer" (cool-ai-dock-test-chips session)))
    ;; What was changed by then stays there.
    (cool-ai-test-button "edit")
    (cool-ai-dock-test-type " more")
    (cool-ai-test-button "✎ one ✕")
    (should (equal (cool-ai-dock-input session) "one more"))
    (cool-ai-test-button "edit")
    (cool-ai-dock-test-type "!" "RET")
    (cool-ai-test-until (length= (cool-ai-test-got 'user) 3))
    (cool-ai-test-idle session)
    (should (equal (cool-ai-dock-test-messages session) '("one!")))
    (should (equal (cool-ai-session-answer session) "About one!"))
    (should (length= (cool-ai-dock-test-last 'user) 2))
    ;; As long as Claude is busy it can’t forget.
    (cool-ai-test-write session "wait")
    (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
    (cool-ai-test-button "edit")
    (cool-ai-dock-set-input session "other")
    (should (equal (cadr (should-error (cool-ai-send) :type 'user-error))
                   "Claude is still busy, stop it first"))
    (should (equal (cool-ai-dock-input session) "other"))))

;;;; Going around

(ert-deftest cool-ai-dock/tab ()
  "In the thread TAB shows or hides what is there, or goes to a button."
  (cool-ai-test-session session
      '(("" (fake-use "Bash" '(:command "ls -a" :description "List them")
                      "one\ntwo\nthree")
         (fake-say "There are **three**.")))
    (cool-ai-test-say session "What is here?")
    (cl-flet ((shown () (string-search "three\n" (cool-ai-test-look session))))
      (goto-char (point-min))
      (search-forward "List them")
      (should-not (shown))
      (cool-ai-test-keys "TAB")
      (should (shown))
      (search-backward "List them")
      (cool-ai-test-keys "TAB")
      (should-not (shown)))
    ;; Where there is nothing to show it goes on to the next button.
    (goto-char (point-min))
    (search-forward "There are")
    (cool-ai-test-keys "TAB")
    (should (get-text-property (point) 'cool-ai-action))
    (should (string-search "again" (buffer-substring (point) (pos-eol))))
    (let ((start (point)))
      (cool-ai-next-button)
      (should (> (point) start))
      (cool-ai-next-button -1)
      (should (= (point) start)))
    (goto-char (point-min))
    (should (equal (cadr (should-error (cool-ai-next-button -1)
                                       :type 'user-error))
                   "There is no other button"))
    ;; Letters that are typed there go to the composer.
    (cool-ai-test-keys "h i")
    (should (cool-ai-dock-in-input-p))
    (should (equal (cool-ai-dock-input session) "hi"))
    ;; S-TAB shows more or less there, and here it goes to the next mode.
    (goto-char (point-min))
    (cool-ai-test-keys "<backtab>")
    (should (= (cool-ai-session-zoom session) 3))))

(ert-deftest cool-ai-dock/messages ()
  "Keys lead from one message of the user to the next."
  (cool-ai-test-session session '(("" (fake-say "Right.")))
    (dolist (text '("one" "two" "three")) (cool-ai-test-say session text))
    (cl-flet ((here () (save-excursion (re-search-forward "[a-z]+$")
                                       (match-string-no-properties 0))))
      (cool-ai-test-keys "C-c C-p")
      (should (equal (here) "three"))
      (cool-ai-test-keys "C-c C-p C-c C-p")
      (should (equal (here) "one"))
      (should (equal (cadr (should-error (cool-ai-test-keys "C-c C-p")
                                         :type 'user-error))
                     "There is no message before this"))
      (cool-ai-test-keys "C-c C-n")
      (should (equal (here) "two"))
      (cool-ai-test-keys "C-u 2 C-c C-n")
      ;; After the last one is the composer.
      (should (cool-ai-dock-in-input-p)))))

(ert-deftest cool-ai-dock/keys ()
  "Each key in a session is for a command, and the buttons name theirs."
  (cool-ai-test-session session nil
    (let ((count 0))
      (cl-labels ((look (key binding)
                    (cond ((keymapp binding) (map-keymap #'look binding))
                          ((eq (car-safe binding) 'menu-item)
                           (should (or (commandp (nth 2 binding))
                                       (keymapp (nth 2 binding)))))
                          (t (ert-info ((format "%S" key))
                               (cl-incf count)
                               (should (commandp binding)))))))
        (map-keymap #'look cool-ai-session-mode-map)
        (map-keymap #'look cool-ai-input-map))
      (should (> count 40)))
    (goto-char (point-min))
    (should (eq (key-binding (kbd "C-c C-c")) 'cool-ai-stop-or-send))
    (goto-char (point-max))
    (should (eq (key-binding (kbd "RET")) 'cool-ai-send))
    (should (eq (key-binding (kbd "C-x C-s")) 'cool-ai-save))
    (should (eq (key-binding (kbd "C-y")) 'cool-ai-yank))
    ;; Only in an empty composer the arrows are for what was written before.
    (should (eq (key-binding (kbd "<up>")) 'cool-ai-previous-input))
    (cool-ai-dock-set-input session "one\ntwo")
    (should-not (eq (key-binding (kbd "<up>")) 'cool-ai-previous-input))
    (should (eq (key-binding (kbd "<down>")) 'cool-ai-next-input))
    (cool-ai-test-keys "C-c C-u")
    (should (equal (cool-ai-dock-input session) ""))
    (should (equal (car kill-ring) "one\ntwo"))))

;;;; The mouse

(ert-deftest cool-ai-dock/insert-code ()
  "Code of an answer goes where the user was, as far in as that is."
  (cool-ai-test-session session
      '(("" (fake-say "So:\n\n```elisp\n(foo\n (bar))\n```\n")))
    (cool-ai-test-say session "How?")
    (cl-flet ((put (text beg end &optional mark)
                (let ((home (selected-window)))
                  (with-current-buffer (window-buffer (next-window))
                    (setq-local transient-mark-mode t)
                    (erase-buffer)
                    (insert text)
                    (set-window-point (next-window) beg)
                    (goto-char beg)
                    (if mark (push-mark end t t) (deactivate-mark)))
                  (cool-ai-test-saying (cool-ai-insert-code "(foo\n  (bar))\n"))
                  (prog1 (buffer-string)
                    (should (equal (buffer-name) "a.el"))
                    (select-window home)
                    (set-buffer (window-buffer))))))
      (cool-ai-dock-test-beside "")
      (should (equal (put "(a )" 4 4) "(a (foo\n  (bar)))"))
      (should (equal (put "(a old)" 4 7 t) "(a (foo\n  (bar)))"))
      (should (equal (put "(a\n   )" 7 7) "(a\n   (foo\n     (bar))\n   )"))
      (should (equal (put "(a\n   \n b)" 7 7)
                     "(a\n   (foo\n     (bar))\n b)"))
      (with-current-buffer "a.el" (setq buffer-read-only t))
      (should-error (cool-ai-insert-code "x") :type 'buffer-read-only))))

(ert-deftest cool-ai-dock/context-menu ()
  "The right button shows what can be done with what is under the mouse."
  (cool-ai-test-session session
      '(("wait" (fake-say "Well") (fake-hang))
        ("" (fake-use "Bash" '(:command "ls") "one\ntwo")
         (fake-say "So:\n\n```elisp\n(foo)\n```\n\nThat is it.")))
    (cool-ai-test-say session "How is it?")
    (let ((kill-ring nil) (interprogram-cut-function nil) (inhibit-message t))
      (cl-labels
          ((menu (text)
             (goto-char (point-min))
             (search-forward text)
             (goto-char (match-beginning 0))
             (cool-ai-dock-context-menu
              (list 'keymap "Context Menu" '(own menu-item "Own" ignore))
              (list 'mouse-3 (list (selected-window) (point) '(0 . 0) 0 nil
                                   (point)))))
           (labels (menu) (cl-loop for item in (cdr menu)
                                   when (stringp (nth 2 (ensure-list item)))
                                   collect (nth 2 item)))
           (press (menu label)
             (let ((item (seq-find (lambda (item) (and (consp item)
                                                       (equal (nth 2 item)
                                                              label)))
                                   (cdr menu))))
               (should item)
               (should (commandp (nth 3 item)))
               (call-interactively (nth 3 item)))))
        (let ((menu (menu "How is it?")))
          (should (equal (car menu) 'keymap))
          (should (equal (seq-take (labels menu) 4)
                         '("Copy This Message" "Edit This Message"
                           "Rewind to Before This Message..."
                           "Fork from Here")))
          ;; What each buffer has comes after that.
          (should (equal (car (last (labels menu))) "Own"))
          (should-not (member "Stop Claude" (labels menu)))
          (press menu "Copy This Message")
          (should (equal (car kill-ring) "How is it?"))
          (press menu "Edit This Message")
          (should (equal (cool-ai-dock-input session) "How is it?"))
          (cool-ai-test-button "✎ How is it? ✕"))
        (let ((menu (menu "(foo)")))
          (should (equal (seq-take (labels menu) 2)
                         '("Copy This Code" "Open This Code in a Buffer")))
          (should (member "Copy This Answer" (labels menu)))
          (press menu "Copy This Code")
          (should (equal (car kill-ring) "(foo)"))
          (press menu "Open This Code in a Buffer")
          (set-buffer (window-buffer))
          (should (derived-mode-p 'emacs-lisp-mode))
          (should (equal (string-trim (buffer-string)) "(foo)"))
          (kill-buffer)
          (delete-other-windows)
          (switch-to-buffer (cool-ai-session-buffer session)))
        (should (equal (car (labels (menu "Run ls")))
                       "Show All of This Step, or Less"))
        (cool-ai-dock-test-beside "(a)"
          (should (member "Insert This Code in a.el" (labels (menu "(foo)")))))
        (should (equal (seq-take (labels (menu "1 step")) 2)
                       '("Copy the Answer" "Ask Again")))
        (cool-ai-test-write session "wait")
        (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
        (should (member "Stop Claude" (labels (menu "How is it?")))))
      ;; Elsewhere it is as it was.
      (with-temp-buffer
        (should (equal (cool-ai-dock-context-menu '(keymap "Menu") nil)
                       '(keymap "Menu")))))))

;;;; What the commands do

(ert-deftest cool-ai-dock/settings ()
  "Commands set the model, the effort and what Claude may do."
  (cool-ai-test-session session '(("" (fake-say "Right.")))
    (cl-flet ((level () (list (cool-ai-session-model session)
                              (cool-ai-session-effort session))))
      (should (equal (cool-ai-test-saying (cool-ai-cheaper))
                     "Opus, effort xhigh"))
      (should (equal (level) '("opus" "xhigh")))
      (cool-ai-test-saying (cool-ai-cheaper 10))
      (should (equal (level) '("haiku" "low")))
      (cool-ai-test-saying (cool-ai-smarter))
      (should (equal (level) '("sonnet" "medium")))
      (cool-ai-test-saying (cool-ai-smarter 99))
      (should (equal (level) '("opus" "max")))
      ;; Between two levels it goes on from the first with that model.
      (cool-ai-test-saying (cool-ai-model "sonnet") (cool-ai-effort "low")
                           (cool-ai-smarter))
      (should (equal (level) '("sonnet" "high"))))
    (should (equal (cool-ai-test-saying (cool-ai-auto))
                   "Each message picks its model now"))
    (should (equal (cool-ai-test-saying (cool-ai-auto))
                   "The model stays the same now"))
    (should-not (cool-ai-session-auto session))
    (cool-ai-plan "Make a plan")
    (cool-ai-test-until (length= (cool-ai-test-got 'user) 1))
    (cool-ai-test-idle session)
    (should (equal (cool-ai-session-permission-mode session) "plan"))
    (should (equal (cool-ai-dock-test-messages session) '("Make a plan")))
    (should (equal (cool-ai-test-saying (cool-ai-lock))
                   "Claude may only do what a rule allows now"))
    (cool-ai-test-until (equal (cool-ai-session-permission-mode session)
                               "dontAsk"))
    (should (eq (cool-ai-session-info session) 'never))
    (should (eq (cool-ai-session-code session) 'never))
    (cool-ai-mode "ask first")
    (cool-ai-test-until (equal (cool-ai-session-permission-mode session)
                               "default"))
    (should (equal (cadr (should-error (cool-ai-mode "nothing")
                                       :type 'user-error))
                   "There is no mode nothing"))))

(ert-deftest cool-ai-dock/btw ()
  "A question beside the conversation shows its answer below it."
  (cool-ai-test-session session '(("" (fake-say "Right.")))
    (cool-ai-btw "Is it?")
    (cool-ai-test-until (string-search "yes" (cool-ai-test-look session)))
    (let ((shown (cool-ai-test-look session)))
      (should (string-match-p "Is it\\?\n *Only between us: yes\\." shown)))
    (should (equal (plist-get (cool-ai-dock-test-last "side_question")
                              :question)
                   "Is it?"))
    (cool-ai-test-answers '((side_question (error "Not now"))))
    (cool-ai-test-write session "/btw And now?")
    (cool-ai-test-until (string-search "Not now" (cool-ai-test-look session)))
    (should-not (cool-ai-test-got 'user))))

(ert-deftest cool-ai-dock/copy-and-save ()
  "The last answer can be copied, and all of it written to a file."
  (cool-ai-test-session session '(("" (fake-say "It is **so**.")))
    (should (equal (cadr (should-error (cool-ai-copy) :type 'user-error))
                   "There is no answer yet"))
    (cool-ai-test-say session "How is it?")
    (let ((kill-ring nil) (interprogram-cut-function nil))
      (should (equal (cool-ai-test-saying (cool-ai-test-keys "C-c C-w"))
                     "Copied the last answer"))
      (should (equal (car kill-ring) "It is **so**."))
      ;; What is copied by hand is only text.
      (goto-char (point-min))
      (search-forward "How is it?")
      (copy-region-as-kill (match-beginning 0) (match-end 0))
      (should (equal-including-properties (car kill-ring) "How is it?")))
    (let ((file (cool-ai-test-file "project/how-is-it-.md")))
      (cool-ai-test-saying (cool-ai-test-keys "C-x C-s RET"))
      (should (equal (with-temp-buffer (insert-file-contents file)
                                       (buffer-string))
                     (cool-ai-session-text session)))
      ;; Nothing is written over without asking.
      (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
        (should-error (cool-ai-save file) :type 'file-already-exists)))))

(ert-deftest cool-ai-dock/system ()
  "What Claude is told first can be edited in a buffer of its own."
  (cool-ai-test-session session '(("" (fake-say "Right.")))
    (cool-ai-test-write session "/system")
    (set-buffer (window-buffer))
    (should (equal (buffer-name) "*cool-ai system*"))
    (insert "You are a tree.\n")
    (cool-ai-test-keys "C-c C-c")
    (set-buffer (window-buffer))
    (cool-ai-test-until (length= (cool-ai-test-starts) 2))
    (should (equal (cool-ai-test-option "--system-prompt") "You are a tree."))
    (cool-ai-test-until (eq (cool-ai-session-state session) 'idle))
    ;; Empty it stands for what claude has itself.
    (cool-ai-system)
    (should (equal (buffer-string) "You are a tree."))
    (erase-buffer)
    (cool-ai-test-keys "C-c C-c")
    (cool-ai-test-until (length= (cool-ai-test-starts) 3))
    (should-not (cool-ai-test-option "--system-prompt"))))

(ert-deftest cool-ai-dock/exit ()
  "The session ends with its buffer, a busy one only when that is meant."
  (cool-ai-test-session session '(("wait" (fake-say "Well") (fake-hang)))
    (let ((buffer (cool-ai-session-buffer session))
          (process (cool-ai-link-process (cool-ai-session-link session)))
          (asked nil))
      (cool-ai-dock-test-type "ab")
      (cool-ai-test-keys "C-b C-d")
      (should (equal (cool-ai-dock-input session) "a"))
      (cool-ai-test-keys "DEL")
      (should (equal (cool-ai-test-saying (cool-ai-test-keys "C-d"))
                     "Once more to end the session"))
      ;; Something else in between, and it doesn’t count any more.
      (cool-ai-test-saying (cool-ai-test-keys "C-l C-d"))
      (should (buffer-live-p buffer))
      (cool-ai-test-write session "wait")
      (cool-ai-test-until (equal (cool-ai-session-answer session) "Well"))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (prompt) (push prompt asked) nil)))
        (let ((noninteractive nil))
          (should-not (cool-ai-dock--may-close))))
      (should (equal asked '("Claude is still busy. End the session? ")))
      (cool-ai-test-saying (cool-ai-test-keys "C-d C-d"))
      (should-not (buffer-live-p buffer))
      (should-not (cool-ai-live-sessions))
      (cool-ai-test-until (not (process-live-p process))))))

(ert-deftest cool-ai-dock/go-on ()
  "An old conversation goes on in a session of its own, once it is chosen."
  (cool-ai-test-session session '(("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-test-say session "one")
    (let ((id (cool-ai-session-id session))
          (project (cool-ai-test-file "project/")))
      (kill-buffer)
      (setq default-directory project)
      (cool-ai-continue)
      (cool-ai-test-idle cool-ai-this-session)
      (should (equal (cool-ai-test-option "--resume") id))
      (should (equal (cool-ai-dock-test-messages cool-ai-this-session)
                     '("one")))
      ;; What is open is only shown, and one where nothing was said yet
      ;; makes room for it.
      (let ((open cool-ai-this-session))
        (cool-ai project)
        (should-not (eq cool-ai-this-session open))
        (cool-ai-dock-go-on id project)
        (should (eq cool-ai-this-session open))
        (should (equal (cool-ai-live-sessions) (list open))))
      (kill-buffer)
      ;; The menu has those that aren’t open.
      (setq default-directory project)
      (cool-ai project)
      (let ((empty (current-buffer)))
        (cool-ai-test-until (eq (cool-ai-session-state cool-ai-this-session)
                                'idle))
        (cool-ai-test-keys "/ r e s u RET")
        (should (equal (cool-ai-dock-test-menu cool-ai-this-session) '("one")))
        (cool-ai-test-keys "RET")
        (set-buffer (window-buffer))
        (should-not (buffer-live-p empty)))
      (cool-ai-test-idle cool-ai-this-session)
      (should (equal (cool-ai-session-id cool-ai-this-session) id))
      (should (equal (cool-ai-dock-test-messages cool-ai-this-session)
                     '("one")))
      ;; What is written there already would be lost, so that stays.
      (let ((before (current-buffer)))
        (cool-ai project)
        (cool-ai-dock-set-input cool-ai-this-session "Text")
        (let ((written (current-buffer)))
          (cool-ai-dock-go-on id project)
          (should (eq (current-buffer) before))
          (should (buffer-live-p written))
          (kill-buffer written)))
      (kill-buffer)
      ;; Where nothing was ever said there is nothing to go on with.
      (let ((default-directory (cool-ai-test-file "home/")))
        (dolist (command '(cool-ai-continue cool-ai-resume))
          (should (string-prefix-p
                   "There is no conversation in "
                   (cadr (should-error (call-interactively command)
                                       :type 'user-error)))))))))

(ert-deftest cool-ai-dock/fork ()
  "A conversation can go on in a second session, from now or a message on."
  (cool-ai-test-session session '(("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (dolist (text '("one" "two")) (cool-ai-test-say session text))
    (cool-ai-test-keys "C-c C-f")
    (set-buffer (window-buffer))
    (should-not (eq cool-ai-this-session session))
    (cool-ai-test-idle cool-ai-this-session)
    (should (equal (cool-ai-dock-test-messages cool-ai-this-session)
                   '("one" "two")))
    (cool-ai-show session)
    (cool-ai-test-keys "/ f o r k RET")
    (should (equal (cool-ai-dock-test-menu session) '("now" "two" "one")))
    (cool-ai-test-keys "<down> RET")
    (set-buffer (window-buffer))
    (cool-ai-test-idle cool-ai-this-session)
    (should (equal (cool-ai-dock-test-messages cool-ai-this-session) '("one")))
    (should (equal (cool-ai-dock-input cool-ai-this-session) "two"))))

(ert-deftest cool-ai-dock/simple-commands ()
  "What the menu does can be done with M-x too."
  (cool-ai-test-session session '(("" (fake-say (concat "About " fake-said))))
    (setf (cool-ai-session-parts session) '(none))
    (cool-ai-test-say session "one")
    (cool-ai-test-say session "two")
    (cool-ai-again)
    (cool-ai-test-idle session)
    (should (equal (cool-ai-dock-test-messages session) '("one" "two")))
    (cool-ai-test-until (equal (cool-ai-test-got 'user) '("one" "two" "two")))
    (cool-ai-test-idle session)
    (cool-ai-rewind (cool-ai-dock-test-block session 'user))
    (cool-ai-test-card session)
    (should (string-search "Go back to before this message?"
                           (cool-ai-test-look session)))
    (cool-ai-test-press session "No")
    (cool-ai-test-until (null (cool-ai-session-cards session)))
    (cool-ai-compact "the fish")
    (cool-ai-test-until
     (member "/compact the fish" (cool-ai-test-got 'user)))
    (cool-ai-test-idle session)
    (let ((there (cool-ai-test-file "there/")))
      (make-directory there t)
      (cool-ai-directory there)
      (cool-ai-test-until (equal (cool-ai-session-directory session) there)))
    (cool-ai-test-idle session)
    (cool-ai-clear)
    (cool-ai-test-until (null (cool-ai-dock-test-messages session)))
    (cool-ai-test-idle session)))

(ert-deftest cool-ai-dock/press ()
  "RET presses what is at point above, else it goes to the composer."
  (cool-ai-test-session session '(("" (fake-say "See https://e.org there.")))
    (cool-ai-test-say session "one")
    (let ((opened nil))
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (setq opened url))))
        (goto-char (point-min))
        (search-forward "e.org")
        (backward-char 2)
        (cool-ai-dock-press)
        (should (equal opened "https://e.org"))
        (setq opened nil)
        (search-forward "there.")
        (backward-char 2)
        (cool-ai-dock-press)
        (should-not opened)
        (should (cool-ai-dock-in-input-p))))))

(ert-deftest cool-ai-dock/gist ()
  "A chip says whether Claude goes on with the gist or all of it."
  (cool-ai-test-session session '(("" (fake-say "Right.")))
    (should (equal (cadr (should-error (cool-ai-gist) :type 'user-error))
                   "Nothing was said yet"))
    (cool-ai-test-say session "Hello")
    (cool-ai-test-context session)
    (should (equal (cool-ai-test-saying (cool-ai-gist))
                   "Claude goes on with the gist, and looks up the rest"))
    (should (string-prefix-p "◉ the gist of 24k tokens"
                             (cool-ai-dock-test-chips session)))
    (cool-ai-test-button "◉ the gist of 24k tokens")
    (should (string-prefix-p "○ the gist of 24k tokens"
                             (cool-ai-dock-test-chips session)))
    (should (equal (cool-ai-test-saying (cool-ai-gist) (cool-ai-gist))
                   (concat "Claude goes on with the gist, and looks up the rest"
                           "\nClaude goes on with the whole conversation")))))

;;;; The buffer

(ert-deftest cool-ai-dock/fit ()
  "The text stays readable in a wide window, and takes all of a small one."
  (cool-ai-test-session session nil
    (let ((cool-ai-width 40))
      (cool-ai-dock--fit)
      (should (equal (window-margins) '(20 . 20)))
      (should (= (cool-ai-session-width session) 40))
      (cool-ai-dock--fit)
      (should (equal (window-margins) '(20 . 20))))
    (let ((cool-ai-width nil))
      (cool-ai-dock--fit)
      (should (= (cool-ai-session-width session) 80))
      (should-not (car (window-margins))))
    (cool-ai-test-pause 0.3)
    (split-window-right 30)
    (cool-ai-dock--fit)
    (should (< (cool-ai-session-width session) 30))
    (cool-ai-test-pause 0.3)
    (should (< (string-width (cool-ai-dock-test-top)) 30))
    (should (cl-every (lambda (line) (< (string-width line) 32))
                      (cool-ai-dock-test-lines session)))))

(ert-deftest cool-ai-dock/mode ()
  "What other modes put into each buffer has no place in a session."
  (cool-ai-test-with nil
    (unwind-protect
        (progn
          (global-display-line-numbers-mode)
          (let ((session (cool-ai-session-start)))
            (with-current-buffer (cool-ai-session-buffer session)
              (should (derived-mode-p 'cool-ai-session-mode))
              (should-not display-line-numbers)
              (should-not (bound-and-true-p display-line-numbers-mode))
              ;; It isn’t for the user to turn it on.
              (should-not (commandp 'cool-ai-session-mode))
              (should-not buffer-read-only)
              (should (listp buffer-undo-list)))))
      (global-display-line-numbers-mode -1))))

(ert-deftest cool-ai-dock/undo ()
  "Undoing changes only what is in the composer."
  (cool-ai-test-session session '(("" (fake-say "Right.")))
    (cool-ai-dock-test-type "one two")
    (undo-boundary)
    (cool-ai-test-keys "M-DEL")
    (should (equal (cool-ai-dock-input session) "one "))
    (undo-boundary)
    (cool-ai-test-say session "Hello")
    (cool-ai-dock-test-type "three")
    (undo-boundary)
    (let ((thread (buffer-substring-no-properties
                   (point-min) (cool-ai-session-dock session))))
      (cool-ai-test-keys "C-c C-u")
      (undo-boundary)
      (should (equal (cool-ai-dock-input session) ""))
      (cool-ai-test-keys "C-/")
      (should (equal (cool-ai-dock-input session) "three"))
      (ignore-errors (cool-ai-test-keys "C-/ C-/ C-/ C-/ C-/ C-/"))
      (should (equal (buffer-substring-no-properties
                      (point-min) (cool-ai-session-dock session))
                     thread)))))

(ert-deftest cool-ai-dock/evil-delete ()
  "With Evil what is deleted in the composer ends at its start."
  (cool-ai-test-session session nil
    (cool-ai-dock-test-type "one")
    (let ((start (marker-position (cool-ai-session-input session))) (seen nil))
      (cool-ai-dock--evil-delete
       (lambda (beg end type) (setq seen (list (point-min) beg end type)))
       start (point-max) 'line)
      (should (equal seen (list start start (point-max) 'line)))
      (cool-ai-dock--evil-delete
       (lambda (&rest _) (setq seen (point-min))) (point-min) (point-max))
      (should (= seen (point-min))))))

(provide 'cool-ai-dock-tests)
;;; cool-ai-dock-tests.el ends here
