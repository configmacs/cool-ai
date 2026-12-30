;;; cool-ai-dock.el --- The composer and commands  -*- lexical-binding: t; -*-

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

;; What is around the thread of a session: the line at the top, the dock, the
;; composer with its menu, the mode with its keys, and the commands.
;;
;; The composer is the end of the buffer. It is plain text that can be edited in
;; any way Emacs knows. What is typed first decides what it is:
;;
;;   /name   a command, of Emacs or of claude, with a menu to choose from
;;   //name  a command of claude, also when Emacs has one of that name
;;   !name   a command for a shell, Claude sees what it gives
;;   @name   anywhere in the text, a file or buffer to look at
;;
;; While a card asks for a decision, what is written answers the card.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cool-ai-look)
(require 'cool-ai-markdown)
(require 'cool-ai-emacs)
(require 'cool-ai-steps)
(require 'cool-ai-thread)
(require 'cool-ai-session)
(require 'cool-ai-cards)

(declare-function cool-ai-settings "cool-ai-panels")
(declare-function cool-ai-help "cool-ai-panels")
(declare-function cool-ai-usage "cool-ai-panels")
(declare-function cool-ai-sessions "cool-ai-panels")
(declare-function cool-ai-changes "cool-ai-panels")
(declare-function cool-ai-tasks "cool-ai-panels")
(declare-function cool-ai-rules "cool-ai-panels")
(declare-function cool-ai-servers "cool-ai-panels")
(declare-function cool-ai-memory "cool-ai-panels")
(declare-function cool-ai-skills "cool-ai-panels")
(declare-function cool-ai-hooks "cool-ai-panels")
(declare-function cool-ai-panel-task-output "cool-ai-panels")
(declare-function evil-define-key* "ext:evil-core")
(declare-function evil-insert-state "ext:evil-states")
(defvar evil-insert-state-modes)
(defvar savehist-additional-variables)

;;;; Options

(defcustom cool-ai-display-action '(display-buffer-same-window)
  "How the buffer of a session is shown, as for ‘display-buffer’."
  :type 'sexp
  :group 'cool-ai)

(defcustom cool-ai-menu-lines 8
  "How many lines the menu above the composer has at most."
  :type 'natnum
  :group 'cool-ai)

(defcustom cool-ai-history-length 300
  "How many of the messages you wrote are kept to be used again."
  :type 'natnum
  :group 'cool-ai)

(defvar cool-ai-history nil
  "What the user wrote in sessions, the last one first.")

;;;; The line at the top

(defun cool-ai-dock--percent (fraction)
  "Return FRACTION as percent, fit for the line at the top."
  (format "%d%%%%" (round (* 100 fraction))))

(defun cool-ai-dock-state-face (session)
  "Return the face that shows how SESSION is."
  (cond ((cool-ai-session-cards session) 'cool-ai-warn)
        (t (pcase (cool-ai-session-state session)
             ('ended 'cool-ai-bad) ('idle 'cool-ai-good) (_ 'cool-ai-accent)))))

(defun cool-ai-dock-state-dot (session)
  "Return a dot that shows how SESSION is."
  (let ((face (cool-ai-dock-state-face session)))
    (propertize (if (cool-ai-session-cards session) "◆" "●") 'face
                (if (or (memq (cool-ai-session-state session) '(busy starting))
                        (cool-ai-session-cards session))
                    (cool-ai-look-pulse face)
                  face)
                'help-echo
                (cond ((cool-ai-session-cards session) "Claude waits for you")
                      (t (pcase (cool-ai-session-state session)
                           ('busy "Claude works") ('idle "Claude is ready")
                           ('starting "Claude starts")
                           (_ "Claude ended")))))))

(defun cool-ai-dock--permission (setting)
  "Return the sign for SETTING, one of always, ask and never."
  (pcase setting
    ('always (propertize "●" 'face 'cool-ai-good))
    ('ask (propertize "◐" 'face 'cool-ai-warn))
    (_ (propertize "○" 'face 'cool-ai-dim))))

(defun cool-ai-dock--segments (session)
  "Return what the line at the top says of SESSION, at its right.
That is a list of (IMPORTANCE . TEXT). The least important are left
out when there is no room."
  (let ((used (cool-ai-session-context session))
        (room (cool-ai-memory-room session))
        (limit (cdr (assoc "five_hour" (cool-ai-session-limits session))))
        (week (cdr (assoc "seven_day" (cool-ai-session-limits session))))
        (cost (+ (cool-ai-session-cost session)
                 (cool-ai-session-cost-before session))))
    (delq
     nil
     (list
      (when (cool-ai-session-get session :below)
        (cons 1 (cool-ai-link-text "↓ go to the end" #'cool-ai-thread-goto-input
                                   "There is more below" 'cool-ai-accent)))
      (cons 2 (cool-ai-link-text
               (concat (if (cool-ai-session-auto session) "AUTO " "")
                       (cool-ai-session-model-name session))
               (lambda () (call-interactively #'cool-ai-model))
               "The model, click to change it" 'cool-ai-strong))
      (cons 3 (cool-ai-link-text
               (cool-ai-session-effort-name session)
               (lambda () (call-interactively #'cool-ai-effort))
               "The effort, click to change it"))
      (cons 4 (concat
               (cool-ai-link-text
                (concat (propertize "look " 'face 'cool-ai-dim)
                        (cool-ai-dock--permission (cool-ai-session-info
                                                   session)))
                (lambda () (call-interactively #'cool-ai-emacs-info))
                (format "May Claude look at Emacs? %s. Click to change it"
                        (capitalize (symbol-name (cool-ai-session-info
                                                  session)))))
               " "
               (cool-ai-link-text
                (concat (propertize "run " 'face 'cool-ai-dim)
                        (cool-ai-dock--permission (cool-ai-session-code
                                                   session)))
                (lambda () (call-interactively #'cool-ai-emacs-code))
                (format "May Claude run Lisp in Emacs? %s. Click to change it"
                        (capitalize (symbol-name (cool-ai-session-code
                                                  session)))))))
      (when (and used room (> room 0))
        (cons 3 (cool-ai-link-text
                 (concat (cool-ai-look-gauge (min 1.0 (/ used (float room))) 8)
                         " " (cool-ai-format-count used))
                 (lambda () (cool-ai-usage))
                 (format "Claude carries %s tokens along, and reads them again \
with each step.\nFrom %s on it sums up the older part. It can look up all of \
it in Emacs.\nClick for more, or to make it less"
                         (cool-ai-format-count used)
                         (cool-ai-format-count room)))))
      (when-let* ((fraction (plist-get limit :used)))
        (cons (if (> fraction 0.7) 2 6)
              (cool-ai-link-text
               (concat (propertize "5h " 'face 'cool-ai-dim)
                       (propertize (cool-ai-dock--percent fraction) 'face
                                   (cond ((< fraction 0.7) 'cool-ai-dim)
                                         ((< fraction 0.9) 'cool-ai-warn)
                                         (t 'cool-ai-bad))))
               (lambda () (cool-ai-usage))
               (concat "Used of the 5 hours of your plan"
                       (when-let* ((time (plist-get limit :resets)))
                         (format-time-string ", anew at %H:%M" time))
                       (when-let* ((week (plist-get week :used)))
                         (format "\nUsed of the week: %d%%"
                                 (round (* 100 week))))))))
      (when (> cost 0)
        (cons 7 (cool-ai-link-text (cool-ai-format-cost cost)
                                   (lambda () (cool-ai-usage))
                                   "What it would cost without a plan"
                                   'cool-ai-dim)))
      (cons 5 (cool-ai-link-text "settings" (lambda () (cool-ai-settings))
                                 "All settings" 'cool-ai-dim))
      (cons 5 (cool-ai-link-text "help" (lambda () (cool-ai-help))
                                 "Keys and commands" 'cool-ai-dim))))))

(defun cool-ai-dock--header ()
  "Return the line at the top of the session in this buffer."
  (if-let* ((session cool-ai-this-session))
      (let* ((width (window-body-width))
             (segments (cool-ai-dock--segments session))
             (gap "   ")
             (size (lambda ()
                     (cl-loop for (_ . text) in segments
                              sum (+ 3 (string-width
                                        (string-replace "%%" "%" text))))))
             (title (cool-ai-session-label session))
             (room (min 26 (string-width title))))
        (while (and segments (> (funcall size) (- width room 8)))
          (setq segments (delq (car (last (sort (copy-sequence segments)
                                                :key #'car)))
                               segments)))
        (let* ((right (concat (mapconcat #'cdr segments gap) "  "))
               (left (truncate-string-to-width
                      title (max 8 (- width (funcall size) 7)) nil nil "…")))
          (concat
           ;; In line with the text, which may be in the middle.
           (propertize " " 'display '(space :align-to left))
           " " (cool-ai-dock-state-dot session) " "
           (cool-ai-link-text (string-replace "%" "%%" left)
                              (lambda () (call-interactively #'cool-ai-rename))
                              (concat title "\n"
                                      (abbreviate-file-name
                                       (cool-ai-session-directory session))
                                      "\nClick to rename it")
                              'cool-ai-strong)
           (propertize
            " " 'display
            `(space :align-to
                    (- right ,(if (display-graphic-p)
                                  (list (string-pixel-width
                                         (string-replace "%%" "%" right)))
                                (string-width
                                 (string-replace "%%" "%" right))))))
           right)))
    ""))

;;;; The dock

(defun cool-ai-dock--lines (text)
  "Return TEXT with the room for the rail at its left."
  (cool-ai--indented text cool-ai-thread--gap cool-ai-thread--gap))

(defun cool-ai-dock--signed (sign face text)
  "Return TEXT, a line, with SIGN in FACE at its left."
  (cool-ai--indented text (cool-ai-thread-rail sign face)
                     cool-ai-thread--gap))

(defun cool-ai-dock--todos (session)
  "Return the checklist of SESSION, or nil if there is nothing left to do."
  (let* ((items (cool-ai-session-todos session))
         (done (seq-count (lambda (item)
                            (equal (cool-ai-get item :status) "completed"))
                          items))
         (open (cool-ai-session-todos-open session)))
    (when (and items (< done (length items)))
      (concat
       (cool-ai-dock--signed
        (if open "▾" "▸") 'cool-ai-dim
        (cool-ai-thread-clickable
         (concat (propertize "Plan" 'face 'cool-ai-strong) "  "
                 (cool-ai-look-gauge (/ done (float (length items))) 10
                                     'cool-ai-good)
                 (propertize (format " %d of %d" done (length items))
                             'face 'cool-ai-dim)
                 "\n")
         (lambda ()
           (setf (cool-ai-session-todos-open session) (not open))
           (cool-ai-thread-touch session)
           (cool-ai-thread-flush session))
         "Show or hide the plan"))
       (when open
         (cool-ai-dock--lines (concat (cool-ai-todo-text items) "\n")))))))

(defun cool-ai-dock--tasks (session)
  "Return what runs beside in SESSION, or nil."
  (when-let* ((tasks (cool-ai-session-tasks session)))
    (mapconcat
     (pcase-lambda (`(,id . ,task))
       (let* ((right (concat
                      (cool-ai-link-text
                       "output" (lambda ()
                                  (cool-ai-panel-task-output session id))
                       "Show what it wrote" 'cool-ai-dim)
                      "  "
                      (cool-ai-link-text
                       "stop" (lambda ()
                                (cool-ai-session-request
                                 session (list :subtype "stop_task"
                                               :task_id id)))
                       "Stop it" 'cool-ai-dim)
                      " ")))
         (cool-ai-dock--signed
          "●" 'cool-ai-accent
          (concat (propertize "Runs beside" 'face 'cool-ai-dim) "  "
                  (cool-ai-one-line (or (plist-get task :text) id)
                                    (- (cool-ai-thread--columns session) 38))
                  (propertize
                   (concat "  " (cool-ai-format-time
                                 ;; Whole seconds, it isn’t drawn more often.
                                 (floor (- (float-time)
                                           (plist-get task :started)))))
                   'face 'cool-ai-dim)
                  (cool-ai-look-right right) "\n"))))
     tasks)))

(defun cool-ai-dock--queue (session)
  "Return the messages in line in SESSION, or nil."
  (when-let* ((queue (cool-ai-session-queue session)))
    (mapconcat
     (lambda (entry)
       (let ((right
              (concat
               (cool-ai-link-text "now" (lambda ()
                                          (cool-ai-session-send-queued
                                           session entry))
                                  "Stop what runs, and give it this"
                                  'cool-ai-dim)
               "  "
               (cool-ai-link-text "edit" (lambda ()
                                           (cool-ai-session-unqueue
                                            session entry t))
                                  "Take it back to change it" 'cool-ai-dim)
               "  "
               (cool-ai-link-text "remove" (lambda ()
                                             (cool-ai-session-unqueue
                                              session entry))
                                  "Forget it" 'cool-ai-dim)
               " ")))
         (cool-ai-dock--signed
          "◌" 'cool-ai-user
          (concat (propertize "Next" 'face 'cool-ai-dim) " "
                  (cool-ai-one-line (plist-get entry :text)
                                    (- (cool-ai-thread--columns session) 30))
                  (cool-ai-look-right right) "\n"))))
     queue)))

(defun cool-ai-dock--status (session)
  "Return the line that says what SESSION does, or nil if nothing."
  (when (memq (cool-ai-session-state session) '(busy starting))
    (let* ((turn (cool-ai-session-turn session))
           (starting (eq (cool-ai-session-state session) 'starting))
           (waits (cool-ai-session-cards session))
           (seconds (- (float-time) (or (plist-get turn :started)
                                        (float-time))))
           (tokens (or (plist-get turn :tokens) 0))
           (face (if waits 'cool-ai-warn 'cool-ai-accent))
           (right (if starting ""
                    (concat (cool-ai-link-text "stop" (lambda ()
                                                        (cool-ai-session-stop
                                                         session))
                                               "Stop it (C-c C-c)" 'cool-ai-dim)
                            " "))))
      (cool-ai--indented
       (concat (propertize "●" 'face face 'cool-ai-pulse face) "  "
               (propertize (cond (starting "Starting Claude")
                                 (waits "Waiting for you")
                                 (t (or (cool-ai-session-activity session)
                                        "Working")))
                           'face face)
               (unless starting
                 (propertize
                  (concat "  " (cool-ai-format-time (floor seconds))
                          (if (> tokens 0)
                              (concat "  " (cool-ai-plural tokens "token"))
                            ""))
                  'face 'cool-ai-dim))
               (cool-ai-look-right right) "\n")
       " " cool-ai-thread--gap))))

(defconst cool-ai-dock--parts
  '((buffer "buffer" "the buffer you are in, and the lines around point")
    (region "region" "the text you selected")
    (problems "problems" "the errors and warnings there")
    (windows "screen" "what else is on the screen"))
  "The parts of the context, as (PART NAME HELP).")

(defun cool-ai-dock--chips (session)
  "Return the chips of SESSION, for all that goes with the next message."
  (let* ((on (cool-ai-session-parts session))
         (labels (cool-ai-session-get session :labels))
         (edited (cool-ai-dock--edited session))
         (chips nil))
    (when edited
      (push (cool-ai-link-text
             (concat "✎ " (truncate-string-to-width
                           (cool-ai-one-line (cool-ai-block-get edited :text))
                           24 nil nil "…")
                     " ✕")
             (lambda ()
               (when (equal (cool-ai-dock-input session)
                            (cool-ai-block-get edited :text))
                 (cool-ai-dock-set-input session ""))
               (cool-ai-session-put session :edited nil)
               (cool-ai-thread-touch session))
             "What you send takes the place of this message, and Claude
forgets what came after it. Click to leave it as it is"
             'cool-ai-chip-on)
            chips))
    (when-let* ((light (cool-ai-memory-light session)))
      (push (cool-ai-link-text
             (concat (if (eq light 'yes) "◉ " "○ ")
                     (cool-ai-memory-gist-label
                      (or (cool-ai-session-context session) 0)))
             (lambda () (cool-ai-dock--switch-gist session))
             (concat (if (cool-ai-memory-cold-p session)
                         "It was a while ago, so Claude has to read all of \
the conversation again.\n"
                       "")
                     "With the gist it reads much less, and looks up the rest \
when it needs it.\nClick to go on with "
                     (if (eq light 'yes) "all of it" "the gist"))
             (if (eq light 'yes) 'cool-ai-chip-on 'cool-ai-chip))
            chips))
    (pcase-dolist (`(,part ,name ,help) cool-ai-dock--parts)
      (let ((label (cdr (assq part labels)))
            (active (memq part on)))
        (when (or label (eq part 'buffer))
          (push (cool-ai-link-text
                 (concat (if active "◉ " "○ ") (or label name))
                 (lambda () (cool-ai-dock-toggle-part session part))
                 (format "%s %s. Click to change that"
                         (if active "Claude is told" "Claude isn’t told") help)
                 (if active 'cool-ai-chip-on 'cool-ai-chip))
                chips))))
    (dolist (attachment (cool-ai-session-attachments session))
      (push (cool-ai-link-text
             (concat "▣ " (plist-get attachment :name) " ✕")
             (lambda ()
               (setf (cool-ai-session-attachments session)
                     (delq attachment (cool-ai-session-attachments session)))
               (cool-ai-thread-touch session))
             "Click to take it out" 'cool-ai-chip-on)
            chips))
    (push (cool-ai-link-text "+ file" #'cool-ai-dock--name-file
                             "Name a file in the message, a picture too"
                             'cool-ai-dim)
          chips)
    (string-join (nreverse chips) "  ")))

(defun cool-ai-dock--switch-gist (session)
  "Go on with the gist of SESSION, or with all of it if it would do that."
  (cool-ai-session-put session :gist
                       (if (eq (cool-ai-memory-light session) 'yes) 'no 'yes))
  (cool-ai-thread-touch session))

(defun cool-ai-dock--name-file ()
  "Start to name a file in the composer, that opens the list of files."
  (cool-ai-thread-goto-input)
  (unless (or (= (point) (cool-ai-session-input cool-ai-this-session))
              (memq (char-before) '(?\s ?\n)))
    (insert " "))
  (insert "@")
  (cool-ai-dock-refresh))

(defun cool-ai-dock--edited (session)
  "Return the message of SESSION that the next one replaces, or nil."
  (when-let* ((block (cool-ai-session-get session :edited))
              ;; It may be gone by now.
              ((marker-position (cool-ai-block-marker block))))
    block))

(defun cool-ai-dock-put-back (session text images)
  "Put TEXT and IMAGES, a message of the user, in the composer of SESSION."
  (setf (cool-ai-session-attachments session)
        (cl-loop for (type . data) in images
                 for number from 1
                 collect (list :name (format "picture %d" number)
                               :type type :data data)))
  (cool-ai-thread-touch session)
  (cool-ai-dock-set-input session text))

(defun cool-ai-dock-edit (session block)
  "Write BLOCK, a message of the user in SESSION, again.
Nothing changes until that is sent."
  (cool-ai-session-put session :edited block)
  (cool-ai-dock-put-back session (cool-ai-block-get block :text)
                         (cool-ai-block-get block :images))
  (cool-ai-in-session session (cool-ai-thread-goto-input)))

(defun cool-ai-dock-toggle-part (session part)
  "Have PART of what is known of Emacs go along in SESSION, or not."
  (let ((parts (delq 'none (copy-sequence (cool-ai-session-parts session)))))
    (setf (cool-ai-session-parts session)
          (or (if (memq part parts) (delq part parts) (cons part parts))
              '(none))
          (cool-ai-session-last-context session)
          (assq-delete-all part (cool-ai-session-last-context session)))
    (cool-ai-dock-look-around session)
    (cool-ai-thread-touch session)))

(defun cool-ai-dock-look-around (session)
  "Find out what would go along with a message in SESSION now."
  (let ((labels (mapcar (lambda (part) (cons (car part) (nth 1 part)))
                        (cool-ai-emacs-context
                         (list 'buffer 'region 'problems
                               (if (memq 'windows (cool-ai-session-parts
                                                   session))
                                   'windows 'none)))))
        ;; That changes with the time.
        (light (cool-ai-memory-light session)))
    (unless (and (equal labels (cool-ai-session-get session :labels))
                 (eq light (cool-ai-session-get session :light)))
      (cool-ai-session-put session :labels labels :light light)
      (cool-ai-thread-touch session))))

(defvar cool-ai-dock--watcher nil
  "The timer that looks where the user is.")

(defun cool-ai-dock--watch ()
  "Keep the chips of the sessions on the screen right.
Without any session there is nothing to watch, so it stops."
  (if-let* ((sessions (cool-ai-live-sessions)))
      (dolist (session sessions)
        (when (get-buffer-window (cool-ai-session-buffer session) 'visible)
          (with-demoted-errors "cool-ai: %S"
            (cool-ai-dock-look-around session))))
    (when cool-ai-dock--watcher
      (cancel-timer cool-ai-dock--watcher)
      (setq cool-ai-dock--watcher nil))))

(defun cool-ai-dock--text (session)
  "Return the text for the dock of SESSION."
  (let* ((cards (cool-ai-card-texts session))
         (parts (delq nil (list (cool-ai-dock--todos session)
                                (let ((lines (concat
                                              (cool-ai-dock--tasks session)
                                              (cool-ai-dock--queue session)
                                              (cool-ai-dock--status session))))
                                  (unless (string-empty-p lines) lines)))))
         (mode (or (cool-ai-session-permission-mode session) "default"))
         (blank (propertize "\n" 'line-prefix cool-ai-thread--gap))
         (right (concat
                 (cool-ai-link-text
                  (cool-ai-mode-label mode)
                  (lambda () (call-interactively #'cool-ai-mode))
                  (concat (nth 2 (assoc mode cool-ai-modes))
                          ".\nClick to change that, or press S-TAB")
                  (or (nth 3 (assoc mode cool-ai-modes)) 'cool-ai-dim))
                 " ")))
    (concat
     blank
     (mapconcat (lambda (card) (concat card blank)) cards)
     (mapconcat (lambda (part) (concat part blank)) parts)
     (propertize (concat (cool-ai-look-rule
                          (if (or (cool-ai-session-cards session)
                                  (not (eq (cool-ai-session-state session)
                                           'idle)))
                              (cool-ai-dock-state-face session)
                            'cool-ai-faint)
                          t)
                         "\n")
                 'line-prefix "" 'line-height t)
     (cool-ai-dock--lines (concat (cool-ai-dock--chips session)
                                  (cool-ai-look-right right) "\n"))
     (cool-ai-dock--menu-text session))))

;;;; The composer

(defun cool-ai-dock--when-menu (command)
  "Return a binding for COMMAND that only holds while the menu is open."
  `(menu-item "" ,command
              :filter ,(lambda (command) (and (cool-ai-dock-menu-p) command))))

(defvar cool-ai-input-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'cool-ai-send)
    (define-key map (kbd "TAB") #'cool-ai-tab)
    (define-key map (kbd "<backtab>") #'cool-ai-backtab)
    (define-key map (kbd "S-<return>") #'cool-ai-newline)
    (define-key map (kbd "M-RET") #'cool-ai-newline)
    (define-key map (kbd "C-<return>") #'cool-ai-send-now)
    (dolist (key '("<down>" "C-n" "M-n"))
      (define-key map (kbd key)
                  (cool-ai-dock--when-menu #'cool-ai-dock-menu-next)))
    (dolist (key '("<up>" "C-p" "M-p"))
      (define-key map (kbd key)
                  (cool-ai-dock--when-menu #'cool-ai-dock-menu-previous)))
    (dolist (key '("C-g" "<escape>"))
      (define-key map (kbd key)
                  (cool-ai-dock--when-menu #'cool-ai-dock-menu-close)))
    map)
  "Keys in the composer that go before all others.")

(defun cool-ai-dock-input (session)
  "Return what is in the composer of SESSION."
  (cool-ai-in-session session
    (buffer-substring-no-properties (cool-ai-session-input session)
                                    (point-max))))

(defun cool-ai-dock-set-input (session text)
  "Put TEXT in the composer of SESSION, in place of what is there."
  (cool-ai-in-session session
    (cool-ai-thread-flush session)
    (goto-char (cool-ai-session-input session))
    (delete-region (point) (point-max))
    (insert text)
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (set-window-point window (point-max)))
    ;; An open menu was for what was there before.
    (cool-ai-session-put session :menu-text nil)
    (cool-ai-dock--menu-open session nil nil nil)
    (cool-ai-dock--decorate)
    (when-let* ((window (get-buffer-window)))
      (cool-ai-thread-show-end window))))

(defun cool-ai-dock-in-input-p ()
  "Return non-nil if point is in the composer."
  (and cool-ai-this-session
       (>= (point) (cool-ai-session-input cool-ai-this-session))))

(defun cool-ai-dock--placeholder (session)
  "Return what the empty composer of SESSION says."
  (cond
   ((cool-ai-session-cards session)
    (cool-ai-card-placeholder session))
   ((eq (cool-ai-session-state session) 'ended)
    "Claude ended. Write on, and it comes back")
   ((cool-ai-session-suggestion session)
    (concat (cool-ai-session-suggestion session) "   TAB"))
   ((cool-ai-session-busy-p session) "Say more while Claude works")
   ((cool-ai-session-get session :talked) "Go on")
   ((cool-ai-session-get session :invites))
   (t "What shall we do?   / commands   @ files   ! shell")))

(defun cool-ai-dock--decorate ()
  "Draw what is around the text in the composer of this buffer."
  (when-let* ((session cool-ai-this-session)
              (overlay (cool-ai-session-overlay session)))
    (let* ((start (marker-position (cool-ai-session-input session)))
           (empty (= start (point-max)))
           (prefix (cool-ai-thread-card-prefix 'cool-ai-accent
                                               'cool-ai-user-text))
           (text (concat
                  (if empty
                      (concat (propertize (cool-ai-dock--placeholder session)
                                          'face 'cool-ai-faint)
                              " ")
                    " ")
                  (propertize " " 'display '(space :align-to right)))))
      (unless (= (overlay-start overlay) start)
        (move-overlay overlay start (point-max)))
      (add-face-text-property 0 (length text) 'cool-ai-user-text t text)
      (put-text-property 0 1 'cursor t text)
      (overlay-put overlay 'line-prefix prefix)
      (overlay-put overlay 'wrap-prefix prefix)
      ;; A last line with nothing in it has no character for the prefix.
      (overlay-put overlay 'after-string
                   (if (or empty (eq (char-before (point-max)) ?\n))
                       (concat prefix text)
                     text)))))

(defun cool-ai-dock-setup (session &optional head)
  "Prepare this buffer for SESSION, with HEAD at the top of it."
  (setq cool-ai-this-session session)
  (setf (cool-ai-session-dock session) (copy-marker (point-min) t)
        (cool-ai-session-input session) (copy-marker (point-min))
        (cool-ai-session-dock-function session) #'cool-ai-dock--text
        (cool-ai-session-width session) (cool-ai-dock--width))
  (let ((overlay (make-overlay (point-max) (point-max) nil nil t)))
    (overlay-put overlay 'face 'cool-ai-user-text)
    (overlay-put overlay 'keymap cool-ai-input-map)
    (setf (cool-ai-session-overlay session) overlay))
  (cool-ai-thread-flush session)
  (setq buffer-undo-list nil)
  (cool-ai-thread-add
   session (cool-ai-block-make
            :kind 'head :data
            (list :text (if head (cool-ai-dock--lines
                                  (concat "\n" (string-trim head) "\n"))
                          #'cool-ai-dock--head))))
  (cool-ai-thread-flush session)
  (cool-ai-dock--decorate)
  (goto-char (point-max))
  (unless cool-ai-dock--watcher
    (setq cool-ai-dock--watcher
          (run-with-idle-timer 0.3 t #'cool-ai-dock--watch))))

(defface cool-ai-title '((t :inherit cool-ai-accent :height 1.7 :weight bold))
  "Face for the name at the top of a new session."
  :group 'cool-ai-faces)

(defun cool-ai-dock--head (session)
  "Return what is at the top of SESSION when it is new."
  (let ((directory (cool-ai-session-directory session))
        (columns (cool-ai-thread--columns session)))
    (cool-ai-dock--lines
     (concat
      "\n" (propertize "Claude" 'face 'cool-ai-title) "\n"
      (propertize "in " 'face 'cool-ai-dim)
      (cool-ai-link-text (cool-ai-look-path directory (- columns 3))
                         (lambda () (call-interactively #'cool-ai-directory))
                         "Click to work in another directory")
      "\n" (propertize cool-ai-look-alpha 'face 'cool-ai-warn) "\n"
      (when-let* ((old (cool-ai-session-get session :old)))
        (concat
         "\n" (propertize "Go on with\n" 'face 'cool-ai-dim)
         (mapconcat
          (pcase-lambda (`(,id ,title ,time))
            (concat (cool-ai-link-text
                     (cool-ai-one-line title (max 20 (min 70 (- columns 14))))
                     (lambda () (cool-ai-resume id))
                     "Go on with this conversation" 'cool-ai-button)
                    (propertize (concat "  " (cool-ai-format-ago time) "\n")
                                'face 'cool-ai-dim)))
          old)
         (cool-ai-link-text "All of them" (lambda () (cool-ai-sessions)) nil
                            'cool-ai-dim)
         "\n"))))))

(defun cool-ai-dock-show-old (session)
  "Show the last conversations where SESSION works at its top."
  (cool-ai-in-session session
    (let ((head (cool-ai-session-first session)) (found nil))
      (when (and head (eq (cool-ai-block-kind head) 'head)
                 (null (cool-ai-block-next head)))
        (dolist (entry (seq-take (cool-ai-transcripts
                                  (cool-ai-session-directory session))
                                 12))
          (when (length< found 4)
            (when-let* ((title (or (cool-ai-transcript-title (car entry))
                                   (cool-ai-transcript-first (car entry)))))
              (push (list (file-name-base (car entry)) title (nth 1 entry))
                    found))))
        (when found
          (cool-ai-session-put session :old (nreverse found))
          (cool-ai-thread-touch session head))))))

;;;; The menu above the composer

(defvar cool-ai-commands
  '(("help" cool-ai-help "Keys and commands")
    ("settings" cool-ai-settings "All settings")
    ("config" cool-ai-settings nil)
    ("model" cool-ai-model "Which model answers" "[model]" cool-ai-dock--models)
    ("effort" cool-ai-effort "How hard it thinks" "[effort]"
     cool-ai-dock--efforts)
    ("auto" cool-ai-auto "Let each message pick its model")
    ("mode" cool-ai-mode "What Claude may do without asking" "[mode]"
     cool-ai-dock--modes)
    ("plan" cool-ai-plan "Look first and make a plan" "[what to plan]")
    ("rules" cool-ai-rules "What is allowed, asked about and denied")
    ("permissions" cool-ai-rules nil)
    ("look" cool-ai-emacs-info "May Claude look at Emacs?" "[always|ask|never]"
     cool-ai-dock--info-choices)
    ("run" cool-ai-emacs-code "May Claude run Lisp in Emacs?"
     "[always|ask|never]" cool-ai-dock--code-choices)
    ("tell" cool-ai-context "What of Emacs goes along with a message" "[what]"
     cool-ai-dock--part-choices)
    ("context" cool-ai-usage "What fills the conversation, and the plan")
    ("usage" cool-ai-usage nil)
    ("cost" cool-ai-usage nil)
    ("status" cool-ai-usage nil)
    ("btw" cool-ai-btw "Ask something beside the conversation" "[question]")
    ("rewind" cool-ai-rewind "Go back to before a message" "[message]"
     cool-ai-dock--messages)
    ("undo" cool-ai-rewind nil)
    ("fork" cool-ai-fork "Go on in a second session" "[from where]"
     cool-ai-dock--forks)
    ("branch" cool-ai-fork nil)
    ("retry" cool-ai-again "Ask the last message again")
    ("changes" cool-ai-changes "What Claude edited, with a diff")
    ("diff" cool-ai-changes nil)
    ("tasks" cool-ai-tasks "What runs beside")
    ("bashes" cool-ai-tasks nil)
    ("sessions" cool-ai-sessions "Open and old conversations")
    ("resume" cool-ai-resume "Go on with an old conversation" "[which]"
     cool-ai-dock--old)
    ("continue" cool-ai-continue "Go on with the last conversation here")
    ("new" cool-ai "Start another session")
    ("clear" cool-ai-clear "Start a new conversation here")
    ("gist" cool-ai-gist "Go on with the gist, that takes fewer tokens")
    ("reset" cool-ai-clear nil)
    ("rename" cool-ai-rename "Give the session a title" "[title]")
    ("copy" cool-ai-copy "Copy the last answer")
    ("save" cool-ai-save "Write the conversation to a file" "[file]")
    ("export" cool-ai-save nil)
    ("cd" cool-ai-directory "Work in another directory" "[directory]")
    ("add-dir" cool-ai-add-directory "Work in one more directory" "[directory]")
    ("attach" cool-ai-attach "Add a file or picture" "[file]")
    ("system" cool-ai-system "What Claude is told first")
    ("mcp" cool-ai-servers "Servers that give Claude more tools")
    ("memory" cool-ai-memory "What Claude always knows")
    ("skills" cool-ai-skills "What Claude knows how to do")
    ("agents" cool-ai-skills nil)
    ("hooks" cool-ai-hooks "What runs along with Claude")
    ("zoom" cool-ai-zoom "Show more or less" "[how much]" cool-ai-dock--zooms)
    ("login" cool-ai-login "Log in to Claude")
    ("exit" cool-ai-exit "End the session")
    ("quit" cool-ai-exit nil))
  "The commands that Emacs has for the composer.
Each is (NAME FUNCTION HELP [ARGUMENT [CHOICES]]). FUNCTION is called
with the text after the name, or as a command without any. Those
without HELP aren’t in the menu, they are other names. CHOICES is a
function that returns the possible arguments, as (LABEL VALUE HELP
CURRENT). FUNCTION is called with the VALUE then.")

(defun cool-ai-dock--entry (name)
  "Return the entry of the command NAME, the main one for another name."
  (let ((entry (assoc name cool-ai-commands)))
    (or (and entry (null (nth 2 entry))
             (seq-find (lambda (other) (and (nth 2 other)
                                            (eq (nth 1 other) (nth 1 entry))))
                       cool-ai-commands))
        entry)))

(defun cool-ai-dock--models ()
  "Return the models as choices."
  (let* ((session (cool-ai-current t))
         (now (or (cool-ai-session-model session) "default")))
    (append
     (mapcar (lambda (model)
               (let ((value (cool-ai-get model :value)))
                 (list (if (equal value "default") "usual" value) value
                       (cool-ai-one-line
                        (or (cool-ai-get model :description) "") 80)
                       (and (not (cool-ai-session-auto session))
                            (equal value now)))))
             (cool-ai-session-models session))
     (list (list "auto" 'auto "Each message picks by how hard it is"
                 (cool-ai-session-auto session))))))

(defun cool-ai-dock--efforts ()
  "Return the efforts as choices."
  (let* ((session (cool-ai-current t))
         (now (cool-ai-session-effort-name session))
         (model (seq-find (lambda (model)
                            (equal (cool-ai-get model :value)
                                   (or (cool-ai-session-model session)
                                       "default")))
                          (cool-ai-session-models session)))
         (levels (append (cool-ai-get model :supportedEffortLevels) nil)))
    (mapcar (lambda (level)
              (list level level
                    (pcase level
                      ("low" "Quick, for simple things")
                      ("medium" "For most things")
                      ("high" "Thinks more, for hard things")
                      ("xhigh" "Thinks a lot")
                      ("max" "Takes all the time it needs"))
                    (equal level now)))
            (or levels '("low" "medium" "high" "xhigh" "max")))))

(defun cool-ai-dock--modes ()
  "Return the permission modes as choices."
  (let ((now (or (cool-ai-session-permission-mode (cool-ai-current t))
                 "default")))
    (mapcar (pcase-lambda (`(,mode ,label ,help ,_))
              (list label mode help (equal mode now)))
            cool-ai-modes)))

(defun cool-ai-dock--permissions (now)
  "Return what the permissions of Emacs can be as choices, one of them NOW."
  (mapcar (lambda (choice) (append choice (list (eq (nth 1 choice) now))))
          '(("always" always "Without asking")
            ("ask" ask "Ask me each time")
            ("never" never "Not at all"))))

(defun cool-ai-dock--info-choices ()
  "Return the permissions to look at Emacs as choices."
  (cool-ai-dock--permissions (cool-ai-session-info (cool-ai-current t))))

(defun cool-ai-dock--code-choices ()
  "Return the permissions to run Lisp in Emacs as choices."
  (cool-ai-dock--permissions (cool-ai-session-code (cool-ai-current t))))

(defun cool-ai-dock--part-choices ()
  "Return what can go along with a message as choices."
  (let ((parts (cool-ai-session-parts (cool-ai-current t))))
    (mapcar (pcase-lambda (`(,part ,name ,help))
              (list name part help (memq part parts)))
            cool-ai-dock--parts)))

(defun cool-ai-dock--messages ()
  "Return the messages of the user as choices, the last one first."
  (or (cl-loop for block in (reverse
                             (cool-ai-thread-blocks (cool-ai-current t)))
               when (and (eq (cool-ai-block-kind block) 'user)
                         (cool-ai-block-get block :id))
               collect
               (list (cool-ai-one-line (cool-ai-block-get block :text) 60) block
                     (format-time-string "%H:%M"
                                         (cool-ai-block-get block :time))))
      (user-error "You said nothing yet")))

(defun cool-ai-dock--forks ()
  "Return from where a conversation can go on in a second session."
  (cons (list "now" 'now "With all of it")
        (mapcar (pcase-lambda (`(,label ,block ,time))
                  (list label block (concat "Before this, " time)))
                (cool-ai-dock--messages))))

(defun cool-ai-dock--zooms ()
  "Return how much a session can show as choices."
  (let ((now (cool-ai-session-zoom (cool-ai-current t))))
    (cl-loop for (label help) in '(("talk" "Only what we say")
                                   ("steps" "What Claude does too")
                                   ("everything" "All of what it does"))
             for zoom from 1 collect (list label zoom help (= zoom now)))))

(defun cool-ai-dock--choices (session name)
  "Return the choices of the command NAME in SESSION, as they were first.
They stay the same as long as the menu is about this command."
  (let ((known (cool-ai-session-get session :choices)))
    (unless (equal (car known) name)
      (setq known (cons name (cool-ai-in-session session
                               (funcall (nth 4 (cool-ai-dock--entry name))))))
      (cool-ai-session-put session :choices known))
    (cdr known)))

(defun cool-ai-dock--fitting (word choices)
  "Return those of CHOICES that WORD starts, and then those that have it."
  (let* ((word (downcase word))
         (first (seq-filter (lambda (choice)
                              (string-prefix-p word (downcase (car choice))))
                            choices)))
    (append first
            (seq-filter (lambda (choice)
                          (and (not (memq choice first))
                               (string-search word (downcase (car choice)))))
                        choices))))

(defun cool-ai-dock--value (name argument choices)
  "Return what ARGUMENT of the command NAME means, one of CHOICES."
  (let* ((fits (cool-ai-dock--fitting argument choices))
         (starts (seq-filter (lambda (choice)
                               (string-prefix-p argument (car choice) t))
                             fits))
         (whole (seq-find (lambda (choice)
                            (string-equal-ignore-case argument (car choice)))
                          fits)))
    (cond (whole (nth 1 whole))
          ((length= starts 1) (nth 1 (car starts)))
          ((length= fits 1) (nth 1 (car fits)))
          (fits (user-error "/%s %s could be %s" name argument
                            (mapconcat #'car (seq-take fits 5) ", ")))
          ;; Maybe claude knows more than it says.
          ((stringp (nth 1 (car choices))) argument)
          (t (user-error "/%s can’t be %s" name argument)))))

(defun cool-ai-dock-offer (session name)
  "Open the menu with the choices of the command NAME in SESSION."
  (cool-ai-dock-set-input session (concat "/" name " "))
  (cool-ai-session-put session :offered name)
  (cool-ai-in-session session (cool-ai-dock--menu-update)))

(defun cool-ai-commands ()
  "Open the menu with all commands, above the composer.
Show them in a panel instead if there is something in the composer."
  (interactive)
  (let ((session (cool-ai-current t)))
    (if (not (string-blank-p (cool-ai-dock-input session))) (cool-ai-help)
      (unless (eq cool-ai-this-session session) (cool-ai-show session))
      (cool-ai-dock-set-input session "/")
      (cool-ai-in-session session (cool-ai-dock--menu-update)))))

(defun cool-ai-dock--pick (name prompt)
  "Let the user choose one of the choices of the command NAME.
Return its value. In a session where nothing is written open the menu
above the composer instead, and return nil. Elsewhere ask with PROMPT."
  (let* ((session (cool-ai-current t)) (here cool-ai-this-session))
    (if (and (eq here session) (eq (window-buffer) (current-buffer))
             (not (mouse-event-p last-nonmenu-event))
             (string-blank-p (cool-ai-dock-input session)))
        (progn (cool-ai-dock-offer session name) nil)
      (cool-ai-pick prompt (funcall (nth 4 (cool-ai-dock--entry name)))))))

(defun cool-ai-dock--claude-commands (session)
  "Return the commands that the claude of SESSION has, as its objects."
  (append (cool-ai-get (and (cool-ai-session-link session)
                            (cool-ai-link-info (cool-ai-session-link session)))
                       :commands)
          nil))

(defun cool-ai-dock--for-claude-p (session text)
  "Return non-nil if TEXT gives the claude of SESSION a command of its own.
Such a text starts with two slashes."
  (and (string-match "\\`//\\([^ \n]+\\)" text)
       ;; As long as claude starts, its commands aren’t known.
       (or (eq (cool-ai-session-state session) 'starting)
           (let ((name (match-string 1 text)))
             (seq-some (lambda (command)
                         (equal (cool-ai-get command :name) name))
                       (cool-ai-dock--claude-commands session))))))

(defun cool-ai-dock--command-items (session text)
  "Return the commands that fit TEXT as items for the menu of SESSION."
  (let* ((own (cl-loop for (name _function help argument) in cool-ai-commands
                       when help collect
                       (list (concat "/" name) (concat "/" name) help
                             argument)))
         (known (mapcar #'car cool-ai-commands))
         (theirs
          (cl-loop
           for command in (cool-ai-dock--claude-commands session)
           for name = (cool-ai-get command :name)
           unless (or (member name known)
                      (string-prefix-p "__" name)
                      (member name '("workflow-launch-exec"))
                      (string-match-p "(removed)"
                                      (or (cool-ai-get command :description)
                                          "")))
           collect (list (concat "/" name) (concat "/" name)
                         (cool-ai-one-line
                          (or (cool-ai-get command :description) "") 100)
                         (cool-ai-get command :argumentHint))))
         (all (append own theirs))
         (name (downcase text))
         (first (seq-filter (lambda (item) (string-prefix-p name (car item)))
                            all))
         (inside (and (length> text 2)
                      (seq-filter
                       (lambda (item)
                         (and (not (memq item first))
                              (string-search (substring name 1) (car item))))
                       all))))
    (append first inside)))

(defun cool-ai-dock--menu-open (session kind items start &optional index)
  "Show ITEMS of KIND in the menu of SESSION, for the text from START on.
INDEX is the number of the item to start with, the first one by default."
  (let ((old (cool-ai-session-menu session)))
    (setf (cool-ai-session-menu session)
          (and items
               (list :kind kind :items items :start start
                     :index (if (and old (equal (mapcar #'car items)
                                                (mapcar #'car (plist-get
                                                               old :items))))
                                (plist-get old :index)
                              (or index 0)))))
    (unless (equal old (cool-ai-session-menu session))
      (cool-ai-thread-touch session)
      (cool-ai-thread-flush session))))

(defun cool-ai-dock--menu-update ()
  "Open, change or close the menu, for what is typed in the composer."
  (let* ((session cool-ai-this-session)
         (start (marker-position (cool-ai-session-input session)))
         (text (and (cool-ai-dock-in-input-p)
                    (buffer-substring-no-properties start (point)))))
    (unless (equal text (cool-ai-session-get session :menu-text))
      (cool-ai-session-put session :menu-text text)
      (let ((name (and text (string-match "\\`/\\([^ \n]+\\) " text)
                       (match-string 1 text))))
        (unless (equal name (car (cool-ai-session-get session :choices)))
          (cool-ai-session-put session :choices nil))
        (unless (equal name (cool-ai-session-get session :offered))
          (cool-ai-session-put session :offered nil)))
      (cond
       ((null text) (cool-ai-dock--menu-open session nil nil nil))
       ;; What a form asks for, if that is one of a few things.
       ((and (not (string-prefix-p "/" text)) (cool-ai-card-options session))
        (let ((choices (cool-ai-dock--fitting (string-trim text)
                                              (cool-ai-card-options session))))
          (cool-ai-dock--menu-open
           session 'form
           (cl-loop for (label value help now) in choices
                    collect (list label label
                                  (concat help (and now (if help " (now)"
                                                          "(now)")))
                                  nil value))
           0 (cl-position-if (lambda (choice) (nth 3 choice)) choices))))
       ((string-match "\\`/[^ \n/]*\\'" text)
        (cool-ai-dock--menu-open
         session 'command (cool-ai-dock--command-items session text) 0))
       ((and (string-match "\\`/\\([^ \n]+\\) +\\([^\n]*\\)\\'" text)
             (nth 4 (cool-ai-dock--entry (match-string 1 text))))
        (let* ((name (match-string 1 text))
               (word (match-string 2 text))
               (from (match-beginning 2))
               (choices (cool-ai-dock--fitting
                         word (ignore-error user-error
                                (cool-ai-dock--choices session name)))))
          (cool-ai-dock--menu-open
           session 'argument
           (cl-loop for (label value help now) in choices
                    collect (list label label
                                  (concat help (and now " (now)")) nil value))
           from
           (and (string-empty-p word)
                (cl-position-if (lambda (choice) (nth 3 choice)) choices)))))
       ((string-match "\\(?:\\`\\|[ \n(]\\)@\\([^ \n]*\\)\\'" text)
        (cool-ai-dock--files session (match-string 1 text)
                             (match-beginning 1)))
       (t (cool-ai-dock--menu-open session nil nil nil))))))

(defun cool-ai-dock-refresh ()
  "Look at the composer of this buffer again, it asks for something else now."
  (when-let* ((session cool-ai-this-session))
    (cool-ai-session-put session :menu-text 'changed)
    (cool-ai-dock--menu-update)
    (cool-ai-dock--decorate)))

(defun cool-ai-dock--paths (query root)
  "Return how QUERY, the start of a path seen from ROOT, can go on."
  (let* ((folder (file-name-directory query))
         (base (file-name-nondirectory query))
         (directory (expand-file-name folder root))
         (completion-ignore-case t))
    (when (file-directory-p directory)
      (cl-loop
       for name in (sort (ignore-errors
                           (file-name-all-completions base directory)))
       for path = (concat folder name)
       unless (or (member name '("./" "../"))
                  (string-match-p "\\`\\.?#\\|~\\'" name)
                  ;; What is hidden shows for who begins with a dot.
                  (and (string-prefix-p "." name)
                       (not (string-prefix-p "." base))))
       collect (list path (if (string-match-p "[ \t]" path)
                              (format "@\"%s\"" path)
                            (concat "@" path))
                     "" nil)))))

(defun cool-ai-dock--files (session query start)
  "Offer the buffers and files that fit QUERY, at START, in SESSION.
Claude knows those of the project. A path that starts with a slash, a
tilde or dots can lead to any other file."
  (let ((root (cool-ai-session-directory session)))
    (if (string-match-p "\\`\\(?:~\\|\\.\\.?\\)?/" query)
        (cool-ai-dock--menu-open session 'file (cool-ai-dock--paths query root)
                                 start)
      (cool-ai-dock--project-files session query start root))))

(defun cool-ai-dock--project-files (session query start root)
  "Offer what fits QUERY, at START, in SESSION, which works in ROOT."
  (let* ((buffers
          (cl-loop
           for buffer in (buffer-list)
           for file = (cool-ai-buffer-file buffer)
           for name = (and file
                           (if (string-prefix-p root file)
                               (substring file (length root))
                             (abbreviate-file-name file)))
           when (and name (string-search (downcase query) (downcase name)))
           collect (list name (concat "@" name)
                         (concat "open"
                                 (if (buffer-modified-p buffer)
                                     ", with unsaved changes" ""))
                         nil)))
         (buffers (seq-take buffers 4))
         (text (cool-ai-session-get session :menu-text)))
    (cool-ai-dock--menu-open session 'file buffers start)
    ;; Without claude there are only the buffers.
    (unless (eq (cool-ai-session-state session) 'ended)
      (cool-ai-session-request
       session (list :subtype "file_suggestions" :query query)
       (lambda (answer _error)
         ;; What was typed since then is another question.
         (when (and answer
                    (equal text (cool-ai-session-get session :menu-text)))
           (cool-ai-in-session session
             (cool-ai-dock--menu-open
              session 'file
              (append buffers
                      (cl-loop for file across
                               (vconcat (cool-ai-get answer :suggestions))
                               for path = (cool-ai-get file :path)
                               when (and path (not (assoc path buffers))
                                         (not (equal path query))
                                         ;; Emacs keeps such files for itself.
                                         (not (string-match-p
                                               "\\(?:\\`\\|/\\)\\.?#\\|~\\'"
                                               path)))
                               collect (list path (concat "@" path) "" nil)))
              start))))))))

(defun cool-ai-dock--menu-text (session)
  "Return the text for the menu of SESSION, or nil if it is closed."
  (when-let* ((menu (cool-ai-session-menu session)))
    (let* ((items (plist-get menu :items))
           (index (plist-get menu :index))
           (count (length items))
           (first (max 0 (min (- index (/ cool-ai-menu-lines 2))
                              (- count cool-ai-menu-lines))))
           (shown (seq-take (nthcdr first items) cool-ai-menu-lines))
           (columns (cool-ai-thread--columns session))
           (widest (lambda (part)
                     (apply #'max 8 (mapcar (lambda (item)
                                              (string-width
                                               (or (funcall part item) "")))
                                            shown))))
           ;; Long entries get the room that short help leaves.
           (width (min (funcall widest #'car)
                       (max 34 (- columns (funcall widest #'caddr) 4)))))
      (concat
       (cl-loop
        for item in shown for at from first concat
        ;; Each line needs a number of its own, the loop counts on.
        (let* ((number at)
               (label (truncate-string-to-width (car item) width nil ?\s "…"))
               (hint (or (nth 3 item) ""))
               (help (cool-ai-one-line
                      (concat (if (string-empty-p hint) "" (concat hint "  "))
                              (nth 2 item))
                      (max 10 (- columns width 4))))
               (line (concat (propertize label 'face
                                         (if (= number index)
                                             'cool-ai-choice-on 'default))
                             "  " (propertize help 'face 'cool-ai-dim) "\n")))
          (cool-ai--indented
           (cool-ai-link-text line
                              (lambda ()
                                (cool-ai-dock-menu-take session number))
                              "Take this")
           (if (= number index) (cool-ai-thread-rail "▸" 'cool-ai-accent)
             cool-ai-thread--gap))))
       (when (> count (length shown))
         (cool-ai-dock--lines
          (propertize (format "%d of %d\n" (1+ index) count)
                      'face 'cool-ai-faint)))))))

(defun cool-ai-dock-menu-p ()
  "Return non-nil if the menu above the composer is open."
  (and cool-ai-this-session (cool-ai-session-menu cool-ai-this-session)))

(defun cool-ai-dock-menu-next (count)
  "Go COUNT lines down in the menu above the composer."
  (interactive "p")
  (let* ((session cool-ai-this-session)
         (menu (cool-ai-session-menu session)))
    (setf (cool-ai-session-menu session)
          (plist-put (copy-sequence menu) :index
                     (mod (+ (plist-get menu :index) count)
                          (length (plist-get menu :items)))))
    (cool-ai-thread-touch session)
    (cool-ai-thread-flush session)))

(defun cool-ai-dock-menu-previous (count)
  "Go COUNT lines up in the menu above the composer."
  (interactive "p")
  (cool-ai-dock-menu-next (- count)))

(defun cool-ai-dock-menu-close ()
  "Close the menu above the composer."
  (interactive)
  (let ((session cool-ai-this-session))
    ;; What a key has put there goes with it.
    (when (cool-ai-session-get session :offered)
      (cool-ai-dock--take-input session))
    (setf (cool-ai-session-menu session) nil)
    (cool-ai-thread-touch session)
    (cool-ai-thread-flush session)))

(defun cool-ai-dock-menu-accept (session &optional number)
  "Put the chosen entry of the menu of SESSION, or that with NUMBER, in."
  (cool-ai-in-session session
    (let* ((menu (cool-ai-session-menu session))
           (item (nth (or number (plist-get menu :index))
                      (plist-get menu :items)))
           (kind (plist-get menu :kind))
           (start (+ (cool-ai-session-input session) (plist-get menu :start)))
           (start (if (eq kind 'file) (1- start) start))
           (end (if (and (>= (point) start) (cool-ai-dock-in-input-p)) (point)
                  (point-max))))
      (goto-char start)
      (delete-region start end)
      ;; After a directory the list goes on with what is in it.
      (insert (nth 1 item)
              (if (or (eq kind 'argument)
                      (and (eq kind 'file) (string-suffix-p "/" (nth 1 item))))
                  "" " "))
      (setf (cool-ai-session-menu session) nil)
      (when-let* ((window (get-buffer-window)))
        (set-window-point window (point)))
      (if (eq kind 'argument)
          ;; It is there now, the list would only show it again.
          (cool-ai-session-put
           session :menu-text (buffer-substring-no-properties
                               (cool-ai-session-input session) (point)))
        (cool-ai-dock-refresh))
      (cool-ai-thread-touch session)
      (cool-ai-thread-flush session)
      item)))

(defun cool-ai-dock-menu-take (session &optional number)
  "Take the chosen entry of the menu of SESSION, or that with NUMBER.
If nothing more is to be said, do what it means."
  (let* ((menu (cool-ai-session-menu session))
         (kind (plist-get menu :kind))
         (item (nth (or number (plist-get menu :index))
                    (plist-get menu :items)))
         (text (cool-ai-dock-input session)))
    (pcase kind
      ('form
       (cool-ai-dock--take-input session)
       (cool-ai-card-say session
                         (unless (eq (nth 4 item) 'nothing) (car item))))
      ('argument
       (cool-ai-dock--remember
        (concat (substring text 0 (plist-get menu :start)) (car item)))
       (cool-ai-dock--take-input session)
       (cool-ai-thread-touch session)
       (cool-ai-in-session session
         (funcall (nth 1 (cool-ai-dock--entry
                          (substring text 1 (string-search " " text))))
                  (nth 4 item))))
      (_
       (cool-ai-dock-menu-accept session number)
       (when (and (eq kind 'command) (member (nth 3 item) '(nil "")))
         (cool-ai-send))))))

;;;; Sending

(defun cool-ai-dock--remember (text)
  "Remember TEXT, which the user wrote."
  (setq cool-ai-history
        (seq-take (cons text (delete text cool-ai-history))
                  cool-ai-history-length)))

(defun cool-ai-dock--take-input (session)
  "Return what is in the composer of SESSION, and empty it."
  (let ((text (string-trim (cool-ai-dock-input session))))
    (cool-ai-in-session session
      (delete-region (cool-ai-session-input session) (point-max))
      (setf (cool-ai-session-history-index session) nil
            (cool-ai-session-menu session) nil)
      (cool-ai-session-put session :menu-text nil :choices nil :offered nil)
      (cool-ai-dock--decorate)
      ;; The menu goes away now, not only after what is done next.
      (cool-ai-thread-touch session)
      (cool-ai-thread-flush session))
    text))

(defun cool-ai-dock--mention (file session)
  "Return how FILE is written in a message of SESSION."
  (let ((name (let ((default-directory (cool-ai-session-directory session)))
                (cool-ai-file-label file))))
    (if (string-match-p "[ \t]" name) (format "@\"%s\"" name)
      (concat "@" name))))

(defun cool-ai-send ()
  "Send what is in the composer to Claude.
With the menu open take what is chosen there. While a card asks for a
decision, the text is the answer."
  (interactive nil cool-ai-session-mode)
  (let* ((session (cool-ai-current t))
         (text (string-trim (cool-ai-dock-input session)))
         (menu (and (cool-ai-dock-in-input-p) (cool-ai-session-menu session)))
         (attachments (cool-ai-session-attachments session)))
    (cond
     ;; What is there was written before the card came.
     ((and (cool-ai-session-cards session)
           (not (string-prefix-p "/" text))
           (cool-ai-card-early-p session)))
     ;; A command that is written out needs no choice.
     ((and menu
           (not (and (memq (plist-get menu :kind) '(command argument))
                     (member (string-trim
                              (substring (cool-ai-dock-input session)
                                         (plist-get menu :start)))
                             (mapcar #'cadr (plist-get menu :items))))))
      (cool-ai-dock-menu-take session))
     ((and (string-empty-p text) (null attachments))
      (if (cool-ai-session-cards session) (cool-ai-card-say session nil)
        (message "Write something first")))
     ((and (cool-ai-session-cards session)
           (not (string-prefix-p "/" text)))
      (cool-ai-dock--remember text)
      (cool-ai-dock--take-input session)
      (cool-ai-card-say session text))
     ((and (cool-ai-dock--edited session) (cool-ai-session-busy-p session))
      (user-error "Claude is still busy, stop it first"))
     (t
      (cool-ai-dock--remember text)
      (cool-ai-dock--take-input session)
      (cond
       ((string-match (rx bos "/" (group (+ (not (any "/ \n"))))
                          (? (+ (any " \n")) (group (* anything))) eos)
                      text)
        (cool-ai-dock-command session (match-string 1 text)
                              (match-string 2 text) text))
       ((and (string-prefix-p "!" text) (length> text 1))
        (cool-ai-session-shell session (string-trim (substring text 1))))
       (t
        (setf (cool-ai-session-attachments session) nil)
        (let* ((edited (cool-ai-dock--edited session))
               ;; A command would take the context as a part of its argument.
               (plain (cool-ai-dock--for-claude-p session text))
               (text (string-trim
                      (concat (if (string-prefix-p "//" text) (substring text 1)
                                text)
                              (mapconcat
                               (lambda (attachment)
                                 (if-let* ((file (plist-get attachment :file)))
                                     (concat "\n" (cool-ai-dock--mention
                                                   file session))
                                   ""))
                               attachments))))
               (images (cl-loop for attachment in attachments
                                when (plist-get attachment :data)
                                collect (cons (plist-get attachment :type)
                                              (plist-get attachment :data))))
               (send (lambda (&rest _)
                       (cool-ai-session-send session text :images images
                                             :plain plain))))
          (cool-ai-session-put session :edited nil)
          (if edited (cool-ai-session-rewind session edited send)
            (funcall send)))))))
    (when (cool-ai-session-live-p session)
      (cool-ai-in-session session
        ;; RET alone goes to the buttons of a card.
        (unless (and (string-empty-p text) (cool-ai-session-cards session)
                     (get-text-property (point) 'cool-ai-id))
          (cool-ai-thread-goto-input))
        (cool-ai-dock--decorate)))))

(defun cool-ai-dock-command (session name argument text)
  "Do the command NAME with ARGUMENT in SESSION.
NAME may be the start of a name if no other one starts like that.
What Emacs doesn’t know goes to claude, as TEXT."
  (let* ((name (downcase name))
         (known (mapcar (lambda (item) (substring (car item) 1))
                        (cool-ai-dock--command-items
                         session (concat "/" name))))
         (fits (seq-filter (lambda (other) (string-prefix-p name other)) known))
         (whole (if (or (assoc name cool-ai-commands) (member name fits)) name
                  (and (length= fits 1) (car fits))))
         (entry (cool-ai-dock--entry whole))
         (function (nth 1 entry))
         (argument (and argument (not (string-blank-p argument))
                        (string-trim argument))))
    (cool-ai-in-session session
      (cond
       ((and (nth 4 entry) (null argument))
        (when (cool-ai-dock--choices session whole)
          (cool-ai-dock-offer session whole)))
       ((nth 4 entry)
        (let ((choices (cool-ai-dock--choices session whole)))
          (funcall function
                   (condition-case problem
                       (cool-ai-dock--value whole argument choices)
                     ;; It only needs a change.
                     (user-error (cool-ai-dock-set-input session text)
                                 (signal (car problem) (cdr problem)))))))
       ((and function argument
             (> (or (cdr (func-arity function)) 0) 0))
        (funcall function argument))
       (function (call-interactively function))
       ((or whole
            ;; As long as claude starts, its commands aren’t known.
            (eq (cool-ai-session-state session) 'starting))
        (cool-ai-session-send session (concat "/" (or whole name)
                                              (and argument " ") argument)
                              :plain t))
       (t (cool-ai-dock-set-input session text)
          (message (if fits "More than one command starts with /%s"
                     "There is no command /%s, // in front says it to Claude")
                   name))))))

(defun cool-ai-send-now ()
  "Stop what Claude does and send what is in the composer."
  (interactive nil cool-ai-session-mode)
  (let ((session (cool-ai-current t)))
    (when (cool-ai-session-busy-p session)
      (cool-ai-session-stop session))
    (cool-ai-send)))

(defun cool-ai-newline ()
  "Start a new line in the composer."
  (interactive nil cool-ai-session-mode)
  (unless (cool-ai-dock-in-input-p) (cool-ai-thread-goto-input))
  (insert "\n"))

(defun cool-ai-tab ()
  "Do what makes sense here.
In the composer take what the menu or Claude suggests, or complete.
In the thread show or hide what is below the line."
  (interactive nil cool-ai-session-mode)
  (let ((session cool-ai-this-session))
    (cond
     ((not (cool-ai-dock-in-input-p))
      (let ((step (get-text-property (point) 'cool-ai-step))
            (block (get-text-property (point) 'cool-ai-block)))
        (cond (step (cool-ai-thread-toggle
                     session (cdr (gethash (cool-ai-step-id step)
                                           (cool-ai-session-steps session)))
                     (cool-ai-step-id step)))
              ((and block (eq (cool-ai-block-kind block) 'thinking))
               (cool-ai-thread-toggle session block))
              (t (cool-ai-next-button)))))
     ((cool-ai-dock-menu-p) (cool-ai-dock-menu-accept session))
     ((and (= (cool-ai-session-input session) (point-max))
           (cool-ai-session-suggestion session))
      (insert (cool-ai-session-suggestion session)))
     ((cool-ai-session-cards session) (cool-ai-card-goto session))
     (t (completion-at-point)))))

(defun cool-ai-backtab ()
  "Go to the next permission mode, or in the thread show more or less."
  (interactive nil cool-ai-session-mode)
  (if (cool-ai-dock-in-input-p)
      (cool-ai-session-next-mode cool-ai-this-session)
    (call-interactively #'cool-ai-zoom)))

(defun cool-ai-next-button (&optional count)
  "Go to the next button, or COUNT further, also with COUNT negative."
  (interactive "p")
  (let* ((count (or count 1)) (pos (point)) (found nil)
         (step (if (> count 0) #'next-single-property-change
                 #'previous-single-property-change)))
    (dotimes (_ (abs count))
      (setq found nil)
      (while (and (not found) (setq pos (funcall step pos 'cool-ai-action)))
        (let ((start (if (> count 0) pos
                       (or (previous-single-property-change
                            pos 'cool-ai-action)
                           (point-min)))))
          (when (get-text-property start 'cool-ai-action)
            (setq found start pos start)))))
    (if found (goto-char found) (user-error "There is no other button"))))

;;;; What was written before

(defun cool-ai-dock--recall (session index)
  "Put the text with INDEX in ‘cool-ai-history’ in the composer of SESSION.
-1 stands for what was there before the first of these."
  (unless (cool-ai-session-history-index session)
    (setf (cool-ai-session-draft session) (cool-ai-dock-input session)))
  (cool-ai-dock-set-input
   session (if (< index 0) (or (cool-ai-session-draft session) "")
             (nth index cool-ai-history)))
  ;; No menu opens for a command, or the arrows would be for that.
  (cool-ai-session-put session :menu-text (cool-ai-dock-input session))
  (setf (cool-ai-session-history-index session) (and (>= index 0) index)))

(defun cool-ai-dock--history (session step)
  "Put what was written STEP messages before into the composer of SESSION."
  (let ((new (+ (or (cool-ai-session-history-index session) -1) step)))
    (cond ((>= new (length cool-ai-history)) (message "Nothing before that"))
          ((< new -1) (message "Nothing after that"))
          (t (cool-ai-dock--recall session new)))))

(defun cool-ai-previous-input (&optional count)
  "Put the message you wrote before, or COUNT before, in the composer."
  (interactive "p" cool-ai-session-mode)
  (cool-ai-dock--history (cool-ai-current t) (or count 1)))

(defun cool-ai-next-input (&optional count)
  "Put the message you wrote after, or COUNT after, in the composer."
  (interactive "p" cool-ai-session-mode)
  (cool-ai-dock--history (cool-ai-current t) (- (or count 1))))

(defun cool-ai-history (text)
  "Put TEXT, chosen from all you ever wrote, in the composer."
  (interactive
   (list (completing-read (if cool-ai-history "Write again: "
                            (user-error "You wrote nothing yet"))
                          (lambda (string predicate action)
                            (if (eq action 'metadata)
                                '(metadata (display-sort-function . identity))
                              (complete-with-action action cool-ai-history
                                                    string predicate)))
                          nil t)))
  (let ((session (cool-ai-current t))
        (index (cl-position text cool-ai-history :test #'equal)))
    (unless (eq session cool-ai-this-session) (cool-ai-show session))
    ;; RET alone gives an empty text, what is there stays then.
    (when index (cool-ai-dock--recall session index))))

(defun cool-ai-kill-input ()
  "Kill all that is in the composer."
  (interactive nil cool-ai-session-mode)
  (let ((session (cool-ai-current t)))
    (cool-ai-in-session session
      (kill-region (cool-ai-session-input session) (point-max))
      (cool-ai-thread-goto-input))))

(defun cool-ai-previous-message (&optional count)
  "Go to the message you wrote before this place, or COUNT before."
  (interactive "p" cool-ai-session-mode)
  (cool-ai-next-message (- (or count 1))))

(defun cool-ai-next-message (&optional count)
  "Go to the message you wrote after this place, or COUNT after."
  (interactive "p" cool-ai-session-mode)
  (let* ((session (cool-ai-current t))
         (count (or count 1))
         (places (cl-loop for block in (cool-ai-thread-blocks session)
                          when (eq (cool-ai-block-kind block) 'user) collect
                          (save-excursion
                            (goto-char (cool-ai-block-marker block))
                            ;; After the empty line before it.
                            (skip-chars-forward "\n") (point))))
         (rest (if (> count 0)
                   (seq-filter (lambda (place) (> place (point))) places)
                 (seq-filter (lambda (place) (< place (point)))
                             (reverse places)))))
    (if-let* ((place (nth (1- (abs count)) rest)))
        (progn (goto-char place)
               (when (eq (window-buffer) (current-buffer)) (recenter 2)))
      (if (> count 0) (cool-ai-thread-goto-input)
        (user-error "There is no message before this")))))

;;;; Files and pictures

(defconst cool-ai-dock--image-types
  '(("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg")
    ("gif" . "image/gif") ("webp" . "image/webp"))
  "The types of pictures that Claude can see, by the end of the name.")

(defun cool-ai-dock-attach (session attachment)
  "Add ATTACHMENT, a property list, to the next message of SESSION."
  (setf (cool-ai-session-attachments session)
        (append (cool-ai-session-attachments session) (list attachment)))
  (cool-ai-thread-touch session))

(defun cool-ai-attach (file)
  "Add FILE, any file or a picture, to the next message."
  (interactive "fAdd file: ")
  (let* ((session (cool-ai-current t))
         (file (expand-file-name file))
         (type (cdr (assoc (downcase (or (file-name-extension file) ""))
                           cool-ai-dock--image-types))))
    (cool-ai-dock-attach
     session
     (if type
         (list :name (file-name-nondirectory file) :type type
               :data (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally file)
                       (base64-encode-region (point-min) (point-max) t)
                       (buffer-string)))
       (list :name (file-name-nondirectory file) :file file)))))

(defun cool-ai-dock--clipboard-image ()
  "Return the type of the picture in the clipboard if there is no text."
  (when (display-graphic-p)
    (let ((targets (ignore-errors
                     (append (gui-get-selection 'CLIPBOARD 'TARGETS) nil))))
      (and (not (memq 'UTF8_STRING targets))
           (seq-find (lambda (type) (memq type targets))
                     '(image/png image/jpeg image/webp image/gif))))))

(defun cool-ai-paste-image ()
  "Add the picture in the clipboard to the next message."
  (interactive)
  (let* ((type (or (cool-ai-dock--clipboard-image)
                   (user-error "There is no picture in the clipboard")))
         (data (gui-get-selection 'CLIPBOARD type)))
    (cool-ai-dock-attach
     (cool-ai-current t)
     (list :name "picture" :type (symbol-name type)
           :data (base64-encode-string
                  (if (multibyte-string-p data)
                      (encode-coding-string data 'binary)
                    data)
                  t)))))

(defun cool-ai-yank (&optional arg)
  "Yank as ‘yank’ does with ARG, or add the picture in the clipboard."
  (interactive "*P" cool-ai-session-mode)
  (if (and (null arg) (cool-ai-dock--clipboard-image)) (cool-ai-paste-image)
    (setq this-command 'yank)
    (yank arg)))

(defun cool-ai-dock--drop (url _action)
  "Add the file at URL, which was dropped on a session, to the message."
  (cool-ai-attach (dnd-get-local-file-name url t))
  'private)

(declare-function dnd-get-local-file-name "dnd")

;;;; Commands

(defun cool-ai-show (session)
  "Show SESSION and select its window."
  (cool-ai-session-use session)
  ;; What was chosen in a panel shows where that was opened.
  (when (derived-mode-p 'cool-ai-panel-mode) (quit-window))
  (pop-to-buffer (cool-ai-session-buffer session) cool-ai-display-action)
  (cool-ai-dock--fit)
  (cool-ai-thread-goto-input)
  (cool-ai-session-buffer session))

(defun cool-ai (&optional directory)
  "Start a session with Claude in a new buffer, and return the buffer.
It works in DIRECTORY, by default the root of the project here. With
a prefix argument ask for the directory."
  (interactive
   (list (when current-prefix-arg
           (read-directory-name "Work in: " nil nil t))))
  (let ((session (cool-ai-session-start :directory directory
                                        :exact (and directory t))))
    (cool-ai-show session)
    (run-with-idle-timer 0.2 nil #'cool-ai-dock-show-old session)
    (cool-ai-session-buffer session)))

(defun cool-ai-continue ()
  "Go on with the last conversation in this directory."
  (interactive)
  (let ((directory (cool-ai-session--directory nil)))
    (unless (cool-ai-session-last-id directory)
      (user-error "There is no conversation in %s yet"
                  (abbreviate-file-name directory)))
    (cool-ai-show (cool-ai-session-start :directory directory :continue t))))

(defun cool-ai-dock--old (&optional directory)
  "Return the conversations in DIRECTORY as choices.
That is the directory of the session or the project here by default."
  (let ((directory (cond (directory)
                         ((cool-ai-session-live-p cool-ai-this-session)
                          (cool-ai-session-directory cool-ai-this-session))
                         (t (cool-ai-session--directory nil)))))
    (or (cl-loop for (file time) in (cool-ai-transcripts directory) collect
                 (list (cool-ai-one-line
                        (or (cool-ai-transcript-title file)
                            (cool-ai-transcript-first file) "?")
                        70)
                       (file-name-base file) (cool-ai-format-ago time)))
        (user-error "There is no conversation in %s yet"
                    (abbreviate-file-name directory)))))

(defun cool-ai-dock-go-on (id directory &optional fork)
  "Show the conversation ID of DIRECTORY, to go on with it.
If it is open already, that is only shown. With FORK non-nil it is
left as it is, and what follows is another conversation."
  (let* ((here cool-ai-this-session)
         (open (and (not fork) (cool-ai-session-with-id id)))
         ;; A session where nothing was said makes room for it.
         (empty (and (cool-ai-session-live-p here)
                     (not (eq open here))
                     (not (cool-ai-session-get here :talked))
                     (not (cool-ai-session-get here :first-text))
                     (string-empty-p (cool-ai-dock-input here))
                     (cool-ai-session-buffer here))))
    (cool-ai-show (or open (cool-ai-session-start :directory directory :exact t
                                                  :resume id :fork fork)))
    (when empty (kill-buffer empty))))

(defun cool-ai-resume (id)
  "Go on with the conversation ID, one of those in this directory."
  (interactive (list (if (cool-ai-session-live-p cool-ai-this-session)
                         (cool-ai-dock--pick "resume" "Go on with")
                       (cool-ai-pick "Go on with" (cool-ai-dock--old)))))
  (when id
    (cool-ai-dock-go-on id (if (cool-ai-session-live-p cool-ai-this-session)
                               (cool-ai-session-directory cool-ai-this-session)
                             (cool-ai-session--directory nil)))))

(defun cool-ai-switch ()
  "Go to another open session, or from any other buffer to the last one."
  (interactive)
  (let ((sessions (cool-ai-live-sessions)))
    (cond ((null sessions) (call-interactively #'cool-ai))
          ((not (eq (car sessions) cool-ai-this-session))
           (cool-ai-show (car sessions)))
          ((null (cdr sessions)) (user-error "There is no other session"))
          ;; The one that wasn’t used for the longest time, so that all of
          ;; them have their turn.
          (t (cool-ai-show (car (last sessions)))))))

(defun cool-ai-ask (text)
  "Send TEXT to Claude from any buffer, in the session used last.
Claude knows where you are, and what is selected. Without a session
one is started."
  (interactive "sAsk Claude: ")
  (let ((session (or (cool-ai-current) (cool-ai-session-start))))
    (cool-ai-session-send session text)
    (unless (get-buffer-window (cool-ai-session-buffer session) 'visible)
      (display-buffer (cool-ai-session-buffer session)
                      '((display-buffer-reuse-window
                         display-buffer-pop-up-window
                         display-buffer-use-some-window)
                        (inhibit-same-window . t))))
    session))

(defun cool-ai-btw (question)
  "Ask Claude QUESTION beside the conversation, which doesn’t learn of it.
Claude knows the conversation, and goes on with its work meanwhile."
  (interactive "sBy the way: ")
  (let* ((session (cool-ai-current t))
         (block (cool-ai-session-note
                 session (concat (propertize question 'face 'cool-ai-strong)
                                 "\n…")
                 :sign "?" :face 'cool-ai-accent)))
    (cool-ai-session-when-ready
     session
     (lambda ()
       (cool-ai-session-request
        session (list :subtype "side_question" :question question)
        (lambda (answer error)
          (cool-ai-block-put
           block :text
           (concat (propertize question 'face 'cool-ai-strong) "\n"
                   (if error (propertize error 'face 'cool-ai-bad)
                     (propertize (cool-ai-markdown
                                  (or (cool-ai-get answer :response) ""))
                                 'face 'default))))
          (cool-ai-thread-touch session block)))))))

(defun cool-ai-stop ()
  "Stop what Claude is doing."
  (interactive)
  (cool-ai-session-stop (cool-ai-current t)))

(defun cool-ai-stop-or-send ()
  "Stop what Claude is doing, or send what is in the composer."
  (interactive nil cool-ai-session-mode)
  (if (cool-ai-session-busy-p (cool-ai-current t))
      (cool-ai-stop)
    (cool-ai-send)))

(defun cool-ai-model (model)
  "Let the session use MODEL, or pick one by each message for auto."
  (interactive (list (cool-ai-dock--pick "model" "Model")))
  (let ((session (cool-ai-current t)))
    (cond ((null model))
          ((member model '(auto "auto")) (cool-ai-auto t))
          (t (cool-ai-session-set-model
              session (unless (member model '("default" "usual")) model))
             ;; The session itself says so where it was talked in.
             (unless (and (cool-ai-session-get session :talked)
                          (get-buffer-window (cool-ai-session-buffer session)))
               (message "Claude answers as %s now"
                        (cool-ai-session-model-name session)))))))

(defun cool-ai-effort (effort)
  "Let Claude think with EFFORT, from low to max."
  (interactive (list (cool-ai-dock--pick "effort" "Effort")))
  (when effort
    (cool-ai-session-set-effort (cool-ai-current t) effort)
    (message "The effort is %s now" effort)))

(defun cool-ai-auto (&optional on)
  "Let each message pick the model and the effort, or stop that.
Always do it with ON non-nil. See ‘cool-ai-levels’."
  (interactive)
  (let ((session (cool-ai-current t)))
    (setf (cool-ai-session-auto session)
          (if on t (not (cool-ai-session-auto session))))
    (cool-ai-thread-touch session)
    (cool-ai-in-session session (force-mode-line-update))
    (message (if (cool-ai-session-auto session)
                 "Each message picks its model now"
               "The model stays the same now"))))

(defun cool-ai-dock--level (session step)
  "Go STEP levels up in ‘cool-ai-levels’ in SESSION."
  (let* ((now (list (or (cool-ai-session-model session) "default")
                    (cool-ai-session-effort-name session)))
         (index (or (cl-position now cool-ai-levels :test #'equal)
                    (cl-position (car now) cool-ai-levels :key #'car
                                 :test #'equal)
                    (1- (length cool-ai-levels))))
         (level (nth (max 0 (min (1- (length cool-ai-levels)) (+ index step)))
                     cool-ai-levels)))
    (cool-ai-session-set-model session (car level))
    (cool-ai-session-set-effort session (nth 1 level))
    (message "%s, effort %s" (cool-ai-session-model-name session)
             (nth 1 level))))

(defun cool-ai-smarter (&optional count)
  "Take the next better model and effort, or COUNT steps better."
  (interactive "p")
  (cool-ai-dock--level (cool-ai-current t) (or count 1)))

(defun cool-ai-cheaper (&optional count)
  "Take the next cheaper model and effort, or COUNT steps cheaper."
  (interactive "p")
  (cool-ai-dock--level (cool-ai-current t) (- (or count 1))))

(defun cool-ai-mode (mode)
  "Set what Claude may do without asking to MODE, one of ‘cool-ai-modes’."
  (interactive (list (cool-ai-dock--pick "mode" "Claude may")))
  (when mode
    (let ((mode (or (car (seq-find (lambda (entry)
                                     (equal (downcase (nth 1 entry))
                                            (downcase mode)))
                                   cool-ai-modes))
                    (car (assoc mode cool-ai-modes))
                    (user-error "There is no mode %s" mode))))
      (cool-ai-session-set-mode (cool-ai-current t) mode))))

(defun cool-ai-plan (&optional text)
  "Have Claude look first and make a plan, for TEXT if that isn’t nil."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cool-ai-session-set-mode session "plan")
    (when text (cool-ai-session-send session text))))

(defun cool-ai-lock ()
  "Lock Claude down: only what a rule allows, and nothing in Emacs."
  (interactive)
  (let ((session (cool-ai-current t)))
    (setf (cool-ai-session-info session) 'never
          (cool-ai-session-code session) 'never)
    (cool-ai-session-set-mode session "dontAsk")
    (message "Claude may only do what a rule allows now")))

(defun cool-ai-emacs-info (permission)
  "Set whether Claude may look at Emacs to PERMISSION.
That is buffers, documentation, keys, messages, the setup and the
screen. It is one of always, ask and never. See ‘cool-ai-emacs-code’ for
running code."
  (interactive (list (cool-ai-dock--pick "look" "Claude may look at Emacs")))
  (when permission
    (let ((session (cool-ai-current t)))
      (setf (cool-ai-session-info session) permission)
      (cool-ai-thread-touch session)
      (message "Claude may look at Emacs: %s" permission))))

(defun cool-ai-emacs-code (permission)
  "Set whether Claude may run Lisp in Emacs to PERMISSION.
It is one of always, ask and never. See ‘cool-ai-emacs-info’ for looking."
  (interactive (list (cool-ai-dock--pick "run" "Claude may run Lisp in Emacs")))
  (when permission
    (let ((session (cool-ai-current t)))
      (setf (cool-ai-session-code session) permission)
      (cool-ai-thread-touch session)
      (message "Claude may run Lisp in Emacs: %s" permission))))

(defun cool-ai-context (part)
  "Have PART of where you are in Emacs go along with messages, or not."
  (interactive (list (cool-ai-dock--pick "tell" "Tell Claude about")))
  (when part (cool-ai-dock-toggle-part (cool-ai-current t) part)))

(defun cool-ai-clear ()
  "Start a new conversation in this session. The old one can be resumed."
  (interactive)
  (cool-ai-session-clear (cool-ai-current t)))

(defun cool-ai-gist ()
  "Go on with the gist of the conversation, or again with all of it.
Claude reads the whole conversation with each step. With the gist, which
Emacs makes, it goes on with a small part of it, and looks up the rest
when it needs it. After a break that is so by itself, see the option
‘cool-ai-gist’."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cond ((not (cool-ai-session-get session :talked))
           (user-error "Nothing was said yet"))
          ((cool-ai-session-busy-p session)
           (user-error "Claude is still busy, stop it first"))
          ((cool-ai-session-tasks session)
           (user-error "Something runs beside, Claude would forget that")))
    (cool-ai-dock--switch-gist session)
    (message "Claude goes on with %s"
             (if (eq (cool-ai-memory-light session) 'yes)
                 "the gist, and looks up the rest" "the whole conversation"))))

(defun cool-ai-compact (&optional about)
  "Have Claude make the conversation shorter, with what matters ABOUT it."
  (interactive)
  (cool-ai-session-send (cool-ai-current t)
                        (string-trim (concat "/compact " about)) :plain t))

(defun cool-ai-rewind (message)
  "Go back to before your MESSAGE, with the files or without."
  (interactive (list (cool-ai-dock--pick "rewind" "Go back to before")))
  (when message (cool-ai-session-ask-rewind (cool-ai-current t) message)))

(defun cool-ai-fork (from)
  "Go on with this conversation in a second session.
With a prefix argument choose one of your messages, to go on from
before it. FROM is that or ‘now’."
  (interactive (list (if current-prefix-arg
                         (cool-ai-dock--pick "fork" "Go on from before")
                       'now)))
  (when from
    (cool-ai-show (cool-ai-session-fork (cool-ai-current t)
                                        (unless (eq from 'now) from)))))

(defun cool-ai-again ()
  "Ask your last message again, for another answer."
  (interactive)
  (cool-ai-session-again (cool-ai-current t)))

(defun cool-ai-copy ()
  "Copy the last answer, as Markdown."
  (interactive)
  (kill-new (or (cool-ai-session-answer (cool-ai-current t))
                (user-error "There is no answer yet")))
  (message "Copied the last answer"))

(defun cool-ai-save (file)
  "Write the conversation to FILE, as Markdown."
  (interactive
   (list (read-file-name
          "Write the conversation to: " nil nil nil
          (concat (replace-regexp-in-string
                   "[^[:alnum:]]+" "-"
                   (downcase (cool-ai-session-label (cool-ai-current t))))
                  ".md"))))
  (let ((text (cool-ai-session-text (cool-ai-current t))))
    (with-temp-buffer
      (insert text)
      (write-region nil nil file nil nil nil t))))

(defun cool-ai-rename (title)
  "Give the session the TITLE."
  (interactive (list (read-string "Title: "
                                  (cool-ai-session-title (cool-ai-current t)))))
  (cool-ai-session-rename (cool-ai-current t) title))

(defun cool-ai-directory (directory)
  "Let the session work in DIRECTORY from now on."
  (interactive (list (read-directory-name
                      "Work in: "
                      (cool-ai-session-directory (cool-ai-current t)) nil t)))
  (cool-ai-session-set-directory (cool-ai-current t) directory))

(defun cool-ai-add-directory (directory)
  "Let the session work in DIRECTORY too."
  (interactive (list (read-directory-name "Work in this too: " nil nil t)))
  (cool-ai-session-add-directory (cool-ai-current t) directory))

(defun cool-ai-zoom (zoom)
  "Show more or less of the session: ZOOM is 1, 2 or 3.
1 is the talk alone, 2 the steps too, and 3 everything. Without a
prefix argument go to the next one."
  (interactive
   (list (if current-prefix-arg (prefix-numeric-value current-prefix-arg)
           (1+ (mod (cool-ai-session-zoom (cool-ai-current t)) 3)))))
  (let ((zoom (max 1 (min 3 zoom))))
    (cool-ai-thread-zoom (cool-ai-current t) zoom)
    (message (nth (1- zoom)
                  '("The talk" "The talk and the steps" "Everything")))))

(defun cool-ai-beside ()
  "Let what runs now go on beside, so that Claude can do something else."
  (interactive)
  (cool-ai-session-request (cool-ai-current t) '(:subtype "background_tasks")))

(defun cool-ai-log ()
  "Show everything claude and Emacs say to each other, from now on."
  (interactive)
  (setq cool-ai-log t)
  (pop-to-buffer (get-buffer-create cool-ai-log-buffer)))

(defun cool-ai-exit ()
  "End the session and close its buffer."
  (interactive)
  (kill-buffer (cool-ai-session-buffer (cool-ai-current t))))

(defun cool-ai-delete-or-exit (count)
  "Delete COUNT characters, or in an empty composer end the session.
It takes two of these in a row to end it."
  (interactive "p" cool-ai-session-mode)
  (let ((session cool-ai-this-session))
    (cond ((not (and session (cool-ai-dock-in-input-p)
                     (= (cool-ai-session-input session) (point-max))))
           (delete-char count))
          ((eq last-command 'cool-ai-delete-or-exit) (cool-ai-exit))
          (t (message "Once more to end the session")))))

(defun cool-ai-system ()
  "Edit what Claude is told first, in place of its own system prompt."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cool-ai-text-edit
     "system" (or (cool-ai-session-system session) "") #'text-mode
     "What Claude is told first. Empty for its own words"
     (lambda (text)
       (let ((text (string-trim text)))
         (cool-ai-session-set-system session
                                     (unless (string-empty-p text) text)))))))

;;;; The mode

(defun cool-ai-dock--at-edge (command first)
  "Return a binding for COMMAND that only holds at an edge of the composer.
That is its first line with FIRST non-nil, and its last one without."
  `(menu-item
    "" ,command
    :filter ,(lambda (command)
               (and (cool-ai-dock-in-input-p)
                    (if first
                        (<= (line-beginning-position)
                            (cool-ai-session-input cool-ai-this-session))
                      (= (line-end-position) (point-max)))
                    command))))

;;;; The mouse

(defun cool-ai-insert-code (code)
  "Put CODE where the user was before the session.
It takes the place of what is selected there."
  (pcase-let ((`(,buffer . ,window) (cool-ai-emacs-where)))
    (when (cool-ai-buffer-p buffer) (user-error "There is no other buffer"))
    (if window (select-window window) (pop-to-buffer buffer))
    (barf-if-buffer-read-only)
    (when (use-region-p) (delete-region (region-beginning) (region-end)))
    (let* ((column (and (string-blank-p (buffer-substring
                                         (line-beginning-position) (point)))
                        (current-column)))
           (start (if column (line-beginning-position) (point)))
           (lines (split-string (string-trim-right code) "\n")))
      ;; It goes in as far as the line that it is put on.
      (if (not column) (insert (string-join lines "\n"))
        (let ((own (apply #'min 1000
                          (mapcar (lambda (line)
                                    (string-match "[^ ]" line))
                                  (seq-remove #'string-blank-p lines)))))
          (delete-region start (point))
          (dolist (line lines)
            (unless (string-blank-p line)
              (indent-to column)
              (insert (substring line own)))
            (insert "\n"))
          (if (looking-at-p "[ \t]*$") (delete-char -1)
            (indent-to column))))
      (push-mark start t)
      (cool-ai-flash start (point))
      (message "Inserted in %s, C-x C-x goes to its start" (buffer-name)))))

(defun cool-ai-dock--menu-items (session position)
  "Return what can be done with what is at POSITION in SESSION.
That is a list of (LABEL FUNCTION), with nil for a line between."
  (let* ((code (get-text-property position 'cool-ai-code))
         (mode (get-text-property position 'cool-ai-mode))
         (step (get-text-property position 'cool-ai-step))
         (block (get-text-property position 'cool-ai-block))
         (kind (and block (cool-ai-block-kind block)))
         (there (car (cool-ai-emacs-where)))
         (act (lambda (what)
                (lambda () (cool-ai-session-message-menu session block what)))))
    (append
     (when code
       `(("Copy This Code" ,(lambda () (kill-new code) (message "Copied")))
         ("Open This Code in a Buffer"
          ,(lambda () (cool-ai-open-code code mode)))
         ,@(unless (or (cool-ai-buffer-p there)
                       (buffer-local-value 'buffer-read-only there))
             (list (list (format "Insert This Code in %s" (buffer-name there))
                         (lambda () (cool-ai-insert-code code)))))
         nil))
     (cond
      ((and (eq kind 'user) (cool-ai-block-get block :id))
       `(("Copy This Message" ,(funcall act 'copy))
         ("Edit This Message" ,(funcall act 'edit))
         ("Rewind to Before This Message..." ,(funcall act 'rewind))
         ("Fork from Here" ,(funcall act 'fork)) nil))
      ((eq kind 'answer)
       `(("Copy This Answer" ,(funcall act 'copy)) nil))
      ((eq kind 'turn)
       `(("Copy the Answer" ,(funcall act 'copy))
         ("Ask Again" ,(funcall act 'again)) nil))
      (step
       `(("Show All of This Step, or Less"
          ,(lambda () (cool-ai-thread-toggle
                       session (cdr (gethash (cool-ai-step-id step)
                                             (cool-ai-session-steps session)))
                       (cool-ai-step-id step))))
         nil)))
     (when (cool-ai-session-busy-p session) '(("Stop Claude" cool-ai-stop)))
     (when (cool-ai-session-files session)
       '(("What Claude Changed" cool-ai-changes)))
     '(("Rewind..." cool-ai-rewind) ("Old Conversations" cool-ai-sessions)
       ("A New Conversation" cool-ai-clear) ("Show More or Less" cool-ai-zoom)
       ("Settings" cool-ai-settings) ("Keys and Commands" cool-ai-help)))))

(defun cool-ai-dock-context-menu (menu click)
  "Return MENU with what can be done with what CLICK is on in a session.
That comes first, before what each buffer has."
  (if-let* ((session cool-ai-this-session))
      (let ((position (posn-point (event-start click))) (number 0))
        (append
         ;; The word ‘keymap’ and the title.
         (seq-take-while #'atom menu)
         (mapcar
          (lambda (item)
            (cons (intern (format "cool-ai-%d" (cl-incf number)))
                  (pcase item
                    (`(,label ,function)
                     (list 'menu-item label
                           (if (commandp function) function
                             (lambda () (interactive) (funcall function)))))
                    (_ menu-bar-separator))))
          (append (cool-ai-dock--menu-items
                   session (if (integerp position) position (point)))
                  '(nil)))
         (seq-drop-while #'atom menu)))
    menu))

(defvar cool-ai-session-mode-map
  (let ((map (make-sparse-keymap)))
    (pcase-dolist
        (`(,key ,command)
         '(("C-j" cool-ai-newline) ("C-d" cool-ai-delete-or-exit)
           ("TAB" cool-ai-tab) ("<backtab>" cool-ai-backtab)
           ("M-p" cool-ai-previous-input) ("M-n" cool-ai-next-input)
           ("M-r" cool-ai-history) ("C-c ?" cool-ai-help)
           ("C-c C-c" cool-ai-stop-or-send) ("C-c C-u" cool-ai-kill-input)
           ("C-c C-l" cool-ai-clear) ("C-c C-s" cool-ai-settings)
           ("C-c C-m" cool-ai-model) ("C-c C-e" cool-ai-effort)
           ("C-c +" cool-ai-smarter) ("C-c =" cool-ai-smarter)
           ("C-c -" cool-ai-cheaper) ("C-c C-a" cool-ai-auto)
           ("C-c C-t" cool-ai-rules) ("C-c C-k" cool-ai-lock)
           ("C-c C-d" cool-ai-directory) ("C-c C-o" cool-ai-changes)
           ("C-c C-r" cool-ai-again) ("C-c C-w" cool-ai-copy)
           ("C-c C-p" cool-ai-previous-message) ("C-c C-n" cool-ai-next-message)
           ("C-c C-b" cool-ai-rewind) ("C-c C-f" cool-ai-fork)
           ("C-c C-z" cool-ai-zoom) ("C-c C-v" cool-ai-context)
           ("C-c C-x" cool-ai-emacs-code) ("C-c C-i" cool-ai-emacs-info)
           ("C-c C-j" cool-ai-switch) ("C-c C-g" cool-ai-beside)
           ("C-c C-y" cool-ai-yes) ("C-c @" cool-ai-attach)))
      (define-key map (kbd key) command))
    (define-key map (kbd "<up>")
                (cool-ai-dock--at-edge #'cool-ai-previous-input t))
    (define-key map (kbd "<down>")
                (cool-ai-dock--at-edge #'cool-ai-next-input nil))
    (define-key map [remap save-buffer] #'cool-ai-save)
    (define-key map [remap yank] #'cool-ai-yank)
    ;; The menu of the right button, whether Emacs has it on or not.
    (define-key map [down-mouse-3]
                (list 'menu-item "" (make-sparse-keymap)
                      :filter (lambda (_) (context-menu-map))))
    (define-key map [mouse-3] #'ignore)
    map)
  "Keys in a session.")

(defun cool-ai-dock--width ()
  "Return how many columns the text of this buffer has."
  (let ((window (get-buffer-window nil t)))
    (if window (window-body-width window) (min 80 (or cool-ai-width 80)))))

(defun cool-ai-dock--fit (&optional _)
  "Center the text of this buffer in its windows, and draw it that wide."
  (when-let* ((session cool-ai-this-session))
    (dolist (window (get-buffer-window-list nil nil t))
      (let* ((margins (window-margins window))
             (total (+ (window-body-width window) (or (car margins) 0)
                       (or (cdr margins) 0)))
             (side (if (and cool-ai-width (> total cool-ai-width))
                       (/ (- total cool-ai-width) 2)
                     0)))
        (unless (= side (or (car margins) 0))
          (set-window-margins window side side))))
    (let ((width (cool-ai-dock--width)))
      (unless (= width (cool-ai-session-width session))
        (setf (cool-ai-session-width session) width)
        (let ((timer (cool-ai-session-get session :fit)))
          (when timer (cancel-timer timer)))
        (cool-ai-session-put
         session :fit
         (run-at-time 0.15 nil
                      (lambda ()
                        (when (cool-ai-session-live-p session)
                          (cool-ai-thread-redraw session)))))))))

(defun cool-ai-dock--look-changed ()
  "Draw all sessions again, the way the options say now."
  (dolist (session (cool-ai-live-sessions))
    (cool-ai-in-session session
      (setq line-spacing cool-ai-line-spacing)
      (cool-ai-dock--fit)
      (cool-ai-thread-redraw session))))

(add-hook 'cool-ai-look-hook #'cool-ai-dock--look-changed)

(defun cool-ai-dock--after-command ()
  "Keep the composer and its menu right after each command."
  (when-let* ((session cool-ai-this-session))
    (with-demoted-errors "cool-ai: %S"
      (cool-ai-dock--menu-update)
      (cool-ai-dock--decorate)
      (when (eq (window-buffer) (current-buffer))
        (cool-ai-session-use session)
        (setf (cool-ai-session-unseen session) nil)
        (when (and (cool-ai-session-get session :below)
                   (or (cool-ai-dock-in-input-p)
                       (pos-visible-in-window-p (point-max))))
          (cool-ai-session-put session :below nil)
          (force-mode-line-update))))))

(defun cool-ai-dock--close ()
  "End the session of this buffer, which is about to be killed."
  (when cool-ai-this-session (cool-ai-session-close cool-ai-this-session)))

(defun cool-ai-dock--may-close ()
  "Return non-nil if this buffer can be killed."
  (or (not (and cool-ai-this-session
                (cool-ai-session-busy-p cool-ai-this-session)))
      noninteractive
      (yes-or-no-p "Claude is still busy. End the session? ")))

(defun cool-ai-dock--copied (beg end &optional delete)
  "Return the text between BEG and END, and delete it with DELETE non-nil.
Nothing of how it looks here belongs into other buffers."
  (prog1 (buffer-substring-no-properties beg end)
    (when delete (delete-region beg end))))

(defun cool-ai-dock--display-table ()
  "Return a display table without signs at the ends of the lines."
  (let ((table (make-display-table)))
    (set-display-table-slot table 'wrap ?\s)
    (set-display-table-slot table 'truncation ?\s)
    table))

(define-derived-mode cool-ai-session-mode nil "Cool-AI"
  "Mode for a conversation with Claude.

Write below, RET sends it. What Claude says and does shows above. All
that can be clicked can be reached with TAB and pressed with RET.

\\{cool-ai-session-mode-map}"
  :interactive nil
  (setq-local truncate-lines nil truncate-partial-width-windows nil word-wrap t
              line-spacing cool-ai-line-spacing
              scroll-conservatively 101 scroll-margin 0
              scroll-step 0 maximum-scroll-margin 0
              ;; Without any, a column would be kept free for signs.
              left-fringe-width 1 right-fringe-width 1
              fringe-indicator-alist '((continuation nil nil)
                                       (truncation nil nil))
              buffer-display-table (cool-ai-dock--display-table)
              nobreak-char-display nil
              header-line-format '(:eval (cool-ai-dock--header))
              bidi-paragraph-direction 'left-to-right
              bidi-inhibit-bpa t
              show-trailing-whitespace nil
              filter-buffer-substring-function #'cool-ai-dock--copied
              global-hl-line-mode nil
              indent-tabs-mode nil
              completion-at-point-functions nil
              dnd-protocol-alist '(("^file:" . cool-ai-dock--drop))
              evil-insert-state-modes
              (cons 'cool-ai-session-mode
                    (bound-and-true-p evil-insert-state-modes)))
  (cool-ai-look-setup)
  (dolist (face '(header-line header-line-active header-line-inactive))
    (when (facep face) (face-remap-add-relative face 'cool-ai-bar)))
  (face-remap-add-relative 'fringe 'default)
  (buffer-enable-undo)
  (add-hook 'cool-ai-thread-drawn-hook #'cool-ai-dock--decorate nil t)
  (add-hook 'cool-ai-thread-drawn-hook #'cool-ai-session-notice 50 t)
  (add-hook 'post-command-hook #'cool-ai-dock--after-command nil t)
  (add-hook 'post-command-hook #'cool-ai-look-light nil t)
  (add-hook 'context-menu-functions #'cool-ai-dock-context-menu 90 t)
  (add-hook 'window-configuration-change-hook #'cool-ai-dock--fit nil t)
  (add-hook 'window-size-change-functions #'cool-ai-dock--fit nil t)
  (add-hook 'kill-buffer-hook #'cool-ai-dock--close nil t)
  (add-hook 'kill-buffer-query-functions #'cool-ai-dock--may-close nil t)
  (add-hook 'after-change-major-mode-hook #'cool-ai-dock--no-numbers 90 t))

(defun cool-ai-dock--no-numbers ()
  "Turn off what global modes put at the sides of a session."
  (when (bound-and-true-p display-line-numbers-mode)
    (display-line-numbers-mode -1)))

;; In the normal state of Evil the keys on the thread would be its own.
(with-eval-after-load 'evil
  (advice-add 'evil-delete :around #'cool-ai-dock--evil-delete)
  (evil-define-key* '(normal motion) cool-ai-session-mode-map
    (kbd "TAB") #'cool-ai-tab (kbd "<backtab>") #'cool-ai-backtab
    (kbd "RET") #'cool-ai-dock-press
    "gj" #'cool-ai-next-message "gk" #'cool-ai-previous-message
    "]]" #'cool-ai-next-message "[[" #'cool-ai-previous-message))

(defun cool-ai-dock--evil-delete (function beg end &rest more)
  "Call FUNCTION, ‘evil-delete’, with BEG, END and MORE.
With the last line of a buffer it deletes the end of the line before
it too. Above the composer that can’t be changed, so it sees only that."
  (let ((input (and cool-ai-this-session
                    (cool-ai-session-input cool-ai-this-session))))
    (save-restriction
      (when (and input (>= beg input))
        (narrow-to-region input (point-max)))
      (apply function beg end more))))

(defun cool-ai-dock-press ()
  "Press the button at point, or go to the composer."
  (interactive)
  (if (get-char-property (point) 'cool-ai-action) (cool-ai-button-press)
    (cool-ai-thread-goto-input)
    (when (fboundp 'evil-insert-state) (evil-insert-state))))

(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables 'cool-ai-history))

(provide 'cool-ai-dock)
;;; cool-ai-dock.el ends here
