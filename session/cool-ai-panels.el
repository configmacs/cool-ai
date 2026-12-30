;;; cool-ai-panels.el --- Pages beside a session  -*- lexical-binding: t; -*-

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

;; A panel is a page beside a session: its settings, what is used of the plan,
;; the changes, what runs beside, old conversations, rules, servers, memory,
;; skills, hooks and help. All of it is text with buttons. TAB goes to the next
;; one, RET presses it, g looks again, and q closes the panel.
;;
;; A panel is made with ‘cool-ai-panel-open’. It has a function that returns its
;; text, and maybe one that gets what is in it first.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'cool-ai-claude)
(require 'cool-ai-look)
(require 'cool-ai-markdown)
(require 'cool-ai-emacs)
(require 'cool-ai-steps)
(require 'cool-ai-thread)
(require 'cool-ai-session)
(require 'cool-ai-cards)
(require 'cool-ai-dock)

(declare-function evil-define-key* "ext:evil-core")
(declare-function ediff-buffers "ediff")
(declare-function vc-root-diff "vc")
(defvar cool-ai-version)

(defcustom cool-ai-panel-display-action
  '((display-buffer-reuse-mode-window cool-ai-panel-display
                                      display-buffer-use-some-window)
    (mode . cool-ai-panel-mode))
  "How panels are shown, as for ‘display-buffer’."
  :type 'sexp
  :group 'cool-ai)

(defun cool-ai-panel-display (buffer alist)
  "Show BUFFER, a panel, where there is room for it.
That is at the right of the selected window if that is wide enough,
else in the window beside it, below it or in its place. ALIST is as
for ‘display-buffer’."
  (let* ((width (window-total-width))
         (beside (seq-find (lambda (window)
                             (and window (>= (window-total-width window) 50)
                                  (not (window-dedicated-p window))))
                           (list (window-in-direction 'right)
                                 (window-in-direction 'left)))))
    (cond ((window-dedicated-p) nil)
          ((>= width 110)
           (display-buffer-in-direction
            buffer (append (list '(direction . right)
                                 (cons 'window-width
                                       (min 90 (max 50 (round width 2.4)))))
                           alist)))
          (beside (display-buffer-in-previous-window
                   buffer (cons (cons 'previous-window beside) alist)))
          ((>= (window-total-height) 36)
           (display-buffer-below-selected
            buffer (cons '(window-height . 0.5) alist)))
          (t (display-buffer-same-window buffer alist)))))

;;;; Panels

(defvar-local cool-ai-panel--name nil
  "What this panel is called.")

(defvar-local cool-ai-panel--draw nil
  "Function that returns the text of this panel.")

(defvar-local cool-ai-panel--load nil
  "Function that gets what is in this panel, or nil.
It is called with a function to call when that is there.")

(defvar-local cool-ai-panel--fresh nil
  "Non-nil as long as nothing was done in this panel.")

(defvar-local cool-ai-panel--timer nil
  "Timer that has this panel looked at again, or nil.")
(put 'cool-ai-panel--timer 'permanent-local t)

(defvar cool-ai-panel--by-itself nil
  "Non-nil while a panel looks again without the user asking for it.
A claude that ended isn’t started again for that.")

(defvar-local cool-ai-panel-data nil
  "What this panel shows, a property list.")

(defun cool-ai-panel-get (key)
  "Return what this panel has at KEY."
  (plist-get cool-ai-panel-data key))

(defun cool-ai-panel-put (key value)
  "Remember VALUE at KEY in this panel."
  (setq cool-ai-panel-data (plist-put cool-ai-panel-data key value))
  value)

(defvar cool-ai-panel-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'cool-ai-next-button)
    (define-key map (kbd "<backtab>") #'cool-ai-previous-button)
    (define-key map "g" #'cool-ai-panel-reload)
    (define-key map "q" #'quit-window)
    map)
  "Keys in panels.")

(define-derived-mode cool-ai-panel-mode special-mode "Cool-AI Panel"
  "Mode for what is shown beside a session.

\\{cool-ai-panel-mode-map}"
  :interactive nil
  (cool-ai-look-setup)
  (setq-local truncate-lines nil truncate-partial-width-windows nil word-wrap t
              line-spacing cool-ai-line-spacing
              left-fringe-width 1 right-fringe-width 1
              fringe-indicator-alist '((continuation nil nil)
                                       (truncation nil nil))
              buffer-display-table (cool-ai-dock--display-table)
              nobreak-char-display nil
              bidi-paragraph-direction 'left-to-right
              cursor-in-non-selected-windows nil
              show-trailing-whitespace nil
              global-hl-line-mode nil
              filter-buffer-substring-function #'cool-ai-dock--copied
              header-line-format '(:eval (cool-ai-panel--header))
              revert-buffer-function (lambda (&rest _) (cool-ai-panel-reload)))
  (dolist (face '(header-line header-line-active header-line-inactive))
    (when (facep face) (face-remap-add-relative face 'cool-ai-bar)))
  (face-remap-add-relative 'fringe 'default)
  (add-hook 'pre-command-hook
            (lambda () (setq cool-ai-panel--fresh nil)) nil t)
  (add-hook 'post-command-hook #'cool-ai-look-light nil t)
  (add-hook 'after-change-major-mode-hook #'cool-ai-dock--no-numbers 90 t))

(with-eval-after-load 'evil
  (evil-define-key* '(normal motion) cool-ai-panel-mode-map
    (kbd "TAB") #'cool-ai-next-button
    (kbd "<backtab>") #'cool-ai-previous-button
    (kbd "RET") #'cool-ai-button-press "gr" #'cool-ai-panel-reload
    "q" #'quit-window))

(defun cool-ai-previous-button (&optional count)
  "Go to the button before point, or COUNT further."
  (interactive "p")
  (cool-ai-next-button (- (or count 1))))

(defun cool-ai-panel--header ()
  "Return the line at the top of this panel."
  (let ((right (concat (cool-ai-link-text "close" #'quit-window "Close it (q)"
                                          'cool-ai-dim)
                       "  ")))
    (concat "  " (propertize (or cool-ai-panel--name "") 'face 'cool-ai-strong)
            (if (cool-ai-session-live-p cool-ai-this-session)
                (propertize
                 (concat "   " (string-replace
                                "%" "%%" (cool-ai-one-line
                                          (cool-ai-session-label
                                           cool-ai-this-session)
                                          (max 8 (- (window-width) 26)))))
                 'face 'cool-ai-dim)
              "")
            (cool-ai-look-right right))))

(defun cool-ai-panel-open (name session draw &optional load data)
  "Show the panel NAME of SESSION, which may be nil.
DRAW returns its text. LOAD, if not nil, gets what is in it and calls
its argument when that is there. DATA is what it has from the start."
  (let ((buffer (get-buffer-create (format "*cool-ai %s*"
                                           (downcase name)))))
    (with-current-buffer buffer
      (cool-ai-panel--look-later nil)
      (cool-ai-panel-mode)
      (setq cool-ai-this-session session
            cool-ai-panel--name name
            cool-ai-panel--draw draw
            cool-ai-panel--load load
            cool-ai-panel--fresh t
            cool-ai-panel-data data
            default-directory (if session (cool-ai-session-directory session)
                                default-directory)))
    (let ((window (display-buffer buffer cool-ai-panel-display-action)))
      (select-window window)
      (cool-ai-panel-redraw)
      (when load (cool-ai-panel-reload)))
    buffer))

(defun cool-ai-panel--first ()
  "Go to the first button of this panel, if there is one yet."
  (let ((place (next-single-char-property-change (point-min) 'cool-ai-action)))
    (goto-char (if (< place (point-max)) place (point-min)))
    (when-let* ((window (get-buffer-window nil t)))
      (set-window-start window (point-min))
      (set-window-point window (point)))))

(defun cool-ai-panel-redraw (&optional buffer)
  "Draw the panel in BUFFER again, by default the current one."
  (let ((buffer (or buffer (current-buffer))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let* ((inhibit-read-only t)
               (place (lambda (pos)
                        (save-excursion
                          (goto-char pos)
                          (cons (line-number-at-pos)
                                (- pos (line-beginning-position))))))
               (find (lambda (place)
                       (save-excursion
                         (goto-char (point-min))
                         (forward-line (1- (car place)))
                         (min (line-end-position) (+ (point) (cdr place))))))
               (here (funcall place (point)))
               (windows (mapcar (lambda (window)
                                  (list window
                                        (funcall place (window-start window))
                                        (funcall place (window-point window))))
                                (get-buffer-window-list buffer nil t)))
               (text (funcall cool-ai-panel--draw)))
          (erase-buffer)
          (insert (cool-ai--indented (concat "\n" text) "  " "  "))
          (goto-char (funcall find here))
          (pcase-dolist (`(,window ,start ,point) windows)
            (set-window-start window (funcall find start) t)
            (set-window-point window (funcall find point)))
          (when cool-ai-panel--fresh (cool-ai-panel--first))
          (set-buffer-modified-p nil))))))

(defun cool-ai-panel-reload (&optional by-itself)
  "Look again at what this panel shows.
BY-ITSELF is non-nil if that isn’t because the user wants it."
  (interactive nil cool-ai-panel-mode)
  (let ((buffer (current-buffer)) (cool-ai-panel--by-itself by-itself))
    (if cool-ai-panel--load
        (funcall cool-ai-panel--load
                 (lambda () (cool-ai-panel-redraw buffer)))
      (cool-ai-panel-redraw buffer))))

(defun cool-ai-panel--look-later (seconds)
  "Look again at what this panel shows after SECONDS, if the user sees it.
That is instead of the last time this was called, and with nil for
SECONDS not at all."
  (when cool-ai-panel--timer (cancel-timer cool-ai-panel--timer))
  (setq cool-ai-panel--timer
        (when seconds
          (let ((panel (current-buffer)))
            (run-at-time seconds nil
                         (lambda ()
                           (when (get-buffer-window panel 'visible)
                             (with-current-buffer panel
                               (setq cool-ai-panel--timer nil)
                               (cool-ai-panel-reload t)))))))))

(defun cool-ai-panels-follow (session)
  "Look again at what panels that are visible show of SESSION."
  (dolist (buffer (buffer-list))
    (when (and (eq (buffer-local-value 'major-mode buffer) 'cool-ai-panel-mode)
               (get-buffer-window buffer 'visible))
      (with-current-buffer buffer
        (when (if (eq cool-ai-this-session session)
                  ;; That one asks the web each time.
                  (not (equal cool-ai-panel--name "Usage"))
                (equal cool-ai-panel--name "Sessions"))
          (cool-ai-panel-reload t))))))

(add-hook 'cool-ai-change-functions #'cool-ai-panels-follow)

(defun cool-ai-panels--look-changed ()
  "Draw all panels again, the way the options say now."
  (dolist (buffer (buffer-list))
    (when (eq (buffer-local-value 'major-mode buffer) 'cool-ai-panel-mode)
      (with-current-buffer buffer
        (setq line-spacing cool-ai-line-spacing)
        (cool-ai-panel-redraw)))))

(add-hook 'cool-ai-look-hook #'cool-ai-panels--look-changed)

(defun cool-ai-panel--do (function &optional reload)
  "Return a function for a button that calls FUNCTION, then draws the panel.
With RELOAD non-nil what is in it is looked at again."
  (let ((buffer (current-buffer)))
    (lambda ()
      (funcall function)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (if reload (cool-ai-panel-reload) (cool-ai-panel-redraw)))))))

(defun cool-ai-panel--ask (session request key done)
  "Ask the claude of SESSION for REQUEST and keep it at KEY here, then DONE.
One that ended is started again, but only if the user wants to look. An
answer isn’t kept if this was before the time at :until in this panel."
  (let* ((panel (current-buffer))
         (state (cool-ai-session-state session))
         (waits (cool-ai-panel-get :waits))
         (now (current-time))
         ;; By then the panel may be one of another session.
         (here (lambda (function)
                 (when (and (buffer-live-p panel)
                            (eq session (buffer-local-value
                                         'cool-ai-this-session panel)))
                   (with-current-buffer panel (funcall function))))))
    (cond
     ((not (memq state '(starting ended)))
      (cool-ai-session-request
       session request
       (lambda (answer error)
         (funcall here
                  (lambda ()
                    (cool-ai-panel-put :error error)
                    (when (and answer
                               (time-less-p (or (cool-ai-panel-get :until) 0)
                                            now))
                      (cool-ai-panel-put key answer))
                    (funcall done))))))
     ((and (eq state 'ended) cool-ai-panel--by-itself)
      (cool-ai-panel-put :error "Claude ended")
      (funcall done))
     (t
      (cool-ai-panel-put :error nil)
      (cond ((not (memq key waits))
             (cool-ai-panel-put :waits (cons key waits))
             (cool-ai-session-when-ready
              session
              (lambda ()
                (funcall here (lambda ()
                                (cool-ai-panel-put
                                 :waits (remq key (cool-ai-panel-get :waits)))
                                (cool-ai-panel--ask session request key
                                                    done))))))
            ((eq state 'ended) (cool-ai-session-restart session)))
      (when (eq (cool-ai-session-state session) 'ended)
        (cool-ai-panel-put :error "Claude ended"))
      (funcall done)))))

;; What panels are made of

(defun cool-ai-panel--head (text &optional right)
  "Return TEXT as a heading, with RIGHT at the right."
  (concat (propertize text 'face 'cool-ai-heading-3)
          (if right (cool-ai-look-right (concat right "  ")) "")
          "\n"))

(defun cool-ai-panel--row (label text &optional width)
  "Return LABEL and TEXT beside it, in columns.
WIDTH is that of the first one, 14 by default."
  (let* ((width (or width 14))
         (label (truncate-string-to-width label (1- width) nil ?\s)))
    (add-face-text-property 0 (length label) 'cool-ai-dim t label)
    (cool-ai--indented (concat label " " text "\n")
                       "" (make-string width ?\s))))

(defun cool-ai-panel--room (&optional used)
  "Return how many columns of this panel are left when USED are used."
  (max 12 (- (if-let* ((window (get-buffer-window nil t)))
                 (window-width window)
               60)
             5 (or used 0))))

(defun cool-ai-panel--dim (text)
  "Return TEXT as a line that matters less."
  (propertize (concat text "\n") 'face 'cool-ai-dim))

(defun cool-ai-panel--error ()
  "Return what went wrong as this panel was filled, or an empty string."
  (if-let* ((error (cool-ai-panel-get :error)))
      (propertize (concat (string-trim (format "%s" error)) "\n\n")
                  'face 'cool-ai-bad)
    ""))

(defun cool-ai-panel--wait (key)
  "Return a line that says to wait, unless this panel has something at KEY."
  (if (or (cool-ai-panel-get key) (cool-ai-panel-get :error)) ""
    (cool-ai-panel--dim "One moment…")))

;;;; Settings

(defun cool-ai-panel--save (variable value)
  "Set VARIABLE, an option, to VALUE for good."
  (condition-case problem
      (customize-save-variable variable value)
    ;; It is set by now, but there may be no place to keep it.
    (error (message "This isn’t saved: %s" (error-message-string problem)))))

(defun cool-ai-panel--setting (label variable choices get set)
  "Return a row to choose the setting LABEL from CHOICES.
Those are as for ‘cool-ai-choices’. VARIABLE is the option for new
sessions. GET and SET are called with the session, and SET with a
value too. Without a session the option itself is what is set."
  (let* ((session cool-ai-this-session)
         (usual (symbol-value variable))
         (now (if session (funcall get session) usual)))
    (cool-ai-panel--row
     label
     (concat
      (cool-ai-choices
       choices now
       (lambda (value)
         (funcall (cool-ai-panel--do
                   (lambda ()
                     (if session (funcall set session value)
                       (cool-ai-panel--save variable value)))))))
      (if (or (null session) (equal now usual)) ""
        (concat "  "
                (cool-ai-link-text
                 "keep"
                 (cool-ai-panel--do (lambda ()
                                      (cool-ai-panel--save variable now)))
                 "Use this for new sessions too" 'cool-ai-link)))))))

(defun cool-ai-panel--switch (label variable help)
  "Return a row to turn the option VARIABLE on or off.
LABEL is its name and HELP what it does."
  (cool-ai-panel--row
   label
   (cool-ai-link-text
    (concat (if (symbol-value variable) "● " "○ ") help)
    (cool-ai-panel--do (lambda ()
                         (cool-ai-panel--save variable
                                              (not (symbol-value variable)))))
    "Click to change it"
    (if (symbol-value variable) 'cool-ai-choice-on 'cool-ai-choice))))

(defun cool-ai-panel--links (links)
  "Return LINKS, each (LABEL COMMAND [HELP]), as a line."
  (concat (mapconcat
           (pcase-lambda (`(,label ,command ,help))
             (cool-ai-link-text label (lambda () (call-interactively command))
                                help 'cool-ai-button))
           links "   ")
          "\n"))

(defun cool-ai-panel--settings ()
  "Return the text of the settings."
  (let* ((session cool-ai-this-session)
         (permission '((always "always") (ask "ask me") (never "never")))
         (models
          (mapcar (lambda (model)
                    (let ((value (cool-ai-get model :value)))
                      (if (equal value "default")
                          (list nil "usual" (cool-ai-get model :description))
                        (list value (or (cool-ai-get model :displayName) value)
                              (cool-ai-get model :description)))))
                  (cool-ai-session-models session))))
    (concat
     (if session ""
       (concat (cool-ai-panel--dim "This is for new sessions.") "\n"))
     (cool-ai-panel--head "Claude")
     (cool-ai-panel--setting
      "Model" 'cool-ai-default-model models
      #'cool-ai-session-model #'cool-ai-session-set-model)
     (cool-ai-panel--setting
      "Effort" 'cool-ai-default-effort
      (cons '(nil "usual")
            (mapcar (lambda (level) (list level level))
                    '("low" "medium" "high" "xhigh" "max")))
      #'cool-ai-session-effort #'cool-ai-session-set-effort)
     (cool-ai-panel--setting
      "By message" 'cool-ai-default-auto
      '((nil "always the same") (t "as each message needs"))
      #'cool-ai-session-auto
      (lambda (session value) (setf (cool-ai-session-auto session) value)))
     "\n"
     (cool-ai-panel--head "What Claude may do")
     (cool-ai-panel--setting
      "Files, shell" 'cool-ai-default-mode
      (mapcar (pcase-lambda (`(,mode ,label ,help ,_))
                (list (unless (equal mode "default") mode) (downcase label)
                      help))
              cool-ai-modes)
      (lambda (session)
        (let ((mode (cool-ai-session-permission-mode session)))
          (unless (equal mode "default") mode)))
      (lambda (session mode)
        (cool-ai-session-set-mode session (or mode "default"))))
     (cool-ai-panel--setting
      "Look at Emacs" 'cool-ai-emacs-info permission #'cool-ai-session-info
      (lambda (session value) (setf (cool-ai-session-info session) value)))
     (cool-ai-panel--setting
      "Run Lisp" 'cool-ai-emacs-code permission #'cool-ai-session-code
      (lambda (session value) (setf (cool-ai-session-code session) value)))
     (cool-ai-panel--row
      "" (cool-ai-panel--links
          '(("rules" cool-ai-rules "What is allowed, asked about and denied")
            ("servers" cool-ai-servers "Servers with more tools")
            ("hooks" cool-ai-hooks "What runs along")
            ("lock" cool-ai-lock "Only what a rule allows"))))
     (cool-ai-panel--head "What Claude knows")
     (cool-ai-panel--row
      "Where I am"
      (let ((parts (if session (cool-ai-session-parts session)
                     cool-ai-context)))
        (concat
         (mapconcat
          (pcase-lambda (`(,part ,name ,help))
            (cool-ai-link-text
             (concat (if (memq part parts) "● " "○ ") name)
             (cool-ai-panel--do
              (lambda ()
                (if session (cool-ai-dock-toggle-part session part)
                  (cool-ai-panel--save
                   'cool-ai-context (if (memq part parts) (remq part parts)
                                      (cons part parts))))))
             help
             (if (memq part parts) 'cool-ai-choice-on 'cool-ai-choice)))
          cool-ai-dock--parts "  ")
         (if (or (null session)
                 (seq-set-equal-p parts cool-ai-context)) ""
           (concat "  "
                   (cool-ai-link-text
                    "keep" (cool-ai-panel--do
                            (lambda ()
                              (cool-ai-panel--save 'cool-ai-context
                                                   (delq 'none
                                                         (copy-sequence
                                                          parts)))))
                    "Use this for new sessions too" 'cool-ai-link))))))
     (cool-ai-panel--switch "My setup" 'cool-ai-tell-setup
                            "told at the start")
     (cool-ai-panel--row
      "Remembers"
      (cool-ai-choices '((80000 "80k tokens" "The least, for the longest plan")
                         (100000 "100k" "Good for nearly everything")
                         (200000 "200k" "For big things that belong together")
                         (nil "all" "As many as the model can hold"))
                       cool-ai-memory
                       (lambda (value)
                         (funcall (cool-ai-panel--do
                                   (lambda ()
                                     (cool-ai-panel--save 'cool-ai-memory value)
                                     (when session
                                       (cool-ai-session-restart session))))))))
     (cool-ai-panel--switch "After a break" 'cool-ai-gist
                            "goes on with the gist, looks up the rest")
     (cool-ai-panel--row
      "Told first"
      (concat (if (if session (cool-ai-session-system session)
                    cool-ai-system-prompt)
                  "words of yours" "its own words")
              "   "
              (if session (cool-ai-link-text "change" #'cool-ai-system
                                             "Write what it is told"
                                             'cool-ai-link)
                "")))
     (cool-ai-panel--row
      "" (cool-ai-panel--links
          '(("memory" cool-ai-memory "What it always knows")
            ("skills and agents" cool-ai-skills "What it knows how to do"))))
     (if (null session) ""
       (concat
        (cool-ai-panel--head "Where Claude works")
        (cool-ai-panel--row
         "Directory"
         (cool-ai-link-text
          (cool-ai-look-path (cool-ai-session-directory session)
                             (cool-ai-panel--room 14))
          (lambda () (call-interactively #'cool-ai-directory))
          "Click to work in another one" 'cool-ai-object))
        (cool-ai-panel--row
         "And in"
         (concat
          (mapconcat
           (lambda (directory)
             (concat (cool-ai-look-path directory (cool-ai-panel--room 22)) " "
                     (cool-ai-link-text
                      "remove"
                      (cool-ai-panel--do
                       (lambda ()
                         (setf (cool-ai-session-directories session)
                               (delete directory (cool-ai-session-directories
                                                  session)))
                         (cool-ai-session-restart session)))
                      "Don’t work there any more" 'cool-ai-dim)
                     "\n"))
           (cool-ai-session-directories session))
          (cool-ai-link-text "add one"
                             (cool-ai-panel--do
                              (lambda ()
                                (call-interactively #'cool-ai-add-directory)))
                             "Let it work in another directory too"
                             'cool-ai-link)))
        "\n"))
     (cool-ai-panel--head "How it looks")
     (cool-ai-panel--setting
      "Shows" 'cool-ai-zoom
      '((1 "the talk") (2 "the steps too") (3 "everything"))
      #'cool-ai-session-zoom #'cool-ai-thread-zoom)
     (cool-ai-panel--row
      "Width"
      (cool-ai-choices '((90 "narrow") (116 "medium") (150 "wide")
                         (nil "all there is"))
                       cool-ai-width
                       (lambda (value)
                         (funcall (cool-ai-panel--do
                                   (lambda ()
                                     (cool-ai-panel--save 'cool-ai-width
                                                          value)))))))
     (cool-ai-panel--switch "Steps" 'cool-ai-gather-steps
                            "looking around is one line")
     (cool-ai-panel--switch "Changes" 'cool-ai-diff-numbers
                            "with line numbers")
     "\n"
     (cool-ai-panel--head "Help along the way")
     (cool-ai-panel--row
      "Cocreate"
      (let ((on (bound-and-true-p cool-ai-global-cocreate-mode)))
        (cool-ai-link-text
         (concat (if on "● " "○ ") "suggests how to go on while I write")
         (cool-ai-panel--do
          (lambda ()
            (cool-ai-panel--save 'cool-ai-global-cocreate-mode (not on))))
         "Click to change it, in all buffers"
         (if on 'cool-ai-choice-on 'cool-ai-choice))))
     (cool-ai-panel--row
      "Next message"
      (cool-ai-link-text
       (concat (if cool-ai-suggestions "● " "○ ")
               "suggests what to say, for more tokens")
       (cool-ai-panel--do
        (lambda ()
          (cool-ai-panel--save 'cool-ai-suggestions (not cool-ai-suggestions))
          (when session (cool-ai-session-restart session))))
       "It reads the whole conversation once more for that, after each \
answer.\nTAB takes what it suggests"
       (if cool-ai-suggestions 'cool-ai-choice-on 'cool-ai-choice)))
     (cool-ai-panel--switch "Notify me" 'cool-ai-notify
                            "when Claude is done or needs me elsewhere")
     "\n"
     (cool-ai-panel--links
      `(("usage" cool-ai-usage) ("changes" cool-ai-changes)
        ("tasks" cool-ai-tasks) ("sessions" cool-ai-sessions)
        ("help" cool-ai-help) ("log" cool-ai-log)
        ("all options" ,(lambda () (interactive)
                          (customize-group 'cool-ai))))))))

(defun cool-ai-settings ()
  "Show all settings, of the session and for new ones."
  (interactive)
  (cool-ai-panel-open "Settings" (cool-ai-current) #'cool-ai-panel--settings))

;;;; Usage

(defun cool-ai-panel--limit (name limit)
  "Return a row for LIMIT, how much of the plan is used, called NAME."
  (if-let* ((used (cool-ai-get limit :utilization)))
      (cool-ai-panel--row
       name
       (concat (cool-ai-look-gauge (/ used 100.0) 24)
               (format " %d%%" (round used))
               (if-let* ((time (cool-ai-get limit :resets_at)))
                   (propertize
                    (format-time-string
                     (if (> (- (float-time (date-to-time time)) (float-time))
                            72000)
                         "   anew on %A at %H:%M" "   anew at %H:%M")
                     (date-to-time time))
                    'face 'cool-ai-dim)
                 "")))
    ""))

(defun cool-ai-panel--reading (session)
  "Return how much Claude read in the last turn of SESSION, and how."
  (let* ((usage (cool-ai-session-get session :read))
         (steps (plist-get usage :times)))
    (if (null steps) ""
      (concat
       (cool-ai-panel--row
        "Last answer"
        (concat (format "read %s, %s of it kept from before"
                        (cool-ai-plural steps "time")
                        (format "%d%%"
                                (/ (* 100 (plist-get usage :kept))
                                   (max 1 (+ (plist-get usage :kept)
                                             (plist-get usage :new))))))
                (propertize (format "   %s kept, %s new"
                                    (cool-ai-format-count
                                     (plist-get usage :kept))
                                    (cool-ai-format-count
                                     (plist-get usage :new)))
                            'face 'cool-ai-dim)))
       (cool-ai-panel--dim
        (format "What is kept takes a tenth of what is new. That lasts %s, for \
the same model and effort."
                (if (eql (cool-ai-session-get session :cache-for) 300)
                    "5 minutes" "an hour")))
       "\n"))))

(defun cool-ai-panel--usage ()
  "Return the text of the usage."
  (let* ((session cool-ai-this-session)
         (context (cool-ai-panel-get :context))
         (usage (cool-ai-panel-get :usage))
         (total (cool-ai-get context :totalTokens))
         (most (or (cool-ai-memory-room session)
                   (cool-ai-get context :maxTokens)))
         (limits (cool-ai-get usage :rate_limits))
         (categories (append (cool-ai-get context :categories) nil))
         (colors '( font-lock-keyword-face font-lock-function-name-face
                    font-lock-string-face font-lock-constant-face
                    font-lock-type-face font-lock-variable-name-face
                    cool-ai-accent)))
    (concat
     (cool-ai-panel--error)
     (cool-ai-panel--head
      "The conversation"
      (and total (format "%s of %s tokens" (cool-ai-format-count total)
                         (cool-ai-format-count most))))
     (cool-ai-panel--wait :context)
     (when context
       (let* ((used (seq-filter (lambda (part)
                                  (equal (cool-ai-get part :kind) "used"))
                                categories))
              (columns (cool-ai-panel--room 4))
              (rest colors))
         (concat
          (cool-ai-look-gauge (/ total (float most)) columns)
          (format " %d%%\n\n" (round (* 100 (/ total (float most)))))
          (mapconcat
           (lambda (part)
             (cool-ai-panel--row
              (concat (propertize "● " 'face (car rest))
                      (cool-ai-get part :name))
              (prog1 (concat (cool-ai-look-gauge
                              (/ (cool-ai-get part :tokens)
                                 (float (max 1 total)))
                              (min 20 (cool-ai-panel--room 31))
                              (car rest))
                             " " (cool-ai-format-count
                                  (cool-ai-get part :tokens)))
                (setq rest (or (cdr rest) colors)))
              28))
           used)
          "\n"
          (cool-ai-panel--reading session)
          (cool-ai-button (if (eq (cool-ai-memory-light session) 'yes)
                              "Go on with all of it" "Go on with the gist")
                          (cool-ai-panel--do
                           (lambda ()
                             (cool-ai-in-session session (cool-ai-gist))))
                          :help "Emacs makes it, and Claude looks up the rest \
when it needs it.\nThat takes the fewest tokens")
          "  "
          (cool-ai-button "Sum it up" #'cool-ai-compact
                          :help "Claude reads all of it once more, and writes \
down what matters")
          "  "
          (cool-ai-button "New conversation" #'cool-ai-clear
                          :help "Start anew, this one can be resumed")
          "\n\n")))
     (cool-ai-panel--head
      "Your plan" (when-let* ((plan (cool-ai-get usage :subscription_type)))
                    (capitalize plan)))
     (cond
      ((null usage) (cool-ai-panel--wait :usage))
      ((null limits)
       (cool-ai-panel--dim "There is nothing known about limits."))
      (t (concat
          (cool-ai-panel--limit "5 hours" (cool-ai-get limits :five_hour))
          (cool-ai-panel--limit "7 days" (cool-ai-get limits :seven_day))
          (mapconcat (lambda (limit)
                       (cool-ai-panel--limit (cool-ai-get limit :display_name)
                                             limit))
                     (cool-ai-get limits :model_scoped)))))
     "\n"
     (cool-ai-panel--head "This session")
     (cool-ai-panel--row
      "Worth" (concat (cool-ai-format-cost
                       ;; What claude counts has the small models in it too.
                       (max (or (cool-ai-get usage :session :total_cost_usd) 0)
                            (+ (cool-ai-session-cost session)
                               (cool-ai-session-cost-before session))))
                      (propertize "   what it would cost without a plan"
                                  'face 'cool-ai-dim)))
     (when-let* ((milliseconds (cool-ai-get usage :session
                                            :total_api_duration_ms)))
       (cool-ai-panel--row "Claude worked" (cool-ai-format-time
                                            (/ milliseconds 1000.0))))
     (cl-loop for (model use) on (cool-ai-get usage :session :model_usage)
              by #'cddr concat
              (cool-ai-panel--row
               (cool-ai-model-name (substring (symbol-name model) 1))
               (concat (cool-ai-format-cost (cool-ai-get use :costUSD))
                       (propertize
                        (format "   %s in, %s kept, %s out"
                                (cool-ai-format-count
                                 (+ (or (cool-ai-get use :inputTokens) 0)
                                    (or (cool-ai-get
                                         use :cacheCreationInputTokens)
                                        0)))
                                (cool-ai-format-count
                                 (or (cool-ai-get use :cacheReadInputTokens) 0))
                                (cool-ai-format-count
                                 (or (cool-ai-get use :outputTokens) 0)))
                        'face 'cool-ai-dim)))))))

(defun cool-ai-usage ()
  "Show how full the conversation is, and how much of the plan is used."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cool-ai-panel-open
     "Usage" session #'cool-ai-panel--usage
     (lambda (done)
       (cool-ai-panel--ask session '(:subtype "get_context_usage"
                                              :detail "summary")
                           :context done)
       (cool-ai-panel--ask session '(:subtype "get_usage" :skip_behaviors t)
                           :usage done)))))

;;;; Changes

(defun cool-ai-panel--file-now (file)
  "Return what is in FILE now, or an empty string if it isn’t there."
  (if (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string))
    ""))

(defun cool-ai-panel--file-before (entry)
  "Return what was in the file of ENTRY before Claude changed it."
  (string-replace "\r\n" "\n" (or (plist-get (cdr entry) :original) "")))

(defun cool-ai-panel--file-hunks (entry)
  "Return what Claude changed in the file of ENTRY, one of a session."
  (pcase-let ((`(,file . ,data) entry))
    (if (or (plist-get data :original) (plist-get data :created))
        (let* ((known (cool-ai-panel-get :hunks))
               (attributes (file-attributes file))
               (state (list (file-attribute-modification-time attributes)
                            (file-attribute-size attributes)
                            (length (plist-get data :original))))
               (old (cdr (assoc file known))))
          (if (equal state (car old)) (cdr old)
            (let ((hunks (cool-ai-diff-make (cool-ai-panel--file-before entry)
                                            (cool-ai-panel--file-now file))))
              (setf (alist-get file known nil nil #'equal) (cons state hunks))
              (cool-ai-panel-put :hunks known)
              hunks)))
      ;; Of an old conversation only the single changes are known.
      (apply #'vconcat (mapcar #'cool-ai-step-hunks
                               (reverse (plist-get data :steps)))))))

(defun cool-ai-panel--check-saved (file)
  "Signal an error if a buffer has changes for FILE that aren’t saved."
  (when-let* ((buffer (find-buffer-visiting file))
              ((buffer-modified-p buffer)))
    (user-error "%s has unsaved changes" (buffer-name buffer))))

(defun cool-ai-panel--hunk-side (hunk sign)
  "Return the lines of one side of HUNK, each with its newline.
SIGN is ?- for what was there before, and ?+ for what is there now."
  (cl-loop for (line next) on (append (cool-ai-get hunk :lines) nil)
           when (or (string-empty-p line) (memq (aref line 0) (list ?\s sign)))
           collect (concat (if (string-empty-p line) "" (substring line 1))
                           ;; Then the file ends without one.
                           (if (string-prefix-p "\\" (or next "")) "" "\n"))))

(defun cool-ai-panel--take-back-one (session entry hunk)
  "Take back HUNK, one of the changes in the file of ENTRY of SESSION."
  (let* ((file (car entry))
         (lines (cl-loop with text = (cool-ai-panel--file-now file)
                         with pos = 0
                         while (< pos (length text))
                         collect (let ((end (string-search "\n" text pos)))
                                   (substring text pos
                                              (setq pos (if end (1+ end)
                                                          (length text)))))))
         (new (cool-ai-panel--hunk-side hunk ?+))
         ;; Without a line of its own it is after the one it names.
         (start (- (cool-ai-get hunk :newStart) (if new 1 0))))
    (cool-ai-panel--check-saved file)
    (unless (equal (take (length new) (nthcdr start lines)) new)
      (user-error "The file has changed, press g to look again"))
    (when (y-or-n-p "Take this change back? ")
      (let ((text (string-join
                   (append (take start lines)
                           (cool-ai-panel--hunk-side hunk ?-)
                           (nthcdr (+ start (length new)) lines)))))
        (cool-ai-emacs-write-file file text)
        ;; Two changes may be too quick to tell them apart by their time.
        (cool-ai-panel-put :hunks nil)
        (when (equal text (cool-ai-panel--file-before entry))
          (setf (cool-ai-session-files session)
                (delq entry (cool-ai-session-files session)))))
      (cool-ai-session-note session
                            (concat "You took back a change in "
                                    (cool-ai-file-text file))
                            :sign "↶"))))

(defun cool-ai-panel--take-back (session entry)
  "Take back what was changed in the file of ENTRY of SESSION."
  (pcase-let* ((`(,file . ,data) entry)
               (original (plist-get data :original)))
    (cool-ai-panel--check-saved file)
    (when (yes-or-no-p (if original (format "Put %s back as it was? "
                                            (file-name-nondirectory file))
                         (format "Delete %s, which Claude made? "
                                 (file-name-nondirectory file))))
      (if original
          (cool-ai-emacs-write-file file (cool-ai-panel--file-before entry))
        (delete-file file t))
      (setf (cool-ai-session-files session)
            (delq entry (cool-ai-session-files session)))
      (cool-ai-session-note session
                            (concat "You took back the changes in "
                                    (cool-ai-file-text file))
                            :sign "↶"))))

(defun cool-ai-panel--compare (entry)
  "Compare the file of ENTRY of a session with what it was before."
  (pcase-let* ((file (car entry))
               (now (find-file-noselect file))
               (old (get-buffer-create
                     (format "%s before" (file-name-nondirectory file)))))
    (with-current-buffer old
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (cool-ai-panel--file-before entry))
        (delay-mode-hooks (funcall (buffer-local-value 'major-mode now)))
        (font-lock-mode 1)
        (set-buffer-modified-p nil)
        (setq buffer-read-only t)))
    (ediff-buffers old now)))

(defun cool-ai-panel--one-change (session entry hunk)
  "Return the text for HUNK, one of several in the file of ENTRY of SESSION."
  (concat
   (propertize
    (format "line %d"
            (+ (cool-ai-get hunk :newStart)
               (or (seq-position (cool-ai-get hunk :lines) nil
                                 (lambda (line _)
                                   (string-match-p "\\`[-+]" line)))
                   0)))
    'face 'cool-ai-dim)
   (cool-ai-look-right
    (concat (cool-ai-link-text
             "take back"
             (cool-ai-panel--do
              (lambda () (cool-ai-panel--take-back-one session entry hunk)))
             "Take back only this change" 'cool-ai-link)
            "  "))
   "\n"
   (cool-ai-diff-text (vector hunk) (car entry))))

(defun cool-ai-panel--ran-p (session)
  "Return non-nil if Claude ran something in SESSION that may change files.
What such commands did to them isn’t known, other than for its edits."
  (catch 'ran
    (maphash (lambda (_id place)
               (and (null (cool-ai-step-file (car place)))
                    (plist-get (cool-ai-step-describe (car place)) :change)
                    (throw 'ran t)))
             (cool-ai-session-steps session))
    nil))

(defun cool-ai-panel--changes ()
  "Return the text of the changes."
  (let* ((session cool-ai-this-session)
         (only (cool-ai-panel-get :files))
         (entries (reverse (seq-filter
                            (lambda (entry)
                              (or (null only) (member (car entry) only)))
                            (cool-ai-session-files session)))))
    (concat
     (if (null entries)
         (cool-ai-panel--dim "Claude edited no files.")
       (mapconcat
        (lambda (entry)
          (pcase-let* ((`(,file . ,data) entry)
                       (hunks (cool-ai-panel--file-hunks entry))
                       (`(,added . ,removed) (cool-ai-diff-count hunks))
                       (known (or (plist-get data :original)
                                  (plist-get data :created))))
            (concat
             (cool-ai-file-text
              file nil (propertize (file-relative-name file) 'face
                                   'cool-ai-heading-3))
             "  " (if (= 0 added removed)
                      (propertize "as it was" 'face 'cool-ai-dim)
                    (cool-ai-diff-count-text added removed))
             (cool-ai-look-right
              (concat
               (when known
                 (concat
                  (cool-ai-link-text "compare"
                                     (lambda () (cool-ai-panel--compare entry))
                                     "Side by side, change by change"
                                     'cool-ai-link)
                  "  "
                  (cool-ai-link-text
                   "take back"
                   (cool-ai-panel--do
                    (lambda () (cool-ai-panel--take-back session entry)))
                   "Put the file back as it was" 'cool-ai-link)))
               "  "))
             "\n"
             (cond ((= 0 (length hunks)) "")
                   ((and known (length> hunks 1))
                    (mapconcat (lambda (hunk)
                                 (cool-ai-panel--one-change session entry hunk))
                               hunks))
                   (t (cool-ai-diff-text hunks file))))))
        entries "\n"))
     (if (or only (not (cool-ai-panel--ran-p session))) ""
       (concat (if entries "\n" "")
               (cool-ai-panel--dim
                "What its commands changed doesn’t show here.")))
     "\n"
     (cool-ai-panel--links
      `(,@(when only
            `(("all files of the session"
               ,(lambda () (interactive) (cool-ai-changes)))))
        ("all changes of the project"
         ,(lambda () (interactive)
            (let ((default-directory (cool-ai-session-directory session)))
              (vc-root-diff nil)))
         "What version control knows of"))))))

(defun cool-ai-changes (&optional files)
  "Show what Claude edited in this session, or only in FILES."
  (interactive)
  (cool-ai-panel-open "Changes" (cool-ai-current t) #'cool-ai-panel--changes nil
                      (list :files files)))

;;;; Tasks

(defun cool-ai-panel--tasks ()
  "Return the text of what runs beside."
  (let* ((session cool-ai-this-session)
         (tasks (cool-ai-session-tasks session))
         (chosen (cool-ai-panel-get :task))
         (output (cool-ai-panel-get :output)))
    (concat
     (if (null tasks) (cool-ai-panel--dim "Nothing runs beside.")
       (mapconcat
        (pcase-lambda (`(,id . ,task))
          (concat
           (propertize (if (equal id chosen) "◉ " "● ") 'face 'cool-ai-accent)
           (cool-ai-link-text
            (cool-ai-one-line (or (plist-get task :text) id)
                              (cool-ai-panel--room 25))
            (lambda () (cool-ai-panel-task-output session id))
            "Show what it wrote")
           (propertize (concat "  " (cool-ai-format-time
                                     (floor (- (float-time)
                                               (plist-get task :started)))))
                       'face 'cool-ai-dim)
           (cool-ai-look-right
            (concat (cool-ai-link-text
                     "stop" (cool-ai-panel--do
                             (lambda ()
                               (cool-ai-session-request
                                session (list :subtype "stop_task"
                                              :task_id id))))
                     "Stop it" 'cool-ai-link)
                    "  "))
           "\n"))
        tasks))
     (if (null chosen) ""
       (concat
        "\n"
        (cool-ai-panel--head
         (if (assoc chosen tasks) "What it wrote so far" "What it wrote"))
        (let ((text (cool-ai-get output :output)))
          (cond ((null output) (cool-ai-panel--wait :output))
                ((string-blank-p (or text "")) (cool-ai-panel--dim "Nothing."))
                (t (concat
                    (if (eq (cool-ai-get output :truncated) t)
                        (cool-ai-panel--dim "The beginning isn’t shown.") "")
                    (cool-ai-clean-output
                     (string-trim-right
                      (cool-ai-step--without-system text)))
                    "\n")))))))))

(defun cool-ai-panel-task-output (session id)
  "Show what the task ID of SESSION wrote so far, and go on with that."
  (cool-ai-panel-open
   "Tasks" session #'cool-ai-panel--tasks
   (lambda (done)
     (let ((done (lambda ()
                   (funcall done)
                   (when (cool-ai-session-tasks session)
                     (cool-ai-panel--look-later 1.5)))))
       (if (null id) (funcall done)
         (cool-ai-panel--ask
          session (list :subtype "get_task_output" :task_id id) :output
          (lambda ()
            ;; Once it is over, claude forgets it.
            (when (cool-ai-panel-get :output) (cool-ai-panel-put :error nil))
            (funcall done))))))
   (list :task id)))

(defun cool-ai-tasks ()
  "Show what runs beside, and what it writes."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cool-ai-panel-task-output session (car (car (cool-ai-session-tasks
                                                  session))))))

;;;; Sessions

(defun cool-ai-panel--directories ()
  "Return the directories with conversations, as (DIRECTORY TIME).
The last one used is the first."
  (let ((root (expand-file-name "projects/" (cool-ai-config-directory)))
        (seen nil))
    (when (file-directory-p root)
      (cl-loop
       for (folder . attributes)
       in (sort (seq-filter
                 (lambda (entry) (eq t (file-attribute-type (cdr entry))))
                 (directory-files-and-attributes
                  root t directory-files-no-dot-files-regexp t))
                :key (lambda (entry)
                       (float-time (file-attribute-modification-time
                                    (cdr entry))))
                :reverse t)
       for file = (car (directory-files folder t "\\.jsonl\\'" t 1))
       for place = (and file (cool-ai-transcript-place file))
       when (and place (not (member place seen)))
       collect (progn
                 (push place seen)
                 (list place (float-time (file-attribute-modification-time
                                          attributes))))))))

(defun cool-ai-panel--conversation (file time directory &optional text)
  "Return a line for the conversation in FILE, last used at TIME.
It is one of DIRECTORY. With TEXT non-nil show below where it is."
  (when-let* ((title (or (cool-ai-transcript-title file)
                         (cool-ai-transcript-first file)))
              (id (file-name-base file)))
    (concat
     (cool-ai-link-text (cool-ai-one-line title (cool-ai-panel--room 30))
                        (lambda () (cool-ai-dock-go-on id directory))
                        "Go on with this conversation" 'cool-ai-button)
     (propertize (concat "  " (cool-ai-format-ago time)) 'face 'cool-ai-dim)
     (cool-ai-look-right
      (concat
       (cool-ai-link-text "fork"
                          (lambda () (cool-ai-dock-go-on id directory t))
                          "Go on from there, and leave this as it is"
                          'cool-ai-dim)
       "  "
       (cool-ai-link-text "delete"
                          (cool-ai-panel--do
                           (lambda ()
                             (when (yes-or-no-p
                                    (format "Delete “%s” for good? "
                                            (cool-ai-one-line title 50)))
                               (when-let* ((open (cool-ai-session-with-id id)))
                                 (user-error
                                  "It is open, end it first: %s"
                                  (buffer-name (cool-ai-session-buffer open))))
                               (delete-file file t))))
                          "Delete this conversation" 'cool-ai-dim)
       "  "))
     "\n"
     (when text
       (let* ((known (cool-ai-panel-get :places))
              (place (or (cdr (assoc file known))
                         (let ((new (cool-ai-transcript-find file text)))
                           (cool-ai-panel-put :places
                                              (cons (cons file new) known))
                           new))))
         (when place
           (concat "  "
                   (propertize (pcase (car place)
                                 ('user "You  ") ('assistant "Claude  ")
                                 (_ "Seen  "))
                               'face 'cool-ai-faint)
                   (cool-ai-panel--excerpt (cdr place) (cool-ai-panel--room 12))
                   "\n")))))))

(defun cool-ai-panel--excerpt (place width)
  "Return PLACE, as (BEFORE MATCH AFTER), as text at most WIDTH wide."
  (pcase-let* ((`(,before ,match ,after)
                (mapcar (lambda (part) (string-replace "**" "" part)) place))
               (before (string-trim-left before))
               (room (max 0 (- width (string-width match))))
               (left (max (/ room 3) (- room (string-width after))))
               (cut (- (string-width before) left)))
    (concat (propertize (if (> cut 0)
                            (concat "…" (truncate-string-to-width
                                         before (string-width before)
                                         (1+ cut)))
                          before)
                        'face 'cool-ai-dim)
            (propertize match 'face 'cool-ai-strong)
            (propertize (truncate-string-to-width
                         after (- room (min left (string-width before)))
                         nil nil "…")
                        'face 'cool-ai-dim))))

(defun cool-ai-panel--sessions ()
  "Return the text with the open and the old conversations."
  (let* ((directory (cool-ai-panel-get :directory))
         (count (or (cool-ai-panel-get :count) 20))
         (found (cool-ai-panel-get :found))
         (old (or (seq-filter (lambda (entry) (file-exists-p (car entry)))
                              found)
                  (mapcar (lambda (entry) (append entry (list directory)))
                          (cool-ai-transcripts directory))))
         ;; Claude calls them by their true names.
         (here (list directory (file-name-as-directory
                                (file-truename directory))))
         (others (seq-remove
                  (lambda (entry) (member (car entry) here))
                  (or (cool-ai-panel-get :directories)
                      (cool-ai-panel-put :directories
                                         (cool-ai-panel--directories))))))
    (concat
     (cool-ai-panel--head "Open" (cool-ai-link-text "new" (lambda () (cool-ai))
                                                    "Start another session"
                                                    'cool-ai-link))
     (if-let* ((sessions (cool-ai-live-sessions)))
         (mapconcat
          (lambda (session)
            (concat
             (cool-ai-dock-state-dot session) " "
             (cool-ai-link-text (cool-ai-one-line
                                 (or (cool-ai-session-title session)
                                     "New conversation")
                                 (cool-ai-panel--room 45))
                                (lambda () (cool-ai-show session))
                                "Go there" 'cool-ai-button)
             (propertize
              (concat "  " (cool-ai-one-line
                            (file-name-nondirectory
                             (directory-file-name
                              (cool-ai-session-directory session)))
                            20)
                      (cond ((cool-ai-session-cards session) "  waits for you")
                            ((cool-ai-session-busy-p session) "  works")
                            ((cool-ai-session-unseen session) "  done")
                            (t "")))
              'face 'cool-ai-dim)
             (cool-ai-look-right
              (concat (cool-ai-link-text
                       "end" (cool-ai-panel--do
                              (lambda ()
                                (kill-buffer (cool-ai-session-buffer session))))
                       "End this session" 'cool-ai-dim)
                      "  "))
             "\n"))
          sessions)
       (cool-ai-panel--dim "None."))
     "\n"
     (cool-ai-panel--head
      (if found (format "With “%s”" (cool-ai-panel-get :search))
        (concat "In " (cool-ai-look-path directory (cool-ai-panel--room 12))))
      (cool-ai-link-text "search"
                         (lambda () (call-interactively #'cool-ai-search))
                         "Look for something that was said" 'cool-ai-link))
     (mapconcat (pcase-lambda (`(,file ,time ,_size ,where))
                  (or (cool-ai-panel--conversation
                       file time where (and found (cool-ai-panel-get :search)))
                      ""))
                (seq-take old count))
     (cond ((null old) (cool-ai-panel--dim "None."))
           ((length> old count)
            (cool-ai-step-more (- (length old) count) "conversation"
                               (cool-ai-panel--do
                                (lambda ()
                                  (cool-ai-panel-put :count (+ count 40))))))
           (t ""))
     (if (null others) ""
       (concat
        "\n" (cool-ai-panel--head "Elsewhere")
        (mapconcat
         (pcase-lambda (`(,where ,time))
           (concat
            (cool-ai-link-text
             (cool-ai-look-path where (cool-ai-panel--room 14))
             (cool-ai-panel--do
              (lambda ()
                (cool-ai-panel-put :found nil)
                (cool-ai-panel-put :count nil)
                (cool-ai-panel-put :directory where)))
             "Show the conversations there" 'cool-ai-object)
            (propertize (concat "  " (cool-ai-format-ago time) "\n")
                        'face 'cool-ai-dim)))
         (seq-take others 30)))))))

(defun cool-ai-sessions ()
  "Show the open sessions and the old conversations."
  (interactive)
  (let ((session (cool-ai-current)))
    (cool-ai-panel-open
     "Sessions" session #'cool-ai-panel--sessions
     nil (list :directory
               (if session (cool-ai-session-directory session)
                 (or (ignore-errors (cool-ai-session--directory nil))
                     (expand-file-name "~/")))))))

(defun cool-ai-search (text)
  "Show the conversations in which TEXT was said, in all directories."
  (interactive "sSearch in what was said: ")
  (when (string-blank-p text) (user-error "Nothing to search for"))
  (unless (equal cool-ai-panel--name "Sessions") (cool-ai-sessions))
  (let* ((root (expand-file-name "projects/" (cool-ai-config-directory)))
         (files (process-lines-ignore-status
                 "grep" "-rliF" "--include=*.jsonl" "-e"
                 ;; In the files it is written as JSON.
                 (let ((json (decode-coding-string (cool-ai-json-encode text)
                                                   'utf-8)))
                   (substring json 1 -1))
                 root))
         (found (sort (cl-loop
                       for file in files
                       for attributes = (file-attributes file)
                       ;; What agents said is in directories below.
                       when (and attributes
                                 (equal root (file-name-directory
                                              (directory-file-name
                                               (file-name-directory file)))))
                       collect
                       (list file (float-time (file-attribute-modification-time
                                               attributes))
                             0 (or (cool-ai-transcript-place file) "~/")))
                      :key #'cadr :reverse t)))
    (unless found (user-error "Nobody said that"))
    (cool-ai-panel-put :found found)
    (cool-ai-panel-put :places nil)
    (cool-ai-panel-put :search text)
    (cool-ai-panel-redraw)))

;;;; Files with settings

(defun cool-ai-settings-file (place &optional session)
  "Return the file with the settings of claude at PLACE.
That is one of userSettings, projectSettings and localSettings. The
last two are those of the directory of SESSION."
  (let ((directory (if session (cool-ai-session-directory session)
                     default-directory)))
    (pcase place
      ("userSettings" (expand-file-name "settings.json"
                                        (cool-ai-config-directory)))
      ("projectSettings" (expand-file-name ".claude/settings.json" directory))
      (_ (expand-file-name ".claude/settings.local.json" directory)))))

(defun cool-ai-settings-change (file function)
  "Call FUNCTION with the settings in FILE as a hash table, and write them.
All that FUNCTION leaves alone stays as it is."
  (cool-ai-panel--check-saved file)
  (let ((settings (with-temp-buffer
                    (when (file-exists-p file) (insert-file-contents file))
                    (if (string-blank-p (buffer-string))
                        (make-hash-table :test #'equal)
                      (condition-case nil
                          (json-parse-buffer :null-object :null
                                             :false-object :false)
                        (json-parse-error
                         (user-error "%s isn’t right in line %d, correct it"
                                     (abbreviate-file-name file)
                                     (line-number-at-pos)))))))
        (json-encoding-pretty-print t) (json-false :false) (json-null :null)
        (coding-system-for-write 'utf-8-unix))
    (funcall function settings)
    (make-directory (file-name-directory file) t)
    (write-region (concat (json-encode settings) "\n") nil file nil 'silent)
    (when-let* ((buffer (find-buffer-visiting file)))
      (with-current-buffer buffer (revert-buffer t t t)))))

(defun cool-ai-settings--rules (settings behavior function)
  "Replace the rules for BEHAVIOR in SETTINGS by what FUNCTION makes of them."
  (let* ((permissions (or (gethash "permissions" settings)
                          (puthash "permissions"
                                   (make-hash-table :test #'equal) settings)))
         (rules (append (gethash behavior permissions) nil)))
    (puthash behavior (vconcat (funcall function rules)) permissions)))

;;;; Rules

(defconst cool-ai-panel--places
  '(("localSettings" . "here") ("projectSettings" . "this project")
    ("userSettings" . "everywhere") ("session" . "this session")
    ("cliArg" . "Emacs") ("flagSettings" . "this session")
    ("policySettings" . "the administrator"))
  "What the places that rules come from are called.")

(defun cool-ai-panel--rules ()
  "Return the text of the rules."
  (let* ((session cool-ai-this-session)
         (mode (or (cool-ai-session-permission-mode session) "default"))
         (state (cool-ai-get (cool-ai-panel-get :rules) :state))
         (rules (append (cool-ai-get state :rules) nil)))
    (concat
     (cool-ai-panel--error)
     (propertize (cool-ai-mode-label mode) 'face 'cool-ai-strong)
     (cool-ai-panel--dim (format ": %s. Rules make exceptions."
                                 (nth 2 (assoc mode cool-ai-modes))))
     "\n"
     (if (string-search "has not been trusted"
                        (or (when-let* ((link (cool-ai-session-link session)))
                              (cool-ai-link-error-text link))
                            ""))
         (propertize "What this project allows doesn’t count yet, as claude \
never asked you if you trust this directory. Start it there in a terminal, \
once.\n\n"
                     'face 'cool-ai-warn)
       "")
     (cool-ai-panel--wait :rules)
     (mapconcat
      (pcase-lambda (`(,behavior ,title ,face))
        (concat
         (cool-ai-panel--head
          title (cool-ai-link-text
                 "add one"
                 (cool-ai-panel--do
                  (lambda () (cool-ai-panel--add-rule session behavior)))
                 "Write a rule, like Bash(make *) or Read(~/notes/**)"
                 'cool-ai-link))
         (if-let* ((those (seq-filter
                           (lambda (rule)
                             (and (equal (cool-ai-get rule :behavior) behavior)
                                  ;; Those of Emacs are asked about by Emacs.
                                  (not (string-prefix-p
                                        "mcp__emacs__"
                                        (cool-ai-get rule :rule)))))
                           rules)))
             (mapconcat
              (lambda (rule)
                (let ((text (cool-ai-get rule :rule))
                      (place (cool-ai-get rule :source)))
                  (concat
                   (propertize "● " 'face face)
                   (propertize text 'face 'cool-ai-code)
                   (propertize
                    (concat "  " (or (cdr (assoc place cool-ai-panel--places))
                                     place)
                            (if (cool-ai-get rule :notInEffect)
                                ", without effect" ""))
                    'face 'cool-ai-dim)
                   (if (not (member place '("localSettings" "projectSettings"
                                            "userSettings")))
                       ""
                     (cool-ai-look-right
                      (concat
                       (cool-ai-link-text
                        "remove"
                        (cool-ai-panel--do
                         (lambda ()
                           (cool-ai-panel--change-rule session place behavior
                                                       text t)))
                        "Take this rule away" 'cool-ai-dim)
                       "  ")))
                   "\n")))
              those)
           (cool-ai-panel--dim "None."))
         "\n"))
      '(("allow" "Done without asking" cool-ai-good)
        ("ask" "Always asked about" cool-ai-warn)
        ("deny" "Never done" cool-ai-bad)))
     (cool-ai-panel--head "Files with rules")
     (mapconcat
      (lambda (place) (cool-ai-panel--place place session))
      (seq-take cool-ai-panel--places 3)))))

(defun cool-ai-panel--place (place session)
  "Return a row for the file with the settings at PLACE for SESSION.
PLACE is one of ‘cool-ai-panel--places’."
  (let ((file (cool-ai-settings-file (car place) session)))
    (cool-ai-panel--row
     (cdr place)
     (cool-ai-link-text
      (cool-ai-look-path file (cool-ai-panel--room 14))
      (lambda ()
        (make-directory (file-name-directory file) t)
        (pop-to-buffer (find-file-noselect file)))
      (concat "Open " (abbreviate-file-name file))
      (if (file-exists-p file) 'cool-ai-object 'cool-ai-dim)))))

(defun cool-ai-panel--add-rule (session behavior)
  "Ask for a rule for BEHAVIOR, and write it to the settings of SESSION."
  (let ((rule (string-trim (read-string "Rule, like Bash(make *): "))))
    (when (string-empty-p rule) (user-error "That is no rule"))
    (when-let* ((place (cool-ai-pick
                        (format "Where shall the rule %s hold?" rule)
                        '(("Here" "localSettings" "for me, in this directory")
                          ("Everywhere" "userSettings" "for me, always")
                          ("This project" "projectSettings"
                           "for all who work on it")))))
      (cool-ai-panel--change-rule session place behavior rule))))

(defun cool-ai-panel--change-rule (session place behavior rule &optional remove)
  "Write RULE for BEHAVIOR to the settings of SESSION at PLACE.
With REMOVE non-nil take it out of there."
  (cool-ai-settings-change
   (cool-ai-settings-file place session)
   (lambda (settings)
     (cool-ai-settings--rules
      settings behavior
      (lambda (rules)
        (append (remove rule rules) (unless remove (list rule)))))))
  ;; Claude notices that after a second. Until then it shows from here, and
  ;; what claude was asked before is out of date.
  (let ((others (seq-remove
                 (lambda (known)
                   (and (equal (cool-ai-get known :rule) rule)
                        (equal (cool-ai-get known :source) place)
                        (equal (cool-ai-get known :behavior) behavior)))
                 (append (cool-ai-get (cool-ai-get (cool-ai-panel-get :rules)
                                                   :state)
                                      :rules)
                         nil))))
    (cool-ai-panel-put
     :rules (list :state
                  (list :rules (append others
                                       (unless remove
                                         (list (list :rule rule :source place
                                                     :behavior behavior)))))))
    (cool-ai-panel-put :until (time-add nil 1.3))
    (cool-ai-panel--look-later 1.4)))

(defun cool-ai-rules ()
  "Show the rules for what is allowed, asked about and denied."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cool-ai-panel-open
     "Rules" session #'cool-ai-panel--rules
     (lambda (done)
       (cool-ai-panel--ask session '(:subtype "list_permission_rules") :rules
                           done)))))

;;;; Servers

(defconst cool-ai-panel--scopes
  '(("local" . "here") ("project" . "this project") ("user" . "everywhere"))
  "What the places are called that claude keeps servers at.")

(defun cool-ai-panel--claude (arguments done)
  "Run claude with ARGUMENTS where the panel is, then call DONE.
If that fails, only say why."
  (let* ((program (cool-ai-program t))
         (buffer (generate-new-buffer " *cool-ai claude*" t))
         (process-environment (cool-ai-link--environment nil)))
    (make-process
     :name "cool-ai-claude" :buffer buffer :noquery t :connection-type 'pipe
     :command (cons program arguments)
     :sentinel (lambda (process _event)
                 (when (and (not (process-live-p process))
                            (buffer-live-p buffer))
                   (let ((text (with-current-buffer buffer (buffer-string))))
                     (kill-buffer buffer)
                     (message "%s" (cool-ai-one-line
                                    (substring-no-properties
                                     (cool-ai-clean-output text))
                                    300))
                     (when (eql 0 (process-exit-status process))
                       (run-at-time 0 nil done))))))))

(defun cool-ai-panel--servers ()
  "Return the text of the servers."
  (let* ((session cool-ai-this-session)
         (servers (seq-remove (lambda (server)
                                (equal (cool-ai-get server :name) "emacs"))
                              (cool-ai-get (cool-ai-panel-get :servers)
                                           :mcpServers))))
    (concat
     (cool-ai-panel--error)
     (propertize "They give Claude more tools." 'face 'cool-ai-dim)
     (cool-ai-look-right
      (concat (cool-ai-link-text "add one"
                                 (lambda ()
                                   (call-interactively #'cool-ai-add-server))
                                 "Give Claude more tools" 'cool-ai-link)
              "  "))
     "\n\n"
     (when (cool-ai-session-get session :restart)
       (propertize "What you changed counts once Claude is done.\n\n"
                   'face 'cool-ai-warn))
     (cool-ai-panel--wait :servers)
     (when (and (cool-ai-panel-get :servers) (null servers))
       (cool-ai-panel--dim "None yet. There are some for web sites, for data \
bases, for browsers, and many more."))
     (mapconcat (lambda (server) (cool-ai-panel--server session server))
                servers "\n"))))

(defun cool-ai-panel--server (session server)
  "Return the text for SERVER, one of those of SESSION."
  (let* ((name (cool-ai-get server :name))
         (status (cool-ai-get server :status))
         (tools (append (cool-ai-get server :tools) nil))
         (config (cool-ai-get server :config))
         (scope (cool-ai-get server :scope))
         (place (cdr (assoc scope cool-ai-panel--scopes)))
         (open (cool-ai-panel-get :open))
         (shown (member name open))
         (panel (current-buffer))
         (reload (lambda (&rest _)
                   (when (buffer-live-p panel)
                     (with-current-buffer panel (cool-ai-panel-reload)))))
         (ask (lambda (&rest request)
                (cool-ai-session-request session request reload)))
         (buttons nil))
    (when place
      (push (cool-ai-link-text
             "remove"
             (lambda ()
               (when (yes-or-no-p (format "Remove the server %s, set up %s? "
                                          name (if (equal scope "project")
                                                   "for this project"
                                                 place)))
                 (cool-ai-panel--claude
                  (list "mcp" "remove" "--scope" scope name)
                  (lambda ()
                    (cool-ai-session-restart session)
                    (funcall reload)))))
             "Take it out of the settings" 'cool-ai-dim)
            buttons))
    (push (let ((off (equal status "disabled")))
            (cool-ai-link-text (if off "turn on" "turn off")
                               (lambda ()
                                 (funcall ask :subtype "mcp_toggle"
                                          :serverName name
                                          :enabled (cool-ai-bool off)))
                               (if off "Let Claude have its tools"
                                 "Keep it, but without its tools for now")
                               'cool-ai-dim))
          buttons)
    (pcase status
      ("needs-auth"
       (push (cool-ai-link-text
              "log in"
              (lambda ()
                (message "Log in with your browser")
                (cool-ai-panel--claude
                 (list "mcp" "login" name)
                 (lambda () (funcall ask :subtype "mcp_reconnect"
                                     :serverName name))))
              "Log in with your browser" 'cool-ai-link)
             buttons))
      ("failed"
       (push (cool-ai-link-text "again"
                                (lambda () (funcall ask :subtype "mcp_reconnect"
                                                    :serverName name))
                                "Try to start it again" 'cool-ai-link)
             buttons)))
    (concat
     (propertize (if (equal status "disabled") "○ " "● ") 'face
                 (pcase status
                   ("connected" 'cool-ai-good) ("failed" 'cool-ai-bad)
                   ("disabled" 'cool-ai-dim) (_ 'cool-ai-warn)))
     (cool-ai-link-text
      name
      (cool-ai-panel--do
       (lambda ()
         (cool-ai-panel-put :open (if shown (remove name open)
                                    (cons name open)))))
      "Show or hide its tools" 'cool-ai-strong)
     (propertize
      (concat "  " (pcase status
                     ("connected" (cool-ai-plural (length tools) "tool"))
                     ("needs-auth" "you have to log in")
                     ("disabled" "off") ("pending" "one moment")
                     (_ status)))
      'face 'cool-ai-dim)
     (cool-ai-look-right (concat (string-join buttons "  ") "  "))
     "\n"
     (cool-ai--indented
      (concat
       (when-let* ((error (cool-ai-get server :error)))
         (propertize (concat (string-trim error) "\n") 'face 'cool-ai-bad))
       (cool-ai-panel--dim
        (concat (or (cool-ai-get config :url)
                    (string-join
                     (mapcar #'abbreviate-file-name
                             (cons (or (cool-ai-get config :command) "")
                                   (append (cool-ai-get config :args) nil)))
                     " "))
                (if place (concat ", " place) "")))
       (when (and shown tools)
         (concat (mapconcat (lambda (tool) (cool-ai-get tool :name)) tools ", ")
                 "\n")))
      "  "))))

(defun cool-ai-servers ()
  "Show the servers that give Claude more tools."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cool-ai-panel-open
     "Servers" session #'cool-ai-panel--servers
     (lambda (done)
       (cool-ai-panel--ask
        session '(:subtype "mcp_status") :servers
        (lambda ()
          (funcall done)
          ;; Look again until all have started.
          (when (seq-some (lambda (server)
                            (equal (cool-ai-get server :status) "pending"))
                          (cool-ai-get (cool-ai-panel-get :servers)
                                       :mcpServers))
            (cool-ai-panel--look-later 0.7))))))))

(defun cool-ai-add-server (name what place)
  "Add the server NAME, so that Claude has its tools.
WHAT is its address on the web, or the command that starts it. PLACE
is local for this directory, user for all, or project for all who
work on this project."
  (interactive
   (list (read-string "Name of the server: ")
         (read-string "Its address, or the command that starts it: ")
         (cool-ai-pick "Where shall Claude have it?"
                       '(("Here" "local" "for me, in this directory")
                         ("Everywhere" "user" "for me, always")
                         ("This project" "project" "for all who work on it")))))
  (let ((session (cool-ai-current t))
        (web (string-match-p "\\`https?://" what)))
    (let ((default-directory (cool-ai-session-directory session)))
      (cool-ai-panel--claude
       (append (list "mcp" "add" "--scope" place)
               (if web (list "--transport" "http" name what)
                 (append (list name "--") (split-string-and-unquote what))))
       (lambda ()
         (when (cool-ai-session-live-p session)
           (cool-ai-session-restart session)
           (when-let* ((panel (get-buffer "*cool-ai servers*")))
             (with-current-buffer panel (cool-ai-panel-reload)))))))))

;;;; Memory

(defun cool-ai-panel--memory ()
  "Return the text of what Claude always knows."
  (let ((memory (cool-ai-panel-get :memory)))
    (concat
     (cool-ai-panel--error)
     (cool-ai-panel--dim "Claude reads these files at the start of each \
conversation.")
     "\n"
     (cool-ai-panel--head "Files")
     (cool-ai-panel--wait :memory)
     (mapconcat
      (lambda (file)
        (let ((path (cool-ai-get file :path))
              (there (cool-ai-get file :exists)))
          (concat
           (propertize (if there "● " "○ ")
                       'face (if there 'cool-ai-good 'cool-ai-dim))
           (cool-ai-link-text
            (cool-ai-get file :label)
            (lambda ()
              (make-directory (file-name-directory path) t)
              (pop-to-buffer (find-file-noselect path)))
            (if there "Open it" "Write it") 'cool-ai-strong)
           "\n  "
           (propertize (concat (cool-ai-look-path path (cool-ai-panel--room 18))
                               (if there "" ", not there yet"))
                       'face 'cool-ai-dim)
           "\n")))
      (cool-ai-get memory :files))
     (when-let* ((folders (append (cool-ai-get memory :folders) nil)))
       (concat
        "\n" (cool-ai-panel--head "What it wrote down itself")
        (mapconcat
         (lambda (folder)
           (let ((path (cool-ai-get folder :path)))
             (concat
              (if (file-directory-p path)
                  (cool-ai-link-text
                   (cool-ai-look-path path (cool-ai-panel--room))
                   (lambda () (dired-other-window path))
                   "Open it" 'cool-ai-link)
                (propertize "nothing yet" 'face 'cool-ai-dim))
              "\n"
              (when (file-directory-p path)
                (mapconcat
                 (lambda (file)
                   (concat "  " (cool-ai-file-text
                                 file nil (file-name-nondirectory file))
                           "\n"))
                 (directory-files path t "\\.md\\'"))))))
         folders))))))

(defun cool-ai-memory ()
  "Show what Claude knows in each conversation."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cool-ai-panel-open
     "Memory" session #'cool-ai-panel--memory
     (lambda (done)
       (cool-ai-panel--ask session '(:subtype "get_memory_dialog") :memory
                           done)))))

;;;; Skills and agents

(defun cool-ai-panel--skills ()
  "Return the text of what Claude knows how to do."
  (let* ((session cool-ai-this-session)
         (link (cool-ai-session-link session))
         (info (and link (cool-ai-link-info link)))
         (skills (append (cool-ai-get (cool-ai-panel-get :skills) :skills) nil))
         (agents (seq-remove
                  (lambda (agent)
                    (string-match-p "(removed)"
                                    (or (cool-ai-get agent :description) "")))
                  (cool-ai-get info :agents)))
         (file (lambda (kind name)
                 (seq-find #'file-exists-p
                           (mapcar
                            (lambda (root)
                              (expand-file-name
                               (if (eq kind 'skill)
                                   (format "skills/%s/SKILL.md" name)
                                 (format "agents/%s.md" name))
                               root))
                            (list (expand-file-name
                                   ".claude"
                                   (cool-ai-session-directory session))
                                  (cool-ai-config-directory))))))
         (line (lambda (kind name description use help)
                 (concat
                  (cool-ai-link-text name use help 'cool-ai-strong)
                  (if-let* ((path (funcall file kind name)))
                      (cool-ai-look-right
                       (concat (cool-ai-link-text
                                "open" (lambda ()
                                         (pop-to-buffer
                                          (find-file-noselect path)))
                                (abbreviate-file-name path) 'cool-ai-dim)
                               "  "))
                    "")
                  "\n"
                  (cool-ai--indented (cool-ai-panel--dim
                                      (cool-ai-one-line description 200))
                                     "  " "  ")))))
    (concat
     (cool-ai-panel--error)
     (cool-ai-panel--head "Skills")
     (cool-ai-panel--wait :skills)
     (if (and (cool-ai-panel-get :skills) (null skills))
         (cool-ai-panel--dim "None of your own yet. Ask Claude to write one.")
       (mapconcat
        (lambda (skill)
          (let ((name (cool-ai-get skill :name)))
            (funcall line 'skill name (cool-ai-get skill :description)
                     (lambda ()
                       (cool-ai-show session)
                       (cool-ai-dock-set-input session (concat "/" name " ")))
                     "Use it")))
        skills))
     "\n"
     (cool-ai-panel--head "Agents")
     (cool-ai-panel--dim "Claude lets them do parts of the work.")
     (mapconcat
      (lambda (agent)
        (let ((name (cool-ai-get agent :name)))
          (funcall line 'agent name (cool-ai-get agent :description)
                   (lambda ()
                     (cool-ai-show session)
                     (cool-ai-dock-set-input
                      session (format "Use the agent %s to " name)))
                   "Have it do something")))
      agents))))

(defun cool-ai-skills ()
  "Show the skills and agents that Claude has."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cool-ai-panel-open
     "Skills" session #'cool-ai-panel--skills
     (lambda (done)
       (cool-ai-panel--ask session '(:subtype "get_skills_dialog") :skills
                           done)))))

;;;; Hooks

(defun cool-ai-panel--hooks ()
  "Return the text of what runs along with Claude."
  (let* ((session cool-ai-this-session)
         (answer (cool-ai-panel-get :hooks))
         (hooks (append (cool-ai-get answer :hooks) nil)))
    (concat
     (cool-ai-panel--error)
     (cool-ai-panel--head "Hooks")
     (cool-ai-panel--wait :hooks)
     (if (and answer (null hooks))
         (cool-ai-panel--dim "None. A hook is a command that runs when \
something happens, like after each change. Ask Claude to write one.")
       (mapconcat
        (lambda (hook)
          (let* ((event (cool-ai-get hook :event))
                 (summary (cool-ai-get
                           (seq-find (lambda (entry)
                                       (equal (cool-ai-get entry :name) event))
                                     (cool-ai-get answer :eventCatalog))
                           :summary))
                 (matcher (cool-ai-get hook :matcher)))
            (concat
             (propertize (or summary event) 'face 'cool-ai-strong)
             (if (string-empty-p (or matcher "")) ""
               (concat "  " (propertize matcher 'face 'cool-ai-code)))
             (propertize (concat "  " (cool-ai-get hook :sourceLabel) "\n")
                         'face 'cool-ai-dim)
             (cool-ai--indented
              (concat (or (cool-ai-get hook :displayText)
                          (cool-ai-get hook :commandText) "")
                      "\n")
              "  " "  "))))
        hooks))
     "\n"
     (cool-ai-panel--head "Files with hooks")
     (mapconcat
      (lambda (place) (cool-ai-panel--place place session))
      (seq-take cool-ai-panel--places 3)))))

(defun cool-ai-hooks ()
  "Show the commands that run along with what Claude does."
  (interactive)
  (let ((session (cool-ai-current t)))
    (cool-ai-panel-open
     "Hooks" session #'cool-ai-panel--hooks
     (lambda (done)
       (cool-ai-panel--ask session '(:subtype "get_hooks_listing") :hooks
                           done)))))

;;;; Help

(defconst cool-ai-panel--help
  '(("Writing"
     ("RET" "send it, also while Claude works")
     ("C-j" "a new line, like S-RET and M-RET")
     ("C-RET" "stop what runs, and send it now")
     ("/" "commands, with a menu")
     ("//" "a command of Claude that Emacs has too, like //model")
     ("@" "a file or buffer")
     ("!" "a command for a shell, Claude sees what it gives")
     ("TAB" "take what is suggested")
     ("M-p  M-n" "what I wrote before, like up and down")
     ("M-r" "all I ever wrote")
     ("C-c C-u" "forget what is typed")
     ("C-c @" "add a file or picture, pictures can be pasted too"))
    ("While Claude works"
     ("C-c C-c" "stop it")
     ("C-c C-y" "yes to what it asks")
     ("C-c C-g" "let what runs go on beside")
     ("y  n  a  1-9" "the buttons of a card, when point is on it"))
    ("Looking"
     ("TAB" "show or hide what is below a line")
     ("S-TAB" "the talk alone, with the steps, or everything")
     ("C-c C-p  C-c C-n" "one message up or down")
     ("C-c C-o" "what Claude edited") ("C-c C-w" "copy the answer"))
    ("Steering"
     ("S-TAB" "what Claude may do without asking")
     ("C-c C-m  C-c C-e" "model and effort")
     ("C-c +  C-c -" "smarter, cheaper")
     ("C-c C-a" "each message picks the model")
     ("C-c C-i  C-c C-x" "may it look at Emacs, and run Lisp in it")
     ("C-c C-v" "what it is told about where I am")
     ("C-c C-t" "rules") ("C-c C-k" "lock it down")
     ("C-c C-s" "all settings"))
    ("Conversations"
     ("C-c C-b" "go back to before a message, with the files too")
     ("C-c C-r" "ask the last message again")
     ("C-c C-f" "go on in a second session")
     ("C-c C-l" "a new conversation") ("C-c C-j" "the next session")
     ("C-c C-d" "another directory") ("C-d C-d" "end it")))
  "What the help says about keys, as (HEADING (KEYS WHAT)…).")

(defconst cool-ai-panel--help-commands
  '(("M-x cool-ai" "a new session here, C-u asks where")
    ("cool-ai-continue" "go on with the last conversation here")
    ("cool-ai-ask" "ask from any buffer, about where I am")
    ("cool-ai-edit" "change the selected text as I say")
    ("cool-ai-explain" "explain the code here")
    ("cool-ai-fix" "fix the errors in this buffer")
    ("cool-ai-review" "look for mistakes in what changed")
    ("cool-ai-commit" "write the message for a commit")
    ("cool-ai-cocreate" "suggest how to go on, right here")
    ("cool-ai-switch" "go to the last session, or the next one")
    ("cool-ai-sessions" "all conversations"))
  "What the help says about commands.")

(defun cool-ai-panel--help-text ()
  "Return the text of the help."
  (concat
   (propertize (format "%s This is version %s.\n\n"
                       cool-ai-look-alpha cool-ai-version)
               'face 'cool-ai-warn)
   (cool-ai-panel--dim "Write below, and Claude does it. What it does shows \
above, and what it needs from you on a card. All of it can be clicked.")
   "\n"
   (mapconcat
    (lambda (part)
      (concat (cool-ai-panel--head (car part))
              (mapconcat (pcase-lambda (`(,keys ,what))
                           (cool-ai-panel--row
                            (propertize keys 'face 'cool-ai-accent) what 20))
                         (cdr part))))
    cool-ai-panel--help "\n")
   "\n"
   (cool-ai-panel--head "From anywhere")
   (mapconcat (pcase-lambda (`(,command ,what))
                (cool-ai-panel--row (propertize command 'face 'cool-ai-accent)
                                    what 20))
              cool-ai-panel--help-commands)
   (cool-ai-panel--dim "\nThis in your init file gives them keys, like C-c a e \
for ‘cool-ai-edit’:\n(keymap-global-set \"C-c a\" 'cool-ai-map)")
   "\n"
   (cool-ai-panel--head "In a message")
   (mapconcat (pcase-lambda (`(,name ,_function ,help . ,_))
                (if (null help) ""
                  (cool-ai-panel--row (propertize (concat "/" name)
                                                  'face 'cool-ai-accent)
                                      help 20)))
              cool-ai-commands)
   (cool-ai-panel--dim "\nAll other commands of Claude and your skills work \
too, type / to see them.")))

(defun cool-ai-help ()
  "Show the keys and commands."
  (interactive)
  (cool-ai-panel-open "Help" (cool-ai-current) #'cool-ai-panel--help-text))

(provide 'cool-ai-panels)
;;; cool-ai-panels.el ends here
