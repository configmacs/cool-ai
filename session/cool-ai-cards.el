;;; cool-ai-cards.el --- What Claude waits for  -*- lexical-binding: t; -*-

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

;; A card is a decision that Claude waits for. It is above the composer, and
;; there is one at a time. These are the kinds:
;;
;;   permit      may this tool be used?
;;   emacs       the same for the tools of Emacs, which Emacs itself asks
;;   questions   something Claude wants to know, with answers to choose from
;;   plan        a plan to approve
;;   form        something that a server wants to know
;;   choice      something that Emacs itself wants to know
;;
;; Each has buttons with keys. When nothing is typed in the composer, point goes
;; to the usual one, so that one key is enough. What is written in the composer
;; answers the card too: what to do instead, another answer, or how the plan
;; should change.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cool-ai-claude)
(require 'cool-ai-look)
(require 'cool-ai-markdown)
(require 'cool-ai-emacs)
(require 'cool-ai-steps)
(require 'cool-ai-thread)
(require 'cool-ai-session)

(declare-function cool-ai-dock-refresh "cool-ai-dock")
(declare-function cool-ai-dock-set-input "cool-ai-dock")
(declare-function cool-ai-edit-at-point "cool-ai-act")
(declare-function cool-ai-edit-leave "cool-ai-act")
(declare-function cool-ai-edit-take "cool-ai-act")
(declare-function cool-ai-show "cool-ai-dock")
(declare-function evil-insert-state "ext:evil-states")
(defvar evil-state)

(defface cool-ai-card-title '((t :inherit (bold cool-ai-warn)))
  "Face for what a card asks."
  :group 'cool-ai-faces)

(cl-defstruct (cool-ai-card (:constructor cool-ai-card-make) (:copier nil))
  "A decision to make."
  (id nil :documentation "The id of the request, or nil for one of Emacs.")
  (kind nil :documentation "What it is, see the commentary.")
  (data nil :documentation "What it is about, a property list.")
  (step nil :documentation "The step it is about, as the card shows it.")
  (function nil :documentation "What gets the answer, if not claude.")
  (since nil :documentation "When it came to the front.")
  (refusing nil :documentation "Non-nil while the user says why not.")
  (full nil :documentation "Non-nil to show what was cut.")
  (buttons nil :documentation "Its buttons, (KEY LABEL ACTION HELP).")
  (focus nil :documentation "The key of the button that point is on.")
  (cache nil :documentation "What is above the buttons, as (KEY . TEXT)."))

;;;; Coming and going

(defun cool-ai-card--set-step (session card state &optional note)
  "Set the step that CARD of SESSION is about to STATE, with NOTE."
  (when-let* ((step (cool-ai-card-step card))
              (entry (gethash (cool-ai-step-id step)
                              (cool-ai-session-steps session))))
    (setf (cool-ai-step-state (car entry)) state)
    (when note (setf (cool-ai-step-note (car entry)) note))
    (when (eq state 'running)
      (setf (cool-ai-step-started (car entry)) (float-time)))
    (cool-ai-thread-touch session (cdr entry))))

(defun cool-ai-card--add (session card)
  "Put CARD behind the other ones of SESSION."
  (setf (cool-ai-session-cards session)
        (append (cool-ai-session-cards session) (list card)))
  (cool-ai-card--set-step session card 'waiting)
  (when (eq card (car (cool-ai-session-cards session)))
    (cool-ai-card--arrive session))
  (cool-ai-thread-touch session)
  card)

(defun cool-ai-card--arrive (session)
  "Show the first card of SESSION, which wasn’t the first before."
  (let ((card (car (cool-ai-session-cards session))))
    (setf (cool-ai-card-since card) (float-time))
    (cool-ai-thread-touch session)
    (cool-ai-thread-flush session)
    ;; Who is typing goes on typing, and a form is filled in below.
    (if (cool-ai-card-options session)
        (cool-ai-in-session session (cool-ai-dock-refresh))
      (unless (and (eq (cool-ai-card-kind card) 'form)
                   (cool-ai-card--fields card))
        (run-with-idle-timer
         0.5 nil (lambda ()
                   (when (and (cool-ai-session-live-p session)
                              (eq card (car (cool-ai-session-cards session)))
                              (not (cool-ai-card-refusing card)))
                     (cool-ai-card-goto session t))))))
    (cool-ai-session-call-user session "a decision to make")))

(defun cool-ai-card--remove (session card)
  "Take CARD away from SESSION."
  (let ((first (eq card (car (cool-ai-session-cards session)))))
    (setf (cool-ai-session-cards session)
          (delq card (cool-ai-session-cards session)))
    (when first
      (cool-ai-card--leave session)
      (when (cool-ai-session-cards session) (cool-ai-card--arrive session)))
    (cool-ai-thread-touch session)
    (cool-ai-thread-flush session)))

(defun cool-ai-card--leave (session)
  "Go from the card of SESSION to the composer, in all windows."
  (cool-ai-in-session session
    (let ((dock (cool-ai-session-dock session))
          (input (cool-ai-session-input session)))
      (dolist (window (get-buffer-window-list nil nil t))
        (when (< (1- dock) (window-point window) input)
          (set-window-point window (point-max))))
      (when (< (1- dock) (point) input) (goto-char (point-max)))
      (cool-ai-dock-refresh))))

(defun cool-ai-card-cancel (session id)
  "Take the card with the request ID away from SESSION, nobody needs it."
  (when-let* ((card (seq-find (lambda (card) (equal (cool-ai-card-id card) id))
                              (cool-ai-session-cards session))))
    (cool-ai-card--set-step session card 'running)
    (cool-ai-card--remove session card)))

(defun cool-ai-card-clear (session)
  "Take all cards away from SESSION."
  (when-let* ((cards (cool-ai-session-cards session)))
    (setf (cool-ai-session-cards session) nil)
    (dolist (card cards)
      (when (eq (cool-ai-card-kind card) 'emacs)
        (funcall (cool-ai-card-function card) nil "The user stopped this")))
    (cool-ai-card--leave session)
    (cool-ai-thread-touch session)))

;;;; What asks

(defun cool-ai-card-ask (session id request)
  "Show what claude wants to know in SESSION: the REQUEST with ID."
  (pcase (plist-get request :subtype)
    ("can_use_tool"
     (let* ((name (cool-ai-get request :tool_name))
            (input (cool-ai-get request :input))
            (step (cool-ai-step-make
                   :id (cool-ai-get request :tool_use_id) :name name
                   :input input :state 'waiting
                   :directory (cool-ai-session-directory session)))
            (card (cool-ai-card-make :id id :step step :data request)))
       (setf (cool-ai-card-kind card)
             (cond ((and (equal name "AskUserQuestion")
                         (cool-ai-get input :questions))
                    (setf (cool-ai-card-data card)
                          (list :questions (cool-ai-get input :questions)
                                :input input :index 0))
                    'questions)
                   ((equal name "ExitPlanMode") 'plan)
                   (t 'permit)))
       (cool-ai-card--add session card)
       (when (eq (cool-ai-card-kind card) 'plan)
         (cool-ai-card--show-plan session card))))
    ("elicitation"
     (cool-ai-card--add session (cool-ai-card-make :id id :kind 'form
                                                   :data
                                                   (list :request request
                                                         :values
                                                         (cool-ai-card--defaults
                                                          request)))))))

(defun cool-ai-card-permit (session kind name args id private done)
  "Ask if SESSION may use the tool NAME of Emacs with ARGS.
KIND, ID, PRIVATE and DONE are as for ‘cool-ai-emacs-tools’."
  (cool-ai-card--add
   session (cool-ai-card-make
            :kind 'emacs :function done
            :data (list :kind kind :private private)
            :step (cool-ai-step-make
                   :id id :name (concat "mcp__emacs__" name) :input args
                   :state 'waiting
                   :directory (cool-ai-session-directory session)))))

(defun cool-ai-card-choose (session title text choices)
  "Ask the user TITLE in SESSION, with TEXT below it.
CHOICES is a list of (LABEL FUNCTION), the usual one first."
  (cool-ai-card--add
   session (cool-ai-card-make :kind 'choice
                              :data (list :title title :text text
                                          :choices choices))))

(defun cool-ai-card--show-plan (session card)
  "Get the plan that CARD of SESSION is about, and show it in the thread."
  (let* ((step (cool-ai-card-step card))
         (entry (gethash (cool-ai-step-id step)
                         (cool-ai-session-steps session)))
         (show (lambda (plan)
                 (setf (cool-ai-step-input step)
                       (plist-put (copy-sequence (cool-ai-step-input step))
                                  :plan plan)
                       (cool-ai-card-cache card) nil)
                 (when entry
                   (setf (cool-ai-step-input (car entry))
                         (cool-ai-step-input step))
                   (setf (alist-get (cool-ai-step-id step)
                                    (cool-ai-block-folds (cdr entry))
                                    nil nil #'equal)
                         'open)
                   (cl-pushnew (cool-ai-step-id step)
                               (cool-ai-block-full (cdr entry)) :test #'equal)
                   (cool-ai-thread-touch session (cdr entry)))
                 (cool-ai-thread-touch session))))
    (if-let* ((plan (cool-ai-step-get step :plan))) (funcall show plan)
      (cool-ai-session-request
       session '(:subtype "get_plan")
       (lambda (answer _error)
         (when-let* ((plan (cool-ai-get answer :plan)))
           (funcall show plan)))))))

;;;; Answers

(defun cool-ai-card--allow (session card &optional input updates)
  "Let Claude in SESSION do what CARD is about.
INPUT is in place of what it wanted if it isn’t nil, and UPDATES are
the rules that change with it."
  (pcase (cool-ai-card-kind card)
    ('emacs (funcall (cool-ai-card-function card) t
                     (or input (cool-ai-step-input (cool-ai-card-step card)))))
    (_ (cool-ai-link-answer
        (cool-ai-session-link session) (cool-ai-card-id card)
        (append (list :behavior "allow")
                (when input (list :updatedInput input))
                (when updates (list :updatedPermissions (vconcat updates)))))))
  (when input
    (when-let* ((entry (gethash (cool-ai-step-id (cool-ai-card-step card))
                                (cool-ai-session-steps session))))
      (setf (cool-ai-step-input (car entry)) input)))
  (cool-ai-card--set-step session card 'running)
  (cool-ai-card--remove session card))

(defun cool-ai-card--deny (session card &optional reason)
  "Don’t let Claude in SESSION do what CARD is about.
With REASON, what to do instead, it goes on, and stops without."
  (let ((message
         (if reason
             (concat (if (eq (cool-ai-card-kind card) 'plan)
                         "The user doesn’t approve the plan yet. They say:\n"
                       "The user said no to this, so nothing was done. \
They say:\n")
                     reason)
           "The user said no to this, so nothing was done. Stop here, and wait \
for what they say.")))
    (pcase (cool-ai-card-kind card)
      ('emacs
       (funcall (cool-ai-card-function card) nil message)
       (unless reason (cool-ai-session-stop session)))
      (_ (unless reason (cool-ai-session-put session :stopping t))
         (cool-ai-link-answer
          (cool-ai-session-link session) (cool-ai-card-id card)
          (append (list :behavior "deny" :message message)
                  (unless reason (list :interrupt t))))))
    (cool-ai-card--set-step
     session card 'denied
     (if (eq (cool-ai-card-kind card) 'plan) "not yet" "you said no"))
    (when reason
      (cool-ai-session-note session reason :sign "↳" :face 'cool-ai-user))
    (cool-ai-card--remove session card)))

(defun cool-ai-card--refuse (session card)
  "Let the user say what to do instead of what CARD of SESSION is about."
  (setf (cool-ai-card-refusing card) t)
  (cool-ai-thread-touch session)
  (cool-ai-thread-flush session)
  (cool-ai-in-session session
    (cool-ai-thread-goto-input)
    (when (and (bound-and-true-p evil-state) (fboundp 'evil-insert-state))
      (evil-insert-state))))

(defun cool-ai-card-say (session text)
  "Answer the first card of SESSION with TEXT, what the user wrote.
TEXT is nil if that was nothing."
  (let* ((card (car (cool-ai-session-cards session)))
         (kind (cool-ai-card-kind card))
         (yes (and text (string-match-p
                         (rx bos (or "y" "yes" "yep" "yeah" "ok" "okay" "sure"
                                     "go" "go ahead" "do it" "allow")
                             (* (any " .!")) eos)
                         (downcase text))))
         (no (and text (string-match-p
                        (rx bos (or "n" "no" "nope" "stop") (* (any " .!")) eos)
                        (downcase text))))
         (entry (and text (assoc text (cool-ai-card-buttons card)))))
    (cond
     ((and (eq kind 'form) (cool-ai-card--fields card))
      (cool-ai-card--fill session card text))
     ((null text)
      (if (cool-ai-card-refusing card) (cool-ai-card--deny session card)
        (cool-ai-card-goto session)))
     ;; The key of a button, written out.
     ((and entry (string-match-p "\\`[0-9]\\'" text)) (funcall (nth 2 entry)))
     ((and (eq kind 'questions) (cool-ai-card--question card))
      (cool-ai-card--answer session card text t))
     ((and yes (not (cool-ai-card-refusing card)))
      ;; The first one may be to say no.
      (funcall (nth 2 (or (assoc "y" (cool-ai-card-buttons card))
                          (car (cool-ai-card-buttons card))))))
     ((memq kind '(permit emacs plan))
      (cool-ai-card--deny session card (unless no text)))
     ((memq kind '(form questions))
      (cool-ai-dock-set-input session text)
      (message "Press one of the buttons above"))
     (t
      ;; Something else than what was asked.
      (cool-ai-card--remove session card)
      (unless no (cool-ai-session-send session text))))))

(defun cool-ai-card-placeholder (session)
  "Return what the empty composer says while a card of SESSION is open."
  (let ((card (car (cool-ai-session-cards session))))
    (if (cool-ai-card-refusing card)
        "What should Claude do instead? RET alone just says no"
      (pcase (cool-ai-card-kind card)
        ('questions (if (cool-ai-card--question card) "Or write your own answer"
                      "Choose above"))
        ('plan "Or say what should change in the plan")
        ((or 'permit 'emacs) "Or say what to do instead")
        ('form (cond ((cool-ai-card--field card)
                      (cool-ai-card--field-help (cool-ai-card--field card)))
                     ((cool-ai-card--fields card) "RET sends it")
                     (t "Choose above")))
        (_ "Choose above")))))

;;;; Drawing

(defvar cool-ai-card-map
  (let ((map (make-sparse-keymap)))
    (dolist (char (append "123456789yanoebrsdf" nil))
      (let ((key (char-to-string char)))
        ;; A key that the card doesn’t have is like any other.
        (define-key map key
                    `(menu-item "" cool-ai-card-key
                                :filter ,(lambda (command)
                                           (and (cool-ai-card--entry key)
                                                command))))))
    (dolist (key '("TAB" "<down>" "<right>" "C-n"))
      (define-key map (kbd key) #'cool-ai-card-next))
    (dolist (key '("<backtab>" "<up>" "<left>" "C-p"))
      (define-key map (kbd key) #'cool-ai-card-previous))
    (define-key map (kbd "RET") #'cool-ai-card-press)
    (make-composed-keymap (list map cool-ai-button-map) cool-ai-thread-map))
  "Keys on a card.")

(defun cool-ai-card--columns (session)
  "Return how many columns a card of SESSION has."
  (- (cool-ai-thread--columns session) 1))

(defun cool-ai-card--room (session)
  "Return how many lines what a card of SESSION is about may have."
  (let ((window (get-buffer-window (cool-ai-session-buffer session) t)))
    (max 8 (- (if window (window-body-height window) 40) 16))))

(defun cool-ai-card--honest (text)
  "Return TEXT with the characters that hide something made visible.
Those are the ones that can’t be seen, or that turn the others around."
  (replace-regexp-in-string
   (concat "[\u00ad\u061c\u115f\u1160\u180e\u200b-\u200f\u202a-\u202e"
           "\u2060-\u206f\u3164\ufeff\ufff9-\ufffb\U000e0000-\U000e007f]")
   (lambda (hidden)
     (let ((shown (apply #'propertize (format "<U+%04X>" (aref hidden 0))
                         (text-properties-at 0 hidden))))
       (add-face-text-property 0 (length shown) 'cool-ai-bad nil shown)
       shown))
   text t t))

(defun cool-ai-card--flow (parts columns)
  "Return PARTS, a list of texts, side by side in lines of COLUMNS."
  (let ((lines nil) (line nil) (width 0))
    (dolist (part parts)
      (let ((size (string-width part)))
        (when (and line (> (+ width size) columns))
          (push (string-join (nreverse line) "  ") lines)
          (setq line nil width 0))
        (push part line)
        (cl-incf width (+ size 2))))
    (when line (push (string-join (nreverse line) "  ") lines))
    (concat (string-join (nreverse lines) "\n") "\n")))

(defun cool-ai-card--id (key)
  "Return what marks the button with KEY, to find it again."
  (intern (concat "cool-ai-card-" key)))

(defun cool-ai-card--button (entry main)
  "Return the button for ENTRY, the usual one if MAIN is non-nil."
  (pcase-let ((`(,key ,label ,action ,help) entry))
    (propertize (cool-ai-button label action :key key :help help :main main)
                'cool-ai-id (cool-ai-card--id key))))

(defun cool-ai-card-texts (session)
  "Return what the dock shows of the cards of SESSION, as a list."
  (when-let* ((cards (cool-ai-session-cards session)))
    (list (cool-ai-card--draw session (car cards) (length (cdr cards))))))

(defun cool-ai-card--draw (session card more)
  "Return the text for CARD of SESSION, with MORE that wait behind it."
  (let* ((columns (cool-ai-card--columns session))
         (key (list columns (cool-ai-card-full card) (cool-ai-card-focus card)
                    (cool-ai-card--room session)
                    (cool-ai-card--unsaved card)
                    (mapcar (lambda (key)
                              (plist-get (cool-ai-card-data card) key))
                            '(:index :answers :values :at))))
         (look (if (equal key (car (cool-ai-card-cache card)))
                   (cdr (cool-ai-card-cache card))
                 (let ((look (cool-ai-card--look session card)))
                   (setf (cool-ai-card-cache card) (cons key look))
                   look)))
         (buttons
          (if (cool-ai-card-refusing card)
              (list (list "n" "Just no" (lambda ()
                                          (cool-ai-card--deny session card))
                          "Say no, and nothing else")
                    (list "b" "Back" (lambda ()
                                       (setf (cool-ai-card-refusing card) nil)
                                       (cool-ai-thread-touch session)
                                       (cool-ai-card-goto session))
                          "Go back to the choices"))
            (plist-get look :buttons)))
         (right (string-join
                 (delq nil
                       (list (plist-get look :right)
                             (when (> more 0)
                               (propertize (format "%d more after this" more)
                                           'face 'cool-ai-dim))))
                 "  "))
         (title (let ((title (copy-sequence (plist-get look :title))))
                  (add-face-text-property 0 (length title) 'cool-ai-card-title
                                          t title)
                  title))
         (body (plist-get look :body))
         (main (caar (or (plist-get look :flow) buttons)))
         (text (concat
                title
                (if (string-empty-p right) ""
                  (cool-ai-look-right (concat right " ")))
                "\n"
                (unless (or (null body) (string-empty-p body))
                  (concat "\n" body))
                "\n"
                (cool-ai-card--flow
                 (append (mapcar (lambda (entry)
                                   (cool-ai-card--button entry
                                                         (equal (car entry)
                                                                main)))
                                 (if (cool-ai-card-refusing card) buttons
                                   (or (plist-get look :flow) buttons)))
                         (when-let* ((hint (plist-get look :hint)))
                           (list (propertize hint 'face 'cool-ai-dim))))
                 columns)))
         (prefix (cool-ai-thread-card-prefix 'cool-ai-warn 'cool-ai-card))
         (text (cool-ai--indented (cool-ai-thread-fill text 'cool-ai-card)
                                  prefix prefix)))
    (setf (cool-ai-card-buttons card) buttons)
    (put-text-property 0 (length text) 'keymap cool-ai-card-map text)
    text))

(defun cool-ai-card--look (session card)
  "Return how CARD of SESSION looks, a property list.
:title is what it asks, :right what is at the right of that, :body
what it is about, :buttons its buttons, and :hint what is after them.
With :flow only those buttons are at the bottom."
  (let ((cool-ai-diff-lines (cool-ai-card--room session))
        (cool-ai-step-lines (cool-ai-card--room session))
        (default-directory (cool-ai-session-directory session)))
    (pcase (cool-ai-card-kind card)
      ('permit (cool-ai-card--permit-look session card))
      ('emacs (cool-ai-card--emacs-look session card))
      ('questions (cool-ai-card--questions-look session card))
      ('plan (cool-ai-card--plan-look session card))
      ('form (cool-ai-card--form-look session card))
      ('choice (cool-ai-card--choice-look session card)))))

(defun cool-ai-card--all (session card)
  "Return a function that shows all of what CARD of SESSION is about.
That is nil if it does already."
  (unless (cool-ai-card-full card)
    (lambda ()
      (setf (cool-ai-card-full card) t)
      (cool-ai-thread-touch session)
      (cool-ai-thread-flush session))))

(defun cool-ai-card--arguments (input)
  "Return INPUT, the arguments of a tool, as text, with all there is."
  (mapconcat
   (lambda (pair)
     (let ((value (if (stringp (cadr pair)) (cadr pair)
                    (decode-coding-string (cool-ai-json-encode (cadr pair))
                                          'utf-8))))
       (concat (propertize (substring (symbol-name (car pair)) 1)
                           'face 'cool-ai-dim)
               (if (string-search "\n" value) "\n" "  ")
               (string-trim-right value) "\n")))
   (seq-partition input 2)))

;;;; May this tool be used?

(defconst cool-ai-card--editable
  '(("Bash" :command sh-mode) ("PowerShell" :command prog-mode)
    ("Edit" :new_string nil) ("Write" :content nil)
    ("NotebookEdit" :new_source prog-mode)
    ("mcp__emacs__eval" :code emacs-lisp-mode))
  "What can be changed before a tool is used, as (TOOL KEY MODE).
MODE nil is that of the file.")

(defun cool-ai-card--unsaved (card)
  "Return the buffer with unsaved changes in the file that CARD changes."
  (when-let* ((step (cool-ai-card-step card))
              ((member (cool-ai-step-name step) '("Edit" "MultiEdit" "Write"))))
    (cool-ai-emacs-unsaved (cool-ai-step-file step))))

(defun cool-ai-card--still (session card)
  "Signal an error if SESSION doesn’t wait for CARD any more."
  (unless (memq card (cool-ai-session-cards session))
    (user-error "Nobody waits for that any more")))

(defun cool-ai-card--what (session card)
  "Return (TITLE BODY RIGHT) for the tool that CARD of SESSION is about."
  (pcase-let ((`(,title ,body ,right) (cool-ai-card--asks session card)))
    (list (cool-ai-card--honest title) (and body (cool-ai-card--honest body))
          right)))

(defun cool-ai-card--asks (session card)
  "Return what ‘cool-ai-card--what’ does for CARD of SESSION, as it came."
  (let* ((step (cool-ai-card-step card))
         (name (cool-ai-step-name step))
         (look (cool-ai-step-describe step))
         (all (cool-ai-card--all session card))
         (get (lambda (key) (cool-ai-step-get step key)))
         (dim (lambda (text) (if (or (null text) (string-blank-p text)) ""
                               (concat (propertize text 'face 'cool-ai-dim)
                                       "\n")))))
    (pcase name
      ((or "Bash" "PowerShell")
       (list (if (funcall get :run_in_background) "Run this beside?"
               "Run this command?")
             (concat
              (cool-ai-step-cut
               (cool-ai-code-block (or (funcall get :command) "") "sh")
               cool-ai-step-lines all)
              (funcall dim (funcall get :description)))))
      ((or "Edit" "MultiEdit" "Write" "NotebookEdit")
       (list (concat (plist-get look :verb) " " (plist-get look :object) "?")
             (funcall (plist-get look :body) all)
             (plist-get look :note)))
      ("Read" (list (concat "Read " (plist-get look :object) "?") nil))
      ("WebFetch" (list "Read this page?"
                        (concat (propertize (or (funcall get :url) "")
                                            'face 'cool-ai-link)
                                "\n" (funcall dim (funcall get :prompt)))))
      ("WebSearch" (list "Search the web?"
                         (concat (funcall get :query) "\n")))
      ("EnterPlanMode" (list "Look around and make a plan first?" nil))
      ("mcp__emacs__eval"
       (list "Run this Lisp in your Emacs?"
             (concat
              (cool-ai-step-cut
               (cool-ai-code-block (or (funcall get :code) "")
                                   'emacs-lisp-mode)
               cool-ai-step-lines all)
              (funcall dim (funcall get :description))
              (when-let* ((buffer (funcall get :buffer)))
                (funcall dim (concat "In the buffer " buffer))))))
      (_
       (let ((server (cool-ai-step-server-tool step))
             (does (string-trim-right
                    (concat (plist-get look :verb) " "
                            (cool-ai-one-line (plist-get look :object) 60)))))
         (list (cond ((equal (car server) "emacs")
                      (concat "Let Claude look at Emacs: " does "?"))
                     (server (format "Use %s of %s?"
                                     (string-replace "_" " " (cdr server))
                                     (string-replace "_" " " (car server))))
                     (t (concat does "?")))
               (when-let* ((input (cool-ai-step-input step)))
                 (cool-ai-step-cut (cool-ai-card--arguments input)
                                   cool-ai-step-lines all))))))))

(defconst cool-ai-card--scopes
  '(("session" . "in this session") ("localSettings" . "here")
    ("projectSettings" . "in this project, for all who work on it")
    ("userSettings" . "everywhere"))
  "Where a rule can be kept, and what that means.")

(defun cool-ai-card--rule-text (rule)
  "Return RULE, an object, in the way the settings write it."
  (let ((content (cool-ai-get rule :ruleContent)))
    (concat (cool-ai-get rule :toolName)
            (if content (format "(%s)" content) ""))))

(defun cool-ai-card--rule-says (rule)
  "Return what RULE, an object, is about, for people."
  (let ((tool (or (cool-ai-get rule :toolName) ""))
        (content (cool-ai-get rule :ruleContent)))
    (cond
     ((null content)
      (let ((server (cool-ai-step-server-tool (cool-ai-step-make :name tool))))
        (if server (format "%s of %s" (cdr server) (car server)) tool)))
     ((equal tool "Bash")
      (replace-regexp-in-string "[ :]?\\*\\'" " …" content))
     ((string-prefix-p "domain:" content)
      (concat "pages of " (substring content 7)))
     ;; Two slashes begin a whole path, and stars at the end mean all in it.
     (t (concat (pcase tool ("Read" "read ") ("Edit" "change ")
                       (_ (concat tool " ")))
                (replace-regexp-in-string
                 "\\`/\\(/\\)" "\\1"
                 (replace-regexp-in-string "/\\*\\*?\\'" "/" content)))))))

(defun cool-ai-card--update-text (update)
  "Return what UPDATE, a change of the rules, means."
  (pcase (cool-ai-get update :type)
    ((or "addRules" "replaceRules")
     (string-trim-right
      (concat (mapconcat #'cool-ai-card--rule-says (cool-ai-get update :rules)
                         ", ")
              " " (cdr (assoc (cool-ai-get update :destination)
                              cool-ai-card--scopes)))))
    ("setMode" (downcase (cool-ai-mode-label (cool-ai-get update :mode))))
    ("addDirectories"
     (concat "work in "
             (mapconcat #'abbreviate-file-name
                        (cool-ai-get update :directories) ", ")
             " too"))
    (type (or type ""))))

(defun cool-ai-card--updates (session request)
  "Return the changes of the rules that REQUEST of SESSION suggests.
They are (RULES DIRECTORIES MODE), three lists. Each of them is something
else, and nobody who allows one of them wants the others as well."
  (unless (or (cool-ai-get request :suppress_always_allow_rule)
              (cool-ai-get request :auto_mode_unchecked))
    (let (rules directories mode)
      (seq-doseq (update (cool-ai-get request :permission_suggestions))
        (pcase (cool-ai-get update :type)
          ((or "addRules" "replaceRules") (push update rules))
          ("setMode"
           (unless (equal (cool-ai-get update :mode)
                          (cool-ai-session-permission-mode session))
             (push update mode)))
          ("addDirectories"
           ;; Where it works already is suggested as well.
           (when-let* ((new (seq-remove
                             (lambda (directory)
                               (cool-ai-session-inside-p session directory))
                             (cool-ai-get update :directories))))
             (push (plist-put (copy-sequence update) :directories
                              (vconcat new))
                   directories)))))
      (list (nreverse rules) (nreverse directories) mode))))

(defun cool-ai-card--allow-more (session card updates)
  "Let Claude in SESSION do what CARD is about, and change the rules.
UPDATES are the changes."
  (dolist (update updates)
    (pcase (cool-ai-get update :type)
      ("setMode" (setf (cool-ai-session-permission-mode session)
                       (cool-ai-get update :mode)))
      ("addDirectories"
       (seq-doseq (directory (cool-ai-get update :directories))
         (cl-pushnew directory (cool-ai-session-directories session)
                     :test #'equal)))))
  (cool-ai-card--allow session card nil updates))

(defun cool-ai-card--more-button (session card key label updates)
  "Return the button with KEY that allows more than CARD of SESSION asks for.
LABEL is what it says before the UPDATES, the changes of the rules."
  (let ((all (mapconcat #'cool-ai-card--update-text updates ", ")))
    (list key (concat label (truncate-string-to-width all 44 nil nil "…"))
          (lambda () (cool-ai-card--allow-more session card updates))
          (concat "Yes, and from now on without asking:\n" all)
          ;; What the label has no place for is in the card.
          (and (> (string-width all) 44) all))))

(defun cool-ai-card--more-buttons (session card updates)
  "Return the buttons to allow more than what CARD of SESSION asks for.
UPDATES are as from ‘cool-ai-card--updates’. The first one has the key a."
  (cl-flet ((button (key label updates)
              (when updates
                (list (cool-ai-card--more-button session card key label
                                                 updates)))))
    (pcase-let* ((`(,rules ,directories ,mode) updates)
                 (buttons
                  (append (button "a" "Always: " rules)
                          (button "d" "Yes, and " directories)
                          (and mode (button "f" "Yes, and "
                                            (append mode directories))))))
      (when buttons
        (cons (cons "a" (cdr (car buttons))) (cdr buttons))))))

(defun cool-ai-card--own-rule (session card updates)
  "Ask for a rule to allow what CARD of SESSION is about.
UPDATES are as from ‘cool-ai-card--updates’."
  (let* ((rule (cool-ai-get (car (nth 0 updates)) :rules 0))
         (text (read-string "Always allow: " (cool-ai-card--rule-text rule)))
         (place (cool-ai-pick
                 "Allow it"
                 (mapcar (pcase-lambda (`(,scope . ,label))
                           (list label scope nil
                                 (equal scope "localSettings")))
                         cool-ai-card--scopes)))
         (text (string-trim text))
         (open (string-search "(" text))
         (new (if (and open (> open 0) (string-suffix-p ")" text))
                  (list :toolName (substring text 0 open)
                        :ruleContent (substring text (1+ open) -1))
                (list :toolName text))))
    (cool-ai-card--still session card)
    (cool-ai-card--allow session card nil
                         (list (list :type "addRules" :rules (vector new)
                                     :behavior "allow" :destination place)))))

(defun cool-ai-card--edit-first (session card)
  "Let the user change what CARD of SESSION is about, then do that."
  (pcase-let* ((step (cool-ai-card-step card))
               (`(,_ ,key ,mode) (assoc (cool-ai-step-name step)
                                        cool-ai-card--editable)))
    (cool-ai-text-edit
     "change" (or (cool-ai-step-get step key) "")
     (or mode (cool-ai-file-mode (cool-ai-step-file step)))
     "This is done in place of what Claude wanted"
     (lambda (text)
       (cool-ai-card--still session card)
       (cool-ai-card--allow
        session card
        (plist-put (copy-sequence (cool-ai-step-input step)) key text))))))

(defun cool-ai-card--usual-buttons (session card updates)
  "Return the buttons to let Claude do what CARD of SESSION is about, or not.
UPDATES are as from ‘cool-ai-card--updates’."
  (let ((more (cool-ai-card--more-buttons session card updates)))
    `(,(list "y" "Yes" (lambda () (cool-ai-card--allow session card))
             "Do it this once")
      ,@(take 1 more)
      ,(list "n" "No…" (lambda () (cool-ai-card--refuse session card))
             "Don’t do it, and say what to do instead if you like")
      ,@(when (assoc (cool-ai-step-name (cool-ai-card-step card))
                     cool-ai-card--editable)
          (list (list "e" "Change it"
                      (lambda () (cool-ai-card--edit-first session card))
                      "Change it, then do it")))
      ,@(when (nth 0 updates)
          (list (list "r" "Rule…"
                      (lambda () (cool-ai-card--own-rule session card updates))
                      "Always allow what a rule of your own says")))
      ,@(cdr more))))

(defun cool-ai-card--permit-look (session card)
  "Return how CARD of SESSION looks, which asks to use a tool."
  (pcase-let*
      ((request (cool-ai-card-data card))
       (`(,title ,body ,right) (cool-ai-card--what session card))
       (reason (cool-ai-get request :decision_reason))
       (blocked (cool-ai-get request :blocked_path))
       (unsaved (cool-ai-card--unsaved card))
       (buttons (cool-ai-card--usual-buttons
                 session card (cool-ai-card--updates session request)))
       (notes
        (delq
         nil
         (list
          (when (cool-ai-get request :agent_id) "An agent of Claude asks this.")
          (when (and blocked (not (cool-ai-session-inside-p session blocked)))
            (format "%s is outside of where Claude works."
                    (abbreviate-file-name blocked)))
          (when-let* ((long (seq-filter (lambda (button) (nth 4 button))
                                        buttons)))
            (mapconcat (lambda (button)
                         (format "%s is for all of this: %s" (nth 0 button)
                                 (cool-ai-card--honest (nth 4 button))))
                       long "\n"))
          (when (and (stringp reason) (not (string-blank-p reason)))
            (substring-no-properties
             (cool-ai-clean-output (string-trim reason))))))))
    (when unsaved
      (setq buttons
            (append buttons
                    (list (list "s" "Save the buffer first"
                                (lambda ()
                                  (with-current-buffer unsaved (save-buffer))
                                  (cool-ai-thread-touch session))
                                "Save what you changed in Emacs")))))
    (when (cool-ai-get request :default_to_no)
      (setq buttons (let ((no (assoc "n" buttons)))
                      (cons no (delq no buttons)))))
    (list :title title :right right :buttons buttons
          :body (concat
                 body
                 (when unsaved
                   (propertize (format "%s has changes that aren’t saved yet.\n"
                                       (buffer-name unsaved))
                               'face 'cool-ai-bad))
                 (when notes
                   (propertize (concat (string-join notes "\n") "\n")
                               'face 'cool-ai-dim))))))

;;;; The same for Emacs

(defun cool-ai-card--emacs-look (session card)
  "Return how CARD of SESSION looks, which asks to use a tool of Emacs."
  (pcase-let* ((data (cool-ai-card-data card))
               (`(,title ,body) (cool-ai-card--what session card))
               (code (eq (plist-get data :kind) 'code))
               (private (plist-get data :private))
               (yes (lambda () (cool-ai-card--allow session card))))
    (list
     :title title
     :body (concat body
                   (when private
                     (propertize "This is something private, as \
‘cool-ai-emacs-private’ says.\n"
                                 'face 'cool-ai-dim)))
     :buttons
     (delq
      nil
      (list
       (list "y" "Yes" yes "Do it this once")
       (unless private
         (list "a" "Always in this session"
               (lambda ()
                 (if code (setf (cool-ai-session-code session) 'always)
                   (setf (cool-ai-session-info session) 'always))
                 (funcall yes))
               "Don’t ask again in this session. The line at the top shows it"))
       (list "n" "No…" (lambda () (cool-ai-card--refuse session card))
             "Don’t do it, and say what to do instead if you like")
       (when code
         (list "e" "Change it"
               (lambda () (cool-ai-card--edit-first session card))
               "Change it, then run it")))))))

;;;; Plans

(defun cool-ai-card--plan-look (session card)
  "Return how CARD of SESSION looks, which asks to approve a plan."
  (let* ((step (cool-ai-card-step card))
         (plan (or (cool-ai-step-get step :plan) ""))
         (asks (cool-ai-step-get step :allowedPrompts))
         (shown (gethash (cool-ai-step-id step)
                         (cool-ai-session-steps session)))
         (request (cool-ai-card-data card))
         ;; claude says if it has that, or else its models do.
         (auto (if (plist-member request :auto_mode_offered)
                   (cool-ai-get request :auto_mode_offered)
                 (seq-some (lambda (model)
                             (cool-ai-get model :supportsAutoMode))
                           (cool-ai-session-models session))))
         (go (lambda (mode)
               (lambda ()
                 (setf (cool-ai-session-permission-mode session) mode)
                 (cool-ai-card--allow
                  session card (plist-get request :changed)
                  (list (list :type "setMode" :mode mode
                              :destination "session")))))))
    (list
     :title "The plan is ready. Shall I go on?"
     :body (concat
            (unless shown
              (cool-ai-markdown plan (cool-ai-card--columns session)))
            (when (length> asks 0)
              (concat (propertize "It includes\n" 'face 'cool-ai-dim)
                      (mapconcat (lambda (ask)
                                   (concat "• " (cool-ai-get ask :prompt) "\n"))
                                 asks))))
     :buttons
     (delq
      nil
      (list
       (list "y" "Yes, edit freely" (funcall go "acceptEdits")
             "Files are changed, moved and removed without asking, the rest \
is asked about")
       (list "a" "Yes, ask me each time" (funcall go "default")
             "You see each change before it is made")
       (when auto
         (list "o" "Yes, on its own" (funcall go "auto")
               "Another model judges what is safe"))
       (list "e" "Change the plan"
             (lambda ()
               (cool-ai-text-edit
                "plan" plan (if (fboundp 'markdown-mode) 'markdown-mode
                              'text-mode)
                "The plan as you want it"
                (lambda (text)
                  (cool-ai-card--still session card)
                  (let ((input (plist-put (copy-sequence (cool-ai-step-input
                                                          step))
                                          :plan text)))
                    (setf (cool-ai-card-data card)
                          (plist-put (cool-ai-card-data card) :changed input)
                          (cool-ai-step-input step) input)
                    (cool-ai-card--show-plan session card)
                    (cool-ai-card-goto session)))))
             "Write in the plan yourself")
       (list "n" "Not yet…" (lambda () (cool-ai-card--refuse session card))
             "Keep planning, and say what should change"))))))

;;;; Questions

(defun cool-ai-card--question (card &optional index)
  "Return the question of CARD that shows, or that at INDEX."
  (cool-ai-get (plist-get (cool-ai-card-data card) :questions)
               (or index (plist-get (cool-ai-card-data card) :index))))

(defun cool-ai-card--answers (card &optional index)
  "Return the answers in CARD to the question that shows, or that at INDEX."
  (cdr (assq (or index (plist-get (cool-ai-card-data card) :index))
             (plist-get (cool-ai-card-data card) :answers))))

(defun cool-ai-card--go-to-question (session card index)
  "Show the question at INDEX of CARD of SESSION."
  (setf (cool-ai-card-data card)
        (plist-put (cool-ai-card-data card) :index index)
        (cool-ai-card-focus card) nil
        (cool-ai-card-since card) (float-time))
  (cool-ai-thread-touch session)
  (cool-ai-card-goto session))

(defun cool-ai-card--own-answers (question answers)
  "Return those of ANSWERS that the options of QUESTION don’t have."
  (seq-remove (lambda (answer)
                (seq-some (lambda (option)
                            (equal (cool-ai-get option :label) answer))
                          (cool-ai-get question :options)))
              answers))

(defun cool-ai-card--answer (session card answer &optional written)
  "Answer the question of CARD of SESSION that shows with ANSWER.
WRITTEN is non-nil if that is no option, but what the user wrote. It
is in place of what they wrote before, and goes on to what is next."
  (let* ((data (cool-ai-card-data card))
         (index (plist-get data :index))
         (question (cool-ai-card--question card))
         (many (cool-ai-get question :multiSelect))
         (before (cool-ai-card--answers card))
         (now (cond ((not many) (list answer))
                    (written
                     (append (seq-difference
                              before (cons answer (cool-ai-card--own-answers
                                                   question before)))
                             (list answer)))
                    ((member answer before) (remove answer before))
                    (t (append before (list answer)))))
         (answers (cons (cons index now)
                        (assq-delete-all index (copy-alist
                                                (plist-get data :answers))))))
    (setf (cool-ai-card-data card) (plist-put data :answers answers))
    (if (and many (not written))
        (progn (cool-ai-thread-touch session)
               (cool-ai-thread-flush session))
      (cool-ai-card--next-question session card))))

(defun cool-ai-card--next-question (session card)
  "Go to the next question in CARD of SESSION, or send the answers."
  (let* ((count (length (plist-get (cool-ai-card-data card) :questions)))
         (index (plist-get (cool-ai-card-data card) :index))
         (open (seq-find (lambda (index)
                           (null (cool-ai-card--answers card index)))
                         (append (number-sequence (1+ index) (1- count))
                                 (number-sequence 0 (1- index))))))
    (cond ((null (cool-ai-card--answers card))
           (message "Choose at least one, or write an answer"))
          ((= count 1) (cool-ai-card--send-answers session card))
          ;; After the last one all of them show once more.
          (t (cool-ai-card--go-to-question session card (or open count))))))

(defun cool-ai-card--send-answers (session card)
  "Send the answers in CARD of SESSION."
  (let* ((data (cool-ai-card-data card))
         (answers nil) (notes nil) (index 0))
    (seq-doseq (question (plist-get data :questions))
      (let* ((key (intern (concat ":" (cool-ai-get question :question))))
             (chosen (cool-ai-card--answers card index))
             (preview (seq-some
                       (lambda (option)
                         (and (member (cool-ai-get option :label) chosen)
                              (cool-ai-get option :preview)))
                       (cool-ai-get question :options))))
        (setq answers (append answers (list key (string-join chosen ", "))))
        (when preview
          (setq notes (append notes (list key (list :preview preview)))))
        (cl-incf index)))
    (cool-ai-card--allow
     session card
     (append (list :questions (plist-get data :questions) :answers answers)
             (when notes (list :annotations notes))))))

(defun cool-ai-card--tabs (session card)
  "Return a line with all questions of CARD of SESSION."
  (let ((index -1) (now (plist-get (cool-ai-card-data card) :index)))
    (concat
     (mapconcat
      (lambda (question)
        (cl-incf index)
        (let ((index index) (on (= index now)))
          (cool-ai-link-text
           (concat (cond ((cool-ai-card--answers card index) "✓ ")
                         (on "● ") (t "○ "))
                   (or (cool-ai-get question :header)
                       (format "Question %d" (1+ index))))
           (lambda () (cool-ai-card--go-to-question session card index))
           (cool-ai-get question :question)
           (if on 'cool-ai-choice-on 'cool-ai-choice))))
      (plist-get (cool-ai-card-data card) :questions) "   ")
     "\n")))

(defun cool-ai-card--questions-look (session card)
  "Return how CARD of SESSION looks, which asks questions."
  (let* ((data (cool-ai-card-data card))
         (questions (plist-get data :questions))
         (count (length questions))
         (index (plist-get data :index))
         (tabs (if (> count 1) (concat (cool-ai-card--tabs session card) "\n")
                 ""))
         (skip (list "n" "Don’t answer"
                     (lambda ()
                       (cool-ai-card--deny
                        session card "I don’t want to answer this now. Go on \
with what seems best to you, or ask in the conversation."))
                     "Let Claude decide")))
    (if (= index count)
        (list
         :title "Are these your answers?"
         :body
         (concat
          tabs
          (let ((index -1))
            (mapconcat
             (lambda (question)
               (cl-incf index)
               (concat (propertize
                        (concat (cool-ai-get question :question) "\n")
                        'face 'cool-ai-dim)
                       "→ " (string-join (cool-ai-card--answers card index)
                                         ", ")
                       "\n"))
             questions)))
         :buttons
         (list (list "y" "Send them"
                     (lambda () (cool-ai-card--send-answers session card))
                     "Send the answers")
               (list "b" "Back" (lambda ()
                                  (cool-ai-card--go-to-question
                                   session card (1- count)))
                     "Change an answer")
               skip))
      (let* ((question (elt questions index))
             (many (cool-ai-get question :multiSelect))
             (chosen (cool-ai-card--answers card))
             (options (append (cool-ai-get question :options) nil))
             (columns (cool-ai-card--columns session))
             (number 0) (entries nil) (preview nil)
             ;; An answer of one’s own, on the way back.
             (own (cool-ai-card--own-answers question chosen))
             (body
              (mapconcat
               (lambda (option)
                 (cl-incf number)
                 (let* ((key (number-to-string number))
                        (label (or (cool-ai-get option :label) ""))
                        (on (member label chosen))
                        (help (cool-ai-get option :description))
                        (entry
                         (list key label
                               (lambda ()
                                 (cool-ai-card--answer session card label))
                               (or help label))))
                   (push entry entries)
                   (when (equal (cool-ai-card-focus card) key)
                     (setq preview (cool-ai-get option :preview)))
                   (concat
                    (propertize
                     (cool-ai-link-text
                      (concat (propertize key 'face 'cool-ai-dim) " "
                              (if many (if on "☑ " "☐ ") (if on "● " "○ "))
                              (propertize label 'face
                                          (if on 'cool-ai-choice-on
                                            'cool-ai-strong)))
                      (nth 2 entry) (nth 3 entry))
                     'cool-ai-id (cool-ai-card--id key))
                    "\n"
                    (when help
                      (cool-ai--indented
                       (concat (propertize help 'face 'cool-ai-dim) "\n")
                       "    " "    ")))))
               options ""))
             (done (list "y" "Done"
                         (lambda ()
                           (cool-ai-card--next-question session card))
                         "That is all")))
        (list
         :title (or (cool-ai-get question :question) "")
         :body (concat tabs body
                       (when own (concat "→ " (string-join own ", ") "\n"))
                       (when preview
                         (concat "\n" (cool-ai-markdown preview columns))))
         :buttons (append (nreverse entries) (and many (list done)) (list skip))
         :flow (append (and many (list done)) (list skip))
         :hint (if many "any number of them" "or write your own answer"))))))

;;;; Forms of servers

;; The composer asks for one field after the other: what you write there
;; fills in the field with the mark, and RET goes on to the next one. After
;; the last field RET sends the form.

(defun cool-ai-card--fields (card)
  "Return the fields of the form that CARD is, as (KEY SCHEMA)."
  (seq-partition (cool-ai-get (plist-get (cool-ai-card-data card) :request)
                              :requested_schema :properties)
                 2))

(defun cool-ai-card--field (card)
  "Return the field with the mark in the form that CARD is, or nil."
  (nth (or (plist-get (cool-ai-card-data card) :at) 0)
       (cool-ai-card--fields card)))

(defun cool-ai-card--needed-p (card key)
  "Return non-nil if the form that CARD is can’t do without KEY."
  (seq-contains-p (cool-ai-get (plist-get (cool-ai-card-data card) :request)
                               :requested_schema :required)
                  (substring (symbol-name key) 1)))

(defun cool-ai-card--field-title (field)
  "Return what FIELD of a form is called."
  (or (cool-ai-get (cadr field) :title)
      (substring (symbol-name (car field)) 1)))

(defun cool-ai-card--defaults (request)
  "Return the values that the form of REQUEST starts with."
  (cl-loop for (key schema)
           on (cool-ai-get request :requested_schema :properties) by #'cddr
           for value = (plist-get schema :default)
           unless (memq value '(nil :null)) append (list key value)))

(defun cool-ai-card--field-options (schema)
  "Return what a field with SCHEMA can be, as (LABEL VALUE), or nil."
  (let ((schema (or (cool-ai-get schema :items) schema)))
    (cond
     ((equal (cool-ai-get schema :type) "boolean") '(("yes" t) ("no" :false)))
     ((cool-ai-get schema :enum)
      (cl-loop for value across (cool-ai-get schema :enum) for number from 0
               collect (list (or (cool-ai-get schema :enumNames number)
                                 (format "%s" value))
                             value)))
     (t (cl-loop for one across (or (cool-ai-get schema :oneOf)
                                    (cool-ai-get schema :anyOf) [])
                 for value = (cool-ai-get one :const)
                 when value
                 collect (list (or (cool-ai-get one :title) (format "%s" value))
                               value))))))

(defun cool-ai-card--field-help (field)
  "Return what the composer says about FIELD of a form."
  (let* ((schema (cadr field)) (type (cool-ai-get schema :type))
         (low (cool-ai-get schema :minimum))
         (high (cool-ai-get schema :maximum)))
    (string-join
     (delq nil
           (list (cool-ai-card--field-title field)
                 (cool-ai-get schema :description)
                 (cond ((equal type "array") "With commas between them")
                       ((not (member type '("number" "integer"))) nil)
                       ((and low high) (format "%s to %s" low high))
                       (low (format "At least %s" low))
                       (high (format "At most %s" high)))))
     "   ")))

(defun cool-ai-card--field-value (schema text)
  "Return (VALUE) for TEXT in a field with SCHEMA, or what is wrong with it."
  (let ((options (cool-ai-card--field-options schema))
        (type (cool-ai-get schema :type))
        (low (or (cool-ai-get schema :minimum)
                 (cool-ai-get schema :minLength)))
        (high (or (cool-ai-get schema :maximum)
                  (cool-ai-get schema :maxLength))))
    (cl-flet ((option (text)
                (or (seq-find (lambda (option)
                                (string-equal-ignore-case text (car option)))
                              options)
                    (seq-find (lambda (option)
                                (string-prefix-p text (car option) t))
                              options)))
              (between (number value what)
                (cond ((and low (< number low))
                       (format "At least %s%s" low what))
                      ((and high (> number high))
                       (format "At most %s%s" high what))
                      (t (list value)))))
      (cond
       ((equal type "array")
        (let ((parts (split-string text "," t "[ \t\n]+")))
          (cond ((null options) (list (vconcat parts)))
                ((seq-every-p #'option parts)
                 (list (vconcat (mapcar (lambda (part) (nth 1 (option part)))
                                        parts))))
                (t (concat "Some of these: "
                           (mapconcat #'car options ", "))))))
       (options (let ((option (option text)))
                  (if option (cdr option)
                    (concat "One of these: " (mapconcat #'car options ", ")))))
       ((member type '("number" "integer"))
        (let ((number (and (string-match-p (if (equal type "integer")
                                               "\\`[-+]?[0-9]+\\'"
                                             "\\`[-+]?[0-9]*\\.?[0-9]+\\'")
                                           text)
                           (string-to-number text))))
          (if number (between number number "") "This has to be a number")))
       (t (between (length text) text " characters"))))))

(defun cool-ai-card--show-value (schema value)
  "Return VALUE of a field with SCHEMA for people."
  (let ((options (cool-ai-card--field-options schema)))
    (cl-flet ((show (value)
                (or (car (seq-find (lambda (option)
                                     (equal (nth 1 option) value))
                                   options))
                    (format "%s" value))))
      (cond ((null value) "…")
            ((vectorp value) (mapconcat #'show value ", "))
            (t (show value))))))

(defun cool-ai-card--mark-field (session card index)
  "Have the composer of SESSION ask for the field INDEX of the form CARD."
  (setf (cool-ai-card-data card) (plist-put (cool-ai-card-data card) :at index))
  (cool-ai-thread-touch session)
  (cool-ai-in-session session
    (cool-ai-thread-goto-input)
    (cool-ai-dock-refresh)))

(defun cool-ai-card--fill (session card text)
  "Put TEXT in the field with the mark of the form CARD, and go on.
Without TEXT the field stays as it is. SESSION is where the form is."
  (let* ((data (cool-ai-card-data card)) (values (plist-get data :values))
         (index (or (plist-get data :at) 0))
         (field (cool-ai-card--field card)) (key (car field))
         (value (and text field (cool-ai-card--field-value (cadr field) text))))
    (cond
     ((and text (null field))
      (cool-ai-dock-set-input session text)
      (message "RET alone sends the form"))
     ((null field) (cool-ai-card--answer-form session card "accept"))
     ((stringp value)
      (cool-ai-dock-set-input session text)
      (message "%s" value))
     ((and (null text) (not (plist-member values key))
           (cool-ai-card--needed-p card key))
      (message "%s is needed" (cool-ai-card--field-title field)))
     (t
      (when value
        (setf (cool-ai-card-data card)
              (plist-put data :values (plist-put (copy-sequence values)
                                                 key (car value)))))
      (cool-ai-card--mark-field session card (1+ index))))))

(defun cool-ai-card-options (session)
  "Return what the field that SESSION asks for can be, as choices, or nil."
  (when-let* ((card (car (cool-ai-session-cards session)))
              ((eq (cool-ai-card-kind card) 'form))
              (field (cool-ai-card--field card))
              ((not (equal (cool-ai-get (cadr field) :type) "array"))))
    (let* ((data (cool-ai-card-data card))
           (now (plist-get (plist-get data :values) (car field)))
           (options (mapcar (pcase-lambda (`(,label ,value))
                              (list label value "" (equal value now)))
                            (cool-ai-card--field-options (cadr field)))))
      (if (or (null options) now
              (cool-ai-card--needed-p card (car field)))
          options
        (cons (list "nothing" 'nothing "Leave it empty") options)))))

(defun cool-ai-card--answer-form (session card action)
  "Send ACTION, accept or decline, for the form that CARD of SESSION is."
  (let* ((data (cool-ai-card-data card))
         (values (plist-get data :values))
         (missing (and (equal action "accept")
                       (cl-position-if
                        (lambda (field)
                          (and (cool-ai-card--needed-p card (car field))
                               (not (plist-member values (car field)))))
                        (cool-ai-card--fields card)))))
    (if missing
        (progn (cool-ai-card--mark-field session card missing)
               (message "%s is needed" (cool-ai-card--field-title
                                        (cool-ai-card--field card))))
      (cool-ai-link-answer
       (cool-ai-session-link session) (cool-ai-card-id card)
       (append (list :action action)
               (when (and values (equal action "accept"))
                 (list :content values))))
      (cool-ai-card--remove session card))))

(defun cool-ai-card--form-look (session card)
  "Return how CARD of SESSION looks, which has a form of a server."
  (let* ((data (cool-ai-card-data card))
         (request (plist-get data :request))
         (values (plist-get data :values))
         (url (and (equal (cool-ai-get request :mode) "url")
                   (cool-ai-get request :url)))
         (at (or (plist-get data :at) 0))
         (entries nil)
         (fields
          (cl-loop
           for field in (cool-ai-card--fields card) for index from 0
           for entry = (let ((index index))
                         (list (number-to-string (1+ index))
                               (cool-ai-card--field-title field)
                               (lambda ()
                                 (cool-ai-card--mark-field session card index))
                               "Click to fill it in below"))
           do (push entry entries)
           concat
           (concat
            (propertize
             (cool-ai-link-text
              (concat (if (= index at) (propertize "▸ " 'face 'cool-ai-accent)
                        "  ")
                      (propertize (nth 1 entry)
                                  'face (if (= index at) 'cool-ai-strong
                                          'cool-ai-dim))
                      "  "
                      (propertize (cool-ai-card--show-value
                                   (cadr field) (plist-get values (car field)))
                                  'face 'cool-ai-choice-on))
              (nth 2 entry) (nth 3 entry))
             'cool-ai-id (cool-ai-card--id (car entry)))
            "\n")))
         (send (list "y" (if url "Done" "Send")
                     (lambda () (cool-ai-card--answer-form session card
                                                           "accept"))
                     "Send this to the server"))
         (open (when url
                 (list "o" "Open the page" (lambda () (browse-url url)) url)))
         (no (list "n" "Decline"
                   (lambda ()
                     (cool-ai-card--answer-form session card "decline"))
                   "Don’t tell")))
    (list
     :title (format "%s wants to know something"
                    (or (cool-ai-get request :display_name)
                        (cool-ai-get request :mcp_server_name) "A server"))
     :body (concat (or (cool-ai-get request :message) "") "\n"
                   (when url (concat (propertize (cool-ai-card--honest url)
                                                 'face 'cool-ai-link)
                                     "\n"))
                   (unless (string-empty-p fields) (concat "\n" fields)))
     :buttons (append (nreverse entries) (delq nil (list open send no)))
     :flow (delq nil (list open send no)))))

;;;; What Emacs asks

(defun cool-ai-card--choice-look (session card)
  "Return how CARD of SESSION looks, which Emacs itself asks."
  (let* ((data (cool-ai-card-data card)) (number 0))
    (list
     :title (plist-get data :title)
     :body (when-let* ((text (plist-get data :text)))
             (concat (string-trim-right text) "\n"))
     :buttons
     (mapcar
      (pcase-lambda (`(,label ,function))
        (list (cond ((string-prefix-p "Yes" label) "y")
                    ((string-prefix-p "No" label) "n")
                    (t (number-to-string (cl-incf number))))
              label
              (lambda ()
                (cool-ai-card--remove session card)
                (funcall function))
              label))
      (plist-get data :choices)))))

;;;; Keys

(defun cool-ai-card--entry (key)
  "Return the button with KEY of the card that shows in this buffer."
  (when-let* ((card (car (and cool-ai-this-session
                              (cool-ai-session-cards cool-ai-this-session)))))
    (assoc key (cool-ai-card-buttons card))))

(defun cool-ai-card-early-p (session)
  "Return non-nil if the card of SESSION came just now, and say so.
Then what was typed wasn’t meant for it."
  (let ((since (cool-ai-card-since (car (cool-ai-session-cards session)))))
    (when (and since (< (- (float-time) since) 0.5))
      (message "This just came, look at it first")
      t)))

(defun cool-ai-card-key ()
  "Press the button of the card with the key that was typed."
  (interactive)
  (let ((entry (cool-ai-card--entry (char-to-string last-command-event))))
    ;; Who was just writing goes on with that.
    (if (cool-ai-card-early-p cool-ai-this-session) (cool-ai-thread-type 1)
      (funcall (nth 2 entry)))))

(defun cool-ai-card-press ()
  "Press the button at point, or the usual one of the card."
  (interactive)
  (unless (cool-ai-card-early-p cool-ai-this-session)
    (if (get-text-property (point) 'cool-ai-action) (cool-ai-button-press)
      (cool-ai-card-goto cool-ai-this-session))))

(defun cool-ai-card--places (session)
  "Return where the buttons of the card of SESSION start, as (POS . KEY)."
  (let* ((pos (marker-position (cool-ai-session-dock session)))
         (end (marker-position (cool-ai-session-input session)))
         (card (car (cool-ai-session-cards session)))
         (keys (mapcar (lambda (entry) (cons (cool-ai-card--id (car entry))
                                             (car entry)))
                       (append (cool-ai-card-buttons card)
                               '(("n") ("b")))))
         (places nil))
    (while (< pos end)
      (let ((id (get-text-property pos 'cool-ai-id)))
        (when id (push (cons pos (cdr (assq id keys))) places))
        (setq pos (or (next-single-property-change pos 'cool-ai-id nil end)
                      end))))
    (nreverse places)))

(defun cool-ai-card--go (session place)
  "Go to PLACE, a button of the card of SESSION as (POS . KEY)."
  (let ((card (car (cool-ai-session-cards session))))
    (goto-char (car place))
    (dolist (window (get-buffer-window-list nil nil t))
      (when (>= (window-point window) (cool-ai-session-dock session))
        (set-window-point window (car place))))
    ;; What is shown of the choices may depend on where point is.
    (unless (equal (cool-ai-card-focus card) (cdr place))
      (setf (cool-ai-card-focus card) (cdr place))
      (when (eq (cool-ai-card-kind card) 'questions)
        (cool-ai-thread-touch session)
        (cool-ai-thread-flush session)))))

(defun cool-ai-card-goto (session &optional gently)
  "Go to the usual choice of the first card of SESSION.
With GENTLY non-nil only do it if nothing is typed in the composer."
  (cool-ai-in-session session
    (cool-ai-thread-flush session)
    (when-let* ((card (car (cool-ai-session-cards session)))
                (places (cool-ai-card--places session)))
      (when (or (not gently)
                (and (= (cool-ai-session-input session) (point-max))
                     (>= (if-let* ((window (get-buffer-window nil 'visible)))
                             (window-point window)
                           (point))
                         (cool-ai-session-dock session))))
        (cool-ai-card--go
         session (or (rassoc (caar (cool-ai-card-buttons card)) places)
                     (car places)))))))

(defun cool-ai-card-next (&optional count)
  "Go to the next button of the card, or COUNT further.
After the last one comes the composer."
  (interactive "p")
  (let* ((session cool-ai-this-session)
         (count (or count 1))
         (places (cool-ai-card--places session))
         (rest (if (> count 0)
                   (seq-filter (lambda (place) (> (car place) (point))) places)
                 (seq-filter (lambda (place)
                               (< (car place)
                                  (previous-single-property-change
                                   (1+ (point)) 'cool-ai-id nil (point-min))))
                             (reverse places)))))
    (cond (rest (cool-ai-card--go session (or (nth (1- (abs count)) rest)
                                              (car (last rest)))))
          ((> count 0) (cool-ai-thread-goto-input))
          (t (forward-line -1)))))

(defun cool-ai-card-previous (&optional count)
  "Go to the button of the card before point, or COUNT further."
  (interactive "p")
  (cool-ai-card-next (- (or count 1))))

(defun cool-ai-card--waiting ()
  "Return the session whose card is meant, this one or the last one asked."
  (or (seq-find #'cool-ai-session-cards
                (cons (cool-ai-current t) (cool-ai-live-sessions)))
      (user-error "Claude doesn’t wait for a decision")))

(defun cool-ai-card--first-entry (session key)
  "Return the button with KEY of the first card of SESSION, or nil."
  (cool-ai-thread-flush session)
  (assoc key (cool-ai-card-buttons (car (cool-ai-session-cards session)))))

(defun cool-ai-yes ()
  "Say yes to what Claude asks, from any buffer.
If there is more than yes and no to choose from, go to it. Where
Claude changed something in this buffer, take that."
  (interactive)
  (if (cool-ai-edit-at-point t) (cool-ai-edit-take)
    (let* ((session (cool-ai-card--waiting))
           (card (car (cool-ai-session-cards session)))
           (yes (cool-ai-card--first-entry session "y")))
      (if (and yes (memq (cool-ai-card-kind card) '(permit emacs plan)))
          (funcall (nth 2 yes))
        (cool-ai-show session)
        (if (cool-ai-card-options session) (cool-ai-dock-refresh)
          (cool-ai-card-goto session))))))

(defun cool-ai-no (&optional reason)
  "Say no to what Claude asks, from any buffer.
REASON is what it should do instead; without one it stops. Where
Claude changed something in this buffer, leave that as it was."
  (interactive
   (unless (cool-ai-edit-at-point t)
     (cool-ai-card--waiting)
     (list (read-string "No. What should Claude do instead? "))))
  (if (cool-ai-edit-at-point t) (cool-ai-edit-leave)
    (let* ((session (cool-ai-card--waiting))
           (card (car (cool-ai-session-cards session)))
           (no (cool-ai-card--first-entry session "n")))
      (when (and reason (string-blank-p reason)) (setq reason nil))
      (cond
       ((and no (or (memq (cool-ai-card-kind card) '(form choice))
                    (and (eq (cool-ai-card-kind card) 'questions)
                         (null reason))))
        (funcall (nth 2 no)))
       ;; This is no answer to what it asks.
       ((eq (cool-ai-card-kind card) 'questions)
        (cool-ai-card--deny session card reason))
       (t (cool-ai-card-say session (or reason "no")))))))

;;;; Texts to change

(defvar-local cool-ai-text--done nil
  "What gets the text of this buffer when it is done.")

(defvar cool-ai-text-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'cool-ai-text-done)
    (define-key map (kbd "C-c C-k") #'cool-ai-text-cancel)
    map)
  "Keys in a text that goes back to Claude.")

(define-minor-mode cool-ai-text-mode
  "Mode for a text that goes back to Claude when it is done."
  :lighter " cool-ai" :interactive nil)

(defun cool-ai-text--show (buffer)
  "Show BUFFER, which has a text to change."
  (pop-to-buffer buffer '((display-buffer-below-selected)
                          (window-height . 0.4))))

(defun cool-ai-text-edit (name text mode hint done &optional label)
  "Let the user change TEXT in a buffer with MODE, then call DONE with it.
NAME is for the buffer, and HINT says what it is for. LABEL is on the
button for being done, \"Use it\" by default. If DONE signals an
error, the text stays there."
  (cool-ai-text--show (generate-new-buffer (format "*cool-ai %s*" name)))
  (insert text)
  (goto-char (point-min))
  (with-demoted-errors "%S" (funcall (or mode #'text-mode)))
  (cool-ai-text-mode 1)
  (setq cool-ai-text--done done
        buffer-undo-list nil
        header-line-format
        (list " " hint ".  "
              (cool-ai-button (or label "Use it") #'cool-ai-text-done
                              :key "C-c C-c" :main t)
              " "
              (cool-ai-button "Leave it" #'cool-ai-text-cancel :key "C-c C-k")))
  (set-buffer-modified-p nil))

(defun cool-ai-text-done ()
  "Use the text of this buffer."
  (interactive nil cool-ai-text-mode)
  (let ((done (or cool-ai-text--done
                  (user-error "This text doesn’t belong to a session")))
        (text (buffer-substring-no-properties (point-min) (point-max)))
        (buffer (current-buffer))
        (used nil))
    (quit-window)
    (unwind-protect
        (progn (funcall done text)
               (setq used t))
      (cond ((not (buffer-live-p buffer)))
            (used (kill-buffer buffer))
            (t (cool-ai-text--show buffer))))))

(defun cool-ai-text-cancel ()
  "Leave everything as it was before this text was changed."
  (interactive nil cool-ai-text-mode)
  (set-buffer-modified-p nil)
  (quit-window t))

(provide 'cool-ai-cards)
;;; cool-ai-cards.el ends here
