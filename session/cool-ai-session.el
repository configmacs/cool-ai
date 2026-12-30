;;; cool-ai-session.el --- What is said and done  -*- lexical-binding: t; -*-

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

;; What is said and done in a session.
;;
;; A session is one conversation with Claude, in one buffer, over one link. This
;; file starts it, sends what the user writes, turns what comes back into blocks
;; of the thread, and keeps the numbers: time, tokens, cost, changed files.
;;
;; How it looks is in cool-ai-thread, and the dock, the composer and the keys
;; are in cool-ai-dock.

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
(require 'cool-ai-memory)

(declare-function cool-ai-session-mode "cool-ai-dock")
(declare-function cool-ai-dock-setup "cool-ai-dock")
(declare-function cool-ai-dock-show-old "cool-ai-dock")
(declare-function cool-ai-dock-edit "cool-ai-dock")
(declare-function cool-ai-dock-put-back "cool-ai-dock")
(declare-function cool-ai-show "cool-ai-dock")
(declare-function cool-ai-card-ask "cool-ai-cards")
(declare-function cool-ai-card-cancel "cool-ai-cards")
(declare-function cool-ai-card-clear "cool-ai-cards")
(declare-function cool-ai-card-choose "cool-ai-cards")
(declare-function cool-ai-card-permit "cool-ai-cards")
(declare-function cool-ai-rate "cool-ai-lisp")
(declare-function cool-ai-changes "cool-ai-panels")
(declare-function project-root "project")

;;;; Options

(defcustom cool-ai-default-model nil
  "The model of new sessions, like \"opus\", or nil for the usual one.
The usual one is what the settings of claude say."
  :type '(choice (const :tag "The usual one" nil) string)
  :group 'cool-ai)

(defcustom cool-ai-default-effort nil
  "The effort of new sessions, or nil for the usual one."
  :type '(choice (const :tag "The usual one" nil)
                 (const "low") (const "medium") (const "high")
                 (const "xhigh") (const "max"))
  :group 'cool-ai)

(defcustom cool-ai-default-mode nil
  "The permission mode of new sessions, or nil for the usual one.
See ‘cool-ai-modes’."
  :type '(choice (const :tag "The usual one" nil)
                 (const :tag "Ask first" "default")
                 (const :tag "Edit freely" "acceptEdits")
                 (const :tag "Plan first" "plan")
                 (const :tag "On its own" "auto")
                 (const :tag "Only what is allowed" "dontAsk"))
  :group 'cool-ai)

(defcustom cool-ai-default-auto nil
  "If non-nil, new sessions pick the model and effort for each message.
How hard a message is decides, see ‘cool-ai-levels’. In a conversation
with more than ‘cool-ai-auto-until’ tokens they stay as they are."
  :type 'boolean
  :group 'cool-ai)

(defcustom cool-ai-auto-until 30000
  "How many tokens a conversation has at most to change the model by itself.
Another model or effort has to read all of it again at the full price,
in a long conversation that takes more than an easier model saves."
  :type 'natnum
  :group 'cool-ai)

(defcustom cool-ai-levels
  '(("haiku" "low") ("sonnet" "medium") ("sonnet" "high") ("opus" "high")
    ("opus" "xhigh") ("opus" "max"))
  "The models and efforts to pick from, from the cheapest to the best.
Each is (MODEL EFFORT). The first one also rates how hard a message is."
  :type '(repeat (list string string))
  :group 'cool-ai)

(defcustom cool-ai-system-prompt nil
  "What Claude is told in place of its own system prompt, or nil.
With nil it knows all that it knows in a terminal."
  :type '(choice (const :tag "Its own" nil) (string :tag "This"))
  :group 'cool-ai)

(defcustom cool-ai-instructions nil
  "What else to tell Claude at the start of each session, or nil."
  :type '(choice (const :tag "Nothing" nil) (string :tag "This"))
  :group 'cool-ai)

(defcustom cool-ai-default-directories nil
  "More directories that new sessions may work in."
  :type '(repeat directory)
  :group 'cool-ai)

(defcustom cool-ai-project-root t
  "If non-nil, a session works in the root of the project it is started in.
With nil it is the directory of the buffer."
  :type 'boolean
  :group 'cool-ai)

(defcustom cool-ai-suggestions nil
  "If non-nil, Claude suggests what you may want to say next.
For that it reads the whole conversation once more after each answer."
  :type 'boolean
  :group 'cool-ai)

(defcustom cool-ai-notify t
  "If non-nil, tell when Claude is done or needs you, and you don’t see it.
That is a message, and a notification of the desktop when Emacs isn’t
in front."
  :type 'boolean
  :group 'cool-ai)

(defcustom cool-ai-replay-limit 400
  "How many entries of an old conversation show when it goes on.
Claude knows all of it either way."
  :type 'natnum
  :group 'cool-ai)

(defcustom cool-ai-session-hook nil
  "Hook run in the buffer of each new session."
  :type 'hook
  :group 'cool-ai)

(defcustom cool-ai-turn-hook nil
  "Hook run in the buffer of a session each time Claude is done."
  :type 'hook
  :group 'cool-ai)

(defvar cool-ai-change-functions nil
  "Functions called with a session shortly after something of it changed.
That is what it does, asks, has beside and changed, and its settings.")

(defconst cool-ai-modes
  '(("default" "Ask first" "Claude asks before it changes or runs something"
     cool-ai-good)
    ("acceptEdits" "Edit freely" "Files are changed, moved and removed without \
asking"
     cool-ai-accent)
    ("plan" "Plan first" "Claude only looks, and makes a plan for you to \
approve"
     font-lock-keyword-face)
    ("auto" "On its own" "Another model judges what is safe, and you are asked \
about the rest"
     cool-ai-warn)
    ("dontAsk" "Only what is allowed" "Whatever no rule allows is refused"
     cool-ai-dim)
    ("bypassPermissions" "No limits" "Everything is done without asking. Only \
for a machine that can break"
     cool-ai-bad))
  "The permission modes, as (MODE LABEL HELP FACE).")

(defun cool-ai-mode-label (mode)
  "Return what MODE, a permission mode, is called."
  (or (nth 1 (assoc (or mode "default") cool-ai-modes)) mode))

;;;; The sessions

(defvar cool-ai-sessions nil
  "All sessions, the one used last first.")

(defun cool-ai-live-sessions ()
  "Return the sessions whose buffers are there, the one used last first."
  (setq cool-ai-sessions
        (seq-filter #'cool-ai-session-live-p cool-ai-sessions)))

(defun cool-ai-session-use (session)
  "Remember that SESSION is the one used last."
  (unless (eq session (car cool-ai-sessions))
    (setq cool-ai-sessions (cons session (delq session cool-ai-sessions)))))

(defun cool-ai-current (&optional need)
  "Return the session that is meant in the current buffer.
That is its own one, or the one used last of those that work where its
file is, or else the one used last. Without any return nil, or signal
an error if NEED is non-nil."
  (or (and (cool-ai-session-live-p cool-ai-this-session) cool-ai-this-session)
      (let ((sessions (cool-ai-live-sessions)))
        (or (and (cdr sessions) (not (file-remote-p default-directory))
                 (seq-find (lambda (session)
                             (cool-ai-session-inside-p session
                                                       default-directory))
                           sessions))
            (car sessions)))
      (and need (user-error "There is no session, M-x cool-ai starts one"))))

(defun cool-ai-session-busy-p (session)
  "Return non-nil if Claude works in SESSION."
  (eq (cool-ai-session-state session) 'busy))

(defun cool-ai-session-label (session)
  "Return a short name for SESSION."
  (or (cool-ai-session-title session)
      (file-name-nondirectory
       (directory-file-name (or (cool-ai-session-directory session) "")))))

(defun cool-ai-session-request (session request &optional callback)
  "Send REQUEST to the claude of SESSION.
CALLBACK gets the answer and an error, as for ‘cool-ai-link-request’."
  (cool-ai-link-request (cool-ai-session-link session) request callback))

;;;; Notes

(cl-defun cool-ai-session-note (session text &key face sign)
  "Add a note with TEXT to the thread of SESSION, in FACE, with SIGN."
  (cool-ai-thread-add
   session (cool-ai-block-make :kind 'note
                               :data (list :text text :face face :sign sign))))

(defun cool-ai-session-error (session text)
  "Add TEXT, something that went wrong, to the thread of SESSION."
  (cool-ai-session-note session text :face 'cool-ai-bad :sign "✗"))

(defun cool-ai-session-call-user (session reason)
  "Tell the user REASON to look at SESSION, unless they do."
  (let* ((buffer (cool-ai-session-buffer session))
         (window (get-buffer-window buffer 'visible))
         (focus (and window (frame-focus-state (window-frame window)))))
    (unless (and window focus)
      (setf (cool-ai-session-unseen session) reason)
      (when (and cool-ai-notify
                 (not (cool-ai-session-get session :replaying)))
        (unless window
          (message "%s: %s" (cool-ai-session-label session) reason))
        (unless (seq-some (lambda (frame) (eq (frame-focus-state frame) t))
                          (frame-list))
          (when-let* ((program (executable-find "notify-send")))
            (call-process program nil 0 nil "--app-name=Emacs"
                          (concat "Claude: " reason)
                          (cool-ai-session-label session))))))))

;;;; Starting

(defun cool-ai-session--here (directory)
  "Return the real name of DIRECTORY, which has to be on this machine."
  (when (file-remote-p (expand-file-name directory))
    (user-error "Claude can’t work on another machine from here"))
  (cool-ai-true-directory directory))

(defun cool-ai-session--directory (directory)
  "Return the directory a session started in DIRECTORY works in."
  (let ((directory (cool-ai-session--here (or directory default-directory))))
    (unless (file-directory-p directory)
      (user-error "There is no directory %s" directory))
    (cool-ai-true-directory
     (or (and cool-ai-project-root
              (when-let* ((project (ignore-errors
                                     (project-current nil directory))))
                (project-root project)))
         directory))))

(defun cool-ai-session--buffer-name ()
  "Return a name for the buffer of a new session."
  (let ((number 1))
    (while (get-buffer (format "*cool-ai<%d>*" number)) (cl-incf number))
    (format "*cool-ai<%d>*" number)))

(cl-defun cool-ai-session-start (&key directory exact resume at fork continue
                                      model effort mode auto system told tools
                                      title head code info parts directories)
  "Start a session in a new buffer, and return it.
It works in DIRECTORY, or the root of its project unless EXACT is
non-nil. RESUME is the id of a conversation to go on with, up to the
message with the id AT, and FORK is non-nil to leave the old one as it
is. CONTINUE is non-nil for the last conversation there. MODEL,
EFFORT, MODE, AUTO, SYSTEM, CODE, INFO, DIRECTORIES, the others it may
work in, and PARTS, as in ‘cool-ai-context’, are in place of the
defaults. TOLD is when SYSTEM was changed in a conversation to go on
with. TOOLS are the only ones it gets, and TITLE and HEAD are shown at
the top."
  (let* ((directory (if exact (cool-ai-session--here directory)
                      (cool-ai-session--directory directory)))
         (buffer (generate-new-buffer (cool-ai-session--buffer-name)))
         (session
          (cool-ai-session-make
           :buffer buffer :directory directory :title title
           :model (or model cool-ai-default-model)
           :effort (or effort cool-ai-default-effort)
           :permission-mode (or mode cool-ai-default-mode)
           :auto (or auto (and (null model) cool-ai-default-auto))
           :system (or system cool-ai-system-prompt)
           :directories (or directories
                            (mapcar #'cool-ai-true-directory
                                    cool-ai-default-directories))
           :tools tools :zoom cool-ai-zoom
           :info (or info cool-ai-emacs-info)
           :code (or code cool-ai-emacs-code)
           :named (and title t)
           :parts (or parts (copy-sequence cool-ai-context))
           :more (and told (list :told told))
           :id resume)))
    (when continue
      (setq resume (cool-ai-session-last-id directory))
      (setf (cool-ai-session-id session) resume))
    (with-current-buffer buffer
      (setq default-directory directory)
      (cool-ai-session-mode)
      (cool-ai-dock-setup session head))
    (push session cool-ai-sessions)
    (when resume (cool-ai-session--replay session resume at))
    (cool-ai-session-connect session :resume resume :at at :fork fork)
    (cool-ai-in-session session (run-hooks 'cool-ai-session-hook))
    session))

(defun cool-ai-session--arguments (session resume at fork)
  "Return the arguments for the claude of SESSION.
RESUME, AT and FORK are as for ‘cool-ai-session-start’."
  (let ((emacs (append '("mcp__emacs__history")
                       (cool-ai-emacs-tool-names 'info)
                       (cool-ai-emacs-tool-names 'code)))
        (tools (cool-ai-session-tools session))
        (told (string-join
               (delq nil (list (and (not (cool-ai-session-get session :plain))
                                    (cool-ai-emacs-prompt))
                               cool-ai-instructions))
               "\n\n")))
    (append
     '("--permission-prompt-tool=stdio" "--thinking-display=summarized")
     (list "--allowedTools" (string-join (append tools emacs) ","))
     (when tools (list "--tools" (string-join tools ",")))
     (when-let* ((model (cool-ai-session-model session)))
       (list "--model" model))
     (when-let* ((effort (cool-ai-session-effort session)))
       (list "--effort" effort))
     (when-let* ((mode (cool-ai-session-permission-mode session)))
       (list "--permission-mode" mode))
     (when (equal (cool-ai-session-permission-mode session) "bypassPermissions")
       '("--allow-dangerously-skip-permissions"))
     (when-let* ((system (cool-ai-session-system session)))
       (list "--system-prompt" system))
     (unless (string-empty-p told) (list "--append-system-prompt" told))
     (mapcan (lambda (directory) (list "--add-dir" directory))
             (copy-sequence (cool-ai-session-directories session)))
     (when resume (list "--resume" resume))
     (when (and resume at) (list "--resume-session-at" at))
     (when (and resume fork) '("--fork-session"))
     cool-ai-arguments)))

(cl-defun cool-ai-session-connect (session &key resume at fork)
  "Start the claude of SESSION, or another one in its place.
RESUME, AT and FORK are as for ‘cool-ai-session-start’."
  (when-let* ((link (cool-ai-session-link session)))
    (setf (cool-ai-session-link session) nil)
    (cool-ai-link-close link t))
  (cool-ai-card-clear session)
  (cool-ai-session-put session :restart nil)
  (setf (cool-ai-session-state session) 'starting
        (cool-ai-session-streams session) nil
        (cool-ai-session-tasks session) nil)
  (cool-ai-thread-touch session)
  (condition-case error
      (setf (cool-ai-session-link session)
            (cool-ai-link-start
             :directory (cool-ai-session-directory session)
             :arguments (cool-ai-session--arguments session resume at fork)
             :environment
             (append '("CLAUDE_CODE_ENABLE_SDK_FILE_CHECKPOINTING=true")
                     ;; A conversation keeps what it was told first, unless
                     ;; this is another number than the last time.
                     (when-let* ((number (cool-ai-session-get session :told)))
                       (list (format "CLAUDE_CODE_FORCE_PROMPT_REFRESH_\
VERSION=%d" number)))
                     (cool-ai-memory-environment))
             :tools (cons
                     (cool-ai-memory-tool session)
                     (cool-ai-emacs-tools
                      (lambda (kind name args id private done)
                        (cool-ai-session--permit session kind name args id
                                                 private done))))
             :instructions "The live Emacs that the user works in."
             ;; What helpers do shows as it is, no model has to sum it up.
             :initialize `( :perTaskStopAffordance t :forwardSubagentText t
                            :askWhenAutoModeCannotCheck t
                            :promptSuggestions
                            ,(cool-ai-bool cool-ai-suggestions))
             :handler (lambda (link kind data)
                        (cool-ai-session--handle session link kind data))
             :ready (lambda (link error)
                      (when (eq link (or (cool-ai-session-link session) link))
                        (cool-ai-session--ready session link error)))))
    (error
     (setf (cool-ai-session-state session) 'ended)
     (cool-ai-session-error session (error-message-string error))
     (when (null (cool-ai-program))
       (cool-ai-session-note
        session
        (concat "Claude itself is a program of its own. "
                (cool-ai-link-text "How to install it"
                                   (lambda ()
                                     (browse-url
                                      "https://code.claude.com/docs/en/setup"))
                                   nil 'cool-ai-link)
                ", or set "
                (cool-ai-link-text "cool-ai-program"
                                   (lambda ()
                                     (customize-option 'cool-ai-program))
                                   nil 'cool-ai-link)
                " to where it is."))))))

(defun cool-ai-session--ready (session link error)
  "Go on with SESSION now that its claude at LINK answered, or with ERROR."
  (cool-ai-in-session session
    (if error
        ;; One that ended says so itself.
        (when (cool-ai-link-live-p link)
          (cool-ai-session-error session (string-trim error)))
      (let ((info (cool-ai-link-info link)))
        (when-let* ((mode (cool-ai-get info :current_permission_mode)))
          (setf (cool-ai-session-permission-mode session) mode))
        (when (eq (cool-ai-session-state session) 'starting)
          (setf (cool-ai-session-state session) 'idle))
        (cool-ai-session--know-settings session)
        ;; What was written while it started.
        (let ((waiting (cool-ai-session-get session :waiting)))
          (cool-ai-session-put session :waiting nil)
          (dolist (function (nreverse waiting)) (funcall function)))
        (when (cool-ai-session-get session :lighter)
          (cool-ai-link-send link "/clear"))
        (cool-ai-session-update-limits session)))
    (cool-ai-thread-touch session)))

(defun cool-ai-session--know-settings (session &optional done)
  "Ask the claude of SESSION for the model and effort it really uses.
Then call DONE, if that is given."
  (cool-ai-session-request
   session '(:subtype "get_settings")
   (lambda (answer _error)
     (when answer
       (cool-ai-session-put session :applied (cool-ai-get answer :applied))
       (cool-ai-thread-touch session))
     (when done (funcall done)))))

(defun cool-ai-session-when-ready (session function)
  "Call FUNCTION once the claude of SESSION is there, maybe right now."
  (pcase (cool-ai-session-state session)
    ('starting (cool-ai-session-put
                session :waiting
                (cons function (cool-ai-session-get session :waiting))))
    ('ended (cool-ai-session-restart session)
            (cool-ai-session-put
             session :waiting
             (cons function (cool-ai-session-get session :waiting))))
    (_ (funcall function))))

(defun cool-ai-session-restart (session)
  "Start the claude of SESSION again, and go on with the conversation.
While it works, that waits until it is done. If something runs beside,
which would end, a card asks when to do it."
  (let ((again (lambda ()
                 (cool-ai-session-connect
                  session :resume (and (cool-ai-session-get session :talked)
                                       (cool-ai-session-id session)))))
        (tasks (length (cool-ai-session-tasks session))))
    (cond
     ((cool-ai-session-busy-p session)
      (cool-ai-session-put session :restart t)
      (message "That counts once Claude is done"))
     ((> tasks 0)
      (cool-ai-session-put session :restart t)
      (cool-ai-card-choose
       session "Start Claude again now?"
       (format "That is needed to go on with what you changed, and it ends \
%s running beside."
               (if (= tasks 1) "what is" (cool-ai-plural tasks "task")))
       (list (list "Yes, now" again) (list "No, once all is done" #'ignore))))
     (t (funcall again)))))

(defun cool-ai-session--restart-later (session)
  "Start the claude of SESSION again if that waited, and all is done now."
  (when (cool-ai-session-get session :restart)
    (run-at-time
     0.3 nil
     (lambda ()
       (when (and (cool-ai-session-get session :restart)
                  (cool-ai-session-live-p session)
                  (eq (cool-ai-session-state session) 'idle)
                  (null (cool-ai-session-queue session))
                  (null (cool-ai-session-tasks session)))
         (cool-ai-session-restart session))))))

(defun cool-ai-session-close (session)
  "End the claude of SESSION."
  (when-let* ((timer (cool-ai-session-timer session))) (cancel-timer timer))
  (when-let* ((timer (cool-ai-session-get session :pulse)))
    (cancel-timer timer))
  (cool-ai-card-clear session)
  (when-let* ((link (cool-ai-session-link session)))
    (cool-ai-link-close link))
  (setq cool-ai-sessions (delq session cool-ai-sessions)))

(defun cool-ai-session--permit (session kind name args id private done)
  "Decide if SESSION may use the tool NAME of Emacs with ARGS.
KIND is the permission it needs, ID the call, PRIVATE is non-nil if it
is about something private, and DONE is told, as ‘cool-ai-emacs-tools’
says."
  (let ((setting (if (eq kind 'code) (cool-ai-session-code session)
                   (cool-ai-session-info session))))
    (cond
     ((eq setting 'never)
      (funcall done nil (if (eq kind 'code)
                            "The user doesn’t allow running code in Emacs"
                          "The user doesn’t allow looking at Emacs")))
     ((and (eq setting 'always) (not private)
           ;; A plan is made by looking.
           (not (and (eq kind 'code)
                     (equal (cool-ai-session-permission-mode session) "plan"))))
      (funcall done t args))
     (t (cool-ai-card-permit session kind name args id private done)))))

;;;; What claude says

(defun cool-ai-session--handle (session link kind data)
  "Do what the claude of SESSION at LINK says: DATA of KIND."
  (when (and (cool-ai-session-live-p session)
             (eq link (or (cool-ai-session-link session) link)))
    (pcase kind
      ('message (cool-ai-session--message session data))
      ('ask (cool-ai-card-ask session (plist-get data :id)
                              (plist-get data :request)))
      ('cancel (cool-ai-card-cancel session data))
      ('exit (cool-ai-session--exit session data)))))

(defun cool-ai-session--exit (session data)
  "The claude of SESSION ended, DATA says how."
  (cool-ai-session--stop-steps session)
  (cool-ai-card-clear session)
  (setf (cool-ai-session-state session) 'ended
        (cool-ai-session-queue session) nil
        (cool-ai-session-tasks session) nil)
  (unless (plist-get data :expected)
    (cool-ai-session-error
     session (concat (if-let* ((text (plist-get data :text)))
                         (cool-ai-clean-output (string-trim text))
                       "Claude ended")
                     (format " (exit code %s)" (plist-get data :code))))
    (cool-ai-session-call-user session "it ended"))
  (cool-ai-thread-touch session))

(defun cool-ai-session--message (session message)
  "Do what MESSAGE, from the claude of SESSION, says."
  (pcase (plist-get message :type)
    ("stream_event" (cool-ai-session--stream session message))
    ("assistant" (cool-ai-session--assistant session message))
    ("user" (cool-ai-session--user session message))
    ("result"
     (let ((cleared (cool-ai-session-get session :cleared)))
       (cool-ai-session-put session :cleared nil)
       ;; The /clear before a gist isn’t the turn that began after it.
       (unless (and cleared (cool-ai-get message :local_command))
         (cool-ai-session--result session message))))
    ("system" (cool-ai-session--system session message))
    ("tool_progress"
     (when-let* ((entry (gethash (cool-ai-get message :tool_use_id)
                                 (cool-ai-session-steps session))))
       (when (eq (cool-ai-step-state (car entry)) 'writing)
         (setf (cool-ai-step-state (car entry)) 'running))
       (cool-ai-thread-touch session (cdr entry))))
    ("rate_limit_event"
     (let ((info (plist-get message :rate_limit_info)))
       (when-let* ((name (cool-ai-get info :rateLimitType)))
         (setf (alist-get name (cool-ai-session-limits session)
                          nil nil #'equal)
               (list :used (cool-ai-get info :utilization)
                     :resets (cool-ai-get info :resetsAt)
                     :status (cool-ai-get info :status))))
       (when (equal (cool-ai-get info :status) "rejected")
         (cool-ai-session-error
          session
          (concat "The limit of your plan is reached"
                  (when-let* ((time (cool-ai-get info :resetsAt)))
                    (format-time-string ", until %H:%M" time)))))
       (cool-ai-thread-touch session)))
    ("prompt_suggestion"
     (setf (cool-ai-session-suggestion session)
           (cool-ai-get message :suggestion))
     (cool-ai-thread-touch session))
    ("command_lifecycle" (cool-ai-session--lifecycle session message))
    ("conversation_reset"
     (setf (cool-ai-session-id session)
           (cool-ai-get message :new_conversation_id))
     (if-let* ((next (cool-ai-session-get session :lighter)))
         (progn (cool-ai-session-put session :lighter nil)
                (cool-ai-session-put session :cleared t)
                (mapc #'funcall next))
       (cool-ai-session--forget session)
       (cool-ai-dock-show-old session)))
    ("active_goal"
     (cool-ai-session-put session :goal (cool-ai-get message :value))
     (cool-ai-thread-touch session))
    ("auth_status"
     (when-let* ((error (cool-ai-get message :error)))
       (cool-ai-session-error session error)))))

;; Turns

(defvar cool-ai-session--now nil
  "What time it is while an old conversation is shown, or nil.")

(defun cool-ai-session--clock ()
  "Return what time it is in the conversation, in seconds."
  (or cool-ai-session--now (float-time)))

(defun cool-ai-session--begin (session)
  "Claude starts to work in SESSION."
  (unless (cool-ai-session-busy-p session)
    (setf (cool-ai-session-state session) 'busy
          (cool-ai-session-suggestion session) nil
          (cool-ai-session-activity session) "Thinking"
          (cool-ai-session-turn session)
          (list :started (cool-ai-session--clock) :tokens 0 :steps 0
                :added 0 :removed 0 :files nil))
    (cool-ai-session-put session :stopping nil)
    (unless (cool-ai-session-get session :replaying)
      (cool-ai-session--pulse session))
    (cool-ai-thread-touch session)))

(defun cool-ai-session-notice ()
  "Tell ‘cool-ai-change-functions’ if something of the session here changed."
  (when-let* ((session cool-ai-this-session)
              (now (list (cool-ai-session-state session)
                         (cool-ai-session-title session)
                         (cool-ai-session-directory session)
                         (cool-ai-session-directories session)
                         (cool-ai-session-model session)
                         (cool-ai-session-effort session)
                         (cool-ai-session-get session :applied)
                         (cool-ai-session-permission-mode session)
                         (cool-ai-session-info session)
                         (cool-ai-session-code session)
                         (cool-ai-session-get session :restart)
                         (length (cool-ai-session-cards session))
                         (mapcar #'car (cool-ai-session-tasks session))
                         (mapcar (lambda (entry)
                                   (length (plist-get (cdr entry) :steps)))
                                 (cool-ai-session-files session))))
              ((not (equal now (cool-ai-session-get session :noticed)))))
    (cool-ai-session-put session :noticed now)
    (run-at-time 0.1 nil #'run-hook-with-args 'cool-ai-change-functions
                 session)))

(defun cool-ai-session--count (session key number)
  "Add NUMBER to what the turn of SESSION has at KEY."
  (let ((turn (cool-ai-session-turn session)))
    (setf (cool-ai-session-turn session)
          (plist-put turn key (+ (or (plist-get turn key) 0) number)))))

(defun cool-ai-session--pulse (session)
  "Keep what shows time in SESSION alive as long as something goes on."
  (unless (cool-ai-session-get session :pulse)
    (let ((second 0) (timer nil))
      (setq timer
            (run-at-time
             0.12 0.12
             (lambda ()
               (if (not (and (cool-ai-session-live-p session)
                             (or (cool-ai-session-busy-p session)
                                 (cool-ai-session-tasks session)
                                 (eq (cool-ai-session-state session)
                                     'starting))))
                   (progn (cancel-timer timer)
                          (cool-ai-session-put session :pulse nil)
                          (when (cool-ai-session-live-p session)
                            (cool-ai-thread-touch session)))
                 (when (get-buffer-window (cool-ai-session-buffer session)
                                          'visible)
                   (cool-ai-session--breathe session)
                   (let ((now (floor (cool-ai-session--clock))))
                     (unless (= now second)
                       (setq second now)
                       (cool-ai-session--tick session))))))))
      (cool-ai-session-put session :pulse timer))))

(defun cool-ai-session--breathe (session)
  "Let the dots of SESSION that stand for something alive breathe."
  (cool-ai-in-session session
    (let ((pos (marker-position (cool-ai-session-dock session)))
          (end (marker-position (cool-ai-session-input session)))
          (inhibit-read-only t) (inhibit-modification-hooks t)
          (buffer-undo-list t))
      (with-silent-modifications
        (while (setq pos (text-property-not-all pos end 'cool-ai-pulse nil))
          (put-text-property pos (1+ pos) 'face
                             (cool-ai-look-pulse
                              (get-text-property pos 'cool-ai-pulse)))
          (setq pos (1+ pos)))))
    (force-mode-line-update)))

(defun cool-ai-session--tick (session)
  "Draw what shows the time in SESSION, each second."
  (cool-ai-thread-touch session)
  (let ((block (cool-ai-session-blocks session)) (count 0))
    ;; What goes on is near the end.
    (while (and block (< count 12))
      (when (or (seq-some #'cool-ai-step-active-p (cool-ai-block-steps block))
                (and (eq (cool-ai-block-kind block) 'thinking)
                     (not (cool-ai-block-get block :ended))))
        (cool-ai-thread-touch session block))
      (setq block (cool-ai-block-prev block))
      (cl-incf count))))

(defun cool-ai-session--stop-steps (session)
  "Mark what still runs in SESSION as stopped."
  (maphash (lambda (_id entry)
             (when (cool-ai-step-active-p (car entry))
               (setf (cool-ai-step-state (car entry)) 'stopped
                     (cool-ai-step-ended (car entry)) (cool-ai-session--clock))
               (cool-ai-thread-touch session (cdr entry))))
           (cool-ai-session-steps session))
  (dolist (block (cool-ai-thread-blocks session))
    (when (and (memq (cool-ai-block-kind block) '(answer thinking))
               (not (cool-ai-block-get block :done)))
      (cool-ai-block-put block :done t)
      (when (eq (cool-ai-block-kind block) 'thinking)
        (unless (cool-ai-block-get block :ended)
          (cool-ai-block-put block :ended (cool-ai-session--clock))))
      (cool-ai-thread-touch session block)))
  (setf (cool-ai-session-streams session) nil))

(defun cool-ai-session--result (session message)
  "Take over MESSAGE, which says that something is over in SESSION."
  (if (cool-ai-session-busy-p session)
      (cool-ai-session--end session message)
    ;; It was no turn. Claude says that too once it works elsewhere.
    (when-let* ((cost (cool-ai-get message :total_cost_usd)))
      (setf (cool-ai-session-cost session) cost))))

(defun cool-ai-session--end (session message)
  "A turn of SESSION is over, MESSAGE says how it went."
  (let* ((turn (cool-ai-session-turn session))
         (cost (cool-ai-get message :total_cost_usd))
         (before (cool-ai-session-cost session))
         (stopped (cool-ai-session-get session :stopping))
         (local (cool-ai-get message :local_command))
         (tokens (plist-get turn :tokens))
         (errors (append (cool-ai-get message :errors) nil)))
    (cool-ai-session--stop-steps session)
    (setf (cool-ai-session-state session) 'idle
          (cool-ai-session-activity session) nil)
    (cool-ai-session-put session :stopping nil)
    (when cost (setf (cool-ai-session-cost session) cost))
    (let ((usage (cool-ai-get message :modelUsage)))
      ;; Which of them is the one of the conversation has the biggest window.
      (cl-loop for (_model use) on usage by #'cddr
               for window = (cool-ai-get use :contextWindow)
               when window do
               (setf (cool-ai-session-window session)
                     (max window (if (cool-ai-session-get session :window-known)
                                     (or (cool-ai-session-window session) 0)
                                   0)))))
    ;; When there was nothing left to stop, it is a turn like any other.
    (cond ((or (eq stopped 'now)
               (and stopped (equal (plist-get message :subtype) "success"))))
          (stopped (cool-ai-session-note session "Stopped" :sign "■"))
          ((and errors (cool-ai-get message :is_error))
           (cool-ai-session-error session (string-join errors "\n"))))
    (when (and turn (not local))
      (cool-ai-session-put session :read (and (plist-get turn :times) turn))
      (cool-ai-thread-add
       session
       (cool-ai-block-make
        :kind 'turn
        :data (list :steps (plist-get turn :steps)
                    :files (plist-get turn :files)
                    :added (plist-get turn :added)
                    :removed (plist-get turn :removed)
                    :seconds (- (cool-ai-session--clock)
                                (or (plist-get turn :started)
                                    (cool-ai-session--clock)))
                    :tokens (and tokens (> tokens 0) tokens)
                    :times (plist-get turn :times)
                    :kept (plist-get turn :kept)
                    :new (plist-get turn :new)
                    :cost (and cost before (max 0 (- cost before)))
                    :user (cool-ai-session-get session :last-user)))))
    (when local (cool-ai-session--adopt session local))
    (unless (cool-ai-session-get session :replaying)
      (cool-ai-session-call-user session "done")
      (cool-ai-session--sync session)
      (cool-ai-session--name session)
      (cool-ai-session-update-context session)
      (cool-ai-session--restart-later session)
      (cool-ai-in-session session (run-hooks 'cool-ai-turn-hook)))
    (cool-ai-thread-touch session)))

(defun cool-ai-session--sync (session)
  "Show in the buffers what the turn of SESSION changed on the disk.
One buffer at a time, since each has to look at its file."
  (when (plist-get (cool-ai-session-turn session) :ran)
    (let ((root (cool-ai-session-directory session))
          (buffers (seq-filter #'cool-ai-buffer-file (buffer-list))))
      (named-let next ()
        (when buffers
          (let ((buffer (pop buffers)))
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (when (and buffer-file-name
                           (string-prefix-p root (cool-ai-buffer-file))
                           (not (buffer-modified-p))
                           (not (verify-visited-file-modtime buffer))
                           (file-exists-p buffer-file-name))
                  (cool-ai-emacs-sync-file buffer-file-name)))))
          (run-at-time 0.02 nil #'next))))))

(defun cool-ai-session--name (session)
  "Ask for a title for SESSION, once there is something to call it by.
A short message is a good title itself."
  (when (and (cool-ai-session-get session :untitled)
             (cool-ai-session-title session))
    ;; It went on with its gist, and keeps the title.
    (cool-ai-session-put session :untitled nil)
    (cool-ai-session-rename session (cool-ai-session-title session)))
  (when (and (not (cool-ai-session-named session))
             (or (length> (or (cool-ai-session-get session :first-text) "") 60)
                 ;; The text comes after the pictures, too far to be found.
                 (when-let* ((said (cool-ai-session-get session :last-user)))
                   (cool-ai-block-get said :images))))
    (setf (cool-ai-session-named session) t)
    (cool-ai-session-request
     session
     (list :subtype "generate_session_title"
           :description (cool-ai-session-get session :first-text) :persist t)
     (lambda (answer _error)
       (when-let* ((title (or (cool-ai-get answer :title)
                              (and (stringp answer) answer))))
         (setf (cool-ai-session-title session) title)
         (cool-ai-thread-touch session)
         (cool-ai-in-session session (force-mode-line-update)))))))

(defun cool-ai-session-update-context (session)
  "Ask how full the memory of the conversation in SESSION is."
  (cool-ai-session-request
   session '(:subtype "get_context_usage" :detail "summary")
   (lambda (answer _error)
     (when-let* ((used (cool-ai-get answer :totalTokens)))
       (setf (cool-ai-session-context session) used
             (cool-ai-session-window session)
             (or (cool-ai-get answer :maxTokens)
                 (cool-ai-session-window session)))
       (cool-ai-session-put session :window-known t)
       (cool-ai-thread-touch session)
       (cool-ai-in-session session (force-mode-line-update))))))

(defun cool-ai-session-update-limits (session &optional done)
  "Ask how much of the plan is used, for SESSION, then call DONE."
  (cool-ai-session-request
   session '(:subtype "get_usage" :skip_behaviors t)
   (lambda (answer _error)
     (let ((limits (cool-ai-get answer :rate_limits)))
       (cool-ai-session-put session :usage answer)
       (dolist (name '("five_hour" "seven_day"))
         (when-let* ((limit (cool-ai-get limits (intern (concat ":" name))))
                     (used (cool-ai-get limit :utilization)))
           (setf (alist-get name (cool-ai-session-limits session)
                            nil nil #'equal)
                 (list :used (/ used 100.0)
                       :resets (when-let* ((time (cool-ai-get limit
                                                              :resets_at)))
                                 (ignore-errors
                                   (float-time (date-to-time time))))))))
       (cool-ai-thread-touch session)
       (cool-ai-in-session session (force-mode-line-update))
       (when done (funcall done))))))

;; What Claude writes

(defun cool-ai-session--stream (session message)
  "Go on with what is being written in SESSION, MESSAGE has a bit of it."
  (let* ((parent (cool-ai-get message :parent_tool_use_id))
         (event (plist-get message :event))
         (index (cool-ai-get event :index))
         (stream (cdr (assoc parent (cool-ai-session-streams session))))
         (item (cdr (assq index (plist-get stream :items)))))
    (pcase (plist-get event :type)
      ("message_start"
       (unless parent (cool-ai-session--begin session))
       (setf (alist-get parent (cool-ai-session-streams session)
                        nil nil #'equal)
             (list :id (cool-ai-get event :message :id) :items nil))
       (unless parent
         (when-let* ((usage (cool-ai-get event :message :usage)))
           (cool-ai-memory-note-usage session usage (cool-ai-session--clock)
                                      (cool-ai-get event :message :id)))))
      ("content_block_start"
       (let* ((content (plist-get event :content_block))
              (new (cool-ai-session--content session content parent nil)))
         (when new
           (setf (alist-get parent (cool-ai-session-streams session)
                            nil nil #'equal)
                 (plist-put stream :items
                            (cons (cons index new)
                                  (plist-get stream :items)))))))
      ("content_block_delta"
       (cool-ai-session--delta session item (plist-get event :delta)))
      ("content_block_stop"
       (when (cool-ai-block-p item)
         (cool-ai-block-put item :done t)
         (when (eq (cool-ai-block-kind item) 'thinking)
           (cool-ai-block-put item :ended (cool-ai-session--clock)))
         (cool-ai-thread-touch session item)))
      ("message_delta"
       (when-let* ((tokens (cool-ai-get event :usage :output_tokens)))
         (cool-ai-session--count session :tokens tokens))))))

(defun cool-ai-session--content (session content parent whole)
  "Add CONTENT, a block of a message, to SESSION, and return what was added.
PARENT is the step of the agent that wrote it. WHOLE is non-nil if
there won’t come more of it."
  (pcase (plist-get content :type)
    ("text"
     (unless parent (setf (cool-ai-session-activity session) "Writing"))
     (cool-ai-thread-add
      session (cool-ai-block-make
               :kind 'answer
               :data (list :text (or (cool-ai-get content :text) "")
                           :done whole :final whole))
      parent))
    ((or "thinking" "redacted_thinking")
     (unless parent (setf (cool-ai-session-activity session) "Thinking"))
     (cool-ai-thread-add
      session (cool-ai-block-make
               :kind 'thinking
               :data (list :text (or (cool-ai-get content :thinking) "")
                           :started (and (not whole) (cool-ai-session--clock))
                           :ended (and whole (cool-ai-session--clock))
                           :done whole :final whole))
      parent))
    ((or "tool_use" "server_tool_use" "mcp_tool_use")
     (cool-ai-session--add-step session content parent))))

(defun cool-ai-session--delta (session item delta)
  "Add DELTA to ITEM, a block or step of SESSION that is being written."
  (pcase (plist-get delta :type)
    ("text_delta"
     (cool-ai-block-put item :text (concat (cool-ai-block-get item :text)
                                           (plist-get delta :text)))
     (cool-ai-thread-touch session item))
    ("thinking_delta"
     (cool-ai-block-put item :text (concat (cool-ai-block-get item :text)
                                           (plist-get delta :thinking)))
     (cool-ai-thread-touch session item))
    ("input_json_delta"
     (when (cool-ai-step-p item)
       (setf (cool-ai-step-json item)
             (concat (cool-ai-step-json item) (plist-get delta :partial_json)))
       (when-let* ((entry (gethash (cool-ai-step-id item)
                                   (cool-ai-session-steps session))))
         (cool-ai-thread-touch session (cdr entry)))))))

(defun cool-ai-session--add-step (session content parent)
  "Add the use of a tool that CONTENT is to SESSION, and return the step.
PARENT is the step of the agent that uses it."
  (let* ((id (cool-ai-get content :id))
         (input (cool-ai-get content :input))
         (step (cool-ai-step-make
                :id id :name (cool-ai-get content :name) :input input
                :directory (cool-ai-session-directory session)
                :state (if input 'running 'writing)
                :started (cool-ai-session--clock)))
         (look (and cool-ai-gather-steps
                    (plist-get (cool-ai-step-describe step) :look)))
         (last (cool-ai-thread-last session parent)))
    ;; Thoughts that don’t show don’t part the steps.
    (while (and last (eq (cool-ai-block-kind last) 'thinking)
                (cool-ai-block-get last :ended)
                (not (cool-ai-thread-shown-p session last)))
      (setq last (cool-ai-block-prev last)))
    (let ((block (if (and look last (eq (cool-ai-block-kind last) 'steps)
                          (cool-ai-block-get last :look))
                     last
                   (cool-ai-thread-add
                    session (cool-ai-block-make :kind 'steps
                                                :data (list :look look))
                    parent))))
      (setf (cool-ai-block-steps block)
            (append (cool-ai-block-steps block) (list step)))
      (puthash id (cons step block) (cool-ai-session-steps session))
      (unless parent (cool-ai-session--count session :steps 1))
      (cool-ai-session--show-activity session step parent)
      (cool-ai-thread-touch session block))
    step))

(defun cool-ai-session--show-activity (session step parent)
  "Say that STEP is what SESSION does now, unless it is of the agent PARENT."
  (unless parent
    (let ((look (cool-ai-step-describe step)))
      (setf (cool-ai-session-activity session)
            (concat (plist-get look :verb) " "
                    (string-trim (substring-no-properties
                                  (cool-ai-step-object look 44))))))))

(defun cool-ai-session--assistant (session message)
  "Take over MESSAGE, a part of an answer that is whole now, in SESSION."
  (let* ((parent (cool-ai-get message :parent_tool_use_id))
         (id (cool-ai-get message :message :id))
         (stream (cdr (assoc parent (cool-ai-session-streams session))))
         (items (and (equal id (plist-get stream :id))
                     (reverse (plist-get stream :items))))
         (synthetic (equal (cool-ai-get message :message :model)
                           "<synthetic>")))
    (unless parent
      (cool-ai-session-put session :last-uuid (cool-ai-get message :uuid))
      (unless synthetic
        (cool-ai-session-put session :talked t)
        (cool-ai-session-put session :answering
                             (cool-ai-get message :message :model))))
    (seq-doseq (content (cool-ai-get message :message :content))
      (let* ((type (plist-get content :type))
             (type (if (cool-ai-transcript-filler-p
                        (cool-ai-get content :text))
                       "nothing" type))
             (kind (pcase type
                     ("text" 'answer)
                     ((or "thinking" "redacted_thinking") 'thinking)))
             (item (and kind
                        (cdr (seq-find
                              (lambda (item)
                                (and (cool-ai-block-p (cdr item))
                                     (eq (cool-ai-block-kind (cdr item)) kind)
                                     (not (cool-ai-block-get (cdr item)
                                                             :final))))
                              items)))))
        (cond
         (item
          (let ((text (or (cool-ai-get content :text)
                          (cool-ai-get content :thinking) "")))
            (unless (equal text (cool-ai-block-get item :text))
              (cool-ai-block-put item :text text :again t))
            (cool-ai-block-put item :done t :final t
                               :uuid (cool-ai-get message :uuid))
            (cool-ai-thread-touch session item)))
         ((member type '("tool_use" "server_tool_use" "mcp_tool_use"))
          (cool-ai-session--start-step session content parent))
         ((or (equal type "nothing")
              (and (equal type "text")
                   (string-blank-p (or (cool-ai-get content :text) "")))))
         (t (when-let* ((block (cool-ai-session--content session content parent
                                                         t))
                        ((cool-ai-block-p block)))
              (cool-ai-block-put block :uuid (cool-ai-get message :uuid))
              (when (cool-ai-get message :local_command_source)
                (cool-ai-block-put block :text
                                   (cool-ai-session--keep-lines
                                    (cool-ai-block-get block :text))))
              (when (cool-ai-get message :error)
                (cool-ai-block-put block :failed t)))))))
    (when-let* ((error (cool-ai-get message :error)))
      (cool-ai-session--explain session error))))

(defun cool-ai-session--explain (session error)
  "Say what can be done about ERROR, a word for what is wrong, in SESSION."
  (pcase error
    ("authentication_failed"
     (cool-ai-session-note
      session (concat "Claude isn’t logged in. "
                      (cool-ai-button "Log in" #'cool-ai-login :main t))
      :face 'cool-ai-warn :sign "!"))
    ("billing_error"
     (cool-ai-session-note session "There is something with your plan or credit"
                           :face 'cool-ai-warn :sign "!"))))

(defun cool-ai-login ()
  "Log in to Claude, in a terminal."
  (interactive)
  (let ((program (cool-ai-program t)))
    (pop-to-buffer (make-term "cool-ai-login" program nil "auth" "login"))))

(declare-function make-term "term")

(defun cool-ai-session--start-step (session content parent)
  "The use of a tool that CONTENT is starts now in SESSION, for PARENT."
  (let* ((entry (gethash (cool-ai-get content :id)
                         (cool-ai-session-steps session)))
         (step (or (car entry)
                   (cool-ai-session--add-step session content parent)))
         (block (cdr (gethash (cool-ai-step-id step)
                              (cool-ai-session-steps session)))))
    (setf (cool-ai-step-input step) (plist-get content :input)
          (cool-ai-step-json step) nil)
    (when (eq (cool-ai-step-state step) 'writing)
      (setf (cool-ai-step-state step) 'running
            (cool-ai-step-started step) (cool-ai-session--clock)))
    (cool-ai-session--show-activity session step parent)
    (cool-ai-thread-touch session block)))

;; What the tools give

(defun cool-ai-session--user (session message)
  "Take over MESSAGE, in the name of the user but of the tools, in SESSION."
  (let ((content (cool-ai-get message :message :content)))
    (if (stringp content)
        (cool-ai-session--user-text session message content)
      (seq-doseq (part content)
        (pcase (plist-get part :type)
          ("tool_result"
           (cool-ai-session--step-result
            session (cool-ai-get part :tool_use_id) part
            (or (plist-get message :tool_use_result)
                (plist-get message :toolUseResult))))
          ("text" (cool-ai-session--user-text session message
                                              (or (cool-ai-get part :text)
                                                  ""))))))))

(defun cool-ai-session--keep-lines (text)
  "Return TEXT, what a command of claude says, with its lines kept.
Some of them write Markdown, and others text for a terminal."
  (let ((code nil))
    (mapconcat (lambda (line)
                 (when (string-match-p "\\`[ \t]*\\(?:```\\|~~~\\)" line)
                   (setq code (not code)))
                 (if (or code (string-blank-p line)) line (concat line "  ")))
               (split-string text "\n") "\n")))

(defun cool-ai-session--claude-note (session text &optional face)
  "Add a note to the thread of SESSION with TEXT of claude itself, in FACE.
That is Markdown, or text for a terminal."
  (let ((shown (cool-ai-clean-output (string-trim text))))
    (cool-ai-session-note
     session (if (text-property-not-all 0 (length shown) 'face nil shown) shown
               (string-trim (cool-ai-markdown
                             (cool-ai-session--keep-lines shown)
                             (cool-ai-thread--columns session))))
     :face face)))

(defun cool-ai-session--user-text (session message text)
  "Show TEXT of MESSAGE in SESSION if it is something to see."
  (let ((parent (cool-ai-get message :parent_tool_use_id)))
    (cond
     ((string-match
       "<local-command-std\\(?:out\\|err\\)>\\(\\(?:.\\|\n\\)*?\\)\
</local-command"
       text)
      (let ((output (string-trim (match-string 1 text))))
        ;; The line at the top shows the model, and the note about it is ours.
        (unless (or (string-empty-p output)
                    (string-prefix-p "Set model to" output))
          (cool-ai-session--claude-note session output))))
     ((and (cool-ai-get message :isReplay) (null parent)
           (not (gethash (cool-ai-get message :uuid)
                         (cool-ai-session-users session))))
      (cool-ai-session--add-user session text
                                 :id (cool-ai-get message :uuid))))))

(defun cool-ai-session--step-result (session id part result)
  "The step with ID of SESSION is over, with PART and RESULT.
PART is what Claude gets, and RESULT is for whom shows it."
  (when-let* ((entry (gethash id (cool-ai-session-steps session))))
    (let* ((step (car entry))
           (content (cool-ai-get part :content))
           (failed (cool-ai-get part :is_error))
           (denied (eq (cool-ai-step-state step) 'denied))
           (text (if (stringp content) content
                   (string-join
                    (delq nil (mapcar (lambda (part) (cool-ai-get part :text))
                                      content))
                    "\n")))
           ;; What Claude is told when you stop it is of no use to you.
           (stopped (and failed
                         (string-prefix-p
                          "The user doesn't want to proceed with this tool use"
                          text))))
      (setf (cool-ai-step-output step) (if stopped "" text)
            (cool-ai-step-images step)
            (unless (stringp content)
              (delq nil (mapcar (lambda (part)
                                  (when (equal (cool-ai-get part :type) "image")
                                    (cons (cool-ai-get part :source :media_type)
                                          (cool-ai-get part :source :data))))
                                content)))
            (cool-ai-step-result step) (and (consp result) result)
            (cool-ai-step-ended step) (cool-ai-session--clock)
            (cool-ai-step-state step) (cond (denied 'denied) (stopped 'stopped)
                                            (failed 'failed) (t 'done)))
      (when (cool-ai-get result :backgroundTaskId)
        (setf (cool-ai-step-background step) t
              (cool-ai-step-task step) (cool-ai-get result :backgroundTaskId)))
      (when (equal (cool-ai-get result :status) "async_launched")
        (setf (cool-ai-step-background step) t))
      (unless failed (cool-ai-session--after-step session step))
      (unless (cool-ai-block-owner (cdr entry))
        (setf (cool-ai-session-activity session) "Thinking"))
      (cool-ai-thread-touch session (cdr entry)))))

(defun cool-ai-session--after-step (session step)
  "Do what is to be done in SESSION after STEP went well."
  (let ((name (cool-ai-step-name step)))
    (cond
     ((member name '("Edit" "Write" "MultiEdit" "NotebookEdit"))
      (cool-ai-session--file-changed session step))
     ((equal name "TodoWrite")
      (setf (cool-ai-session-todos session)
            (append (or (cool-ai-step-result-get step :newTodos)
                        (cool-ai-step-get step :todos))
                    nil))
      (cool-ai-thread-touch session))
     ((equal name "TaskCreate")
      (when-let* ((task (cool-ai-step-result-get step :task)))
        (setf (cool-ai-session-todos session)
              (append (cool-ai-session-todos session)
                      (list (list :id (cool-ai-get task :id)
                                  :content (cool-ai-get task :subject)
                                  :activeForm (cool-ai-step-get step
                                                                :activeForm)
                                  :status "pending"))))
        (cool-ai-thread-touch session)))
     ((equal name "TaskUpdate")
      (cool-ai-session--todo-changed session step))
     ((equal name "TaskList")
      (when-let* ((tasks (cool-ai-step-result-get step :tasks)))
        (setf (cool-ai-session-todos session)
              (mapcar (lambda (task)
                        (list :id (cool-ai-get task :id)
                              :content (cool-ai-get task :subject)
                              :status (cool-ai-get task :status)))
                      tasks))
        (cool-ai-thread-touch session)))
     ((member name '("Bash" "PowerShell" "Task" "Agent"))
      ;; It may have changed anything.
      (setf (cool-ai-session-turn session)
            (plist-put (cool-ai-session-turn session) :ran t))))))

(defun cool-ai-session--todo-changed (session step)
  "Change the checklist of SESSION as STEP says."
  (let* ((id (cool-ai-step-get step :taskId))
         (status (cool-ai-step-get step :status)))
    (setf (cool-ai-session-todos session)
          (delq nil
                (mapcar
                 (lambda (item)
                   (cond ((not (equal (cool-ai-get item :id) id)) item)
                         ((equal status "deleted") nil)
                         (t (list :id id
                                  :content (or (cool-ai-step-get step :subject)
                                               (cool-ai-get item :content))
                                  :activeForm
                                  (or (cool-ai-step-get step :activeForm)
                                      (cool-ai-get item :activeForm))
                                  :status (or status
                                              (cool-ai-get item :status))))))
                 (cool-ai-session-todos session))))
    (cool-ai-thread-touch session)))

(defun cool-ai-session--file-changed (session step)
  "Remember that STEP of SESSION changed a file, and show it in its buffer."
  (when-let* ((file (cool-ai-step-file step))
              ((not (cool-ai-step--plan-p step))))
    (let* ((count (cool-ai-diff-count (cool-ai-step-hunks step)))
           (entry (or (assoc file (cool-ai-session-files session))
                      (car (push (list file :original
                                       (cool-ai-step-result-get step
                                                                :originalFile)
                                       :created
                                       (equal (cool-ai-step-result-get
                                               step :type)
                                              "create"))
                                 (cool-ai-session-files session)))))
           (turn (cool-ai-session-turn session)))
      (setcdr entry
              (plist-put
               (plist-put
                (plist-put (cdr entry) :added
                           (+ (car count) (or (plist-get (cdr entry) :added)
                                              0)))
                :removed (+ (cdr count) (or (plist-get (cdr entry) :removed)
                                            0)))
               :steps (cons step (plist-get (cdr entry) :steps))))
      (cool-ai-session--count session :added (car count))
      (cool-ai-session--count session :removed (cdr count))
      (unless (member file (plist-get turn :files))
        (setf (cool-ai-session-turn session)
              (plist-put (cool-ai-session-turn session) :files
                         (append (plist-get turn :files) (list file)))))
      (unless (cool-ai-session-get session :replaying)
        (cool-ai-emacs-sync-file file (cool-ai-step-ranges step))))))

;; What claude itself says

(defun cool-ai-session--system (session message)
  "Take over MESSAGE, about the state of things, in SESSION."
  (pcase (plist-get message :subtype)
    ("init"
     (setf (cool-ai-session-id session) (cool-ai-get message :session_id))
     (when-let* ((mode (cool-ai-get message :permissionMode)))
       (setf (cool-ai-session-permission-mode session) mode))
     (cool-ai-session-put session :answering (cool-ai-get message :model))
     (cool-ai-session--join session (cool-ai-get message :user_message_uuids))
     ;; Claude ignores that until it has begun with the message.
     (when (eq (cool-ai-session-get session :stopping) t)
       (cool-ai-link-interrupt (cool-ai-session-link session)))
     (cool-ai-thread-touch session))
    ("status"
     (when-let* ((mode (cool-ai-get message :permissionMode)))
       (setf (cool-ai-session-permission-mode session) mode))
     (pcase (cool-ai-get message :status)
       ("compacting"
        (cool-ai-session--begin session)
        (setf (cool-ai-session-activity session)
              "Making the conversation shorter"))
       ("requesting"
        (cool-ai-session--begin session)
        (setf (cool-ai-session-activity session) "Thinking")))
     (when-let* ((error (cool-ai-get message :compact_error)))
       (cool-ai-session-error session error))
     (cool-ai-thread-touch session))
    ("thinking_tokens"
     (cool-ai-session-put session :thinking-tokens
                          (cool-ai-get message :estimated_tokens)))
    ("compact_boundary"
     (let ((data (cool-ai-get message :compact_metadata)))
       (cool-ai-session-note
        session
        (format "The conversation was made shorter: %s tokens%s"
                (cool-ai-format-count (cool-ai-get data :pre_tokens))
                (if-let* ((after (cool-ai-get data :post_tokens)))
                    (concat " are " (cool-ai-format-count after) " now")
                  ""))
        :sign "≡")
       (unless (cool-ai-session-get session :replaying)
         (cool-ai-session-update-context session))))
    ("api_retry"
     (setf (cool-ai-session-activity session)
           (format "No answer (%s), trying again in %s, %s of %s"
                   (or (cool-ai-get message :error)
                       (cool-ai-get message :error_status) "error")
                   (cool-ai-format-time
                    (/ (or (cool-ai-get message :retry_delay_ms) 0) 1000.0))
                   (cool-ai-get message :attempt)
                   (cool-ai-get message :max_retries)))
     (cool-ai-thread-touch session))
    ((or "task_started" "task_progress" "task_updated" "task_notification")
     (cool-ai-session--task session message))
    ("background_tasks_changed"
     (setf (cool-ai-session-tasks session)
           (delq nil
                 (mapcar
                  (lambda (task)
                    (let* ((id (cool-ai-get task :task_id))
                           (old (cdr (assoc id (cool-ai-session-tasks
                                                session)))))
                      (unless (cool-ai-get task :ambient)
                        (cons id
                              (list :kind (cool-ai-get task :task_type)
                                    :text (cool-ai-get task :description)
                                    :started (or (plist-get old :started)
                                                 (cool-ai-session--clock))
                                    :step (plist-get old :step)
                                    :progress (plist-get old :progress))))))
                  (cool-ai-get message :tasks))))
     (when (cool-ai-session-tasks session) (cool-ai-session--pulse session))
     (cool-ai-session--restart-later session)
     (cool-ai-thread-touch session))
    ("commands_changed"
     (when-let* ((link (cool-ai-session-link session))
                 (info (cool-ai-link-info link)))
       (setf (cool-ai-link-info link)
             (plist-put info :commands (cool-ai-get message :commands)))))
    ("permission_denied"
     (when-let* ((entry (gethash (cool-ai-get message :tool_use_id)
                                 (cool-ai-session-steps session))))
       (setf (cool-ai-step-state (car entry)) 'denied
             (cool-ai-step-note (car entry))
             (or (cool-ai-one-line (cool-ai-get message :decision_reason) 40)
                 "not allowed"))
       (cool-ai-thread-touch session (cdr entry))))
    ((or "notification" "informational" "local_command_output")
     (let ((text (or (cool-ai-get message :text)
                     (cool-ai-get message :content)))
           (level (or (cool-ai-get message :level)
                      (cool-ai-get message :priority))))
       (when (and text (not (string-blank-p text)))
         (cool-ai-session--claude-note
          session text (and (member level '("warning" "high" "immediate"))
                            'cool-ai-warn)))))
    ("memory_recall"
     (cool-ai-session-note
      session
      (concat "Remembered "
              (mapconcat (lambda (memory)
                           (cool-ai-file-text (or (cool-ai-get memory :path)
                                                  "")))
                         (cool-ai-get message :memories) ", "))
      :sign "◇"))
    ((or "model_refusal_fallback" "model_refusal_no_fallback")
     (cool-ai-session-note session (or (cool-ai-get message :content)
                                       "Another model goes on")
                           :face 'cool-ai-warn))
    ("hook_response"
     (when (equal (cool-ai-get message :outcome) "error")
       (cool-ai-session-note
        session (format "The hook %s failed: %s"
                        (cool-ai-get message :hook_name)
                        (string-trim (or (cool-ai-get message :stderr) "")))
        :face 'cool-ai-warn)))))

(defun cool-ai-session--task (session message)
  "Take over MESSAGE, about something that runs beside, in SESSION."
  (let* ((id (cool-ai-get message :task_id))
         (call (cool-ai-get message :tool_use_id))
         (entry (or (and call (gethash call (cool-ai-session-steps session)))
                    (when-let* ((step (plist-get
                                       (cdr (assoc id (cool-ai-session-tasks
                                                       session)))
                                       :step)))
                      (gethash step (cool-ai-session-steps session)))))
         (step (car entry))
         (usage (cool-ai-get message :usage)))
    (when (and step (null (cool-ai-step-task step)))
      (setf (cool-ai-step-task step) id))
    (when-let* ((task (assoc id (cool-ai-session-tasks session))))
      (when call (setcdr task (plist-put (cdr task) :step call))))
    (when (and step usage)
      (setf (cool-ai-step-progress step)
            (list :steps (cool-ai-get usage :tool_uses)
                  :tokens (cool-ai-get usage :total_tokens)
                  :text (or (cool-ai-get message :summary)
                            (cool-ai-get message :description)))))
    (when (equal (plist-get message :subtype) "task_notification")
      (setf (alist-get id (cool-ai-session-tasks session) nil t #'equal) nil)
      (cool-ai-session--restart-later session)
      (when (and (not (cool-ai-get message :skip_transcript))
                 (or (null step) (cool-ai-step-background step)))
        (cool-ai-session-note
         session
         (concat (if (equal (cool-ai-get message :status) "completed") "Done: "
                   (concat (capitalize (or (cool-ai-get message :status) ""))
                           ": "))
                 (string-trim
                  (cool-ai-markdown (or (cool-ai-get message :summary) "")
                                    (cool-ai-thread--columns session))))
         :sign "◆" :face (and (equal (cool-ai-get message :status) "failed")
                              'cool-ai-bad))))
    (when entry (cool-ai-thread-touch session (cdr entry)))
    (cool-ai-thread-touch session)))

;;;; What the user says

(cl-defun cool-ai-session--add-user (session text &key id chips images time name
                                             conversation)
  "Add TEXT as a message of the user to the thread of SESSION.
ID is that of the message, CHIPS is what went along, IMAGES are
pictures, TIME is when it was, and NAME is in place of the user’s.
CONVERSATION is the id of the one it is in, if Claude has another now."
  (let ((block (cool-ai-block-make
                :kind 'user
                :data (list :text text :id id :chips chips :images images
                            :time (or time (current-time)) :name name
                            :after (cool-ai-session-get session :last-uuid)
                            :conversation conversation))))
    (when id (puthash id block (cool-ai-session-users session)))
    (unless name (cool-ai-session-put session :last-user block))
    (unless (cool-ai-session-get session :first-text)
      (cool-ai-session-put session :first-text text))
    (unless (cool-ai-session-title session)
      (setf (cool-ai-session-title session) (cool-ai-one-line text 60)))
    (cool-ai-thread-add session block)))

(defun cool-ai-session--context (session)
  "Return what of Emacs goes along with the next message of SESSION.
That is what differs from the last time, as ‘cool-ai-emacs-context’."
  (let* ((parts (cool-ai-session-parts session))
         (now (and parts (not (equal parts '(none)))
                   (cool-ai-emacs-context (copy-sequence parts))))
         (last (cool-ai-session-last-context session)))
    (setf (cool-ai-session-last-context session) now)
    (seq-remove (lambda (part) (equal part (assq (car part) last))) now)))

(defun cool-ai-session--build (text context images)
  "Return the content of a message of TEXT, with CONTEXT and IMAGES."
  (let* ((gist (assq 'gist context))
         (context (remq gist context))
         (text (concat (nth 2 gist) text
                       (when context
                         (concat "\n\n<emacs-context>\n"
                                 (mapconcat (lambda (part) (nth 2 part))
                                            context "\n")
                                 "</emacs-context>")))))
    (if (null images) text
      (vconcat (mapcar (lambda (image)
                         (list :type "image"
                               :source (list :type "base64"
                                             :media_type (car image)
                                             :data (cdr image))))
                       images)
               (unless (string-blank-p text)
                 (list (list :type "text" :text text)))))))

(defun cool-ai-session--lighter (session function)
  "Have the claude of SESSION forget the conversation, then call FUNCTION.
It gets the chip with the gist of it. The thread stays as it is. Until
then more functions can wait under :lighter."
  (let* ((id (cool-ai-session-id session))
         (tokens (or (cool-ai-session-context session) 0))
         (gist (cool-ai-memory-gist-message
                id (cool-ai-session-directory session) tokens
                (seq-remove (lambda (item)
                              (equal (cool-ai-get item :status) "completed"))
                            (cool-ai-session-todos session))))
         (chip (and gist (list 'gist (cool-ai-memory-gist-label tokens) gist))))
    (if (null chip) (funcall function nil)
      (cool-ai-session-put
       session :lighter
       (list
        (lambda ()
          (dolist (block (cool-ai-thread-blocks session))
            (when (and (eq (cool-ai-block-kind block) 'user)
                       (null (cool-ai-block-get block :conversation)))
              (cool-ai-block-put block :conversation id)))
          (cl-incf (cool-ai-session-cost-before session)
                   (cool-ai-session-cost session))
          (setf (cool-ai-session-cost session) 0
                (cool-ai-session-context session) nil
                (cool-ai-session-todos session) nil)
          (cool-ai-session-put session :answered nil :untitled t)
          (funcall function chip))))
      (pcase (cool-ai-session-state session)
        ;; Once it is there it is told so, see ‘cool-ai-session--ready’.
        ('starting nil)
        ('ended (cool-ai-session-restart session))
        (_ (cool-ai-link-send (cool-ai-session-link session) "/clear"))))))

(cl-defun cool-ai-session-send (session text &key images (context t) plain)
  "Send TEXT to the Claude of SESSION as a message of the user.
IMAGES are pictures, as (TYPE . DATA) in base64. CONTEXT is non-nil to
tell where the user is in Emacs. PLAIN is non-nil for a command of
claude, which goes there as it is."
  (cool-ai-session-use session)
  (let* ((light (and (not plain) (eq (cool-ai-memory-light session) 'yes)))
         (_ (unless plain (cool-ai-session-put session :gist nil)))
         ;; Claude knows nothing of Emacs then.
         (_ (when light (setf (cool-ai-session-last-context session) nil)))
         (parts (and context (not plain) (cool-ai-session--context session)))
         (id (cool-ai-uuid))
         (send
          (lambda (gist)
            (let* ((parts (if gist (cons gist parts) parts))
                   (content (cool-ai-session--build text parts images))
                   (entry (list :id id :text text :chips parts
                                :images images)))
              (cool-ai-session-when-ready
               session
               (lambda ()
                 (if (and (cool-ai-session-auto session) (not plain)
                          (not (cool-ai-session-busy-p session))
                          (<= (or (cool-ai-session-context session) 0)
                              cool-ai-auto-until))
                     (cool-ai-session--send-rated session entry content)
                   (cool-ai-session--send-now session entry content))))))))
    (setf (cool-ai-session-suggestion session) nil)
    (cond (light (cool-ai-session--lighter session send))
          ;; This comes after the one that waits for a new conversation.
          ((cool-ai-session-get session :lighter)
           (cool-ai-session-put
            session :lighter (append (cool-ai-session-get session :lighter)
                                     (list (lambda () (funcall send nil)))))
           (cool-ai-session-when-ready session #'ignore))
          (t (funcall send nil)))
    id))

(defun cool-ai-session--send-now (session entry content)
  "Send CONTENT, the message ENTRY, to the claude of SESSION."
  (let ((id (plist-get entry :id)))
    (if (cool-ai-session-busy-p session)
        (setf (cool-ai-session-queue session)
              (append (cool-ai-session-queue session) (list entry)))
      (cool-ai-session--show-sent session entry)
      (cool-ai-session--begin session))
    (cool-ai-link-send (cool-ai-session-link session) content :uuid id)
    (cool-ai-thread-touch session)))

(defun cool-ai-session--show-sent (session entry)
  "Show ENTRY, a message of the user, in the thread of SESSION."
  (cool-ai-session--add-user session (plist-get entry :text)
                             :id (plist-get entry :id)
                             :chips (plist-get entry :chips)
                             :images (plist-get entry :images)))

(defun cool-ai-session--send-rated (session entry content)
  "Pick the model for ENTRY by how hard it is, then send CONTENT in SESSION."
  (cool-ai-session--show-sent session entry)
  (cool-ai-session--begin session)
  (setf (cool-ai-session-activity session) "Choosing a model")
  (cool-ai-rate
   (plist-get entry :text)
   (lambda (rating _error)
     (when (cool-ai-session-live-p session)
       (let ((level (nth (min (1- (length cool-ai-levels))
                              (floor (* (or rating 0.6)
                                        (length cool-ai-levels))))
                         cool-ai-levels)))
         (cool-ai-session-set-model session (car level) t)
         (cool-ai-session-set-effort session (nth 1 level) t)
         (setf (cool-ai-session-activity session) "Thinking")
         (cool-ai-link-send (cool-ai-session-link session) content
                            :uuid (plist-get entry :id))
         (cool-ai-thread-touch session))))))

(defun cool-ai-session--lifecycle (session message)
  "MESSAGE says what became of a message in the queue of SESSION."
  (let* ((id (cool-ai-get message :command_uuid))
         (entry (seq-find (lambda (entry) (equal (plist-get entry :id) id))
                          (cool-ai-session-queue session))))
    (when (and entry (member (plist-get message :state)
                             '("started" "cancelled")))
      (setf (cool-ai-session-queue session)
            (delq entry (cool-ai-session-queue session)))
      (when (equal (plist-get message :state) "started")
        (cool-ai-session--show-sent session entry)
        ;; Hooks may run before there is more to hear of it.
        (cool-ai-session--begin session))
      (cool-ai-thread-touch session))))

(defun cool-ai-session--join (session ids)
  "Make one message of those with IDS in SESSION, which claude took together.
Claude has them as one, with the id of the last, and forgets them only
together."
  (let ((blocks nil))
    (seq-doseq (id ids)
      (when-let* ((block (gethash id (cool-ai-session-users session))))
        (cl-pushnew block blocks)))
    (when (cdr blocks)
      (let* ((last (car blocks))
             (all (lambda (key)
                    (mapcar (lambda (block) (cool-ai-block-get block key))
                            (reverse blocks)))))
        (cool-ai-block-put last
                           :text (string-join
                                  (seq-remove #'string-blank-p
                                              (funcall all :text))
                                  "\n\n")
                           :chips (apply #'append (funcall all :chips))
                           :images (apply #'append (funcall all :images)))
        (dolist (block (cdr blocks))
          (puthash (cool-ai-block-get block :id) last
                   (cool-ai-session-users session))
          (cool-ai-thread-remove session block))
        (cool-ai-thread-touch session last)))))

(defun cool-ai-session-unqueue (session entry &optional edit)
  "Take ENTRY, a message in line, back from SESSION.
With EDIT non-nil put it in the composer."
  (cool-ai-session-request
   session (list :subtype "cancel_async_message"
                 :message_uuid (plist-get entry :id))
   (lambda (answer _error)
     ;; It is no error if claude has taken it already, but it stays then.
     (if (not (cool-ai-get answer :cancelled))
         (message "It is too late for that")
       (setf (cool-ai-session-queue session)
             (delq entry (cool-ai-session-queue session)))
       (when edit
         (cool-ai-dock-put-back session (plist-get entry :text)
                                (plist-get entry :images)))
       (cool-ai-thread-touch session)))))

(defun cool-ai-session-send-queued (session entry)
  "Stop what the Claude of SESSION does and give it ENTRY, now in line."
  (cool-ai-session-request
   session (list :subtype "interrupt" :send_now t
                 :message_uuid (plist-get entry :id))
   (lambda (answer error)
     ;; This comes before the end of the turn, which claude calls an error.
     (unless (or error
                 (equal (cool-ai-get answer :send_now) "nothing_waiting"))
       (cool-ai-session-put session :stopping 'now)))))

(defun cool-ai-session-stop (session)
  "Stop what the Claude of SESSION does."
  (if (not (cool-ai-session-busy-p session))
      (message "Claude isn’t doing anything")
    (cool-ai-session-put session :stopping t)
    (cool-ai-card-clear session)
    (cool-ai-link-interrupt (cool-ai-session-link session))))

(defun cool-ai-session-shell (session command)
  "Run COMMAND in a shell where SESSION works, and tell Claude about it."
  (let* ((step (cool-ai-step-make
                :id (cool-ai-uuid) :name "Bash" :input (list :command command)
                :directory (cool-ai-session-directory session)
                :state 'running :started (cool-ai-session--clock)))
         ;; You ran it to see what it says.
         (block (cool-ai-block-make
                 :kind 'steps :steps (list step)
                 :folds (list (cons (cool-ai-step-id step) 'open))))
         (default-directory (cool-ai-session-directory session))
         (output ""))
    (puthash (cool-ai-step-id step) (cons step block)
             (cool-ai-session-steps session))
    (cool-ai-thread-add session block)
    (make-process
     :name "cool-ai-shell" :buffer nil :noquery t :connection-type 'pipe
     :command (list shell-file-name shell-command-switch command)
     :filter (lambda (_process text)
               (setq output (concat output text))
               (setf (cool-ai-step-progress step) output)
               (cool-ai-thread-touch session block))
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (setf (cool-ai-step-state step)
               (if (zerop (process-exit-status process)) 'done 'failed)
               (cool-ai-step-output step) output
               (cool-ai-step-ended step) (cool-ai-session--clock))
         (when (cool-ai-session-live-p session)
           (cool-ai-thread-touch session block)
           (cool-ai-session-when-ready
            session
            (lambda ()
              (cool-ai-link-send
               (cool-ai-session-link session)
               (format "<bash-input>%s</bash-input>\n\
<bash-stdout>%s</bash-stdout><bash-stderr></bash-stderr>"
                       command
                       (cool-ai-emacs-cut (substring-no-properties
                                           (cool-ai-clean-output output))
                                          30000))
               :shouldQuery :false)))))))))

;;;; Settings

(defun cool-ai-session-models (session)
  "Return the models that SESSION can use, as objects of claude.
Without a session these are the ones that are always there."
  (or (when-let* ((link (and session (cool-ai-session-link session))))
        (append (cool-ai-get (cool-ai-link-info link) :models) nil))
      '((:value "default" :displayName "Usual")
        (:value "opus" :displayName "Opus")
        (:value "sonnet" :displayName "Sonnet")
        (:value "haiku" :displayName "Haiku"))))

(defun cool-ai-session-model-name (session)
  "Return what the model of SESSION is called."
  (let* ((model (or (cool-ai-session-model session) "default"))
         (applied (cool-ai-get (cool-ai-session-get session :applied) :model))
         (id (or (and (equal model "default")
                      (or (cool-ai-session-get session :answering) applied))
                 (cool-ai-get (seq-find (lambda (entry)
                                          (equal (cool-ai-get entry :value)
                                                 model))
                                        (cool-ai-session-models session))
                              :resolvedModel)
                 model)))
    (cool-ai-model-name id)))

(defun cool-ai-model-name (id)
  "Return the name of the model with ID in words, as in Opus 5.6."
  (if (string-match (rx "claude-" (group (+ (any "a-z"))) "-" (group (+ digit))
                        (? "-" (group (** 1 2 digit))) (or "-" "[" eos))
                    id)
      (concat (capitalize (match-string 1 id)) " " (match-string 2 id)
              (if (match-string 3 id) (concat "." (match-string 3 id)) ""))
    (capitalize id)))

(defun cool-ai-session-effort-name (session)
  "Return the effort of SESSION."
  (or (cool-ai-session-effort session)
      (cool-ai-get (cool-ai-session-get session :applied) :effort)
      "usual"))

(defun cool-ai-session--reads-again (session)
  "Say what a change costs that lets claude read all of SESSION again.
Return that as text, or an empty string if it is next to nothing."
  (let ((tokens (or (cool-ai-session-context session) 0)))
    (if (or (< tokens 30000) (cool-ai-memory-cold-p session)) ""
      (format ", it reads all %s tokens anew once"
              (cool-ai-format-count tokens)))))

(defun cool-ai-session--set (session request done)
  "Have the claude of SESSION change a setting with REQUEST, then DONE.
DONE is called with the answer if it worked."
  (cool-ai-session-when-ready
   session
   (lambda ()
     (let ((link (cool-ai-session-link session)))
       (cool-ai-session-request
        session request
        (lambda (answer error)
          (cond ((null error) (funcall done answer))
                ;; The one that takes the place of one that ended knows the
                ;; setting from the start.
                ((cool-ai-link-live-p link)
                 (cool-ai-session-error session error)))
          (cool-ai-thread-touch session)))))))

(defun cool-ai-session-set-model (session model &optional quiet)
  "Let SESSION use MODEL, or the usual one for nil.
QUIET is non-nil to say nothing about it."
  (setf (cool-ai-session-model session) model)
  (cool-ai-session-put session :answering nil)
  (unless quiet (setf (cool-ai-session-auto session) nil))
  (cool-ai-session--set
   session (list :subtype "set_model" :model (or model :null))
   (lambda (_answer)
     (cool-ai-session--know-settings
      session
      ;; Only now it is known which one the usual one is.
      (lambda ()
        (when (and (not quiet) (cool-ai-session-get session :talked))
          (cool-ai-session-note
           session (concat (cool-ai-session-model-name session)
                           " answers from here on"
                           (cool-ai-session--reads-again session))))))))
  (cool-ai-thread-touch session))

(defun cool-ai-session--adopt (session command)
  "Take over what COMMAND, one that claude itself has, changed in SESSION."
  (when (member command '("model" "effort"))
    (cool-ai-session--know-settings
     session
     (lambda ()
       (let* ((applied (cool-ai-session-get session :applied))
              (id (cool-ai-get applied :model))
              (value (cool-ai-get
                      (seq-find (lambda (model)
                                  (equal (cool-ai-get model :resolvedModel) id))
                                (cool-ai-session-models session))
                      :value)))
         (setf (cool-ai-session-auto session) nil)
         (if (equal command "effort")
             (setf (cool-ai-session-effort session)
                   (cool-ai-get applied :effort))
           (cool-ai-session-put session :answering id)
           (setf (cool-ai-session-model session)
                 (if (equal value "default") nil (or value id))))
         (cool-ai-thread-touch session))))))

(defun cool-ai-session-set-effort (session effort &optional quiet)
  "Let SESSION work with EFFORT, or the usual one for nil.
QUIET is non-nil to say nothing about it."
  (setf (cool-ai-session-effort session) effort)
  (unless quiet (setf (cool-ai-session-auto session) nil))
  (cool-ai-session--set
   session (list :subtype "apply_flag_settings"
                 :settings (list :effortLevel (or effort :null)))
   (lambda (_answer)
     (unless quiet
       (let ((again (cool-ai-session--reads-again session)))
         (unless (string-empty-p again)
           (message "Claude works with another effort now%s" again))))
     (cool-ai-session--know-settings session)))
  (cool-ai-thread-touch session))

(defun cool-ai-session-set-system (session text)
  "Tell the Claude of SESSION the TEXT first, or its own words for nil."
  (setf (cool-ai-session-system session) text)
  (cool-ai-session-put session :told (floor (float-time)))
  (cool-ai-session-restart session)
  (cool-ai-session-note session
                        (concat "Claude is told "
                                (if text "your words" "its own words")
                                " first now"
                                (cool-ai-session--reads-again session))))

(defun cool-ai-session-set-mode (session mode)
  "Let SESSION have MODE, one of ‘cool-ai-modes’."
  (if (equal mode "bypassPermissions")
      (cool-ai-card-choose
       session "Let Claude do everything without asking?"
       "It can change and delete any file, and run any command. Emacs still \
asks before Lisp runs, unless you turned that off too."
       (list (list "Yes, no limits"
                   (lambda ()
                     (setf (cool-ai-session-permission-mode session) mode)
                     (cool-ai-session-restart session)))
             (list "No" #'ignore)))
    (setf (cool-ai-session-permission-mode session) mode)
    (cool-ai-session--set
     session (list :subtype "set_permission_mode" :mode mode)
     (lambda (answer)
       (when-let* ((now (cool-ai-get answer :mode)))
         (setf (cool-ai-session-permission-mode session) now)))))
  (cool-ai-thread-touch session))

(defun cool-ai-session-next-mode (session)
  "Go to the next permission mode in SESSION."
  (let* ((modes `("default" "acceptEdits" "plan"
                  ,@(when (seq-some (lambda (model)
                                      (cool-ai-get model :supportsAutoMode))
                                    (cool-ai-session-models session))
                      '("auto"))))
         (rest (cdr (member (or (cool-ai-session-permission-mode session)
                                "default")
                            modes))))
    (cool-ai-session-set-mode session (or (car rest) (car modes)))))

(defun cool-ai-session-rename (session title)
  "Give SESSION the TITLE."
  (setf (cool-ai-session-title session) title
        (cool-ai-session-named session) t)
  (cool-ai-session-request session (list :subtype "rename_session" :title title
                                         :source "host"))
  (cool-ai-thread-touch session)
  (cool-ai-in-session session (force-mode-line-update)))

(defun cool-ai-session-set-directory (session directory &optional trusted)
  "Let SESSION work in DIRECTORY from now on.
TRUSTED is the directory that the user said can be trusted."
  (let ((directory (directory-file-name (cool-ai-session--here directory))))
    (cool-ai-session-when-ready
     session
     (lambda ()
       (cool-ai-session-request
        session (append (list :subtype "set_cwd" :path directory)
                        (when trusted
                          (list :trust_accepted t :trusted_directory trusted)))
        (lambda (answer error)
          (pcase (if error "rejected" (cool-ai-get answer :status))
            ("rejected"
             (cool-ai-session-error
              session (or error (cool-ai-get answer :message)
                          "Claude can’t work there")))
            ("needs_trust"
             (let ((root (or (cool-ai-get answer :directory) directory)))
               (cool-ai-card-choose
                session (format "Do you trust the files in %s?"
                                (abbreviate-file-name root))
                "Claude reads the settings and instructions there, and they \
can make it run commands."
                (list (list "Yes, work there"
                            (lambda ()
                              (cool-ai-session-set-directory session directory
                                                             root)))
                      (list "No" #'ignore)))))
            (_ (cool-ai-session--moved
                session (or (cool-ai-get answer :cwd) directory))))))))))

(defun cool-ai-session--moved (session directory)
  "Claude works in DIRECTORY from now on in SESSION."
  (setf (cool-ai-session-directory session) (file-name-as-directory directory))
  (cool-ai-in-session session
    (setq default-directory (file-name-as-directory directory)))
  (let ((head (cool-ai-session-first session)))
    (cool-ai-session-put session :old nil)
    (cool-ai-thread-touch session head)
    ;; The top says it already, if nothing else is there.
    (if (null (cool-ai-block-next head))
        (cool-ai-dock-show-old session)
      (cool-ai-session-note
       session (concat "Works in " (abbreviate-file-name directory) " now")))))

(defun cool-ai-session-inside-p (session file)
  "Return non-nil if FILE is in a directory that SESSION works in."
  (seq-some (lambda (directory)
              (or (file-in-directory-p file directory)
                  (string-prefix-p (file-name-as-directory
                                    (expand-file-name directory))
                                   (file-name-as-directory
                                    (expand-file-name file)))))
            (cons (cool-ai-session-directory session)
                  (cool-ai-session-directories session))))

(defun cool-ai-session-add-directory (session directory)
  "Let SESSION work in DIRECTORY too."
  (let ((directory (directory-file-name (cool-ai-session--here directory))))
    (cl-pushnew directory (cool-ai-session-directories session) :test #'equal)
    (cool-ai-session-restart session)
    (cool-ai-session-note session (concat "May work in "
                                          (abbreviate-file-name directory)
                                          " too"))))

;;;; Going back

(defun cool-ai-session--forget (session)
  "Empty the thread of SESSION, a new conversation starts."
  (cl-incf (cool-ai-session-cost-before session) (cool-ai-session-cost session))
  (setf (cool-ai-session-cost session) 0
        (cool-ai-session-context session) nil
        (cool-ai-session-todos session) nil
        (cool-ai-session-last-context session) nil
        (cool-ai-session-files session) nil
        (cool-ai-session-turn session) nil)
  (dolist (key '(:first-text :last-user :last-uuid :talked))
    (cool-ai-session-put session key nil))
  (setf (cool-ai-session-title session) nil
        (cool-ai-session-named session) nil)
  (clrhash (cool-ai-session-steps session))
  (clrhash (cool-ai-session-users session))
  (let ((block (cool-ai-session-first session)))
    (when (and block (eq (cool-ai-block-kind block) 'head))
      (setq block (cool-ai-block-next block)))
    (when block (cool-ai-thread-cut session block)))
  (cool-ai-thread-touch session))

(defun cool-ai-session-clear (session)
  "Start a new conversation in SESSION. The old one can be resumed."
  (when (or (cool-ai-session-busy-p session)
            (cool-ai-session-get session :lighter))
    (user-error "Claude is still busy, stop it first"))
  (cool-ai-session-when-ready
   session (lambda ()
             (cool-ai-link-send (cool-ai-session-link session) "/clear"))))

(defun cool-ai-session-previous-user (session &optional block)
  "Return the block of the last message of the user in SESSION.
With BLOCK look from there on back, it can be that one itself."
  (let ((block (or block (cool-ai-session-blocks session))))
    (while (and block
                (not (and (eq (cool-ai-block-kind block) 'user)
                          (cool-ai-block-get block :id))))
      (setq block (cool-ai-block-prev block)))
    block))

(defun cool-ai-session--take-back (session blocks done)
  "Have claude forget BLOCKS, messages of SESSION with the last one first.
Then call DONE with non-nil if it did."
  ;; It only ever takes back the last message that it has.
  (cool-ai-session-request
   session (list :subtype "rewind_conversation"
                 :target_message_uuid (cool-ai-block-get (car blocks) :id))
   (lambda (answer _error)
     (if (cdr blocks) (cool-ai-session--take-back session (cdr blocks) done)
       (funcall done (cool-ai-get answer :rewound))))))

(defun cool-ai-session--conversation (session block)
  "Return the id of the conversation that goes on from before BLOCK.
BLOCK is a message in SESSION. Return nil if that is the one that
Claude has now."
  (or (cool-ai-block-get block :conversation)
      ;; Before the message with the gist there is the one it is of.
      (and (assq 'gist (cool-ai-block-get block :chips))
           (when-let* ((before (cool-ai-session-previous-user
                                session (cool-ai-block-prev block))))
             (cool-ai-block-get before :conversation)))))

(defun cool-ai-session-rewind (session block &optional done)
  "Take the conversation of SESSION back to before BLOCK, then call DONE.
DONE gets the text of the message. BLOCK is a message of the user."
  (let ((conversation (cool-ai-session--conversation session block))
        (go (lambda (well) (cool-ai-session--rewound session block well done))))
    (if conversation
        (progn (setf (cool-ai-session-id session) conversation)
               (funcall go nil))
      (cool-ai-session--take-back
       session
       (reverse (seq-filter (lambda (block)
                              (and (eq (cool-ai-block-kind block) 'user)
                                   (cool-ai-block-get block :id)))
                            (memq block (cool-ai-thread-blocks session))))
       go))))

(defun cool-ai-session--rewound (session block well done)
  "Go on with SESSION from before BLOCK, then call DONE with its text.
WELL is non-nil if its claude forgot BLOCK and what came after it."
  (let ((after (cool-ai-block-get block :after)))
    (cool-ai-thread-cut session block)
    (dolist (block (cool-ai-thread-blocks session))
      ;; That is the conversation Claude has again.
      (when (equal (cool-ai-block-get block :conversation)
                   (cool-ai-session-id session))
        (cool-ai-block-put block :conversation nil)))
    (cool-ai-session-put session :last-uuid after :last-user nil)
    (setf (cool-ai-session-last-context session) nil
          (cool-ai-session-todos session) nil)
    (let ((before (cool-ai-session-previous-user session)))
      (cool-ai-session-put session :last-user before)
      ;; Nothing is left, so it starts anew.
      (unless (or before after)
        (cool-ai-session-put session :talked nil :first-text nil)
        (setf (cool-ai-session-title session) nil
              (cool-ai-session-named session) nil)))
    (unless well
      ;; Another claude goes on from there.
      (cool-ai-session-connect
       session :resume (and after (cool-ai-session-id session)) :at after))
    (cool-ai-thread-touch session)
    (cool-ai-session-update-context session)
    (when done (funcall done (cool-ai-block-get block :text)))))

(defun cool-ai-session--forget-changes (session block files)
  "Take what SESSION did to FILES since BLOCK out of its changes."
  (let* ((since (memq block (cool-ai-thread-blocks session)))
         (time (float-time (cool-ai-block-get block :time)))
         (gone (lambda (step)
                 (if-let* ((place (gethash (cool-ai-step-id step)
                                           (cool-ai-session-steps session))))
                     (memq (cool-ai-block-top (cdr place)) since)
                   ;; Only the talk went back before, so it isn’t there now.
                   (> (cool-ai-step-started step) time)))))
    (dolist (file files)
      (when-let* ((entry (assoc file (cool-ai-session-files session))))
        (let* ((steps (seq-remove gone (plist-get (cdr entry) :steps)))
               (counts (mapcar (lambda (step)
                                 (cool-ai-diff-count (cool-ai-step-hunks step)))
                               steps)))
          (if (null steps)
              (setf (cool-ai-session-files session)
                    (delq entry (cool-ai-session-files session)))
            (setf (plist-get (cdr entry) :steps) steps
                  (plist-get (cdr entry) :added)
                  (apply #'+ (mapcar #'car counts))
                  (plist-get (cdr entry) :removed)
                  (apply #'+ (mapcar #'cdr counts)))))))))

(defun cool-ai-session-rewind-files (session block files done)
  "Take FILES, changed in SESSION, back to before BLOCK, then call DONE.
DONE gets a function that says so in the thread."
  (cool-ai-session-request
   session (list :subtype "rewind_files"
                 :user_message_id (cool-ai-block-get block :id))
   (lambda (answer error)
     (if (or error (cool-ai-get answer :error))
         (cool-ai-session-error session (or error (cool-ai-get answer :error)))
       (cool-ai-session--forget-changes session block files)
       (mapc #'cool-ai-emacs-sync-file files)
       (funcall done (lambda ()
                       (cool-ai-session-note
                        session (concat "Took back the changes in "
                                        (mapconcat #'cool-ai-file-text files
                                                   ", "))
                        :sign "↶")))))))

(defun cool-ai-session-ask-rewind (session block)
  "Ask how far to take SESSION back to before BLOCK, then do that."
  (when (cool-ai-session-busy-p session)
    (user-error "Claude is still busy, stop it first"))
  (cool-ai-session-request
   session (list :subtype "rewind_files"
                 :user_message_id (cool-ai-block-get block :id) :dry_run t)
   (lambda (answer _error)
     (let* ((files (mapcar (lambda (file)
                             (expand-file-name
                              file (cool-ai-session-directory session)))
                           (cool-ai-get answer :filesChanged)))
            (put (lambda (text)
                   (cool-ai-dock-put-back
                    session text (cool-ai-block-get block :images))))
            (talk (lambda () (cool-ai-session-rewind session block put)))
            (names (mapconcat (lambda (file)
                                (abbreviate-file-name
                                 (file-relative-name
                                  file (cool-ai-session-directory session))))
                              files ", ")))
       (cool-ai-card-choose
        session "Go back to before this message?"
        (concat (propertize
                 (cool-ai-one-line (cool-ai-block-get block :text) 90)
                 'face 'cool-ai-dim)
                (when files
                  (format "\nSince then Claude changed %s." names)))
        (append
         (when files
           (list (list "Talk and files"
                       (lambda ()
                         (cool-ai-session-rewind-files
                          session block files
                          (lambda (say)
                            (cool-ai-session-rewind
                             session block
                             (lambda (text)
                               (funcall say)
                               (funcall put text)))))))))
         (list (list (if files "Only the talk" "Yes") talk))
         (when files
           (list (list "Only the files"
                       (lambda ()
                         (cool-ai-session-rewind-files session block files
                                                       #'funcall)))))
         (list (list "No" #'ignore))))))))

(defun cool-ai-session-fork (session &optional block)
  "Go on with SESSION from before BLOCK in another session.
Without BLOCK that is from where it is now. Return the new session."
  (unless (cool-ai-session-get session :talked)
    (user-error "There is nothing to go on from yet"))
  (let* ((at (and block (cool-ai-block-get block :after)))
         ;; Before the first message there is nothing to go on from.
         (goes-on (or (null block) at))
         (new (cool-ai-session-start
               :directory (cool-ai-session-directory session) :exact t
               :resume (and goes-on
                            (or (and block (cool-ai-session--conversation
                                            session block))
                                (cool-ai-session-id session)))
               :fork (and goes-on t) :at at
               :model (cool-ai-session-model session)
               :effort (cool-ai-session-effort session)
               :mode (cool-ai-session-permission-mode session)
               :info (cool-ai-session-info session)
               :code (cool-ai-session-code session)
               :system (cool-ai-session-system session)
               :told (cool-ai-session-get session :told)
               ;; It may do as much as this one, and no more.
               :tools (cool-ai-session-tools session)
               :directories (copy-sequence
                             (cool-ai-session-directories session))
               :parts (copy-sequence (cool-ai-session-parts session)))))
    (setf (cool-ai-session-auto new) (cool-ai-session-auto session))
    (when block
      (cool-ai-dock-put-back new (cool-ai-block-get block :text)
                             (cool-ai-block-get block :images)))
    new))

(defun cool-ai-session-again (session &optional turn)
  "Ask the last message of the user in SESSION again.
With TURN, the end of a turn, that is the message that started it."
  (when (cool-ai-session-busy-p session)
    (user-error "Claude is still busy, stop it first"))
  (let* ((block (or (cool-ai-session-previous-user session turn)
                    (user-error "You said nothing yet")))
         (ask (lambda ()
                (cool-ai-session-rewind
                 session block
                 (lambda (text)
                   (cool-ai-session-send
                    session text :images (cool-ai-block-get block :images)))))))
    (if (eq block (cool-ai-session-previous-user session)) (funcall ask)
      (cool-ai-card-choose
       session "Ask this again?"
       (concat (propertize (cool-ai-one-line (cool-ai-block-get block :text) 90)
                           'face 'cool-ai-dim)
               "\nClaude forgets what you said after it.")
       (list (list "Yes" ask)
             (list "In a second session"
                   (lambda ()
                     (cool-ai-show (cool-ai-session-fork session block))))
             (list "No" #'ignore))))))

(defun cool-ai-session-message-menu (session block what)
  "Do WHAT with BLOCK of SESSION, a button on it was pressed."
  (pcase what
    ('copy (kill-new (if (eq (cool-ai-block-kind block) 'turn)
                         (or (cool-ai-session-answer session block)
                             (user-error "There is no answer"))
                       (cool-ai-block-get block :text)))
           (message "Copied"))
    ('edit (cool-ai-dock-edit session block))
    ('rewind (cool-ai-session-ask-rewind session block))
    ('fork (cool-ai-show (cool-ai-session-fork session block)))
    ('again (cool-ai-session-again session block))
    ('review (cool-ai-in-session session
               (cool-ai-changes (cool-ai-block-get block :files))))))

(defun cool-ai-session-answer (session &optional block)
  "Return the last answer in SESSION as Markdown, or the last before BLOCK."
  (let ((block (or block (cool-ai-session-blocks session))) (parts nil)
        (done nil))
    (while (and block (not done))
      (pcase (cool-ai-block-kind block)
        ('answer (push (cool-ai-block-get block :text) parts))
        ;; Only what comes after the last step is the answer.
        ((or 'steps 'user) (setq done parts)))
      (setq block (cool-ai-block-prev block)))
    (when parts (string-trim (string-join parts "\n\n")))))

(defun cool-ai-session--step-text (step)
  "Return STEP as a line of Markdown."
  (let* ((look (cool-ai-step-describe step))
         (object (if-let* ((code (plist-get look :code)))
                     (cool-ai-step--command (cool-ai-one-line code 200)
                                            (plist-get look :why) 1000)
                   (or (plist-get look :object) "")))
         ;; What is dim there says what the command is for.
         (end (or (text-property-any
                   0 (length object) 'face 'cool-ai-dim object)
                  (length object)))
         (code (string-trim (substring-no-properties object 0 end))))
    (string-join
     (seq-remove
      #'string-empty-p
      (list (format "- *%s*" (plist-get look :verb))
            (if (or (string-empty-p code) (string-search "`" code)) code
              (format "`%s`" code))
            (string-trim (substring-no-properties object end))
            (let ((note (substring-no-properties (or (plist-get look :note)
                                                     ""))))
              (if (string-empty-p note) "" (format "(%s)" note)))))
     " ")))

(defun cool-ai-session-text (session)
  "Return all of the conversation in SESSION as Markdown."
  (let ((parts nil) (claude nil) (before nil))
    (dolist (block (cool-ai-thread-blocks session))
      (let ((kind (cool-ai-block-kind block)))
        (cond ((eq kind 'user) (setq claude nil))
              ((and (memq kind '(answer steps)) (not claude))
               (push "## Claude" parts)
               (setq claude t)))
        (pcase kind
          ('user (push (concat "## " (or (cool-ai-block-get block :name)
                                         cool-ai-user-name)
                               "\n\n" (cool-ai-block-get block :text))
                       parts))
          ('answer (push (string-trim (cool-ai-block-get block :text)) parts))
          ('steps
           (let ((text (mapconcat #'cool-ai-session--step-text
                                  (cool-ai-block-steps block) "\n")))
             (if (eq before 'steps)
                 (setcar parts (concat (car parts) "\n" text))
               (push text parts)))))
        (setq before kind)))
    (concat (format "# %s\n\n" (or (cool-ai-session-title session) "Session"))
            (string-join (nreverse parts) "\n\n") "\n")))

;;;; Old conversations

(defun cool-ai-session-with-id (id)
  "Return the open session with the conversation ID, or nil."
  (and id (seq-find (lambda (session) (equal (cool-ai-session-id session) id))
                    (cool-ai-live-sessions))))

(defun cool-ai-session--replay (session id &optional at)
  "Show the conversation ID in SESSION, up to the message with the id AT."
  (when-let* ((file (cool-ai-transcript-file
                     id (cool-ai-session-directory session))))
    (let* ((entries (cool-ai-memory-entries
                     id (cool-ai-session-directory session)
                     cool-ai-replay-limit))
           (entries (if at
                        (let ((position (cl-position
                                         at entries :test #'equal
                                         :key (lambda (entry)
                                                (cool-ai-get entry :uuid)))))
                          (if position (seq-take entries (1+ position))
                            entries))
                      entries))
           (skipped (max 0 (- (length entries) cool-ai-replay-limit))))
      (cool-ai-session-put session :replaying t)
      (cool-ai-session-put session :talked t)
      (when (> skipped 0)
        (cool-ai-session-note
         session (format "%d older entries aren’t shown, Claude knows them"
                         skipped)))
      (unwind-protect
          (cool-ai-session--replay-entries session (nthcdr skipped entries))
        (cool-ai-session-put session :replaying nil))
      (when-let* ((title (cool-ai-transcript-title file)))
        (setf (cool-ai-session-title session) title
              (cool-ai-session-named session) t))
      (setf (cool-ai-session-state session) 'starting
            (cool-ai-session-activity session) nil))))

(defun cool-ai-session--replay-entries (session entries)
  "Show ENTRIES, of a transcript, in SESSION."
  (dolist (entry entries)
    (let ((cool-ai-session--now (cool-ai-memory--time entry)))
      (pcase (plist-get entry :type)
        ("assistant"
         (cool-ai-session--begin session)
         (when-let* ((usage (cool-ai-get entry :message :usage)))
           (cool-ai-memory-note-usage session usage cool-ai-session--now
                                      (cool-ai-get entry :message :id)))
         (cool-ai-session--assistant session entry))
        ("user"
         (let ((content (cool-ai-get entry :message :content)))
           (if (and (vectorp content)
                    (equal (cool-ai-get content 0 :type) "tool_result"))
               (cool-ai-session--user session entry)
             (cool-ai-session--replay-user session entry))))
        ("attachment"
         (when (equal (cool-ai-get entry :attachment :type) "queued_command")
           (cool-ai-session--replay-user session entry)))
        ("system"
         (when (equal (plist-get entry :subtype) "compact_boundary")
           (cool-ai-session--system
            session (list :subtype "compact_boundary"
                          :compact_metadata
                          (list :pre_tokens
                                (cool-ai-get entry :compactMetadata
                                             :preTokens)))))))
      ;; All that is over has the time of its last sign of life.
      (when (eq entry (car (last entries)))
        (cool-ai-session--stop-steps session)))))

(defun cool-ai-session--replay-user (session entry)
  "Show ENTRY, a message of the user, in SESSION."
  (when-let* ((said (cool-ai-transcript-message entry))
              (text (plist-get said :text)))
    (pcase (plist-get said :kind)
      ('output (cool-ai-session--user-text session entry text))
      ('stopped (cool-ai-session-note session "Stopped" :sign "■"))
      ;; What this one made Claude forget isn’t in here.
      ((and 'command (guard (equal text "/clear"))))
      (_ (cool-ai-session--add-user
          session text :id (cool-ai-get entry :uuid)
          :conversation (cool-ai-get entry :conversation)
          :time (cool-ai-session--clock) :chips (plist-get said :chips)
          :images (plist-get said :images))))))

(provide 'cool-ai-session)
;;; cool-ai-session.el ends here
