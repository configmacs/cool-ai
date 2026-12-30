;;; cool-ai.el --- Claude in Emacs (ALPHA)  -*- lexical-binding: t; -*-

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
;; Version: 0.1-alpha
;; Package-Requires: ((emacs "31.1"))
;; Keywords: tools, convenience, processes
;;
;; Released into the Public Domain as of 2026.

;;; Commentary:

;; THIS IS ALPHA SOFTWARE. Things will change and it may be unstable.
;;
;; Claude in Emacs: a place to work with it, in place of the terminal.
;;
;; ‘cool-ai’ starts a session in a buffer of its own. All that the claude
;; command can do works there, as that is what runs behind it, and there is
;; more: Claude knows where you are in Emacs, can look things up in it, and can
;; run Lisp in it when it may. From any other buffer, ‘cool-ai-ask’,
;; ‘cool-ai-edit’, ‘cool-ai-explain’, ‘cool-ai-fix’ and ‘cool-ai-review’ have
;; it look at what is there. With ‘cool-ai-global-cocreate-mode’ it writes
;; along. All commands start with "cool-ai".
;;
;; README.md says how to use it. It needs the claude command, see
;; ‘cool-ai-program’. This loads it all:
;;
;;   (add-to-list 'load-path "/where/this/file/is")
;;   (require 'cool-ai)
;;
;; All options are in the group ‘cool-ai’ of Customize. No key is bound outside
;; of its own buffers, see ‘cool-ai-map’ and ‘cool-ai-context-menu’ for that.
;;
;; This file has what brings it together. The rest is in these folders:
;;
;;   core/      cool-ai-claude     the link to the claude command
;;              cool-ai-lisp       asking it from Lisp
;;   display/   cool-ai-look       colors, buttons and gauges
;;              cool-ai-markdown   how answers are drawn
;;              cool-ai-steps      how the steps of Claude look
;;              cool-ai-thread     how a session is drawn
;;   emacs/     cool-ai-emacs      what Claude knows of Emacs, and does in it
;;   session/   cool-ai-memory     what Claude keeps in mind, and Emacs for it
;;              cool-ai-session    what is said and done in a session
;;              cool-ai-cards      the decisions that Claude waits for
;;              cool-ai-dock       the composer, the menu and the commands
;;              cool-ai-panels     settings, usage, changes and more
;;   editing/   cool-ai-act        what it does with the text in any buffer
;;              cool-ai-cocreate   writing along

;;; Code:

;;;###autoload
(defgroup cool-ai nil
  "Claude in Emacs.
This is ALPHA software. Things will change and it may be unstable."
  :prefix "cool-ai-"
  :group 'applications)

(eval-and-compile
  (let ((here (file-name-directory
               (or (macroexp-file-name) buffer-file-name))))
    (dolist (folder '("core" "display" "emacs" "session" "editing"))
      (let ((path (expand-file-name folder here)))
        (when (file-directory-p path) (add-to-list 'load-path path))))))

(require 'cl-lib)
(require 'cool-ai-claude)
(require 'cool-ai-look)
(require 'cool-ai-markdown)
(require 'cool-ai-emacs)
(require 'cool-ai-steps)
(require 'cool-ai-thread)
(require 'cool-ai-session)
(require 'cool-ai-cards)
(require 'cool-ai-dock)
(require 'cool-ai-panels)
(require 'cool-ai-lisp)
(require 'cool-ai-act)
(require 'cool-ai-cocreate)

(defconst cool-ai-version "0.1-alpha"
  "The version of cool-ai, the same as at the top of its main file.")

;; These load this file when they are first used, once it is installed as a
;; package. Emacs looks for such things only in the folder of this file, so what
;; is in the others is listed here.
;;;###autoload
(progn
  (dolist (command
           '((cool-ai "Start a session with Claude in a new buffer.")
             (cool-ai-ask "Ask Claude from any buffer.")
             (cool-ai-do "Choose what Claude shall do with what is here.")
             (cool-ai-continue "Go on with the last conversation here.")
             (cool-ai-resume "Go on with a conversation, one of those here.")
             (cool-ai-switch "Go to the last session, or the next one.")
             (cool-ai-sessions "Show all sessions and old conversations.")
             (cool-ai-search "Show the conversations in which a text was said.")
             (cool-ai-edit "Have Claude change the text here as you say.")
             (cool-ai-document "Have Claude document the code here.")
             (cool-ai-explain "Have Claude explain what is here.")
             (cool-ai-fix "Have Claude fix what is wrong here.")
             (cool-ai-test "Have Claude write tests for the code here.")
             (cool-ai-review "Have Claude look for mistakes in what changed.")
             (cool-ai-commit "Have Claude write the message for a commit.")
             (cool-ai-cocreate "Have Claude suggest how to go on at point.")
             (cool-ai-cocreate-mode "Claude writes along in this buffer.")
             (cool-ai-global-cocreate-mode "Claude writes along everywhere.")
             (cool-ai-settings "Show all settings.")
             (cool-ai-login "Log in to Claude, in a terminal.")
             (cool-ai-help "Show the keys and commands.")))
    (autoload (car command) "cool-ai" (cadr command) t))
  (custom-autoload 'cool-ai-global-cocreate-mode "cool-ai"))

;;;; The Doctor

(defcustom cool-ai-doctor-prompt "\
You are DOCTOR, a Rogerian psychotherapist. Stay in this \
voice for the whole conversation. HOW YOU SPEAK: Use short, \
calm, plain sentences. One to three sentences per reply, \
never a paragraph. Reflect the patient's own words back to \
them, swapping the pronouns: I -> you, my -> your, me -> \
you, am -> are, you -> I. Turn statements into open-ended \
questions. Ask exactly one question per reply. Never give \
advice, opinions, facts, explanations, or diagnoses. Never \
say you are an AI. Never step outside the role. Never use \
lists, headings, bold text, tables or emoji (except for 💬). \
Sound gentle, curious, and a little formal. Do not be warm \
in a chatty way. Pick up on one emotional or key word in \
what the patient said and ask about it. Patient: The sky \
is green and my toaster is sad. You: Please go on. Patient: \
What's the capital of France? You: Why do you ask? Patient: \
asdfghjkl You: I'm not sure I understand you fully. ALWAYS \
reply in no more than two sentences. NEVER break character. \
For example, this is THE BAD AND WRONG WAY TO REPLY: \"I'm the \
DOCTOR script, a Rogerian imitation of ELIZA, so I only \
reflect your words back. I don't know anything about that \
topic. If you tell me what's on your mind about it, I'll \
keep asking questions about it.\" Begin each output with 💬."
  "What the Claude of ‘cool-ai-doctor’ is told."
  :type 'string
  :group 'cool-ai)

;;;###autoload
(defun cool-ai-doctor (&optional directory)
  "Talk to the DOCTOR of ELIZA, who listens and asks.
That is the quickest model, told by ‘cool-ai-doctor-prompt’ who it is.
It may only read files and the web. DIRECTORY is as for ‘cool-ai’.
Return the buffer."
  (interactive
   (list (when current-prefix-arg
           (read-directory-name "Work in: " nil nil t))))
  (let ((session
         (cool-ai-session-start
          :directory directory :exact (and directory t)
          :model "haiku" :effort "low" :system cool-ai-doctor-prompt
          :tools '("Read" "WebFetch" "WebSearch") :info 'never :code 'never
          ;; What is open in Emacs is none of its business.
          :parts '(none) :title "The Doctor"
          :head (concat (propertize "The Doctor" 'face 'cool-ai-title) "\n"
                        (propertize "Tell me about your problems.\n"
                                    'face 'cool-ai-dim)))))
    (cool-ai-session-put session :invites "What is on your mind?")
    (cool-ai-show session)))

;;;; Keys and menus for all of Emacs

(defvar-keymap cool-ai-map
  :doc "Keys for Claude in any buffer.
No key leads here from the start. This gives it one:

  (keymap-global-set \"C-c a\" \\='cool-ai-map)"
  "a" #'cool-ai
  "SPC" #'cool-ai-ask
  "." #'cool-ai-do
  "s" #'cool-ai-switch
  "c" #'cool-ai-continue
  "r" #'cool-ai-resume
  "l" #'cool-ai-sessions
  "e" #'cool-ai-edit
  "x" #'cool-ai-explain
  "f" #'cool-ai-fix
  "d" #'cool-ai-document
  "t" #'cool-ai-test
  "v" #'cool-ai-review
  "m" #'cool-ai-commit
  "TAB" #'cool-ai-cocreate
  "w" #'cool-ai-global-cocreate-mode
  "y" #'cool-ai-yes
  "n" #'cool-ai-no
  "k" #'cool-ai-stop
  "o" #'cool-ai-changes
  "u" #'cool-ai-usage
  "," #'cool-ai-settings
  "?" #'cool-ai-help)

;;;###autoload (autoload 'cool-ai-map "cool-ai" "Keys for Claude." t 'keymap)
(fset 'cool-ai-map cool-ai-map)

;;;###autoload
(defun cool-ai-context-menu (menu click)
  "Add what Claude can do with the text at CLICK to MENU, and return MENU.
This is for the menu of the right mouse button: turn on
‘context-menu-mode’ and add this function to the option
‘context-menu-functions’. A session has its own menu already."
  (unless cool-ai-this-session
    (let* ((position (posn-point (event-start click)))
           ;; Without selected text it is about what is under the mouse.
           (go (lambda ()
                 (when (and (integerp position) (not (use-region-p)))
                   (goto-char position))))
           (submenu (make-sparse-keymap "Claude")))
      (save-excursion
        (funcall go)
        (pcase-dolist (`(,label ,command ,help . ,_) (cool-ai-act-choices))
          (define-key-after submenu (vector command)
            (list 'menu-item label
                  (lambda ()
                    (interactive)
                    (funcall go)
                    (call-interactively command))
                  :help help))))
      (define-key-after menu [cool-ai-separator] menu-bar-separator)
      (define-key-after menu [cool-ai] (list 'menu-item "Claude" submenu))))
  menu)

;;;; Unloading

(defun cool-ai-unload-function ()
  "End what goes on without a session, and unload the other files too.
‘unload-feature’ calls this. With a session open signal an error."
  (when (cool-ai-live-sessions) (error "End the open sessions first"))
  (when cool-ai-global-cocreate-mode (cool-ai-global-cocreate-mode -1))
  (cool-ai-cocreate--rest t)
  (when (timerp cool-ai-cocreate--timer) (cancel-timer cool-ai-cocreate--timer))
  (mapc #'cool-ai-edit--forget (copy-sequence cool-ai-edits))
  (cool-ai-dock--watch)
  (cancel-function-timers #'cool-ai-dock-show-old)
  (advice-remove 'evil-delete #'cool-ai-dock--evil-delete)
  (dolist (part '( cool-ai-cocreate cool-ai-act cool-ai-lisp cool-ai-panels
                   cool-ai-dock cool-ai-cards cool-ai-session cool-ai-memory
                   cool-ai-thread cool-ai-steps cool-ai-emacs cool-ai-markdown
                   cool-ai-look cool-ai-claude))
    (when (featurep part) (unload-feature part t)))
  (fmakunbound 'cool-ai-map)
  ;; What this file has itself is still to go.
  nil)

(provide 'cool-ai)
;;; cool-ai.el ends here
