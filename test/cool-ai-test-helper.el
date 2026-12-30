;;; cool-ai-test-helper.el --- What the tests of cool-ai share  -*- lexical-binding: t; -*-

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

;; The tests talk to a claude without a model, see fake-claude.el. This has
;; what they need for that:
;;
;; - ‘cool-ai-test-with’ runs code with such a claude, in a folder of its own.
;; - ‘cool-ai-test-session’ does that with a session too.
;; - ‘cool-ai-test-say’ writes something in the composer and sends it.
;; - ‘cool-ai-test-card’ waits for a card, and ‘cool-ai-test-press’ presses a
;;   button on it.
;; - ‘cool-ai-test-until’ waits for something.
;; - ‘cool-ai-test-look’ returns what the buffer shows, and
;;   ‘cool-ai-test-lines’ does so with what is at the left of the lines.
;; - ‘cool-ai-test-got’ returns what claude was told.
;; - ‘cool-ai-test-saving’ runs code that may save options.
;;
;; run.sh runs all of them. In an Emacs of yours load this file and use
;; M-x ert, nothing of yours is touched then, but sessions that are open
;; get in the way.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'cl-lib)

(defconst cool-ai-test-directory
  (file-name-directory (or (macroexp-file-name) buffer-file-name))
  "Where the tests are.")

(add-to-list 'load-path (file-name-parent-directory cool-ai-test-directory))
(require 'cool-ai)

(defvar native-comp-enable-subr-trampolines)

;; When a test replaces a function that is written in C, Emacs would compile
;; something for that first. It takes a second, and nothing here needs it.
(when noninteractive (setq native-comp-enable-subr-trampolines nil))

;;;; A claude for a test

(defvar cool-ai-test-folder nil
  "The folder of the test that runs. It has all that the test leaves.")

(defvar cool-ai-test-slow 1
  "Factor for how long to wait for something before a test fails.")

(defun cool-ai-test-file (name &optional text)
  "Return the file NAME in the folder of the test.
With TEXT write that to it first."
  (let ((file (expand-file-name name cool-ai-test-folder)))
    (when text
      (make-directory (file-name-directory file) t)
      (let ((coding-system-for-write 'utf-8-emacs))
        (write-region text nil file nil 'quiet)))
    file))

(defun cool-ai-test-answers (answers)
  "Have the claude of this test do what ANSWERS say from now on.
See fake-claude.el for what they are."
  (cool-ai-test-file "answers" (let ((print-escape-newlines t))
                                 (format "%S" answers))))

(defun cool-ai-test--program ()
  "Write a claude command for this test, and return its file."
  (let ((file (cool-ai-test-file
               "bin/claude"
               (format "#!/bin/sh\nexec %s -Q --batch -l %s -- \"$@\"\n"
                       (shell-quote-argument
                        (expand-file-name invocation-name invocation-directory))
                       (shell-quote-argument
                        (expand-file-name "fake-claude.el"
                                          cool-ai-test-directory))))))
    (set-file-modes file #o755)
    file))

(defun cool-ai-test--delete (folder)
  "Delete FOLDER, also if a claude that is about to end still writes there."
  (let ((tries 0))
    (while (file-exists-p folder)
      (condition-case error (delete-directory folder t)
        (file-error
         (when (> (setq tries (1+ tries)) 100) (signal (car error) (cdr error)))
         (accept-process-output nil 0.05))))))

(defun cool-ai-test--run (answers function)
  "Call FUNCTION with a claude that does what ANSWERS say, then clean up."
  (let* ((cool-ai-test-folder
          (file-name-as-directory
           (file-truename (make-temp-file "cool-ai-test-" t))))
         (process-environment
          (append (list (concat "HOME=" (cool-ai-test-file "home"))
                        (concat "COOL_AI_FAKE=" cool-ai-test-folder)
                        "CLAUDE_CONFIG_DIR")
                  process-environment))
         (cool-ai-program (cool-ai-test--program))
         (cool-ai-sessions nil) (cool-ai-history nil)
         ;; The person at this machine isn’t to be told of tests.
         (cool-ai-notify nil)
         ;; Without a command loop nobody else forgets these.
         (current-prefix-arg nil) (this-command nil) (last-command nil)
         (buffers (buffer-list))
         (default-directory (file-name-as-directory
                             (cool-ai-test-file "project"))))
    (make-directory (cool-ai-test-file "home") t)
    (make-directory default-directory t)
    (cool-ai-test-answers answers)
    (save-window-excursion
      (unwind-protect (funcall function)
        (dolist (session (copy-sequence cool-ai-sessions))
          (when-let* ((link (cool-ai-session-link session)))
            (cool-ai-link-close link t)))
        (dolist (buffer (buffer-list))
          ;; With one of them another may be gone too.
          (when (and (buffer-live-p buffer) (not (memq buffer buffers)))
            (with-current-buffer buffer (set-buffer-modified-p nil))
            (let ((kill-buffer-query-functions nil)) (kill-buffer buffer))))
        (cool-ai-test--delete cool-ai-test-folder)))))

(defmacro cool-ai-test-with (answers &rest body)
  "Run BODY with a claude that does what ANSWERS say.
Emacs is in the empty folder project of ‘cool-ai-test-folder’ then, and
nothing that is done reaches the files of the user."
  (declare (indent 1) (debug t))
  `(cool-ai-test--run ,answers (lambda () ,@body)))

(defmacro cool-ai-test-session (session answers &rest body)
  "Run BODY as ‘cool-ai-test-with’ ANSWERS, with a session.
SESSION is the name of a variable for it, or a list of that and
arguments for ‘cool-ai-session-start’. Its buffer is shown and current."
  (declare (indent 2) (debug ((&or symbolp (symbolp &rest form)) form body)))
  (let ((var (if (consp session) (car session) session)))
    `(cool-ai-test-with ,answers
       (let ((,var (cool-ai-session-start ,@(cdr-safe session))))
         (switch-to-buffer (cool-ai-session-buffer ,var))
         (cool-ai-test-until (eq (cool-ai-session-state ,var) 'idle))
         ,@body))))

(defun cool-ai-test--saving (function)
  "Call FUNCTION as ‘cool-ai-test-saving’ says."
  (let* ((custom-file (cool-ai-test-file "custom.el"))
         (user-init-file custom-file) (options nil))
    (mapatoms (lambda (symbol)
                (when (and (string-prefix-p "cool-ai-" (symbol-name symbol))
                           (custom-variable-p symbol) (boundp symbol))
                  (push (list symbol (default-value symbol)
                              (copy-sequence (symbol-plist symbol)))
                        options))))
    (unwind-protect (funcall function)
      (pcase-dolist (`(,option ,value ,plist) options)
        (unless (equal (default-value option) value)
          (funcall (or (get option 'custom-set) #'set-default) option value))
        (setplist option plist)))))

(defmacro cool-ai-test-saving (&rest body)
  "Run BODY, where options are saved in the file custom.el of the test.
After that the options of the package are what they were."
  (declare (indent 0) (debug t))
  `(cool-ai-test--saving (lambda () ,@body)))

(defun cool-ai-test-saved ()
  "Return the options that were saved, as an alist."
  (let ((file (cool-ai-test-file "custom.el")))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (mapcar (pcase-lambda (`(quote (,option ,value . ,_)))
                  (cons option (eval value t)))
                (cdr (read (current-buffer))))))))

;;;; Waiting

(defun cool-ai-test--wait (condition form seconds)
  "Wait until CONDITION returns non-nil, and return that.
After SECONDS the test fails. FORM is what CONDITION looks at."
  (let ((end (+ (float-time) (* seconds cool-ai-test-slow))) (value nil))
    (while (not (or (setq value (funcall condition)) (> (float-time) end)))
      (accept-process-output nil 0.01))
    (or value (ert-fail (list "It never came to this" form)))))

(defmacro cool-ai-test-until (condition &optional seconds)
  "Wait until CONDITION is non-nil, for SECONDS at most, and return it."
  (declare (debug t))
  `(cool-ai-test--wait (lambda () ,condition) ',condition ,(or seconds 10)))

(defun cool-ai-test-pause (seconds)
  "Let all that goes on go on for SECONDS."
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end) (accept-process-output nil 0.01))))

;;;; Talking

(defun cool-ai-test-write (session text)
  "Write TEXT in the composer of SESSION, and send it."
  (with-current-buffer (cool-ai-session-buffer session)
    (cool-ai-dock-set-input session text)
    (cool-ai-send)))

(defun cool-ai-test-idle (session)
  "Wait until SESSION has nothing to do, and draw it."
  (cool-ai-test-until (and (eq (cool-ai-session-state session) 'idle)
                           (null (cool-ai-session-get session :waiting))
                           (null (cool-ai-session-get session :lighter))
                           (null (cool-ai-session-queue session))))
  (cool-ai-thread-flush session))

(defun cool-ai-test-say (session text)
  "Send TEXT in SESSION, and wait until Claude answered."
  (cool-ai-test-write session text)
  (cool-ai-test-idle session))

(defun cool-ai-test-context (session)
  "Wait until the claude of SESSION has said how much it has in mind.
Before that there is only what its last answer says about it."
  (cool-ai-test-until (eql (cool-ai-session-context session) 24000)))

(defun cool-ai-test-go (session)
  "Have the claude of SESSION go on, where it does nothing with ‘fake-hang’."
  (cool-ai-session-request session '(:subtype "go") #'ignore))

(defun cool-ai-test-card (session &optional kind)
  "Wait until a card asks something in SESSION, and return the card.
KIND is what kind it has to be. It takes keys right away."
  (cool-ai-test-until (cool-ai-session-cards session))
  (cool-ai-thread-flush session)
  (let ((card (car (cool-ai-session-cards session))))
    (when kind (should (eq (cool-ai-card-kind card) kind)))
    (cool-ai-test-ready session)
    card))

(defun cool-ai-test-ready (session)
  "Have the first card of SESSION take keys, as if it had been there a while."
  (when-let* ((card (car (cool-ai-session-cards session))))
    (setf (cool-ai-card-since card) 0)))

(defun cool-ai-test--press (buffer action)
  "Call ACTION, the function of a button in BUFFER.
If the user sees BUFFER, then what they see after that is current."
  (let ((seen (eq buffer (window-buffer))))
    (with-current-buffer buffer (funcall action))
    (when seen (set-buffer (window-buffer)))))

(defun cool-ai-test-press (session label)
  "Press the button on the card of SESSION with LABEL."
  (let* ((card (car (cool-ai-session-cards session)))
         (entry (seq-find (lambda (entry) (equal (nth 1 entry) label))
                          (cool-ai-card-buttons card))))
    (unless entry
      (ert-fail (list "No such button" label
                      (mapcar #'cadr (cool-ai-card-buttons card)))))
    (cool-ai-test--press (cool-ai-session-buffer session) (nth 2 entry))))

(defun cool-ai-test-keys (keys)
  "Type KEYS, as for ‘kbd’, in the selected window."
  (execute-kbd-macro (kbd keys)))

(defmacro cool-ai-test-saying (&rest body)
  "Run BODY, and return the messages that it showed, a line for each."
  (declare (indent 0) (debug t))
  (let ((said (gensym "said")))
    `(ert-with-message-capture ,said
       (let ((inhibit-message t)) ,@body)
       (string-trim ,said))))

;;;; Looking

(defun cool-ai-test-look (&optional buffer beg end)
  "Return the text that BUFFER shows between BEG and END.
What is invisible is left out, and what is displayed instead of other
text is in its place."
  (with-current-buffer (cond ((cool-ai-session-p buffer)
                              (cool-ai-thread-flush buffer)
                              (cool-ai-session-buffer buffer))
                             (t (or buffer (current-buffer))))
    (let ((pos (or beg (point-min))) (end (or end (point-max))) (parts nil))
      (while (< pos end)
        (let ((next (min end (next-single-char-property-change pos 'invisible)
                         (next-single-char-property-change pos 'display)))
              (display (get-char-property pos 'display)))
          (cond ((invisible-p pos))
                ((stringp display) (push display parts))
                (t (push (buffer-substring pos next) parts)))
          (setq pos next)))
      (substring-no-properties (apply #'concat (nreverse parts))))))

(defun cool-ai-test-lines (&optional buffer beg end)
  "Return the lines that BUFFER shows between BEG and END, as a list.
Each has what is at its left too, and one space where there is a gap."
  (with-current-buffer (if (cool-ai-session-p buffer)
                           (progn (cool-ai-thread-flush buffer)
                                  (cool-ai-session-buffer buffer))
                         (or buffer (current-buffer)))
    (save-excursion
      (goto-char (or beg (point-min)))
      (let ((end (or end (point-max))) (lines nil))
        (while (< (point) end)
          (let ((prefix (get-char-property (point) 'line-prefix)))
            (push (concat (and (stringp prefix)
                               (substring-no-properties prefix))
                          (cool-ai-test-look nil (point)
                                             (min end (line-end-position))))
                  lines))
          (forward-line 1)
          (when (eobp) (goto-char (point-max))))
        (mapcar (lambda (line)
                  (string-trim-right
                   (replace-regexp-in-string "\u00a0" " " line)))
                (nreverse lines))))))

(defun cool-ai-test-hint (session)
  "Return what the composer of SESSION shows after what is written in it."
  (cool-ai-thread-flush session)
  (string-trim (string-replace
                "\u00a0" " " (substring-no-properties
                              (overlay-get (cool-ai-session-overlay session)
                                           'after-string)))))

(defun cool-ai-test-button (label &optional number)
  "Press the button with LABEL in this buffer, or the one with NUMBER."
  ;; The user sees what there is now.
  (when cool-ai-this-session (cool-ai-thread-flush cool-ai-this-session))
  (goto-char (point-min))
  (let ((found nil) (count (or number 1)) (case-fold-search nil)
        ;; The words of a button stay together.
        (regexp (string-replace " " "[ \u00a0]" (regexp-quote label))))
    (while (and (not found) (re-search-forward regexp nil t))
      (when (and (get-text-property (match-beginning 0) 'cool-ai-action)
                 (zerop (cl-decf count)))
        (setq found (match-beginning 0))))
    (unless found (ert-fail (list "No such button" label (cool-ai-test-look))))
    (goto-char found)
    (cool-ai-test--press (current-buffer)
                         (get-text-property found 'cool-ai-action))))

;;;; What claude was told

(defun cool-ai-test--received ()
  "Return all that was received by any claude of this test."
  (let ((file (cool-ai-test-file "received")))
    (when (file-exists-p file)
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8-emacs))
          (insert-file-contents file))
        (cl-loop for form = (ignore-errors (read (current-buffer)))
                 while form collect form)))))

(defun cool-ai-test-starts ()
  "Return the arguments of each claude that was started, in order."
  (cl-loop for (_ kind arguments) in (cool-ai-test--received)
           when (eq kind 'start) collect arguments))

(defun cool-ai-test-option (name &optional arguments)
  "Return what comes after NAME in ARGUMENTS, or those of the last claude."
  (cadr (member name (or arguments (car (last (cool-ai-test-starts)))))))

(defun cool-ai-test-got (what)
  "Return all that claude was told of WHAT, in order.
That is the content of the messages of the user for ‘user’, or the
requests with that name for a string."
  (cl-loop for (_ kind object) in (cool-ai-test--received)
           for type = (and (eq kind 'got) (plist-get object :type))
           if (and (eq what 'user) (equal type "user"))
           collect (cool-ai-get object :message :content)
           else if (and (stringp what) (equal type "control_request")
                        (equal (cool-ai-get object :request :subtype) what))
           collect (plist-get object :request)))

(defun cool-ai-test-replies ()
  "Return the answers of Emacs to what claude asked, in order."
  (cl-loop for (_ kind object) in (cool-ai-test--received)
           when (and (eq kind 'got)
                     (equal (plist-get object :type) "control_response"))
           collect (cool-ai-get object :response :response)))

(provide 'cool-ai-test-helper)
;;; cool-ai-test-helper.el ends here
