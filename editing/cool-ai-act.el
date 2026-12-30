;;; cool-ai-act.el --- What Claude does anywhere  -*- lexical-binding: t; -*-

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

;; What Claude does with the text in any buffer.
;;
;; ‘cool-ai-edit’ changes the selected text, or the definition around point, as
;; you say. The change shows in place, line by line, and becomes real only when
;; you take it. ‘cool-ai-document’ does that for documentation.
;;
;; ‘cool-ai-explain’, ‘cool-ai-fix’, ‘cool-ai-test’ and ‘cool-ai-review’ ask in
;; a session, which knows where you are, and where you can go on talking about
;; it.
;;
;; ‘cool-ai-commit’ writes the message for a commit.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'cool-ai-claude)
(require 'cool-ai-look)
(require 'cool-ai-markdown)
(require 'cool-ai-emacs)
(require 'cool-ai-steps)
(require 'cool-ai-session)
(require 'cool-ai-cards)
(require 'cool-ai-dock)

(declare-function log-edit-files "log-edit")
(declare-function evil-exit-visual-state "ext:evil-states")

(defgroup cool-ai-act nil
  "What Claude does with the text in any buffer."
  :group 'cool-ai)

(defcustom cool-ai-act-model "sonnet"
  "The model that changes text in place, or nil for the usual one.
A quick one is best, as you wait for it."
  :type '(choice (const :tag "The usual one" nil) string))

(defcustom cool-ai-act-effort "low"
  "The effort to change text in place with, or nil for the usual one."
  :type '(choice (const :tag "The usual one" nil)
                 (const "low") (const "medium") (const "high")
                 (const "xhigh") (const "max")))

(defcustom cool-ai-act-lines '(150 . 60)
  "How many lines before and after the text Claude sees to change it."
  :type '(cons natnum natnum))

;;;; Changes in place

(cl-defstruct (cool-ai-edit (:constructor cool-ai-edit-make) (:copier nil))
  "A change that Claude makes in a buffer, and that isn’t real yet."
  buffer        ; Where it is.
  overlay       ; Over the text that is changed.
  marks         ; Overlays that show what changes.
  old           ; The text as it was.
  new           ; The text as it will be, or nil as long as Claude works.
  what          ; What was asked for.
  link          ; To the claude that does it.
  since         ; When it began.
  timer         ; Counts the seconds.
  error)        ; What went wrong, or nil.

(defvar cool-ai-edits nil
  "The changes in place that wait to be taken, the latest first.")

(defvar cool-ai-edit-history nil
  "What was asked for with ‘cool-ai-edit’.")

(defvar cool-ai-edit-map
  (let ((map (make-sparse-keymap)))
    (define-key map "y" #'cool-ai-edit-take)
    (define-key map "n" #'cool-ai-edit-leave)
    (define-key map "a" #'cool-ai-edit-more)
    (define-key map "c" #'cool-ai-edit-compare)
    (define-key map (kbd "C-c C-c") #'cool-ai-edit-take)
    (define-key map (kbd "C-c C-k") #'cool-ai-edit-leave)
    map)
  "Keys on a change that waits to be taken.")

(defun cool-ai-act--target ()
  "Return (BEG END NAME) for the text to work on.
That is the selected text, the definition around point, or the
paragraph. On an empty line there is none, and BEG is END."
  (cond
   ((use-region-p)
    (list (region-beginning) (region-end)
          (let ((lines (count-lines (region-beginning) (region-end))))
            (if (> lines 1) (format "these %d lines" lines)
              "the selected text"))))
   ((save-excursion (beginning-of-line) (looking-at-p "[ \t]*$"))
    (list (point) (point) "here"))
   (t (let ((bounds (or (and (derived-mode-p 'prog-mode)
                             (cool-ai-act--defun))
                        (bounds-of-thing-at-point 'paragraph)
                        (cons (line-beginning-position)
                              (line-end-position)))))
        ;; Empty lines at the ends don’t belong to it.
        (save-excursion
          (goto-char (car bounds))
          (skip-chars-forward "\n" (cdr bounds))
          (setcar bounds (point))
          (goto-char (cdr bounds))
          (skip-chars-backward " \t\n" (car bounds))
          (setcdr bounds (point)))
        (list (car bounds) (cdr bounds)
              (or (cool-ai-emacs-defun)
                  (if (derived-mode-p 'prog-mode) "this line"
                    "this paragraph")))))))

(defun cool-ai-act--defun ()
  "Return (BEG . END) of the definition around point, or nil."
  (save-excursion
    (let ((here (point)))
      (ignore-errors
        (end-of-line)
        (when (beginning-of-defun-raw)
          (let ((beg (point)))
            (end-of-defun)
            (when (and (<= beg here) (<= here (point)))
              (cons beg (point)))))))))

(defun cool-ai-act--around (beg end)
  "Return (BEFORE . AFTER), the text around BEG and END that Claude sees."
  (save-excursion
    (cons (buffer-substring-no-properties
           (progn (goto-char beg)
                  (forward-line (- (car cool-ai-act-lines))) (point))
           beg)
          (buffer-substring-no-properties
           end
           (progn (goto-char end)
                  (forward-line (cdr cool-ai-act-lines)) (point))))))

(defun cool-ai-act--notes ()
  "Return what the project says about how to write in it, or nil."
  (when-let* ((project (ignore-errors (project-current)))
              (file (expand-file-name "CLAUDE.md" (project-root project)))
              ((file-readable-p file)))
    (with-temp-buffer
      (insert-file-contents file nil 0 12000)
      (buffer-string))))

(defconst cool-ai-act--system
  "You change text for the person who edits it in Emacs. You get a part of a \
file, with the text to change between <change> and </change>, and what to do. \
Answer with the text that belongs in place of what is between these tags, and \
with nothing else: no explanation, no tags, no code fence. Change only what \
was asked for, and keep the rest as it is, with its indentation. Write as the \
text around it is written. If there is nothing between the tags, write what \
belongs there. If it can’t be done, answer with a line that begins with \
CANNOT: and says why."
  "What Claude is told to change text in place.")

(defun cool-ai-act--prompt (edit what)
  "Return the prompt to do WHAT with the text of EDIT."
  (with-current-buffer (cool-ai-edit-buffer edit)
    (let* ((overlay (cool-ai-edit-overlay edit))
           (around (cool-ai-act--around (overlay-start overlay)
                                        (overlay-end overlay)))
           (problems
            (let ((first (line-number-at-pos (overlay-start overlay) t))
                  (last (line-number-at-pos (overlay-end overlay) t)))
              (seq-filter (lambda (problem) (<= first (car problem) last))
                          (cool-ai-emacs-problems)))))
      (concat
       (format "File: %s (%s)\n"
               (if buffer-file-name (abbreviate-file-name buffer-file-name)
                 (buffer-name))
               (string-remove-suffix "-mode" (symbol-name major-mode)))
       "<text>\n" (car around)
       "<change>" (cool-ai-edit-old edit) "</change>"
       (cdr around) "\n</text>\n"
       (when problems
         (concat "Problems found there:\n"
                 (cool-ai-emacs--format-problems problems 10)))
       "\nWhat to do: " what))))

(defun cool-ai-act--clean (answer old)
  "Return the text in ANSWER, in place of OLD."
  (let ((text answer))
    (when (string-match (rx bos (* (any " \t\n")) "<change>"
                            (group (*? anything)) "</change>")
                        text)
      (setq text (match-string 1 text)))
    ;; A fence around all of it, where there was none.
    (when (and (not (string-prefix-p "```" (string-trim-left old)))
               (string-match (rx bos (* (any " \t\n")) "```" (* nonl) "\n"
                                 (group (*? anything)) (? "\n") "```"
                                 (* (any " \t\n")) eos)
                             text))
      (setq text (match-string 1 text)))
    ;; The white space at the ends is that of the old text.
    (let ((start (and (string-match "\\`[ \t\n]*" old) (match-string 0 old)))
          (end (and (string-match "[ \t\n]*\\'" old) (match-string 0 old))))
      (cond ((string-blank-p text) "")
            ((string-blank-p old)
             (concat (string-trim-right (string-trim-left text "\n+"))
                     ;; In place of whole lines come whole lines.
                     (if (string-suffix-p "\n" old) "\n" "")))
            (t (concat start (string-trim text) end))))))

(defun cool-ai-edit-start (beg end what &optional label)
  "Have Claude do WHAT with the text from BEG to END, and return the change.
LABEL says what that is, by default WHAT."
  (barf-if-buffer-read-only)
  (when (cool-ai-emacs-private-p (current-buffer))
    (user-error "This is private, see ‘cool-ai-emacs-private’"))
  (cool-ai-look-setup)
  (dolist (edit cool-ai-edits)
    (when-let* ((overlay (cool-ai-edit-overlay edit))
                ((eq (overlay-buffer overlay) (current-buffer)))
                ((<= (overlay-start overlay) end))
                ((<= beg (overlay-end overlay))))
      (user-error "Claude already changes this")))
  (let ((edit (cool-ai-edit--make beg end (or label what))))
    (condition-case error
        (cool-ai-edit--ask edit (cool-ai-act--prompt edit what))
      ;; Without claude there is nothing to wait for.
      (error (cool-ai-edit--forget edit)
             (signal (car error) (cdr error))))
    edit))

(defun cool-ai-edit--make (beg end what)
  "Return a new change from BEG to END, for WHAT."
  (let* ((overlay (make-overlay beg end nil nil t))
         (edit (cool-ai-edit-make
                :buffer (current-buffer) :overlay overlay :what what
                :old (buffer-substring-no-properties beg end)
                :since (float-time))))
    (overlay-put overlay 'cool-ai-edit edit)
    (overlay-put overlay 'priority 50)
    (dolist (hook '(modification-hooks insert-in-front-hooks
                                       insert-behind-hooks))
      (overlay-put overlay hook (list #'cool-ai-edit--touched)))
    (add-hook 'kill-buffer-hook #'cool-ai-edit--close nil t)
    (push edit cool-ai-edits)
    edit))

(defun cool-ai-edit--close ()
  "Forget the changes in this buffer, as there will be no buffer any more."
  (dolist (edit (copy-sequence cool-ai-edits))
    (when (eq (cool-ai-edit-buffer edit) (current-buffer))
      (cool-ai-edit--forget edit))))

;; They stay when the buffer gets another mode.
(put 'cool-ai-edit--close 'permanent-local-hook t)

(defun cool-ai-edit-show (beg end new what)
  "Show that the text from BEG to END may become NEW, and return the change.
WHAT says why."
  (cool-ai-look-setup)
  (let ((edit (cool-ai-edit--make beg end what)))
    (setf (cool-ai-edit-new edit) new)
    (cool-ai-edit--draw edit)
    edit))

(defun cool-ai-edit--ask (edit prompt)
  "Send PROMPT to the claude of EDIT, a new one if it has none."
  (setf (cool-ai-edit-new edit) nil
        (cool-ai-edit-error edit) nil
        (cool-ai-edit-since edit) (float-time))
  (let ((done (lambda (answer error) (cool-ai-edit--done edit answer error)))
        (notes (with-current-buffer (cool-ai-edit-buffer edit)
                 (cool-ai-act--notes))))
    (if (cool-ai-link-live-p (cool-ai-edit-link edit))
        (cool-ai-link-ask prompt done :link (cool-ai-edit-link edit))
      (setf (cool-ai-edit-link edit)
            (cool-ai-link-ask
             prompt done :keep t
             :model cool-ai-act-model :effort cool-ai-act-effort
             :system (concat cool-ai-act--system
                             (when notes
                               (concat "\n\nNotes of the project:\n"
                                       notes)))))))
  (cool-ai-edit--draw edit)
  (setf (cool-ai-edit-timer edit)
        (run-at-time 1 1 #'cool-ai-edit--draw edit)))

(defun cool-ai-edit--done (edit answer error)
  "Show ANSWER for EDIT, or the ERROR."
  (when (cool-ai-edit-timer edit)
    (cancel-timer (cool-ai-edit-timer edit))
    (setf (cool-ai-edit-timer edit) nil))
  (when (overlay-buffer (cool-ai-edit-overlay edit))
    (cond
     (error (setf (cool-ai-edit-error edit) error))
     ((string-match "\\`[ \t\n]*CANNOT:[ \t]*" answer)
      (setf (cool-ai-edit-error edit) (substring answer (match-end 0))))
     (t (setf (cool-ai-edit-new edit)
              (cool-ai-act--clean answer (cool-ai-edit-old edit)))))
    (cool-ai-edit--draw edit)
    (when-let* ((window (get-buffer-window (cool-ai-edit-buffer edit) t)))
      (unless (eq window (selected-window))
        (message "Claude is done in %s"
                 (buffer-name (cool-ai-edit-buffer edit)))))))

(defun cool-ai-edit--same-p (edit)
  "Return non-nil if EDIT changes nothing."
  (equal (cool-ai-edit-old edit) (cool-ai-edit-new edit)))

(defun cool-ai-edit--button (edit label command key &optional main)
  "Return a button for EDIT that says LABEL and calls COMMAND, as KEY does.
MAIN is non-nil for the one that matters most."
  (cool-ai-button label
                  (lambda ()
                    (goto-char (overlay-start (cool-ai-edit-overlay edit)))
                    (funcall command))
                  :key key :main main))

(defun cool-ai-edit--head (edit)
  "Return the line above EDIT, which says how it is and has its buttons."
  (cl-flet ((sign (face) (propertize "● " 'face face))
            (button (label command key &optional main)
              (cool-ai-edit--button edit label command key main)))
    (let ((what (propertize (cool-ai-one-line (cool-ai-edit-what edit) 60)
                            'face 'cool-ai-dim)))
      (concat
       (cond
        ((cool-ai-edit-error edit)
         (concat (sign 'cool-ai-bad)
                 (propertize (string-trim (cool-ai-edit-error edit))
                             'face 'cool-ai-bad)
                 "  " (button "Say more" #'cool-ai-edit-more "a" t)
                 " " (button "Leave it" #'cool-ai-edit-leave "n")))
        ((null (cool-ai-edit-new edit))
         (concat (sign 'cool-ai-accent)
                 (propertize "Claude writes… " 'face 'cool-ai-strong) what
                 (let ((time (floor (- (float-time)
                                       (cool-ai-edit-since edit)))))
                   (if (< time 1) ""
                     (propertize (format "  %ds" time) 'face 'cool-ai-dim)))
                 "  " (button "Stop" #'cool-ai-edit-leave "n")))
        ((cool-ai-edit--same-p edit)
         (concat (sign 'cool-ai-dim) "Claude wouldn’t change anything  "
                 (button "Say more" #'cool-ai-edit-more "a")
                 " " (button "Fine" #'cool-ai-edit-leave "n" t)))
        (t
         (concat (sign 'cool-ai-good) what
                 "  " (button "Take it" #'cool-ai-edit-take "y" t)
                 " " (button "Leave it" #'cool-ai-edit-leave "n")
                 " " (button "Say more" #'cool-ai-edit-more "a")
                 (if (string-empty-p (cool-ai-edit-old edit)) ""
                   (concat " " (button "Compare"
                                       #'cool-ai-edit-compare "c"))))))
       "\n"))))

(defun cool-ai-edit--draw (edit)
  "Show in its buffer how EDIT is."
  (let* ((overlay (cool-ai-edit-overlay edit))
         (buffer (overlay-buffer overlay)))
    (mapc #'delete-overlay (cool-ai-edit-marks edit))
    (setf (cool-ai-edit-marks edit) nil)
    (when buffer
      (with-current-buffer buffer
        (let ((ready (or (cool-ai-edit-new edit) (cool-ai-edit-error edit)))
              (beg (overlay-start overlay)) (end (overlay-end overlay)))
          (overlay-put overlay 'keymap (and ready cool-ai-edit-map))
          (overlay-put overlay 'face (unless ready 'cool-ai-card))
          ;; The line with the buttons goes above the line where it begins.
          (cool-ai-edit--mark
           edit (save-excursion (goto-char beg) (line-beginning-position)) nil
           'before-string (cool-ai-edit--head edit))
          (when (and (cool-ai-edit-new edit) (not (cool-ai-edit--same-p edit)))
            (cool-ai-edit--show edit beg end)))))))

(defun cool-ai-edit--mark (edit beg end &rest properties)
  "Put an overlay with PROPERTIES from BEG to END, by default BEG, for EDIT."
  (let ((mark (make-overlay beg (or end beg))))
    (cl-loop for (name value) on properties by #'cddr
             do (overlay-put mark name value))
    (unless (overlay-get mark 'priority) (overlay-put mark 'priority 60))
    (push mark (cool-ai-edit-marks edit))
    mark))

(defun cool-ai-edit--show (edit beg end)
  "Show what EDIT changes in the text from BEG to END."
  ;; Whole lines are compared, also if only a part of them is changed.
  (save-excursion
    (let* ((first (progn (goto-char beg) (line-beginning-position)))
           (last (progn (goto-char end)
                        (if (and (bolp) (> end beg)) end (line-end-position))))
           (new (concat (buffer-substring-no-properties first beg)
                        (cool-ai-edit-new edit)
                        (buffer-substring-no-properties end last)))
           (old (buffer-substring-no-properties first last))
           (mode major-mode)
           (columns tab-width))
      (seq-doseq (hunk (cool-ai-diff-make (cool-ai-edit--lines old)
                                          (cool-ai-edit--lines new) 0))
        (let* ((lines (append (cool-ai-get hunk :lines) nil))
               (pick (lambda (sign)
                       (cl-loop for line in lines
                                when (and (not (string-empty-p line))
                                          (eq (aref line 0) sign))
                                collect (substring line 1))))
               (gone (funcall pick ?-))
               (more (cool-ai-diff--fontify (funcall pick ?+) mode))
               (start (progn
                        (goto-char first)
                        ;; Without old lines it is about the line before.
                        (forward-line (- (cool-ai-get hunk :oldStart)
                                         (if gone 1 0)))
                        (point)))
               ;; Not to move by no lines, that goes to the start of the line.
               (stop (progn (when gone (forward-line (length gone)))
                            (point))))
          (when (= (length gone) (length more))
            (setq more
                  (cl-loop
                   for a in gone for b in more
                   for at = start
                   then (save-excursion (goto-char at) (forward-line) (point))
                   for (words . others) = (cool-ai-diff-words a b)
                   do (cool-ai-edit--mark-words edit at words)
                   collect (cool-ai-diff--merge b others))))
          (when gone
            (cool-ai-edit--mark edit start stop 'face 'cool-ai-removed))
          (when more
            (let* ((text (mapconcat
                          (lambda (line)
                            (let ((line (concat (string-replace
                                                 "\t" (make-string columns ?\s)
                                                 line)
                                                "\n")))
                              (add-face-text-property 0 (length line)
                                                      'cool-ai-added t line)
                              line))
                          more))
                   ;; At the end of the buffer there may be no line to go to.
                   (short (and (= stop (point-max))
                               (not (eq (char-before stop) ?\n))
                               (> stop (point-min)))))
              (cool-ai-edit--mark
               edit stop nil 'before-string
               (if short (concat "\n" (string-remove-suffix "\n" text))
                 text)))))))))

(defun cool-ai-edit--mark-words (edit at words)
  "Mark for EDIT what is gone from the line AT, as WORDS has it.
That is the first value of ‘cool-ai-diff-words’."
  (let ((pos 0))
    (while (< pos (length words))
      (let ((next (or (next-single-property-change pos 'face words)
                      (length words))))
        (when (eq (get-text-property pos 'face words) 'cool-ai-removed-word)
          (cool-ai-edit--mark edit (+ at pos) (+ at next)
                              'face 'cool-ai-removed-word 'priority 70))
        (setq pos next)))))

(defun cool-ai-edit--lines (text)
  "Return TEXT with a newline at the end."
  (if (string-suffix-p "\n" text) text (concat text "\n")))

(defun cool-ai-edit--forget (edit)
  "Take EDIT off the screen, and end its claude."
  (setq cool-ai-edits (delq edit cool-ai-edits))
  (when (cool-ai-edit-timer edit) (cancel-timer (cool-ai-edit-timer edit)))
  (mapc #'delete-overlay (cool-ai-edit-marks edit))
  (delete-overlay (cool-ai-edit-overlay edit))
  (when (cool-ai-edit-link edit)
    (cool-ai-link-close (cool-ai-edit-link edit) t)))

(defun cool-ai-edit--touched (overlay after &rest _)
  "Leave the change of OVERLAY alone when its text is AFTER changed."
  (when-let* ((after) ((not undo-in-progress))
              (edit (overlay-get overlay 'cool-ai-edit))
              ((memq edit cool-ai-edits)))
    (cool-ai-edit--forget edit)
    (message "You changed the text, so Claude leaves it alone")))

(defun cool-ai-edit-at-point (&optional gently)
  "Return the change around point, or the only one in this buffer.
Without one signal an error, or return nil if GENTLY is non-nil."
  (let ((here (seq-filter (lambda (edit)
                            (eq (overlay-buffer (cool-ai-edit-overlay edit))
                                (current-buffer)))
                          cool-ai-edits)))
    (or (seq-find (lambda (edit)
                    (let ((overlay (cool-ai-edit-overlay edit)))
                      (<= (save-excursion
                            (goto-char (overlay-start overlay))
                            (line-beginning-position))
                          (point) (overlay-end overlay))))
                  here)
        (and (length= here 1) (car here))
        (unless gently (user-error "Claude changes nothing here")))))

(defun cool-ai-edit-take ()
  "Take the change that Claude made here."
  (interactive)
  (let* ((edit (cool-ai-edit-at-point))
         (overlay (cool-ai-edit-overlay edit))
         (new (or (cool-ai-edit-new edit)
                  (user-error "There is nothing to take yet")))
         (beg (copy-marker (overlay-start overlay)))
         (end (copy-marker (overlay-end overlay) t))
         (undo-inhibit-record-point nil))
    (cool-ai-edit--forget edit)
    (undo-boundary)
    (cool-ai-edit-replace beg end new)
    (undo-boundary)
    (cool-ai-flash beg end)
    (set-marker beg nil)
    (set-marker end nil)))

(defun cool-ai-edit-replace (beg end text)
  "Put TEXT in place of what is from BEG to END.
Only what differs is touched, so that point and marks stay."
  (if (= beg end)
      (save-excursion (goto-char beg) (insert text))
    (let ((source (generate-new-buffer " *cool-ai edit*" t)))
      (unwind-protect
          (progn
            (with-current-buffer source (insert text))
            (save-restriction
              (narrow-to-region beg end)
              (replace-region-contents (point-min) (point-max) source 0.5)))
        (kill-buffer source)))))

(defun cool-ai-edit-leave ()
  "Leave the text here as it was."
  (interactive)
  (cool-ai-edit--forget (cool-ai-edit-at-point)))

(defun cool-ai-edit--done-p (edit)
  "Signal an error if Claude still works on EDIT, else return non-nil."
  (or (cool-ai-edit-new edit) (cool-ai-edit-error edit)
      (user-error "Claude is still writing")))

(defun cool-ai-edit-more (what)
  "Say WHAT is still to do with the change here."
  (interactive
   (progn (cool-ai-edit--done-p (cool-ai-edit-at-point))
          (list (read-string "And: " nil 'cool-ai-edit-history))))
  (let ((edit (cool-ai-edit-at-point)))
    (cool-ai-edit--done-p edit)
    (when (string-blank-p what) (user-error "Nothing to do"))
    (setf (cool-ai-edit-what edit) what)
    (cool-ai-edit--ask
     edit
     (if (cool-ai-link-live-p (cool-ai-edit-link edit))
         (concat "Not quite. Answer again with all of the text that belongs in \
place of the one between the tags, but this time: " what)
       (cool-ai-act--prompt edit what)))))

(defun cool-ai-edit-compare ()
  "Show the change here beside the text as it is, change by change."
  (interactive)
  (let* ((edit (cool-ai-edit-at-point))
         (overlay (cool-ai-edit-overlay edit))
         (new (or (cool-ai-edit-new edit)
                  (user-error "There is nothing to compare yet")))
         (mode major-mode)
         (make (lambda (name text)
                 (with-current-buffer (get-buffer-create name)
                   (let ((inhibit-read-only t))
                     (erase-buffer)
                     (insert text)
                     (delay-mode-hooks (funcall mode))
                     (font-lock-mode 1))
                   (current-buffer)))))
    (ediff-buffers
     (funcall make "*cool-ai as it is*"
              (buffer-substring-no-properties (overlay-start overlay)
                                              (overlay-end overlay)))
     (funcall make "*cool-ai as it would be*" new))))

(defun cool-ai-act--light (beg end)
  "Let the text from BEG to END light up, and return what does that."
  (let ((overlay (make-overlay beg end)))
    (overlay-put overlay 'face 'cool-ai-flash)
    (overlay-put overlay 'priority 100)
    overlay))

(defun cool-ai-edit (beg end what &optional label)
  "Have Claude do WHAT with the text from BEG to END.
That is the selected text, or else the definition or the paragraph
around point. On an empty line Claude writes something new there. The
change shows in place, where you can take it or leave it. LABEL is
what it is called there, by default WHAT."
  (interactive
   (pcase-let* ((`(,beg ,end ,name) (cool-ai-act--target))
                (light (cool-ai-act--light beg end)))
     (barf-if-buffer-read-only)
     (unwind-protect
         (list beg end
               (read-string (if (= beg end) "Write here: "
                              (format "Change %s: " name))
                            nil 'cool-ai-edit-history))
       (delete-overlay light))))
  (when (string-blank-p what) (user-error "Nothing to do"))
  (cool-ai-act--deselect)
  (goto-char beg)
  (cool-ai-edit-start beg end what label))

(defun cool-ai-act--deselect ()
  "Let go of the selected text."
  (deactivate-mark)
  (when (bound-and-true-p evil-local-mode)
    (when (eq (bound-and-true-p evil-state) 'visual)
      (evil-exit-visual-state))))

(defun cool-ai-document ()
  "Have Claude write the documentation of the code here.
That is the selected code, or the definition around point."
  (interactive)
  (pcase-let ((`(,beg ,end ,_) (cool-ai-act--target)))
    (when (= beg end) (user-error "There is no code here"))
    (cool-ai-edit beg end "Write the documentation that is missing here, as is \
usual for this language and in this file: a docstring or a comment before the \
definition. Correct documentation that is wrong. Leave the code as it is."
                  "documentation")))

;;;; In a session

(defun cool-ai-act--what ()
  "Return what the code here is called in a message."
  (cond ((use-region-p) "the selected code")
        ((cool-ai-emacs-defun) (format "`%s`" (cool-ai-emacs-defun)))
        (t "the code at point")))

(defun cool-ai-explain ()
  "Have Claude explain what is here, in a session.
That is the selected text, the definition around point, or whatever
this buffer shows."
  (interactive)
  (cool-ai-ask
   (if (or (use-region-p) (derived-mode-p 'prog-mode))
       (format "Explain %s: what it does, how, and what to watch out for. \
Don’t change anything." (cool-ai-act--what))
     (format "Explain what I’m looking at in the buffer %s. Don’t change \
anything." (buffer-name)))))

(defun cool-ai-fix ()
  "Have Claude fix what is wrong here, in a session.
That is what this buffer shows if it is the output of a command or a
backtrace. Otherwise it is the errors that are marked in the buffer,
or whatever is wrong with the code at point."
  (interactive)
  (cool-ai-ask
   (cond
    ((derived-mode-p 'compilation-mode 'comint-mode)
     (format "Fix what went wrong here. This is the end of the output in %s:\
\n\n```\n%s\n```" (buffer-name) (cool-ai-act--tail 6000)))
    ((derived-mode-p 'backtrace-mode 'debugger-mode)
     (format "Find out why this error happened, and fix it:\n\n```\n%s\n```"
             (cool-ai-emacs-cut (buffer-substring-no-properties
                                 (point-min) (point-max))
                                6000)))
    ((cool-ai-emacs-problems)
     (format "Fix the problems in this buffer:\n\n%s"
             (cool-ai-emacs--format-problems (cool-ai-emacs-problems) 30)))
    (t (format "Something is wrong with %s. Find out what, and fix it."
               (cool-ai-act--what))))))

(defun cool-ai-act--tail (limit)
  "Return the last LIMIT characters of this buffer, from a whole line on."
  (save-excursion
    (goto-char (max (point-min) (- (point-max) limit)))
    (unless (bolp) (forward-line))
    (string-trim (buffer-substring-no-properties (point) (point-max)))))

(defun cool-ai-test ()
  "Have Claude write tests for the code here, in a session."
  (interactive)
  (cool-ai-ask (format "Write tests for %s, the way this project has its \
tests, and run them." (cool-ai-act--what))))

(defun cool-ai-review ()
  "Have Claude look for mistakes in what isn’t committed yet, in a session.
With text selected it looks at that instead."
  (interactive)
  (cool-ai-ask
   (if (use-region-p)
       "Review the selected code. Tell me what is wrong with it, the worst \
first, each with its line. Don’t change anything yet."
     "Review the changes in this project that aren’t committed yet. Tell me \
what is wrong with them, the worst first, each with file and line. Don’t \
change anything yet.")))

(defun cool-ai-do ()
  "Choose what Claude shall do with what is here.
In a session that is the menu with all commands."
  (interactive)
  (if cool-ai-this-session (cool-ai-commands) (cool-ai-act--choose)))

(defun cool-ai-act-choices ()
  "Return what Claude can do with what is at point, as for ‘cool-ai-pick’.
The value of each choice is a command."
  (let ((region (use-region-p)) (code (derived-mode-p 'prog-mode)))
    `(("Ask about it" cool-ai-ask "in a session, which sees where I am"
       nil ?a)
      ,@(unless buffer-read-only
          `(("Change it" cool-ai-edit
             ,(if region "the selected text, as I say"
                "what is at point, as I say")
             nil ?e)))
      ("Explain it" cool-ai-explain "what it does, and how" nil ?x)
      ("Fix it" cool-ai-fix "the errors in this buffer, or what is wrong here"
       nil ?f)
      ,@(when (and code (not buffer-read-only))
          '(("Document it" cool-ai-document "write a docstring or a comment"
             nil ?d)
            ("Test it" cool-ai-test "write tests, and run them" nil ?t)))
      ("Review it" cool-ai-review
       ,(if region "look for mistakes in it"
          "look for mistakes in what isn’t committed")
       nil ?v)
      ("Commit" cool-ai-commit "write the message for a commit" nil ?m)
      ("New session" cool-ai "start one here" nil ?n))))

(defun cool-ai-act--choose ()
  "Choose what Claude shall do with what is at point."
  (when-let* ((command
               (cool-ai-pick
                (format "What shall Claude do with %s?"
                        (if (use-region-p)
                            (cool-ai-plural (count-lines (region-beginning)
                                                         (region-end))
                                            "selected line")
                          (or (and (derived-mode-p 'prog-mode)
                                   (cool-ai-emacs-defun))
                              (buffer-name))))
                (cool-ai-act-choices))))
    (call-interactively command)))

;;;; Commits

(defconst cool-ai-act--commit-system
  "You write the messages of commits. You get the changes, and the subjects of \
the commits before. Answer with the message and nothing else: no fence, no \
quotes. The first line says what the commit does, in at most 72 characters and \
in the style of the commits before. If there is more to say, an empty line \
follows, and then why it was done and what else is worth knowing, with lines \
of at most 72 characters. Small changes need the first line alone."
  "What Claude is told to write the message of a commit.")

(defun cool-ai-act--git (&rest arguments)
  "Return what git says to ARGUMENTS, or nil if it fails."
  (with-temp-buffer
    (when (eq 0 (apply #'process-file "git" nil '(t nil) nil arguments))
      (buffer-string))))

(defun cool-ai-act--diff (&rest arguments)
  "Return what changed, as git tells that to ARGUMENTS, or nil if it fails."
  ;; Some people let another program show what changed.
  (apply #'cool-ai-act--git "diff" "--no-ext-diff" "--no-color" arguments))

(defun cool-ai-act--commit-buffer-p ()
  "Return non-nil if this buffer is for the message of a commit."
  (or (derived-mode-p 'log-edit-mode 'git-commit-mode)
      (bound-and-true-p git-commit-mode)
      (and buffer-file-name
           (equal (file-name-nondirectory buffer-file-name)
                  "COMMIT_EDITMSG"))))

(defun cool-ai-commit ()
  "Have Claude write the message for a commit.
In a buffer for such a message it goes there. Otherwise you see it
first, and \\`C-c C-c' commits what is staged, or all changes if
nothing is."
  (interactive)
  (let* ((here (and (cool-ai-act--commit-buffer-p) (point-marker)))
         (root (expand-file-name
                (or (locate-dominating-file default-directory ".git")
                    (user-error "This is no Git repository"))))
         (default-directory root)
         (files (and here (derived-mode-p 'log-edit-mode)
                     (ignore-errors (log-edit-files))))
         (staged (cool-ai-act--git "diff" "--cached" "--stat"))
         (all (or files (string-empty-p (or staged ""))))
         (diff (cond ((not all) (cool-ai-act--diff "--cached"))
                     ((apply #'cool-ai-act--diff "HEAD" "--" files))
                     ;; That fails as long as there is no commit at all.
                     (t (apply #'cool-ai-act--diff "--cached" "--" files)))))
    (when (string-empty-p (or diff ""))
      (user-error "Nothing has changed that Git knows of"))
    (message "Claude writes the message…")
    (cool-ai-link-ask
     (concat "The commits before:\n"
             (or (cool-ai-act--git "log" "-12" "--format=%s") "none")
             "\nThe changes:\n" (cool-ai-emacs-cut diff 60000))
     (lambda (answer error)
       (cond
        (error (message "cool-ai: %s" error))
        ((null here) (cool-ai-act--commit root (string-trim answer) all))
        ((buffer-live-p (marker-buffer here))
         (with-current-buffer (marker-buffer here)
           (save-excursion
             (goto-char here)
             (insert (string-trim answer) "\n")
             (cool-ai-flash here (point))))
         (message "There it is"))))
     :model cool-ai-act-model :effort cool-ai-act-effort
     :system cool-ai-act--commit-system)))

(defun cool-ai-act--commit (root message all &optional refused)
  "Let the user look at MESSAGE, then commit in the directory ROOT.
ALL is non-nil to commit all changes, not only those staged. REFUSED
is what Git said if it didn’t want to before."
  (cool-ai-text-edit
   "commit" message #'text-mode
   (cond (refused (concat "Git refused: "
                          (string-replace "%" "%%"
                                          (cool-ai-one-line refused 90))))
         (all "Commit all changes")
         (t "Commit what is staged"))
   (lambda (text)
     (when (string-blank-p text) (user-error "The message is empty"))
     (cool-ai-act--commit-now root text all))
   "Commit"))

(defun cool-ai-act--commit-now (root message all)
  "Commit in the directory ROOT, with MESSAGE.
ALL is as for ‘cool-ai-act--commit’, which gets the message back if Git
refuses, so that it isn’t lost."
  (let* ((default-directory root)
         (buffer (generate-new-buffer " *cool-ai git*" t))
         (process
          (make-process
           :name "cool-ai-git" :buffer buffer :noquery t :connection-type 'pipe
           :file-handler t
           :command `("git" "commit" "--file=-" ,@(when all '("--all")))
           :sentinel
           (lambda (process _event)
             (when (and (not (process-live-p process)) (buffer-live-p buffer))
               (let ((text (string-trim (with-current-buffer buffer
                                          (buffer-string)))))
                 (kill-buffer buffer)
                 (if (eql 0 (process-exit-status process))
                     (progn (message "%s" text)
                            (cool-ai-act--committed root))
                   (cool-ai-act--commit root message all text)
                   (message "%s" text))))))))
    ;; What runs before a commit may take its time.
    (message "Git commits…")
    (process-send-string process message)
    (process-send-eof process)))

(defun cool-ai-act--committed (root)
  "Have the buffers of files in ROOT notice that there is a new commit."
  (when (fboundp 'vc-refresh-state)
    (dolist (buffer (buffer-list))
      (when-let* ((file (buffer-file-name buffer))
                  ((file-in-directory-p file root)))
        (with-current-buffer buffer (vc-refresh-state))))))

(provide 'cool-ai-act)
;;; cool-ai-act.el ends here
