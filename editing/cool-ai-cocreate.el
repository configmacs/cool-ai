;;; cool-ai-cocreate.el --- Claude writes along  -*- lexical-binding: t; -*-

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

;; Cocreate: Claude writes along.
;;
;; With ‘cool-ai-cocreate-mode’ on, or ‘cool-ai-global-cocreate-mode’ for all
;; buffers with code or text, Claude suggests how to go on whenever you pause.
;; The suggestion shows in gray after point:
;;
;;   TAB          takes it
;;   M-f, C-right takes a word
;;   C-e, end     takes a line
;;   M-n, M-p     shows another one, or the one before
;;   C-g          sends it away
;;
;; Typing on goes along with it, as long as you type what it says. After you
;; changed something in the middle of the text, Claude looks for what has to
;; follow from that elsewhere, and TAB goes there and then takes it.
;;
;; ‘cool-ai-cocreate’ asks for a suggestion right now, also without the mode.
;;
;; One claude runs for this, with a quick model and without any tools. What it
;; sees is the text around point, what you changed last, and the problems that
;; are marked nearby. Buffers that are private never go there, see
;; ‘cool-ai-emacs-private’.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cool-ai-claude)
(require 'cool-ai-look)
(require 'cool-ai-emacs)
(require 'cool-ai-act)

(defvar corfu--frame)
(defvar company-candidates)
(defvar evil-state)

(defgroup cool-ai-cocreate nil
  "Claude writes along."
  :group 'cool-ai)

(defun cool-ai-cocreate--set (option value)
  "Set OPTION to VALUE, and let the claude that writes along start anew."
  (set-default-toplevel-value option value)
  (cool-ai-cocreate--rest t))

(defcustom cool-ai-cocreate-model "haiku"
  "The model that suggests how to go on. The quicker, the better."
  :type 'string
  :initialize #'custom-initialize-default
  :set #'cool-ai-cocreate--set)

(defcustom cool-ai-cocreate-delay 0.4
  "How many seconds you have to pause until Claude suggests something."
  :type 'number)

(defcustom cool-ai-cocreate-lines '(60 . 20)
  "How many lines before and after point Claude sees.
More of them make better suggestions, for more tokens each time."
  :type '(cons natnum natnum))

(defcustom cool-ai-cocreate-max-lines 12
  "How many lines a suggestion has at most."
  :type 'natnum)

(defcustom cool-ai-cocreate-follow t
  "If non-nil, also suggest what follows from a change, elsewhere."
  :type 'boolean)

(defcustom cool-ai-cocreate-instructions nil
  "What else to tell Claude about how it should write along, or nil."
  :type '(choice (const :tag "Nothing" nil) (string :tag "This"))
  :initialize #'custom-initialize-default
  :set #'cool-ai-cocreate--set)

(defcustom cool-ai-cocreate-modes '(prog-mode text-mode conf-mode)
  "Modes ‘cool-ai-global-cocreate-mode’ is for, and those derived from them."
  :type '(repeat symbol))

(defcustom cool-ai-cocreate-rest 600
  "After how many seconds without a suggestion its claude ends.
It starts again by itself."
  :type 'natnum)

;;;; The claude that writes along

(defconst cool-ai-cocreate--system
  "You write along with somebody who edits a text in Emacs. You get the text \
around the cursor, which is marked with <|cursor|>, and what was changed last. \
Answer with exactly what is to be inserted at the cursor: the rest of the \
line, or the few lines that clearly come next. Begin right at the cursor and \
don’t repeat what is before or after it. Write as the text is written: its \
names, its indentation, its language. If a comment or a name says what comes \
next, write that. Give no explanation and no code fence. If nothing sensible \
can come there, answer <|none|>."
  "What Claude is told to write along.")

(defconst cool-ai-cocreate--system-follow
  "You help somebody who edits a text in Emacs. You get the lines of the text \
with their numbers, and what was changed last. Find out whether another place \
now has to change because of that: a name that is used elsewhere, a call that \
lacks an argument, a sentence that isn’t true any more. If so, answer with \
the first such place, as

<edit from=\"12\" to=\"13\">
the lines that belong there instead, without numbers
</edit>

and with nothing else. Leave alone what doesn’t follow from what was \
changed. If there is no such place, answer <|none|>."
  "What Claude is told to look for what follows from a change.")

(defvar cool-ai-cocreate--links nil
  "The claudes that write along, as (KIND LINK STATE NEXT USED).
KIND is write or follow. STATE is ready, busy, stopping, or clearing.
NEXT is nil, or (ASK . DONE) for what waits: ASK asks that, and DONE
is what was given to ‘cool-ai-cocreate--ask’. USED is when it was used.")

(defvar cool-ai-cocreate--rest-timer nil
  "The timer that ends the claudes that nobody uses.")

(defun cool-ai-cocreate--start (kind)
  "Start a claude for KIND, and return its entry."
  (let* ((entry (list kind nil 'ready nil (float-time)))
         (system (if (eq kind 'follow) cool-ai-cocreate--system-follow
                   (concat cool-ai-cocreate--system
                           (when cool-ai-cocreate-instructions
                             (concat "\n\n" cool-ai-cocreate-instructions))))))
    (setf (nth 1 entry)
          (cool-ai-link-start
           :directory temporary-file-directory
           :handler #'ignore
           ;; Thinking first would take too long.
           :environment '("MAX_THINKING_TOKENS=0")
           :arguments `(,@cool-ai-link-plain-arguments
                        "--tools" "" "--model" ,cool-ai-cocreate-model
                        "--effort" "low" "--system-prompt" ,system)))
    (setf (alist-get kind cool-ai-cocreate--links) (cdr entry))
    (unless cool-ai-cocreate--rest-timer
      (setq cool-ai-cocreate--rest-timer
            (run-at-time 60 60 #'cool-ai-cocreate--rest)))
    (assq kind cool-ai-cocreate--links)))

(defun cool-ai-cocreate--rest (&optional now)
  "End the claudes that nobody used for some time, or NOW all of them."
  (dolist (entry (copy-sequence cool-ai-cocreate--links))
    (when (or now (not (cool-ai-link-live-p (nth 1 entry)))
              (> (- (float-time) (nth 4 entry)) cool-ai-cocreate-rest))
      (cool-ai-cocreate--stop entry)
      (cool-ai-link-close (nth 1 entry) t)
      (setq cool-ai-cocreate--links (delq entry cool-ai-cocreate--links))))
  (when (and (null cool-ai-cocreate--links) cool-ai-cocreate--rest-timer)
    (cancel-timer cool-ai-cocreate--rest-timer)
    (setq cool-ai-cocreate--rest-timer nil)))

(defun cool-ai-cocreate--ask (kind prompt on-text done)
  "Ask the claude for KIND the PROMPT.
ON-TEXT is called with the answer so far, and DONE with the answer
and an error or nil. What was asked before is given up, and its DONE
gets nil for both."
  (let ((entry (assq kind cool-ai-cocreate--links)))
    (unless (and entry (cool-ai-link-live-p (nth 1 entry)))
      (setq cool-ai-cocreate--links (delq entry cool-ai-cocreate--links)
            entry (cool-ai-cocreate--start kind)))
    (setf (nth 4 entry) (float-time))
    (cool-ai-cocreate--stop entry)
    (let ((ask (lambda ()
                 (setf (nth 2 entry) 'busy)
                 (cool-ai-link-ask
                  prompt
                  (lambda (answer error)
                    (let ((stopped (eq (nth 2 entry) 'stopping)))
                      (cool-ai-cocreate--clear entry)
                      (if stopped (funcall done nil nil)
                        (funcall done answer error))))
                  :link (nth 1 entry) :on-text on-text))))
      (if (eq (nth 2 entry) 'ready) (funcall ask)
        (setf (nth 3 entry) (cons ask done))))))

(defun cool-ai-cocreate--clear (entry)
  "Let the claude of ENTRY forget what was said, then ask it what waits."
  (setf (nth 2 entry) 'clearing)
  (if (not (cool-ai-link-live-p (nth 1 entry))) (cool-ai-cocreate--stop entry)
    (cool-ai-link-ask "/clear"
                      (lambda (&rest _)
                        (setf (nth 2 entry) 'ready)
                        (if (not (cool-ai-link-live-p (nth 1 entry)))
                            (cool-ai-cocreate--stop entry)
                          (when-let* ((next (nth 3 entry)))
                            (setf (nth 3 entry) nil)
                            (funcall (car next)))))
                      :link (nth 1 entry))))

(defun cool-ai-cocreate--stop (entry)
  "Give up what the claude of ENTRY thinks about, and what waits for it."
  (when-let* ((next (nth 3 entry)))
    (setf (nth 3 entry) nil)
    (funcall (cdr next) nil nil))
  (when (eq (nth 2 entry) 'busy)
    (setf (nth 2 entry) 'stopping)
    (when (cool-ai-link-live-p (nth 1 entry))
      (cool-ai-link-interrupt (nth 1 entry)))))

(defun cool-ai-cocreate--give-up ()
  "Stop the claudes that still think about something."
  (mapc #'cool-ai-cocreate--stop cool-ai-cocreate--links))

(defvar cool-ai-cocreate--failed nil
  "When Claude couldn’t write along, or nil if it could the last time.")

(defun cool-ai-cocreate--fail (error)
  "Say that Claude can’t write along because of ERROR.
By itself it only tries again after some minutes."
  (setq cool-ai-cocreate--failed (float-time))
  (message "Claude can’t write along: %s" (cool-ai-one-line error 200)))

;;;; What it is asked

(defvar-local cool-ai-cocreate--changes nil
  "What was changed last in this buffer, the latest first.
Each entry is (BEG END OLD), with markers around the lines that are
there now, in place of OLD. No two of them touch each other.")

(defvar-local cool-ai-cocreate--changing nil
  "What is about to change, as (FROM REST OLD ENTRIES).
FROM is where the lines begin, and REST how much is behind them. OLD
is what was there before all the changes in ENTRIES, or nil if that
is too long.")

(defconst cool-ai-cocreate--most-changes 6
  "How many changes are remembered.")

(defun cool-ai-cocreate--before-change (beg end)
  "Remember the lines from BEG to END before they change."
  (let* ((from (save-excursion (goto-char beg) (pos-bol)))
         (to (save-excursion (goto-char end) (pos-eol)))
         ;; Changes in the same lines are one.
         (entries (sort (seq-filter
                         (lambda (entry) (and (<= (car entry) to)
                                              (<= from (nth 1 entry))))
                         cool-ai-cocreate--changes)
                        :key (lambda (entry) (marker-position (car entry))))))
    (when entries
      (setq from (min from (caar entries))
            to (max to (nth 1 (car (last entries))))))
    (setq cool-ai-cocreate--changing
          (list from (- (point-max) to)
                (when (< (- to from) 4000)
                  (let ((pos from) (parts nil))
                    (pcase-dolist (`(,beg ,end ,old) entries)
                      (push (buffer-substring-no-properties pos beg) parts)
                      (push old parts)
                      (setq pos end))
                    (push (buffer-substring-no-properties pos to) parts)
                    (apply #'concat (nreverse parts))))
                entries))))

(defun cool-ai-cocreate--after-change (&rest _)
  "Remember what was changed."
  (pcase cool-ai-cocreate--changing
    (`(,from ,rest ,old ,entries)
     (let ((all (append
                 (when old
                   (list (list (copy-marker from)
                               (copy-marker (- (point-max) rest) t) old)))
                 (seq-difference cool-ai-cocreate--changes entries #'eq))))
       (setq cool-ai-cocreate--changes
             (seq-take all cool-ai-cocreate--most-changes))
       (pcase-dolist (`(,beg ,end ,_)
                      (append entries
                              (seq-drop all cool-ai-cocreate--most-changes)))
         (set-marker beg nil)
         (set-marker end nil)))))
  (setq cool-ai-cocreate--changing nil))

(defun cool-ai-cocreate--changes-text ()
  "Return what was changed last, for a prompt."
  (let ((changes
         (delq nil
               (mapcar
                (pcase-lambda (`(,beg ,end ,old))
                  (let ((new (buffer-substring-no-properties beg end)))
                    (unless (or (equal old new)
                                (> (+ (length old) (length new)) 3000))
                      (format "Line %d, before:\n%s\nnow:\n%s\n"
                              (line-number-at-pos beg t) old new))))
                cool-ai-cocreate--changes))))
    (if (null changes) ""
      (concat "<changed-last>\n" (string-join changes "\n")
              "</changed-last>\n"))))

(defun cool-ai-cocreate--file ()
  "Return a line that says what file this is, for a prompt."
  (format "File: %s (%s)\n"
          (if buffer-file-name
              (let ((root (locate-dominating-file buffer-file-name ".git")))
                (file-relative-name buffer-file-name
                                    (or root default-directory)))
            (buffer-name))
          (string-remove-suffix "-mode" (symbol-name major-mode))))

(defun cool-ai-cocreate--head (beg)
  "Return the first lines of this buffer if they are all before BEG.
They say what else there is, like what is imported."
  (save-excursion
    (goto-char (point-min))
    (forward-line 30)
    (if (< (point) beg)
        (concat "<start>\n"
                (buffer-substring-no-properties (point-min) (point))
                "</start>\n")
      "")))

(defun cool-ai-cocreate--prompt (not-these)
  "Return the prompt for what comes at point, but NOT-THESE, strings."
  (let ((beg (save-excursion
               (forward-line (- (car cool-ai-cocreate-lines))) (point)))
        (end (save-excursion
               (forward-line (cdr cool-ai-cocreate-lines)) (point)))
        (problems (seq-filter
                   (lambda (problem)
                     (< (abs (- (car problem) (line-number-at-pos nil t))) 15))
                   (cool-ai-emacs-problems))))
    (concat (cool-ai-cocreate--file)
            (cool-ai-cocreate--head beg)
            (cool-ai-cocreate--changes-text)
            (when problems
              (concat "<problems>\n"
                      (cool-ai-emacs--format-problems problems 5)
                      "</problems>\n"))
            (when not-these
              (concat "<not-these>\n" (string-join not-these "\n---\n")
                      "\n</not-these>\n"))
            "<text>\n" (buffer-substring-no-properties beg (point))
            "<|cursor|>" (buffer-substring-no-properties (point) end)
            "\n</text>")))

(defun cool-ai-cocreate--balanced-p (text)
  "Return non-nil if TEXT closes as many brackets and quotes as it opens."
  (cl-flet ((count (chars)
              (cl-count-if (lambda (char) (memq char chars)) text)))
    (and (= (count '(?\( ?\[ ?\{)) (count '(?\) ?\] ?\})))
         (cl-evenp (count '(?\"))))))

(defun cool-ai-cocreate--clean (text)
  "Return the suggestion in TEXT, an answer, for point, or nil."
  (let ((line (buffer-substring-no-properties
               (line-beginning-position) (point)))
        (rest (buffer-substring-no-properties (point) (line-end-position))))
    (when (string-match "\\`[ \t\n]*```[^\n]*\n" text)
      (setq text (substring text (match-end 0))
            text (replace-regexp-in-string "\n?```[ \t\n]*\\'" "" text)))
    (setq text (string-remove-prefix "<|cursor|>" text)
          text (string-trim-right text))
    ;; What is before point shouldn’t come again, but often does.
    (cond ((and (not (string-blank-p line)) (string-prefix-p line text))
           (setq text (substring text (length line))))
          ((and (not (string-blank-p line))
                (string-prefix-p (string-trim-left line) text))
           (setq text (substring text (length (string-trim-left line)))))
          ((and (string-blank-p line) (string-prefix-p line text))
           (setq text (substring text (length line)))))
    ;; Nor what is after it. But a bracket at the end may be its own.
    (unless (string-blank-p rest)
      (let ((less (string-remove-suffix (string-trim-right rest) text)))
        (unless (and (cool-ai-cocreate--balanced-p text)
                     (not (cool-ai-cocreate--balanced-p less)))
          (setq text less))))
    (let ((lines (split-string text "\n"))
          (after (save-excursion
                   (forward-line)
                   (while (and (looking-at-p "[ \t]*$") (not (eobp)))
                     (forward-line))
                   (buffer-substring-no-properties
                    (point) (line-end-position)))))
      (when-let* (((cdr lines)) ((not (string-blank-p after)))
                  (at (seq-position (cdr lines) after)))
        (setq lines (seq-take lines (1+ at))))
      (setq text (string-trim-right
                  (string-join (seq-take lines cool-ai-cocreate-max-lines)
                               "\n"))))
    ;; It may have come only in part yet, and some languages have a <| too.
    (unless (or (string-blank-p text)
                (string-match-p (rx "<|" (or (seq (or "none" "cursor") "|>")
                                             (seq (* (any "a-z")) (? "|") eos)))
                                text))
      text)))

;;;; The suggestion at point

(defvar-local cool-ai-cocreate--ghost nil
  "The overlay that shows the suggestion, or nil.")

(defvar-local cool-ai-cocreate--choices nil
  "The suggestions for point so far, the one that shows is the first.")

(defvar-local cool-ai-cocreate--place nil
  "Where, and at which state of the text, the suggestions are for.")

(defvar-local cool-ai-cocreate--follow nil
  "The change that Claude suggests elsewhere in this buffer, or nil.
That is a list (EDIT HINT), a ‘cool-ai-edit’ and the overlay at point
that tells of it.")

(defvar-local cool-ai-cocreate--waiting nil
  "Non-nil as long as Claude thinks about this buffer.")

(defvar cool-ai-cocreate--timer nil
  "The timer for the next suggestion.")

(defvar cool-ai-cocreate-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'cool-ai-cocreate-take)
    (define-key map (kbd "<tab>") #'cool-ai-cocreate-take)
    (define-key map (kbd "M-f") #'cool-ai-cocreate-take-word)
    (define-key map (kbd "C-<right>") #'cool-ai-cocreate-take-word)
    (define-key map (kbd "C-e") #'cool-ai-cocreate-take-line)
    (define-key map (kbd "<end>") #'cool-ai-cocreate-take-line)
    (define-key map (kbd "M-n") #'cool-ai-cocreate-next)
    (define-key map (kbd "M-p") #'cool-ai-cocreate-previous)
    (define-key map (kbd "C-g") #'cool-ai-cocreate-dismiss)
    map)
  "Keys while a suggestion of Claude shows.")

(defconst cool-ai-cocreate--own-commands
  '( cool-ai-cocreate cool-ai-cocreate-take cool-ai-cocreate-take-word
     cool-ai-cocreate-take-line cool-ai-cocreate-next cool-ai-cocreate-previous
     cool-ai-cocreate-dismiss)
  "The commands that look after the suggestion themselves.")

(defun cool-ai-cocreate--here ()
  "Return what tells whether a suggestion still fits point."
  (list (point) (buffer-chars-modified-tick)))

(defun cool-ai-cocreate--show (text)
  "Show TEXT at point as what Claude suggests."
  (let* ((overlay (or cool-ai-cocreate--ghost
                      ;; With this, its keys count although it is empty.
                      (make-overlay (point) (point) nil nil t)))
         (ghost (propertize (string-replace
                             "\t" (make-string tab-width ?\s) text)
                            'face 'cool-ai-ghost)))
    ;; The cursor stays before the suggestion.
    (put-text-property 0 1 'cursor t ghost)
    (move-overlay overlay (point) (point) (current-buffer))
    (overlay-put overlay 'after-string ghost)
    (overlay-put overlay 'keymap cool-ai-cocreate-map)
    (overlay-put overlay 'priority 1000)
    (overlay-put overlay 'window (selected-window))
    (setq cool-ai-cocreate--ghost overlay
          cool-ai-cocreate--place (cool-ai-cocreate--here))))

(defun cool-ai-cocreate--hide ()
  "Take the suggestion off the screen."
  (when cool-ai-cocreate--ghost
    (delete-overlay cool-ai-cocreate--ghost)
    (setq cool-ai-cocreate--ghost nil))
  (setq cool-ai-cocreate--choices nil
        cool-ai-cocreate--place nil))

(defun cool-ai-cocreate--text ()
  "Return the suggestion that shows, or signal an error."
  (or (and cool-ai-cocreate--ghost (car cool-ai-cocreate--choices))
      (user-error "Claude suggests nothing here")))

(defun cool-ai-cocreate--popup-p ()
  "Return non-nil if a list to complete from shows."
  (or (bound-and-true-p completion-in-region-mode)
      (bound-and-true-p company-candidates)
      (and (bound-and-true-p corfu--frame)
           (frame-live-p corfu--frame) (frame-visible-p corfu--frame))))

(defun cool-ai-cocreate--fits-p ()
  "Return non-nil if a suggestion may come at point by itself."
  (and (not buffer-read-only) (not (minibufferp)) (not (use-region-p))
       (not (bound-and-true-p isearch-mode))
       (not executing-kbd-macro) (not defining-kbd-macro)
       (not (cool-ai-cocreate--popup-p))
       (or (not (bound-and-true-p evil-local-mode))
           (memq evil-state '(insert emacs)))
       ;; In the middle of a line it would be in the way.
       (looking-at-p "[])}>\"'`;,. \t]*$")))

(defun cool-ai-cocreate--request (&optional why)
  "Ask Claude how to go on at point, and show it when it comes.
WHY is asked if the user wants to know, or more if it shall be
something else than what showed. Then they are told if nothing comes."
  (let ((buffer (current-buffer))
        (place (cool-ai-cocreate--here))
        (before (and (eq why 'more) cool-ai-cocreate--choices)))
    (setq cool-ai-cocreate--waiting place)
    (force-mode-line-update)
    (cool-ai-cocreate--ask
     'write (cool-ai-cocreate--prompt before)
     (lambda (text)
       (cool-ai-cocreate--arrive buffer place text before nil))
     (lambda (text error)
       (cool-ai-cocreate--arrive buffer place text before t)
       (cond (error (cool-ai-cocreate--fail error))
             (text (setq cool-ai-cocreate--failed nil)
                   (when why
                     (cool-ai-cocreate--tell buffer place before))))))))

(defun cool-ai-cocreate--tell (buffer place before)
  "Tell the user whether a suggestion came for PLACE in BUFFER.
BEFORE are the ones that were there already."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (equal place (cool-ai-cocreate--here))
        (message (cond ((and cool-ai-cocreate--ghost
                             (not (equal cool-ai-cocreate--choices before)))
                        "TAB takes it, M-f takes a word, C-g sends it away")
                       (before "Claude has no other idea")
                       (t "Claude suggests nothing here")))))))

(defun cool-ai-cocreate--arrive (buffer place text before done)
  "Show TEXT, an answer for PLACE in BUFFER, after the suggestions BEFORE.
DONE is non-nil when that is all of it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when done
        (when (equal cool-ai-cocreate--waiting place)
          (setq cool-ai-cocreate--waiting nil))
        (force-mode-line-update))
      (when-let* (((eq buffer (window-buffer (selected-window))))
                  (suggestion (cool-ai-cocreate--rest-of place text)))
        (unless (or (cool-ai-cocreate--popup-p)
                    ;; As long as it comes, it may become one of those.
                    (if done (member suggestion before)
                      (seq-some (lambda (old) (string-prefix-p suggestion old))
                                before)))
          (setq cool-ai-cocreate--choices (cons suggestion before))
          (cool-ai-cocreate--show suggestion))))))

(defun cool-ai-cocreate--rest-of (place text)
  "Return what of TEXT, an answer for PLACE, is still to come at point.
That is nil if something else was typed meanwhile."
  (when text
    (pcase-let ((`(,position ,tick) place))
      (if (equal place (cool-ai-cocreate--here)) (cool-ai-cocreate--clean text)
        (when (and (< position (point)) (< tick (buffer-chars-modified-tick)))
          (let ((typed (buffer-substring-no-properties position (point)))
                (all (save-excursion (goto-char position)
                                     (cool-ai-cocreate--clean text))))
            (when (and all (string-prefix-p typed all)
                       (length> all (length typed)))
              (substring all (length typed)))))))))

(defun cool-ai-cocreate--insert (text)
  "Insert TEXT, a part of the suggestion, and keep the rest of it."
  (let ((rest (substring (cool-ai-cocreate--text) (length text))))
    (cool-ai-cocreate--hide)
    (undo-boundary)
    (insert text)
    (undo-boundary)
    (if (string-empty-p rest)
        ;; Maybe it is clear what comes after that, too.
        (when (bound-and-true-p cool-ai-cocreate-mode)
          (cool-ai-cocreate--later))
      (setq cool-ai-cocreate--choices (list rest))
      (cool-ai-cocreate--show rest))))

(defun cool-ai-cocreate-take ()
  "Take all of what Claude suggests here."
  (interactive)
  (if cool-ai-cocreate--follow (cool-ai-cocreate--follow-on)
    (cool-ai-cocreate--insert (cool-ai-cocreate--text))))

(defun cool-ai-cocreate-take-word ()
  "Take the next word of what Claude suggests here."
  (interactive)
  (let ((text (cool-ai-cocreate--text)))
    (string-match (rx bos (* (any " \t\n"))
                      (or (+ (any alnum ?_)) (+ (not (any alnum ?_ " \t\n")))
                          eos))
                  text)
    (cool-ai-cocreate--insert (match-string 0 text))))

(defun cool-ai-cocreate-take-line ()
  "Take the next line of what Claude suggests here."
  (interactive)
  (let ((text (cool-ai-cocreate--text)))
    (string-match "\\`\n*[^\n]*" text)
    (cool-ai-cocreate--insert (match-string 0 text))))

(defun cool-ai-cocreate-next ()
  "Show another suggestion of Claude."
  (interactive)
  (cool-ai-cocreate--text)
  (message "Something else…")
  (cool-ai-cocreate--request 'more))

(defun cool-ai-cocreate-previous ()
  "Show the suggestion before the one that shows."
  (interactive)
  (cool-ai-cocreate--text)
  (unless (cdr cool-ai-cocreate--choices)
    (user-error "There is no other one"))
  (setq cool-ai-cocreate--choices
        (append (cdr cool-ai-cocreate--choices)
                (list (car cool-ai-cocreate--choices))))
  (cool-ai-cocreate--show (car cool-ai-cocreate--choices)))

(defun cool-ai-cocreate-dismiss ()
  "Send the suggestion of Claude away."
  (interactive)
  (cool-ai-cocreate--hide)
  (cool-ai-cocreate--forget-follow)
  (cool-ai-cocreate--give-up))

(defun cool-ai-cocreate ()
  "Have Claude suggest right now how to go on at point.
\\`TAB' takes it, \\`M-f' a word of it, and \\`C-g' sends it away. With
‘cool-ai-cocreate-mode’ this happens by itself."
  (interactive)
  (barf-if-buffer-read-only)
  (when (cool-ai-emacs-private-p (current-buffer))
    (user-error "This is private, see ‘cool-ai-emacs-private’"))
  (cool-ai-look-setup)
  (cool-ai-cocreate--hide)
  (cool-ai-cocreate--forget-follow)
  ;; Without the mode, it has to be looked after for this once.
  (cool-ai-cocreate--look-after)
  (message "Claude thinks…")
  (cool-ai-cocreate--request 'asked))

(defun cool-ai-cocreate--look-after ()
  "Have the suggestion in this buffer go when it doesn’t fit any more."
  (add-hook 'post-command-hook #'cool-ai-cocreate--after-command 90 t)
  (add-hook 'change-major-mode-hook #'cool-ai-cocreate--quit nil t))

(defun cool-ai-cocreate--leave-alone ()
  "Undo what ‘cool-ai-cocreate--look-after’ did."
  (remove-hook 'post-command-hook #'cool-ai-cocreate--after-command t)
  (remove-hook 'change-major-mode-hook #'cool-ai-cocreate--quit t))

(defun cool-ai-cocreate--quit ()
  "Take all that Claude suggests in this buffer off the screen."
  (cool-ai-cocreate--hide)
  (cool-ai-cocreate--forget-follow)
  (setq cool-ai-cocreate--waiting nil))

;;;; What follows elsewhere

(defun cool-ai-cocreate--follow-prompt ()
  "Return the prompt for what follows from the last changes."
  (let* ((beg (save-excursion
                (forward-line (- (* 2 (car cool-ai-cocreate-lines)))) (point)))
         (end (save-excursion
                (forward-line (* 4 (cdr cool-ai-cocreate-lines))) (point))))
    (concat (cool-ai-cocreate--file)
            (cool-ai-cocreate--changes-text)
            "<text>\n" (cool-ai-emacs--lines beg end) "\n</text>")))

(defun cool-ai-cocreate--request-follow ()
  "Ask Claude what follows from the last change, and show that."
  (let ((buffer (current-buffer)) (tick (buffer-chars-modified-tick)))
    (cool-ai-cocreate--ask
     'follow (cool-ai-cocreate--follow-prompt) nil
     (lambda (text error)
       (when error (cool-ai-cocreate--fail error))
       (when (and text (not error) (buffer-live-p buffer))
         (with-current-buffer buffer
           (when (and (= tick (buffer-chars-modified-tick))
                      (string-match
                       (rx "<edit from=\"" (group (+ digit)) "\" to=\""
                           (group (+ digit)) "\">" (? "\n")
                           (group (*? anything)) (? "\n") "</edit>")
                       text))
             (cool-ai-cocreate--show-follow
              (string-to-number (match-string 1 text))
              (string-to-number (match-string 2 text))
              (match-string 3 text)))))))))

(defun cool-ai-cocreate--show-follow (from to new)
  "Show that the lines FROM to TO shall become NEW."
  (cool-ai-cocreate--forget-follow)
  (pcase-let* ((here (point))
               (`(,beg . ,end)
                (save-restriction
                  (widen)
                  (save-excursion
                    (goto-char (point-min))
                    ;; There may be no such lines.
                    (when (and (<= 1 from to) (zerop (forward-line (1- from))))
                      (let ((beg (point)))
                        (when (zerop (forward-line (- to from)))
                          (cons beg (line-end-position)))))))))
    (unless (or (null beg) (< beg (point-min)) (< (point-max) end)
                (equal new (buffer-substring-no-properties beg end))
                ;; That was just written, it isn’t to be changed again.
                (<= beg here end))
      (let ((edit (cool-ai-edit-show beg end new "Goes with your change"))
            ;; The keys are at point, and the hint is where the line ends, so
            ;; that the rest of the line stays where it is.
            (keys (make-overlay here here nil nil t))
            (hint (make-overlay (pos-eol) (pos-eol) nil nil t)))
        (overlay-put keys 'keymap cool-ai-cocreate-map)
        (overlay-put keys 'priority 1000)
        (overlay-put hint 'after-string
                     (propertize (format "  ⇥ also change line %d" from)
                                 'face 'cool-ai-ghost
                                 'cursor (= here (pos-eol))))
        (setq cool-ai-cocreate--follow (list edit hint keys)
              cool-ai-cocreate--place (cool-ai-cocreate--here))))))

(defun cool-ai-cocreate--forget-follow (&optional keep)
  "Take the change elsewhere off the screen, or only its hint with KEEP."
  (pcase cool-ai-cocreate--follow
    (`(,edit . ,overlays)
     (mapc #'delete-overlay overlays)
     (unless keep (cool-ai-edit--forget edit))
     (setq cool-ai-cocreate--follow nil))))

(defun cool-ai-cocreate--follow-on ()
  "Go to the change that Claude suggests elsewhere, where TAB takes it."
  (let ((edit (car cool-ai-cocreate--follow)))
    (cool-ai-cocreate--forget-follow t)
    (push-mark nil t)
    (goto-char (overlay-start (cool-ai-edit-overlay edit)))
    (let ((map (make-sparse-keymap)))
      (set-keymap-parent map cool-ai-edit-map)
      (define-key map (kbd "TAB") #'cool-ai-edit-take)
      (define-key map (kbd "<tab>") #'cool-ai-edit-take)
      (define-key map (kbd "C-g") #'cool-ai-edit-leave)
      (overlay-put (cool-ai-edit-overlay edit) 'keymap map))
    (message "TAB takes it, n leaves it")))

;;;; The modes

(defconst cool-ai-cocreate--writing
  '( self-insert-command org-self-insert-command newline newline-and-indent
     electric-newline-and-maybe-indent reindent-then-newline-and-indent
     default-indent-new-line indent-for-tab-command org-return
     delete-backward-char backward-delete-char-untabify delete-char
     backward-kill-word kill-word kill-line yank
     evil-ret evil-open-below evil-open-above evil-change evil-change-line
     evil-delete-backward-char-and-join evil-delete-backward-word evil-insert
     evil-append evil-append-line)
  "Commands after which it may be good to know how to go on.")

(defvar-local cool-ai-cocreate--tick nil
  "The state of the text after the command before.")

(defun cool-ai-cocreate--after-command ()
  "Look after the suggestion once a command is done."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (or (memq this-command cool-ai-cocreate--own-commands)
                (equal cool-ai-cocreate--place (cool-ai-cocreate--here)))
      (let ((typed (and cool-ai-cocreate--ghost cool-ai-cocreate--place
                        (< (car cool-ai-cocreate--place) (point))
                        (< (cadr cool-ai-cocreate--place) tick)
                        (buffer-substring-no-properties
                         (car cool-ai-cocreate--place) (point))))
            (text (car cool-ai-cocreate--choices)))
        (cool-ai-cocreate--forget-follow)
        (cond
         ((and typed text (string-prefix-p typed text)
               (length> text (length typed)))
          ;; What was typed is what was suggested.
          (setq cool-ai-cocreate--choices
                (list (substring text (length typed))))
          (cool-ai-cocreate--show (car cool-ai-cocreate--choices)))
         (t (cool-ai-cocreate--hide)
            (when (bound-and-true-p cool-ai-cocreate-mode)
              (when (and cool-ai-cocreate--waiting
                         (not (cool-ai-cocreate--goes-along-p)))
                (setq cool-ai-cocreate--waiting nil)
                (cool-ai-cocreate--give-up))
              (when (or (not (eql tick cool-ai-cocreate--tick))
                        (memq this-command cool-ai-cocreate--writing))
                (cool-ai-cocreate--later)))))))
    (setq cool-ai-cocreate--tick tick)
    (unless (or (bound-and-true-p cool-ai-cocreate-mode) cool-ai-cocreate--ghost
                cool-ai-cocreate--waiting)
      (cool-ai-cocreate--leave-alone))))

(defun cool-ai-cocreate--goes-along-p ()
  "Return non-nil if what was typed may be the start of what comes.
Then it is better to wait for that than to ask again."
  (pcase cool-ai-cocreate--waiting
    (`(,position ,_)
     (and (<= position (point)) (< (- (point) position) 4)
          (not (string-search "\n" (buffer-substring-no-properties
                                    position (point))))))))

(defun cool-ai-cocreate--later ()
  "Ask for a suggestion once nothing happened for a moment."
  (when cool-ai-cocreate--timer (cancel-timer cool-ai-cocreate--timer))
  (setq cool-ai-cocreate--timer
        (run-with-idle-timer cool-ai-cocreate-delay nil
                             #'cool-ai-cocreate--now (current-buffer))))

(defun cool-ai-cocreate--now (buffer)
  "Ask for a suggestion in BUFFER, if that is still what fits."
  (setq cool-ai-cocreate--timer nil)
  (when (and (buffer-live-p buffer)
             (eq buffer (window-buffer (selected-window))))
    (with-current-buffer buffer
      (when (and (bound-and-true-p cool-ai-cocreate-mode)
                 (not cool-ai-cocreate--ghost)
                 (not (equal cool-ai-cocreate--waiting
                             (cool-ai-cocreate--here)))
                 (or (null cool-ai-cocreate--failed)
                     (> (- (float-time) cool-ai-cocreate--failed) 300)))
        (condition-case error
            (cond ((cool-ai-cocreate--fits-p) (cool-ai-cocreate--request))
                  ((and cool-ai-cocreate-follow (not buffer-read-only)
                        (not (cool-ai-cocreate--popup-p))
                        (cool-ai-cocreate--changed-here-p))
                   (cool-ai-cocreate--request-follow)))
          ;; Like when there is no claude.
          (error (setq cool-ai-cocreate--waiting nil)
                 (cool-ai-cocreate--fail (error-message-string error))))))))

(defun cool-ai-cocreate--changed-here-p ()
  "Return non-nil if something was changed in this line, and stays changed."
  (pcase (car cool-ai-cocreate--changes)
    (`(,beg ,end ,old)
     (and (<= beg (pos-eol)) (<= (pos-bol) end)
          (not (string-blank-p old))
          (not (equal old (buffer-substring-no-properties beg end)))))))

(defun cool-ai-cocreate--lighter ()
  "Return what the mode line says."
  (if cool-ai-cocreate--waiting " Co…" " Co"))

(define-minor-mode cool-ai-cocreate-mode
  "Claude writes along: it suggests how to go on whenever you pause.

\\<cool-ai-cocreate-map>\
\\[cool-ai-cocreate-take] takes the suggestion, \
\\[cool-ai-cocreate-take-word] a word of it, and \
\\[cool-ai-cocreate-take-line] a line.
\\[cool-ai-cocreate-next] shows another one, and \
\\[cool-ai-cocreate-dismiss] sends it away.

This uses a quick model, see ‘cool-ai-cocreate-model’, and counts for
your plan like all else that Claude does."
  :lighter (:eval (cool-ai-cocreate--lighter))
  (cool-ai-cocreate--quit)
  (cond
   ((not cool-ai-cocreate-mode)
    (cool-ai-cocreate--leave-alone)
    (remove-hook 'before-change-functions #'cool-ai-cocreate--before-change t)
    (remove-hook 'after-change-functions #'cool-ai-cocreate--after-change t)
    (setq cool-ai-cocreate--changes nil))
   ((cool-ai-emacs-private-p (current-buffer))
    (setq cool-ai-cocreate-mode nil)
    (when (called-interactively-p 'any)
      (user-error "This is private, see ‘cool-ai-emacs-private’")))
   (t
    (cool-ai-look-setup)
    (setq cool-ai-cocreate--tick (buffer-chars-modified-tick)
          ;; Whoever turns it on wants to know if it works now.
          cool-ai-cocreate--failed nil)
    (cool-ai-cocreate--look-after)
    (add-hook 'before-change-functions #'cool-ai-cocreate--before-change nil t)
    (add-hook 'after-change-functions #'cool-ai-cocreate--after-change nil t))))

(defun cool-ai-cocreate--initialize (symbol value)
  "Give SYMBOL, the global mode, its first VALUE.
If it was saved as on, turn it on once this file is loaded, which
setting the variable alone wouldn’t do."
  (if (get symbol 'saved-value)
      (custom-initialize-after-file-load symbol value)
    (custom-initialize-default symbol value)))

(defun cool-ai-cocreate--turn-on ()
  "Turn on ‘cool-ai-cocreate-mode’ if this buffer is one to write in."
  (when (and (apply #'derived-mode-p cool-ai-cocreate-modes)
             (not (minibufferp)) (not buffer-read-only)
             (not (string-prefix-p " " (buffer-name)))
             (not (cool-ai-buffer-p (current-buffer))))
    (cool-ai-cocreate-mode 1)))

(define-globalized-minor-mode cool-ai-global-cocreate-mode
  cool-ai-cocreate-mode cool-ai-cocreate--turn-on
  :group 'cool-ai-cocreate
  ;; Saved with Customize, it is on again when Emacs starts the next time,
  ;; whether the package is loaded before the options are set or after that.
  :require 'cool-ai
  :initialize #'cool-ai-cocreate--initialize
  (if (not cool-ai-global-cocreate-mode) (cool-ai-cocreate--rest t)
    ;; The first suggestion shall not wait for claude to start. As Emacs
    ;; itself starts, there is no hurry.
    (when (and after-init-time (not noninteractive)
               (not (assq 'write cool-ai-cocreate--links)))
      (cool-ai-cocreate--start 'write))))

(provide 'cool-ai-cocreate)
;;; cool-ai-cocreate.el ends here
