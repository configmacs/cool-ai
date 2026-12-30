;;; cool-ai-thread.el --- How a session is drawn  -*- lexical-binding: t; -*-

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

;; The thread: how a session is drawn in its buffer.
;;
;; From top to bottom a session has three parts:
;;
;; - The thread, the conversation. It is a list of blocks: messages of the user,
;;   answers, thoughts, steps, notes, and the end of each turn. A line runs down
;;   the left of it, the rail, with a dot for each step.
;; - The dock, for all that matters right now: decisions Claude waits for, the
;;   checklist, what runs beside, messages in line, and what Claude does.
;; - The composer, where the user writes. It is the only part that can be
;;   edited, and it is as any other text in Emacs, with undo and all.
;;
;; A block is drawn from what is known of it, as often as that changes. What is
;; changed is marked with ‘cool-ai-thread-touch’, and a timer draws it soon, all
;; at once. A window whose point is in the composer follows the end. One where
;; the user went up to read stays where it is, whatever is drawn below.
;;
;; The session itself, what is said and done, is in cool-ai-session.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'cool-ai-claude)
(require 'cool-ai-look)
(require 'cool-ai-markdown)
(require 'cool-ai-steps)

;;;; Options

(defgroup cool-ai-thread nil
  "How conversations look."
  :group 'cool-ai)

(defcustom cool-ai-width 116
  "The widest the text of a session gets, in columns.
In a wider window it is centered. With nil it has no limit."
  :type '(choice (const :tag "No limit" nil) natnum)
  :initialize #'custom-initialize-default
  :set #'cool-ai-look-set)

(defcustom cool-ai-line-spacing 0.12
  "The space between the lines of a session, as for ‘line-spacing’."
  :type '(choice (const :tag "None" nil) number)
  :initialize #'custom-initialize-default
  :set #'cool-ai-look-set)

(defcustom cool-ai-zoom 2
  "How much new sessions show.
1 is the talk alone, 2 has a line for each step and shows changes, and
3 is everything."
  :type '(choice (const :tag "The talk" 1) (const :tag "The steps" 2)
                 (const :tag "Everything" 3)))

(defcustom cool-ai-gather-steps t
  "If non-nil, steps in a row that only look are gathered in one line.
A change of this counts for the steps that are still to come."
  :type 'boolean)

(defcustom cool-ai-user-name "You"
  "What you are called in a session."
  :type 'string
  :initialize #'custom-initialize-default
  :set #'cool-ai-look-set)

(defcustom cool-ai-time-format "%H:%M"
  "How the times of messages look, see ‘format-time-string’."
  :type 'string
  :initialize #'custom-initialize-default
  :set #'cool-ai-look-set)

;;;; Sessions

(cl-defstruct (cool-ai-session (:constructor cool-ai-session-make)
                               (:copier nil))
  "A conversation with Claude and everything about it."
  (buffer nil :documentation "The buffer it is in.")
  (link nil :documentation "The link to its claude.")
  (state 'starting :documentation "One of starting, idle, busy and ended.")
  (activity nil :documentation "What Claude does right now, as text.")
  (directory nil :documentation "The directory it works in.")
  (directories nil :documentation "More directories it may work in.")
  (id nil :documentation "The id of the conversation.")
  (title nil :documentation "What it is about.")
  (named nil :documentation "Non-nil if the user gave the title.")
  (model nil :documentation "The model, or nil for the usual one.")
  (effort nil :documentation "The effort, or nil for the usual one.")
  (permission-mode nil :documentation "The permission mode.")
  (auto nil :documentation "Non-nil if each message picks the model.")
  (info nil :documentation "The permission to get information of Emacs.")
  (code nil :documentation "The permission to run code in Emacs.")
  (system nil :documentation "Its own system prompt, or nil.")
  (tools nil :documentation "The only tools it has, or nil for all.")
  (origin nil :documentation "How it was started, a property list.")
  (blocks nil :documentation "The last block of the thread.")
  (first nil :documentation "The first block of the thread.")
  (steps (make-hash-table :test #'equal)
         :documentation "The steps, as (STEP . BLOCK), by id.")
  (users (make-hash-table :test #'equal)
         :documentation "The blocks of the user’s messages, by id.")
  (streams nil :documentation "What is being written, by the agent’s step.")
  (dirty nil :documentation "The blocks to draw again.")
  (stale t :documentation "Non-nil if the dock has to be drawn again.")
  (timer nil :documentation "The timer that will draw.")
  (dock nil :documentation "Where the dock starts, a marker.")
  (input nil :documentation "Where the composer starts, a marker.")
  (overlay nil :documentation "The overlay on the composer.")
  (dock-function nil :documentation "Function that returns the dock.")
  (zoom 2 :documentation "How much shows, see ‘cool-ai-zoom’.")
  (width 80 :documentation "How many columns there were when it was drawn.")
  (queue nil :documentation "Messages in line, as property lists.")
  (cards nil :documentation "The decisions to make, the first one first.")
  (todos nil :documentation "The checklist, as objects.")
  (todos-open t :documentation "Non-nil to show all of the checklist.")
  (tasks nil :documentation "What runs beside, as (ID . PLIST).")
  (turn nil :documentation "What is known of the turn that runs.")
  (cost 0 :documentation "What it cost so far, in dollars.")
  (cost-before 0 :documentation "What it cost before it was cleared.")
  (context nil :documentation "How many tokens the conversation has.")
  (window nil :documentation "How many tokens fit.")
  (limits nil :documentation "What is used of the plan, as (NAME . PLIST).")
  (suggestion nil :documentation "What the user may want to say next.")
  (history-index nil :documentation "Which old input is shown.")
  (draft nil :documentation "What was typed before that.")
  (parts nil :documentation "What goes along of Emacs, or (none).")
  (last-context nil :documentation "What went along last.")
  (attachments nil :documentation "Files and pictures for the next message.")
  (menu nil :documentation "What the menu above the composer offers.")
  (unseen nil :documentation "Non-nil if something happened unseen.")
  (files nil :documentation "The files it changed, as (FILE . PLIST).")
  (more nil :documentation "Whatever else, a property list."))

(defvar-local cool-ai-this-session nil
  "The session of this buffer.")

(defun cool-ai-session-get (session key)
  "Return what SESSION has of its own at KEY."
  (plist-get (cool-ai-session-more session) key))

(defun cool-ai-session-put (session &rest pairs)
  "Remember the keys and values in PAIRS in SESSION, and return the last."
  (let ((value nil))
    (while pairs
      (setf value (cadr pairs)
            (cool-ai-session-more session)
            (plist-put (cool-ai-session-more session) (car pairs) value)
            pairs (cddr pairs)))
    value))

(defun cool-ai-session-live-p (session)
  "Return non-nil if the buffer of SESSION is there."
  (and session (buffer-live-p (cool-ai-session-buffer session))))

(defmacro cool-ai-in-session (session &rest body)
  "Run BODY in the buffer of SESSION, if it is still there."
  (declare (indent 1) (debug t))
  (let ((var (make-symbol "session")))
    `(let ((,var ,session))
       (when (cool-ai-session-live-p ,var)
         (with-current-buffer (cool-ai-session-buffer ,var) ,@body)))))

;;;; Blocks

(cl-defstruct (cool-ai-block (:constructor cool-ai-block-make) (:copier nil))
  "A part of the thread."
  (kind nil :documentation "One of head, user, answer, thinking, steps, note
and turn.")
  (data nil :documentation "What is known of it, a property list.")
  (steps nil :documentation "The steps in it, for one of that kind.")
  (children nil :documentation "The blocks of agents, as (ID BLOCK...).")
  (marker nil :documentation "Where it starts, nil for one inside another.")
  (prev nil :documentation "The block before it.")
  (next nil :documentation "The block after it.")
  (owner nil :documentation "The block it is in, for one of an agent.")
  (fold nil :documentation "One of open and closed if the user said so.")
  (folds nil :documentation "The same for the steps in it, by id.")
  (full nil :documentation "The ids of what shows without being cut.")
  (airy nil :documentation "Non-nil if it wants an empty line around it.")
  (settled 0 :documentation "How much of the text is drawn for good.")
  (tail nil :documentation "Where the rest starts, counted from the start of
the block, or nil if it isn’t being written."))

(defun cool-ai-block-get (block key)
  "Return what BLOCK has at KEY."
  (plist-get (cool-ai-block-data block) key))

(defun cool-ai-block-put (block &rest pairs)
  "Set the keys and values in PAIRS in the data of BLOCK."
  (while pairs
    (setf (cool-ai-block-data block)
          (plist-put (cool-ai-block-data block) (pop pairs) (pop pairs)))))

(defun cool-ai-block-top (block)
  "Return the block of the thread that BLOCK is in, maybe itself."
  (while (cool-ai-block-owner block)
    (setq block (cool-ai-block-owner block)))
  block)

(defun cool-ai-thread-blocks (session)
  "Return the blocks of SESSION from the first to the last."
  (let ((block (cool-ai-session-blocks session)) (blocks nil))
    (while block
      (push block blocks)
      (setq block (cool-ai-block-prev block)))
    blocks))

(defun cool-ai-thread--end (session block)
  "Return where BLOCK of SESSION ends."
  (marker-position (if-let* ((next (cool-ai-block-next block)))
                       (cool-ai-block-marker next)
                     (cool-ai-session-dock session))))

;;;; Windows

(defun cool-ai-thread--anchor (session pos)
  "Return where POS is in the buffer of SESSION, so that it can be found again.
That is (WHAT LINE COLUMN ID), with WHAT a block, dock or input."
  (let ((input (marker-position (cool-ai-session-input session)))
        (dock (marker-position (cool-ai-session-dock session))))
    (if (>= pos input) (list 'input (- pos input))
      (let* ((block (get-text-property pos 'cool-ai-block))
             (start (cond ((>= pos dock) dock)
                          (block (marker-position (cool-ai-block-marker block)))
                          (t (point-min)))))
        (save-excursion
          (goto-char pos)
          (list (cond ((>= pos dock) 'dock) (block) (t 'top))
                (count-lines start (line-beginning-position))
                (- pos (line-beginning-position))
                (get-text-property pos 'cool-ai-id)))))))

(defun cool-ai-thread--find (session anchor)
  "Return the position that ANCHOR, of SESSION, means now."
  (pcase-let ((`(,what ,line ,column ,id) anchor))
    (if (eq what 'input)
        (min (point-max) (+ (cool-ai-session-input session) line))
      (let* ((dock (marker-position (cool-ai-session-dock session)))
             (start (pcase what
                      ('dock dock) ('top (point-min))
                      (_ (or (marker-position (cool-ai-block-marker what))
                             dock))))
             (end (pcase what
                    ('dock (1- (cool-ai-session-input session))) ('top start)
                    (_ (if (marker-position (cool-ai-block-marker what))
                           (max start (1- (cool-ai-thread--end session what)))
                         dock)))))
        (or (and id (text-property-any start end 'cool-ai-id id))
            (save-excursion
              (goto-char start)
              (forward-line line)
              (min end (+ (point) (min column (- (line-end-position)
                                                 (point)))))))))))

(defun cool-ai-thread--windows (session)
  "Return what the windows on SESSION show, for ‘cool-ai-thread--restore’."
  (mapcar (lambda (window)
            (let ((point (window-point window)))
              (list window
                    ;; On a card or in the composer the end is what matters.
                    (>= point (cool-ai-session-dock session))
                    (cool-ai-thread--anchor session point)
                    (cool-ai-thread--anchor session (window-start window)))))
          (get-buffer-window-list (current-buffer) nil t)))

(defun cool-ai-thread--restore (session windows)
  "Have WINDOWS show the same of SESSION as before, or its end."
  (pcase-dolist (`(,window ,follows ,point ,start) windows)
    (when (window-live-p window)
      (set-window-point window (cool-ai-thread--find session point))
      (if follows (cool-ai-thread-show-end window)
        (set-window-start window (cool-ai-thread--find session start) t)
        (cool-ai-session-put session :below
                             (not (pos-visible-in-window-p (point-max)
                                                           window)))))))

(defun cool-ai-thread-show-end (window)
  "Have WINDOW show the end of its buffer at its bottom."
  (with-selected-window window
    (save-excursion
      (goto-char (point-max))
      (ignore-errors (recenter -1)))))

(defun cool-ai-thread--shift-undo (delta from)
  "Move the positions in the undo list from FROM on by DELTA.
The text before the composer grew by that. It isn’t in the list, so
that undo is about what the user wrote and nothing else."
  (when (and (consp buffer-undo-list) (/= delta 0))
    (cl-flet ((move (pos) (if (and (integerp pos) (>= (abs pos) from))
                              (if (< pos 0) (- pos delta) (+ pos delta))
                            pos)))
      (let ((tail buffer-undo-list))
        (while tail
          (setcar
           tail
           (pcase (car tail)
             ((and (pred integerp) pos) (move pos))
             (`(nil ,prop ,value ,beg . ,end)
              `(nil ,prop ,value ,(move beg) . ,(move end)))
             (`(apply ,(and (pred integerp) more) ,beg ,end . ,rest)
              `(apply ,more ,(move beg) ,(move end) . ,rest))
             (`(,(and (pred stringp) text) . ,(and (pred integerp) pos))
              (cons text (move pos)))
             (`(,(and (pred integerp) beg) . ,(and (pred integerp) end))
              (cons (move beg) (move end)))
             (entry entry)))
          (setq tail (cdr tail)))))))

(defmacro cool-ai-thread--drawing (session &rest body)
  "Run BODY, which draws in the current buffer, that of SESSION.
What the windows show, the mark and the undo list stay right."
  (declare (indent 1) (debug t))
  (let ((windows (make-symbol "windows")) (input (make-symbol "input"))
        (anchor (make-symbol "anchor")) (mark (make-symbol "mark"))
        (var (make-symbol "session")))
    `(let* ((,var ,session)
            (,windows (cool-ai-thread--windows ,var))
            (,anchor (cool-ai-thread--anchor ,var (point)))
            (,mark (and (mark t) (cool-ai-thread--anchor ,var (mark t))))
            (,input (marker-position (cool-ai-session-input ,var))))
       (let ((inhibit-read-only t) (inhibit-modification-hooks t)
             (buffer-undo-list t) (deactivate-mark nil))
         (with-silent-modifications ,@body))
       (cool-ai-thread--shift-undo (- (cool-ai-session-input ,var) ,input)
                                   ,input)
       (goto-char (cool-ai-thread--find ,var ,anchor))
       (when ,mark
         (set-marker (mark-marker) (cool-ai-thread--find ,var ,mark)))
       (cool-ai-thread--restore ,var ,windows))))


;;;; Keys on the thread

(defvar cool-ai-thread-map
  (let ((map (make-sparse-keymap)))
    (define-key map [remap self-insert-command] #'cool-ai-thread-type)
    (define-key map [remap yank] #'cool-ai-thread-yank)
    (define-key map [remap mouse-yank-primary] #'cool-ai-thread-yank)
    map)
  "Keys on the text of the thread and the dock.")

(defvar cool-ai-thread-button-map
  (make-composed-keymap cool-ai-button-map cool-ai-thread-map)
  "Keys on the buttons of the thread and the dock.")

(defun cool-ai-thread-goto-input ()
  "Go to the end of the composer."
  (goto-char (point-max))
  (when-let* ((window (get-buffer-window)))
    (set-window-point window (point-max))
    (cool-ai-thread-show-end window)))

(defun cool-ai-thread-type (count)
  "Go to the composer and insert the typed character COUNT times there."
  (interactive "p")
  (cool-ai-thread-goto-input)
  (setq this-command 'self-insert-command)
  (self-insert-command count))

(defun cool-ai-thread-yank (&optional arg)
  "Go to the composer and yank there, with ARG as for ‘yank’."
  (interactive "*P")
  (cool-ai-thread-goto-input)
  (setq this-command 'yank)
  (yank arg))

;;;; The list of blocks

(defun cool-ai-thread-add (session block &optional parent)
  "Put BLOCK at the end of the thread of SESSION, and return it.
PARENT is the id of the step of the agent that it belongs to."
  (let ((step (and parent (gethash parent (cool-ai-session-steps session)))))
    (if step
        (let* ((owner (cdr step))
               (entry (assoc parent (cool-ai-block-children owner)))
               (last (car (last (cdr entry)))))
          (setf (cool-ai-block-owner block) owner
                (cool-ai-block-prev block) last)
          (when last (setf (cool-ai-block-next last) block))
          (if entry (setcdr entry (append (cdr entry) (list block)))
            (push (list parent block) (cool-ai-block-children owner))))
      (cool-ai-in-session session
        (let ((last (cool-ai-session-blocks session)))
          (setf (cool-ai-block-marker block)
                (copy-marker (cool-ai-session-dock session) t)
                (cool-ai-block-prev block) last)
          (if last (setf (cool-ai-block-next last) block)
            (setf (cool-ai-session-first session) block))
          (setf (cool-ai-session-blocks session) block))))
    (cool-ai-thread-touch session block)
    block))

(defun cool-ai-thread-last (session &optional parent)
  "Return the last block of SESSION, or of the agent of the step PARENT."
  (if (null parent) (cool-ai-session-blocks session)
    (when-let* ((step (gethash parent (cool-ai-session-steps session))))
      (car (last (cdr (assoc parent (cool-ai-block-children (cdr step)))))))))

(defun cool-ai-thread--forget (session block)
  "Drop the steps of BLOCK of SESSION, and those of its agents."
  (dolist (step (cool-ai-block-steps block))
    (remhash (cool-ai-step-id step) (cool-ai-session-steps session)))
  (pcase-dolist (`(,_ . ,children) (cool-ai-block-children block))
    (dolist (child children)
      (cool-ai-thread--forget session child))))

(defun cool-ai-thread-cut (session block)
  "Take BLOCK and all that follows it out of the thread of SESSION."
  (cool-ai-in-session session
    (cool-ai-thread--drawing session
      (let ((start (marker-position (cool-ai-block-marker block)))
            (prev (cool-ai-block-prev block))
            (rest block))
        (while rest
          (setf (cool-ai-session-dirty session)
                (delq rest (cool-ai-session-dirty session)))
          (cool-ai-thread--forget session rest)
          (set-marker (cool-ai-block-marker rest) nil)
          (setq rest (cool-ai-block-next rest)))
        (delete-region start (cool-ai-session-dock session))
        (setf (cool-ai-session-blocks session) prev)
        (if prev (setf (cool-ai-block-next prev) nil)
          (setf (cool-ai-session-first session) nil))))))

(defun cool-ai-thread-remove (session block)
  "Take BLOCK out of the thread of SESSION, but not what follows it."
  (cool-ai-in-session session
    (cool-ai-thread--drawing session
      (let ((prev (cool-ai-block-prev block))
            (next (cool-ai-block-next block)))
        (delete-region (cool-ai-block-marker block)
                       (cool-ai-thread--end session block))
        (setf (cool-ai-session-dirty session)
              (delq block (cool-ai-session-dirty session)))
        (cool-ai-thread--forget session block)
        (set-marker (cool-ai-block-marker block) nil)
        (if prev (setf (cool-ai-block-next prev) next)
          (setf (cool-ai-session-first session) next))
        (if (null next) (setf (cool-ai-session-blocks session) prev)
          (setf (cool-ai-block-prev next) prev)
          ;; What is before it says if there is an empty line between them.
          (cool-ai-block-put next :again t)
          (cool-ai-thread-touch session next))))))

;;;; Rails

(defun cool-ai-thread-rail (&optional sign face depth)
  "Return the prefix of a line on the rail, three columns wide.
SIGN is a character on it as a string, in FACE. DEPTH is how many
rails there are to the left."
  (let ((edge (* 3 (1+ (or depth 0)))))
    (cond
     (sign (concat " " (propertize sign 'face face)
                   (if (display-graphic-p)
                       (propertize " " 'display `(space :align-to ,edge))
                     " ")))
     ((display-graphic-p)
      (let* ((char (frame-char-width))
             (left (+ char (/ char 2) -1)))
        (concat (propertize " " 'display `(space :width (,left)))
                (cool-ai-look-bar 'cool-ai-faint 2)
                (propertize " " 'display
                            `(space :width (,(- (* 3 char) left 2)))))))
     (t (concat " " (propertize "│" 'face 'cool-ai-faint) " ")))))

(defun cool-ai-thread-card-prefix (bar face)
  "Return the prefix of a line of a card, as wide as a rail.
BAR is the face of the bar at its left, and FACE that of the card."
  (if (display-graphic-p)
      (let* ((char (frame-char-width)) (left (+ char (/ char 2) -2)))
        (concat (propertize " " 'display `(space :width (,left)))
                (cool-ai-look-bar bar 4)
                (propertize " " 'face face 'display
                            `(space :width (,(- (* 3 char) left 4))))))
    (concat " " (propertize "┃" 'face (list bar face))
            (propertize " " 'face face))))

(defun cool-ai-thread-fill (text face)
  "Return TEXT, lines of a card, with FACE behind it."
  (let ((text (copy-sequence text)))
    (add-face-text-property 0 (length text) face t text)
    ;; What is before the lines needs it too.
    (dolist (property '(line-prefix wrap-prefix))
      (let ((pos 0))
        (while (< pos (length text))
          (let ((next (or (next-single-property-change pos property text)
                          (length text)))
                (prefix (get-text-property pos property text)))
            (when (stringp prefix)
              (let ((prefix (copy-sequence prefix)))
                (add-face-text-property 0 (length prefix) face t prefix)
                (put-text-property pos next property prefix text)))
            (setq pos next)))))
    text))

(defconst cool-ai-thread--gap "   "
  "What is left of a line that is on no rail.")

;;;; Drawing blocks

(defun cool-ai-thread-shown-p (session block)
  "Return non-nil if BLOCK shows at all, as much as SESSION is zoomed."
  (pcase (cool-ai-block-kind block)
    ('steps (or (> (cool-ai-session-zoom session) 1)
                (eq (cool-ai-block-fold block) 'open)))
    ('thinking
     (let ((ended (cool-ai-block-get block :ended))
           (started (cool-ai-block-get block :started)))
       (or (not ended)
           (and (> (cool-ai-session-zoom session) 1)
                ;; Without a text all there is to tell is how long it took.
                (or (not (string-blank-p (or (cool-ai-block-get block :text)
                                             "")))
                    (and started (> (- ended started) 5)))))))
    ('answer (not (string-blank-p (or (cool-ai-block-get block :text) ""))))
    (_ t)))

(defun cool-ai-thread--before (session block)
  "Return the block before BLOCK that shows in SESSION, or nil."
  (let ((prev (cool-ai-block-prev block)))
    (while (and prev (not (cool-ai-thread-shown-p session prev)))
      (setq prev (cool-ai-block-prev prev)))
    prev))

(defun cool-ai-thread--render (session block)
  "Return the text for BLOCK of SESSION, with the empty line before it."
  (if (not (cool-ai-thread-shown-p session block)) ""
    (let* ((kind (cool-ai-block-kind block))
           (before (cool-ai-thread--before session block))
           (text (pcase kind
                   ('head (let ((text (cool-ai-block-get block :text)))
                            (if (functionp text) (funcall text session) text)))
                   ('user (cool-ai-thread--user session block))
                   ('answer (cool-ai-thread--answer session block 0))
                   ('thinking (cool-ai-thread--thinking session block))
                   ('steps (cool-ai-thread--steps session block))
                   ('note (cool-ai-thread--note block))
                   ('turn (cool-ai-thread--turn session block)))))
      (setf (cool-ai-block-airy block)
            (or (memq kind '(head user answer turn))
                (and (eq kind 'steps) (cool-ai-block-get block :bodies))))
      (concat (cool-ai-thread--space block before) text))))

(defun cool-ai-thread--space (block before)
  "Return the empty line between BLOCK and BEFORE, if there should be one."
  (if (and before (or (cool-ai-block-airy block) (cool-ai-block-airy before))
           ;; What a turn ends with belongs to it.
           (not (eq (cool-ai-block-kind block) 'turn)))
      (propertize "\n" 'line-prefix
                  (if (or (memq (cool-ai-block-kind block) '(user head))
                          (memq (cool-ai-block-kind before) '(head turn)))
                      cool-ai-thread--gap
                    (cool-ai-thread-rail)))
    ""))

(defun cool-ai-thread--on-rail (text &optional sign face)
  "Return TEXT with the rail at its left, and SIGN in FACE at its start."
  (let ((rail (cool-ai-thread-rail)))
    (cool-ai--indented
     text (if sign (cool-ai-thread-rail sign face) rail) rail)))

(defun cool-ai-thread-clickable (text action help)
  "Return TEXT so that ACTION is called where nothing else is, on a click.
HELP says what it does."
  (let ((text (copy-sequence text)) (pos 0)
        (light (list 'cool-ai-strong)))
    (while (< pos (length text))
      (let ((next (or (next-single-property-change pos 'cool-ai-action text)
                      (length text))))
        (unless (get-text-property pos 'cool-ai-action text)
          (add-text-properties
           pos next (list 'cool-ai-action action 'keymap cool-ai-button-map
                          'mouse-face light 'help-echo help 'pointer 'hand)
           text))
        (setq pos next)))
    text))

;; The user

(declare-function cool-ai-session-message-menu "cool-ai-session")

(defun cool-ai-thread--user (session block)
  "Return the text for BLOCK, a message of the user in SESSION."
  (let* ((text (or (cool-ai-block-get block :text) ""))
         (time (cool-ai-block-get block :time))
         (chips (cool-ai-block-get block :chips))
         (open (eq (cool-ai-block-fold block) 'open))
         (links
          (when (cool-ai-block-get block :id)
            (mapconcat
             (pcase-lambda (`(,label ,what ,help))
               (cool-ai-link-text
                label (lambda () (cool-ai-session-message-menu session block
                                                               what))
                help 'cool-ai-dim))
             '(("copy" copy "Copy this message")
               ("edit" edit "Go back to here, and write it anew")
               ("rewind" rewind "Go back to before this message")
               ("fork" fork "Go on from here in another session"))
             "  ")))
         (right (concat (and links (concat links "  "))
                        (propertize (if time (format-time-string
                                              cool-ai-time-format time)
                                      "")
                                    'face 'cool-ai-dim)
                        " "))
         (head (concat (propertize (or (cool-ai-block-get block :name)
                                       cool-ai-user-name)
                                   'face 'cool-ai-user)
                       (cool-ai-look-right right) "\n"))
         (body (cool-ai-thread--own text))
         (images (mapconcat (lambda (image)
                              (if (stringp image)
                                  (cool-ai-step--image nil image)
                                (cool-ai-step--image (cdr image))))
                            (cool-ai-block-get block :images)))
         (context
          (when chips
            (concat
             (cool-ai-thread-clickable
              (propertize (concat (if open "▾ " "▸ ")
                                  (mapconcat (lambda (chip) (nth 1 chip))
                                             chips " · "))
                          'face 'cool-ai-chip)
              (lambda () (cool-ai-thread-toggle session block))
              "Show what went along")
             "\n"
             (when open
               (propertize (concat (string-trim-right
                                    (mapconcat (lambda (chip) (nth 2 chip))
                                               chips "\n"))
                                   "\n")
                           'face 'cool-ai-dim)))))
         (prefix (cool-ai-thread-card-prefix 'cool-ai-user 'cool-ai-user-text)))
    (cool-ai--indented
     (cool-ai-thread-fill (concat head body images context) 'cool-ai-user-text)
     prefix prefix)))

(defun cool-ai-thread--own (text)
  "Return TEXT, a message of the user, for the thread.
It stays as it was written, only the code in it gets its colors."
  (let ((lines (split-string (string-trim-right text) "\n"))
        (words nil) (parts nil))
    (cl-flet ((words-done ()
                (when words
                  (push (concat (cool-ai-thread--mentions
                                 (string-join (nreverse words) "\n"))
                                "\n")
                        parts)
                  (setq words nil))))
      (while lines
        (let* ((line (pop lines))
               (fence (and (string-match "\\`\\(```+\\) *\\([^`]*\\)\\'" line)
                           (match-string 1 line)))
               (language (and fence (match-string 2 line)))
               (end (and fence (seq-position lines fence
                                             #'cool-ai--fence-end-p))))
          (if (not end) (push line words)
            (words-done)
            (push (cool-ai--fence (string-join (seq-take lines end) "\n")
                                  language t)
                  parts)
            (setq lines (nthcdr (1+ end) lines)))))
      (words-done))
    (apply #'concat (nreverse parts))))

(defun cool-ai-thread--mentions (text)
  "Return TEXT, what the user wrote, with its files and commands marked."
  (let ((text (copy-sequence text)) (pos 0))
    (while (string-match (rx (or bos (any " \t\n("))
                             (group (or (: "@" (* (not (any " \t\n")))
                                           (not (any " \t\n.,;:?!)]}'\"")))
                                        (: bos "/" (+ (any alnum ":_-"))))))
                         text pos)
      (add-face-text-property (match-beginning 1) (match-end 1)
                              'cool-ai-chip-on nil text)
      (setq pos (match-end 1)))
    text))

;; Answers

(defun cool-ai-thread--columns (session)
  "Return how many columns there are for text in SESSION."
  (max 24 (- (cool-ai-session-width session) 4)))

(defun cool-ai-thread--answer (session block start)
  "Return the text for BLOCK, an answer in SESSION, from START in it on."
  (let ((default-directory (or (cool-ai-session-directory session)
                               default-directory))
        (text (substring (cool-ai-block-get block :text) start)))
    (cool-ai-thread--on-rail
     (let ((text (cool-ai-markdown text (cool-ai-thread--columns session))))
       (if (cool-ai-block-get block :failed)
           (propertize text 'face 'cool-ai-bad)
         text)))))

(defun cool-ai-thread--draw-tail (session block)
  "Draw what is new of BLOCK, an answer in SESSION that is being written."
  (let* ((text (cool-ai-block-get block :text))
         (before (cool-ai-block-settled block))
         (settled (cool-ai-markdown-settled text before))
         ;; No marker, as that would stay behind if the block before this one
         ;; grew at the same place.
         (tail (cool-ai-block-tail block))
         (start (+ (cool-ai-block-marker block) tail))
         (blank (propertize "\n" 'line-prefix (cool-ai-thread-rail)))
         (done (if (> settled before)
                   (let ((default-directory
                          (cool-ai-session-directory session)))
                     (cool-ai-thread--on-rail
                      (cool-ai-markdown (substring text before settled)
                                        (cool-ai-thread--columns session))))
                 ""))
         (rest (if (string-blank-p (substring text settled)) ""
                 (cool-ai-thread--answer session block settled)))
         ;; An empty line between the parts, as between paragraphs.
         (done (if (string-empty-p done) ""
                 (concat (and (> before 0) blank) done)))
         (rest (if (string-empty-p rest) ""
                 (concat (and (> settled 0) blank) rest))))
    (cool-ai-thread--replace block start (cool-ai-thread--end session block)
                             (concat done rest))
    (setf (cool-ai-block-settled block) settled
          (cool-ai-block-tail block) (+ tail (length done)))))

;; Thoughts

(defun cool-ai-thread--thinking (session block)
  "Return the text for BLOCK, thoughts in SESSION."
  (let* ((text (string-trim (or (cool-ai-block-get block :text) "")))
         (started (cool-ai-block-get block :started))
         (ended (cool-ai-block-get block :ended))
         (open (cool-ai-thread--open-p session block (not ended)))
         (seconds (and started (- (or ended (float-time)) started)))
         (line (propertize
                (if ended
                    (if (and seconds (>= seconds 1))
                        (format "Thought for %s" (cool-ai-format-time seconds))
                      "Thought")
                  "Thinking")
                'face 'cool-ai-thinking))
         (title (and ended (not open) (not (string-empty-p text))
                     (propertize
                      (concat "  " (cool-ai-one-line
                                    (replace-regexp-in-string "[*_`#]" "" text)
                                    (- (cool-ai-thread--columns session) 22)))
                      'face 'cool-ai-faint)))
         (body (and open (not (string-empty-p text))
                    (let ((text (cool-ai-markdown
                                 (if ended text
                                   ;; While it goes on, the end is enough.
                                   (string-join
                                    (last (split-string text "\n") 6) "\n"))
                                 (cool-ai-thread--columns session))))
                      (add-face-text-property 0 (length text) 'cool-ai-thinking
                                              t text)
                      text))))
    (cool-ai-thread--on-rail
     (concat (cool-ai-thread-clickable
              (concat line title "\n")
              (lambda () (cool-ai-thread-toggle session block))
              "Show or hide the thoughts")
             body)
     (if ended "○" "●") (if ended 'cool-ai-faint 'cool-ai-accent))))

(defun cool-ai-thread--open-p (session block usually)
  "Return non-nil if BLOCK of SESSION shows all it has.
USUALLY says if it does unless the user said something else."
  (pcase (cool-ai-block-fold block)
    ('open t) ('closed nil)
    (_ (or usually (>= (cool-ai-session-zoom session) 3)))))

;; Notes

(defun cool-ai-thread--note (block)
  "Return the text for BLOCK, a note."
  (let ((face (or (cool-ai-block-get block :face) 'cool-ai-dim)))
    (cool-ai-thread--on-rail
     (let ((text (copy-sequence (cool-ai-block-get block :text))))
       (add-face-text-property 0 (length text) face t text)
       (concat (string-trim-right text) "\n"))
     (or (cool-ai-block-get block :sign) "·") face)))

;; The end of a turn

(defun cool-ai-thread--turn (session block)
  "Return the text for BLOCK, the end of a turn in SESSION."
  (let* ((get (lambda (key) (cool-ai-block-get block key)))
         (steps (or (funcall get :steps) 0))
         (files (funcall get :files))
         (added (or (funcall get :added) 0))
         (removed (or (funcall get :removed) 0))
         (hidden (and (= (cool-ai-session-zoom session) 1) (> steps 0)))
         ;; With how much they matter, where there isn’t room for all.
         (facts
          (delq
           nil
           (list
            (when (> steps 0)
              (cons 4 (if hidden
                          (cool-ai-link-text
                           (cool-ai-plural steps "step")
                           (lambda () (cool-ai-thread-zoom session 2))
                           "Show the steps")
                        (cool-ai-plural steps "step"))))
            (when files
              (cons 5 (concat
                       (if (cdr files) (cool-ai-plural (length files) "file")
                         (file-name-nondirectory (car files)))
                       " " (cool-ai-diff-count-text added removed))))
            (when-let* ((seconds (funcall get :seconds)))
              (cons 3 (cool-ai-format-time seconds)))
            (when-let* ((tokens (funcall get :tokens)))
              (cons
               2
               (propertize
                (cool-ai-plural tokens "token") 'help-echo
                (concat "Claude wrote " (cool-ai-plural tokens "token")
                        (when-let* ((times (funcall get :times)))
                          (format "\nIt read %s: %s kept from before, %s new"
                                  (cool-ai-plural times "time")
                                  (cool-ai-format-count (funcall get :kept))
                                  (cool-ai-format-count
                                   (funcall get :new))))))))
            (when-let* ((cost (funcall get :cost))
                        ((> cost 0)))
              (cons 1 (cool-ai-format-cost cost))))))
         (buttons
          (mapconcat
           (pcase-lambda (`(,label ,what ,help))
             (cool-ai-link-text
              label
              (lambda () (cool-ai-session-message-menu session block what))
              help 'cool-ai-dim))
           `(,@(when files '(("review" review "Look at the changes")))
             ("copy" copy "Copy the answer")
             ("again" again "Ask the same again"))
           "  "))
         (room (- (cool-ai-thread--columns session) (string-width buttons) 4))
         (left (progn
                 (while (and (cdr facts)
                             (> (cl-loop for (_ . fact) in facts
                                         sum (+ 3 (string-width fact)))
                                room))
                   (setq facts (delq (car (sort facts :key #'car)) facts)))
                 (mapconcat #'cdr facts
                            (propertize " · " 'face 'cool-ai-faint))))
         ;; A bit of space above it, less than an empty line.
         (text (concat left (cool-ai-look-right (concat buttons " "))
                       (propertize "\n" 'line-height 1.7))))
    (add-face-text-property 0 (length text) 'cool-ai-dim t text)
    (cool-ai--indented text
                       ;; The bar of the others is as high as the line is.
                       (if (display-graphic-p) (cool-ai-thread-rail)
                         (cool-ai-thread-rail "└" 'cool-ai-faint))
                       cool-ai-thread--gap)))

;; Steps

(defun cool-ai-thread--steps (session block)
  "Return the text for BLOCK, steps in SESSION."
  (let* ((steps (cool-ai-block-steps block))
         (gathered (and (cdr steps) (cool-ai-block-get block :look))))
    (cool-ai-block-put block :bodies nil)
    (if gathered (cool-ai-thread--gathered session block)
      (mapconcat (lambda (step) (cool-ai-thread--step session block step))
                 steps))))

(defun cool-ai-thread--gathered (session block)
  "Return the text for BLOCK, several steps of SESSION that only look."
  (let* ((steps (cool-ai-block-steps block))
         (open (cool-ai-thread--open-p session block nil))
         (active (seq-filter #'cool-ai-step-active-p steps))
         (failed (seq-filter #'cool-ai-step--failed-p steps))
         (started (cool-ai-step-started (car steps)))
         (seconds (and started
                       (- (if active (float-time)
                            (or (cool-ai-step-ended (car (last steps)))
                                started))
                          started)))
         (right (concat
                 (propertize (concat (cool-ai-plural (length steps) "step")
                                     (when failed
                                       (format ", %d failed" (length failed)))
                                     (if (and seconds (>= seconds 1))
                                         (concat "  " (cool-ai-format-time
                                                       seconds))
                                       ""))
                             'face 'cool-ai-dim)
                 " "))
         (room (- (cool-ai-thread--columns session) (string-width right) 9))
         (names (cool-ai-thread--gathered-names steps room)))
    (concat
     (cool-ai-thread--on-rail
      (cool-ai-thread-clickable
       (concat (propertize "Look" 'face 'cool-ai-verb) " " names
               (cool-ai-look-right right) "\n")
       (lambda () (cool-ai-thread-toggle session block))
       "Show or hide these steps")
      "●" (cond (active 'cool-ai-accent) (t 'cool-ai-good)))
     (mapconcat (lambda (step) (cool-ai-thread--step session block step t))
                (if open steps active)))))

(defun cool-ai-thread--gathered-names (steps room)
  "Return what STEPS look at as text, in ROOM columns."
  (let ((parts nil) (width 0) (left 0))
    (dolist (step steps)
      (let* ((look (cool-ai-step-describe step))
             (file (cool-ai-step-file step))
             (object (string-trim
                      (if (and file (plist-get look :fit))
                          ;; Where it is shows when the mouse is on it.
                          (cool-ai-file-text
                           (expand-file-name file (cool-ai-step-directory step))
                           nil (file-name-nondirectory file))
                        (cool-ai-step-object look 34))))
             (object (if (string-empty-p object)
                         (truncate-string-to-width
                          (or (plist-get look :what) "") 34 nil nil "…")
                       object))
             (more (+ 2 (string-width object))))
        (cond ((string-empty-p object))
              ((seq-some (lambda (part) (string= part object)) parts))
              ((> (+ width more) (- room 9)) (cl-incf left))
              (t (push object parts) (cl-incf width more)))))
    (concat (string-join (nreverse parts) (propertize ", " 'face 'cool-ai-dim))
            (if (> left 0) (propertize (format ", %d more" left)
                                       'face 'cool-ai-dim)
              ""))))

(defun cool-ai-thread--step (session block step &optional inside)
  "Return the text for STEP in BLOCK of SESSION.
INSIDE is non-nil for one of several that are gathered."
  (let* ((id (cool-ai-step-id step))
         (look (cool-ai-step-describe step))
         (sign (cool-ai-step-sign step))
         (fold (cdr (assoc id (cool-ai-block-folds block))))
         (zoom (cool-ai-session-zoom session))
         (waiting (eq (cool-ai-step-state step) 'waiting))
         (open (pcase fold
                 ('open t) ('closed nil)
                 ;; The card shows it while it waits for a decision.
                 (_ (and (not waiting)
                         (or (>= zoom 3) (plist-get look :open)
                             (eq (cool-ai-step-state step) 'failed))))))
         (cut (unless (or (member id (cool-ai-block-full block)))
                (lambda ()
                  (push id (cool-ai-block-full block))
                  (setf (alist-get id (cool-ai-block-folds block)
                                   nil nil #'equal)
                        'open)
                  (cool-ai-thread-touch session block))))
         (children (cdr (assoc id (cool-ai-block-children block))))
         (body (and open (cool-ai-step-body step look cut)))
         (agent (plist-get look :agent)))
    (when (or body (and children (or open (cool-ai-step-active-p step))))
      (cool-ai-block-put block :bodies t))
    (concat
     (cool-ai-thread--on-rail
      (cool-ai-thread-clickable
       (propertize (concat (if inside "  " "")
                           (cool-ai-step-line
                            step look
                            (- (cool-ai-thread--columns session)
                               (if inside 2 0)))
                           "\n")
                   'cool-ai-step step)
       (lambda () (cool-ai-thread-toggle session block id))
       "Show or hide more")
      (car sign) (cdr sign))
     (when body
       (cool-ai-thread--on-rail (propertize body 'cool-ai-step step)))
     (when children
       (cool-ai-thread--children session step children open agent)))))

(defun cool-ai-thread--children (session step children open _agent)
  "Return the text for CHILDREN, the blocks of the agent of STEP in SESSION.
With OPEN nil only the last ones show, and none once it is over."
  (let* ((active (cool-ai-step-active-p step))
         (shown (cond (open children)
                      (active (last (seq-filter
                                     (lambda (child)
                                       (eq (cool-ai-block-kind child) 'steps))
                                     children)
                                    3)))))
    (if (null shown) ""
      (let ((width (cool-ai-session-width session)))
        (setf (cool-ai-session-width session) (- width 3))
        (unwind-protect
            (cool-ai-thread--on-rail
             (mapconcat
              (lambda (child)
                (pcase (cool-ai-block-kind child)
                  ('user "")
                  (_ (cool-ai-thread--render session child))))
              shown))
          (setf (cool-ai-session-width session) width))))))

;;;; Folding

(defun cool-ai-thread-toggle (session block &optional id)
  "Show or hide what is below the line of BLOCK in SESSION.
ID is that of a step in it."
  (let ((top (cool-ai-block-top block)))
    (if id
        (let* ((step (car (gethash id (cool-ai-session-steps session))))
               (look (cool-ai-step-describe step))
               (fold (cdr (assoc id (cool-ai-block-folds block))))
               (open (if fold (eq fold 'open)
                       (or (>= (cool-ai-session-zoom session) 3)
                           (plist-get look :open)
                           (eq (cool-ai-step-state step) 'failed)))))
          (setf (alist-get id (cool-ai-block-folds block) nil nil #'equal)
                (if open 'closed 'open)))
      (setf (cool-ai-block-fold block)
            (if (cool-ai-thread--open-p
                 session block (and (eq (cool-ai-block-kind block) 'thinking)
                                    (not (cool-ai-block-get block :ended))))
                'closed 'open)))
    (cool-ai-thread-touch session top)
    (cool-ai-thread-flush session)))

(defun cool-ai-thread-zoom (session zoom)
  "Show as much of SESSION as ZOOM says, see ‘cool-ai-zoom’."
  (setf (cool-ai-session-zoom session) zoom)
  (dolist (block (cool-ai-thread-blocks session))
    (when (memq (cool-ai-block-kind block) '(steps thinking turn answer user))
      (setf (cool-ai-block-fold block) nil
            (cool-ai-block-folds block) nil
            (cool-ai-block-full block) nil)
      (dolist (entry (cool-ai-block-children block))
        (dolist (child (cdr entry))
          (setf (cool-ai-block-fold child) nil
                (cool-ai-block-folds child) nil)))
      (cool-ai-thread-touch session block)))
  (cool-ai-thread-flush session))

;;;; Drawing

(defvar cool-ai-thread-drawn-hook nil
  "Hook run in the buffer of a session after something of it was drawn.")

(defun cool-ai-thread-touch (session &optional block)
  "Have BLOCK of SESSION drawn again soon, or the dock without BLOCK."
  (if block (cl-pushnew (cool-ai-block-top block)
                        (cool-ai-session-dirty session))
    (setf (cool-ai-session-stale session) t))
  (unless (cool-ai-session-timer session)
    (setf (cool-ai-session-timer session)
          (run-at-time (if (get-buffer-window (cool-ai-session-buffer session)
                                              'visible)
                           0.05 0.4)
                       nil #'cool-ai-thread-flush session))))

(defun cool-ai-thread--finish (text block)
  "Return TEXT, for BLOCK or the dock, ready to be put in the buffer."
  (let ((pos 0) (length (length text)))
    (add-text-properties
     0 length (list 'read-only t 'front-sticky '(read-only)
                    'rear-nonsticky t 'cool-ai-block block 'field 'cool-ai)
     text)
    (while (< pos length)
      (let ((next (or (next-single-property-change pos 'keymap text) length))
            (map (get-text-property pos 'keymap text)))
        (cond ((null map)
               (put-text-property pos next 'keymap cool-ai-thread-map text))
              ((eq map cool-ai-button-map)
               (put-text-property pos next 'keymap cool-ai-thread-button-map
                                  text)))
        (setq pos next)))
    text))

(defun cool-ai-thread--exchange (start end text)
  "Put TEXT in place of what is between START and END.
Characters that stay the same at both ends aren’t inserted again. So
markers there don’t move, such as those with which Emacs brings back
the windows after a question in the minibuffer."
  (let* ((same (compare-strings (buffer-substring-no-properties start end)
                                nil nil text nil nil))
         (head (if (eq same t) (length text) (1- (abs same))))
         (tail 0) (pos 0)
         (most (min 20000 (- (min (- end start) (length text)) head))))
    (unless (eq same t)
      (while (and (< tail most)
                  (eq (char-before (- end tail))
                      (aref text (- (length text) tail 1))))
        (cl-incf tail))
      (goto-char (+ start head))
      (delete-region (point) (- end tail))
      (insert (substring text head (- (length text) tail))))
    ;; The same characters can still look and do something else now.
    (while (< pos (length text))
      (let ((next (or (next-property-change pos text) (length text))))
        (set-text-properties (+ start pos) (+ start next)
                             (text-properties-at pos text))
        (setq pos next)))))

(defun cool-ai-thread--replace (block from end text)
  "Put TEXT of BLOCK in place of what is between FROM and END."
  (let* ((text (cool-ai-thread--finish text block))
         (marker (cool-ai-block-marker block))
         (whole (= from (marker-position marker)))
         (same nil))
    (when whole
      ;; Blocks that show nothing are at the same place, before this one.
      (let ((prev block))
        (while (and prev (= (cool-ai-block-marker prev) from))
          (push (cool-ai-block-marker prev) same)
          (setq prev (cool-ai-block-prev prev)))))
    ;; This moves the markers of all blocks after it, and of the dock.
    (cool-ai-thread--exchange from end text)
    (dolist (marker same) (set-marker marker from))))

(defun cool-ai-thread--draw (session block)
  "Draw BLOCK of SESSION again.
Return the next block if that has to be drawn again too, else nil."
  (let ((writing (and (eq (cool-ai-block-kind block) 'answer)
                      (not (cool-ai-block-get block :done))))
        (was-shown (cool-ai-block-get block :shown))
        (is-shown (cool-ai-thread-shown-p session block)))
    (cond
     ((not (marker-position (cool-ai-block-marker block))) nil)
     ((not (or was-shown is-shown)) nil)
     ((and writing (cool-ai-block-tail block)
           (not (cool-ai-block-get block :again)))
      (cool-ai-thread--draw-tail session block)
      nil)
     (t
      (let ((airy (cool-ai-block-airy block)))
        (cool-ai-thread--replace block (marker-position
                                        (cool-ai-block-marker block))
                                 (cool-ai-thread--end session block)
                                 (cool-ai-thread--render session block))
        (cool-ai-block-put block :again nil :shown is-shown)
        (setf (cool-ai-block-tail block) nil)
        ;; An answer that is still being written grows at its end from now on.
        (when (and writing is-shown)
          (setf (cool-ai-block-settled block) 0
                (cool-ai-block-tail block)
                (length (cool-ai-thread--space
                         block (cool-ai-thread--before session block))))
          (cool-ai-thread--draw-tail session block))
        ;; The empty line before the next one depends on this one.
        (unless (and (eq airy (cool-ai-block-airy block))
                     (eq was-shown is-shown))
          (cool-ai-block-next block)))))))

(defun cool-ai-thread--draw-dock (session)
  "Draw the dock of SESSION again."
  (let* ((start (marker-position (cool-ai-session-dock session)))
         (end (marker-position (cool-ai-session-input session)))
         (text (cool-ai-thread--finish
                (funcall (cool-ai-session-dock-function session) session)
                nil))
         (same nil)
         (block (cool-ai-session-blocks session)))
    (while (and block (= (cool-ai-block-marker block) start))
      (push (cool-ai-block-marker block) same)
      (setq block (cool-ai-block-prev block)))
    (cool-ai-thread--exchange start end text)
    (dolist (marker same) (set-marker marker start))
    (set-marker (cool-ai-session-dock session) start)
    (set-marker (cool-ai-session-input session) (+ start (length text)))
    ;; The one on an empty composer would have grown over the dock.
    (when-let* ((overlay (cool-ai-session-overlay session)))
      (move-overlay overlay (cool-ai-session-input session) (point-max)))
    (setf (cool-ai-session-stale session) nil)))

(defun cool-ai-thread-flush (session)
  "Draw now what changed in SESSION."
  (when-let* ((timer (cool-ai-session-timer session)))
    (cancel-timer timer)
    (setf (cool-ai-session-timer session) nil))
  (cool-ai-in-session session
    (let ((dirty (nreverse (cool-ai-session-dirty session))))
      (setf (cool-ai-session-dirty session) nil)
      (when (or dirty (cool-ai-session-stale session))
        (cool-ai-thread--drawing session
          (while dirty
            (when-let* ((next (cool-ai-thread--draw session (pop dirty))))
              (cool-ai-block-put next :again t)
              (unless (memq next dirty) (push next dirty))))
          (when (cool-ai-session-stale session)
            (cool-ai-thread--draw-dock session)))
        (run-hooks 'cool-ai-thread-drawn-hook)))))

(defun cool-ai-thread-redraw (session)
  "Draw all of SESSION again."
  (dolist (block (cool-ai-thread-blocks session))
    (cool-ai-block-put block :again t)
    (cool-ai-thread-touch session block))
  (cool-ai-thread-touch session)
  (cool-ai-thread-flush session))

(provide 'cool-ai-thread)
;;; cool-ai-thread.el ends here
