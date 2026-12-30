;;; cool-ai-look.el --- What cool-ai is drawn with  -*- lexical-binding: t; -*-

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

;; What cool-ai is drawn with: faces, colors, buttons, gauges and numbers.
;;
;; The colors come from the theme in use. Tints, like the background of a
;; message or of an added line, are mixed from the colors of the theme each time
;; it changes, see ‘cool-ai-look-refresh’. They only are the defaults of the
;; faces, so themes and customizations have the last word.
;;
;; All of it is text, and works in a terminal too. In a window, bars and gauges
;; are drawn to the pixel.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'subr-x)

;;;; Faces

(defgroup cool-ai-faces nil
  "How cool-ai looks."
  :group 'cool-ai)

(defvar cool-ai-look-hook nil
  "Hook run after an option changed that says how things look.")

(defun cool-ai-look-set (option value)
  "Set OPTION to VALUE, and have all that is open drawn again.
Options that say how things look are set with this."
  (set-default-toplevel-value option value)
  (run-hooks 'cool-ai-look-hook))

(defun cool-ai-look--set-color (option value)
  "Set OPTION to VALUE, and mix the colors again."
  (set-default-toplevel-value option value)
  (cool-ai-look-refresh))

(defcustom cool-ai-accent-color nil
  "The color of Claude, or nil for the one that suits the background."
  :type '(choice (const :tag "The one that suits the background" nil) color)
  :initialize #'custom-initialize-default
  :set #'cool-ai-look--set-color
  :group 'cool-ai-faces)

(defface cool-ai-accent
  '((((background dark)) :foreground "#e08a68")
    (t :foreground "#b8552f"))
  "Face for what belongs to Claude."
  :group 'cool-ai-faces)

(defface cool-ai-user '((t :inherit (bold font-lock-keyword-face)))
  "Face for the name of the user."
  :group 'cool-ai-faces)

(defface cool-ai-user-text '((t :extend t))
  "Face for the messages of the user."
  :group 'cool-ai-faces)

(defface cool-ai-dim '((t :inherit shadow))
  "Face for what matters less."
  :group 'cool-ai-faces)

(defface cool-ai-faint '((t :inherit shadow))
  "Face for what matters least, like lines and rails."
  :group 'cool-ai-faces)

(defface cool-ai-strong '((t :inherit bold))
  "Face for what matters more."
  :group 'cool-ai-faces)

(defface cool-ai-good '((t :inherit success :weight normal))
  "Face for what went well."
  :group 'cool-ai-faces)

(defface cool-ai-warn '((t :inherit warning :weight normal))
  "Face for what needs attention."
  :group 'cool-ai-faces)

(defface cool-ai-bad '((t :inherit error :weight normal))
  "Face for what went wrong."
  :group 'cool-ai-faces)

(defface cool-ai-button '((t :inherit cool-ai-accent))
  "Face for buttons."
  :group 'cool-ai-faces)

(defface cool-ai-button-main '((t :inherit (bold cool-ai-accent)))
  "Face for the button that is the usual choice."
  :group 'cool-ai-faces)

(defface cool-ai-choice '((t :inherit cool-ai-dim))
  "Face for choices that aren’t chosen."
  :group 'cool-ai-faces)

(defface cool-ai-choice-on '((t :inherit (bold cool-ai-accent)))
  "Face for the chosen one of some choices."
  :group 'cool-ai-faces)

(defface cool-ai-key '((t :inherit (help-key-binding cool-ai-dim)))
  "Face for keys."
  :group 'cool-ai-faces)

(defface cool-ai-chip '((t :inherit cool-ai-dim))
  "Face for what goes along with a message."
  :group 'cool-ai-faces)

(defface cool-ai-chip-on '((t :inherit font-lock-constant-face))
  "Face for what goes along with the next message."
  :group 'cool-ai-faces)

(defface cool-ai-verb '((t :inherit (bold font-lock-function-name-face)))
  "Face for what a step does, as in Read or Run."
  :group 'cool-ai-faces)

(defface cool-ai-verb-change '((t :inherit (bold font-lock-warning-face)))
  "Face for what a step does when it changes something."
  :group 'cool-ai-faces)

(defface cool-ai-object '((t :inherit default))
  "Face for what a step is about."
  :group 'cool-ai-faces)

(defface cool-ai-thinking '((t :inherit (italic shadow)))
  "Face for thoughts."
  :group 'cool-ai-faces)

(defface cool-ai-output '((t :inherit cool-ai-dim))
  "Face for the output of commands."
  :group 'cool-ai-faces)

(defface cool-ai-added '((t :inherit diff-added :extend t))
  "Face for added lines."
  :group 'cool-ai-faces)

(defface cool-ai-removed '((t :inherit diff-removed :extend t))
  "Face for removed lines."
  :group 'cool-ai-faces)

(defface cool-ai-added-word '((t :inherit diff-refine-added))
  "Face for what is new in an added line."
  :group 'cool-ai-faces)

(defface cool-ai-removed-word '((t :inherit diff-refine-removed))
  "Face for what is gone from a removed line."
  :group 'cool-ai-faces)

(defface cool-ai-card '((t :extend t))
  "Face for cards that ask for a decision."
  :group 'cool-ai-faces)

(defface cool-ai-code-block '((t :extend t))
  "Face for blocks of code."
  :group 'cool-ai-faces)

(defface cool-ai-bar '((t :inherit default))
  "Face for the lines at the top of a session."
  :group 'cool-ai-faces)

(defface cool-ai-ghost '((t :inherit (italic shadow)))
  "Face for what Cocreate would write."
  :group 'cool-ai-faces)

(defface cool-ai-lit '((t :inherit highlight))
  "Face for the button at point, and the one the mouse is on."
  :group 'cool-ai-faces)

(defface cool-ai-flash '((t :inherit highlight :extend t))
  "Face for what Claude just changed in a buffer."
  :group 'cool-ai-faces)

(defconst cool-ai-look-alpha
  "cool-ai is ALPHA software. Things will change and it may be unstable."
  "What is said about the state that cool-ai is in.")

;;;; Colors

(defun cool-ai-look--rgb (color fallback)
  "Return COLOR, or FALLBACK if it isn’t one, as a list of three floats."
  (or (and (stringp color)
           (not (string-prefix-p "unspecified" color))
           (color-name-to-rgb color))
      (color-name-to-rgb fallback)
      '(0.5 0.5 0.5)))

(defun cool-ai-look--background ()
  "Return the background of the theme as a list of three floats."
  (cool-ai-look--rgb (face-attribute 'default :background nil t)
                     (if (eq (frame-parameter nil 'background-mode) 'dark)
                         "black" "white")))

(defun cool-ai-look--foreground (&optional face)
  "Return the foreground of FACE as a list of three floats."
  (cool-ai-look--rgb (face-attribute (or face 'default) :foreground nil t)
                     (if (eq (frame-parameter nil 'background-mode) 'dark)
                         "white" "black")))

(defun cool-ai-look--mix (from to amount)
  "Return the color AMOUNT, 0 to 1, of the way from FROM to TO as a string.
FROM and TO are lists of three floats."
  (apply #'color-rgb-to-hex
         (append (cl-mapcar (lambda (a b) (+ (* a (- 1 amount)) (* b amount)))
                            from to)
                 '(2))))

(defun cool-ai-look--default (face &rest attributes)
  "Make ATTRIBUTES what FACE is like unless a theme or the user says more."
  (face-spec-set face (list (cons t attributes)) 'face-defface-spec))

(defun cool-ai-look-refresh (&rest _)
  "Mix the tints of the faces from the colors of the theme."
  (let* ((back (cool-ai-look--background))
         (fore (cool-ai-look--foreground))
         (dark (< (apply #'+ back) 1.5))
         (accent (cool-ai-look--rgb cool-ai-accent-color
                                    (if dark "#e08a68" "#b8552f")))
         (green (cool-ai-look--rgb (if dark "#3fb950" "#1a7f37") "green"))
         (red (cool-ai-look--rgb (if dark "#f85149" "#cf222e") "red"))
         (amber (cool-ai-look--foreground 'warning)))
    (cl-flet ((tint (color amount) (cool-ai-look--mix back color amount)))
      (cool-ai-look--default 'cool-ai-accent
                             :foreground (cool-ai-look--mix accent accent 0))
      (cool-ai-look--default 'cool-ai-user-text
                             :background (tint fore 0.07) :extend t)
      (cool-ai-look--default 'cool-ai-dim :foreground (tint fore 0.62))
      (cool-ai-look--default 'cool-ai-faint :foreground (tint fore 0.28))
      (cool-ai-look--default 'cool-ai-code-block
                             :background (tint fore 0.045) :extend t)
      (cool-ai-look--default 'cool-ai-card :background (tint amber 0.09)
                             :extend t)
      (cool-ai-look--default 'cool-ai-added :background (tint green 0.15)
                             :extend t)
      (cool-ai-look--default 'cool-ai-removed :background (tint red 0.15)
                             :extend t)
      (cool-ai-look--default 'cool-ai-added-word :background (tint green 0.42))
      (cool-ai-look--default 'cool-ai-removed-word :background (tint red 0.42))
      (cool-ai-look--default 'cool-ai-flash :background (tint accent 0.28)
                             :extend t)
      (cool-ai-look--default 'cool-ai-lit :background (tint accent 0.28))
      (cool-ai-look--default 'cool-ai-ghost :slant 'italic
                             :foreground (tint fore 0.45))
      (cool-ai-look--default 'cool-ai-bar :foreground (tint fore 0.85)
                             :background (tint fore 0.05)
                             :box (list :line-width '(1 . 5)
                                        :color (tint fore 0.05))))))

(defun cool-ai-look-setup ()
  "Keep the colors of cool-ai in line with the theme from now on."
  (unless (memq #'cool-ai-look-refresh enable-theme-functions)
    (add-hook 'enable-theme-functions #'cool-ai-look-refresh)
    (add-hook 'disable-theme-functions #'cool-ai-look-refresh)
    (cool-ai-look-refresh)))

(defun cool-ai-look-pulse (&optional face)
  "Return a face for something alive now, breathing in the color of FACE.
FACE is ‘cool-ai-accent’ by default. Call this again and again."
  (let ((phase (* 0.5 (1+ (sin (* 2 float-pi (/ (float-time) 1.7)))))))
    (list :foreground
          (cool-ai-look--mix
           (cool-ai-look--foreground (or face 'cool-ai-accent))
           (cool-ai-look--background)
           (* 0.72 phase)))))

;;;; Buttons

(defun cool-ai-button-press (&optional event)
  "Do what the button at point, or the one clicked on by EVENT, says."
  (interactive (list last-nonmenu-event))
  (let* ((posn (and (consp event) (event-start event)))
         (string (and posn (posn-string posn)))
         (action (cond (string (get-text-property (cdr string) 'cool-ai-action
                                                  (car string)))
                       ((and posn (posn-point posn))
                        (with-current-buffer (window-buffer (posn-window posn))
                          (get-char-property (posn-point posn)
                                             'cool-ai-action)))
                       (t (get-char-property (point) 'cool-ai-action)))))
    (when (and posn (window-live-p (posn-window posn)))
      (select-window (posn-window posn)))
    ;; Whatever it asks is asked in Emacs, not in windows of the system.
    (let ((use-dialog-box nil) (use-file-dialog nil))
      (if action (funcall action)
        (user-error "There is no button here")))))

(defvar cool-ai-button-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'cool-ai-button-press)
    (dolist (area '(nil header-line tab-line mode-line))
      (define-key map (vconcat (and area (list area)) [mouse-1])
                  #'cool-ai-button-press)
      (define-key map (vconcat (and area (list area)) [down-mouse-1])
                  #'ignore))
    map)
  "Keys and clicks on the buttons of cool-ai.")

(defun cool-ai-link-text (label action &optional help face)
  "Return LABEL as text that calls ACTION when clicked, or on RET.
HELP is shown when the mouse is on it. FACE is added to the text."
  (let ((text (copy-sequence label)))
    (when face (add-face-text-property 0 (length text) face t text))
    (add-text-properties
     0 (length text)
     ;; Each has its own list, so that two side by side don’t light up as one.
     (list 'cool-ai-action action 'keymap cool-ai-button-map
           'mouse-face (list 'cool-ai-lit) 'pointer 'hand
           'help-echo (or help label) 'rear-nonsticky t)
     text)
    text))

(defvar-local cool-ai-look--light nil
  "Overlay on the button at point in this buffer.")

(defun cool-ai-look-light ()
  "Light up the button at point, as the mouse would."
  (let ((face (get-text-property (point) 'mouse-face)))
    (cond
     ((and face (get-text-property (point) 'cool-ai-action))
      (let ((start (if (and (> (point) (point-min))
                            (eq face (get-text-property (1- (point))
                                                        'mouse-face)))
                       (previous-single-property-change
                        (point) 'mouse-face nil (point-min))
                     (point)))
            (end (next-single-property-change (point) 'mouse-face
                                              nil (point-max))))
        (if (overlayp cool-ai-look--light)
            (move-overlay cool-ai-look--light start end)
          (setq cool-ai-look--light (make-overlay start end)))
        (overlay-put cool-ai-look--light 'evaporate t)
        (overlay-put cool-ai-look--light 'face face)))
     (cool-ai-look--light
      (delete-overlay cool-ai-look--light)
      (setq cool-ai-look--light nil)))))

(defun cool-ai-look-whole (text)
  "Return TEXT with spaces that no line ends at.
Only where they look like spaces, that is in sessions and panels."
  (if nobreak-char-display text (string-replace " " "\u00a0" text)))

(cl-defun cool-ai-button (label action &key help key main)
  "Return a button that says LABEL and calls ACTION.
HELP is shown when the mouse is on it. KEY is the key that does the
same, shown along. MAIN is non-nil for the usual choice."
  (cool-ai-link-text
   (concat (propertize "[" 'face 'cool-ai-faint)
           (when key (concat (propertize key 'face 'cool-ai-dim) " "))
           (propertize (cool-ai-look-whole label)
                       'face (if main 'cool-ai-button-main 'cool-ai-button))
           (propertize "]" 'face 'cool-ai-faint))
   action help))

(defun cool-ai-choices (choices current function)
  "Return CHOICES as text to choose from, with CURRENT chosen.
Each choice is (VALUE LABEL [HELP]). FUNCTION is called with the
value of the choice that is clicked."
  (mapconcat
   (lambda (choice)
     (let ((on (equal (car choice) current)))
       (cool-ai-link-text
        (cool-ai-look-whole (concat (if on "● " "○ ") (nth 1 choice)))
        (lambda () (funcall function (car choice)))
        (nth 2 choice)
        (if on 'cool-ai-choice-on 'cool-ai-choice))))
   choices "  "))

;;;; Bars, gauges and lines

(defun cool-ai-look-bar (face &optional width)
  "Return a bar in the foreground of FACE, WIDTH pixels wide.
It is as high as its line, whatever that has in it."
  (if (display-graphic-p)
      (propertize " " 'face (list :background (face-foreground face nil t))
                  'display (list 'space :width (list (or width 3))))
    (propertize "│" 'face face)))

(defun cool-ai-look-prefix (face &optional indent back)
  "Return a prefix for lines: a bar in the color of FACE and a gap.
The gap ends INDENT columns after the edge, 2 by default. BACK is a
face with the background for it."
  (let ((indent (or indent 2)))
    (concat (if face (cool-ai-look-bar face)
              (propertize " " 'display
                          (if (display-graphic-p) '(space :width (3)) " ")))
            (propertize " " 'face back 'display
                        (list 'space :width
                              (if (display-graphic-p)
                                  (list (- (* indent (frame-char-width)) 3))
                                (max 1 (1- indent))))))))

(defun cool-ai-look-gauge (fraction columns &optional face)
  "Return a gauge COLUMNS wide that is full to FRACTION, 0 to 1.
FACE is the color of what is full, by default one that shows how
bad that is."
  (let* ((fraction (max 0.0 (min 1.0 (float fraction))))
         (face (or face (cond ((< fraction 0.7) 'cool-ai-good)
                              ((< fraction 0.9) 'cool-ai-warn)
                              (t 'cool-ai-bad))))
         ;; Counted in halves of a column. Anything at all shows.
         (halves (max (if (> fraction 0) 1 0)
                      (round (* 2 columns fraction))))
         (full (/ halves 2))
         (half (= 1 (% halves 2))))
    (concat (propertize (concat (make-string full ?━) (and half "╸"))
                        'face face)
            (propertize (make-string (- columns full (if half 1 0)) ?━)
                        'face 'cool-ai-faint))))

(defun cool-ai-look-rule (&optional face alone)
  "Return a thin line across the window, in the color of FACE.
With ALONE non-nil it needs hardly any room on a graphical display.
Nothing else may be on its line then, not even a prefix."
  (let ((face (or face 'cool-ai-faint)))
    (if (and alone (display-graphic-p))
        (propertize " " 'face (list :background (face-foreground face nil t))
                    'display '(space :align-to right :height (1) :ascent (1)))
      (propertize " " 'face (list :inherit face :strike-through t)
                  'display '(space :align-to right)))))

(defun cool-ai-look-right (text)
  "Return a space that puts TEXT, which must follow, at the right."
  ;; Room is left for the end of the line, or it would go over the edge. In
  ;; a terminal the line between two windows is part of the left one.
  (concat (propertize
           " " 'display
           `(space :align-to
                   (- right ,(if (display-graphic-p)
                                 (list (1+ (string-pixel-width text)))
                               (+ 2 (string-width text))))))
          text))

;;;; Numbers

(defun cool-ai-format-count (number)
  "Return NUMBER in a short way, as in 940, 12.3k or 1.2M."
  (cond ((null number) "0")
        ((< number 1000) (format "%d" number))
        ((< number 9950) (format "%.1fk" (/ number 1000.0)))
        ((< number 999500) (format "%.0fk" (/ number 1000.0)))
        (t (format "%.1fM" (/ number 1000000.0)))))

(defun cool-ai-format-cost (dollars)
  "Return DOLLARS as text."
  (cond ((or (null dollars) (<= dollars 0)) "$0")
        ((< dollars 0.00995) (format "$%.4f" dollars))
        ((< dollars 100) (format "$%.2f" dollars))
        (t (format "$%.0f" dollars))))

(defun cool-ai-format-time (seconds)
  "Return SECONDS in a short way, as in 0.4s, 12s, 3m 20s or 2h 5m.
An integer has no part of a second."
  (cond ((and (floatp seconds) (< seconds 9.95)) (format "%.1fs" seconds))
        ((< seconds 60) (format "%ds" (round seconds)))
        ((< seconds 3600) (format "%dm %ds" (/ (floor seconds) 60)
                                  (% (floor seconds) 60)))
        ((< seconds 86400) (format "%dh %dm" (/ (floor seconds) 3600)
                                   (% (/ (floor seconds) 60) 60)))
        (t (format "%dd %dh" (/ (floor seconds) 86400)
                   (% (/ (floor seconds) 3600) 24)))))

(defun cool-ai-format-ago (time)
  "Return how long ago TIME, in seconds since 1970, was."
  (let ((seconds (- (float-time) time)))
    (cond ((< seconds 60) "just now")
          ((< seconds 3600) (format "%d min ago" (/ seconds 60)))
          ((< seconds 86400) (format "%d h ago" (/ seconds 3600)))
          ((< seconds 604800) (format "%d days ago" (/ seconds 86400)))
          (t (format-time-string "%Y-%m-%d" time)))))

(defun cool-ai-plural (number noun)
  "Return NUMBER and NOUN, with an s unless the number is one."
  (format "%s %s%s" (cool-ai-format-count number) noun
          (if (eql number 1) "" "s")))

(defun cool-ai-look-path (file width)
  "Return the name of FILE for people, at most WIDTH wide.
If it is longer, the directories at its start are left out."
  (let* ((name (abbreviate-file-name file))
         (parts (string-split name "/")))
    ;; The last part of a directory is empty, the one before it stays too.
    (while (and (> (string-width name) width)
                (length> parts (if (equal (car (last parts)) "") 2 1)))
      (pop parts)
      (setq name (concat "…/" (string-join parts "/"))))
    (truncate-string-to-width name width nil nil "…")))

(defun cool-ai-one-line (text &optional width)
  "Return the first line of TEXT with anything in it, at most WIDTH wide."
  (truncate-string-to-width
   (string-trim (car (split-string (string-trim-left (or text "")) "\n")))
   (or width 80) nil nil "…"))

;;;; Choosing

(defun cool-ai-menu--draw (choices keys index)
  "Fill the menu in this buffer with CHOICES, chosen by KEYS.
The one with the number INDEX is marked."
  (let ((inhibit-read-only t) (number 0)
        (width (apply #'max (mapcar (lambda (choice)
                                      (string-width (car choice)))
                                    choices))))
    (erase-buffer)
    (pcase-dolist (`(,label ,_value ,help ,current . ,_) choices)
      (let ((line (concat "  " (propertize (string (nth number keys))
                                           'face 'cool-ai-button-main)
                          "  " (cond (current
                                      (propertize "● " 'face 'cool-ai-accent))
                                     ((seq-some (lambda (choice)
                                                  (nth 3 choice))
                                                choices)
                                      "  ")
                                     (t ""))
                          (string-pad label width)
                          (propertize (concat "   " help "\n")
                                      'face 'cool-ai-dim))))
        (when (= number index)
          (add-face-text-property 0 (length line)
                                  '(:inherit cool-ai-lit :extend t) t line))
        (insert (propertize line 'cool-ai-number number 'mouse-face
                            (list 'cool-ai-lit) 'pointer 'hand))
        (cl-incf number)))
    (delete-char -1)
    (goto-char (point-min))))

(defun cool-ai-menu--keys (choices)
  "Return the keys for CHOICES, characters: their own, or a free one."
  (let ((free (seq-difference (append "123456789abcdefghijklmnopqrstuvwxyz" nil)
                              (delq nil (mapcar (lambda (choice)
                                                  (nth 4 choice))
                                                choices)))))
    (mapcar (lambda (choice) (or (nth 4 choice) (pop free))) choices)))

(defun cool-ai-menu (title choices)
  "Show CHOICES at the bottom of the frame, and return the value of one.
Each is (LABEL VALUE [HELP] [CURRENT] [KEY]), where CURRENT is
non-nil for the one that holds now. The key before it, a click, or
RET on the marked line takes one. TITLE says what this is about."
  (let* ((origin (selected-window))
         (keys (cool-ai-menu--keys choices))
         (index (or (seq-position choices nil
                                  (lambda (choice _) (nth 3 choice)))
                    0))
         (buffer (generate-new-buffer " *cool-ai menu*" t))
         (window nil) (chosen nil))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq-local mode-line-format nil cursor-type nil truncate-lines t
                        header-line-format
                        (concat "  " (propertize (string-replace "%" "%%" title)
                                                 'face 'cool-ai-strong)
                                (cool-ai-look-right
                                 (propertize "C-g closes this  "
                                             'face 'cool-ai-faint))))
            (dolist (face '(header-line header-line-active
                                        header-line-inactive))
              (when (facep face) (face-remap-add-relative face 'cool-ai-bar)))
            (cool-ai-menu--draw choices keys index))
          (setq window (display-buffer
                        buffer '(display-buffer-at-bottom
                                 (window-height . fit-window-to-buffer)
                                 (inhibit-same-window . t) (dedicated . t))))
          (while (null chosen)
            (let* ((event (read-key))
                   (posn (and (mouse-event-p event) (event-end event)))
                   (step (pcase event
                           ((or 'down ?\C-n ?\t) 1)
                           ((or 'up ?\C-p 'backtab) -1))))
              (cond
               (posn
                ;; Clicks elsewhere close it, like that of a menu.
                (when (memq (event-basic-type event) '(mouse-1 mouse-2 mouse-3))
                  (if (eq (posn-window posn) window)
                      (when-let* ((point (posn-point posn))
                                  ((integerp point))
                                  (number (get-text-property
                                           point 'cool-ai-number buffer)))
                        (setq chosen (nth number choices)))
                    (signal 'quit nil))))
               (step (setq index (mod (+ index step) (length choices)))
                     (with-current-buffer buffer
                       (cool-ai-menu--draw choices keys index)))
               ((memq event '(return ?\r ?\n))
                (setq chosen (nth index choices)))
               ((seq-position keys event #'eql)
                (setq chosen (nth (seq-position keys event #'eql) choices)))
               ((memq event '(?\C-g ?\e escape ?q)) (signal 'quit nil))
               (t (message "Press one of the keys, or C-g"))))))
      (when (window-live-p window) (quit-restore-window window 'kill))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (when (window-live-p origin) (select-window origin)))
    (nth 1 chosen)))

(defun cool-ai--unique (choices)
  "Return CHOICES with a number at each label that was there before."
  (let ((seen nil))
    (mapcar (lambda (choice)
              (let ((count (cl-incf (alist-get (car choice) seen
                                               0 nil #'equal))))
                (if (= count 1) choice
                  (cons (format "%s (%d)" (car choice) count) (cdr choice)))))
            choices)))

(defun cool-ai-pick (prompt choices)
  "Let the user choose one of CHOICES, and return its value.
Each is as for ‘cool-ai-menu’, which this is, with PROMPT as its
title. For a click it is a menu where the mouse is, and for many
choices a question in the minibuffer."
  (cond
   ((mouse-event-p last-nonmenu-event)
    (x-popup-menu
     t (list prompt
             (cons ""
                   (mapcar (pcase-lambda (`(,label ,value ,help ,current . ,_))
                             (cons (concat (if current "● " "○ ") label
                                           (and help (concat "   " help)))
                                   value))
                           choices)))))
   ((length< choices 20) (cool-ai-menu prompt choices))
   (t
    (let* ((choices (cool-ai--unique choices))
           (completion-ignore-case t)
           (completion-extra-properties
            (list :annotation-function
                  (lambda (label)
                    (when-let* ((help (nth 2 (assoc label choices))))
                      (concat "  " (propertize help 'face
                                               'completions-annotations))))
                  :display-sort-function #'identity))
           (current (car (seq-find (lambda (choice) (nth 3 choice)) choices))))
      (nth 1 (assoc (minibuffer-with-setup-hook
                        ;; There are spaces in the labels.
                        (lambda ()
                          (use-local-map
                           (make-composed-keymap (define-keymap
                                                   "SPC" #'self-insert-command)
                                                 (current-local-map))))
                      (completing-read
                       (format "%s%s: " prompt
                               (if current (format " (now %s)" current) ""))
                       choices nil t nil nil current))
                    choices))))))

(provide 'cool-ai-look)
;;; cool-ai-look.el ends here
