;;; cool-ai-steps.el --- How the steps look  -*- lexical-binding: t; -*-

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

;; How the steps of Claude look.
;;
;; A step is one use of a tool: reading a file, running a command, a search, a
;; change. Each shows as one line that says what it does and what came of it,
;; and most have more to show below: the changed lines, the output, the results.
;;
;; ‘cool-ai-step-line’ is that line, and ‘cool-ai-step-body’ is what is below.
;; ‘cool-ai-step-kinds’ says which function knows about which tool. A kind is a
;; function that is called with a step and returns a property list:
;;
;;   :verb     what it does, as in Read
;;   :object   what it is about, as in the name of the file
;;   :fit      function that returns that in as many columns as it is given
;;   :code     the command it runs
;;   :why      what that is for
;;   :note     what came of it, as in 120 lines
;;   :change   non-nil if it changes something
;;   :look     non-nil if it only looks, such steps are gathered in one line
;;   :body     a function that returns what is below, or nil
;;   :open     non-nil to show what is below without being asked
;;
;; Nothing here knows of sessions, so all of it works for old ones as well.

;;; Code:

(require 'cl-lib)
(require 'ansi-color)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'cool-ai-claude)
(require 'cool-ai-look)
(require 'cool-ai-markdown)

;;;; Options

(defgroup cool-ai-steps nil
  "How the steps of Claude look."
  :group 'cool-ai)

(defcustom cool-ai-step-lines 16
  "How many lines of a step show before the rest hides behind a button."
  :type 'natnum
  :initialize #'custom-initialize-default
  :set #'cool-ai-look-set)

(defcustom cool-ai-diff-lines 60
  "How many lines of a change show before the rest hides behind a button."
  :type 'natnum
  :initialize #'custom-initialize-default
  :set #'cool-ai-look-set)

(defcustom cool-ai-diff-numbers t
  "If non-nil, changes show the numbers of the lines."
  :type 'boolean
  :initialize #'custom-initialize-default
  :set #'cool-ai-look-set)

;;;; Steps

(cl-defstruct (cool-ai-step (:constructor cool-ai-step-make) (:copier nil))
  "One use of a tool."
  (id nil :documentation "The id of the tool call.")
  (name nil :documentation "The name of the tool.")
  (input nil :documentation "Its arguments, an object of JSON.")
  (json nil :documentation "The arguments as far as they came, as text.")
  (state 'writing
         :documentation "One of writing, waiting, running, done, failed,
denied and stopped.")
  (output nil :documentation "What Claude got back, as text.")
  (images nil :documentation "The pictures in the output, as (TYPE . DATA).")
  (result nil :documentation "The same with more in it, an object of JSON.")
  (started nil :documentation "When it started.")
  (ended nil :documentation "When it ended.")
  (progress nil :documentation "What it says of itself while it runs.")
  (task nil :documentation "The id of its task, if it runs beside.")
  (background nil :documentation "Non-nil if it runs beside.")
  (directory nil :documentation "The directory it was done in.")
  (note nil :documentation "What the user decided about it, as text."))

(defun cool-ai-step-active-p (step)
  "Return non-nil if STEP isn’t over."
  (memq (cool-ai-step-state step) '(writing waiting running)))

(defun cool-ai-step-get (step &rest keys)
  "Return what is in the arguments of STEP at KEYS."
  (or (apply #'cool-ai-get (cool-ai-step-input step) keys)
      ;; They may still be coming.
      (and (cool-ai-step-json step) (null (cdr keys))
           (cool-ai-step--peek (cool-ai-step-json step) (car keys)))))

(defun cool-ai-step--peek (json key)
  "Return the text at KEY in JSON, which isn’t whole yet, or nil."
  (when (string-match (format "\"%s\"[ \t\n]*:[ \t\n]*\""
                              (regexp-quote (substring (symbol-name key) 1)))
                      json)
    (let* ((start (match-end 0)) (pos start) (end nil))
      (while (and (null end) (setq pos (string-match "[\"\\]" json pos)))
        (if (eq (aref json pos) ?\\) (setq pos (min (+ pos 2) (length json)))
          (setq end pos)))
      (let ((text (substring json start end)))
        ;; A sign at the end that isn’t whole would break it.
        (unless end
          (setq text (replace-regexp-in-string
                      "\\\\\\(?:u[0-9a-fA-F]\\{0,3\\}\\)?\\'" "" text)))
        (condition-case nil
            (json-parse-string (concat "\"" text "\""))
          (error nil))))))

(defun cool-ai-step-result-get (step &rest keys)
  "Return what is in the result of STEP at KEYS."
  (let ((result (cool-ai-step-result step)))
    (and (consp result) (apply #'cool-ai-get result keys))))

(defun cool-ai-step-file (step)
  "Return the file that STEP is about, or nil."
  (when-let* ((file (or (cool-ai-step-get step :file_path)
                        (cool-ai-step-get step :notebook_path))))
    (expand-file-name file (cool-ai-step-directory step))))

(defun cool-ai-step-server-tool (step)
  "Return (SERVER . TOOL) if STEP uses a tool of a server, or nil."
  (when (string-match "\\`mcp__\\(.+?\\)__\\(.+\\)\\'"
                      (or (cool-ai-step-name step) ""))
    (cons (match-string 1 (cool-ai-step-name step))
          (match-string 2 (cool-ai-step-name step)))))

(defun cool-ai-step-seconds (step)
  "Return how long STEP took, or takes until now."
  (if (cool-ai-step-started step)
      (- (or (cool-ai-step-ended step) (float-time))
         (cool-ai-step-started step))
    0))

;;;; Text

(defun cool-ai-clean-output (text)
  "Return TEXT, the output of a program, with its colors as faces.
What a terminal would do with the cursor is done to it."
  (let ((text (string-replace "\r\n" "\n" text)))
    (when (string-search "\r" text)
      ;; Only the last state of a line that was written over and over.
      (setq text (replace-regexp-in-string "^[^\n]*\r\\([^\r\n]\\)" "\\1"
                                           text)))
    (when (string-search "\b" text)
      (setq text (replace-regexp-in-string ".\b" "" text)))
    (when (string-search "\e" text)
      (setq text (replace-regexp-in-string
                  (rx "\e" (or (: "]" (* (not (any "\a\e"))) (or "\a" "\e\\"))
                               (: (any "()") (any "A-Z0-9"))
                               (any "=>78")))
                  "" text))
      (let ((ansi-color-context nil))
        (setq text (ansi-color-apply text)))
      ;; Each part keeps its color as a real face.
      (let ((pos 0))
        (while (< pos (length text))
          (let ((next (or (next-single-property-change pos 'font-lock-face
                                                       text)
                          (length text)))
                (face (get-text-property pos 'font-lock-face text)))
            (when face (put-text-property pos next 'face face text))
            (setq pos next)))))
    text))

(defun cool-ai-step-more (count noun action)
  "Return a line that says COUNT more of NOUN are hidden.
ACTION shows them."
  (concat (cool-ai-link-text (format "… %s more" (cool-ai-plural count noun))
                             action "Show all of it" 'cool-ai-dim)
          "\n"))

(defun cool-ai-step-cut (text limit action &optional tail)
  "Return the first LIMIT lines of TEXT, and a button for the rest.
ACTION is what the button does, nil for all of TEXT. With TAIL
non-nil the last lines are the ones that show."
  (let* ((lines (split-string (string-trim-right text "\n+") "\n"))
         (count (length lines)))
    (cond ((or (null action) (<= count (+ limit 2)))
           (concat (string-join lines "\n") "\n"))
          (tail (concat (cool-ai-step-more (- count limit) "line" action)
                        (string-join (last lines limit) "\n") "\n"))
          (t (concat (string-join (seq-take lines limit) "\n") "\n"
                     (cool-ai-step-more (- count limit) "line" action))))))

(defun cool-ai-step--output (text limit action &optional tail)
  "Return TEXT, output, dimmed, cut to LIMIT lines as ‘cool-ai-step-cut’ does.
ACTION and TAIL are as there."
  (if (string-blank-p text) ""
    (let ((text (cool-ai-step-cut (cool-ai-clean-output text) limit action
                                  tail)))
      (add-face-text-property 0 (length text) 'cool-ai-output t text)
      text)))

(defun cool-ai-step--without-system (text)
  "Return TEXT without what the system adds for Claude alone."
  (string-trim-right
   (replace-regexp-in-string
    "\n*<system-reminder>\\(?:.\\|\n\\)*?</system-reminder>\n*" "\n" text)))

;;;; Changes

(defun cool-ai-diff-count (hunks)
  "Return (ADDED . REMOVED), the numbers of lines that HUNKS change."
  (let ((added 0) (removed 0))
    (seq-doseq (hunk hunks)
      (seq-doseq (line (cool-ai-get hunk :lines))
        (cond ((string-prefix-p "+" line) (cl-incf added))
              ((string-prefix-p "-" line) (cl-incf removed)))))
    (cons added removed)))

(defun cool-ai-diff-count-text (added removed)
  "Return text that says how many lines were ADDED and REMOVED."
  (string-join
   (delq nil
         (list (and (> added 0)
                    (propertize (format "+%d" added) 'face 'cool-ai-good))
               (and (> removed 0)
                    (propertize (format "−%d" removed) 'face 'cool-ai-bad))))
   " "))

(defun cool-ai-diff-make (old new &optional context)
  "Return the hunks that turn the text OLD into NEW, as claude has them.
CONTEXT is how many lines around a change belong to it, 3 by default."
  (let ((context (or context 3))
        ;; The one of the buffer may be gone, or on another machine.
        (default-directory temporary-file-directory)
        (file-a (make-temp-file "cool-ai-a"))
        (file-b (make-temp-file "cool-ai-b"))
        (coding-system-for-write 'utf-8-unix)
        (coding-system-for-read 'utf-8-unix))
    (unwind-protect
        (progn
          (let ((write-region-inhibit-fsync t))
            (write-region old nil file-a nil 'silent)
            (write-region new nil file-b nil 'silent))
          (with-temp-buffer
            (call-process "diff" nil t nil (format "-U%d" context)
                          file-a file-b)
            (goto-char (point-min))
            (let ((hunks nil))
              (while (re-search-forward
                      (rx bol "@@ -" (group (+ digit)) (? "," (group (+ digit)))
                          " +" (group (+ digit)) (? "," (group (+ digit)))
                          " @@" (* nonl) "\n")
                      nil t)
                (let* ((number (lambda (n default)
                                 (if (match-string n)
                                     (string-to-number (match-string n))
                                   default)))
                       (hunk (list :oldStart (funcall number 1 1)
                                   :oldLines (funcall number 2 1)
                                   :newStart (funcall number 3 1)
                                   :newLines (funcall number 4 1)))
                       (start (point))
                       (end (if (re-search-forward "^@@ " nil t)
                                (progn (beginning-of-line) (point))
                              (goto-char (point-max)))))
                  (push (nconc hunk
                               (list :lines
                                     (vconcat
                                      (split-string
                                       (string-remove-suffix
                                        "\n" (buffer-substring start end))
                                       "\n"))))
                        hunks)))
              (vconcat (nreverse hunks)))))
      (delete-file file-a)
      (delete-file file-b))))

(defun cool-ai-diff-words (old new)
  "Return (OLD . NEW) with what differs between the two lines marked."
  (let* ((split (lambda (text)
                  (let ((pos 0) (parts nil))
                    (while (string-match "[[:alnum:]_]+\\|[ \t]+\\|." text pos)
                      (push (match-string 0 text) parts)
                      (setq pos (match-end 0)))
                    (vconcat (nreverse parts)))))
         (a (funcall split old)) (b (funcall split new))
         (n (length a)) (m (length b)))
    (if (or (> (* n m) 40000) (zerop n) (zerop m))
        (cons old new)
      ;; The longest common subsequence of the words.
      (let ((table (make-vector (1+ n) nil)))
        (dotimes (i (1+ n)) (aset table i (make-vector (1+ m) 0)))
        (cl-loop
         for i from (1- n) downto 0 do
         (cl-loop
          for j from (1- m) downto 0 do
          (aset (aref table i) j
                (if (equal (aref a i) (aref b j))
                    (1+ (aref (aref table (1+ i)) (1+ j)))
                  (max (aref (aref table (1+ i)) j)
                       (aref (aref table i) (1+ j)))))))
        (let ((i 0) (j 0) (out-a nil) (out-b nil) (same 0))
          (while (or (< i n) (< j m))
            (cond
             ((and (< i n) (< j m) (equal (aref a i) (aref b j)))
              (cl-incf same (length (aref a i)))
              (push (aref a i) out-a) (push (aref b j) out-b)
              (cl-incf i) (cl-incf j))
             ((and (< i n)
                   (or (= j m)
                       (>= (aref (aref table (1+ i)) j)
                           (aref (aref table i) (1+ j)))))
              (push (propertize (aref a i) 'face 'cool-ai-removed-word) out-a)
              (cl-incf i))
             (t (push (propertize (aref b j) 'face 'cool-ai-added-word) out-b)
                (cl-incf j))))
          ;; Lines with nothing in common are better without marks.
          (if (< (* 3 same) (max (length old) (length new)))
              (cons old new)
            (cons (apply #'concat (nreverse out-a))
                  (apply #'concat (nreverse out-b)))))))))

(defun cool-ai-diff--fontify (lines mode)
  "Return LINES, strings, with the faces of MODE."
  (if (null mode) lines
    (split-string (cool-ai-fontify (string-join lines "\n") mode) "\n")))

(defun cool-ai-diff-text (hunks &optional file limit action)
  "Return HUNKS, as claude has them, as text with colors.
FILE gives the mode for the code, and lines go there when clicked.
Only LIMIT lines show, with a button that calls ACTION for more."
  (let* ((mode (cool-ai-file-mode file))
         (count 0) (hidden 0) (parts nil) (first t)
         (digits (length (number-to-string
                          (cl-loop for hunk across (vconcat hunks) maximize
                                   (+ (or (cool-ai-get hunk :newStart) 0)
                                      (or (cool-ai-get hunk :newLines) 0)))))))
    (seq-doseq (hunk hunks)
      (let* ((lines (seq-remove (lambda (line) (string-prefix-p "\\" line))
                                (append (cool-ai-get hunk :lines) nil)))
             (kinds (mapcar (lambda (line)
                              (if (string-empty-p line) ?\s (aref line 0)))
                            lines))
             (texts (mapcar (lambda (line)
                              (if (string-empty-p line) "" (substring line 1)))
                            lines))
             ;; Fontified as a whole each, so that strings and comments over
             ;; several lines come out right.
             (new (cool-ai-diff--fontify
                   (cl-loop for text in texts for kind in kinds
                            unless (eq kind ?-) collect text)
                   mode))
             (old (cool-ai-diff--fontify
                   (cl-loop for text in texts for kind in kinds
                            unless (eq kind ?+) collect text)
                   mode))
             (new-line (or (cool-ai-get hunk :newStart) 1))
             (old-line (or (cool-ai-get hunk :oldStart) 1))
             (rows nil))
        ;; Each row is (KIND NUMBER TEXT PLACE).
        (dolist (kind kinds)
          (pcase kind
            (?+ (push (list kind new-line (pop new) new-line) rows)
                (cl-incf new-line))
            (?- (push (list kind old-line (pop old) new-line) rows)
                (cl-incf old-line))
            (_ (pop old)
               (push (list ?\s new-line (pop new) new-line) rows)
               (cl-incf new-line) (cl-incf old-line))))
        (setq rows (cool-ai-diff--pair (nreverse rows)))
        (unless first
          (push (concat (propertize "⋯" 'face 'cool-ai-faint) "\n") parts))
        (setq first nil)
        (dolist (row rows)
          (if (and limit action (>= count limit)) (cl-incf hidden)
            (cl-incf count)
            (push (cool-ai-diff--row row digits file) parts)))))
    (concat (apply #'concat (nreverse parts))
            (when (> hidden 0) (cool-ai-step-more hidden "line" action)))))

(defun cool-ai-diff--pair (rows)
  "Return ROWS with the words marked that differ between old and new lines.
Only where as many lines were added as were removed right before."
  (let ((rest rows))
    (while rest
      (if (not (eq (car (car rest)) ?-)) (pop rest)
        (let ((old nil) (new nil))
          (while (eq (car (car rest)) ?-) (push (pop rest) old))
          (while (eq (car (car rest)) ?+) (push (pop rest) new))
          (when (= (length old) (length new))
            (cl-loop
             for a in old for b in new do
             (let ((pair (cool-ai-diff-words (nth 2 a) (nth 2 b))))
               (setf (nth 2 a) (cool-ai-diff--merge (nth 2 a) (car pair))
                     (nth 2 b) (cool-ai-diff--merge (nth 2 b) (cdr pair)))))))))
    rows))

(defun cool-ai-diff--merge (text marks)
  "Return TEXT with the marks of words in MARKS, the same text."
  (let ((text (copy-sequence text)) (pos 0))
    (while (< pos (length marks))
      (let ((next (or (next-single-property-change pos 'face marks)
                      (length marks)))
            (face (get-text-property pos 'face marks)))
        (when (memq face '(cool-ai-added-word cool-ai-removed-word))
          (add-face-text-property pos next face nil text))
        (setq pos next)))
    text))

(defun cool-ai-diff--row (row digits file)
  "Return the text for ROW, a line of a change, with DIGITS for its number.
A click goes to the line in FILE."
  (pcase-let* ((`(,kind ,number ,text ,place) row)
               (face (pcase kind (?+ 'cool-ai-added) (?- 'cool-ai-removed)
                            (_ 'cool-ai-code-block)))
               (sign (pcase kind (?+ "+") (?- "−") (_ " ")))
               (margin (propertize
                        (if cool-ai-diff-numbers
                            (format (format "%%%dd %%s " digits) number sign)
                          (concat sign " "))
                        'face (list (pcase kind (?+ 'cool-ai-good)
                                           (?- 'cool-ai-bad)
                                           (_ 'cool-ai-faint))
                                    face)))
               (line (concat (string-replace "\t" "        " (or text ""))
                             "\n")))
    (add-face-text-property 0 (length line) face t line)
    (add-text-properties
     0 (length line)
     (list 'line-prefix margin
           'wrap-prefix (propertize (make-string (length margin) ?\s)
                                    'face face))
     line)
    (when file
      (put-text-property 0 (length line) 'cool-ai-place (cons file place) line))
    line))

(defun cool-ai-step-hunks (step)
  "Return the hunks of the change that STEP makes or made."
  (let ((patch (cool-ai-step-result-get step :structuredPatch)))
    (if (and (vectorp patch) (> (length patch) 0)) patch
      (pcase (cool-ai-step-name step)
        ((or "Edit" "MultiEdit")
         (let* ((edits (or (cool-ai-step-get step :edits)
                           (vector (cool-ai-step-input step))))
                (file (cool-ai-step-file step)))
           (vconcat
            (seq-mapcat
             (lambda (edit)
               (append (cool-ai-step--edit-hunks
                        file (or (cool-ai-get edit :old_string) "")
                        (or (cool-ai-get edit :new_string) ""))
                       nil))
             edits))))
        ("Write"
         (let ((file (cool-ai-step-file step))
               (new (or (cool-ai-step-get step :content) "")))
           (cool-ai-diff-make
            (cond ((cool-ai-step-result step)
                   (or (cool-ai-step-result-get step :originalFile) ""))
                  ((and file (file-readable-p file)
                        (file-regular-p file))
                   (with-temp-buffer (insert-file-contents file)
                                     (buffer-string)))
                  (t ""))
            new)))))))

(defun cool-ai-step--edit-hunks (file old new)
  "Return the hunks for changing OLD into NEW in FILE.
The lines around and the numbers come from the file, if OLD is there."
  (let ((text (and file (file-regular-p file) (file-readable-p file)
                   (< (file-attribute-size (file-attributes file)) 3000000)
                   (with-temp-buffer (insert-file-contents file)
                                     (buffer-string))))
        (start nil))
    (if (and text (not (string-empty-p old))
             (setq start (string-search old text)))
        (cool-ai-diff-make
         text (concat (substring text 0 start) new
                      (substring text (+ start (length old)))))
      (cool-ai-diff-make old new))))

(defun cool-ai-step-ranges (step)
  "Return the lines that STEP changed, as (FIRST . LAST) for each part."
  (let ((ranges nil))
    (seq-doseq (hunk (cool-ai-step-result-get step :structuredPatch))
      (let ((line (or (cool-ai-get hunk :newStart) 1)) (first nil))
        (seq-doseq (text (cool-ai-get hunk :lines))
          (cond ((string-prefix-p "+" text)
                 (unless first (setq first line))
                 (cl-incf line))
                ((string-prefix-p "-" text) nil)
                (t (when first (push (cons first (1- line)) ranges)
                         (setq first nil))
                   (cl-incf line))))
        (when first (push (cons first (1- line)) ranges))))
    (nreverse ranges)))

;;;; Kinds

(defvar cool-ai-step-kinds nil
  "The functions that know about the tools, by the name of the tool.")

(defmacro cool-ai-define-step (names arguments &rest body)
  "Define how the tools NAMES look.
ARGUMENTS has the name for the step, and BODY returns a property
list, see the commentary of this file."
  (declare (indent 2) (debug (sexp sexp body)))
  `(let ((function (lambda ,arguments ,@body)))
     (dolist (name ',names)
       (setf (alist-get name cool-ai-step-kinds nil nil #'equal) function))))

(defun cool-ai-step--path (step &optional file line width)
  "Return the file of STEP, or FILE, as a link, at LINE.
Leave out the start of its name if it is wider than WIDTH."
  (let ((default-directory (or (cool-ai-step-directory step)
                               default-directory)))
    (if-let* ((file (or file (cool-ai-step-file step))))
        (cool-ai-file-text
         file line
         (when width (cool-ai-look-path (cool-ai-file-label file) width)))
      "")))

(defun cool-ai-step--failed-p (step)
  "Return non-nil if STEP didn’t work."
  (memq (cool-ai-step-state step) '(failed denied)))

(cool-ai-define-step ("Read") (step)
  (let* ((file (cool-ai-step-result-get step :file))
         (type (cool-ai-step-result-get step :type))
         (first (or (cool-ai-step-get step :offset)
                    (cool-ai-get file :startLine)))
         (count (cool-ai-get file :numLines))
         (total (cool-ai-get file :totalLines))
         (lines (if (and (integerp first) (> first 1))
                    (propertize (format ":%d–%s" first
                                        (if count (+ first count -1) ""))
                                'face 'cool-ai-dim)
                  ""))
         (object (lambda (&optional width)
                   (concat (cool-ai-step--path
                            step nil (and (integerp first) first)
                            (and width (- width (string-width lines))))
                           lines))))
    (list :verb "Read" :look t
          :object (funcall object) :fit object
          :note (cond ((equal type "image") "picture")
                      ((member type '("pdf" "parts")) "PDF")
                      ((equal type "notebook") "notebook")
                      ((and count total (< count total))
                       (format "%s of %s" (cool-ai-format-count count)
                               (cool-ai-plural total "line")))
                      (count (cool-ai-plural count "line")))
          :body (lambda (action)
                  (cond
                   ((equal type "image")
                    (cool-ai-step--image (cool-ai-get file :base64)
                                         (cool-ai-step-file step)))
                   ((cool-ai-get file :content)
                    (cool-ai-step--code (cool-ai-get file :content)
                                        (or (cool-ai-get file :startLine) 1)
                                        (cool-ai-step-file step) action)))))))

(defun cool-ai-step--code (code first file action)
  "Return CODE, whose first line is number FIRST in FILE, with numbers.
ACTION shows all of it."
  (let* ((lines (split-string (cool-ai-fontify code (cool-ai-file-mode file))
                              "\n"))
         (limit (and action cool-ai-step-lines))
         (count (length lines))
         (shown (if limit (seq-take lines limit) lines))
         (digits (length (number-to-string (+ first count))))
         (number first))
    (concat
     (mapconcat (lambda (line)
                  (prog1 (cool-ai-diff--row
                          (list ?\s number (copy-sequence line) number)
                          digits file)
                    (cl-incf number)))
                shown)
     (when (> count (length shown))
       (cool-ai-step-more (- count (length shown)) "line" action)))))

(defun cool-ai-step--image (data &optional file)
  "Return the picture in DATA, in base64, or the one in FILE, as text."
  (let ((image (and (display-images-p)
                    (ignore-errors
                      (cond (data (create-image (base64-decode-string data) nil
                                                t :max-width 640
                                                :max-height 360))
                            ((and file (file-readable-p file))
                             (create-image file nil nil :max-width 640
                                           :max-height 360)))))))
    (cond (image (concat (propertize "▣" 'display image) "\n"))
          (file (concat (propertize (concat "▣ " (file-name-nondirectory file))
                                    'face 'cool-ai-dim)
                        "\n"))
          (t ""))))

(defun cool-ai-step--change (step verb)
  "Return how STEP looks, which changes a file, with VERB for what it does."
  (let* ((active (cool-ai-step-active-p step))
         (hunks (and (or (cool-ai-step-input step) (cool-ai-step-result step))
                     (not (and active (null (cool-ai-step-input step))))
                     (cool-ai-step-hunks step)))
         (count (and hunks (cool-ai-diff-count hunks)))
         (ranges (cool-ai-step-ranges step)))
    (list :verb verb :change t :open t
          :object (cool-ai-step--path step nil (car (car ranges)))
          :fit (lambda (width)
                 (cool-ai-step--path step nil (car (car ranges)) width))
          :note (if count (cool-ai-diff-count-text (car count) (cdr count))
                  (when-let* ((text (cool-ai-step-get step :content)))
                    (cool-ai-plural (length (split-string text "\n")) "line")))
          :body (lambda (action)
                  (when hunks
                    (cool-ai-diff-text hunks (cool-ai-step-file step)
                                       cool-ai-diff-lines action))))))

(defun cool-ai-step--plan-p (step)
  "Return non-nil if STEP writes the file that claude keeps a plan in."
  (string-prefix-p (expand-file-name "plans/" (cool-ai-config-directory))
                   (or (cool-ai-step-get step :file_path) "")))

(defun cool-ai-step--write-plan (step)
  "Return how STEP looks, which writes a plan. It shows when it is ready."
  (append (list :verb "Write" :object "the plan" :fit nil
                :change nil :open nil)
          (cool-ai-step--change step "Write")))

(cool-ai-define-step ("Edit" "MultiEdit") (step)
  (if (cool-ai-step--plan-p step) (cool-ai-step--write-plan step)
    (cool-ai-step--change step "Edit")))

(cool-ai-define-step ("Write") (step)
  (if (cool-ai-step--plan-p step) (cool-ai-step--write-plan step)
    (cool-ai-step--write step)))

(defun cool-ai-step--write (step)
  "Return how STEP looks, which writes a whole file."
  (cool-ai-step--change
   step (cond ((equal (cool-ai-step-result-get step :type) "update") "Rewrite")
              ((cool-ai-step-result step) "Create")
              ((and (cool-ai-step-file step)
                    (file-exists-p (cool-ai-step-file step)))
               "Rewrite")
              (t "Create"))))

(cool-ai-define-step ("NotebookEdit") (step)
  (list :verb "Edit" :change t :object (cool-ai-step--path step)
        :note (format "%s cell %s"
                      (or (cool-ai-step-get step :edit_mode) "replace")
                      (or (cool-ai-step-get step :cell_id) ""))
        :open t
        :body (lambda (_action)
                (when-let* ((source (cool-ai-step-get step :new_source)))
                  (cool-ai-code-block
                   source (if (equal (cool-ai-step-get step :cell_type)
                                     "markdown")
                              "md" "python"))))))

(defun cool-ai-step--command (command why width)
  "Return COMMAND, and WHY it runs or nil, as text for WIDTH columns.
What a short command does it says best itself. Only the start of a
long one would show, so there WHY comes first."
  (let* ((line (cool-ai-one-line command 200))
         (more (if (string-search "\n" (string-trim command)) " …" ""))
         (long (or (not (string-empty-p more))
                   (> (string-width line) (max 30 (/ width 2))))))
    (cond ((null why)
           (concat (propertize line 'face 'cool-ai-code)
                   (propertize more 'face 'cool-ai-dim)))
          (long (concat why (propertize (concat "  " line more)
                                        'face 'cool-ai-faint)))
          (t (concat (propertize line 'face 'cool-ai-code)
                     (propertize (concat "  " why) 'face 'cool-ai-dim))))))

(cool-ai-define-step ("Bash" "PowerShell") (step)
  (let* ((command (or (cool-ai-step-get step :command) ""))
         (why (cool-ai-step-get step :description))
         (why (and (stringp why) (not (string-blank-p why))
                   (cool-ai-one-line why 200)))
         (failed (eq (cool-ai-step-state step) 'failed))
         (output (cool-ai-step--shell-output step))
         (status (and failed
                      (string-match "\\`Exit code \\([0-9]+\\)\n*" output)
                      (prog1 (match-string 1 output)
                        (setq output (substring output (match-end 0))))))
         (lines (if (string-blank-p output) 0
                  (length (split-string (string-trim output "\n+" "\n+")
                                        "\n")))))
    (list :verb "Run" :change (not (cool-ai-step--harmless-p command))
          :object (cool-ai-step--command command why 80)
          :fit (lambda (width) (cool-ai-step--command command why width))
          :code command :why why
          :note (cond ((cool-ai-step-background step) "beside")
                      ((cool-ai-step-active-p step) nil)
                      (failed (if status (concat "exit " status) "failed"))
                      ((zerop lines) "no output")
                      (t (cool-ai-plural lines "line")))
          :open (or failed (cool-ai-step-active-p step))
          :body
          (lambda (action)
            (concat
             (when (or (string-search "\n" (string-trim command))
                       (> (string-width command) 30))
               (cool-ai-code-block command "sh"))
             (cool-ai-step--output output cool-ai-step-lines action t))))))

(defun cool-ai-step--shell-output (step)
  "Return what the command of STEP wrote."
  (let ((out (cool-ai-step-result-get step :stdout))
        (error (cool-ai-step-result-get step :stderr)))
    (cool-ai-step--without-system
     (cond ((or out error)
            (string-trim (string-join (delq nil (list out error)) "\n") "\n+"))
           ((cool-ai-step-output step))
           ((stringp (cool-ai-step-progress step)) (cool-ai-step-progress step))
           (t "")))))

(defconst cool-ai-step--harmless-regexp
  (rx bos (* blank)
      (or (: (or "ls" "cat" "head" "tail" "grep" "rg" "find" "fd" "wc" "pwd"
                 "echo" "which" "file" "stat" "du" "df" "tree" "date" "sort"
                 "uniq" "diff" "cut" "tr" "nl" "jq"
                 (: "git " (or "status" "diff" "log" "show" "blame")))
             (or blank eos))
          ;; With a name it would make a branch, or delete one.
          (: "git branch" (* " -" (+ (any "a-z-"))) (* blank) eos)))
  "Commands that only look.")

(defun cool-ai-step--harmless-p (command)
  "Return non-nil if COMMAND, for a shell, only looks at things."
  (and (not (string-match-p "[>;&`\n]\\|\\$(\\|-delete\\|-exec" command))
       ;; All that is in a pipe has to, but ‘|’ can be in quotes too.
       (cl-every (lambda (part)
                   (string-match-p cool-ai-step--harmless-regexp part))
                 (split-string (replace-regexp-in-string
                                "'[^']*'\\|\"[^\"]*\"" "''" command)
                               "|"))))

(cool-ai-define-step ("BashOutput" "TaskOutput" "AgentOutputTool") (step)
  (list :verb "Check" :look t
        :object (propertize (or (cool-ai-step-get step :bash_id)
                                (cool-ai-step-get step :task_id) "")
                            'face 'cool-ai-dim)
        :body (lambda (action)
                (cool-ai-step--output (or (cool-ai-step-output step) "")
                                      cool-ai-step-lines action t))))

(cool-ai-define-step ("KillShell" "TaskStop") (step)
  (list :verb "Stop"
        :object (propertize (or (cool-ai-step-get step :shell_id)
                                (cool-ai-step-get step :task_id) "")
                            'face 'cool-ai-dim)))

(cool-ai-define-step ("Monitor") (step)
  (list :verb "Watch"
        :object (concat (or (cool-ai-step-get step :description) "")
                        (propertize
                         (concat "  " (cool-ai-one-line
                                       (or (cool-ai-step-get step :command) "")
                                       80))
                         'face 'cool-ai-dim))))

(cool-ai-define-step ("Glob") (step)
  (let ((files (cool-ai-step-result-get step :filenames)))
    (list :verb "Find" :look t
          :object (concat (propertize (or (cool-ai-step-get step :pattern) "")
                                      'face 'cool-ai-code)
                          (cool-ai-step--in step))
          :note (when (vectorp files) (cool-ai-plural (length files) "file"))
          :body (lambda (action) (cool-ai-step--files step files action)))))

(defun cool-ai-step--in (step)
  "Return where STEP searches, as text that follows what it searches."
  (if-let* ((path (cool-ai-step-get step :path)))
      (concat (propertize " in " 'face 'cool-ai-dim)
              (cool-ai-step--path
               step (expand-file-name path (cool-ai-step-directory step))))
    ""))

(defun cool-ai-step--files (step files action)
  "Return FILES, a vector of names that STEP found, as links.
ACTION shows all of them."
  (let ((default-directory (or (cool-ai-step-directory step)
                               default-directory)))
    (when (and (vectorp files) (> (length files) 0))
      (cool-ai-step-cut
       (mapconcat (lambda (file) (cool-ai-file-text file)) files "\n")
       cool-ai-step-lines action))))

(cool-ai-define-step ("Grep") (step)
  (let* ((mode (cool-ai-step-result-get step :mode))
         (files (cool-ai-step-result-get step :filenames))
         (content (cool-ai-step-result-get step :content))
         (glob (or (cool-ai-step-get step :glob)
                   (cool-ai-step-get step :type))))
    (list :verb "Search" :look t
          :object (concat (propertize (or (cool-ai-step-get step :pattern) "")
                                      'face 'cool-ai-code)
                          (cool-ai-step--in step)
                          (if glob (propertize (concat "  " glob)
                                               'face 'cool-ai-dim)
                            ""))
          :note (cond ((equal mode "content")
                       (cool-ai-plural (or (cool-ai-step-result-get
                                            step :numLines)
                                           0)
                                       "line"))
                      ((cool-ai-step-result step)
                       (cool-ai-plural (or (cool-ai-step-result-get
                                            step :numFiles)
                                           0)
                                       "file")))
          :body (lambda (action)
                  (if (and content (not (string-empty-p content)))
                      (cool-ai-step-cut (cool-ai-step--hits step content)
                                        cool-ai-step-lines action)
                    (cool-ai-step--files step files action))))))

(defun cool-ai-step--hits (step content)
  "Return CONTENT, lines that STEP found, with links and marks."
  (let ((default-directory (or (cool-ai-step-directory step)
                               default-directory))
        (pattern (cool-ai-step-get step :pattern)))
    (mapconcat
     (lambda (line)
       (if (string-match "\\`\\(.+?\\):\\([0-9]+\\):\\(.*\\)\\'" line)
           (let ((file (match-string 1 line))
                 (number (string-to-number (match-string 2 line)))
                 (text (match-string 3 line)))
             (concat (cool-ai-file-text
                      file number
                      (propertize
                       (format "%s:%d" (cool-ai-file-label file) number)
                       'face 'cool-ai-dim))
                     " " (cool-ai-step--mark text pattern)))
         (cool-ai-step--mark line pattern)))
     (split-string content "\n") "\n")))

(defun cool-ai-step--mark (text pattern)
  "Return TEXT with what matches PATTERN marked."
  (let ((text (copy-sequence text)) (pos 0))
    (ignore-errors
      (while (and pattern (< pos (length text)) (string-match pattern text pos)
                  (> (match-end 0) (match-beginning 0)))
        (add-face-text-property (match-beginning 0) (match-end 0) 'cool-ai-mark
                                nil text)
        (setq pos (match-end 0))))
    text))

(cool-ai-define-step ("LS") (step)
  (list :verb "List" :look t
        :object (cool-ai-step--path step (cool-ai-step-get step :path))
        :body (lambda (action)
                (cool-ai-step--output (or (cool-ai-step-output step) "")
                                      cool-ai-step-lines action))))

(cool-ai-define-step ("WebFetch") (step)
  (let ((url (or (cool-ai-step-get step :url) "")))
    (list :verb "Open" :look t
          :object (cool-ai-link-text
                   (truncate-string-to-width
                    (replace-regexp-in-string "\\`https?://\\(?:www\\.\\)?" ""
                                              url)
                    70 nil nil "…")
                   (lambda () (browse-url url)) url)
          :note (when-let* ((code (cool-ai-step-result-get step :code)))
                  (format "%s · %s" code
                          (file-size-human-readable
                           (or (cool-ai-step-result-get step :bytes) 0))))
          :body (lambda (action)
                  (when-let* ((text (or (cool-ai-step-result-get step :result)
                                        (cool-ai-step-output step))))
                    (cool-ai-step-cut (cool-ai-markdown text)
                                      cool-ai-step-lines action))))))

(cool-ai-define-step ("WebSearch") (step)
  (let ((links (seq-mapcat
                (lambda (result)
                  (append (cool-ai-get (and (consp result) result) :content)
                          nil))
                (or (cool-ai-step-result-get step :results) []))))
    (list :verb "Search the web" :look t
          :object (propertize (or (cool-ai-step-get step :query) "")
                              'face 'cool-ai-code)
          :note (when links (cool-ai-plural (length links) "page"))
          :body (lambda (action)
                  (when links
                    (cool-ai-step-cut
                     (mapconcat
                      (lambda (link)
                        (let ((url (or (cool-ai-get link :url) "")))
                          (concat
                           (cool-ai-link-text (or (cool-ai-get link :title) url)
                                              (lambda () (browse-url url)) url
                                              'cool-ai-link)
                           (propertize
                            (concat "  " (or (url-host
                                              (url-generic-parse-url url))
                                             ""))
                            'face 'cool-ai-dim))))
                      links "\n")
                     cool-ai-step-lines action))))))

(defun cool-ai-todo-text (items)
  "Return ITEMS, a checklist, as text.
Each of them is an object with :content, :status and :activeForm."
  (mapconcat
   (lambda (item)
     (let ((status (cool-ai-get item :status))
           (text (or (cool-ai-get item :content) (cool-ai-get item :subject)
                     "")))
       (pcase status
         ("completed"
          (concat (propertize "✓ " 'face 'cool-ai-good)
                  (propertize text 'face 'cool-ai-dim)))
         ("in_progress"
          (concat (propertize "◐ " 'face 'cool-ai-accent)
                  (propertize text 'face 'cool-ai-strong)))
         (_ (concat (propertize "○ " 'face 'cool-ai-dim) text)))))
   items "\n"))

(cool-ai-define-step ("TodoWrite") (step)
  (let* ((items (append (or (cool-ai-step-get step :todos)
                            (cool-ai-step-result-get step :newTodos))
                        nil))
         (done (seq-count (lambda (item)
                            (equal (cool-ai-get item :status) "completed"))
                          items))
         (now (seq-find (lambda (item)
                          (equal (cool-ai-get item :status) "in_progress"))
                        items)))
    (list :verb "Plan" :look t
          :object (or (cool-ai-get now :activeForm) (cool-ai-get now :content)
                      (if (and items (= done (length items))) "all done" ""))
          :note (when items (format "%d of %d" done (length items)))
          :body (lambda (_action)
                  (when items (concat (cool-ai-todo-text items) "\n"))))))

(cool-ai-define-step ("TaskCreate") (step)
  (list :verb "Plan" :look t :object (or (cool-ai-step-get step :subject) "")
        :note "new task"))

(cool-ai-define-step ("TaskUpdate") (step)
  (list :verb "Plan" :look t
        :object (concat (propertize (format "#%s " (or (cool-ai-step-get
                                                        step :taskId)
                                                       ""))
                                    'face 'cool-ai-dim)
                        (or (cool-ai-step-get step :subject) ""))
        :note (pcase (cool-ai-step-get step :status)
                ("in_progress" "started") ("completed" "done")
                ("deleted" "deleted") ("pending" "put back")
                (_ "changed"))))

(cool-ai-define-step ("TaskList" "TaskGet") (_step)
  (list :verb "Plan" :look t :object "look at the tasks"))

(cool-ai-define-step ("Task" "Agent") (step)
  (let ((tools (cool-ai-step-result-get step :totalToolUseCount))
        (tokens (cool-ai-step-result-get step :totalTokens))
        (progress (cool-ai-step-progress step)))
    (list :verb (let ((type (cool-ai-step-get step :subagent_type)))
                  (if (member type '(nil "general-purpose")) "Agent" type))
          :object (or (cool-ai-step-get step :description) "")
          :note (cond (tools (format "%s · %s"
                                     (cool-ai-plural tools "step")
                                     (cool-ai-plural (or tokens 0) "token")))
                      ((consp progress)
                       (format "%s · %s"
                               (cool-ai-plural
                                (or (plist-get progress :steps) 0) "step")
                               (cool-ai-plural
                                (or (plist-get progress :tokens) 0) "token")))
                      ((cool-ai-step-background step) "beside"))
          :agent t
          :body (lambda (action)
                  (concat
                   (cool-ai-step-cut
                    (propertize (or (cool-ai-step-get step :prompt) "")
                                'face 'cool-ai-dim)
                    (if action 4 10000) action)
                   (when-let* ((text (cool-ai-step--agent-answer step)))
                     (concat "\n" (cool-ai-step-cut (cool-ai-markdown text)
                                                    (* 2 cool-ai-step-lines)
                                                    action))))))))

(defun cool-ai-step--agent-answer (step)
  "Return what the agent of STEP answered, or nil."
  (let ((content (cool-ai-step-result-get step :content)))
    (cond ((stringp content) content)
          ((vectorp content)
           (let ((text (mapconcat (lambda (part)
                                    (or (cool-ai-get part :text) ""))
                                  content "\n")))
             (unless (string-blank-p text) text))))))

(cool-ai-define-step ("AskUserQuestion") (step)
  (let ((questions (append (cool-ai-step-get step :questions) nil))
        (answers (cool-ai-step-result-get step :answers)))
    (list :verb "Ask"
          :object (if (cdr questions)
                      (mapconcat (lambda (question)
                                   (or (cool-ai-get question :header) "?"))
                                 questions ", ")
                    (or (cool-ai-get (car questions) :question) ""))
          :open t
          :body (lambda (_action)
                  (when answers
                    (concat
                     (mapconcat
                      (lambda (question)
                        (let* ((text (or (cool-ai-get question :question) ""))
                               (answer (cool-ai-get answers
                                                    (intern (concat ":"
                                                                    text)))))
                          (concat (if (cdr questions)
                                      (concat (propertize text 'face
                                                          'cool-ai-dim)
                                              "\n")
                                    "")
                                  (propertize "→ " 'face 'cool-ai-accent)
                                  (format "%s" (or answer "no answer")))))
                      questions "\n")
                     "\n"))))))

(cool-ai-define-step ("EnterPlanMode") (_step)
  (list :verb "Plan" :object "look first, and write a plan"))

(cool-ai-define-step ("ExitPlanMode") (step)
  (list :verb "Plan" :object "ready" :open t
        :note (cool-ai-step-note step)
        :body (lambda (action)
                (when-let* ((plan (or (cool-ai-step-result-get step :plan)
                                      (cool-ai-step-get step :plan))))
                  (cool-ai-step-cut (cool-ai-markdown plan)
                                    (* 3 cool-ai-step-lines) action)))))

(cool-ai-define-step ("Skill" "SlashCommand") (step)
  (list :verb "Use"
        :object (concat (propertize (or (cool-ai-step-get step :skill)
                                        (cool-ai-step-get step :command) "")
                                    'face 'cool-ai-code)
                        (propertize (concat "  " (or (cool-ai-step-get
                                                      step :args)
                                                     ""))
                                    'face 'cool-ai-dim))))

(cool-ai-define-step ("ToolSearch") (step)
  (list :verb "Look for tools" :look t
        :object (propertize (or (cool-ai-step-get step :query) "")
                            'face 'cool-ai-dim)))

(cool-ai-define-step ("LSP") (step)
  (list :verb "Ask the language server" :look t
        :object (concat (or (cool-ai-step-get step :operation) "") " "
                        (cool-ai-step--path step))
        :body (lambda (action)
                (cool-ai-step--output (or (cool-ai-step-output step) "")
                                      cool-ai-step-lines action))))

(cool-ai-define-step ("ScheduleWakeup") (step)
  (list :verb "Wait"
        :object (or (cool-ai-step-get step :reason) "")
        :note (when-let* ((seconds (cool-ai-step-get step :delaySeconds)))
                (cool-ai-format-time seconds))))

(cool-ai-define-step ("CronCreate") (step)
  (list :verb "Schedule"
        :object (or (cool-ai-step-get step :prompt) "")
        :note (cool-ai-step-get step :cron)))

(cool-ai-define-step ("EnterWorktree") (step)
  (list :verb "Go to a worktree"
        :object (or (cool-ai-step-get step :name) (cool-ai-step-get step :path)
                    "")))

(cool-ai-define-step ("ExitWorktree") (_step)
  (list :verb "Leave the worktree" :object ""))

(cool-ai-define-step ("SendMessage") (step)
  (list :verb "Tell"
        :object (concat (or (cool-ai-step-get step :to) "") "  "
                        (propertize (cool-ai-one-line
                                     (let ((text (cool-ai-step-get
                                                  step :message)))
                                       (if (stringp text) text ""))
                                     90)
                                    'face 'cool-ai-dim))))

(cool-ai-define-step ("PushNotification") (step)
  (list :verb "Notify" :object (or (cool-ai-step-get step :message) "")))

(cool-ai-define-step ("ReportFindings") (step)
  (let ((findings (append (cool-ai-step-get step :findings) nil)))
    (list :verb "Report"
          :object (cool-ai-plural (length findings) "finding") :open t
          :body
          (lambda (_action)
            (mapconcat
             (lambda (finding)
               (let ((default-directory (or (cool-ai-step-directory step)
                                            default-directory))
                     (line (cool-ai-get finding :line)))
                 (concat
                  (propertize "● " 'face
                              (if (equal (cool-ai-get finding :severity) "nit")
                                  'cool-ai-dim 'cool-ai-warn))
                  (propertize (or (cool-ai-get finding :summary) "")
                              'face 'cool-ai-strong)
                  "  " (cool-ai-file-text (or (cool-ai-get finding :file) "")
                                          line)
                  "\n"
                  (propertize (or (cool-ai-get finding :failure_scenario) "")
                              'face 'cool-ai-dim)
                  "\n")))
             findings "\n")))))

;; The tools of Emacs

(defconst cool-ai-step--emacs
  '(("state" "Look around in Emacs" nil "where you are")
    ("setup" "Look at the setup" :section "the setup")
    ("read_buffer" "Read buffer" :buffer "the buffer")
    ("describe" "Look up" :name)
    ("search_symbols" "Search Emacs for" :pattern)
    ("messages" "Read the messages" :buffer "the messages")
    ("problems" "Look for problems" :buffer "the problems")
    ("definitions" "Find" :name)
    ("look" "Look at the screen" nil "the screen")
    ("history" "Look up" :query "what was said"))
  "The tools of Emacs that only look: (NAME VERB KEY WHAT).
KEY is the argument that says what they look at. WHAT is that when
there is no such argument, in a line with other steps.")

(defun cool-ai-step--lisp-line (code)
  "Return CODE, Lisp, in one line without its comments."
  (let ((forms nil) (pos 0)
        ;; Reading it must not leave names behind.
        (obarray (obarray-make))
        (print-quoted t) (print-escape-newlines t))
    (condition-case nil
        (while t
          (let ((form (read-from-string code pos)))
            (push (car form) forms)
            (setq pos (cdr form))))
      (error nil))
    (setq forms (nreverse forms))
    (when (and (null (cdr forms)) (consp (car forms))
               (equal (format "%s" (caar forms)) "progn"))
      (setq forms (cdar forms)))
    ;; What can’t be read is shown as it is.
    (if (null forms) (replace-regexp-in-string "[ \t\n]+" " " code)
      (mapconcat #'prin1-to-string forms " "))))

(defun cool-ai-step--emacs (step tool)
  "Return how STEP looks, which uses TOOL of Emacs."
  (pcase tool
    ("eval"
     (let ((code (or (cool-ai-step-get step :code) "")))
       (list :verb "Run Lisp" :change t
             :object (concat
                      (propertize
                       (cool-ai-one-line (cool-ai-step--lisp-line code) 120)
                       'face 'cool-ai-code)
                      (when-let* ((why (cool-ai-step-get step :description)))
                        (propertize (concat "  " why) 'face 'cool-ai-dim)))
             :note (unless (or (cool-ai-step-active-p step)
                               (cool-ai-step--failed-p step))
                     (concat "→ " (cool-ai-one-line
                                   (or (cool-ai-step-output step) "") 30)))
             :open (eq (cool-ai-step-state step) 'failed)
             :body (lambda (action)
                     (concat
                      (cool-ai-code-block code 'emacs-lisp-mode)
                      (when-let* ((output (cool-ai-step-output step)))
                        (cool-ai-step--output (concat "→ " output)
                                              cool-ai-step-lines action)))))))
    ("keys"
     (list :verb "Look up key" :look t
           :object (propertize (or (cool-ai-step-get step :key)
                                   (cool-ai-step-get step :command) "")
                               'face 'cool-ai-code)
           :body (lambda (action)
                   (cool-ai-step--output (or (cool-ai-step-output step) "")
                                         cool-ai-step-lines action))))
    (_ (let ((entry (assoc tool cool-ai-step--emacs)))
         (list :verb (or (nth 1 entry) tool) :look t :what (nth 3 entry)
               :object (propertize (format "%s"
                                           (or (and (nth 2 entry)
                                                    (cool-ai-step-get
                                                     step (nth 2 entry)))
                                               ""))
                                   'face 'cool-ai-code)
               :body (lambda (action)
                       (concat
                        (mapconcat (lambda (image)
                                     (cool-ai-step--image (cdr image)))
                                   (cool-ai-step-images step))
                        (cool-ai-step--output (or (cool-ai-step-output step) "")
                                              cool-ai-step-lines action))))))))

;; Everything else

(defun cool-ai-step--other (step)
  "Return how STEP looks, with a tool that nothing is known about."
  (let* ((server (cool-ai-step-server-tool step))
         (input (cool-ai-step-input step))
         (words (if server (cdr server) (or (cool-ai-step-name step) "")))
         (verb (capitalize (string-replace "_" " " (string-replace
                                                    "-" " " words)))))
    (list :verb verb
          :object (concat
                   (cool-ai-one-line
                    (or (seq-some (lambda (key)
                                    (let ((value (cool-ai-get input key)))
                                      (and (stringp value) value)))
                                  '( :title :name :query :url :path :file :text
                                     :description :command :prompt :message))
                        "")
                    80)
                   (if server (propertize (format "  %s"
                                                  (string-replace
                                                   "_" " " (car server)))
                                          'face 'cool-ai-dim)
                     ""))
          :body (lambda (action)
                  (concat
                   (when input
                     (concat
                      (mapconcat
                       (lambda (pair)
                         (concat (propertize (substring (symbol-name (car pair))
                                                        1)
                                             'face 'cool-ai-dim)
                                 " "
                                 (cool-ai-one-line
                                  (if (stringp (cadr pair)) (cadr pair)
                                    (decode-coding-string
                                     (cool-ai-json-encode (cadr pair)) 'utf-8))
                                  200)))
                       (seq-partition input 2) "\n")
                      "\n"))
                   (mapconcat (lambda (image) (cool-ai-step--image (cdr image)))
                              (cool-ai-step-images step))
                   (when-let* ((output (cool-ai-step-output step)))
                     (cool-ai-step--output (cool-ai-step--without-system output)
                                           cool-ai-step-lines action)))))))

;;;; Drawing

(defun cool-ai-step-describe (step)
  "Return how STEP looks, a property list, see the commentary."
  (let ((server (cool-ai-step-server-tool step))
        (kind (cdr (assoc (cool-ai-step-name step) cool-ai-step-kinds))))
    (condition-case error
        (cond (kind (funcall kind step))
              ((equal (car server) "emacs")
               (cool-ai-step--emacs step (cdr server)))
              (t (cool-ai-step--other step)))
      (error (list :verb (or (cool-ai-step-name step) "Step")
                   :object (error-message-string error))))))

(defun cool-ai-step-sign (step)
  "Return the sign for the state of STEP, as (SIGN . FACE)."
  (pcase (cool-ai-step-state step)
    ('done '("●" . cool-ai-good))
    ('failed '("●" . cool-ai-bad))
    ('denied '("○" . cool-ai-warn))
    ('stopped '("○" . cool-ai-dim))
    ('waiting '("◆" . cool-ai-warn))
    (_ '("●" . cool-ai-accent))))

(defun cool-ai-step-object (look width)
  "Return what the step that LOOK describes is about, in WIDTH columns."
  (let ((fit (plist-get look :fit)))
    (truncate-string-to-width
     (string-replace "\n" " " (or (if fit (funcall fit width)
                                    (plist-get look :object))
                                  ""))
     width nil nil "…")))

(defun cool-ai-step-line (step &optional look width)
  "Return the line that says what STEP does, without its sign.
LOOK is from ‘cool-ai-step-describe’. WIDTH is how many columns there
are."
  (let* ((look (or look (cool-ai-step-describe step)))
         (state (cool-ai-step-state step))
         (seconds (cool-ai-step-seconds step))
         (right
          (concat
           (pcase state
             ('denied (propertize (or (cool-ai-step-note step) "not allowed")
                                  'face 'cool-ai-warn))
             ('stopped (propertize "stopped" 'face 'cool-ai-dim))
             ('waiting (propertize "waits for you" 'face 'cool-ai-warn))
             (_ (let ((note (or (plist-get look :note)
                                (and (eq state 'failed) "failed"))))
                  (if (and note (not (string-empty-p note)))
                      (let ((note (copy-sequence note)))
                        (add-face-text-property
                         0 (length note)
                         (if (eq state 'failed) 'cool-ai-bad 'cool-ai-dim)
                         t note)
                        note)
                    ""))))
           (if (and (>= seconds 1) (not (memq state '(denied waiting))))
               (propertize (concat "  " (cool-ai-format-time seconds))
                           'face 'cool-ai-dim)
             "")
           " "))
         (left (concat (propertize (or (plist-get look :verb) "") 'face
                                   (if (plist-get look :change)
                                       'cool-ai-verb-change 'cool-ai-verb))
                       " "))
         (room (max 12 (- (or width 90) (string-width left)
                          (string-width right) 2))))
    (concat left (cool-ai-step-object look room) (cool-ai-look-right right))))

(defun cool-ai-step-body (step &optional look action)
  "Return what is below the line of STEP, or nil if there is nothing.
LOOK is from ‘cool-ai-step-describe’. ACTION is called to show all of
what is cut, or nil to cut nothing."
  (let* ((look (or look (cool-ai-step-describe step)))
         (body (and (plist-get look :body)
                    (condition-case error
                        (funcall (plist-get look :body) action)
                      (error (propertize (error-message-string error)
                                         'face 'cool-ai-bad)))))
         (failure (and (cool-ai-step--failed-p step)
                       (not (member (cool-ai-step-name step)
                                    '("Bash" "PowerShell")))
                       (not (equal (car (cool-ai-step-server-tool step))
                                   "emacs"))
                       (cool-ai-step-output step)))
         (text (concat
                body
                (when failure
                  (concat
                   (unless (or (null body) (string-empty-p body)
                               (string-suffix-p "\n" body))
                     "\n")
                   (let ((text (cool-ai-step-cut
                                (cool-ai-step--without-system
                                 (replace-regexp-in-string
                                  "</?tool_use_error>" "" failure))
                                cool-ai-step-lines action)))
                     (add-face-text-property
                      0 (length text)
                      (if (eq (cool-ai-step-state step) 'denied) 'cool-ai-dim
                        'cool-ai-bad)
                      t text)
                     text))))))
    (unless (string-blank-p text)
      (if (string-suffix-p "\n" text) text (concat text "\n")))))

(provide 'cool-ai-steps)
;;; cool-ai-steps.el ends here
