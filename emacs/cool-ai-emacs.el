;;; cool-ai-emacs.el --- What Claude knows of Emacs  -*- lexical-binding: t; -*-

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

;; What Claude knows of the running Emacs, and what it can do in it.
;;
;; There are three parts:
;;
;; - The context: where the user is right now, the buffer, the line, the
;;   selected text, the problems there. It goes along with a message, see
;;   ‘cool-ai-emacs-context’. The setup of this Emacs is told at the start of a
;;   session, see ‘cool-ai-emacs-setup’.
;; - Tools for information: the state of Emacs, the text of buffers, the
;;   documentation of anything, keys, messages, problems, definitions, and a
;;   picture of the frame.
;; - A tool that runs Emacs Lisp, right here.
;;
;; Getting information and running code are two things, and so are the
;; permissions for them: ‘cool-ai-emacs-info’ and ‘cool-ai-emacs-code’. It is
;; Emacs that sees to them, each time a tool is used, so that no setting of
;; claude can get around what the user said.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cool-ai-claude)

(declare-function flymake-diagnostics "flymake")
(declare-function flymake-diagnostic-beg "flymake")
(declare-function flymake-diagnostic-text "flymake")
(declare-function flymake-diagnostic-type "flymake")
(declare-function flycheck-error-line "ext:flycheck")
(declare-function flycheck-error-level "ext:flycheck")
(declare-function flycheck-error-message "ext:flycheck")
(declare-function xref-backend-definitions "xref")
(declare-function xref-backend-references "xref")
(declare-function xref-find-backend "xref")
(declare-function xref-item-location "xref")
(declare-function xref-item-summary "xref")
(declare-function xref-location-group "xref")
(declare-function xref-location-line "xref")
(declare-function xref-location-marker "xref")
(declare-function x-export-frames "xfns.c")
(declare-function cool-ai-flash "cool-ai-markdown")
(defvar flycheck-current-errors)

;;;; Options

(defgroup cool-ai-emacs nil
  "What Claude knows of Emacs, and may do in it."
  :group 'cool-ai)

(defconst cool-ai-emacs--permission-type
  '(choice (const :tag "Always" always) (const :tag "Ask me" ask)
           (const :tag "Never" never))
  "The type of the options for permissions.")

(defcustom cool-ai-emacs-info 'always
  "Whether Claude may get information about this Emacs.
This is for what only looks: buffers, documentation, keys, messages,
the setup, and pictures of the frame. Running code is another thing,
see ‘cool-ai-emacs-code’. What is private is always asked about, see
‘cool-ai-emacs-private’."
  :type cool-ai-emacs--permission-type)

(defcustom cool-ai-emacs-code 'ask
  "Whether Claude may run Emacs Lisp in this Emacs.
Such code can do all that you can. Getting information is another
thing, see ‘cool-ai-emacs-info’."
  :type cool-ai-emacs--permission-type)

(defcustom cool-ai-emacs-private
  (rx (or "authinfo" ".netrc" ".pgpass" "id_rsa" "id_ed25519" "/.env"
          (: ".gpg" eos) (: ".pem" eos) (: ".key" eos) "password" "secret"))
  "Regexp for files and buffers whose text is private.
Claude has to ask for it each time, and it never goes along with a
message."
  :type 'regexp)

(defcustom cool-ai-context '(buffer region problems)
  "What goes along with each message, about where you are in Emacs.
Only what changed since the message before is sent."
  :type '(set (const :tag "The buffer, and the lines around point" buffer)
              (const :tag "The selected text" region)
              (const :tag "The errors and warnings in the buffer" problems)
              (const :tag "What else is on the screen" windows)))

(defcustom cool-ai-context-lines 8
  "How many lines before and after point go along with a message."
  :type 'natnum)

(defcustom cool-ai-context-region-limit 20000
  "How many characters of selected text go along with a message."
  :type 'natnum)

(defcustom cool-ai-tell-setup t
  "If non-nil, tell Claude about the setup of Emacs as a session starts."
  :type 'boolean)

(defconst cool-ai-emacs-limit 20000
  "The most characters that a tool answers with.")

;;;; Where the user is

(defun cool-ai-buffer-p (buffer)
  "Return non-nil if BUFFER belongs to cool-ai."
  (or (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                               '(cool-ai-session-mode cool-ai-panel-mode))
      (and (boundp 'cool-ai-text-mode)
           (buffer-local-value 'cool-ai-text-mode buffer))))

(defun cool-ai-emacs-where ()
  "Return (BUFFER . WINDOW), where the user works.
That is the selected window, or if it shows cool-ai the one used
before. WINDOW is nil when BUFFER isn’t on the screen."
  (let* ((fits (lambda (buffer)
                 (not (or (cool-ai-buffer-p buffer)
                          (minibufferp buffer)
                          (string-prefix-p " " (buffer-name buffer))))))
         (windows (sort (seq-filter
                         (lambda (window)
                           (and (funcall fits (window-buffer window))
                                (not (window-parameter window 'window-side))))
                         (window-list nil 'no-minibuffer))
                        :key #'window-use-time :reverse t))
         (window (if (funcall fits (window-buffer (selected-window)))
                     (selected-window)
                   (car windows))))
    (if window
        (cons (window-buffer window) window)
      (cons (or (seq-find fits (buffer-list (selected-frame)))
                (current-buffer))
            nil))))

(defmacro cool-ai-emacs-with-user (&rest body)
  "Run BODY where the user is, with the window and point there."
  (declare (indent 0) (debug t))
  (let ((where (make-symbol "where")))
    `(let ((,where (cool-ai-emacs-where)))
       (if (window-live-p (cdr ,where))
           (with-selected-window (cdr ,where) ,@body)
         (with-current-buffer (car ,where) ,@body)))))

(defun cool-ai-emacs-private-p (buffer)
  "Return non-nil if the text of BUFFER is private."
  (let ((case-fold-search t))
    (or (string-match-p cool-ai-emacs-private (buffer-name buffer))
        (when-let* ((file (buffer-file-name buffer)))
          (or (string-match-p cool-ai-emacs-private file)
              ;; What a link leads to can be private too.
              (string-match-p cool-ai-emacs-private
                              (cool-ai-buffer-file buffer)))))))

(defun cool-ai-emacs--lines (beg end &optional mark)
  "Return the lines from BEG to END with their numbers.
MARK is a position whose line gets a sign."
  (save-excursion
    (let* ((beg (progn (goto-char beg) (line-beginning-position)))
           (number (line-number-at-pos beg t))
           (marked (and mark (line-number-at-pos mark t)))
           (parts nil))
      (goto-char beg)
      (while (and (< (point) end) (not (eobp)))
        (push (format "%s%d\t%s\n" (if (eql number marked) ">" " ") number
                      (buffer-substring-no-properties
                       (point) (line-end-position)))
              parts)
        (cl-incf number)
        (forward-line 1))
      (apply #'concat (nreverse parts)))))

(defun cool-ai-emacs-defun ()
  "Return the name of the definition around point, or nil."
  (when (derived-mode-p 'prog-mode)
    (ignore-errors (add-log-current-defun))))

(defun cool-ai-emacs-problems (&optional buffer)
  "Return the errors and warnings in BUFFER, as (LINE KIND TEXT)."
  (with-current-buffer (or buffer (current-buffer))
    (sort
     (append
      (when (bound-and-true-p flymake-mode)
        (mapcar (lambda (diagnostic)
                  (list (line-number-at-pos (flymake-diagnostic-beg diagnostic)
                                            t)
                        (string-remove-prefix
                         ":" (format "%s" (flymake-diagnostic-type diagnostic)))
                        (flymake-diagnostic-text diagnostic)))
                (flymake-diagnostics)))
      (when (bound-and-true-p flycheck-mode)
        (mapcar (lambda (error)
                  (list (or (flycheck-error-line error) 0)
                        (format "%s" (flycheck-error-level error))
                        (or (flycheck-error-message error) "")))
                flycheck-current-errors)))
     :key #'car)))

(defun cool-ai-emacs--describe-buffer (buffer)
  "Return one line about BUFFER."
  (with-current-buffer buffer
    (format "%s (%s%s%s)%s" (buffer-name) major-mode
            (if (and (buffer-file-name) (buffer-modified-p)) ", unsaved changes"
              "")
            (if (buffer-narrowed-p) ", narrowed" "")
            (cond ((buffer-file-name)
                   (concat " file " (cool-ai-buffer-file)))
                  ((derived-mode-p 'dired-mode)
                   (concat " directory "
                           (cool-ai-true-directory default-directory)))
                  (t "")))))

(defun cool-ai-emacs-context (&optional parts)
  "Return what goes along with a message, from where the user is.
PARTS are those of ‘cool-ai-context’, which is the default. The value
is a list of (PART LABEL TEXT) for each one there is something of."
  (let ((parts (if parts (delq 'none parts) cool-ai-context)) (result nil))
    (cool-ai-emacs-with-user
      (let* ((private (cool-ai-emacs-private-p (current-buffer)))
             (region (and (memq 'region parts) (not private)
                          (use-region-p)))
             (line (line-number-at-pos nil t)))
        (when (memq 'buffer parts)
          (push
           (list
            'buffer (format "%s:%d" (buffer-name) line)
            (concat
             "Buffer: " (cool-ai-emacs--describe-buffer (current-buffer)) "\n"
             (format "Point: line %d of %d, column %d%s\n" line
                     (line-number-at-pos (point-max) t) (current-column)
                     (if-let* ((name (cool-ai-emacs-defun)))
                         (format ", in %s" name) ""))
             (unless (or region private (zerop cool-ai-context-lines)
                         (zerop (buffer-size)))
               (concat "Around point:\n"
                       (truncate-string-to-width
                        (cool-ai-emacs--lines
                         (save-excursion
                           (forward-line (- cool-ai-context-lines)) (point))
                         (save-excursion
                           (forward-line (1+ cool-ai-context-lines)) (point))
                         (point))
                        6000)))))
           result))
        (when region
          (let* ((beg (region-beginning)) (end (region-end))
                 (text (buffer-substring-no-properties beg end))
                 (first (line-number-at-pos beg t))
                 (last (line-number-at-pos (max beg (1- end)) t)))
            (push (list 'region
                        (if (= first last)
                            (format "%d characters selected" (- end beg))
                          (format "%d lines selected" (1+ (- last first))))
                        (format "Selected text, lines %d to %d of %s:\n%s\n"
                                first last (buffer-name)
                                (cool-ai-emacs-cut
                                 text cool-ai-context-region-limit)))
                  result)))
        (when-let* (((memq 'problems parts))
                    (problems (cool-ai-emacs-problems)))
          (push (list 'problems
                      (format "%d problem%s" (length problems)
                              (if (cdr problems) "s" ""))
                      (concat "Problems in this buffer:\n"
                              (cool-ai-emacs--format-problems problems 20)))
                result))
        (when-let* (((memq 'windows parts))
                    (others (delete-dups
                             (delq (current-buffer)
                                   (seq-remove
                                    #'cool-ai-buffer-p
                                    (mapcar #'window-buffer
                                            (window-list nil 'no-mini)))))))
          (push (list 'windows (format "%d more on the screen" (length others))
                      (concat "Also on the screen:\n"
                              (mapconcat #'cool-ai-emacs--describe-buffer
                                         others "\n")
                              "\n"))
                result))))
    (nreverse result)))

(defun cool-ai-emacs--format-problems (problems &optional limit)
  "Return PROBLEMS, from ‘cool-ai-emacs-problems’, as lines.
LIMIT is the most of them."
  (let ((shown (seq-take problems (or limit 200))))
    (concat (mapconcat (pcase-lambda (`(,line ,kind ,text))
                         (format "line %d: %s: %s\n" line kind text))
                       shown)
            (when (length> problems (length shown))
              (format "(%d more)\n" (- (length problems) (length shown)))))))

(defun cool-ai-emacs-cut (text limit)
  "Return TEXT without its middle if it is longer than LIMIT characters."
  (if (<= (length text) limit) text
    (let ((half (/ limit 2)))
      (format "%s\n[… %d characters left out …]\n%s" (substring text 0 half)
              (- (length text) (* 2 half)) (substring text (- half))))))

;;;; The setup

(defun cool-ai-emacs--global-modes ()
  "Return the names of the global minor modes that are on."
  (sort (seq-filter (lambda (mode)
                      (and (boundp mode) (symbol-value mode)
                           (not (local-variable-if-set-p mode))))
                    minor-mode-list)))

(defun cool-ai-emacs-setup ()
  "Return the setup of this Emacs as text, for Claude."
  (let ((lines nil))
    (cl-flet ((add (label &rest arguments)
                (let ((text (apply #'format arguments)))
                  (unless (string-empty-p text)
                    (push (format "- %s: %s" label text) lines))))
              (names (list) (mapconcat (lambda (name) (format "%s" name))
                                       list ", ")))
      (add "Emacs" "%s, %s%s, running for %s" emacs-version
           system-configuration
           (cond ((daemonp) ", as a daemon") (noninteractive ", batch") (t ""))
           (emacs-uptime "%D, %z%h hours, %m minutes"))
      (add "Display" "%s"
           (if (display-graphic-p)
               (format "%s, %dx%d characters, font %s, %s background"
                       (or initial-window-system "graphic") (frame-width)
                       (frame-height)
                       (or (ignore-errors (face-attribute 'default :family))
                           "unknown")
                       (frame-parameter nil 'background-mode))
             (format "text terminal, %dx%d" (frame-width) (frame-height))))
      (add "Init directory" "%s (user-init-file %s)" user-emacs-directory
           (or user-init-file "none"))
      (add "Themes" "%s" (names custom-enabled-themes))
      (add "Global minor modes" "%s" (names (cool-ai-emacs--global-modes)))
      (add "Packages" "%s"
           (names (sort (copy-sequence
                         (bound-and-true-p package-activated-list)))))
      (add "Editing style" "%s"
           (cond ((bound-and-true-p evil-mode) "modal, Evil")
                 ((bound-and-true-p meow-global-mode) "modal, Meow")
                 ((bound-and-true-p cua-mode) "CUA keys")
                 (t "the usual keys of Emacs"))))
    (string-join (nreverse lines) "\n")))

(defun cool-ai-emacs-prompt ()
  "Return what Claude is told about its place in Emacs."
  (concat
   "# Emacs

You are talking with the user inside their running GNU Emacs, in a session \
buffer of the package cool-ai. It is the interface for you, in place of the \
terminal. Your Markdown is rendered: headings, lists, tables, math and \
highlighted code. Write files as `path/file.el:120`, that becomes a link to \
the line. Edits show as diffs, and buffers that visit a file you changed are \
updated at once.

The tools of the emacs server work on that same live Emacs, the one the user \
looks at. Use them whenever the question is about Emacs, a buffer, or what the \
user sees: look things up instead of guessing. `eval` runs Emacs Lisp in it: \
you can read and change any state, try out code you wrote, and do things for \
the user. Getting information and running code are two separate permissions, \
and either may be refused.

A message may end with <emacs-context>. Emacs adds it by itself, to say where \
the user is and what is selected. When it is missing nothing of that changed. \
\"This\", \"here\" and \"the buffer\" usually mean what it shows. Buffers can \
have unsaved changes that the file doesn't have; `read_buffer` shows the text \
as it is in Emacs."
   (when cool-ai-tell-setup
     (concat "\n\nThe setup of this Emacs:\n\n" (cool-ai-emacs-setup)))))

;;;; Tools for information

(defun cool-ai-emacs--buffer (name)
  "Return the buffer NAME, or the one of the user for nil.
NAME can be that of a file too."
  (cond ((or (null name) (equal name "")) (car (cool-ai-emacs-where)))
        ((get-buffer name))
        ((find-buffer-visiting (expand-file-name name)))
        ((seq-find (lambda (buffer)
                     (and (buffer-file-name buffer)
                          (string-suffix-p (concat "/" name)
                                           (buffer-file-name buffer))))
                   (buffer-list)))
        (t (error "There is no buffer %s" name))))

(defun cool-ai-emacs--state (_args)
  "Return what the user has before them, and what else is open."
  (let* ((where (cool-ai-emacs-where))
         (frames (seq-filter (lambda (frame) (eq (frame-visible-p frame) t))
                             (frame-list))))
    (concat
     (mapconcat (lambda (part) (nth 2 part))
                (cool-ai-emacs-context '(buffer region problems)) "\n")
     "\nWindows:\n"
     (mapconcat
      (lambda (frame)
        (mapconcat
         (lambda (window)
           (with-current-buffer (window-buffer window)
             (format "- %s%s, lines %d to %d%s\n" (buffer-name)
                     (if (eq window (cdr where)) " (the user is here)" "")
                     (line-number-at-pos (window-start window) t)
                     (line-number-at-pos
                      (min (point-max) (window-end window)) t)
                     (if (cdr frames)
                         (format ", in frame %s" (frame-parameter frame 'name))
                       ""))))
         (window-list frame 'no-minibuffer)))
      frames)
     "\nBuffers, the last used first:\n"
     (mapconcat (lambda (buffer)
                  (concat "- " (cool-ai-emacs--describe-buffer buffer) "\n"))
                (seq-take (seq-remove (lambda (buffer)
                                        (string-prefix-p " " (buffer-name
                                                              buffer)))
                                      (buffer-list))
                          60))
     "\nLast messages:\n" (cool-ai-emacs--tail "*Messages*" 8))))

(defun cool-ai-emacs--tail (name count)
  "Return the last COUNT lines of the buffer NAME."
  (if-let* ((buffer (get-buffer name)))
      (with-current-buffer buffer
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-max))
            (forward-line (- count))
            (buffer-substring-no-properties (point) (point-max)))))
    ""))

(defun cool-ai-emacs--read-buffer (args)
  "Return the lines of a buffer that ARGS ask for."
  (with-current-buffer (cool-ai-emacs--buffer (cool-ai-get args :buffer))
    (let ((about (cool-ai-emacs--describe-buffer (current-buffer))))
      (save-excursion
        (save-restriction
          (widen)
          (let* ((point (point))
                 (last (line-number-at-pos (point-max)))
                 (start (max 1 (or (cool-ai-get args :start) 1)))
                 (end (min last (or (cool-ai-get args :end) (+ start 1999))))
                 (beg (progn (goto-char (point-min)) (forward-line (1- start))
                             (point))))
            (goto-char (point-min))
            (forward-line end)
            (concat about
                    (format "\nLines %d to %d of %d, point is in line %d:\n"
                            start end last (line-number-at-pos point))
                    (cool-ai-emacs--lines beg (point) point))))))))

(defun cool-ai-emacs--setup-tool (args)
  "Return the part of the setup of Emacs that ARGS ask for."
  (pcase (cool-ai-get args :section)
    ("options"
     (let ((lines nil))
       (mapatoms
        (lambda (symbol)
          (when (and (custom-variable-p symbol) (boundp symbol)
                     (or (get symbol 'saved-value)
                         (get symbol 'customized-value)
                         (get symbol 'theme-value)
                         (not (equal (default-value symbol)
                                     (ignore-errors
                                       (eval (car (get symbol 'standard-value))
                                             t))))))
            (push (format "%s = %s" symbol
                          (cool-ai-emacs--value symbol 160))
                  lines))))
       (string-join (sort lines) "\n")))
    ("features" (mapconcat #'symbol-name
                           (sort (copy-sequence features)) " "))
    ("load-path" (string-join load-path "\n"))
    ("hooks"
     (let ((lines nil))
       (mapatoms (lambda (symbol)
                   (when (and (string-match-p "-\\(hook\\|functions\\)\\'"
                                              (symbol-name symbol))
                              (boundp symbol) (default-boundp symbol)
                              (default-value symbol))
                     (push (format "%s: %s" symbol
                                   (cool-ai-emacs--print
                                    (default-value symbol) 300))
                           lines))))
       (string-join (sort lines) "\n")))
    ("faces"
     (mapconcat (lambda (face)
                  (format "%s: %s" face
                          (cool-ai-emacs--print
                           (cl-loop for (attribute . value)
                                    in (face-all-attributes
                                        face (selected-frame))
                                    unless (eq value 'unspecified)
                                    append (list attribute value))
                           300)))
                (sort (face-list) :key #'symbol-name) "\n"))
    (_ (concat (cool-ai-emacs-setup)
               "\n\nMore: section options, features, load-path, hooks, faces."
               ))))

(defun cool-ai-emacs--print (value &optional limit)
  "Return VALUE as Lisp, at most LIMIT characters of it."
  (let ((print-length 400) (print-level 14) (print-circle t)
        (print-escape-newlines nil))
    (cool-ai-emacs-cut (condition-case error (prin1-to-string value)
                         (error (format "#<%s>" (error-message-string error))))
                       (or limit cool-ai-emacs-limit))))

(defun cool-ai-emacs--value (symbol &optional limit which)
  "Return the value of SYMBOL as text, but not if it is a secret.
WHICH is default for its default value, or original for the one that it
was defined with. LIMIT is as for ‘cool-ai-emacs--print’."
  (if (string-match-p (rx (or "passw" "passphrase" "secret" "token" "api-key"
                              "apikey" "credential" "recent-keys"))
                      (symbol-name symbol))
      "(not shown, it could be a secret)"
    (cool-ai-emacs--print
     (pcase which
       ('default (default-value symbol))
       ('original (ignore-errors (eval (car (get symbol 'standard-value)) t)))
       (_ (symbol-value symbol)))
     limit)))

(defun cool-ai-emacs--file-place (symbol type)
  "Return where SYMBOL is defined, as text. TYPE is as for ‘find-function’."
  (when-let* ((file (ignore-errors (find-lisp-object-file-name symbol type))))
    (format "Defined in %s\n"
            (if (eq file 'C-source) "the C code" file))))

(defun cool-ai-emacs--describe (args)
  "Return all there is to know of the symbol or key in ARGS."
  (let* ((name (or (cool-ai-get args :name) (error "No name")))
         (symbol (intern-soft name))
         (parts nil))
    (unless symbol (error "There is no symbol %s in this Emacs" name))
    (when (or (fboundp symbol) (macrop symbol) (special-form-p symbol))
      (let ((def (symbol-function symbol)))
        (push
         (concat
          (format "%s is %s%s\n" symbol
                  (cond ((commandp symbol) "an interactive command")
                        ((macrop symbol) "a macro")
                        ((special-form-p symbol) "a special form")
                        (t "a function"))
                  (cond ((autoloadp def) ", not loaded yet")
                        ((and def (symbolp def))
                         (format ", an alias of %s" def))
                        ((primitive-function-p def) ", built in")
                        ((native-comp-function-p def) ", compiled")
                        (t "")))
          (format "Usage: %s\n"
                  (let ((arglist (ignore-errors
                                   (help-function-arglist symbol t))))
                    (if (eq arglist t) "unknown"
                      (cons symbol (and (listp arglist) arglist)))))
          (cool-ai-emacs--file-place symbol def)
          (when-let* ((keys (and (commandp symbol)
                                 (cool-ai-emacs-with-user
                                   (where-is-internal symbol)))))
            (format "Keys: %s\n" (mapconcat #'key-description keys ", ")))
          (when-let* ((new (get symbol 'byte-obsolete-info)))
            (format "Obsolete, use %s\n" (car new)))
          "\n" (or (ignore-errors
                     (substitute-command-keys (documentation symbol)))
                   "Not documented.")
          "\n")
         parts)))
    (when (boundp symbol)
      (push
       (concat
        (format "%s is a variable%s\n" symbol
                (cond ((custom-variable-p symbol) " that is an option")
                      (t "")))
        (cool-ai-emacs-with-user
          (concat (format "Value%s: %s\n"
                          (if (local-variable-p symbol)
                              (format " in %s" (buffer-name)) "")
                          (cool-ai-emacs--value symbol 6000))
                  (when (and (local-variable-p symbol)
                             (default-boundp symbol))
                    (format "Default value: %s\n"
                            (cool-ai-emacs--value symbol 2000 'default)))))
        (when (custom-variable-p symbol)
          (format "Original value: %s\n"
                  (cool-ai-emacs--value symbol 2000 'original)))
        (cool-ai-emacs--file-place symbol 'defvar)
        "\n" (or (ignore-errors
                   (substitute-command-keys
                    (documentation-property symbol 'variable-documentation)))
                 "Not documented.")
        "\n")
       parts))
    (when (facep symbol)
      (push (concat (format "%s is a face\n" symbol)
                    (cool-ai-emacs--print
                     (seq-remove (lambda (pair) (eq (cdr pair) 'unspecified))
                                 (face-all-attributes symbol
                                                      (selected-frame))))
                    "\n" (cool-ai-emacs--file-place symbol 'defface)
                    "\n" (or (face-documentation symbol) "") "\n")
            parts))
    (if parts (string-join (nreverse parts) "\n")
      (format "%s is a symbol, but no function, variable or face" name))))

(defun cool-ai-emacs--search (args)
  "Return the symbols that match the pattern in ARGS."
  (let* ((pattern (or (cool-ai-get args :pattern) (error "No pattern")))
         (kind (cool-ai-get args :kind))
         (in-docs (cool-ai-get args :docs))
         (found nil) (count 0))
    (mapatoms
     (lambda (symbol)
       (let* ((function (and (fboundp symbol)
                             (member kind '(nil "any" "function" "command"))
                             (or (not (equal kind "command"))
                                 (commandp symbol))))
              (variable (and (or (get symbol 'variable-documentation)
                                 (boundp symbol))
                             (not (keywordp symbol))
                             (or (member kind '(nil "any" "variable"))
                                 (and (equal kind "option")
                                      (custom-variable-p symbol)))))
              (face (and (facep symbol) (member kind '(nil "any" "face"))))
              (doc (lambda ()
                     (or (and function
                              (ignore-errors (documentation symbol t)))
                         (and variable
                              (ignore-errors
                                (documentation-property
                                 symbol 'variable-documentation t)))
                         (and face (face-documentation symbol))))))
         (when (and (or function variable face)
                    (or (string-match-p pattern (symbol-name symbol))
                        (and in-docs
                             (when-let* ((text (funcall doc)))
                               (string-match-p pattern text)))))
           (cl-incf count)
           (push (format "%s (%s) %s" symbol
                         (string-join
                          (delq nil (list (and function
                                               (if (commandp symbol) "command"
                                                 "function"))
                                          (and variable "variable")
                                          (and face "face")))
                          ", ")
                         (car (split-string (or (funcall doc) "") "\n")))
                 found)))))
    (if (null found) (format "Nothing matches %s" pattern)
      (concat (string-join (seq-take (sort found) 150) "\n")
              (when (> count 150) (format "\n(%d more)" (- count 150)))))))

(defun cool-ai-emacs--keys (args)
  "Return what the key in ARGS runs, or the keys of the command in it."
  (cool-ai-emacs-with-user
    (let ((key (cool-ai-get args :key)) (command (cool-ai-get args :command)))
      (cond
       (key
        (let* ((keys (key-parse key)) (binding (key-binding keys t)))
          (cond
           ((null binding) (format "%s runs nothing in %s" key (buffer-name)))
           ((keymapp binding)
            (format "%s is a prefix in %s:\n%s" key (buffer-name)
                    (let ((lines nil))
                      (map-keymap
                       (lambda (event def)
                         (when def
                           (push (format "%s %s: %s" key
                                         (key-description (vector event))
                                         (if (symbolp def) def "…"))
                                 lines)))
                       (if (symbolp binding) (indirect-function binding)
                         binding))
                      (string-join (sort lines) "\n"))))
           (t (format "%s runs %s in %s (%s)" key binding (buffer-name)
                      major-mode)))))
       (command
        (let* ((symbol (or (intern-soft command)
                           (error "There is no command %s" command)))
               (keys (where-is-internal symbol)))
          (if keys (format "%s is on %s" symbol
                           (mapconcat #'key-description keys ", "))
            (format "%s is on no key in %s" symbol (buffer-name)))))
       (t (error "Give a key or a command"))))))

(defun cool-ai-emacs--log-tool (args)
  "Return the end of the log that ARGS ask for."
  (let ((lines (min 2000 (or (cool-ai-get args :lines) 60)))
        (name (or (cool-ai-get args :buffer) "*Messages*")))
    (concat (cool-ai-emacs--tail name lines)
            (when (and (equal name "*Messages*") (get-buffer "*Warnings*"))
              (concat "\nWarnings:\n" (cool-ai-emacs--tail "*Warnings*" 40)))
            (when (and (equal name "*Messages*") (get-buffer "*Backtrace*"))
              (concat "\nBacktrace:\n"
                      (cool-ai-emacs--tail "*Backtrace*" 60))))))

(defun cool-ai-emacs--problems-tool (args)
  "Return the errors and warnings in the buffer in ARGS, or in all."
  (let ((buffers (if (cool-ai-get args :buffer)
                     (list (cool-ai-emacs--buffer (cool-ai-get args :buffer)))
                   (buffer-list)))
        (parts nil))
    (dolist (buffer buffers)
      (when-let* ((problems (cool-ai-emacs-problems buffer)))
        (push (concat (or (cool-ai-buffer-file buffer) (buffer-name buffer))
                      ":\n"
                      (cool-ai-emacs--format-problems problems))
              parts)))
    (if parts (string-join (nreverse parts) "\n")
      "No problems, in buffers with Flymake or Flycheck")))

(defun cool-ai-emacs--definitions (args)
  "Return where the name in ARGS is defined, or used."
  (require 'xref)
  (let* ((name (or (cool-ai-get args :name) (error "No name")))
         (uses (cool-ai-get args :uses)))
    (with-current-buffer (cool-ai-emacs--buffer (cool-ai-get args :buffer))
      (let* ((backend (or (xref-find-backend)
                          (error "Nothing finds definitions in %s"
                                 (buffer-name))))
             (items (if uses (xref-backend-references backend name)
                      (xref-backend-definitions backend name))))
        (if (null items) (format "Found no %s of %s"
                                 (if uses "uses" "definition") name)
          (mapconcat
           (lambda (item)
             (let ((location (xref-item-location item)))
               (format "%s:%s: %s" (xref-location-group location)
                       (or (ignore-errors (xref-location-line location))
                           (ignore-errors
                             (cool-ai-emacs--location-line location))
                           "?")
                       (substring-no-properties (xref-item-summary item)))))
           (seq-take items 200) "\n"))))))

(defun cool-ai-emacs--location-line (location)
  "Return the line of LOCATION, of xref, by looking at the place itself."
  (let ((buffers (buffer-list)) (inhibit-message t))
    (unwind-protect
        (let ((marker (xref-location-marker location)))
          (with-current-buffer (marker-buffer marker)
            (line-number-at-pos marker t)))
      ;; What had to be opened for this is closed again.
      (dolist (buffer (buffer-list))
        (unless (memq buffer buffers) (kill-buffer buffer))))))

(defun cool-ai-emacs--look (_args)
  "Return a picture of the frame of the user, or its text."
  (let ((frame (window-frame (or (cdr (cool-ai-emacs-where))
                                 (selected-window)))))
    (if (and (display-graphic-p frame) (fboundp 'x-export-frames))
        (progn
          (redisplay t)
          (vector (list :type "image" :mimeType "image/png"
                        :data (base64-encode-string
                               (x-export-frames frame 'png) t))
                  (list :type "text"
                        :text (format "The frame, %dx%d characters."
                                      (frame-width frame)
                                      (frame-height frame)))))
      (mapconcat
       (lambda (window)
         (with-current-buffer (window-buffer window)
           (format "%s:\n%s\n" (buffer-name)
                   (buffer-substring-no-properties
                    (window-start window)
                    (min (point-max) (window-end window t))))))
       (window-list frame 'no-minibuffer) "\n"))))

;;;; The tool that runs code

(defun cool-ai-emacs--read-all (code)
  "Return all the forms in CODE, a string."
  (with-temp-buffer
    ;; To know what a comment is.
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (insert code)
    (goto-char (point-min))
    (let ((forms nil))
      (while (progn (forward-comment (buffer-size)) (not (eobp)))
        (push (condition-case error (read (current-buffer))
                (end-of-file
                 (error "The code isn’t whole: a list or string is still open"))
                (error (error "Can’t read the code, line %d: %s"
                              (line-number-at-pos)
                              (error-message-string error))))
              forms))
      (nreverse forms))))

(defun cool-ai-emacs--backtrace ()
  "Return the calls that the code of Claude was in, as text."
  (let ((lines nil) (done nil))
    (mapbacktrace
     (lambda (evald function args _flags)
       ;; ‘eval’ is where the code of Claude began.
       (cond ((eq function 'eval) (setq done t))
             ((or done (not evald) (not (symbolp function))
                  (memq function '( cool-ai-emacs--backtrace mapbacktrace
                                    signal error handler-bind-1 funcall apply
                                    byte-code))
                  (length> lines 11)))
             (t (push (format "  %s%s" function
                              (cool-ai-emacs--print (or args "()") 160))
                      lines)))))
    (string-join (nreverse lines) "\n")))

(defun cool-ai-emacs-eval (code &optional buffer)
  "Run CODE, a string of Lisp, where the user is, or in BUFFER.
Return (TEXT . FAILED): the value, what was printed, and the messages,
as text."
  (let* ((forms (cool-ai-emacs--read-all code))
         (output (generate-new-buffer " *cool-ai output*" t))
         (messages (with-current-buffer (messages-buffer) (point-max-marker)))
         (trace nil) (failed nil) (value nil) (quit nil))
    (unwind-protect
        (progn
          (setq value
                (condition-case error
                    (handler-bind
                        ((error (lambda (_error)
                                  (setq trace (cool-ai-emacs--backtrace)))))
                      (let* ((standard-output output)
                             (inhibit-message t)
                             ;; A question would wait for the user, who is
                             ;; doing something else.
                             (debug-on-error nil)
                             (run (lambda ()
                                    (undo-boundary)
                                    (let ((result nil) (inhibit-quit nil))
                                      (dolist (form forms result)
                                        (setq result (eval form t)))))))
                        (if buffer
                            (with-current-buffer buffer (funcall run))
                          (cool-ai-emacs-with-user (funcall run)))))
                  (quit (setq failed t quit t) nil)
                  (error (setq failed t) (error-message-string error))))
          (let ((printed (with-current-buffer output (buffer-string)))
                (said (with-current-buffer (messages-buffer)
                        (buffer-substring-no-properties
                         (min messages (point-max)) (point-max)))))
            (cons
             (concat
              (cond (quit "The user stopped it with C-g")
                    (failed (format "Error: %s%s" value
                                    (if (member trace '(nil "")) ""
                                      (concat "\nIn:\n" trace))))
                    ((stringp value) (cool-ai-emacs-cut
                                      (substring-no-properties value)
                                      cool-ai-emacs-limit))
                    (t (cool-ai-emacs--print value)))
              (unless (string-blank-p printed)
                (concat "\n\nPrinted:\n"
                        (cool-ai-emacs-cut printed cool-ai-emacs-limit)))
              (unless (string-blank-p said)
                (concat "\n\nMessages:\n" (cool-ai-emacs-cut said 8000))))
             failed)))
      (set-marker messages nil)
      (kill-buffer output))))

;;;; All the tools

(defun cool-ai-emacs--schema (required &rest properties)
  "Return the schema of an object with PROPERTIES.
Each of them is (NAME TYPE DESCRIPTION [VALUES...]). REQUIRED are the
names of those that can’t be left out."
  (append
   (list :type "object"
         :properties
         (cl-loop for (name type description . values) in properties
                  append (list (intern (concat ":" name))
                               `( :type ,type :description ,description
                                  ,@(when values
                                      (list :enum (vconcat values)))))))
   (when required (list :required (vconcat required)))))

(defconst cool-ai-emacs--info-tools
  `(( "state" "Look around" cool-ai-emacs--state
      "What the user has before them in Emacs right now: the current buffer, \
point, the lines around it, the selected text, problems, all windows, the open \
buffers and the last messages."
      ,(cool-ai-emacs--schema nil))
    ( "read_buffer" "Read buffer" cool-ai-emacs--read-buffer
      "Read the text of a buffer as it is in Emacs, with line numbers and \
unsaved changes. Works for any buffer, also those without a file, like *Help* \
or a shell."
      ,(cool-ai-emacs--schema
        nil
        '("buffer" "string" "Name of the buffer, or the file it visits. \
Without it: the buffer the user is in.")
        '("start" "integer" "First line, 1 by default.")
        '("end" "integer" "Last line.")))
    ( "setup" "Setup" cool-ai-emacs--setup-tool
      "How this Emacs is set up: version, display, init files, themes, modes \
and packages. With a section: every changed option with its value, the loaded \
features, load-path, hooks, or faces with their attributes."
      ,(cool-ai-emacs--schema
        nil '("section" "string" "What to list in full."
              "overview" "options" "features" "load-path" "hooks" "faces")))
    ( "describe" "Describe" cool-ai-emacs--describe
      "Everything Emacs knows of a symbol: documentation, arguments, value in \
the user's buffer, default, keys, and the file that defines it. For functions, \
commands, macros, variables, options, faces and modes."
      ,(cool-ai-emacs--schema '("name") '("name" "string" "The symbol.")))
    ( "search_symbols" "Search symbols" cool-ai-emacs--search
      "Find commands, functions, variables, options and faces by name, or by \
what their documentation says."
      ,(cool-ai-emacs--schema
        '("pattern")
        '("pattern" "string" "A regular expression of Emacs.")
        '("kind" "string" "Only these."
          "any" "function" "command" "variable" "option" "face")
        '("docs" "boolean" "Search the documentation too.")))
    ( "keys" "Keys" cool-ai-emacs--keys
      "What a key does in the user's buffer, what follows a prefix, or which \
keys a command is on."
      ,(cool-ai-emacs--schema
        nil '("key" "string" "A key as in \"C-x C-f\".")
        '("command" "string" "A command.")))
    ( "messages" "Messages" cool-ai-emacs--log-tool
      "The end of *Messages*, with warnings and the last backtrace, or the end \
of another buffer."
      ,(cool-ai-emacs--schema
        nil '("lines" "integer" "How many lines, 60 by default.")
        '("buffer" "string" "Another buffer, like *compilation*.")))
    ( "problems" "Problems" cool-ai-emacs--problems-tool
      "The errors and warnings that Flymake or Flycheck found, in one buffer \
or in all of them."
      ,(cool-ai-emacs--schema
        nil '("buffer" "string" "Name of a buffer or file.")))
    ( "definitions" "Definitions" cool-ai-emacs--definitions
      "Where a name is defined, or everywhere it is used, as the xref backend \
of the buffer knows it: the language server, tags, or Lisp itself."
      ,(cool-ai-emacs--schema
        '("name") '("name" "string" "The name to find.")
        '("uses" "boolean" "Find where it is used instead.")
        '("buffer" "string" "A buffer or file of the language, by default the \
one the user is in.")))
    ( "look" "Look" cool-ai-emacs--look
      "A picture of the frame as the user sees it, with all its windows, \
colors and fonts. Use it to check how something looks."
      ,(cool-ai-emacs--schema nil)))
  "The tools for information, as (NAME TITLE FUNCTION DESCRIPTION SCHEMA).")

(defconst cool-ai-emacs--code-schema
  (cool-ai-emacs--schema
   '("code") '("code" "string" "The code, one or more forms.")
   '("description" "string" "What it does, in a few words, for the user.")
   '("buffer" "string" "Run it in this buffer instead of the user's."))
  "The schema of the arguments of the eval tool.")

(defconst cool-ai-emacs--code-description
  "Run Emacs Lisp in the running Emacs of the user and get the value of the \
last form, what was printed, and the messages. It runs with lexical binding, \
in the window and buffer the user is in, with point where they left it, so \
(point), (region-beginning) or (find-file ...) mean theirs. Everything stays: \
definitions, variables, text, windows. Emacs waits while it runs, so keep it \
short, never wait or loop for long, and don't use functions that ask the user \
something."
  "What Claude is told about the eval tool.")

(defun cool-ai-emacs-tool-names (kind)
  "Return the names of the tools for KIND, info or code, as claude has them."
  (mapcar (lambda (name) (concat "mcp__emacs__" name))
          (if (eq kind 'code) '("eval")
            (mapcar #'car cool-ai-emacs--info-tools))))

(defun cool-ai-emacs-tools (permit)
  "Return the tools of Emacs for a link, see ‘cool-ai-link-start’.
PERMIT decides each time one is used. It is called with the KIND of
the permission, info or code, the NAME of the tool, its ARGS, the ID
of the call, non-nil if it is about something PRIVATE, and a function.
It calls that one with t and the arguments to go on with, or with nil
and the reason not to."
  (cl-flet
      ((tool (kind name title description schema run)
         (list
          :name name :title title :description description :schema schema
          :read-only (eq kind 'info)
          :function
          (lambda (args done id)
            (funcall
             permit kind name args id (cool-ai-emacs--private-args-p name args)
             (lambda (allowed args)
               (if (not allowed)
                   (funcall done (or args "The user doesn’t allow this") t)
                 (condition-case error
                     (let ((result (with-local-quit (funcall run args))))
                       (if (and (consp result) (stringp (car result)))
                           (funcall done (car result) (cdr result))
                         (funcall done (if (stringp result)
                                           (cool-ai-emacs-cut
                                            result cool-ai-emacs-limit)
                                         (or result "")))))
                   (error (funcall done (error-message-string error)
                                   t))))))))))
    (append
     (cl-loop for (name title function description schema)
              in cool-ai-emacs--info-tools
              collect (tool 'info name title description schema function))
     (list
      (tool 'code "eval" "Run Emacs Lisp" cool-ai-emacs--code-description
            cool-ai-emacs--code-schema
            (lambda (args)
              (cool-ai-emacs-eval
               (or (cool-ai-get args :code) "")
               (when-let* ((name (cool-ai-get args :buffer)))
                 (cool-ai-emacs--buffer name)))))))))

(defun cool-ai-emacs--private-args-p (name args)
  "Return non-nil if the tool NAME with ARGS is about something private."
  (when (member name '("read_buffer" "messages" "state"))
    (when-let* ((buffer (ignore-errors
                          (unless (and (equal name "messages")
                                       (null (cool-ai-get args :buffer)))
                            (cool-ai-emacs--buffer
                             (cool-ai-get args :buffer))))))
      (cool-ai-emacs-private-p buffer))))

;;;; Buffers of changed files

(defun cool-ai-emacs-sync-file (file &optional line-ranges)
  "Show in Emacs what Claude just did to FILE.
A buffer that visits it is read again, unless it has changes of its
own. LINE-RANGES, a list of (FIRST . LAST), light up for a moment."
  (when-let* ((buffer (find-buffer-visiting file)))
    (with-current-buffer buffer
      (if (buffer-modified-p)
          (message "%s has unsaved changes, and Claude changed the file"
                   (buffer-name))
        (unless (verify-visited-file-modtime buffer)
          (let ((inhibit-message t))
            (revert-buffer 'ignore-auto 'noconfirm 'preserve-modes)))
        (when (get-buffer-window buffer t)
          (save-excursion
            (save-restriction
              (widen)
              (pcase-dolist (`(,first . ,last) (seq-take line-ranges 50))
                (goto-char (point-min))
                (forward-line (1- first))
                (let ((beg (point)))
                  (forward-line (max 1 (1+ (- last first))))
                  (cool-ai-flash beg (point)))))))))))

(defun cool-ai-emacs-write-file (file text)
  "Write TEXT to FILE, with the encoding and the line ends that it has.
A buffer that visits it shows that at once."
  (let* ((now (and (file-readable-p file)
                   (with-temp-buffer
                     (insert-file-contents file)
                     last-coding-system-used)))
         (ends (and now (coding-system-eol-type now)))
         (coding-system-for-write
          (coding-system-change-eol-conversion
           (if (memq (and now (coding-system-base now))
                     '(nil undecided no-conversion prefer-utf-8))
               'utf-8
             now)
           (if (integerp ends) ends 0))))
    (write-region text nil file nil 'silent))
  (cool-ai-emacs-sync-file file))

(defun cool-ai-emacs-unsaved (file)
  "Return the buffer that visits FILE if it has unsaved changes."
  (when-let* ((buffer (and file (find-buffer-visiting file)))
              ((buffer-modified-p buffer)))
    buffer))

(provide 'cool-ai-emacs)
;;; cool-ai-emacs.el ends here
