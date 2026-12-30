;;; cool-ai-package-tests.el --- Tests of the package as a whole  -*- lexical-binding: t; -*-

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

;; What all files have in common, the options, the commands and keys for all of
;; Emacs, and how the package is installed, loaded and unloaded. For the last of
;; these another Emacs runs.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))
(require 'cus-edit)
(require 'lisp-mnt)
(require 'package)
(require 'wid-edit)

;;;; Helpers

(defconst cool-ai-package-test-root
  (file-name-directory (directory-file-name cool-ai-test-directory))
  "The folder of the package.")

(defun cool-ai-package-test-files ()
  "Return the files of the package, without the tests."
  (cons (expand-file-name "cool-ai.el" cool-ai-package-test-root)
        (mapcan (lambda (folder)
                  (directory-files (expand-file-name
                                    folder cool-ai-package-test-root)
                                   t "\\`cool-ai-.*\\.el\\'"))
                '("core" "display" "emacs" "session" "editing"))))

(defun cool-ai-package-test-symbols ()
  "Return all that the package defines, as (KIND . SYMBOL)."
  (seq-uniq
   (cl-loop
    for file in (cool-ai-package-test-files)
    for name = (file-name-sans-extension file)
    append (cl-loop
            for entry in (cdr (seq-find
                               (lambda (entry)
                                 (and (stringp (car entry))
                                      (equal (file-name-sans-extension
                                              (car entry))
                                             name)))
                               load-history))
            for (kind . symbol) = (if (consp entry) entry (cons 'defvar entry))
            unless (memq kind '(require provide define-symbol-props))
            collect (cons kind symbol)))))

(defun cool-ai-package-test-emacs (&rest forms)
  "Run FORMS in an Emacs of its own, and return the value of the last one."
  (with-temp-buffer
    (let* ((print-length nil) (print-level nil)
           (file (cool-ai-test-file
                  "forms.el"
                  (format ";;; -*- lexical-binding: t; -*-\n%S\n"
                          `(let ((value (progn ,@forms)))
                             (princ (format "\nVALUE:%S\n" value))))))
           (code (call-process
                  (expand-file-name invocation-name invocation-directory)
                  nil t nil "-Q" "--batch" "-l" file)))
      (goto-char (point-max))
      (unless (and (eql code 0) (search-backward "\nVALUE:" nil t))
        (ert-fail (list "Emacs failed" code (buffer-string))))
      (goto-char (match-end 0))
      (read (current-buffer)))))

;;;; The files

(ert-deftest cool-ai-package/files ()
  "Each file is made the same way, and all of them are loaded."
  (let ((files (cool-ai-package-test-files)))
    (should (length= files 15))
    (dolist (file files)
      (let ((name (file-name-base file)))
        (ert-info (name :prefix "File: ")
          (should (featurep (intern name)))
          (with-temp-buffer
            (insert-file-contents file)
            (should (looking-at-p (concat ";;; " name "\\.el --- .*  -\\*- \
lexical-binding: t; -\\*-$")))
            (should (search-forward "\n;; THIS WORK IS IN THE PUBLIC DOMAIN.\n"
                                    nil t))
            (should (search-forward "\n;;; Commentary:\n" nil t))
            (should (search-forward "\n;;; Code:\n" nil t))
            (should (search-forward (format "\n(provide '%s)\n;;; %s.el ends \
here\n"
                                            name name)
                                    nil t))
            (should (eobp))))))))

(ert-deftest cool-ai-package/version ()
  "The version is the same everywhere, and nobody can miss that it is ALPHA."
  (let ((alpha "ALPHA software. Things will change and it may be unstable"))
    (with-temp-buffer
      (insert-file-contents (car (cool-ai-package-test-files)))
      (should (equal (lm-header "Version") cool-ai-version))
      (let ((package (package-buffer-info)))
        (should (eq (package-desc-name package) 'cool-ai))
        (should (equal (package-desc-reqs package) '((emacs (31 1)))))
        (should (string-search "ALPHA" (package-desc-summary package))))
      (should (string-search (string-replace "software" "SOFTWARE" alpha)
                             (buffer-string))))
    (should (string-search "alpha" cool-ai-version))
    (should (string-search alpha (get 'cool-ai 'group-documentation)))
    (should (string-search alpha cool-ai-look-alpha))
    (cool-ai-test-session session nil
      (should (string-search alpha (string-replace
                                    "\n" " " (cool-ai-test-look session)))))))

(ert-deftest cool-ai-package/names ()
  "All that is defined has the name of the package in front."
  (let ((symbols (cool-ai-package-test-symbols)))
    (should (length> symbols 1000))
    (should-not
     (cl-loop for (_ . symbol) in symbols
              unless (string-prefix-p "cool-ai" (format "%s" symbol))
              collect symbol))))

(ert-deftest cool-ai-package/options ()
  "Each option can be changed with Customize, and has a value that fits."
  (let ((options (seq-filter #'custom-variable-p
                             (mapcar #'cdr
                                     (seq-filter
                                      (lambda (entry)
                                        (and (eq (car entry) 'defvar)
                                             ;; Emacs has no group for these.
                                             (not (string-suffix-p
                                                   "-mode-hook"
                                                   (symbol-name
                                                    (cdr entry))))))
                                      (cool-ai-package-test-symbols)))))
        (grouped nil))
    (named-let walk ((group 'cool-ai))
      (should (get group 'group-documentation))
      (pcase-dolist (`(,member ,kind) (get group 'custom-group))
        (if (eq kind 'custom-group) (walk member) (push member grouped))))
    (should (length> options 50))
    (dolist (option options)
      (ert-info ((symbol-name option) :prefix "Option: ")
        (should (memq option grouped))
        (should (documentation-property option 'variable-documentation))
        (let ((type (get option 'custom-type)))
          (should type)
          (should (widget-apply (widget-convert type) :match
                                (default-value option)))
          (should (equal (custom--standard-value option)
                         (default-value option))))))
    (dolist (face (seq-filter #'facep (mapcar #'cdr
                                              (cool-ai-package-test-symbols))))
      (when (get face 'face-defface-spec)
        (ert-info ((symbol-name face) :prefix "Face: ")
          (should (memq face grouped))
          (should (face-documentation face)))))))

(ert-deftest cool-ai-package/commands ()
  "All that is there before the package is loaded is there after that."
  (let ((count 0))
    (with-temp-buffer
      (insert-file-contents (car (cool-ai-package-test-files)))
      (search-forward "(dolist (command")
      (search-forward "'")
      (pcase-dolist (`(,command ,help) (read (current-buffer)))
        (ert-info ((symbol-name command) :prefix "Command: ")
          (cl-incf count)
          (should (commandp command))
          (should (string-suffix-p "." help))
          (should (documentation command)))))
    (should (> count 20))))

(ert-deftest cool-ai-package/readme ()
  "What README.md says is there is there."
  (let ((file (expand-file-name "README.md" cool-ai-package-test-root))
        (names nil) (count 0))
    (skip-unless (file-exists-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (should (search-forward "**This is ALPHA software. Things will change \
and it may be unstable.**" nil t))
      (while (re-search-forward "\\_<cool-ai\\(?:-[a-z]+\\)*\\_>" nil t)
        (cl-pushnew (intern (match-string 0)) names))
      (should (length> names 40))
      (dolist (name names)
        (ert-info ((symbol-name name) :prefix "Name: ")
          (should (or (fboundp name) (boundp name) (get name 'custom-group)))))
      ;; The keys for all of Emacs.
      (goto-char (point-min))
      (while (re-search-forward "^| `C-c a \\([^`]+\\)` +| `\\([^`]+\\)`" nil t)
        (cl-incf count)
        (should (eq (keymap-lookup cool-ai-map (match-string 1))
                    (intern (match-string 2)))))
      (should (> count 10))
      ;; Those of a session.
      (goto-char (point-min))
      (while (re-search-forward "`\\(C-c C-[a-z]\\|C-c \\?\\|M-[a-z]\\|C-j\\)`"
                                nil t)
        (ert-info ((match-string 1) :prefix "Key: ")
          (should (or (keymap-lookup cool-ai-session-mode-map (match-string 1))
                      (keymap-lookup cool-ai-cocreate-map
                                     (match-string 1)))))))))

;;;; For all of Emacs

(ert-deftest cool-ai-package/keys ()
  "The keys for any buffer are all commands, and none is taken by itself."
  (let ((count 0))
    (map-keymap (lambda (_ command)
                  (cl-incf count)
                  (should (commandp command))
                  (should (documentation command)))
                cool-ai-map)
    (should (> count 20)))
  (should (eq (indirect-function 'cool-ai-map) cool-ai-map))
  (let ((map (make-sparse-keymap)))
    (keymap-set map "C-c a" 'cool-ai-map)
    (should (eq (lookup-key map (kbd "C-c a e")) 'cool-ai-edit))
    (should (eq (lookup-key map (kbd "C-c a TAB")) 'cool-ai-cocreate))))

(ert-deftest cool-ai-package/context-menu ()
  "The menu of the right mouse button can have what Claude can do."
  (cool-ai-test-with nil
    (switch-to-buffer "*code*")
    (emacs-lisp-mode)
    (insert "(one)\n\n(defun two ()\n  2)\n")
    (setq-local transient-mark-mode t)
    (goto-char (point-min))
    (let* ((click (list 'mouse-3 (list (selected-window) 12 '(0 . 0) 0 nil 12)))
           (called nil)
           (labels (lambda (menu)
                     (let ((labels nil))
                       (map-keymap (lambda (key item)
                                     (when (consp item)
                                       (push (list key (nth 1 item)) labels)))
                                   menu)
                       (nreverse labels))))
           (menu (cool-ai-context-menu (make-sparse-keymap "Menu") click))
           (sub (lookup-key menu [cool-ai])))
      (should (= (point) 1))
      (should (equal (cadr (assq 'cool-ai (funcall labels menu))) "Claude"))
      (should (equal (mapcar #'car (funcall labels sub))
                     (mapcar #'cadr (cool-ai-act-choices))))
      ;; What is clicked at is what it is about.
      (cl-letf (((symbol-function 'cool-ai-explain)
                 (lambda () (interactive) (setq called (point)))))
        (call-interactively (lookup-key sub [cool-ai-explain]))
        (should (equal called 12))
        ;; But if something is selected it is that.
        (goto-char 1)
        (push-mark 6 t t)
        (call-interactively (lookup-key sub [cool-ai-explain]))
        (should (equal called 1))))
    (cool-ai-test-session session nil
      (should (equal (cool-ai-context-menu (make-sparse-keymap) nil)
                     (make-sparse-keymap))))))

(ert-deftest cool-ai-package/doctor ()
  "The Doctor listens, and knows nothing of what goes on in Emacs."
  (cool-ai-test-with '(("" (fake-say "💬 Why do you say that?")))
    (cool-ai-doctor)
    (let ((session cool-ai-this-session))
      (cool-ai-test-idle session)
      (should (string-search "Tell me about your problems."
                             (cool-ai-test-look session)))
      (should (string-search "What is on your mind?"
                             (cool-ai-test-hint session)))
      (cool-ai-test-say session "My toaster is sad")
      (should (equal (cool-ai-session-answer session)
                     "💬 Why do you say that?"))
      (should (equal (cool-ai-test-got 'user) '("My toaster is sad")))
      (should (equal (cool-ai-test-option "--system-prompt")
                     cool-ai-doctor-prompt))
      (should (equal (cool-ai-test-option "--tools") "Read,WebFetch,WebSearch"))
      (should (eq (cool-ai-session-info session) 'never))
      (should (eq (cool-ai-session-code session) 'never)))))

;;;; Another Emacs

(ert-deftest cool-ai-package/loading ()
  "Loading it changes nothing outside of it."
  (cool-ai-test-with nil
    (should
     (equal
      (cool-ai-package-test-emacs
       `(let* ((print-circle t)
               (known (lambda ()
                        (let ((all nil))
                          (mapatoms
                           (lambda (symbol)
                             (and (boundp symbol)
                                  (string-match-p "-\\(?:hook\\|functions\\|\
hooks\\|alist\\)\\'"
                                                  (symbol-name symbol))
                                  (not (string-prefix-p "cool-ai"
                                                        (symbol-name symbol)))
                                  (push (cons symbol
                                              (default-value symbol))
                                        all))))
                          all)))
               (keys (copy-keymap global-map))
               (before (funcall known))
               (timers (length (append timer-list timer-idle-list))))
          (add-to-list 'load-path ,cool-ai-package-test-root)
          (require 'cool-ai)
          (list (equal keys global-map)
                (- (length (append timer-list timer-idle-list)) timers)
                (process-list)
                ;; What it needs of Emacs itself changes some of them too.
                (cl-loop for (symbol . value) in before
                         when (and (not (equal value (default-value symbol)))
                                   (string-search
                                    "cool-ai"
                                    (prin1-to-string (default-value symbol))))
                         collect symbol))))
      ;; That is about its groups, its modes, and Evil.
      '(t 0 nil ( custom-current-group-alist after-load-alist
                  minor-mode-alist minor-mode-map-alist))))))

(ert-deftest cool-ai-package/unloading ()
  "After it is unloaded nothing is left of it, and it can come back."
  (cool-ai-test-with '(("" (fake-say "Yes")))
    (cool-ai-test-file "text.txt" "One.\n")
    (should
     (equal
      (cool-ai-package-test-emacs
       `(progn
          (add-to-list 'load-path ,cool-ai-package-test-root)
          (require 'cool-ai)
          (setopt cool-ai-program ,cool-ai-program)
          (let* ((buffer (cool-ai))
                 (open (condition-case nil (unload-feature 'cool-ai)
                         (error 'refused)))
                 (wait (lambda (done)
                         (let ((end (+ (float-time) 10)))
                           (while (not (funcall done))
                             (when (> (float-time) end) (error "Too long"))
                             (accept-process-output nil 0.05)))))
                 (left nil))
            (kill-buffer buffer)
            ;; There is something of all that can go on without a session.
            (find-file ,(cool-ai-test-file "text.txt"))
            (cool-ai-global-cocreate-mode 1)
            (cool-ai-cocreate)
            (funcall wait (lambda () cool-ai-cocreate--ghost))
            (cool-ai-edit 1 5 "x")
            (funcall wait (lambda () (cool-ai-edit-new (car cool-ai-edits))))
            (cool-ai-help)
            (unload-feature 'cool-ai)
            (accept-process-output nil 0.2)
            (mapatoms (lambda (symbol)
                        (when (and (string-prefix-p "cool-ai"
                                                    (symbol-name symbol))
                                   (or (fboundp symbol) (featurep symbol)))
                          (push symbol left))))
            (list open left (format "%S" (process-list))
                  (with-current-buffer "text.txt"
                    (list (format "%S" (overlays-in 1 6))
                          (cl-remove-if-not
                           (lambda (function)
                             (string-prefix-p "cool-ai"
                                              (format "%s" function)))
                           (append post-command-hook after-change-functions
                                   change-major-mode-hook kill-buffer-hook))))
                  (let ((print-length 9) (print-level 5))
                    (cl-loop for timer in (append timer-list timer-idle-list)
                             for text = (format "%S" (timer--function timer))
                             when (string-search "cool-ai" text) collect text))
                  (progn (require 'cool-ai)
                         (setopt cool-ai-program ,cool-ai-program)
                         (with-current-buffer (cool-ai)
                           (prog1 major-mode (kill-buffer))))))))
      '(refused nil "nil" ("nil" nil) nil cool-ai-session-mode)))))

(ert-deftest cool-ai-package/installing ()
  "It can be installed as a package, and is loaded when it is used."
  (cool-ai-test-with nil
    (let ((source (cool-ai-test-file "source/")))
      (dolist (file (cons (expand-file-name ".elpaignore"
                                            cool-ai-package-test-root)
                          (cool-ai-package-test-files)))
        (let ((to (expand-file-name
                   (file-relative-name file cool-ai-package-test-root) source)))
          (make-directory (file-name-directory to) t)
          (when (file-exists-p file) (copy-file file to))))
      (let ((start `(progn (require 'package)
                           (setq package-user-dir ,(cool-ai-test-file "elpa"))
                           (package-initialize))))
        (should (equal (cool-ai-package-test-emacs
                        start `(package-install-file ,source)
                        `(length (directory-files-recursively
                                  package-user-dir "\\.elc\\'")))
                       15))
        (should (equal (cool-ai-package-test-emacs
                        start
                        '(list (featurep 'cool-ai)
                               (autoloadp (symbol-function 'cool-ai))
                               (commandp 'cool-ai-edit)
                               (autoloadp (symbol-function 'cool-ai-map))
                               (keymapp 'cool-ai-map)
                               (custom-variable-p
                                'cool-ai-global-cocreate-mode)
                               (progn (cool-ai-help) (featurep 'cool-ai))
                               (file-name-extension
                                (symbol-file 'cool-ai-dock-setup 'defun))
                               cool-ai-version))
                       `(nil t t t t t t "elc" ,cool-ai-version)))))))

(ert-deftest cool-ai-package/saved ()
  "Saved options count, whether they are set before it is loaded or after."
  (cool-ai-test-with nil
    (let ((load `(progn (add-to-list 'load-path ,cool-ai-package-test-root)
                        (require 'cool-ai)))
          (saved '(custom-set-variables
                   '(cool-ai-global-cocreate-mode t)
                   '(cool-ai-cocreate-model "sonnet")
                   '(cool-ai-zoom 3)))
          (look '(progn
                   (find-file "a.txt")
                   (prog1 (list cool-ai-global-cocreate-mode
                                cool-ai-cocreate-mode
                                cool-ai-cocreate-model cool-ai-zoom
                                (process-list))
                     (cool-ai-global-cocreate-mode -1)))))
      (dolist (forms (list (list load saved) (list saved load)))
        (should (equal (apply #'cool-ai-package-test-emacs
                              (append forms (list look)))
                       '(t t "sonnet" 3 nil)))))))

(provide 'cool-ai-package-tests)
;;; cool-ai-package-tests.el ends here
