;;; cool-ai-emacs-tests.el --- Tests of what Claude has of Emacs -*- lexical-binding: t; -*-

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

;; What Claude is told of Emacs, and what its tools do in it.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))

(defun cool-ai-emacs-test-show (name text)
  "Show a buffer NAME with TEXT, and return it.
Point is where TEXT has a bar, or else at its end."
  (switch-to-buffer (get-buffer-create name))
  (erase-buffer)
  (insert text)
  (when (search-backward "|" nil t) (delete-char 1))
  (current-buffer))

(defun cool-ai-emacs-test-use (name &rest args)
  "Use the tool NAME with ARGS, and return (ANSWER . FAILED)."
  (let ((tool (seq-find (lambda (tool) (equal (plist-get tool :name) name))
                        (cool-ai-emacs-tools
                         (lambda (_kind _name args _id _private done)
                           (funcall done t args)))))
        (answer nil))
    (funcall (plist-get tool :function) args
             (lambda (text &optional failed) (setq answer (cons text failed)))
             "id")
    answer))

(defun cool-ai-emacs-test-tool (name &rest args)
  "Use the tool NAME with ARGS, and return what it answers."
  (pcase-let ((`(,text . ,failed) (apply #'cool-ai-emacs-test-use name args)))
    (when failed (ert-fail (list "The tool failed" name text)))
    text))

(defun cool-ai-emacs-test-problem (beg end kind text)
  "Have Flymake find a problem of KIND with TEXT from BEG to END."
  (setq-local flymake-diagnostic-functions
              (list (lambda (report &rest _)
                      (funcall report
                               (list (flymake-make-diagnostic
                                      (current-buffer) beg end kind text))))))
  (flymake-mode 1)
  (flymake-start)
  (cool-ai-test-until (flymake-diagnostics)))

;;;; Where the user is

(ert-deftest cool-ai-emacs/where ()
  "The user is where they were last, but that is never in cool-ai."
  (cool-ai-test-session session nil
    (let* ((chat (current-buffer))
           (one (cool-ai-emacs-test-show "one" "1"))
           (two (progn (select-window (split-window))
                       (cool-ai-emacs-test-show "two" "2"))))
      (should (equal (cool-ai-emacs-where) (cons two (selected-window))))
      (other-window 1)
      (should (equal (cool-ai-emacs-where) (cons one (selected-window))))
      ;; From a session, a panel or a hidden buffer it is the other window.
      (switch-to-buffer chat)
      (should (equal (cool-ai-emacs-where) (cons two (get-buffer-window two))))
      (cool-ai-emacs-with-user
        (should (eq (current-buffer) two))
        (should (eq (selected-window) (get-buffer-window two))))
      (should (eq (current-buffer) chat))
      (switch-to-buffer (get-buffer-create " *hidden*"))
      (should (eq (car (cool-ai-emacs-where)) two))
      ;; There is only the session now.
      (switch-to-buffer chat)
      (delete-other-windows)
      (should (memq (car (cool-ai-emacs-where)) (list one two)))
      (should-not (cdr (cool-ai-emacs-where))))))

(ert-deftest cool-ai-emacs/context-buffer ()
  "The buffer goes along, with the lines around point."
  (cool-ai-test-with nil
    (cool-ai-test-file "project/a.el" ";; 1\n(defun foo ()\n  (bar))\n;; 4\n")
    (find-file "a.el")
    (search-forward "(ba")
    (let* ((cool-ai-context '(buffer region problems))
           (cool-ai-context-lines 1)
           (file buffer-file-name)
           (text (concat "Point: line 3 of 5, column 5, in foo\nAround point:\n"
                         " 2\t(defun foo ()\n>3\t  (bar))\n 4\t;; 4\n")))
      (should (equal (cool-ai-emacs-context)
                     `((buffer "a.el:3"
                               ,(concat "Buffer: a.el (emacs-lisp-mode) file "
                                        file "\n" text)))))
      (set-buffer-modified-p t)
      (narrow-to-region (point) (point-max))
      (let ((cool-ai-context-lines 0))
        (should (equal (nth 2 (car (cool-ai-emacs-context)))
                       (concat "Buffer: a.el (emacs-lisp-mode, unsaved changes,"
                               " narrowed) file " file "\n"
                               "Point: line 3 of 5, column 0\n"))))
      (should-not (cool-ai-emacs-context '(none))))))

(ert-deftest cool-ai-emacs/context-region ()
  "Selected text goes along in place of the lines around point."
  (cool-ai-test-with nil
    (let ((transient-mark-mode t) (cool-ai-context '(buffer region)))
      (cool-ai-emacs-test-show "text" "one\ntwo\nthree\nfour\n")
      (goto-char (point-min))
      (push-mark 6 t t)
      (goto-char 9)
      (pcase-let ((`((buffer ,_ ,around) (region ,label ,text))
                   (cool-ai-emacs-context)))
        (should-not (string-search "Around point" around))
        (should (equal label "3 characters selected"))
        (should (equal text "Selected text, lines 2 to 2 of text:\nwo\n\n")))
      (goto-char 15)
      (pcase-let ((`((region ,label ,_)) (cool-ai-emacs-context '(region))))
        (should (equal label "2 lines selected")))
      (let ((cool-ai-context-region-limit 4))
        (should (equal (nth 2 (car (cool-ai-emacs-context '(region))))
                       (concat "Selected text, lines 2 to 3 of text:\n"
                               "wo\n[… 5 characters left out …]\ne\n\n"))))
      (deactivate-mark)
      (should-not (cool-ai-emacs-context '(region))))))

(ert-deftest cool-ai-emacs/context-more ()
  "Problems go along, and what else is on the screen."
  (cool-ai-test-with nil
    (cool-ai-emacs-test-show "text" "one\ntwo\n")
    (should-not (cool-ai-emacs-context '(problems windows)))
    (cool-ai-emacs-test-problem 5 8 :warning "Not good")
    (let ((window (split-window)))
      (set-window-buffer window (get-buffer-create "other"))
      (should (equal (cool-ai-emacs-context '(problems windows))
                     '((problems "1 problem" "Problems in this buffer:
line 2: warning: Not good\n")
                       (windows "1 more on the screen" "Also on the screen:
other (fundamental-mode)\n")))))))

(ert-deftest cool-ai-emacs/private ()
  "Nothing of what is private goes along, whatever leads to it."
  (cool-ai-test-with nil
    (make-symbolic-link (cool-ai-test-file "project/my-secret.txt" "abc\n")
                        "plain.txt")
    (let ((transient-mark-mode t) (cool-ai-context '(buffer region)))
      (dolist (file (list (expand-file-name "my-secret.txt")
                          (expand-file-name "plain.txt")))
        (find-file file)
        (should (cool-ai-emacs-private-p (current-buffer)))
        (push-mark (point-min) t t)
        (goto-char 3)
        (let ((context (cool-ai-emacs-context)))
          (should (equal (mapcar #'car context) '(buffer)))
          (should-not (string-search "ab" (nth 2 (car context)))))
        (kill-buffer))
      (cool-ai-emacs-test-show "text" "abc")
      (should-not (cool-ai-emacs-private-p (current-buffer))))
    ;; Tools that show text say that it is.
    (cool-ai-emacs-test-show "password" "abc")
    (cl-flet ((private (name &rest args)
                (cool-ai-emacs--private-args-p name args)))
      (should (private "read_buffer"))
      (should (private "read_buffer" :buffer "password"))
      (should (private "messages" :buffer "password"))
      (should-not (private "messages"))
      (should-not (private "describe" :name "car"))
      (should-not (private "read_buffer" :buffer "*scratch*")))))

(ert-deftest cool-ai-emacs/prompt ()
  "Claude is told where it is, and about the setup if the user wants."
  (let ((setup (cool-ai-emacs-setup)))
    (should (string-search (format "- Emacs: %s, " emacs-version) setup))
    (should (string-search "- Display: text terminal" setup))
    (should (string-search "- Editing style: the usual keys of Emacs" setup))
    (let ((cool-ai-tell-setup t))
      (should (string-search "- Emacs: " (cool-ai-emacs-prompt))))
    (let ((cool-ai-tell-setup nil))
      (should (string-search "`eval`" (cool-ai-emacs-prompt)))
      (should-not (string-search "- Emacs: " (cool-ai-emacs-prompt))))))

;;;; Tools for information

(ert-deftest cool-ai-emacs/state ()
  "The state is where the user is, the windows, buffers and messages."
  (cool-ai-test-with nil
    (cool-ai-emacs-test-show "text" "one\nt|wo\n")
    (let ((inhibit-message t)) (message "Something was said"))
    (let ((text (cool-ai-emacs-test-tool "state")))
      (dolist (part '("Buffer: text (fundamental-mode)\nPoint: line 2 of 3"
                      ">2\ttwo\n"
                      "\nWindows:\n- text (the user is here), lines 1 to 3\n"
                      "\nBuffers, the last used first:\n- text (fund"
                      "\nLast messages:\n" "Something was said\n"))
        (should (string-search part text))))))

(ert-deftest cool-ai-emacs/read-buffer ()
  "The text of a buffer is read as it is in Emacs."
  (cool-ai-test-with nil
    (cool-ai-test-file "project/dir/a.txt" "one\ntwo\nthree\n")
    (find-file "dir/a.txt")
    (forward-line 1)
    (insert "new ")
    (narrow-to-region (point) (point-max))
    (let ((all (concat "a.txt (text-mode, unsaved changes, narrowed) file "
                       buffer-file-name "\n"
                       "Lines 1 to 4 of 4, point is in line 2:\n"
                       " 1\tone\n>2\tnew two\n 3\tthree\n")))
      (dolist (args `(nil (:buffer "a.txt") (:buffer "dir/a.txt")
                          (:buffer ,buffer-file-name) (:buffer "")
                          (:end 100)))
        (should (equal (apply #'cool-ai-emacs-test-tool "read_buffer" args)
                       all))))
    (should (string-suffix-p "Lines 2 to 2 of 4, point is in line 2:
>2\tnew two\n"
                             (cool-ai-emacs-test-tool "read_buffer"
                                                      :start 2 :end 2)))
    (should (buffer-narrowed-p))
    (should (equal (cool-ai-emacs-test-use "read_buffer" :buffer "nothing")
                   '("There is no buffer nothing" . t)))))

(ert-deftest cool-ai-emacs/setup ()
  "Each part of the setup can be had in full."
  (should (string-search "\n\nMore: section options"
                         (cool-ai-emacs-test-tool "setup")))
  (let ((cool-ai-zoom 3))
    (should (string-match-p "^cool-ai-zoom = 3$"
                            (cool-ai-emacs-test-tool "setup"
                                                     :section "options"))))
  (should (string-match-p "\\_<cool-ai-emacs\\_>"
                          (cool-ai-emacs-test-tool "setup"
                                                   :section "features")))
  (should (string-search (car load-path)
                         (cool-ai-emacs-test-tool "setup"
                                                  :section "load-path")))
  (should (string-match-p "^find-file-hook: ("
                          (cool-ai-emacs-test-tool "setup" :section "hooks")))
  (should (string-match-p "^cool-ai-accent: ("
                          (cool-ai-emacs-test-tool "setup" :section "faces"))))

(defcustom cool-ai-emacs-test-token "abcdef"
  "A variable that sounds like a secret."
  :type 'string :group 'cool-ai)

(ert-deftest cool-ai-emacs/describe ()
  "All that Emacs knows of a symbol can be had."
  (cool-ai-test-with nil
    (cl-flet ((has (name &rest parts)
                (let ((text (cool-ai-emacs-test-tool "describe" :name name)))
                  (dolist (part parts)
                    (unless (string-search part text)
                      (ert-fail (list "Not described" part text)))))))
      (has "find-file" "find-file is an interactive command"
           "Usage: (find-file filename &optional wildcards)" "C-x C-f"
           "Edit file FILENAME")
      (has "when" "when is a macro" "Usage: (when cond &rest body)")
      (has "car" "car is a function, built in" "Defined in the C code")
      (has "cool-ai-zoom" "cool-ai-zoom is a variable that is an option"
           "Value: 2\nOriginal value: 2\n" "cool-ai-thread.el")
      (has "cool-ai-accent" "cool-ai-accent is a face" "cool-ai-look.el")
      ;; The value is the one where the user is.
      (cool-ai-emacs-test-show "text" "")
      (setq-local fill-column 33)
      (has "fill-column" "Value in text: 33" "Default value: 70")
      (setq-local cool-ai-emacs-test-token "ghijkl")
      (let ((text (cool-ai-emacs-test-tool "describe" :name
                                           "cool-ai-emacs-test-token")))
        (should (string-search "sounds like a secret" text))
        (should-not (string-match-p "abcdef\\|ghijkl" text))))
    (should (cdr (cool-ai-emacs-test-use "describe" :name "no-such-thing-")))
    (should (cdr (cool-ai-emacs-test-use "describe")))))

(ert-deftest cool-ai-emacs/search ()
  "Symbols are found by their names, or by what is said about them."
  (cl-flet ((found (&rest args)
              (split-string (apply #'cool-ai-emacs-test-tool "search_symbols"
                                   args)
                            "\n")))
    (should (equal (found :pattern "\\`cool-ai-context-lines\\'")
                   '("cool-ai-context-lines (variable) How many lines before \
and after point go along with a message.")))
    (should (equal (found :pattern "\\`cool-ai-accent\\'" :kind "face")
                   (found :pattern "\\`cool-ai-accent\\'")))
    (should (length= (found :pattern "\\`cool-ai\\'" :kind "command") 1))
    (dolist (kind '("function" "command" "face"))
      (should (equal (found :pattern "\\`find-file-hook\\'" :kind kind)
                     '("Nothing matches \\`find-file-hook\\'"))))
    (should (equal (found :pattern "is the talk alone, 2 has a line"
                          :kind "option" :docs t)
                   '("cool-ai-zoom (variable) How much new sessions show.")))
    ;; A list that is too long says so.
    (let ((lines (found :pattern ".")))
      (should (length= lines 151))
      (should (string-match-p "\\`([0-9]+ more)\\'" (car (last lines)))))))

(ert-deftest cool-ai-emacs/keys ()
  "Keys and commands are looked up where the user is."
  (cool-ai-test-with nil
    (cool-ai-emacs-test-show "text" "")
    (use-local-map (define-keymap "C-c x" #'forward-char
                     "C-c y" (lambda () (interactive))))
    (cl-flet ((keys (&rest args)
                (apply #'cool-ai-emacs-test-tool "keys" args)))
      (should (equal (keys :key "C-x C-f")
                     "C-x C-f runs find-file in text (fundamental-mode)"))
      (should (equal (keys :key "C-c z") "C-c z runs nothing in text"))
      (let ((text (keys :key "C-c")))
        (should (string-prefix-p "C-c is a prefix in text:\n" text))
        (should (string-search "\nC-c x: forward-char\nC-c y: …" text)))
      (should (string-match-p "\\`forward-char is on .*C-c x"
                              (keys :command "forward-char")))
      (should (equal (keys :command "cool-ai-doctor")
                     "cool-ai-doctor is on no key in text"))
      (should (cdr (cool-ai-emacs-test-use "keys")))
      (should (cdr (cool-ai-emacs-test-use "keys" :command "no-such-c"))))))

(ert-deftest cool-ai-emacs/messages ()
  "The end of a log is what Claude gets."
  (cool-ai-test-with nil
    (let ((inhibit-message t))
      (message "First one")
      (message "Second one"))
    (should (equal (cool-ai-emacs-test-tool "messages" :lines 1)
                   "Second one\n"))
    (with-current-buffer (get-buffer-create "*log*") (insert "a\nb\nc\n"))
    (should (equal (cool-ai-emacs-test-tool "messages" :buffer "*log*" :lines 2)
                   "b\nc\n"))
    (with-current-buffer (get-buffer-create "*Warnings*") (insert "Careful\n"))
    (should (string-suffix-p "Second one\n\nWarnings:\nCareful\n"
                             (cool-ai-emacs-test-tool "messages")))))

(ert-deftest cool-ai-emacs/problems ()
  "Problems come from one buffer, or from all."
  (cool-ai-test-with nil
    (should (string-prefix-p "No problems"
                             (cool-ai-emacs-test-tool "problems")))
    (find-file (cool-ai-test-file "project/a.txt" "one\ntwo\n"))
    (cool-ai-emacs-test-problem 1 3 :error "Wrong")
    (let ((text (concat buffer-file-name ":\nline 1: error: Wrong\n")))
      (cool-ai-emacs-test-show "other" "")
      (should (equal (cool-ai-emacs-test-tool "problems") text))
      (should (equal (cool-ai-emacs-test-tool "problems" :buffer "a.txt")
                     text)))
    (should (string-prefix-p "No problems"
                             (cool-ai-emacs-test-tool "problems"
                                                      :buffer "other")))))

(cl-defmethod xref-backend-references
  ((_backend (eql 'cool-ai-emacs-test)) name)
  "Return two places where NAME is used."
  (list (xref-make (concat "use of " name)
                   (xref-make-file-location (expand-file-name "a.txt") 2 0))
        (xref-make (concat "more of " name)
                   (xref-make-buffer-location (get-buffer "other") 5))))

(ert-deftest cool-ai-emacs/definitions ()
  "Definitions and uses are found by the backend of the buffer."
  (cool-ai-test-with nil
    (require 'xref)
    (cool-ai-test-file "project/a.txt" "one\ntwo\n")
    (cool-ai-emacs-test-show "other" "one\ntwo\n")
    (add-hook 'xref-backend-functions (lambda () 'cool-ai-emacs-test) nil t)
    (let ((buffers (buffer-list)))
      (should (equal (cool-ai-emacs-test-tool "definitions" :name "x" :uses t)
                     (concat (expand-file-name "a.txt") ":2: use of x\n"
                             "(buffer other):2: more of x")))
      (emacs-lisp-mode)
      (should (string-match-p
               "cool-ai-emacs\\.el:[0-9]+: (defun cool-ai-emacs-where)\\'"
               (cool-ai-emacs-test-tool "definitions"
                                        :name "cool-ai-emacs-where")))
      (should (equal (cool-ai-emacs-test-tool "definitions" :name "no-such-f")
                     "Found no definition of no-such-f"))
      ;; What had to be opened for that is closed again.
      (should (equal (seq-difference (buffer-list) buffers) nil)))))

(ert-deftest cool-ai-emacs/look ()
  "Without a picture Claude gets the text of the windows."
  (cool-ai-test-with nil
    (cool-ai-emacs-test-show "text" "one\ntwo\n")
    (should (equal (cool-ai-emacs-test-tool "look") "text:\none\ntwo\n\n"))))

;;;; Running code

(ert-deftest cool-ai-emacs/eval ()
  "Code runs where the user is, and all that it says comes back."
  (cool-ai-test-with nil
    (cool-ai-emacs-test-show "text" "one |two")
    (pcase-dolist (`(,code ,value)
                   '(("(+ 1 2)" "3") ("1 2 \"three\"" "three")
                     ("" "nil") (";; Nothing" "nil") ("1 ;; One" "1")
                     ("'(a . \"b\")" "(a . \"b\")")
                     ("(list (buffer-name) (point))" "(\"text\" 5)")
                     ("(funcall (let ((x 1)) (lambda () x)))" "1")
                     ("(princ \"out\") (message \"Say %d\" 1) nil"
                      "nil\n\nPrinted:\nout\n\nMessages:\nSay 1\n")
                     ("(forward-char 2) (insert \"X\")" "nil")
                     ("(buffer-string)" "one twXo")))
      (should (equal (cool-ai-emacs-test-tool "eval" :code code) value)))
    (should (= (point) 8))
    ;; Somewhere else the user stays where they are.
    (with-current-buffer (get-buffer-create "other") (insert "old "))
    (should (equal (cool-ai-emacs-test-tool "eval" :buffer "other"
                                            :code "(insert \"new\")
(buffer-string)")
                   "old new"))
    (should (equal (buffer-name) "text"))
    (should (equal (buffer-string) "one twXo"))
    ;; Too much is cut.
    (let ((text (cool-ai-emacs-test-tool "eval" :code
                                         "(make-string 50000 ?a)")))
      (should (string-search "[… 30000 characters left out …]" text)))))

(ert-deftest cool-ai-emacs/eval-errors ()
  "Claude is told what went wrong, and where."
  (cool-ai-test-with nil
    (cl-flet ((wrong (code)
                (pcase-let ((`(,text . ,failed)
                             (cool-ai-emacs-test-use "eval" :code code)))
                  (should failed)
                  text)))
      (should (string-prefix-p
               "Error: Wrong type argument: listp, 1\nIn:\n  car(1)"
               (wrong "(car 1)")))
      (should (string-search "  cool-ai-emacs-test-show(1 2)\n"
                             (concat (wrong "(cool-ai-emacs-test-show 1 2)")
                                     "\n")))
      (should (equal (wrong "(foo (bar)")
                     "The code isn’t whole: a list or string is still open"))
      (should (string-prefix-p "Can’t read the code, line 2: "
                               (wrong "(foo)\n)")))
      (should (equal (wrong "(signal 'quit nil)")
                     "The user stopped it with C-g"))
      (should (string-match-p "\nMessages:\nBefore\n\\'"
                              (wrong "(message \"Before\") (error \"No\")"))))))

(ert-deftest cool-ai-emacs/permit ()
  "Each use of a tool has to be allowed, with what it is about."
  (cool-ai-test-with nil
    (cool-ai-emacs-test-show "my password" "abc")
    (let* ((asked nil) (answer nil) (given nil)
           (tools (cool-ai-emacs-tools
                   (lambda (kind name args id private done)
                     (push (list kind name args id (and private t)) asked)
                     (apply done answer)))))
      (cl-flet ((use (name &rest args)
                  (let ((tool (seq-find (lambda (tool)
                                          (equal (plist-get tool :name) name))
                                        tools)))
                    (setq given nil)
                    (funcall (plist-get tool :function) args
                             (lambda (&rest args) (setq given args)) "id")
                    (cons (plist-get tool :read-only) given))))
        (setq answer '(nil "Not now"))
        (should (equal (use "eval" :code "(+ 1 2)") '(nil "Not now" t)))
        (should (equal (use "messages" :lines 1) '(t "Not now" t)))
        (setq answer '(nil nil))
        (should (equal (use "read_buffer")
                       '(t "The user doesn’t allow this" t)))
        ;; The user can change what it gets.
        (setq answer '(t (:code "(+ 1 3)")))
        (should (equal (use "eval" :code "(+ 1 2)") '(nil "4" nil)))
        (should (equal (nreverse asked)
                       '((code "eval" (:code "(+ 1 2)") "id" nil)
                         (info "messages" (:lines 1) "id" nil)
                         (info "read_buffer" nil "id" t)
                         (code "eval" (:code "(+ 1 2)") "id" nil))))))))

;;;; Files that change

(ert-deftest cool-ai-emacs/sync ()
  "Buffers show what changed in their files, if they have nothing new."
  (cool-ai-test-with nil
    (let* ((a (cool-ai-test-file "project/a.txt" "one\ntwo\nthree\n"))
           (b (cool-ai-test-file "project/b.txt" "one\n"))
           (inhibit-message t)
           (buffers (mapcar #'find-file-noselect (list a b))))
      (with-current-buffer (nth 1 buffers) (insert "mine "))
      (should-not (cool-ai-emacs-unsaved a))
      (should (eq (cool-ai-emacs-unsaved b) (nth 1 buffers)))
      (dolist (name '("project/a.txt" "project/b.txt"))
        (cool-ai-test-file name "one\nnew\nlonger\n"))
      (mapc #'cool-ai-emacs-sync-file (list a b))
      (should (equal (mapcar (lambda (buffer)
                               (with-current-buffer buffer (buffer-string)))
                             buffers)
                     '("one\nnew\nlonger\n" "mine one\n")))
      ;; What changed lights up where it can be seen.
      (switch-to-buffer (car buffers))
      (cool-ai-emacs-sync-file a '((2 . 3)))
      (should (equal (mapcar (lambda (overlay)
                               (list (overlay-start overlay)
                                     (overlay-end overlay)))
                             (overlays-in (point-min) (point-max)))
                     '((5 16)))))))

(ert-deftest cool-ai-emacs/write-file ()
  "A file that is written keeps its encoding and its line ends."
  (cool-ai-test-with nil
    (cl-flet ((bytes (file) (with-temp-buffer
                              (set-buffer-multibyte nil)
                              (insert-file-contents-literally file)
                              (buffer-string))))
      (pcase-dolist (`(,before ,text ,after)
                     '((nil "é\n" "\303\251\n")
                       ("\303\251\n" "ü\n" "\303\274\n")
                       ("\351\r\nb\r\n" "é\nc\n" "\351\r\nc\r\n")
                       ("a\r\nb\r\n" "é\nc\n" "\303\251\r\nc\r\n")
                       ("\357\273\277\303\251\n" "ü\n"
                        "\357\273\277\303\274\n")))
        (let ((file (expand-file-name "a.txt")))
          (when before
            (let ((coding-system-for-write 'no-conversion))
              (write-region before nil file nil 'silent)))
          (cool-ai-emacs-write-file file text)
          (should (equal (bytes file) after))
          (delete-file file))))
    (let ((file (cool-ai-test-file "project/b.txt" "one\n")))
      ;; Times of files aren’t so exact that this could be left out.
      (set-file-times file (time-subtract nil 10))
      (find-file file)
      (cool-ai-emacs-write-file file "two\n")
      (should (equal (buffer-string) "two\n"))
      (should-not (buffer-modified-p)))))

(provide 'cool-ai-emacs-tests)
;;; cool-ai-emacs-tests.el ends here
