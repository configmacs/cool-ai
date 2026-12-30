;;; cool-ai-editing-tests.el --- Tests of what Claude does in other buffers  -*- lexical-binding: t; -*-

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

;; Changes in place, what is asked about the text in a buffer, the messages of
;; commits, and the suggestions of how to go on.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))
(require 'log-edit)
(require 'vc-git)

;;;; Helpers

(defun cool-ai-editing-test-buffer (name mode text)
  "Show a new buffer with TEXT, which has a | where point shall be.
It visits the file NAME of the project, which has the same text, and
is in MODE."
  (let ((file (cool-ai-test-file (concat "project/" name)
                                 (string-replace "|" "" text))))
    (switch-to-buffer (let ((inhibit-message t)) (find-file-noselect file)))
    (funcall mode)
    (setq-local transient-mark-mode t)
    (goto-char (1+ (or (string-search "|" text) 0)))
    (current-buffer)))

(defmacro cool-ai-editing-test-with (buffer answers &rest body)
  "Run BODY in a buffer, with ANSWERS as for ‘cool-ai-test-with’.
BUFFER has the arguments of ‘cool-ai-editing-test-buffer’."
  (declare (indent 2) (debug t))
  `(cool-ai-test-with ,answers
     (cool-ai-editing-test-buffer ,@buffer)
     (let ((cool-ai-edits nil) (cool-ai-edit-history nil))
       (unwind-protect (progn ,@body)
         (mapc #'cool-ai-edit--forget (copy-sequence cool-ai-edits))))))

(defun cool-ai-editing-test-select (text)
  "Select TEXT, with point at its end."
  (goto-char (point-min))
  (search-forward text)
  (push-mark (match-beginning 0) t t))

(defun cool-ai-editing-test-seen (&optional plain)
  "Return the lines of this buffer with what Claude would change in them.
Those that would go have a - in front, and those that would come a +.
The words that differ are in brackets, unless PLAIN is non-nil. The
line with the buttons comes as it is."
  (let* ((marks (cool-ai-edit-marks (car cool-ai-edits)))
         (whole (lambda (at face)
                  (seq-some (lambda (mark)
                              (and (<= (overlay-start mark) at)
                                   (< at (overlay-end mark))
                                   (eq (overlay-get mark 'face) face)))
                            marks)))
         (words (lambda (text face)
                  (let ((result "") (before nil))
                    (dotimes (at (length text))
                      (let ((in (funcall face at)))
                        (setq result (concat result
                                             (and in (not before) "[")
                                             (and before (not in) "]")
                                             (substring text at (1+ at)))
                              before in)))
                    (if before (concat result "]") result))))
         (parts nil))
    (save-excursion
      (goto-char (point-min))
      (while (progn
               (dolist (mark (reverse marks))
                 (when-let* ((text (overlay-get mark 'before-string))
                             ((= (overlay-start mark) (point))))
                   (dolist (line (split-string (string-remove-prefix "\n" text)
                                               "\n" t))
                     (push (if (get-text-property 0 'cool-ai-action line) line
                             (concat
                              (if (string-match-p "\\`●" line) "" "+")
                              (if plain (substring-no-properties line)
                                (funcall
                                 words line
                                 (lambda (at)
                                   (memq 'cool-ai-added-word
                                         (ensure-list
                                          (get-text-property
                                           at 'face line))))))))
                           parts))))
               (not (eobp)))
        (let ((beg (point)))
          (push (concat
                 (if (funcall whole beg 'cool-ai-removed) "-" " ")
                 (if plain (buffer-substring-no-properties beg (pos-eol))
                   (funcall words (buffer-substring-no-properties
                                   beg (pos-eol))
                            (lambda (at)
                              (funcall whole (+ beg at)
                                       'cool-ai-removed-word)))))
                parts)
          (forward-line))))
    (mapcar (lambda (line)
              (string-replace "\u00a0" " " (substring-no-properties line)))
            (nreverse parts))))

(defun cool-ai-editing-test-ready ()
  "Wait until Claude is done with the last change, and return its head."
  (cool-ai-test-until (let ((edit (car cool-ai-edits)))
                        (or (cool-ai-edit-new edit) (cool-ai-edit-error edit))))
  (car (cool-ai-editing-test-seen t)))

(defun cool-ai-editing-test-alive ()
  "Return the claudes that run."
  (seq-filter (lambda (process)
                (and (process-live-p process)
                     (string-match-p "\\`claude\\(<[0-9]+>\\)?\\'"
                                     (process-name process))))
              (process-list)))

;;;; What it is about

(ert-deftest cool-ai-editing/target ()
  "It is about what is selected, or what is around point."
  (cl-flet ((target (mode text &optional select)
              (cool-ai-test-with nil
                (with-temp-buffer
                  (insert (string-replace "|" "" text))
                  (funcall mode)
                  (setq-local transient-mark-mode t)
                  (goto-char (1+ (or (string-search "|" text) 0)))
                  (when select (cool-ai-editing-test-select select))
                  (pcase-let ((`(,beg ,end ,name) (cool-ai-act--target)))
                    (list (buffer-substring beg end) name))))))
    (let ((code "(a)\n\n(defun one ()\n  1)\n\n\n(defun two ()\n  (x |2))\n"))
      (should (equal (target #'emacs-lisp-mode code)
                     '("(defun two ()\n  (x 2))" "two")))
      (should (equal (target #'emacs-lisp-mode code "one ()\n  1)")
                     '("one ()\n  1)" "these 2 lines")))
      (should (equal (target #'emacs-lisp-mode code "one")
                     '("one" "the selected text"))))
    (should (equal (target #'emacs-lisp-mode "(a)\n|\n(b)\n") '("" "here")))
    (should (equal (target #'emacs-lisp-mode "(a)\n  | \n(b)\n") '("" "here")))
    (should (equal (target #'sh-mode "one\ntwo |2\nthree\n")
                   '("one\ntwo 2\nthree" "this line")))
    (should (equal (target #'text-mode "One.\n\nTwo\nand| three.\n\nFour.\n")
                   '("Two\nand three." "this paragraph")))))

(ert-deftest cool-ai-editing/prompt ()
  "Claude gets the text with what is around it, and what is wrong there."
  (cool-ai-editing-test-with
      ("a.txt" #'text-mode (mapconcat (lambda (number)
                                        (format "line %d\n" number))
                                      (number-sequence 1 30)))
      '(("" (fake-say "better")))
    (cool-ai-test-file "project/CLAUDE.md" "Write in small letters.\n")
    (make-directory (cool-ai-test-file "project/.git"))
    (let ((cool-ai-act-lines '(2 . 1)) (cool-ai-act-model "sonnet")
          (cool-ai-act-effort nil))
      (cl-letf (((symbol-function 'cool-ai-emacs-problems)
                 (lambda (&rest _) '((10 "error" "Too long" "test")
                                     (11 "error" "Too short" "test")))))
        (cool-ai-editing-test-select "line 10")
        (cool-ai-edit (region-beginning) (region-end) "Make it better"))
      (cool-ai-editing-test-ready)
      (let ((prompt (car (cool-ai-test-got 'user))))
        (should (string-match-p "\\`File: .*project/a\\.txt (text)\n" prompt))
        (should (string-search "<text>\nline 8\nline 9\n<change>line 10\
</change>\n\n</text>\n"
                               (string-replace "line 11\n" "" prompt)))
        (should (string-search "Too long" prompt))
        (should-not (string-search "Too short" prompt))
        (should (string-suffix-p "\nWhat to do: Make it better" prompt)))
      (should (equal (cool-ai-test-option "--model") "sonnet"))
      (should-not (cool-ai-test-option "--effort"))
      (should (equal (cool-ai-test-option "--tools") ""))
      (should (string-suffix-p
               "Notes of the project:\nWrite in small letters.\n"
               (cool-ai-test-option "--system-prompt"))))))

(ert-deftest cool-ai-editing/clean ()
  "The answer becomes what belongs in place of the old text."
  (pcase-dolist
      (`(,answer ,old ,new)
       '(("new" "old" "new")
         ("\n new \n\n" "old" "new")
         ;; The white space at the ends stays as it was.
         ("new" "  old\n" "  new\n")
         ("    new\n" "  old\n\n" "  new\n\n")
         ("a\n  b" "\told" "\ta\n  b")
         ("<change>new</change>" "old\n" "new\n")
         ("```elisp\n(new)\n```" "(old)" "(new)")
         ("```\na\n\nb\n```\n" "old\n" "a\n\nb\n")
         ;; A fence that was there stays.
         ("```\nnew\n```" "```\nold\n```" "```\nnew\n```")
         ("Look:\n```\nnew\n```" "old" "Look:\n```\nnew\n```")
         ("" "old\n" "") (" \n" "old" "")
         ;; Something new.
         ("\n\n  (new)\n\n" "" "  (new)")
         ("  (new)" "  " "  (new)")
         ("new" "\n" "new\n") ("  new\n" "\n\n" "  new\n") (" " "\n" "")))
    (should (equal (list answer (cool-ai-act--clean answer old))
                   (list answer new)))))

;;;; Changes in place

(ert-deftest cool-ai-editing/take ()
  "A change shows in place, and is real once the user takes it."
  (cool-ai-editing-test-with
      ("a.el" #'emacs-lisp-mode
       "(one)\n\n(defun two (a)\n  (+ a 1)\n  a)\n\n(th|ree)\n")
      '(("" (fake-say "(defun two (b)\n  (+ b 1)\n  ;; Really\n  b)")))
    (let ((before (buffer-string)) (mark (copy-marker (point))))
      (goto-char (point-min))
      (search-forward "+ a")
      (cool-ai-test-keys "M-x cool-ai-edit RET Call SPC it SPC b RET")
      (let* ((edit (car cool-ai-edits)) (overlay (cool-ai-edit-overlay edit)))
        (should (equal cool-ai-edit-history '("Call it b")))
        (should (equal (buffer-substring (overlay-start overlay)
                                         (overlay-end overlay))
                       "(defun two (a)\n  (+ a 1)\n  a)"))
        (should (eq (overlay-get overlay 'face) 'cool-ai-card))
        (should (string-prefix-p "● Claude writes… Call it b"
                                 (nth 2 (cool-ai-editing-test-seen))))
        (should-error (cool-ai-edit-take) :type 'user-error)
        (should-error (cool-ai-edit-more "x") :type 'user-error)
        (should-error (cool-ai-edit-compare) :type 'user-error)
        (cool-ai-editing-test-ready)
        (should-not (overlay-get overlay 'face))
        (should-not (cool-ai-edit-timer edit)))
      (should (equal (cool-ai-editing-test-seen)
                     '(" (one)" " "
                       "● Call it b  [y Take it] [n Leave it] [a Say more] \
[c Compare]"
                       "-(defun two (a)" "-  (+ a 1)" "-  a)"
                       "+(defun two (b)" "+  (+ b 1)" "+  ;; Really"
                       "+  b)" " " " (three)")))
      ;; Nothing is changed yet.
      (should (equal (buffer-string) before))
      (cool-ai-test-keys "y")
      (should (equal (buffer-string)
                     (string-replace "(a)\n  (+ a 1)\n  a)"
                                     "(b)\n  (+ b 1)\n  ;; Really\n  b)"
                                     before)))
      (should-not cool-ai-edits)
      (should-not (seq-filter (lambda (overlay)
                                (or (overlay-get overlay 'cool-ai-edit)
                                    (overlay-get overlay 'before-string)))
                              (overlays-in (point-min) (point-max))))
      (cool-ai-test-until (null (cool-ai-editing-test-alive)))
      ;; What is behind it is still the same place.
      (should (looking-at-p "(defun two"))
      (should (equal (buffer-substring (- mark 3) (+ mark 4)) "(three)"))
      ;; One step takes it back.
      (cool-ai-test-keys "C-/")
      (should (equal (buffer-string) before)))))

(ert-deftest cool-ai-editing/leave ()
  "What the user doesn’t want goes, and so does what they write over."
  (cool-ai-editing-test-with ("a.txt" #'text-mode "One.\n\nTw|o.\n")
      '(("" (fake-say "Three.")))
    (let ((before (buffer-string)))
      (cl-flet ((start () (goto-char 8)
                  (cool-ai-edit 7 11 "x")
                  (cool-ai-editing-test-ready)))
        (start)
        (cool-ai-test-keys "n")
        (should (equal (buffer-string) before))
        (should-not cool-ai-edits)
        (start)
        (cool-ai-test-keys "C-c C-k")
        (should-not cool-ai-edits)
        ;; Its button does the same.
        (start)
        (let ((head (overlay-get (car (last (cool-ai-edit-marks
                                             (car cool-ai-edits))))
                                 'before-string)))
          (goto-char (point-min))
          (funcall (get-text-property
                    (string-search "Leave" head) 'cool-ai-action head)))
        (should (= (point) 7))
        (should-not cool-ai-edits)
        ;; Typing in there does it too, and typing elsewhere doesn’t.
        (start)
        (goto-char (point-min))
        (cool-ai-test-keys "x")
        (should cool-ai-edits)
        (goto-char 10)
        (should (equal (cool-ai-test-saying (cool-ai-test-keys "x"))
                       "You changed the text, so Claude leaves it alone"))
        (should (equal (buffer-string) "xOne.\n\nTwxo.\n"))
        (should-not cool-ai-edits))
      (cool-ai-test-until (null (cool-ai-editing-test-alive))))))

(ert-deftest cool-ai-editing/more ()
  "The user can say what is still wrong."
  (cool-ai-editing-test-with ("a.txt" #'text-mode "One.\n\nTw|o.\n")
      '(("Not quite.*: longer\\'" (fake-say "Two and three."))
        ("Not quite.*: same\\'" (fake-say "Two."))
        ("Not quite.*: break\\'" (kill-emacs 3))
        ("What to do: again\\'" (fake-say "2."))
        ("" (fake-say "CANNOT: It is\ngood already")))
    (cool-ai-test-keys "M-x cool-ai-edit RET x RET")
    (should (equal (cool-ai-editing-test-ready)
                   " One."))
    (should (equal (seq-drop (cool-ai-editing-test-seen) 2)
                   '("● It is" "+good already  [a Say more] [n Leave it]"
                     " Two.")))
    (should-error (cool-ai-edit-take) :type 'user-error)
    (cool-ai-test-keys "a longer RET")
    (cool-ai-editing-test-ready)
    (should (equal (seq-drop (cool-ai-editing-test-seen) 2)
                   '("● longer  [y Take it] [n Leave it] [a Say more] \
[c Compare]"
                     "-Two." "+Two and three.")))
    (cool-ai-test-keys "a same RET")
    (cool-ai-editing-test-ready)
    (should (equal (seq-drop (cool-ai-editing-test-seen) 2)
                   '("● Claude wouldn’t change anything  [a Say more] [n Fine]"
                     " Two.")))
    ;; One that is gone starts again, and has to be told all of it.
    (cool-ai-test-keys "a break RET")
    (cool-ai-editing-test-ready)
    (should (cool-ai-edit-error (car cool-ai-edits)))
    (cool-ai-test-keys "a again RET")
    (cool-ai-editing-test-ready)
    (cool-ai-test-keys "C-c C-c")
    (should (equal (buffer-string) "One.\n\n2.\n"))
    (should (length= (cool-ai-test-starts) 2))
    (should (string-search "<change>Two.</change>"
                           (car (last (cool-ai-test-got 'user)))))))

(ert-deftest cool-ai-editing/show ()
  "What would change shows line by line, also at the end of the buffer."
  (pcase-dolist
      (`(,text ,old ,new . ,seen)
       '(;; A word in a line, with the rest of the line around it.
         ("a\nx = foo(a)\nb\n" "foo(a)" "foo(a, b)"
          " a" "-x = foo(a)" "+x = foo(a[, b])" " b")
         ("let one = 1;\n" "one" "two" "-let [one] = 1;" "+let [two] = 1;")
         ;; Lines that only come or only go.
         ("a\nb\n" "a\n" "a\nnew\n" " a" "+new" " b")
         ("a\nb\n" "a\n" "new\na\n" "+new" " a" " b")
         ("a\nb\nc\n" "b\n" "" " a" "-b" " c")
         ("a\n\nc\n" "" "b" " a" "-" "+b" " c")
         ;; Without a newline at the end.
         ("a\nb" "b" "c" " a" "-b" "+c")
         ("a\nb" "b" "b\nc" " a" " b" "+c")
         ("a\nb" "a\nb" "x\nb" "-a" "+x" " b")
         ;; Two places, and tabs.
         ("a\nb\nc\n\td\n" "a\nb\nc\n\td" "x\nb\nc\n\ty"
          "-a" "+x" " b" " c" "-\t[d]" "+    [y]")))
    (with-temp-buffer
      (setq tab-width 4)
      (insert text)
      (goto-char (point-min))
      (let ((cool-ai-edits nil)
            (beg (if (equal old "") 3
                   (search-forward old)
                   (match-beginning 0))))
        (cool-ai-edit-show beg (+ beg (length old)) new "Why")
        (should (equal (cons text (remove "● Why  [y Take it] [n Leave it] \
[a Say more] [c Compare]"
                                          (remove "● Why  [y Take it] \
[n Leave it] [a Say more]"
                                                  (cool-ai-editing-test-seen))))
                       (cons text seen)))
        ;; It says what then really comes.
        (let ((now (cl-loop for line in seen
                            unless (string-prefix-p "-" line)
                            collect (string-replace
                                     "    " "\t"
                                     (replace-regexp-in-string
                                      "[][]" "" (substring line 1))))))
          (cool-ai-edit-take)
          (should (equal (split-string (string-remove-suffix
                                        "\n" (buffer-string))
                                       "\n")
                         now)))
        (should-not cool-ai-edits)))))

(ert-deftest cool-ai-editing/replace ()
  "Only what differs is touched, so that all else stays where it is."
  (with-temp-buffer
    (insert "head\none two three\nfour five six\ntail\n")
    (let ((two (copy-marker 10)) (six (copy-marker 33)))
      (should (equal (buffer-substring two (+ two 3)) "two"))
      (should (equal (buffer-substring (- six 3) six) "six"))
      (cool-ai-edit-replace 6 33 "one two 3\nfour FIVE six")
      (should (equal (buffer-string) "head\none two 3\nfour FIVE six\ntail\n"))
      (should (equal (buffer-substring two (+ two 3)) "two"))
      (should (equal (buffer-substring (- six 3) six) "six")))))

(ert-deftest cool-ai-editing/places ()
  "Several changes can wait, each for its own place."
  (cool-ai-editing-test-with ("a.txt" #'text-mode "One.\n\nTwo.\n\nThree.\n")
      '(("" (fake-say "New.")))
    (should-error (cool-ai-edit-at-point) :type 'user-error)
    (should-not (cool-ai-edit-at-point t))
    (cool-ai-edit 1 5 "one")
    (cool-ai-editing-test-ready)
    ;; The only one is meant wherever point is.
    (goto-char (point-max))
    (should (equal (cool-ai-edit-what (cool-ai-edit-at-point)) "one"))
    (cool-ai-edit 13 19 "three")
    (cool-ai-editing-test-ready)
    (should (equal (cool-ai-edit-what (cool-ai-edit-at-point)) "three"))
    (goto-char 3)
    (should (equal (cool-ai-edit-what (cool-ai-edit-at-point)) "one"))
    (goto-char 8)
    (should-error (cool-ai-edit-at-point) :type 'user-error)
    ;; None goes over another one.
    (dolist (place '((1 . 5) (3 . 8) (4 . 14)))
      (should (equal (cadr (should-error (cool-ai-edit (car place) (cdr place)
                                                       "x")
                                         :type 'user-error))
                     "Claude already changes this")))
    (goto-char 3)
    (cool-ai-test-keys "y")
    (goto-char 15)
    (cool-ai-test-keys "y")
    (should (equal (buffer-string) "New.\n\nTwo.\n\nNew.\n"))))

(ert-deftest cool-ai-editing/ends ()
  "No claude goes on for a buffer that is gone, or after an error."
  (cool-ai-editing-test-with ("a.txt" #'text-mode "One.\n\nTw|o.\n")
      '(("slow" (fake-hang)) ("" (fake-say "New.")))
    ;; Another mode leaves it alone.
    (cool-ai-edit 7 11 "slow")
    (should (length= (cool-ai-editing-test-alive) 1))
    (fundamental-mode)
    (should cool-ai-edits)
    (let ((timer (cool-ai-edit-timer (car cool-ai-edits))))
      (should (memq timer timer-list))
      (kill-buffer)
      (should-not cool-ai-edits)
      (should-not (memq timer timer-list)))
    (cool-ai-test-until (null (cool-ai-editing-test-alive)))
    ;; Without the program the text isn’t taken for good.
    (cool-ai-editing-test-buffer "b.txt" #'text-mode "One.\n")
    (let ((cool-ai-program "/nowhere/claude"))
      (should (string-search "/nowhere/claude"
                             (cadr (should-error (cool-ai-edit 1 5 "x")
                                                 :type 'user-error)))))
    (should-not cool-ai-edits)
    (should-not (overlays-in (point-min) (point-max)))
    (cool-ai-edit 1 5 "x")
    (cool-ai-editing-test-ready)))

(ert-deftest cool-ai-editing/not-allowed ()
  "What may not be changed, or is private, is left alone."
  (cool-ai-editing-test-with ("a.txt" #'text-mode "One.\n") nil
    (setq buffer-read-only t)
    (should-error (cool-ai-edit 1 5 "x") :type 'buffer-read-only)
    (setq buffer-read-only nil)
    (should-error (cool-ai-edit 1 5 "  ") :type 'user-error)
    (let ((cool-ai-emacs-private "a\\.txt"))
      (should (string-prefix-p "This is private"
                               (cadr (should-error (cool-ai-edit 1 5 "x")
                                                   :type 'user-error)))))
    (should-not cool-ai-edits)
    (should-not (cool-ai-test-starts))))

(ert-deftest cool-ai-editing/compare ()
  "The change can be compared with the text as it is."
  (cool-ai-editing-test-with ("a.el" #'emacs-lisp-mode "(one)\n(two)\n") nil
    (cool-ai-edit-show 1 6 "(1)" "x")
    (let ((compared nil))
      (cl-letf (((symbol-function 'ediff-buffers)
                 (lambda (&rest buffers)
                   (setq compared
                         (mapcar (lambda (buffer)
                                   (with-current-buffer buffer
                                     (list (buffer-string) major-mode)))
                                 buffers)))))
        (cool-ai-test-keys "c"))
      (should (equal compared '(("(one)" emacs-lisp-mode)
                                ("(1)" emacs-lisp-mode)))))))

(ert-deftest cool-ai-editing/document ()
  "Documentation is a change in place with a name of its own."
  (cool-ai-editing-test-with ("a.el" #'emacs-lisp-mode "\n(defun a ()|\n  1)\n")
      '(("" (fake-say "(defun a ()\n  \"One.\"\n  1)")))
    (cool-ai-document)
    (cool-ai-editing-test-ready)
    (should (equal (cool-ai-editing-test-seen)
                   '(" " "● documentation  [y Take it] [n Leave it] \
[a Say more] [c Compare]"
                     " (defun a ()" "+  \"One.\"" "   1)")))
    (cool-ai-edit-take)
    (goto-char (point-min))
    (should-error (cool-ai-document) :type 'user-error)))

;;;; In a session

(ert-deftest cool-ai-editing/asks ()
  "What is asked in a session says what it is about."
  (cool-ai-editing-test-with
      ("a.el" #'emacs-lisp-mode "(defun one ()\n  |1)\n\n(two)\n") nil
    (let ((asked nil))
      (cl-letf (((symbol-function 'cool-ai-ask) (lambda (text)
                                                  (setq asked text))))
        (cl-flet ((says (command text)
                    (funcall command)
                    (ert-info ((format "%s: %s" command asked))
                      (should (string-search text asked)))))
          (says #'cool-ai-explain "Explain `one`:")
          (says #'cool-ai-test "Write tests for `one`,")
          (says #'cool-ai-fix "Something is wrong with `one`.")
          (says #'cool-ai-review "in this project that aren’t committed")
          (cool-ai-editing-test-select "(two)")
          (says #'cool-ai-explain "Explain the selected code:")
          (says #'cool-ai-review "Review the selected code.")
          (deactivate-mark)
          (cl-letf (((symbol-function 'cool-ai-emacs-problems)
                     (lambda (&rest _) '((2 "error" "Not one" "test")))))
            (says #'cool-ai-fix "Not one"))
          (text-mode)
          (says #'cool-ai-explain "I’m looking at in the buffer a.el.")
          ;; What a command wrote, from a whole line on.
          (erase-buffer)
          (insert (make-string 7000 ?x) "\nmake: *** Error 2\n\n")
          (compilation-mode)
          (says #'cool-ai-fix "output in a.el:\n\n```\nmake: *** Error 2\n```")
          (backtrace-mode)
          (says #'cool-ai-fix "Find out why this error happened"))))))

(ert-deftest cool-ai-editing/choose ()
  "What can be done is what fits the place."
  (cool-ai-editing-test-with ("a.el" #'emacs-lisp-mode "(defun o|ne ()\n  1)\n")
      nil
    (cl-flet ((choices () (mapcar #'cadr (cool-ai-act-choices))))
      (should (equal (choices)
                     '( cool-ai-ask cool-ai-edit cool-ai-explain cool-ai-fix
                        cool-ai-document cool-ai-test cool-ai-review
                        cool-ai-commit cool-ai)))
      (should (seq-every-p #'commandp (choices)))
      (setq buffer-read-only t)
      (should-not (memq 'cool-ai-edit (choices)))
      (setq buffer-read-only nil)
      (let ((asked nil))
        (cl-letf (((symbol-function 'cool-ai-pick)
                   (lambda (prompt choices)
                     (setq asked prompt)
                     (cadr (nth 2 choices))))
                  ((symbol-function 'cool-ai-explain)
                   (lambda () (interactive) (push 'explained asked))))
          (cool-ai-do)
          (should (equal asked
                         '(explained . "What shall Claude do with one?"))))
        ;; Whoever chooses nothing gets nothing.
        (cl-letf (((symbol-function 'cool-ai-pick) #'ignore))
          (cool-ai-do))))))

;;;; Commits

(defun cool-ai-editing-test-git (&rest arguments)
  "Run git with ARGUMENTS in the project, and return what it says."
  (let ((default-directory (cool-ai-test-file "project/")))
    (with-temp-buffer
      (unless (eql 0 (apply #'call-process "git" nil t nil arguments))
        (ert-fail (list "git failed" arguments (buffer-string))))
      (string-trim-right (buffer-string)))))

(defmacro cool-ai-editing-test-repository (answers &rest body)
  "Run BODY in a repository with one commit, with ANSWERS of Claude.
The files a.txt and b.txt of it have changed since then."
  (declare (indent 1) (debug t))
  `(cool-ai-test-with ,answers
     (skip-unless (executable-find "git"))
     (with-environment-variables (("GIT_CONFIG_NOSYSTEM" "1"))
       (let ((git #'cool-ai-editing-test-git))
         (funcall git "init" "-q")
         (funcall git "config" "user.name" "Nobody")
         (funcall git "config" "user.email" "nobody@example.invalid")
         (cool-ai-test-file "project/a.txt" "one\n")
         (cool-ai-test-file "project/b.txt" "one\n")
         (funcall git "add" ".")
         (funcall git "commit" "-q" "-m" "Begin")
         (cool-ai-test-file "project/a.txt" "two\n")
         (cool-ai-test-file "project/b.txt" "three\n")
         ,@body))))

(ert-deftest cool-ai-editing/commit ()
  "What is staged is committed with the message that the user agreed to."
  (cool-ai-editing-test-repository
      '(("" (fake-say "Count on\n\nAs one does.\n")))
    ;; Whatever people let show their changes.
    (funcall git "config" "diff.external" "false")
    (funcall git "config" "color.ui" "always")
    (funcall git "add" "a.txt")
    (cool-ai-commit)
    (cool-ai-test-until (get-buffer "*cool-ai commit*"))
    (let ((prompt (car (cool-ai-test-got 'user))))
      (should (string-search "The commits before:\nBegin\n" prompt))
      (should (string-search "-one\n+two\n" prompt))
      (should-not (string-search "b.txt" prompt)))
    (with-current-buffer "*cool-ai commit*"
      (should (string-search "Commit what is staged"
                             (string-join header-line-format)))
      (should (equal (string-trim (buffer-string)) "Count on\n\nAs one does."))
      (goto-char (point-max))
      (insert "\n\nMine.")
      (cool-ai-test-keys "C-c C-c"))
    (cool-ai-test-until (null (get-process "cool-ai-git")))
    (should (equal (funcall git "log" "-1" "--format=%s") "Count on"))
    (should (equal (funcall git "log" "-1" "--format=%b")
                   "As one does.\n\nMine."))
    (should (equal (funcall git "log" "-1" "--name-only" "--format=") "a.txt"))
    ;; Without anything staged it is all of it.
    (cool-ai-commit)
    (cool-ai-test-until (get-buffer "*cool-ai commit*"))
    (should (string-search "-one\n+three\n" (cadr (cool-ai-test-got 'user))))
    (with-current-buffer "*cool-ai commit*"
      (should (string-search "Commit all changes"
                             (string-join header-line-format)))
      (cool-ai-test-keys "C-c C-c"))
    (cool-ai-test-until (null (get-process "cool-ai-git")))
    (should (equal (funcall git "log" "-1" "--name-only" "--format=") "b.txt"))
    (setq default-directory (cool-ai-test-file "project/"))
    (should (equal (cadr (should-error (cool-ai-commit) :type 'user-error))
                   "Nothing has changed that Git knows of"))
    (setq default-directory (cool-ai-test-file "home/"))
    (should (equal (cadr (should-error (cool-ai-commit) :type 'user-error))
                   "This is no Git repository"))))

(ert-deftest cool-ai-editing/commit-refused ()
  "The message isn’t lost if Git doesn’t want it."
  (cool-ai-editing-test-repository '(("" (fake-say "Count on")))
    (let ((hook (cool-ai-test-file "project/.git/hooks/pre-commit"
                                   "#!/bin/sh\necho 100% no; exit 1\n")))
      (set-file-modes hook #o755)
      (cool-ai-commit)
      (cool-ai-test-until (get-buffer "*cool-ai commit*"))
      (with-current-buffer "*cool-ai commit*"
        (erase-buffer)
        (should-error (cool-ai-text-done) :type 'user-error)
        (insert "Mine")
        (cool-ai-test-keys "C-c C-c"))
      (cool-ai-test-until
       (when-let* ((buffer (get-buffer "*cool-ai commit*")))
         (string-search "Git refused: 100%% no"
                        (string-join (buffer-local-value 'header-line-format
                                                         buffer)))))
      (with-current-buffer "*cool-ai commit*"
        (should (equal (string-trim (buffer-string)) "Mine"))
        (delete-file hook)
        (cool-ai-test-keys "C-c C-c"))
      (cool-ai-test-until (null (get-process "cool-ai-git")))
      (should (equal (funcall git "log" "-1" "--format=%s") "Mine")))))

(ert-deftest cool-ai-editing/commit-buffer ()
  "In a buffer for a message it goes there."
  (cool-ai-editing-test-repository '(("" (fake-say "Count on")))
    (cool-ai-editing-test-buffer ".git/COMMIT_EDITMSG" #'text-mode
                                 "|\n# Please enter the message\n")
    (cool-ai-commit)
    (cool-ai-test-until (string-prefix-p "Count on\n\n# Please"
                                         (buffer-string)))
    (should-not (get-buffer "*cool-ai commit*"))
    ;; There it is about the files that are to be committed.
    (switch-to-buffer "*log*")
    (setq default-directory (cool-ai-test-file "project/"))
    (log-edit #'ignore t (list (cons 'log-edit-listfun
                                     (lambda () (list "b.txt")))))
    (goto-char (point-max))
    (let ((asked (length (cool-ai-test-got 'user))))
      (cool-ai-commit)
      (cool-ai-test-until (string-search "Count on" (buffer-string)))
      (let ((prompt (nth asked (cool-ai-test-got 'user))))
        (should (string-search "+three" prompt))
        (should-not (string-search "a.txt" prompt))))))

(ert-deftest cool-ai-editing/commit-first ()
  "The first commit of all can have a message of Claude too."
  (cool-ai-test-with '(("" (fake-say "Begin")))
    (skip-unless (executable-find "git"))
    (cool-ai-editing-test-git "init" "-q")
    (cool-ai-test-file "project/a.txt" "one\n")
    (cool-ai-editing-test-git "add" "a.txt")
    (cool-ai-commit)
    (cool-ai-test-until (get-buffer "*cool-ai commit*"))
    (should (string-search "+one" (car (cool-ai-test-got 'user))))
    (with-current-buffer "*cool-ai commit*" (cool-ai-text-cancel))
    ;; The same from a buffer of Emacs for it.
    (switch-to-buffer "*log*")
    (setq default-directory (cool-ai-test-file "project/"))
    (log-edit #'ignore t (list (cons 'log-edit-listfun
                                     (lambda () (list "a.txt")))))
    (goto-char (point-max))
    (cool-ai-commit)
    (cool-ai-test-until (string-search "Begin" (buffer-string)))
    (should (string-search "+one" (cadr (cool-ai-test-got 'user))))))

;;;; Writing along

(defun cool-ai-editing-test-ghost ()
  "Return what Claude suggests at point, as it shows, or nil."
  (when-let* ((overlay cool-ai-cocreate--ghost))
    (should (= (overlay-start overlay) (point)))
    (substring-no-properties (overlay-get overlay 'after-string))))

(defmacro cool-ai-editing-test-along (buffer answers &rest body)
  "Run BODY where Claude writes along, with ANSWERS.
BUFFER is as for ‘cool-ai-editing-test-with’."
  (declare (indent 2) (debug t))
  `(cool-ai-editing-test-with ,buffer ,answers
     (let ((cool-ai-cocreate--links nil) (cool-ai-cocreate--rest-timer nil)
           (cool-ai-cocreate--failed nil) (cool-ai-cocreate--timer nil))
       (unwind-protect (progn ,@body)
         (cool-ai-cocreate--rest t)
         (when cool-ai-cocreate--timer
           (cancel-timer cool-ai-cocreate--timer))))))

(defun cool-ai-editing-test-pause ()
  "Do what happens when the user pauses, and wait for what comes of it."
  (should cool-ai-cocreate--timer)
  (cancel-timer cool-ai-cocreate--timer)
  (cool-ai-cocreate--now (current-buffer))
  (cool-ai-editing-test-settle))

(defun cool-ai-editing-test-settle ()
  "Wait until the claudes that write along have nothing to do."
  (cool-ai-test-until
   (seq-every-p (lambda (entry) (and (eq (nth 2 entry) 'ready)
                                     (null (nth 3 entry))))
                cool-ai-cocreate--links)))

(ert-deftest cool-ai-editing/suggestion ()
  "The suggestion is what is still missing at point."
  (pcase-dolist
      (`(,text ,answer ,suggestion)
       '(("x = |" "1" "1") ("x = |" "1\n" "1") ("x = |" "" nil)
         ("x = |" "<|none|>" nil) ("x = |" "<|none|>\n" nil)
         ;; As long as it comes, that may be there in part only.
         ("x = |" "<|" nil) ("x = |" "<|no" nil) ("x = |" "<|none|" nil)
         ("x = |" "f <| a" "f <| a") ("x = |" "<|cursor|>1" "1")
         ("x = |" "1<|cursor|>" nil)
         ("x = |" "```python\n1\n```" "1") ("x = |" "```\n1" "1")
         ;; What is there already shouldn’t come again.
         ("x = |" "x = 1" "1") ("  x = |" "x = 1" "1")
         ("  x = |" "  x = 1" "1") ("  |" "  x" "x") ("  |" "x" "x")
         ("f(|)" "a, b)" "a, b") ("f(|);" "a, b);" "a, b")
         ("f(|, c)" "a, b, c)" "a, b") ("x = |;" "g();" "g()")
         ("say \"|\"" "one\"" "one")
         ;; But this is its own.
         ("f(|)" "g(a)" "g(a)") ("(f |)" "(g a)" "(g a)")
         ("f(|)" "g(a))" "g(a)") ("say |\"" "\"one\"" "\"one\"")
         ;; Nor the lines that follow.
         ("a\n|\nend\n" "b\nc\nend\nd" "b\nc")
         ("a\n|\n\n  end\n" "b\n  end" "b")
         ("|" "1\n2\n3\n4\n5" "1\n2\n3\n4")))
    (with-temp-buffer
      (insert text)
      (goto-char (1+ (string-search "|" text)))
      (delete-char 1)
      (let ((cool-ai-cocreate-max-lines 4))
        (should (equal (list text answer (cool-ai-cocreate--clean answer))
                       (list text answer suggestion)))))))

(ert-deftest cool-ai-editing/cocreate ()
  "Claude suggests how to go on, and keys take that or a part of it."
  (cool-ai-editing-test-along
      ("a.el" #'emacs-lisp-mode "(defun one (a)\n  |)\n")
      '(("" (fake-say "(let ((b 2))\n    (+ a b))")))
    (let ((before (buffer-string)))
      (should (string-search "Claude thinks…"
                             (cool-ai-test-saying (cool-ai-cocreate))))
      (should (equal (cool-ai-cocreate--lighter) " Co…"))
      (should (equal (cool-ai-test-saying (cool-ai-editing-test-settle))
                     "TAB takes it, M-f takes a word, C-g sends it away"))
      (should (equal (cool-ai-cocreate--lighter) " Co"))
      (should (equal (cool-ai-editing-test-ghost)
                     "(let ((b 2))\n    (+ a b))"))
      (should (equal (buffer-string) before))
      (cool-ai-test-keys "M-f")
      (should (equal (cool-ai-editing-test-ghost) "let ((b 2))\n    (+ a b))"))
      (cool-ai-test-keys "C-<right> C-<right>")
      (should (equal (cool-ai-editing-test-ghost) "b 2))\n    (+ a b))"))
      (cool-ai-test-keys "C-e")
      (should (equal (cool-ai-editing-test-ghost) "\n    (+ a b))"))
      ;; Typing what it says goes along with it.
      (cool-ai-test-keys "C-q C-j SPC")
      (should (equal (cool-ai-editing-test-ghost) "   (+ a b))"))
      (cool-ai-test-keys "TAB")
      (should-not (cool-ai-editing-test-ghost))
      (should (equal (buffer-string)
                     "(defun one (a)\n  (let ((b 2))\n    (+ a b)))\n"))
      ;; Then the keys mean what they always do, and nothing is left of it.
      (should-not (eq (key-binding (kbd "TAB")) 'cool-ai-cocreate-take))
      (cool-ai-test-keys "C-f")
      (should-not (memq #'cool-ai-cocreate--after-command post-command-hook))
      (should-error (cool-ai-cocreate-take) :type 'user-error)
      (cool-ai-test-keys "C-/ C-/ C-/ C-/ C-/ C-/ C-/")
      (should (equal (buffer-string) before)))
    (let ((prompt (car (cool-ai-test-got 'user))))
      (should (string-prefix-p "File: a.el (emacs-lisp)\n" prompt))
      (should (string-suffix-p
               "<text>\n(defun one (a)\n  <|cursor|>)\n\n</text>"
               prompt)))
    (let ((start (car (cool-ai-test-starts))))
      (should (equal (cool-ai-test-option "--model" start) "haiku"))
      (should (equal (cool-ai-test-option "--tools" start) ""))
      (should (member "--no-session-persistence" start)))
    ;; Each time it forgets what was before.
    (should (equal (cdr (cool-ai-test-got 'user)) '("/clear")))))

(ert-deftest cool-ai-editing/cocreate-other ()
  "There may be something else, and the ones before come back."
  (cool-ai-editing-test-along ("a.txt" #'text-mode "Good |\n")
      '(("<not-these>\nday\n---\nmorning" (fake-say "morning"))
        ("<not-these>\nmorning" (fake-say "day"))
        ("" (fake-say "morning")))
    (cool-ai-cocreate)
    (cool-ai-editing-test-settle)
    (should-error (cool-ai-test-keys "M-p") :type 'user-error)
    (cool-ai-test-keys "M-n")
    (cool-ai-editing-test-settle)
    (should (equal (cool-ai-editing-test-ghost) "day"))
    (cool-ai-test-keys "M-p")
    (should (equal (cool-ai-editing-test-ghost) "morning"))
    (cool-ai-test-keys "M-p")
    (should (equal (cool-ai-editing-test-ghost) "day"))
    ;; Claude has no more of them.
    (should (string-search "Claude has no other idea"
                           (cool-ai-test-saying
                             (cool-ai-test-keys "M-n")
                             (cool-ai-editing-test-settle))))
    (should (equal (cool-ai-editing-test-ghost) "day"))
    (cool-ai-test-keys "C-g")
    (should-not cool-ai-cocreate--ghost)
    (should (equal (buffer-string) "Good \n"))))

(ert-deftest cool-ai-editing/cocreate-along ()
  "With the mode suggestions come at each pause, and go when they don’t fit."
  (cool-ai-editing-test-along ("a.txt" #'text-mode "One\n\nLast\n")
      '(("One day<|cursor|>" (fake-say ", it rained."))
        ("One d<|cursor|>" (fake-hang))
        ("" (fake-say "<|none|>")))
    (cool-ai-cocreate-mode 1)
    (goto-char (pos-eol))
    (cool-ai-test-keys "SPC d")
    (cancel-timer cool-ai-cocreate--timer)
    (cool-ai-cocreate--now (current-buffer))
    (should cool-ai-cocreate--waiting)
    (cool-ai-test-until (length= (cool-ai-test-got 'user) 1))
    ;; The user goes on before that comes, so it is asked anew.
    (cool-ai-test-keys "a y")
    (cool-ai-editing-test-pause)
    (should (equal (cool-ai-editing-test-ghost) ", it rained."))
    (should-not cool-ai-cocreate--waiting)
    (should (equal (length (cool-ai-test-got "interrupt")) 1))
    (should (length= (cool-ai-test-starts) 1))
    ;; Something else is typed, or point goes away.
    (cool-ai-test-keys ",")
    (should (equal (cool-ai-editing-test-ghost) " it rained."))
    (cool-ai-test-keys "x")
    (should-not cool-ai-cocreate--ghost)
    (cool-ai-test-keys "DEL")
    (cool-ai-cocreate--show " it")
    (setq cool-ai-cocreate--choices '(" it"))
    (cool-ai-test-keys "C-b")
    (should-not cool-ai-cocreate--ghost)
    ;; Nothing by itself in the middle of a line, or where nothing is typed.
    (setq cool-ai-cocreate--timer nil)
    (cool-ai-test-keys "C-b")
    (should-not cool-ai-cocreate--timer)
    (should-not (cool-ai-cocreate--fits-p))
    (cool-ai-cocreate-mode -1)
    (should-not (memq #'cool-ai-cocreate--after-command post-command-hook))
    (should-not (memq #'cool-ai-cocreate--after-change
                      after-change-functions))))

(ert-deftest cool-ai-editing/cocreate-silent ()
  "By itself it says nothing when nothing fits, only when it is asked to."
  (cool-ai-editing-test-along ("a.txt" #'text-mode "One|\n")
      '(("" (fake-say "<|none|>")))
    (cool-ai-cocreate-mode 1)
    (cool-ai-test-keys "x")
    (should (equal (cool-ai-test-saying (cool-ai-editing-test-pause)) ""))
    (should-not cool-ai-cocreate--ghost)
    (should (string-search "Claude suggests nothing here"
                           (cool-ai-test-saying
                             (cool-ai-cocreate)
                             (cool-ai-editing-test-settle))))))

(ert-deftest cool-ai-editing/cocreate-fails ()
  "The user is told once if it can’t work, and it isn’t tried all the time."
  (cool-ai-editing-test-along ("a.txt" #'text-mode "One|\n")
      '(("<text>\nOne<" (kill-emacs 3))
        ("<text>\nOnex<" (fake-fail "No more today"))
        ("" (fake-say "two")))
    (should (string-search "Claude can’t write along: "
                           (cool-ai-test-saying
                             (cool-ai-cocreate)
                             (cool-ai-test-until cool-ai-cocreate--failed))))
    (cool-ai-cocreate-mode 1)
    (should-not cool-ai-cocreate--failed)
    (cool-ai-test-keys "x")
    (should (equal (cool-ai-test-saying (cool-ai-editing-test-pause))
                   "Claude can’t write along: No more today"))
    (let ((asked (length (cool-ai-test-got 'user))))
      (cool-ai-test-keys "y")
      (cool-ai-editing-test-pause)
      (should (length= (cool-ai-test-got 'user) asked))
      (should-not cool-ai-cocreate--ghost)
      ;; After some time it tries again.
      (cl-decf cool-ai-cocreate--failed 301)
      (cool-ai-test-keys "z")
      (cool-ai-editing-test-pause)
      (should (equal (cool-ai-editing-test-ghost) "two"))
      (should-not cool-ai-cocreate--failed))
    ;; The same without the program.
    (cool-ai-cocreate--rest t)
    (cool-ai-test-keys "x")
    (let ((cool-ai-program "/nowhere/claude"))
      (should (string-search "/nowhere/claude"
                             (cool-ai-test-saying
                               (cool-ai-editing-test-pause))))
      (should-not cool-ai-cocreate--waiting)
      (cool-ai-test-keys "x")
      (should (equal (cool-ai-test-saying (cool-ai-editing-test-pause)) ""))
      (should-error (cool-ai-cocreate) :type 'user-error))))

(ert-deftest cool-ai-editing/cocreate-not-here ()
  "It leaves alone what it isn’t for."
  (cool-ai-editing-test-along ("a.txt" #'text-mode "One|\n") nil
    (let ((cool-ai-emacs-private "a\\.txt"))
      (cool-ai-cocreate-mode 1)
      (should-not cool-ai-cocreate-mode)
      (should-error (cool-ai-cocreate) :type 'user-error))
    (setq buffer-read-only t)
    (should-error (cool-ai-cocreate) :type 'buffer-read-only)
    (setq buffer-read-only nil)
    ;; The mode for all buffers knows the ones it is for.
    (unwind-protect
        (progn
          (cool-ai-global-cocreate-mode 1)
          (should cool-ai-cocreate-mode)
          (dolist (try '(("*one*" special-mode nil) ("*two*" conf-mode t)
                         (" *hidden*" text-mode nil)))
            (with-current-buffer (get-buffer-create (car try))
              (funcall (nth 1 try))
              (should (eq cool-ai-cocreate-mode (nth 2 try))))))
      (cool-ai-global-cocreate-mode -1))
    (should-not cool-ai-cocreate-mode)
    (should-not (cool-ai-test-starts))))

(ert-deftest cool-ai-editing/cocreate-mode-change ()
  "Nothing stays on the screen when the buffer gets another mode."
  (cool-ai-editing-test-along ("a.txt" #'text-mode "One|\n")
      '(("" (fake-say "two")))
    (dolist (along '(t nil))
      (when along (cool-ai-cocreate-mode 1))
      (cool-ai-cocreate)
      (cool-ai-editing-test-settle)
      (should cool-ai-cocreate--ghost)
      (cool-ai-cocreate--show-follow 1 1 "x")
      (emacs-lisp-mode)
      (should-not (overlays-in (point-min) (point-max)))
      (should-not cool-ai-cocreate--ghost)
      (should-not (eq (key-binding (kbd "TAB")) 'cool-ai-cocreate-take)))))

(ert-deftest cool-ai-editing/cocreate-rest ()
  "Its claude ends when nobody uses it, or when it shall be another one."
  (cool-ai-editing-test-along ("a.txt" #'text-mode "One|\n")
      '(("slow" (fake-hang)) ("" (fake-say "two")))
    (cool-ai-cocreate)
    (cool-ai-editing-test-settle)
    (cool-ai-cocreate--rest)
    (should (length= (cool-ai-editing-test-alive) 1))
    (cl-decf (nth 4 (car cool-ai-cocreate--links))
             (1+ cool-ai-cocreate-rest))
    (cool-ai-cocreate--rest)
    (should-not cool-ai-cocreate--links)
    (should-not cool-ai-cocreate--rest-timer)
    (cool-ai-test-until (null (cool-ai-editing-test-alive)))
    ;; It comes back by itself, and with the model that it shall have.
    (cool-ai-cocreate-dismiss)
    (cool-ai-cocreate)
    (cool-ai-editing-test-settle)
    (should (equal (cool-ai-editing-test-ghost) "two"))
    (insert "slow")
    (cool-ai-cocreate)
    (cool-ai-test-until (string-search "slow" (car (last (cool-ai-test-got
                                                          'user)))))
    (let ((model cool-ai-cocreate-model))
      (unwind-protect
          (progn
            ;; That isn’t an error, so nothing is said.
            (should (equal (cool-ai-test-saying
                             (setopt cool-ai-cocreate-model "sonnet"
                                     cool-ai-cocreate-instructions "Be bold")
                             (cool-ai-test-until
                              (null (cool-ai-editing-test-alive)))
                             (cool-ai-test-pause 0.1))
                           ""))
            (should-not cool-ai-cocreate--waiting)
            (delete-region (- (point) 4) (point))
            (cool-ai-cocreate)
            (cool-ai-editing-test-settle)
            (should (equal (cool-ai-test-option "--model") "sonnet"))
            (should (string-suffix-p "\n\nBe bold"
                                     (cool-ai-test-option "--system-prompt"))))
        (setopt cool-ai-cocreate-model model
                cool-ai-cocreate-instructions nil)))))

;;;; What follows elsewhere

(ert-deftest cool-ai-editing/remembers ()
  "What was changed last is remembered by lines, so that Claude knows it."
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\nnine\n")
    (add-hook 'before-change-functions #'cool-ai-cocreate--before-change nil t)
    (add-hook 'after-change-functions #'cool-ai-cocreate--after-change nil t)
    (should (equal (cool-ai-cocreate--changes-text) ""))
    (goto-char 5)
    (dolist (char '(?a ?b)) (insert char))
    (search-forward "four")
    (replace-match "4\n4b")
    (should (equal (cool-ai-cocreate--changes-text)
                   "<changed-last>\nLine 4, before:\nfour\nnow:\n4\n4b\n\n\
Line 2, before:\ntwo\nnow:\nabtwo\n</changed-last>\n"))
    ;; What is as it was before doesn’t count.
    (goto-char 5)
    (delete-char 2)
    (should (equal (cool-ai-cocreate--changes-text)
                   "<changed-last>\nLine 4, before:\nfour\nnow:\n4\n4b\n\
</changed-last>\n"))
    ;; A change over lines that changed already.
    (goto-char 9)
    (delete-region (point) (progn (search-forward "4b") (point)))
    (should (equal (cool-ai-cocreate--changes-text)
                   "<changed-last>\nLine 3, before:\nthree\nfour\nnow:\n\n\
</changed-last>\n"))
    ;; Only the last ones, and none that are too long.
    (goto-char (point-min))
    (dotimes (_ 7)
      (insert "!")
      (forward-line))
    (should (length= cool-ai-cocreate--changes cool-ai-cocreate--most-changes))
    (should (string-search "eight" (cool-ai-cocreate--changes-text)))
    (should-not (string-search "one" (cool-ai-cocreate--changes-text)))
    (forward-line -1)
    (insert (make-string 3200 ?x))
    (should-not (string-search "xxx" (cool-ai-cocreate--changes-text)))
    (let ((count (length cool-ai-cocreate--changes)))
      (insert (make-string 1000 ?x))
      (delete-char -1)
      (should (length= cool-ai-cocreate--changes (1- count))))))

(ert-deftest cool-ai-editing/remembers-all ()
  "Whatever is changed, what is remembered leads back to what was before."
  (random "cool-ai")
  (dotimes (_ 60)
    (with-temp-buffer
      (dotimes (line 14) (insert (format "%c%c%c\n" (+ ?a line) line
                                         (+ ?A (random 26)))))
      (let ((before (buffer-string)))
        (add-hook 'before-change-functions #'cool-ai-cocreate--before-change
                  nil t)
        (add-hook 'after-change-functions #'cool-ai-cocreate--after-change
                  nil t)
        (dotimes (_ (1+ (random 5)))
          (let* ((beg (1+ (random (point-max))))
                 (end (min (point-max) (+ beg (random 7)))))
            (goto-char beg)
            (when (zerop (random 2)) (delete-region beg end))
            (when (zerop (random 2))
              (insert (nth (random 4) '("x" "\n" "y\nz" "\n\n"))))))
        (remove-hook 'before-change-functions #'cool-ai-cocreate--before-change
                     t)
        (remove-hook 'after-change-functions #'cool-ai-cocreate--after-change
                     t)
        (pcase-dolist (`(,beg ,end ,old) cool-ai-cocreate--changes)
          (goto-char beg)
          (delete-region beg end)
          (insert old))
        (should (equal (buffer-string) before))))))

(ert-deftest cool-ai-editing/follow ()
  "After a change in a line, what has to follow elsewhere is offered."
  (cool-ai-editing-test-along
      ("a.el" #'emacs-lisp-mode
       "(defun one (a|)\n  a)\n\n(one 1)\n(one 2)\n")
      '(("4\t(one 1)" (fake-say "<edit from=\"4\" to=\"4\">\n(one 1 nil)\n\
</edit>"))
        ("5\t(one 2)" (fake-say "<edit from=\"5\" to=\"5\">\n(one 2 nil)\n\
</edit>"))
        ("" (fake-say "<|none|>")))
    (cool-ai-cocreate-mode 1)
    ;; In the middle of a line that takes no suggestion.
    (cool-ai-test-keys "SPC b C-b C-b")
    (cool-ai-test-keys "x DEL")
    (goto-char 5)
    (cool-ai-cocreate--later)
    (cool-ai-editing-test-pause)
    (let ((prompt (car (cool-ai-test-got 'user))))
      (should (string-search "before:\n(defun one (a)\nnow:\n(defun one (a b)"
                             prompt))
      (should (string-search "\n 4\t(one 1)\n" prompt)))
    (should (equal (cool-ai-editing-test-seen)
                   '(" (defun one (a b)" "   a)" " "
                     "● Goes with your change  [y Take it] [n Leave it] \
[a Say more] [c Compare]"
                     "-(one 1)" "+(one 1[ nil])" " (one 2)")))
    (should (string-search "also change line 4"
                           (cl-loop for overlay in (overlays-in
                                                    1 (1+ (pos-eol)))
                                    concat (overlay-get overlay
                                                        'after-string))))
    ;; TAB goes there, and then takes it.
    (cool-ai-test-keys "TAB")
    (should (equal (line-number-at-pos) 4))
    (should (length= cool-ai-edits 1))
    (cool-ai-test-keys "TAB")
    (should (string-search "\n(one 1 nil)\n(one 2)\n" (buffer-string)))
    (should-not cool-ai-edits)
    ;; What isn’t wanted goes with C-g, and with whatever else is done.
    (dolist (keys '("C-g" "C-f"))
      (goto-char 5)
      (cool-ai-cocreate--show-follow 5 5 "(one 2 nil)")
      (should (length= cool-ai-edits 1))
      (cool-ai-test-keys keys)
      (should-not cool-ai-edits)
      (should-not cool-ai-cocreate--follow))
    (cool-ai-cocreate--show-follow 5 5 "(one 2 nil)")
    (cool-ai-test-keys "TAB n")
    (should-not cool-ai-edits)
    (should (string-suffix-p "\n(one 2)\n" (buffer-string)))
    ;; Nothing comes of lines that aren’t there, of what is so already, or of
    ;; the line that was just written.
    (goto-char 5)
    (pcase-dolist (`(,from ,to ,new) '((99 99 "x") (0 1 "x") (4 3 "x")
                                       (4 99 "x") (5 5 "(one 2)") (1 1 "x")))
      (cool-ai-cocreate--show-follow from to new)
      (should-not cool-ai-edits)
      (should-not cool-ai-cocreate--follow))
    (narrow-to-region (point-min) 20)
    (cool-ai-cocreate--show-follow 5 5 "(one 2 nil)")
    (should-not cool-ai-edits)))

(provide 'cool-ai-editing-tests)
;;; cool-ai-editing-tests.el ends here
