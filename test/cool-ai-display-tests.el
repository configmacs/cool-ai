;;; cool-ai-display-tests.el --- Tests of how things look  -*- lexical-binding: t; -*-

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

;; Tests of what is in display/: cool-ai-look, cool-ai-markdown, cool-ai-steps
;; and cool-ai-thread.

;;; Code:

(require 'cool-ai-test-helper
         (expand-file-name "cool-ai-test-helper"
                           (file-name-directory (macroexp-file-name))))

(defun cool-ai-display-test-face-p (text part face)
  "Return non-nil if PART of TEXT has FACE, maybe among others."
  (let ((start (string-search part text)))
    (unless start (ert-fail (list "Not in the text" part text)))
    (let ((faces (get-text-property start 'face text)))
      (or (equal faces face) (and (listp faces) (member face faces))))))

(defun cool-ai-display-test-plain (text &optional width)
  "Return what Markdown makes of TEXT in WIDTH columns, without properties."
  (substring-no-properties (cool-ai-markdown text (or width 70))))

;;;; Numbers

(ert-deftest cool-ai-display/count ()
  "Numbers get shorter as they get bigger."
  (pcase-dolist (`(,number . ,text)
                 '((nil . "0") (0 . "0") (940 . "940") (999 . "999")
                   (1000 . "1.0k") (1234 . "1.2k") (9949 . "9.9k")
                   (12345 . "12k") (999400 . "999k") (999600 . "1.0M")
                   (1200000 . "1.2M")))
    (should (equal (cool-ai-format-count number) text))))

(ert-deftest cool-ai-display/cost ()
  "What costs little is told more exactly."
  (pcase-dolist (`(,dollars . ,text)
                 '((nil . "$0") (0 . "$0") (0.00123 . "$0.0012")
                   (0.00999999 . "$0.01") (0.25 . "$0.25") (3 . "$3.00")
                   (123.4 . "$123")))
    (should (equal (cool-ai-format-cost dollars) text))))

(ert-deftest cool-ai-display/time ()
  "Times have two parts at most."
  (pcase-dolist (`(,seconds . ,text)
                 '((0.42 . "0.4s") (4 . "4s") (12.4 . "12s") (59 . "59s")
                   (60 . "1m 0s") (200 . "3m 20s") (7500 . "2h 5m")
                   (90000 . "1d 1h")))
    (should (equal (cool-ai-format-time seconds) text))))

(ert-deftest cool-ai-display/ago ()
  "How long ago something was, and the day if that is long."
  (let ((now (float-time)))
    (pcase-dolist (`(,seconds . ,text)
                   '((5 . "just now") (300 . "5 min ago") (7300 . "2 h ago")
                     (180000 . "2 days ago")))
      (should (equal (cool-ai-format-ago (- now seconds)) text)))
    (should (equal (cool-ai-format-ago (- now 900000))
                   (format-time-string "%Y-%m-%d" (- now 900000))))))

(ert-deftest cool-ai-display/plural ()
  "One is one, all else are many."
  (should (equal (cool-ai-plural 1 "file") "1 file"))
  (should (equal (cool-ai-plural 0 "file") "0 files"))
  (should (equal (cool-ai-plural 1500 "token") "1.5k tokens")))

(ert-deftest cool-ai-display/path ()
  "Names of files lose their start, not their end."
  (should (equal (cool-ai-look-path "/usr/share/dict/words" 40)
                 "/usr/share/dict/words"))
  (should (equal (cool-ai-look-path "/usr/share/dict/words" 15)
                 "…/dict/words"))
  (should (equal (cool-ai-look-path "/usr/share/dict/words" 8) "…/words"))
  (should (equal (cool-ai-look-path "/usr/share/dict/" 9) "…/dict/"))
  (should (equal (cool-ai-look-path "/a/a-very-long-name.txt" 10)
                 "…/a-very-…")))

(ert-deftest cool-ai-display/one-line ()
  "Of a text the first line that says something is left."
  (should (equal (cool-ai-one-line "\n\n  Do this\nand that") "Do this"))
  (should (equal (cool-ai-one-line "abcdefghij" 5) "abcd…"))
  (should (equal (cool-ai-one-line nil) "")))

;;;; Colors, gauges and bars

(ert-deftest cool-ai-display/gauge ()
  "A gauge is as wide as it should be, and shows how bad it is."
  (dolist (fraction '(-1 0 0.001 0.24 0.25 0.5 0.7 0.899 0.95 1 7))
    (dolist (columns '(1 5 10 33))
      (should (= (string-width (cool-ai-look-gauge fraction columns))
                 columns))))
  (should (equal (substring-no-properties (cool-ai-look-gauge 0.25 10))
                 "━━╸━━━━━━━"))
  (pcase-dolist (`(,fraction . ,face)
                 '((0.001 . cool-ai-good) (0.6 . cool-ai-good)
                   (0.8 . cool-ai-warn) (0.95 . cool-ai-bad)
                   (0 . cool-ai-faint)))
    (should (eq (get-text-property 0 'face (cool-ai-look-gauge fraction 10))
                face)))
  (should (eq (get-text-property 0 'face
                                 (cool-ai-look-gauge 0.95 10 'cool-ai-accent))
              'cool-ai-accent)))

(ert-deftest cool-ai-display/right ()
  "What is at the right ends where the window does."
  (let ((text (cool-ai-look-right "at the end")))
    (should (equal (substring-no-properties text) " at the end"))
    (should (equal (get-text-property 0 'display text)
                   '(space :align-to (- right 12))))
    (should-not (get-text-property 1 'display text))))

(ert-deftest cool-ai-display/accent ()
  "The color of Claude is an option, and all that is made of it follows."
  (cool-ai-look-refresh)
  (let ((flash (face-attribute 'cool-ai-flash :background nil t)))
    (unwind-protect
        (progn
          (customize-set-variable 'cool-ai-accent-color "#0000ff")
          (should (equal (default-value 'cool-ai-accent-color) "#0000ff"))
          (should (equal (face-attribute 'cool-ai-accent :foreground nil t)
                         "#0000ff"))
          (should-not (equal (face-attribute 'cool-ai-flash :background nil t)
                             flash)))
      (customize-set-variable 'cool-ai-accent-color nil))
    (should (equal (face-attribute 'cool-ai-flash :background nil t) flash))))

(ert-deftest cool-ai-display/look-options ()
  "Options that say how things look have it all drawn again."
  (let* ((count 0) (cool-ai-look-hook (list (lambda () (cl-incf count))))
         (old cool-ai-user-name))
    (unwind-protect
        (progn (setopt cool-ai-user-name "Me")
               (should (equal cool-ai-user-name "Me"))
               (should (= count 1)))
      (setopt cool-ai-user-name old))
    (should (= count 2))))

(ert-deftest cool-ai-display/user-face ()
  "What the user makes of a face stays when the theme changes."
  (unwind-protect
      (progn
        (custom-theme-set-faces 'user
                                '(cool-ai-dim ((t :foreground "#123456"))))
        (cool-ai-look-refresh)
        (should (equal (face-attribute 'cool-ai-dim :foreground) "#123456")))
    (custom-theme-reset-faces 'user '(cool-ai-dim nil))
    (cool-ai-look-refresh)))

;;;; Buttons

(ert-deftest cool-ai-display/button ()
  "Buttons are pressed with RET, and only where they are."
  (with-temp-buffer
    (let ((pressed nil))
      (insert "Text " (cool-ai-button "Go on" (lambda () (push 'on pressed))
                                      :key "y" :main t)
              (cool-ai-link-text "back" (lambda () (push 'back pressed)) "Go")
              " text")
      (should (equal (string-replace "\u00a0" " " (cool-ai-test-look))
                     "Text [y Go on]back text"))
      (goto-char 8)
      (should (eq (key-binding (kbd "RET")) #'cool-ai-button-press))
      (cool-ai-button-press)
      (cool-ai-test-button "back")
      (should (equal pressed '(back on)))
      (should (equal (get-text-property (point) 'help-echo) "Go"))
      (goto-char (point-min))
      (should-error (cool-ai-button-press) :type 'user-error)
      (goto-char (- (point-max) 2))
      (should-not (eq (key-binding (kbd "RET")) #'cool-ai-button-press)))))

(ert-deftest cool-ai-display/button-light ()
  "The button at point is lit, but not the one beside it."
  (with-temp-buffer
    (insert (cool-ai-link-text "one" #'ignore)
            (cool-ai-link-text "two" #'ignore) " none")
    (pcase-dolist (`(,pos . ,range) '((1 1 . 4) (3 1 . 4) (4 4 . 7) (6 4 . 7)))
      (goto-char pos)
      (cool-ai-look-light)
      (should (equal (mapcar (lambda (overlay)
                               (cons (overlay-start overlay)
                                     (overlay-end overlay)))
                             (overlays-in (point-min) (point-max)))
                     (list range))))
    (goto-char 9)
    (cool-ai-look-light)
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest cool-ai-display/choices ()
  "The one that holds is marked, and each one can be chosen."
  (let* ((chosen nil)
         (text (cool-ai-choices '((1 "One thing") (2 "Two" "Help")) 2
                                (lambda (value) (setq chosen value)))))
    (should (equal (string-replace "\u00a0" " " (substring-no-properties text))
                   "○ One thing  ● Two"))
    (funcall (get-text-property 0 'cool-ai-action text))
    (should (= chosen 1))
    (should (cool-ai-display-test-face-p text "Two" 'cool-ai-choice-on))
    (should (cool-ai-display-test-face-p text "One" 'cool-ai-choice))))

;;;; Menus

(defun cool-ai-display-test-menu (keys choices)
  "Return what the menu of CHOICES gives if KEYS are pressed."
  (save-window-excursion
    (let ((unread-command-events (listify-key-sequence (kbd keys)))
          (inhibit-message t))
      (cool-ai-menu "What?" choices))))

(ert-deftest cool-ai-display/menu ()
  "A choice is taken with its key, or with RET on it."
  (let ((choices '(("Apple" a "red") ("Pear" p "green" t)
                   ("Quince" q nil nil ?x) ("Zucchini" z)))
        (window (selected-window)) (windows (length (window-list))))
    (should (equal (cool-ai-menu--keys choices) '(?1 ?2 ?x ?3)))
    (should (eq (cool-ai-display-test-menu "1" choices) 'a))
    (should (eq (cool-ai-display-test-menu "x" choices) 'q))
    (should (eq (cool-ai-display-test-menu "3" choices) 'z))
    ;; It starts on the one that holds.
    (should (eq (cool-ai-display-test-menu "RET" choices) 'p))
    (should (eq (cool-ai-display-test-menu "C-n RET" choices) 'q))
    (should (eq (cool-ai-display-test-menu "C-p C-p RET" choices) 'z))
    (should (eq (cool-ai-display-test-menu "! 1" choices) 'a))
    (should (eq (condition-case nil (cool-ai-display-test-menu "q" choices)
                  (quit 'quit))
                'quit))
    (should (eq (selected-window) window))
    (should (= (length (window-list)) windows))
    (should-not (get-buffer " *cool-ai menu*"))))

(ert-deftest cool-ai-display/menu-draw ()
  "The menu shows keys, the one that holds and what each one is."
  (with-temp-buffer
    (cool-ai-menu--draw '(("Apple" a "red") ("Pear" p "green" t))
                        '(?1 ?2) 0)
    (should (equal (cool-ai-test-look)
                   "  1    Apple   red\n  2  ● Pear    green"))))

(ert-deftest cool-ai-display/pick ()
  "Many choices are a question in the minibuffer."
  (let ((choices (append '(("Same" first "one") ("Same" second "two")
                           ("Two words" words))
                         (cl-loop for i below 30
                                  collect (list (format "Number %d" i) i))))
        (last-nonmenu-event t))
    (cl-flet ((pick (keys)
                (let (value)
                  (with-temp-buffer
                    (local-set-key
                     (kbd "<f5>")
                     (lambda () (interactive)
                       (setq value (cool-ai-pick "Which" choices))))
                    (save-window-excursion
                      (switch-to-buffer (current-buffer))
                      (cool-ai-test-keys (concat "<f5> " keys))))
                  value)))
      (should (eq (pick "Same SPC (2) RET") 'second))
      (should (eq (pick "Same RET") 'first))
      (should (eq (pick "two SPC words RET") 'words))
      (should (eq (pick "Number SPC 1 7 RET") 17)))))

;;;; Markdown

(ert-deftest cool-ai-display/markdown-blocks ()
  "Paragraphs and headings have an empty line between them, and the
lines of a paragraph are one unless they say otherwise."
  (should (equal (cool-ai-display-test-plain "") ""))
  (should (equal (cool-ai-display-test-plain " \n\n") ""))
  (should (equal (cool-ai-display-test-plain "# One\ntext\nmore\n\n\nlast")
                 "One\n\ntext more\n\nlast\n"))
  (should (equal (cool-ai-display-test-plain "one  \ntwo\\\nthree\nfour  ")
                 "one\ntwo\nthree four\n"))
  (let ((text (cool-ai-markdown "# One\n\n## Two\n\n#### Four\n\n#no" 70)))
    (pcase-dolist (`(,part ,level ,face)
                   '(("One" 1 cool-ai-heading-1) ("Two" 2 cool-ai-heading-2)
                     ("Four" 4 cool-ai-heading-3)))
      (should (cool-ai-display-test-face-p text part face))
      (should (= (get-text-property (string-search part text) 'cool-ai-heading
                                    text)
                 level)))
    (should (string-search "#no" text))))

(ert-deftest cool-ai-display/markdown-inline ()
  "Emphasis, code and the like lose their marks and get a face."
  (let ((text (cool-ai-markdown
               "a **bold** _slant_ *lean* ~~gone~~ `co*de*` ==mark== end" 70)))
    (should (equal (substring-no-properties text)
                   "a bold slant lean gone co*de* mark end\n"))
    (pcase-dolist (`(,part . ,face)
                   '(("bold" . bold) ("slant" . italic) ("lean" . italic)
                     ("gone" . (:strike-through t)) ("co*de*" . cool-ai-code)
                     ("mark" . cool-ai-mark)))
      (should (cool-ai-display-test-face-p text part face)))
    (should-not (get-text-property (string-search "end" text) 'face text)))
  (let ((text (cool-ai-markdown "***both***" 70)))
    (should (equal (substring-no-properties text) "both\n"))
    (should (cool-ai-display-test-face-p text "both" 'bold))
    (should (cool-ai-display-test-face-p text "both" 'italic))))

(ert-deftest cool-ai-display/markdown-not-inline ()
  "What only looks like Markdown stays as it is."
  (dolist (text '("snake_case_name" "2*3*4" "__init__" "a==b==c" "5 * 3 * 2"
                  "**" "a_b" "~/x and ~/y" "\\*not lean\\*" "[1] and [2]"
                  "x < y > z" "$HOME and $PATH" "costs $5 or $6"))
    (should (equal (cool-ai-display-test-plain text)
                   (concat (string-replace "\\" "" text) "\n")))))

(ert-deftest cool-ai-display/markdown-links ()
  "Links open what they lead to, in Emacs if that is a file."
  (cool-ai-test-with nil
    (cool-ai-test-file "project/a.el" "one\ntwo\nthree\n")
    (let ((opened nil)
          (text (cool-ai-markdown
                 (concat "See [the page](https://example.org/x) and "
                         "https://example.org/y. Then `a.el:2` or [it](a.el#L3)"
                         " but not `b.el:2`.")
                 70)))
      (should (equal (substring-no-properties text)
                     (concat "See the page and https://example.org/y. Then "
                             "a.el:2 or it but not b.el:2.\n")))
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _) (push url opened))))
        (dolist (part '("the page" "https://example.org/y"))
          (funcall (get-text-property (string-search part text)
                                      'cool-ai-action text))))
      (should (equal opened '("https://example.org/y"
                              "https://example.org/x")))
      (pcase-dolist (`(,part . ,line) '(("a.el:2" . 2) ("it but" . 3)))
        (funcall (get-text-property (string-search part text)
                                    'cool-ai-action text))
        (should (equal (buffer-name (window-buffer)) "a.el"))
        (with-current-buffer (window-buffer)
          (should (= (line-number-at-pos) line))))
      (should-not (get-text-property (string-search "b.el" text)
                                     'cool-ai-action text)))))

(ert-deftest cool-ai-display/markdown-lists ()
  "Lists keep their order and depth, and tasks their state."
  (should (equal (cool-ai-display-test-plain "- [ ] open\n- [x] done\n* plain")
                 "○ open\n✓ done\n• plain\n"))
  (should (equal (cool-ai-display-test-plain "9. nine\n10. ten")
                 "9. nine\n10. ten\n"))
  ;; What goes on in the next line belongs to the item.
  (should (equal (cool-ai-display-test-plain "- one\n  more\nand more\n- two")
                 "• one more and more\n• two\n"))
  ;; An empty line between two items is one between all.
  (should (equal (cool-ai-display-test-plain "- one\n- two\n\n- three\n\nend")
                 "• one\n\n• two\n\n• three\n\nend\n"))
  ;; How deep an item is shows at its left.
  (let ((text (cool-ai-markdown "- one\n  - deep\n- two\n  ```\n  code\n  ```"
                                70)))
    (should (string-prefix-p "• one\n• deep\n• two\n"
                             (substring-no-properties text)))
    (cl-flet ((depth (part)
                (string-width (get-text-property (string-search part text)
                                                 'line-prefix text))))
      (should (< (depth "• one") (depth "• deep")))
      (should (= (depth "• one") (depth "• two")))
      (should (equal (get-text-property (string-search "code" text)
                                        'cool-ai-code text)
                     "code")))))

(ert-deftest cool-ai-display/markdown-table ()
  "Tables have straight columns, aligned as they say."
  (let ((text (cool-ai-display-test-plain
               (concat "| Name | Size |\n|:-----|-----:|\n"
                       "| a | 1 |\n| **long one** | 1234 |\n| x\\|y | 世 |"))))
    (should (equal (split-string text "\n" t)
                   '("Name     │ Size"
                     "─────────┼─────"
                     "a        │    1"
                     "long one │ 1234"
                     "x|y      │   世"))))
  (let ((text (cool-ai-display-test-plain
               (concat "| A | B |\n|---|---|\n| " (make-string 40 ?x) " | "
                       (string-join (make-list 20 "word") " ") " |")
               50)))
    (dolist (line (split-string text "\n" t))
      (should (<= (string-width line) 50)))
    ;; Without a row of lines it is no table.
    (should (equal (cool-ai-display-test-plain "| a | b |\nmore")
                   "| a | b | more\n"))))

(ert-deftest cool-ai-display/markdown-code ()
  "Blocks of code have colors, and are kept as they are."
  (cool-ai-test-with nil
    (let* ((code "(defun f (x)\n  \"Doc.\"\n\n  `(1 ,x)) ; **no**")
           (text (cool-ai-markdown (concat "Look:\n```elisp\n" code
                                           "\n```\nDone")
                                   70))
           (pos (string-search "defun" text)))
      (should (string-search code text))
      (should (cool-ai-display-test-face-p text "defun"
                                           'font-lock-keyword-face))
      (should (equal (get-text-property pos 'cool-ai-code text) code))
      (with-temp-buffer
        (insert text)
        (should (string-match-p "elisp\\|emacs-lisp" (cool-ai-test-look)))
        (let ((kill-ring nil) (interprogram-cut-function nil)
              (inhibit-message t))
          (cool-ai-test-button "copy")
          (should (equal (substring-no-properties (car kill-ring)) code))))))
  ;; One that isn’t closed yet is one all the same.
  (let ((text (cool-ai-markdown "```\n# no heading\n* no list" 70)))
    (should (string-search "# no heading\n* no list" text))
    (should (get-text-property (string-search "# no" text) 'cool-ai-code text)))
  ;; Four marks hold three.
  (should (string-search "```sh\nls\n```"
                         (cool-ai-markdown "````md\n```sh\nls\n```\n````" 70))))

(ert-deftest cool-ai-display/markdown-quote ()
  "Quotes have a bar, and notes say what they are."
  (let ((text (cool-ai-markdown "> said **so**\n> and more\n\nend" 70)))
    (should (equal (substring-no-properties text) "said so and more\n\nend\n"))
    (should (get-text-property 0 'line-prefix text))
    (should-not (get-text-property (string-search "end" text) 'line-prefix
                                   text)))
  (should (string-match-p "\\`[^a-z]*Warning\n.*Careful"
                          (cool-ai-display-test-plain
                           "> [!WARNING]\n> Careful"))))

(ert-deftest cool-ai-display/markdown-rest ()
  "Lines, tags of HTML and formulas."
  (should (= (length (split-string (cool-ai-display-test-plain "a\n\n---\n\nb")
                                   "\n"))
             6))
  (should (equal (cool-ai-display-test-plain "one<br>two") "one\ntwo\n"))
  (should (equal (cool-ai-display-test-plain "a\n\n<!-- no\nno -->\nb")
                 "a\n\nb\n"))
  (let ((text (cool-ai-markdown "Press <kbd>C-x</kbd>" 70)))
    (should (equal (substring-no-properties text) "Press C-x\n"))
    (should (cool-ai-display-test-face-p text "C-x" 'cool-ai-key)))
  (should (equal (cool-ai-display-test-plain "So $x^2 + \\alpha$ it is")
                 "So x² + α it is\n")))

(ert-deftest cool-ai-display/math ()
  "Formulas are written with the characters there are."
  (pcase-dolist (`(,tex . ,text)
                 '(("x^2" . "x²") ("a_{10}" . "a₁₀") ("\\frac{a}{b}" . "a/b")
                   ("\\frac{a+b}{c}" . "(a+b)/c") ("\\sqrt{x}" . "√(x)")
                   ("\\alpha \\le \\beta" . "α ≤ β")
                   ("\\text{if }x" . "if x") ("x_Q + x_{AB}" . "xˍQ + xˍ(AB)")
                   ("e^{Q}" . "eˆQ")))
    (should (equal (substring-no-properties (cool-ai-math tex)) text))))

(defconst cool-ai-display-test-sample
  "# Title

First *paragraph* with `code`
on two lines.

- one
- two

  still two
  1. deep

```python
def f():

    return 1
```

| a | b |
|---|---|
| 1 | 2 |

> quote

> more

    not a list

<details>
<summary>More</summary>

Hidden

</details>

$$
x^2

y
$$

The end
"
  "Text with all kinds of blocks.")

(ert-deftest cool-ai-display/markdown-settled ()
  "What is settled looks the same whatever follows, from any start."
  (cool-ai-test-with nil
    (let* ((sample cool-ai-display-test-sample) (before 0) (steps 0)
           (whole (cool-ai-display-test-plain sample)))
      (dotimes (end (1+ (length sample)))
        (let* ((text (substring sample 0 end))
               (settled (cool-ai-markdown-settled text before)))
          (should (<= before settled end))
          (when (> settled before)
            (cl-incf steps)
            ;; The same, wherever it starts to look.
            (should (= settled (cool-ai-markdown-settled text)))
            (let ((drawn (cool-ai-display-test-plain
                          (substring text 0 settled))))
              (should (string-prefix-p (string-trim-right drawn) whole)))
            (setq before settled))))
      (should (> steps 6)))))

(ert-deftest cool-ai-display/file-mode ()
  "Code gets the mode of its language or of its file."
  (should (eq (cool-ai-code-mode "elisp") 'emacs-lisp-mode))
  (should (eq (cool-ai-code-mode "sh") 'sh-mode))
  (should (memq (cool-ai-file-mode "/x/a.py") '(python-mode python-ts-mode)))
  (should (eq (cool-ai-file-mode "/x/a.el") 'emacs-lisp-mode))
  (let ((text (cool-ai-fontify "(if a b)" 'emacs-lisp-mode)))
    (should (equal (substring-no-properties text) "(if a b)"))
    (should (cool-ai-display-test-face-p text "if" 'font-lock-keyword-face))))

(ert-deftest cool-ai-display/open-place ()
  "Places are files with lines and columns, in all the ways to write them."
  (cool-ai-test-with nil
    (cool-ai-test-file "project/dir/a.txt" "one\ntwo\nthree\nfour\n")
    (pcase-dolist (`(,place ,line ,column)
                   '(("dir/a.txt" 1 0) ("dir/a.txt:3" 3 0)
                     ("dir/a.txt:3:2" 3 1) ("dir/a.txt#L2" 2 0)
                     ("dir/a.txt:2-4" 2 0)))
      (save-window-excursion
        (cool-ai-open-place place)
        (with-current-buffer (window-buffer)
          (should (equal (buffer-name) "a.txt"))
          (should (= (line-number-at-pos (window-point)) line))
          (save-excursion (goto-char (window-point))
                          (should (= (current-column) column)))
          (kill-buffer))))
    (should-error (cool-ai-open-place "dir/none.txt") :type 'user-error)))

;;;; Steps

(defun cool-ai-display-test-step (name input &rest more)
  "Return a step that uses the tool NAME with INPUT.
It is done, unless MORE, keys and values for the step, says otherwise."
  (apply #'cool-ai-step-make
         (append more (list :id "x" :name name :input input :state 'done
                            :directory default-directory))))

(defun cool-ai-display-test-line (step)
  "Return the line for STEP as words, with one space between them."
  (string-trim (replace-regexp-in-string
                " +" " " (substring-no-properties (cool-ai-step-line step)))))

(defun cool-ai-display-test-body (step &optional action)
  "Return the lines of the body of STEP, with ACTION to show more."
  (split-string (substring-no-properties
                 (or (cool-ai-step-body step nil action) ""))
                "\n" t))

(ert-deftest cool-ai-display/step-lines ()
  "Each kind of step says in a line what it does."
  (cool-ai-test-with nil
    (cool-ai-test-file "project/a.el" "x")
    (pcase-dolist
        (`(,line ,name ,input . ,more)
         '(("Read a.el 2 of 300 lines" "Read" (:file_path "a.el")
            :result (:file (:numLines 2 :startLine 1 :totalLines 300)))
           ("Read /nowhere/b.el failed" "Read" (:file_path "/nowhere/b.el")
            :state failed :output "No such file")
           ("Edit /tmp/x.el +2 −1" "Edit"
            ( :file_path "/tmp/x.el" :old_string "(foo 1)"
              :new_string "(foo 2)\n(bar)"))
           ("Create /tmp/new.el +2" "Write"
            (:file_path "/tmp/new.el" :content "(a)\n(b)\n")
            :result (:type "create"))
           ("Rewrite /tmp/new.el +1" "Write"
            (:file_path "/tmp/new.el" :content "(a)\n(b)\n")
            :result ( :type "update" :structuredPatch
                      [( :oldStart 1 :oldLines 1 :newStart 1 :newLines 2
                         :lines [" (a)" "+(b)"])]))
           ("Run ls -la List it 2 lines" "Bash"
            (:command "ls -la" :description "List it") :output "a\nb")
           ("Run Build it make … no output" "Bash"
            (:command "make\nmake install" :description "Build it") :output "")
           ("Run false exit 1" "Bash" (:command "false") :state failed
            :output "Exit code 1\nbad")
           ("Run rm -rf x not now" "Bash" (:command "rm -rf x")
            :state denied :note "not now")
           ("Run rm -rf x not allowed" "Bash" (:command "rm -rf x")
            :state denied)
           ("Run make waits for you" "Bash" (:command "make") :state waiting)
           ("Run make stopped 3.2s" "Bash" (:command "make") :state stopped
            :started 100.0 :ended 103.2)
           ("Find **/*.el 2 files" "Glob" (:pattern "**/*.el")
            :result (:filenames ["a.el" "b.el"]))
           ("Search defun in /tmp *.el 1 line" "Grep"
            (:pattern "defun" :path "/tmp" :glob "*.el")
            :result (:mode "content" :content "x.el:3:(defun)" :numLines 1))
           ("Search defun 2 files" "Grep" (:pattern "defun")
            :result (:numFiles 2 :filenames ["a.el" "b.el"]))
           ("Open example.org/a 200 · 1.2k" "WebFetch"
            (:url "https://example.org/a" :prompt "What is it?")
            :result (:code 200 :bytes 1200))
           ("Search the web emacs 31 1 page" "WebSearch" (:query "emacs 31")
            :result (:results [(:content [(:title "N" :url "https://e.org")])]))
           ("Plan Doing two 1 of 3" "TodoWrite"
            (:todos [(:content "One" :status "completed")
                     ( :content "Two" :status "in_progress"
                       :activeForm "Doing two")
                     (:content "Three" :status "pending")]))
           ("Explore Look around 3 steps · 900 tokens" "Agent"
            (:description "Look around" :subagent_type "Explore")
            :result (:totalTokens 900 :totalToolUseCount 3))
           ("Use pdf x.pdf" "Skill" (:skill "pdf" :args "x.pdf"))
           ("Run Lisp (+ 1 2) Add → 3" "mcp__emacs__eval"
            (:code "(+ 1 2)" :description "Add") :output "3")
           ("Look up car" "mcp__emacs__describe" (:name "car"))
           ("Create Issue It broke github" "mcp__github__create_issue"
            (:title "It broke"))
           ("Newtool" "NewTool" (:what "x"))))
      (should (equal (cool-ai-display-test-line
                      (apply #'cool-ai-display-test-step name input more))
                     line)))
    ;; It is never wider than it may be.
    (dolist (width '(30 60 90))
      (should (<= (string-width
                   (cool-ai-step-line
                    (cool-ai-display-test-step
                     "Bash" (list :command (make-string 200 ?x)) :output "a")
                    nil width))
                  width)))))

(ert-deftest cool-ai-display/step-coming ()
  "A step shows as much as was written of it so far."
  (let ((step (cool-ai-step-make :id "x" :name "Bash" :state 'writing
                                 :directory "/"))
        (json (decode-coding-string
               (cool-ai-json-encode '( :command "echo \"grüß\" \\ 世\tx"
                                       :description "Say it"))
               'utf-8)))
    (dotimes (end (length json))
      (setf (cool-ai-step-json step) (substring json 0 end))
      (let ((command (cool-ai-step-get step :command)))
        (when command
          (should (string-prefix-p command "echo \"grüß\" \\ 世\tx")))
        (should (string-prefix-p "Run" (cool-ai-display-test-line step)))))
    (setf (cool-ai-step-json step) json)
    (should (equal (cool-ai-step-get step :command)
                   "echo \"grüß\" \\ 世\tx"))
    (should (equal (cool-ai-step-get step :description) "Say it"))))

(ert-deftest cool-ai-display/step-body ()
  "Below its line a step shows what came of it."
  (cool-ai-test-with nil
    (cool-ai-test-file "project/a.el" "one\ntwo\n")
    (should (equal (cool-ai-display-test-body
                    (cool-ai-display-test-step
                     "Bash" '(:command "false") :state 'failed
                     :output "Exit code 1\nbad"))
                   '("bad")))
    (should (equal (cool-ai-display-test-body
                    (cool-ai-display-test-step
                     "TodoWrite"
                     '(:todos [(:content "One" :status "completed")
                               (:content "Two" :status "pending")])))
                   '("✓ One" "○ Two")))
    ;; What is found leads to its place.
    (let* ((step (cool-ai-display-test-step
                  "Grep" '(:pattern "tw.")
                  :result '(:mode "content" :content "a.el:2:two" :numLines 1)))
           (body (cool-ai-step-body step)))
      (should (equal (substring-no-properties body) "a.el:2 two\n"))
      (funcall (get-text-property 0 'cool-ai-action body))
      (with-current-buffer (window-buffer)
        (should (equal (buffer-name) "a.el"))
        (should (= (line-number-at-pos) 2))))
    ;; What was read has the numbers of its lines, and leads there too.
    (let* ((step (cool-ai-display-test-step
                  "Read" '(:file_path "a.el")
                  :result '( :type "text"
                             :file ( :content "one\ntwo" :startLine 9
                                     :numLines 2 :totalLines 20))))
           (body (cool-ai-step-body step)))
      (should (equal (substring-no-properties body) "one\ntwo\n"))
      (should (equal (cl-loop for place in '(0 4)
                              collect (substring-no-properties
                                       (get-text-property place 'line-prefix
                                                          body))
                              for (file . line) = (get-text-property
                                                   place 'cool-ai-place body)
                              collect (cons (file-name-nondirectory file) line))
                     '(" 9   " ("a.el" . 9) "10   " ("a.el" . 10))))
      (let ((cool-ai-step-lines 1))
        (should (equal (cool-ai-display-test-body step #'ignore)
                       '("one" "… 1 line more")))))
    ;; So do the files that are found.
    (dolist (step (list (cool-ai-display-test-step
                         "Glob" '(:pattern "*.el")
                         :result '(:filenames ["a.el" "/tmp/b.el"]))
                        (cool-ai-display-test-step
                         "Grep" '(:pattern "one")
                         :result '( :mode "files_with_matches" :numFiles 2
                                    :filenames ["a.el" "/tmp/b.el"]))))
      (should (equal (cool-ai-display-test-body step) '("a.el" "/tmp/b.el")))
      (funcall (get-text-property 0 'cool-ai-action (cool-ai-step-body step)))
      (with-current-buffer (window-buffer)
        (should (equal (buffer-name) "a.el"))))
    (should-not (cool-ai-display-test-body
                 (cool-ai-display-test-step "Glob" '(:pattern "*.x")
                                            :result '(:filenames []))))
    ;; What the system tells Claude alone isn’t for people.
    (should (equal (cool-ai-display-test-body
                    (cool-ai-display-test-step
                     "Bash" '(:command "ls")
                     :output (concat "a\n<system-reminder>\nNo\n"
                                     "</system-reminder>\n")))
                   '("a")))))

(ert-deftest cool-ai-display/step-plan ()
  "The file that Claude keeps its plan in isn’t shown as a change of files."
  (cool-ai-test-with nil
    (let ((plan (expand-file-name "plans/a.md" (cool-ai-config-directory))))
      (dolist (step (list (cool-ai-display-test-step
                           "Write" (list :file_path plan :content "Do it"))
                          (cool-ai-display-test-step
                           "Edit" (list :file_path plan :old_string "Do"
                                        :new_string "Don’t do"))))
        (should (string-prefix-p "Write the plan"
                                 (cool-ai-display-test-line step)))
        (should-not (plist-get (cool-ai-step-describe step) :change))
        (should-not (plist-get (cool-ai-step-describe step) :open))))))

(ert-deftest cool-ai-display/step-cut ()
  "Long output is cut, with a button for the rest."
  (let* ((pressed nil) (cool-ai-step-lines 5)
         (action (lambda () (setq pressed t)))
         (text (mapconcat #'number-to-string (number-sequence 1 20) "\n"))
         (step (cool-ai-display-test-step "Bash" '(:command "x") :output text))
         (body (cool-ai-step-body step nil action)))
    ;; The end is what matters of a command.
    (should (equal (cool-ai-display-test-body step action)
                   '("… 15 lines more" "16" "17" "18" "19" "20")))
    (funcall (get-text-property 0 'cool-ai-action body))
    (should pressed)
    (should (length= (cool-ai-display-test-body step) 20))
    (should (equal (substring-no-properties (cool-ai-step-cut text 3 action))
                   "1\n2\n3\n… 17 lines more\n"))
    ;; A line or two more are shown rather than hidden.
    (should (equal (cool-ai-step-cut text 18 action) (concat text "\n")))))

(ert-deftest cool-ai-display/clean-output ()
  "Output looks as in a terminal, with its colors."
  (should (equal (cool-ai-clean-output "a\r\nb") "a\nb"))
  (should (equal (cool-ai-clean-output "10%\r50%\r100%\ndone") "100%\ndone"))
  (should (equal (cool-ai-clean-output "a\bab_\bc") "abc"))
  (should (equal (cool-ai-clean-output "\e]0;title\ax\e(B") "x"))
  (let ((text (cool-ai-clean-output "\e[31mred\e[0m plain")))
    (should (equal (substring-no-properties text) "red plain"))
    (should (get-text-property 0 'face text))
    (should-not (get-text-property 4 'face text))))

(ert-deftest cool-ai-display/diff ()
  "Two texts are compared as claude would do it."
  (let* ((old "a\nb\nc\nd\ne\nf\ng\nh\ni\nj\nk\nl\n")
         (new "a\nB\nc\nd\ne\nf\ng\nh\ni\nj\nk\nl\nm\n")
         (hunks (cool-ai-diff-make old new 1)))
    (should (equal hunks
                   [( :oldStart 1 :oldLines 3 :newStart 1 :newLines 3
                      :lines [" a" "-b" "+B" " c"])
                    ( :oldStart 12 :oldLines 1 :newStart 12 :newLines 2
                      :lines [" l" "+m"])]))
    (should (equal (cool-ai-diff-count hunks) '(2 . 1)))
    (should (equal (substring-no-properties (cool-ai-diff-count-text 2 1))
                   "+2 −1"))
    (should (equal (cool-ai-diff-count-text 0 0) ""))
    (should (equal (cool-ai-diff-make old old) []))
    ;; It works from a directory that is gone.
    (let ((default-directory "/not/there/"))
      (should (= (length (cool-ai-diff-make old new 1)) 2)))
    (should (equal (cool-ai-step-ranges
                    (cool-ai-display-test-step
                     "Edit" nil :result (list :structuredPatch hunks)))
                   '((2 . 2) (13 . 13))))))

(ert-deftest cool-ai-display/diff-text ()
  "A change shows its lines with numbers, and leads to them."
  (let* ((hunks (cool-ai-diff-make "a\nold word\nc\n" "a\nnew word\nc\nd\n"))
         (text (cool-ai-diff-text hunks "/x/y.txt"))
         (lines (split-string text "\n" t)))
    (should (equal (mapcar #'substring-no-properties lines)
                   '("a" "old word" "new word" "c" "d")))
    (should (equal (mapcar (lambda (line)
                             (substring-no-properties
                              (get-text-property 0 'line-prefix line)))
                           lines)
                   '("1   " "2 − " "2 + " "3   " "4 + ")))
    (should (equal (mapcar (lambda (line)
                             (cdr (get-text-property 0 'cool-ai-place line)))
                           lines)
                   '(1 2 2 3 4)))
    (should (cool-ai-display-test-face-p text "old" 'cool-ai-removed-word))
    (should (cool-ai-display-test-face-p text "new" 'cool-ai-added-word))
    (should-not (cool-ai-display-test-face-p text "word" 'cool-ai-removed-word))
    (let ((cool-ai-diff-numbers nil))
      (should (equal (substring-no-properties
                      (get-text-property 0 'line-prefix
                                         (cool-ai-diff-text hunks)))
                     "  ")))
    (let ((cut (cool-ai-diff-text hunks nil 2 #'ignore)))
      (should (equal (substring-no-properties cut)
                     "a\nold word\n… 3 lines more\n")))))

(ert-deftest cool-ai-display/diff-words ()
  "Only lines with something in common show which words differ."
  (cl-flet ((marked (text)
              (cl-loop for pos below (length text)
                       when (get-text-property pos 'face text)
                       concat (substring-no-properties text pos (1+ pos)))))
    (pcase-let ((`(,old . ,new) (cool-ai-diff-words "(setq foo 1)"
                                                    "(setq foobar 1 2)")))
      (should (equal (marked old) "foo"))
      (should (equal (marked new) "foobar 2")))
    (pcase-let ((`(,old . ,new) (cool-ai-diff-words "nothing" "is alike")))
      (should (equal (marked old) ""))
      (should (equal (marked new) "")))))

(ert-deftest cool-ai-display/step-hunks ()
  "A change shows where it is in the file before claude says so."
  (cool-ai-test-with nil
    (cool-ai-test-file "project/a.txt" "1\n2\n3\n4\n5\n6\n7\n8\n9\n")
    (should (equal (cool-ai-step-hunks
                    (cool-ai-display-test-step
                     "Edit" '( :file_path "a.txt" :old_string "8\n"
                               :new_string "eight\n")))
                   [( :oldStart 5 :oldLines 5 :newStart 5 :newLines 5
                      :lines [" 5" " 6" " 7" "-8" "+eight" " 9"])]))
    (should (equal (cool-ai-diff-count
                    (cool-ai-step-hunks
                     (cool-ai-display-test-step
                      "Write" '(:file_path "a.txt" :content "1\n2\nx\n"))))
                   '(1 . 7)))))

(ert-deftest cool-ai-display/harmless ()
  "Commands that only look are told from those that change something."
  (dolist (command '("ls" "ls -la /tmp" "git status" "git log --oneline"
                     "cat a | head -3" "grep -E 'a|b' x" "git branch"
                     "git branch -a"))
    (should (cool-ai-step--harmless-p command)))
  (dolist (command '("rm x" "ls > x" "ls; rm x" "ls && rm x" "ls $(rm x)"
                     "find . -delete" "ls | xargs rm" "ls\nrm x" "lsof"
                     "git push" "git branch -D x" "cat a | tee b"))
    (should-not (cool-ai-step--harmless-p command))))

(ert-deftest cool-ai-display/lisp-line ()
  "Code in Lisp shows what it does, not what is around that."
  (should (equal (cool-ai-step--lisp-line "(progn (foo)\n  (bar))")
                 "(foo) (bar)"))
  (should (equal (cool-ai-step--lisp-line "(+ 1\n   2)") "(+ 1 2)")))

(ert-deftest cool-ai-display/step-images ()
  "Where no pictures can be shown there are their names."
  (skip-unless (not (display-images-p)))
  (let ((step (cool-ai-display-test-step
               "Read" '(:file_path "/x/a.png") :output ""
               :result '(:type "image" :file (:base64 "iVBORw0KGgo=")))))
    (should (equal (cool-ai-display-test-line step) "Read /x/a.png picture"))
    (should (equal (cool-ai-display-test-body step) '("▣ a.png")))))

;;;; The thread

(defconst cool-ai-display-test-talk
  '(("hello"
     (fake-think "Let me **see** what this is.\n\nSecond.")
     (fake-say "Hello **you**:\n\n- one\n- two\n\n```elisp\n(foo)\n```\nDone.")
     (fake-use "Bash" '(:command "ls -la" :description "List it") "a\nb")
     (fake-use "Read" '(:file_path "a.el") "x" :data '(:file (:numLines 2)))
     (fake-use "Read" '(:file_path "b.el") "x" :data '(:file (:numLines 1)))
     (fake-use "Edit" '(:file_path "a.el" :old_string "a" :new_string "b\nc")
               "ok" :data '( :structuredPatch
                             [( :oldStart 1 :oldLines 1 :newStart 1 :newLines 2
                                :lines ["-a" "+b" "+c"])]))
     (fake-agent '( :description "Look around" :subagent_type "Explore"
                    :prompt "Find x")
                 (lambda ()
                   (fake-say "Looking.")
                   (fake-use "Grep" '(:pattern "x") "ok"
                             :data '( :mode "content" :content "a.el:1:x"
                                      :numLines 1)))
                 "Found **it**.")
     (fake-say "All done.")))
  "A conversation with all kinds of blocks.")

(defun cool-ai-display-test-thread (session)
  "Return the lines of the thread of SESSION, from the first message on."
  (cool-ai-thread-flush session)
  (let ((first (seq-find (lambda (block)
                           (not (eq (cool-ai-block-kind block) 'head)))
                         (cool-ai-thread-blocks session))))
    (mapcar (lambda (line)
              (replace-regexp-in-string "[0-9.]+s · [0-9.]+ tokens"
                                        "1s · tokens" line))
            (seq-drop-while #'string-empty-p
                            (cool-ai-test-lines
                             session (cool-ai-block-marker first)
                             (cool-ai-session-dock session))))))

(ert-deftest cool-ai-display/thread ()
  "A conversation is drawn with all that was said and done."
  (cool-ai-test-session session cool-ai-display-test-talk
    (let ((cool-ai-time-format "now"))
      (cool-ai-test-say session "hello `code`\n```sh\nls\n```\nbye @a.el")
      (cl-mapc
       (lambda (is should) (should (equal is should)))
       (cool-ai-display-test-thread session)
       `(" ┃ You copy  edit  rewind  fork  now"
         " ┃ hello `code`"
         " ┃  sh copy  open"
         " ┃  ls"
         " ┃ bye @a.el"
         " ┃ ▸ *scratch*:1"
         " │"
         " ○ Thought  Let me see what this is."
         " │"
         " │ Hello you:"
         " │"
         " │  • one"
         " │  • two"
         " │"
         " │  elisp copy  open  insert"
         " │  (foo)"
         " │"
         " │ Done."
         " │"
         " ● Run ls -la  List it 2 lines"
         " ● Look a.el, b.el 2 steps"
         " │"
         " ● Edit a.el +2 −1"
         " │ 1 − a"
         " │ 1 + b"
         " │ 2 + c"
         " │"
         " ● Explore Look around 1 step · 900 tokens"
         " │"
         " │ All done."
         ,(concat " └ 5 steps · a.el +2 −1 · 1s · tokens · $0.01 "
                  "review  copy  again"))))))

(ert-deftest cool-ai-display/thread-zoom ()
  "A session shows the talk, the steps too, or everything."
  (cool-ai-test-session session cool-ai-display-test-talk
    (cool-ai-test-say session "hello")
    (let ((usual (cool-ai-display-test-thread session)))
      (cl-flet ((shows (zoom)
                  (cool-ai-thread-zoom session zoom)
                  (let ((text (string-join (cool-ai-display-test-thread session)
                                           "\n")))
                    (mapcar (lambda (part) (and (string-search part text) t))
                            '("Hello you" "Run ls -la" " 2 + c" "Thought"
                              "Second." " │ a\n │ b" "  Read b.el"
                              " │  ● Search x" "a.el:1 x")))))
        (should (equal (shows 1) '(t nil nil nil nil nil nil nil nil)))
        (should (equal (shows 3) '(t t t t t t t t t)))
        (should (equal (shows 2) '(t t t t nil nil nil nil nil)))
        (should (equal (cool-ai-display-test-thread session) usual))))))

(ert-deftest cool-ai-display/thread-fold ()
  "A click on a line shows what is below it, and hides it again."
  (cool-ai-test-session session cool-ai-display-test-talk
    (cool-ai-test-say session "hello")
    (let ((usual (cool-ai-display-test-thread session)))
      (pcase-dolist (`(,button . ,part)
                     '(("ls -la" . " │ a\n │ b\n") ("Thought" . " │ Second.")
                       ("Look" . " ●   Read a.el")
                       ("Look around" . "● Search x")
                       ("▸ *scratch*" . "┃ Buffer: *scratch*")))
        (cl-flet ((shown ()
                    (string-search part (string-join
                                         (cool-ai-display-test-thread session)
                                         "\n"))))
          (should-not (shown))
          (cool-ai-test-button button)
          (should (shown))
          (cool-ai-test-button (string-replace "▸" "▾" button))
          (should-not (shown))))
      (should (equal (cool-ai-display-test-thread session) usual))
      ;; What is open at first can be closed.
      (cool-ai-test-button "Edit")
      (should-not (string-search "1 − a" (string-join
                                          (cool-ai-display-test-thread session)
                                          "\n"))))))

(ert-deftest cool-ai-display/thread-writing ()
  "An answer looks the same while it is written as when it is there."
  (cool-ai-test-session session nil
    (let* ((sample cool-ai-display-test-sample)
           (block (cool-ai-block-make :kind 'answer :data (list :text ""))))
      (cool-ai-thread-add session block)
      (dotimes (end (length sample))
        (cool-ai-block-put block :text (substring sample 0 (1+ end)))
        (cool-ai-thread-touch session block)
        (cool-ai-thread-flush session)
        ;; Only an empty line at the end may differ, as below a quote of
        ;; which there is no more than the ‘>’.
        (should (equal (string-trim (buffer-substring-no-properties
                                     (cool-ai-block-marker block)
                                     (cool-ai-session-dock session)))
                       (string-trim (substring-no-properties
                                     (cool-ai-thread--answer session block
                                                             0))))))
      (should (> (cool-ai-block-settled block) 100))
      ;; So it does when it is drawn anew as a whole.
      (let ((before (cool-ai-test-lines session)))
        (cool-ai-block-put block :done t)
        (cool-ai-thread-redraw session)
        (should (equal (cool-ai-test-lines session) before))))))

(ert-deftest cool-ai-display/thread-order ()
  "Blocks stay in their order, whichever of them grows or shows."
  (cool-ai-test-session session nil
    (let ((blocks (cl-loop for name in '("a" "b" "c" "d")
                           collect (cool-ai-thread-add
                                    session
                                    (cool-ai-block-make
                                     :kind 'answer
                                     :data (list :text "" :done t)))))
          (texts (make-vector 4 "")))
      ;; Always the same numbers, so that a failure can be seen again.
      (random "cool-ai")
      (dotimes (count 200)
        (let ((n (random 4)))
          (aset texts n (if (zerop (random 3)) "" (format "text %d" count)))
          (cool-ai-block-put (nth n blocks) :text (aref texts n))
          (cool-ai-thread-touch session (nth n blocks)))
        (when (zerop (random 2))
          (cool-ai-thread-flush session)
          (should (equal (seq-remove
                          (lambda (line) (member line '(" │" "")))
                          (cool-ai-test-lines
                           session (cool-ai-block-marker (car blocks))
                           (cool-ai-session-dock session)))
                         (cl-loop for text across texts
                                  unless (equal text "")
                                  collect (concat " │ " text))))))
      (random t))))

(ert-deftest cool-ai-display/thread-composer ()
  "What the user writes stays theirs while the rest is drawn."
  (cool-ai-test-session session nil
    (let ((note (cool-ai-thread-add
                 session (cool-ai-block-make :kind 'note
                                             :data (list :text "One")))))
      (cool-ai-thread-flush session)
      (buffer-enable-undo)
      (goto-char (point-max))
      (cool-ai-test-keys "a b c")
      (undo-boundary)
      (cool-ai-test-keys "SPC d e f")
      (undo-boundary)
      (backward-char 2)
      (set-mark (- (point-max) 5))
      (should (equal (cool-ai-dock-input session) "abc def"))
      (cool-ai-block-put note :text "One\nand\nmuch more")
      (cool-ai-thread-touch session note)
      (cool-ai-thread-touch session)
      (cool-ai-thread-flush session)
      (should (equal (cool-ai-dock-input session) "abc def"))
      (should (= (point) (- (point-max) 2)))
      (should (= (mark t) (- (point-max) 5)))
      (let ((last-command nil) (inhibit-message t))
        (undo-only)
        (should (equal (cool-ai-dock-input session) "abc"))
        (setq last-command 'undo)
        (undo-only)
        (should (equal (cool-ai-dock-input session) "")))
      (should (string-search "much more" (cool-ai-test-look))))))

(ert-deftest cool-ai-display/thread-type ()
  "The thread can’t be changed, and what is typed there is for the composer."
  (cool-ai-test-session session nil
    (cool-ai-thread-add session (cool-ai-block-make :kind 'note
                                                    :data (list :text "Note")))
    (cool-ai-thread-flush session)
    (let ((text (cool-ai-test-look)))
      (goto-char (point-min))
      (search-forward "No")
      (should-error (insert "x") :type 'text-read-only)
      (should-error (delete-region (point-min) (point-max))
                    :type 'text-read-only)
      (should (equal (cool-ai-test-look) text))
      (cool-ai-test-keys "h i")
      (should (equal (cool-ai-dock-input session) "hi"))
      (search-backward "Note")
      (let ((kill-ring '(" there")) (interprogram-paste-function nil))
        (cool-ai-test-keys "C-y"))
      (should (equal (cool-ai-dock-input session) "hi there")))))

(ert-deftest cool-ai-display/thread-cut ()
  "A part of the thread can go, and the rest is as it was."
  (cool-ai-test-session session cool-ai-display-test-talk
    (cool-ai-test-say session "hello")
    (let ((before (cool-ai-test-lines session))
          (steps (hash-table-count (cool-ai-session-steps session))))
      (cool-ai-test-say session "hello again")
      (should (length> (cool-ai-test-lines session) (length before)))
      (cool-ai-thread-cut session
                          (nth 1 (seq-filter
                                  (lambda (block)
                                    (eq (cool-ai-block-kind block) 'user))
                                  (cool-ai-thread-blocks session))))
      (should (equal (cool-ai-test-lines session) before))
      (should (= (hash-table-count (cool-ai-session-steps session)) steps)))))

(ert-deftest cool-ai-display/thread-remove ()
  "One block can go, and what is before and after it stays."
  (cool-ai-test-session session nil
    (cl-labels ((add (text &rest steps)
                  (cool-ai-thread-add
                   session (if steps (cool-ai-block-make :kind 'steps
                                                         :steps steps)
                             (cool-ai-block-make
                              :kind 'answer :data (list :text text :done t)))))
                (texts ()
                  (mapcar (lambda (block) (cool-ai-block-get block :text))
                          (cdr (cool-ai-thread-blocks session))))
                (remove (block)
                  (cool-ai-thread-flush session)
                  (cool-ai-thread-remove session block)
                  ;; It looks as if the block had never been there.
                  (let ((lines (cool-ai-test-lines session)))
                    (cool-ai-thread-redraw session)
                    (should (equal (cool-ai-test-lines session) lines)))))
      (let ((one (add "One")) (two (add "Two")) (three (add "Three"))
            (four (add "Four")))
        (remove two)
        (should (equal (texts) '("One" "Three" "Four")))
        (should-not (string-search "Two" (cool-ai-test-look session)))
        (should (eq (cool-ai-block-next one) three))
        (should (eq (cool-ai-block-prev three) one))
        (remove four)
        (should (eq (cool-ai-session-blocks session) three))
        (add "Five")
        (should (equal (texts) '("One" "Three" "Five")))
        (remove one)
        (should (equal (texts) '("Three" "Five")))
        ;; Its steps are gone too, also before it was drawn.
        (let ((step (cool-ai-step-make :id "s1" :name "Bash" :state 'done
                                       :input '(:command "ls"))))
          (let ((block (add nil step)))
            (puthash "s1" (cons step block) (cool-ai-session-steps session))
            (cool-ai-thread-remove session block))
          (should-not (gethash "s1" (cool-ai-session-steps session)))
          (should-not (string-search "Run ls" (cool-ai-test-look session)))
          (should (equal (texts) '("Three" "Five"))))))))

(ert-deftest cool-ai-display/thread-agent ()
  "While an agent works its last steps show, but no longer after that."
  (cool-ai-test-session session
      '(("go" (fake-agent '(:description "Work" :subagent_type "Explore")
                          (lambda ()
                            (dotimes (n 5)
                              (fake-use "Bash" (list :command (format "x%d" n))
                                        "ok"))
                            ;; It works for as long as this one waits.
                            (fake-use "Bash" '(:command "last") "ok" :ask t))
                          "Done.")))
    (cl-flet ((inner ()
                (seq-filter (lambda (line) (string-search "Run x" line))
                            (cool-ai-display-test-thread session))))
      (cool-ai-test-write session "go")
      (cool-ai-test-card session)
      (should (equal (inner) '(" │  ● Run x3 1 line" " │  ● Run x4 1 line")))
      (cool-ai-test-press session "Yes")
      (cool-ai-test-idle session)
      (should-not (inner))
      (cool-ai-test-button "Work")
      (should (length= (inner) 5)))))

(ert-deftest cool-ai-display/thread-windows ()
  "A window stays where the user reads, or follows the end."
  (cool-ai-test-session session nil
    (dotimes (n 60)
      (cool-ai-thread-add session
                          (cool-ai-block-make
                           :kind 'note
                           :data (list :text (format "Note %d" n)))))
    (cool-ai-thread-flush session)
    (cl-flet ((at () (save-excursion
                       (goto-char (window-point))
                       (buffer-substring-no-properties (point) (pos-eol)))))
      (goto-char (point-min))
      (search-forward "Note 20")
      (goto-char (match-beginning 0))
      (set-window-start nil (pos-bol))
      ;; Something above it grows, and more comes below.
      (let ((block (nth 3 (cool-ai-thread-blocks session))))
        (cool-ai-block-put block :text "One\nTwo\nThree\nFour")
        (cool-ai-thread-touch session block))
      (cool-ai-thread-add session (cool-ai-block-make
                                   :kind 'note :data (list :text "New")))
      (cool-ai-thread-flush session)
      (should (equal (at) "Note 20"))
      (should (= (window-start) (save-excursion (goto-char (window-point))
                                                (pos-bol))))
      ;; In the composer it goes along with the end.
      (goto-char (point-max))
      (cool-ai-thread-add session (cool-ai-block-make
                                   :kind 'note :data (list :text "Newer")))
      (cool-ai-thread-flush session)
      (should (= (window-point) (point-max))))))

(ert-deftest cool-ai-display/thread-turn ()
  "Where there isn’t room, what matters least is left out."
  (cool-ai-test-session session nil
    (let ((block (cool-ai-block-make
                  :kind 'turn
                  :data (list :steps 3 :files '("/x/a.el" "/x/b.el")
                              :added 10 :removed 2 :seconds 100 :tokens 1234
                              :cost 0.5))))
      (cl-flet ((line (width)
                  (setf (cool-ai-session-width session) width)
                  (car (split-string
                        (substring-no-properties
                         (cool-ai-thread--turn session block))
                        " review"))))
        (should (equal (line 120) (concat "3 steps · 2 files +10 −2 · 1m 40s · "
                                          "1.2k tokens · $0.50")))
        (should (equal (line 80)
                       "3 steps · 2 files +10 −2 · 1m 40s · 1.2k tokens"))
        (should (equal (line 30) "2 files +10 −2"))))))

(ert-deftest cool-ai-display/thread-width ()
  "Text is no wider than the user wants, but never wider than the window."
  (cool-ai-test-session session nil
    (let ((cool-ai-width 40))
      (cool-ai-thread-redraw session)
      (should (<= (cool-ai-session-width session) (window-width))))))

(provide 'cool-ai-display-tests)
;;; cool-ai-display-tests.el ends here
