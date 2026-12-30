;;; cool-ai-markdown.el --- How answers are drawn  -*- lexical-binding: t; -*-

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

;; Markdown as text with faces, for the answers of Claude.
;;
;; ‘cool-ai-markdown’ turns a string of Markdown into a string that looks like
;; what it means: headings, lists, tables, quotes, code in the colors of its
;; mode, math in Unicode, links to pages and to places in files.
;;
;; ‘cool-ai-markdown-settled’ says how much of a text that still grows won’t
;; look different later. Only what comes after that is rendered again when there
;; is more, so a long answer costs no more per word than a short one.
;;
;; Everything stays plain text, so that what is copied reads well too.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'cool-ai-claude)
(require 'cool-ai-look)

;;;; Options

(defgroup cool-ai-markdown nil
  "How cool-ai shows Markdown."
  :group 'cool-ai)

(defcustom cool-ai-code-modes
  '(("elisp" . emacs-lisp-mode) ("emacs-lisp" . emacs-lisp-mode)
    ("lisp" . lisp-mode) ("cl" . lisp-mode) ("bash" . sh-mode)
    ("shell" . sh-mode) ("sh" . sh-mode) ("zsh" . sh-mode)
    ("fish" . sh-mode) ("console" . sh-mode) ("js" . js-mode)
    ("javascript" . js-mode) ("jsx" . js-mode) ("json" . js-mode)
    ("jsonc" . js-mode) ("ts" . js-mode) ("typescript" . js-mode)
    ("tsx" . js-mode) ("py" . python-mode) ("rb" . ruby-mode)
    ("c++" . c++-mode) ("cpp" . c++-mode) ("cc" . c++-mode)
    ("h" . c-mode) ("cs" . csharp-mode) ("rs" . rust-mode)
    ("golang" . go-mode) ("html" . html-mode) ("xml" . xml-mode)
    ("svg" . xml-mode) ("yml" . yaml-mode) ("tex" . latex-mode)
    ("latex" . latex-mode) ("make" . makefile-mode)
    ("makefile" . makefile-mode) ("dockerfile" . dockerfile-mode)
    ("patch" . diff-mode) ("md" . markdown-mode) ("ini" . conf-mode)
    ("toml" . conf-toml-mode) ("holyc" . holyc-mode) ("hc" . holyc-mode))
  "The major modes of the languages in blocks of code.
Each entry is (LANGUAGE . MODE). For others LANGUAGE-mode is used if
there is one."
  :type '(alist :key-type string :value-type symbol)
  :initialize #'custom-initialize-default
  :set #'cool-ai-look-set)

(defcustom cool-ai-table-width nil
  "How wide tables may be, in columns, or nil for as wide as the text."
  :type '(choice (const :tag "As wide as the text" nil) natnum)
  :initialize #'custom-initialize-default
  :set #'cool-ai-look-set)

(defface cool-ai-heading-1 '((t :inherit (bold cool-ai-accent) :height 1.35))
  "Face for headings of the first level.")

(defface cool-ai-heading-2 '((t :inherit (bold cool-ai-accent) :height 1.18))
  "Face for headings of the second level.")

(defface cool-ai-heading-3 '((t :inherit (bold cool-ai-accent)))
  "Face for headings of the third level and below.")

(defface cool-ai-code '((t :inherit font-lock-constant-face))
  "Face for code between the words.")

(defface cool-ai-link '((t :inherit link))
  "Face for links.")

(defface cool-ai-math '((t :inherit (italic font-lock-constant-face)))
  "Face for math.")

(defface cool-ai-mark '((t :inherit (bold font-lock-warning-face)))
  "Face for marked text.")

(defface cool-ai-table-head '((t :inherit bold))
  "Face for the first row of tables.")

;;;; Code

(defun cool-ai-code-mode (language)
  "Return the major mode for LANGUAGE, a name as on a block of code."
  (when (and language (not (string-empty-p language)))
    (let* ((name (downcase language))
           (known (cdr (assoc name cool-ai-code-modes)))
           (guess (intern-soft (concat name "-mode"))))
      (seq-find (lambda (mode)
                  (and mode (fboundp mode) (not (eq mode 'conf-mode))))
                (list known guess)
                (and (eq known 'conf-mode) 'conf-mode)))))

(defvar cool-ai--fontify-cache (make-hash-table :test #'equal)
  "Code that was fontified lately, by (MODE . CODE).")

(defun cool-ai-fontify (code mode)
  "Return CODE with the faces that MODE, a major mode, gives it."
  (if (or (null mode) (> (length code) 60000))
      code
    (or (gethash (cons mode code) cool-ai--fontify-cache)
        (let ((text
               (condition-case nil
                   (with-temp-buffer
                     (insert code)
                     (let ((inhibit-message t) (message-log-max nil))
                       ;; Only the colors of the mode, none of what the user
                       ;; hung on it.
                       (delay-mode-hooks (funcall mode))
                       (font-lock-ensure))
                     (cool-ai--only-faces (buffer-string)))
                 (error code))))
          (when (> (hash-table-count cool-ai--fontify-cache) 400)
            (clrhash cool-ai--fontify-cache))
          (puthash (cons mode code) text cool-ai--fontify-cache)
          text))))

(defun cool-ai--only-faces (string)
  "Return STRING with nothing but its faces."
  (let ((result (substring-no-properties string))
        (pos 0))
    (while pos
      (let ((next (next-single-property-change pos 'face string))
            (face (and (< pos (length string))
                       (get-text-property pos 'face string))))
        (when face
          (put-text-property pos (or next (length string)) 'face face result))
        (setq pos next)))
    result))

(defun cool-ai-file-mode (file)
  "Return the major mode for FILE by its name, or nil."
  (when file
    (let ((mode (assoc-default (file-name-nondirectory file) auto-mode-alist
                               #'string-match)))
      (and (symbolp mode) (fboundp mode)
           ;; Those that show something else than the text.
           (not (memq mode '( image-mode archive-mode tar-mode doc-view-mode
                              doc-view-mode-maybe org-mode)))
           mode))))

;;;; Math

(defconst cool-ai--math-symbols
  (let ((table (make-hash-table :test #'equal)))
    (cl-loop
     for (name symbol) on
     '( "alpha" "α" "beta" "β" "gamma" "γ" "delta" "δ" "epsilon" "ε"
        "varepsilon" "ε" "zeta" "ζ" "eta" "η" "theta" "θ" "iota" "ι" "kappa" "κ"
        "lambda" "λ" "mu" "μ" "nu" "ν" "xi" "ξ" "pi" "π" "rho" "ρ" "sigma" "σ"
        "tau" "τ" "upsilon" "υ" "phi" "φ" "varphi" "φ" "chi" "χ" "psi" "ψ"
        "omega" "ω" "Gamma" "Γ" "Delta" "Δ" "Theta" "Θ" "Lambda" "Λ" "Xi" "Ξ"
        "Pi" "Π" "Sigma" "Σ" "Phi" "Φ" "Psi" "Ψ" "Omega" "Ω" "times" "×"
        "cdot" "·" "div" "÷" "pm" "±" "mp" "∓" "leq" "≤" "le" "≤" "geq" "≥"
        "ge" "≥" "neq" "≠" "ne" "≠" "approx" "≈" "equiv" "≡" "sim" "∼"
        "propto" "∝" "infty" "∞" "partial" "∂" "nabla" "∇" "sum" "∑" "prod" "∏"
        "int" "∫" "oint" "∮" "sqrt" "√" "in" "∈" "notin" "∉" "ni" "∋"
        "subset" "⊂" "subseteq" "⊆" "supset" "⊃" "supseteq" "⊇" "cup" "∪"
        "cap" "∩" "emptyset" "∅" "forall" "∀" "exists" "∃" "neg" "¬"
        "lnot" "¬" "land" "∧" "wedge" "∧" "lor" "∨" "vee" "∨" "oplus" "⊕"
        "otimes" "⊗" "to" "→" "rightarrow" "→" "leftarrow" "←"
        "Rightarrow" "⇒" "Leftarrow" "⇐" "leftrightarrow" "↔" "iff" "⇔"
        "Leftrightarrow" "⇔" "implies" "⇒" "mapsto" "↦" "uparrow" "↑"
        "downarrow" "↓" "ldots" "…" "cdots" "⋯" "dots" "…" "langle" "⟨"
        "rangle" "⟩" "lfloor" "⌊" "rfloor" "⌋" "lceil" "⌈" "rceil" "⌉"
        "circ" "∘" "bullet" "•" "star" "⋆" "ast" "∗" "perp" "⊥"
        "parallel" "∥" "angle" "∠" "degree" "°" "ell" "ℓ" "hbar" "ℏ" "Re" "ℜ"
        "Im" "ℑ" "aleph" "ℵ" "quad" "  " "qquad" "    " "colon" ":" "mid" "|"
        "therefore" "∴" "because" "∵" "top" "⊤" "bot" "⊥" "models" "⊨"
        "vdash" "⊢" "ll" "≪" "gg" "≫" "prime" "′")
     by #'cddr do (puthash name symbol table))
    table)
  "Unicode for the commands of LaTeX.")

(defconst cool-ai--superscripts
  '((?0 . ?⁰) (?1 . ?¹) (?2 . ?²) (?3 . ?³) (?4 . ?⁴) (?5 . ?⁵) (?6 . ?⁶)
    (?7 . ?⁷) (?8 . ?⁸) (?9 . ?⁹) (?+ . ?⁺) (?- . ?⁻) (?= . ?⁼) (?\( . ?⁽)
    (?\) . ?⁾) (?n . ?ⁿ) (?i . ?ⁱ) (?a . ?ᵃ) (?b . ?ᵇ) (?c . ?ᶜ) (?d . ?ᵈ)
    (?e . ?ᵉ) (?f . ?ᶠ) (?g . ?ᵍ) (?h . ?ʰ) (?j . ?ʲ) (?k . ?ᵏ) (?l . ?ˡ)
    (?m . ?ᵐ) (?o . ?ᵒ) (?p . ?ᵖ) (?r . ?ʳ) (?s . ?ˢ) (?t . ?ᵗ) (?u . ?ᵘ)
    (?v . ?ᵛ) (?w . ?ʷ) (?x . ?ˣ) (?y . ?ʸ) (?z . ?ᶻ) (?T . ?ᵀ))
  "Characters that stand high.")

(defconst cool-ai--subscripts
  '((?0 . ?₀) (?1 . ?₁) (?2 . ?₂) (?3 . ?₃) (?4 . ?₄) (?5 . ?₅) (?6 . ?₆)
    (?7 . ?₇) (?8 . ?₈) (?9 . ?₉) (?+ . ?₊) (?- . ?₋) (?= . ?₌) (?\( . ?₍)
    (?\) . ?₎) (?a . ?ₐ) (?e . ?ₑ) (?h . ?ₕ) (?i . ?ᵢ) (?j . ?ⱼ) (?k . ?ₖ)
    (?l . ?ₗ) (?m . ?ₘ) (?n . ?ₙ) (?o . ?ₒ) (?p . ?ₚ) (?r . ?ᵣ) (?s . ?ₛ)
    (?t . ?ₜ) (?u . ?ᵤ) (?v . ?ᵥ) (?x . ?ₓ))
  "Characters that stand low.")

(defun cool-ai--math-script (text table mark)
  "Return TEXT in the characters of TABLE, or after MARK if it can’t be."
  (if (and (not (string-empty-p text))
           (cl-every (lambda (char) (assq char table)) text))
      (apply #'string (mapcar (lambda (char) (cdr (assq char table))) text))
    (if (= (length text) 1) (concat mark text) (format "%s(%s)" mark text))))

(defun cool-ai-math (tex)
  "Return TEX, math as in LaTeX, as text."
  (let ((case-fold-search nil)
        (text (string-trim tex)))
    (cl-flet ((all (regexp function)
                (let ((count 0))
                  (while (and (< (cl-incf count) 200)
                              (string-match regexp text))
                    (setq text (replace-match (save-match-data
                                                (funcall function))
                                              t t text))))))
      (all (rx "\\" (or "left" "right" "big" "Big" "bigg" "displaystyle"
                        "limits" "," ";" "!" ":")
               (? (any " ")))
           (lambda () ""))
      (all (rx "\\" (or "text" "mathrm" "mathbf" "mathit" "operatorname"
                        "mathcal" "mathbb" "boxed" "vec" "hat" "bar")
               "{" (group (* (not (any "{}")))) "}")
           (lambda () (match-string 1 text)))
      (all (rx "\\sqrt{" (group (* (not (any "{}")))) "}")
           (lambda () (format "√(%s)" (match-string 1 text))))
      (all (rx "\\" (? "d") "frac{" (group (* (not (any "{}")))) "}{"
               (group (* (not (any "{}")))) "}")
           (lambda ()
             (let ((top (match-string 1 text)) (low (match-string 2 text)))
               (cl-flet ((wrap (part) (if (string-match-p "\\`\\w+\\'" part)
                                          part (format "(%s)" part))))
                 (format "%s/%s" (wrap top) (wrap low))))))
      (all (rx "\\" (group (+ (any "a-zA-Z"))))
           (lambda ()
             (let ((name (match-string 1 text)))
               (or (gethash name cool-ai--math-symbols) name))))
      (all (rx "^" (or (: "{" (group (* (not (any "{}")))) "}")
                       (group (not (any "{ ")))))
           (lambda ()
             (let ((part (or (match-string 1 text) (match-string 2 text))))
               (cool-ai--math-script part cool-ai--superscripts "ˆ"))))
      (all (rx "_" (or (: "{" (group (* (not (any "{}")))) "}")
                       (group (not (any "{ ")))))
           (lambda ()
             (let ((part (or (match-string 1 text) (match-string 2 text))))
               (cool-ai--math-script part cool-ai--subscripts "ˍ"))))
      (string-trim (replace-regexp-in-string
                    "\\\\\\\\" "\n"
                    (replace-regexp-in-string "[{}&]" "" text) t t)))))

;;;; Links

(defun cool-ai-open-url (url)
  "Open URL in the browser, or in Emacs if it is a file."
  (if (string-match-p "\\`[a-z][a-z0-9+.-]+:" url)
      (browse-url url)
    (cool-ai-open-place url)))

(defun cool-ai-open-place (place &optional line column)
  "Show PLACE, a file name that may end in :LINE or :LINE:COLUMN.
LINE and COLUMN say more of where, if it doesn’t."
  (let ((file (substring-no-properties place)))
    (when (string-match
           "\\(?:#L\\|:\\)\\([0-9]+\\)\\(?:[-:]L?\\([0-9]+\\)\\)?\\'" file)
      (setq line (string-to-number (match-string 1 file))
            column (and (match-string 2 file)
                        (string-search ":" (substring file (match-end 1)))
                        (string-to-number (match-string 2 file)))
            file (substring file 0 (match-beginning 0))))
    (setq file (expand-file-name (string-remove-prefix "file://" file)))
    (unless (file-exists-p file)
      (user-error "There is no %s" (abbreviate-file-name file)))
    (select-window (display-buffer
                    (find-file-noselect file)
                    '((display-buffer-reuse-window
                       display-buffer-use-some-window
                       display-buffer-pop-up-window)
                      (inhibit-same-window . t))))
    (when line
      (widen)
      (goto-char (point-min))
      (forward-line (1- line))
      (when column (move-to-column (1- column)))
      (recenter)
      (cool-ai-flash (line-beginning-position) (line-beginning-position 2)))))

(defun cool-ai-flash (beg end)
  "Let the text from BEG to END light up for a moment."
  (let ((overlay (make-overlay beg end)))
    (overlay-put overlay 'face 'cool-ai-flash)
    (overlay-put overlay 'priority 100)
    (run-at-time 1.2 nil #'delete-overlay overlay)))

(defun cool-ai-file-text (file &optional line label)
  "Return FILE as text that shows it when clicked, at LINE if given.
LABEL is the text, by default the name of the file as seen from the
current directory."
  (let ((full (expand-file-name file)))
    (cool-ai-link-text (or label (cool-ai-file-label full))
                       (lambda () (cool-ai-open-place full line))
                       (concat (abbreviate-file-name full)
                               (and line (format ", line %d" line))))))

(defun cool-ai-file-label (file)
  "Return the shortest name for FILE that can be understood from here."
  (let* ((full (expand-file-name file))
         (here (file-name-as-directory (expand-file-name default-directory))))
    (unless (string-prefix-p here full)
      ;; Maybe a link leads here.
      (let ((true (cool-ai-true-name full)))
        (when (string-prefix-p here true) (setq full true))))
    (if (string-prefix-p here full)
        (substring full (length here))
      (abbreviate-file-name full))))

(defun cool-ai--place-p (text)
  "Return non-nil if TEXT reads like a file that exists, maybe with a line."
  (and (< 2 (length text) 300)
       (string-match (rx bos (group (+ (not (any " \t\n:*?\"<>|"))))
                         (? ":" (+ digit) (? (any ":-") (+ digit))) eos)
                     text)
       (let ((file (match-string 1 text)))
         (and (string-match-p "[./]" file)
              ;; Never ask another machine.
              (not (file-remote-p file))
              (not (string-prefix-p "//" file))
              (file-exists-p (expand-file-name file))))))

;;;; Words

(defconst cool-ai--inline-regexp
  (rx (or (: (group-n 1 (+ "`")))                                ; code
          (: "\\" (group-n 2 (any "!-/:-@[-`{-~")))              ; \*
          (: "$$" (group-n 3 (+? anychar)) "$$")
          (: "\\(" (group-n 4 (+? anychar)) "\\)")
          (: "$" (group-n 5 (not (any " \t\n$0-9"))
                          (?? (*? (not (any "\n$"))) (not (any " \t\n$"))))
             "$")
          (: (group-n 6 (? "!")) "["
             (group-n 7 (* (or (not (any "]["))
                               (: "[" (* (not (any "]["))) "]"))))
             "](" (group-n 8 (* (or (not (any "() \t\n"))
                                    (: "(" (* (not (any "()\n"))) ")"))))
             (? (+ blank) (any "\"'") (*? nonl) (any "\"'")) ")")
          (: "<" (group-n 17 (or "http" "https" "mailto") ":"
                          (+ (not (any "> \n")))) ">")
          (: "***" (group-n 10 (not (any " \t\n*")) (*? anychar)) "***")
          (: "**" (group-n 11 (not (any " \t\n*"))
                           (?? (*? anychar) (not (any " \t\n")))) "**")
          (: "__" (group-n 12 (not (any " \t\n_"))
                           (?? (*? anychar) (not (any " \t\n")))) "__")
          (: "~~" (group-n 13 (+? anychar)) "~~")
          (: "*" (group-n 14 (not (any " \t\n*"))
                          (?? (*? (not (any "*"))) (not (any " \t\n*")))) "*")
          (: "_" (group-n 15 (not (any " \t\n_"))
                          (?? (*? (not (any "_\n"))) (not (any " \t\n_")))) "_")
          (: "==" (group-n 16 (not (any " \t\n="))
                           (?? (*? (not (any "=\n"))) (not (any " \t\n="))))
             "==")
          (: "<" (group-n 9 (or "kbd" "b" "i" "u" "s" "em" "strong" "code"
                                "mark" "sub" "sup" "del" "small"))
             ">" (group-n 18 (*? (not (any "\n")))) "</" (backref 9) ">")
          (: (group-n 19 "<br" (* blank) (? "/") ">"))
          (: (group-n 20 (or "http://" "https://")
                      (+ (not (any " \t\n<>\"`|")))))))
  "What may stand between the words of Markdown.")

(defun cool-ai--letters-beside (text start end)
  "Return on how many sides START to END in TEXT has letters beside it."
  (cl-flet ((letter (at)
              (if (and (<= 0 at) (< at (length text))
                       (string-match-p "[[:alnum:]_]"
                                       (substring text at (1+ at))))
                  1 0)))
    (+ (letter (1- start)) (letter end))))

(defun cool-ai--only-text-p (text start end)
  "Return non-nil if START to END in TEXT only looks like Markdown.
That is what ‘cool-ai--inline-regexp’ just matched. Names of variables,
products and comparisons are more common there than their Markdown."
  (let ((letters (cool-ai--letters-beside text start end)))
    (cond ((or (match-beginning 11) (match-beginning 14)) (= letters 2))
          ((match-beginning 12)
           (or (> letters 0)
               ;; Python has such names, like __init__.
               (string-match-p "\\`[a-z0-9_]+\\'" (match-string 12 text))))
          ((or (match-beginning 5) (match-beginning 15) (match-beginning 16))
           (> letters 0)))))

(defun cool-ai--inline (text &optional face)
  "Return TEXT, a paragraph of Markdown, with what is in it made visible.
FACE is added to all of it."
  (let ((pos 0) (parts nil) (length (length text)))
    (cl-flet* ((add (string &rest faces)
                 (let ((string (copy-sequence string)))
                   (dolist (face faces)
                     (add-face-text-property 0 (length string) face t string))
                   (push string parts)))
               (nested (string &rest faces)
                 (let ((inner (cool-ai--inline string)))
                   (dolist (face faces)
                     (add-face-text-property 0 (length inner) face nil inner))
                   (push inner parts)))
               (group (n) (match-string n text)))
      (while (and (< pos length)
                  (string-match cool-ai--inline-regexp text pos))
        (let ((start (match-beginning 0)) (end (match-end 0)))
          (when (> start pos) (push (substring text pos start) parts))
          (cond
           ((save-match-data (cool-ai--only-text-p text start end))
            (setq end (1+ start))
            ;; Both of two marks, or the second would count for itself.
            (while (and (< end length) (eq (aref text start) (aref text end)))
              (cl-incf end))
            (add (substring text start end)))
           ((match-beginning 1)
            ;; As many marks close it as opened it.
            (let* ((marks (group 1))
                   (close (string-match
                           (concat "\\(?:[^`]\\|\\`\\)\\(" marks
                                   "\\)\\(?:[^`]\\|\\'\\)")
                           text end)))
              (if (null close)
                  (add marks)
                (let ((code (substring text end (match-beginning 1))))
                  (setq end (match-end 1))
                  (when (string-match-p "\\` .*[^ ].* \\'" code)
                    (setq code (substring code 1 -1)))
                  (push (cool-ai--code-text code) parts)))))
           ((match-beginning 2) (add (group 2)))
           ((or (match-beginning 3) (match-beginning 4) (match-beginning 5))
            (add (cool-ai-math (or (group 3) (group 4) (group 5)))
                 'cool-ai-math))
           ((match-beginning 7)
            (let ((label (group 7)) (url (group 8))
                  (image (equal (group 6) "!")))
              (push (cool-ai-link-text
                     (concat (and image "▣ ")
                             (cool-ai--inline (if (string-empty-p label) url
                                                label)))
                     (lambda () (cool-ai-open-url url)) url 'cool-ai-link)
                    parts)))
           ((or (match-beginning 17) (match-beginning 20))
            (let ((url (or (group 17) (group 20))))
              (unless (match-beginning 17)
                ;; The end of the sentence isn’t part of it.
                (let ((short (string-trim-right
                              url (if (string-search "(" url) "[].,;:!?'*_]+"
                                    "[])}.,;:!?'*_]+"))))
                  (setq end (- end (- (length url) (length short)))
                        url short)))
              (push (cool-ai-link-text url (lambda () (cool-ai-open-url url))
                                       url 'cool-ai-link)
                    parts)))
           ((match-beginning 10) (nested (group 10) 'bold 'italic))
           ((match-beginning 11)
            ;; Of three marks at the end, the first is for what is inside.
            (let ((more (and (< end length) (eq (aref text end) ?*))))
              (when more (cl-incf end))
              (nested (concat (group 11) (and more "*")) 'bold)))
           ((match-beginning 12) (nested (group 12) 'bold))
           ((match-beginning 13) (nested (group 13) '(:strike-through t)))
           ((match-beginning 14) (nested (group 14) 'italic))
           ((match-beginning 15) (nested (group 15) 'italic))
           ((match-beginning 16) (nested (group 16) 'cool-ai-mark))
           ((match-beginning 9)
            (let ((inside (group 18)))
              (pcase (group 9)
                ("kbd" (add inside 'cool-ai-key))
                ("code" (push (cool-ai--code-text inside) parts))
                ((or "b" "strong") (nested inside 'bold))
                ((or "i" "em") (nested inside 'italic))
                ("u" (nested inside 'underline))
                ((or "s" "del") (nested inside '(:strike-through t)))
                ("mark" (nested inside 'cool-ai-mark))
                ("sup" (add (cool-ai--math-script
                             inside cool-ai--superscripts "ˆ")))
                ("sub" (add (cool-ai--math-script
                             inside cool-ai--subscripts "ˍ")))
                (_ (nested inside 'cool-ai-dim)))))
           ((match-beginning 19) (push "\n" parts)))
          (setq pos (max end (1+ start)))))
      (when (< pos length) (push (substring text pos) parts)))
    (let ((result (apply #'concat (nreverse parts))))
      (when face (add-face-text-property 0 (length result) face t result))
      result)))

(defun cool-ai--code-text (code)
  "Return CODE from between the words, a link if it is a file here."
  (if (cool-ai--place-p code)
      (cool-ai-link-text code
                         (let ((directory default-directory))
                           (lambda ()
                             (let ((default-directory directory))
                               (cool-ai-open-place code))))
                         "Show this file" 'cool-ai-code)
    (propertize code 'face 'cool-ai-code)))

;;;; Blocks

(defun cool-ai--indented (text prefix &optional wrap)
  "Return TEXT with PREFIX before each line, and WRAP where lines go on.
WRAP is as wide as PREFIX by default. Both are only shown, they
aren’t part of the text."
  (let* ((wrap (or wrap (make-string (string-width prefix) ?\s)))
         (text (copy-sequence text))
         (pos 0) (first t))
    ;; What the lines had before stays to the right of it.
    (while (< pos (length text))
      (let* ((next (or (next-single-property-change pos 'line-prefix text)
                       (length text)))
             (line-end (or (string-search "\n" text pos) (1- (length text))))
             (end (min next (1+ line-end)))
             (inner (or (get-text-property pos 'line-prefix text) ""))
             (inner-wrap (or (get-text-property pos 'wrap-prefix text) "")))
        (add-text-properties
         pos end (list 'line-prefix (concat (if first prefix wrap) inner)
                       'wrap-prefix (concat wrap inner-wrap))
         text)
        (when (> end line-end) (setq first nil))
        (setq pos end)))
    text))

(defun cool-ai-code-block (code &optional language face)
  "Return CODE as a block, in the colors of LANGUAGE.
LANGUAGE is a name as on a block of Markdown, or a major mode. FACE
is that of the block, ‘cool-ai-code-block’ by default."
  (let* ((mode (if (symbolp language) language (cool-ai-code-mode language)))
         (text (concat (cool-ai-fontify (string-trim-right code "\n+") mode)
                       "\n"))
         (face (or face 'cool-ai-code-block)))
    (add-face-text-property 0 (length text) face t text)
    (add-text-properties
     0 (length text)
     (list 'cool-ai-code code 'cool-ai-mode mode
           'line-prefix (propertize " " 'face face)
           'wrap-prefix (propertize " " 'face face))
     text)
    text))

(declare-function cool-ai-insert-code "cool-ai-dock")

(defun cool-ai--fence (code language &optional own)
  "Return CODE from a fence that says LANGUAGE, with its buttons.
OWN is non-nil if the user wrote it."
  (let* ((name (if (or (null language) (string-empty-p language)) "text"
                 (car (split-string language "[ {,:]" t))))
         (label (propertize (or name "text") 'face 'cool-ai-dim))
         (mode (cool-ai-code-mode name))
         (buttons (concat
                   (cool-ai-link-text "copy" (lambda ()
                                               (kill-new code)
                                               (message "Copied"))
                                      "Copy this code" 'cool-ai-dim)
                   "  "
                   (cool-ai-link-text "open" (lambda ()
                                               (cool-ai-open-code code mode))
                                      "Open this code in a buffer" 'cool-ai-dim)
                   (unless own
                     (concat "  "
                             (cool-ai-link-text
                              "insert" (lambda () (cool-ai-insert-code code))
                              "Put this code where you were in the buffer \
before" 'cool-ai-dim)))
                   " "))
         (head (concat label (cool-ai-look-right buttons) "\n")))
    (add-face-text-property 0 (length head) 'cool-ai-code-block t head)
    (add-text-properties
     0 (length head)
     (list 'line-prefix (propertize " " 'face 'cool-ai-code-block)
           'cool-ai-skip t)
     head)
    (concat head (cool-ai-code-block code mode))))

(defun cool-ai-open-code (code mode)
  "Show CODE in a new buffer in MODE."
  (let ((buffer (generate-new-buffer "*cool-ai code*")))
    (with-current-buffer buffer
      (insert code)
      (goto-char (point-min))
      (when mode (funcall mode))
      (set-buffer-modified-p nil))
    (pop-to-buffer buffer)))

;; Tables

(defun cool-ai--table-cells (line)
  "Return the cells of LINE, a row of a table."
  (let ((cells nil) (cell "") (code nil) (escape nil))
    (dolist (char (string-to-list
                   (string-remove-prefix "|" (string-trim line))))
      (cond (escape (setq cell (concat cell (if (eq char ?|) "|"
                                              (string ?\\ char)))
                          escape nil))
            ((eq char ?\\) (setq escape t))
            ((and (eq char ?|) (not code)) (push cell cells) (setq cell ""))
            (t (when (eq char ?`) (setq code (not code)))
               (setq cell (concat cell (string char))))))
    (unless (string-blank-p cell) (push cell cells))
    (mapcar #'string-trim (nreverse cells))))

(defun cool-ai--fill-cell (text width)
  "Return TEXT as lines at most WIDTH wide, as strings."
  (if (<= (string-width text) width)
      (list text)
    (with-temp-buffer
      (insert text)
      (let ((fill-column width) (sentence-end-double-space nil))
        (fill-region (point-min) (point-max) nil t))
      (let ((lines nil))
        (dolist (line (split-string (buffer-string) "\n"))
          (while (> (string-width line) width)
            (let ((part (truncate-string-to-width line width)))
              (push part lines)
              (setq line (substring line (length part)))))
          (push line lines))
        (nreverse lines)))))

(defun cool-ai--table-widths (rows width)
  "Return how wide the columns of ROWS can be to fit in WIDTH."
  (let* ((count (apply #'max (mapcar #'length rows)))
         (wants (cl-loop for i below count collect
                         (apply #'max 1 (mapcar
                                         (lambda (row)
                                           (string-width (or (nth i row) "")))
                                         rows))))
         (room (max (* 4 count) (- width (* 3 (1- count))))))
    ;; The widest ones give way until all of them fit.
    (while (> (apply #'+ wants) room)
      (let ((widest (apply #'max wants)))
        (setf (nth (cl-position widest wants) wants)
              (max 4 (min (1- widest)
                          (- widest (/ (- (apply #'+ wants) room) count)))))))
    wants))

(defun cool-ai--table (lines width)
  "Return LINES, a table of Markdown, as a table at most WIDTH wide."
  (let* ((head (cool-ai--table-cells (car lines)))
         (aligns (mapcar (lambda (cell)
                           (cond ((string-match-p "\\`:-*:\\'" cell) 'center)
                                 ((string-suffix-p ":" cell) 'right)
                                 (t 'left)))
                         (cool-ai--table-cells (nth 1 lines))))
         (rows (mapcar (lambda (row) (mapcar #'cool-ai--inline row))
                       (cons head (mapcar #'cool-ai--table-cells
                                          (nthcdr 2 lines)))))
         (widths (cool-ai--table-widths rows width))
         (bar (propertize " │ " 'face 'cool-ai-faint))
         (line (lambda (cross)
                 (concat (propertize
                          (mapconcat (lambda (width) (make-string width ?─))
                                     widths cross)
                          'face 'cool-ai-faint)
                         "\n")))
         (first t)
         (tall nil)
         (parts nil))
    (setq tall (seq-some (lambda (row)
                           (cl-loop for cell in row for width in widths
                                    thereis (> (string-width cell) width)))
                         (cdr rows)))
    (dolist (row rows)
      (let* ((cells (cl-loop for width in widths for i from 0 collect
                             (cool-ai--fill-cell (or (nth i row) "") width)))
             (height (apply #'max (mapcar #'length cells))))
        (dotimes (n height)
          (push
           (concat
            (string-trim-right
             (cl-loop
              for cell in cells for width in widths for i from 0
              for text = (or (nth n cell) "")
              for gap = (- width (string-width text))
              for align = (nth i aligns)
              concat (if (> i 0) bar "")
              concat (pcase align
                       ('right (concat (make-string gap ?\s) text))
                       ('center (concat (make-string (/ gap 2) ?\s) text
                                        (make-string (- gap (/ gap 2)) ?\s)))
                       (_ (concat text (make-string gap ?\s))))))
            "\n")
           parts)
          (when first
            (add-face-text-property 0 (length (car parts)) 'cool-ai-table-head
                                    t (car parts))))
        (cond (first (push (funcall line "─┼─") parts))
              ((and tall (not (eq row (car (last rows)))))
               (push (funcall line "─┼─") parts)))
        (setq first nil)))
    (let ((text (apply #'concat (nreverse parts))))
      ;; Lines of a table never wrap, that would tear it apart.
      (add-text-properties 0 (length text) '(cool-ai-table t) text)
      text)))

;; Lines

(defconst cool-ai--fence-regexp
  "\\`\\( *\\)\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\(.*?\\)[ \t]*\\'"
  "A line that starts a block of code.")

(defconst cool-ai--item-regexp
  "\\`\\( *\\)\\([-*+]\\|[0-9]\\{1,9\\}[.)]\\)\\(?:[ \t]+\\(.*\\)\\)?\\'"
  "A line that starts an item of a list.")

(defconst cool-ai--rule-regexp
  (rx bos (** 0 3 " ")
      (or (>= 3 "*" (* " ")) (>= 3 "-" (* " ")) (>= 3 "_" (* " "))) eos)
  "A line that is a rule.")

(defconst cool-ai--math-regexp "\\` *\\(\\$\\$\\|\\\\\\[\\)"
  "A line that starts math on its own.")

(defun cool-ai--fence-end-p (line fence)
  "Return non-nil if LINE closes the block that FENCE opened."
  (string-match-p (format "\\` *%s\\{%d,\\}[ \t]*\\'"
                          (regexp-quote (substring fence 0 1)) (length fence))
                  line))

(defun cool-ai--table-start-p (lines)
  "Return non-nil if a table starts at the first of LINES."
  (and (string-search "|" (car lines))
       (cadr lines)
       (string-match-p "\\` *|? *:?-+:? *\\(?:| *:?-+:? *\\)*|? *\\'"
                       (cadr lines))
       (string-search "-" (cadr lines))
       (or (string-search "|" (cadr lines)) t)))

(defun cool-ai--starts-block-p (lines)
  "Return non-nil if the first of LINES can’t go on with a paragraph."
  (let ((line (car lines)))
    (or (string-blank-p line)
        (string-match-p cool-ai--fence-regexp line)
        (string-match-p "\\` \\{0,3\\}#\\{1,6\\}\\(?: \\|\\'\\)" line)
        (string-match-p "\\` \\{0,3\\}>" line)
        (string-match-p cool-ai--item-regexp line)
        (string-match-p cool-ai--rule-regexp line)
        (string-match-p cool-ai--math-regexp line)
        (cool-ai--table-start-p lines))))

(defun cool-ai--dedent (line columns)
  "Return LINE without its first spaces, at most COLUMNS of them."
  (let ((count 0))
    (while (and (< count columns) (< count (length line))
                (eq (aref line count) ?\s))
      (cl-incf count))
    (substring line count)))

(defun cool-ai--blocks (lines width)
  "Return LINES of Markdown as a list of strings, one for each block.
WIDTH is how many columns there are."
  (let ((blocks nil))
    (while lines
      (let ((line (car lines)))
        (cond
         ((string-blank-p line) (pop lines))
         ;; Code
         ((string-match cool-ai--fence-regexp line)
          (let ((indent (length (match-string 1 line)))
                (fence (match-string 2 line))
                (language (match-string 3 line))
                (code nil))
            (pop lines)
            (while (and lines (not (cool-ai--fence-end-p (car lines) fence)))
              (push (cool-ai--dedent (pop lines) indent) code))
            (pop lines)
            (push (cool-ai--fence (string-join (nreverse code) "\n") language)
                  blocks)))
         ;; Headings
         ((string-match "\\` \\{0,3\\}\\(#\\{1,6\\}\\)[ \t]+\\(.*?\\)[ \t#]*\\'"
                        line)
          (let ((level (length (match-string 1 line)))
                (text (match-string 2 line)))
            (pop lines)
            (push (propertize
                   (concat (cool-ai--inline
                            text (pcase level
                                   (1 'cool-ai-heading-1) (2 'cool-ai-heading-2)
                                   (_ 'cool-ai-heading-3)))
                           "\n")
                   'cool-ai-heading level)
                  blocks)))
         ;; Rules
         ((string-match-p cool-ai--rule-regexp line)
          (pop lines)
          (push (concat (cool-ai-look-rule) "\n") blocks))
         ;; Quotes
         ((string-match-p "\\` \\{0,3\\}>" line)
          (let ((inner nil))
            (while (and lines
                        (or (string-match "\\` \\{0,3\\}> ?\\(.*\\)\\'"
                                          (car lines))
                            (and inner
                                 (not (cool-ai--starts-block-p lines))
                                 (string-match "\\`\\(.*\\)\\'" (car lines)))))
              (push (match-string 1 (car lines)) inner)
              (pop lines))
            (push (cool-ai--quote (nreverse inner) width) blocks)))
         ;; Lists
         ((string-match-p cool-ai--item-regexp line)
          (let ((result (cool-ai--list lines width)))
            (push (car result) blocks)
            (setq lines (cdr result))))
         ;; Tables
         ((cool-ai--table-start-p lines)
          (let ((table nil))
            (while (and lines (string-search "|" (car lines)))
              (push (pop lines) table))
            (push (cool-ai--table (nreverse table) width) blocks)))
         ;; Math on its own
         ((string-match cool-ai--math-regexp line)
          (let* ((close (if (equal (match-string 1 line) "$$") "$$" "\\]"))
                 (text (substring line (match-end 0)))
                 (parts nil))
            (pop lines)
            (while (and lines (not (string-search close text)))
              (push text parts)
              (setq text (pop lines)))
            (push (car (split-string text (regexp-quote close))) parts)
            (push (cool-ai--indented
                   (concat (propertize
                            (cool-ai-math (string-join (nreverse parts) "\n"))
                            'face 'cool-ai-math)
                           "\n")
                   "    ")
                  blocks)))
         ;; Comments of HTML
         ((string-prefix-p "<!--" line)
          (while (and lines (not (string-search "-->" (car lines))))
            (pop lines))
          (pop lines))
         ((string-match-p
           (rx bos (* " ") "<" (? "/")
               (or "details" "summary" "div" "p" "center" "span")
               (* (not ">")) ">" (* " ") eos)
           line)
          (pop lines))
         ;; Paragraphs
         (t
          (let ((text (list (string-trim-left (pop lines)))))
            (while (and lines (not (cool-ai--starts-block-p lines)))
              ;; Two spaces or a backslash at the end keep the line.
              (let ((line (car text)))
                (setcar text (string-trim-right line " +\\|\\\\"))
                (push (if (string-match-p "\\(?:  \\|\\\\\\)\\'" line) "\n" " ")
                      text))
              (push (string-trim-left (pop lines)) text))
            (push (concat (cool-ai--inline
                           (string-trim (apply #'concat (nreverse text))))
                          "\n")
                  blocks))))))
    (nreverse blocks)))

(defconst cool-ai--notes
  '(("NOTE" "Note" cool-ai-accent) ("TIP" "Tip" cool-ai-good)
    ("IMPORTANT" "Important" cool-ai-accent) ("WARNING" "Warning" cool-ai-warn)
    ("CAUTION" "Caution" cool-ai-bad))
  "The kinds of quotes that are notes: (NAME LABEL FACE).")

(defun cool-ai--quote (lines width)
  "Return LINES as a quote that fits in WIDTH."
  (let* ((note (and (string-match "\\`\\[!\\([A-Z]+\\)\\]" (or (car lines) ""))
                    (assoc (match-string 1 (car lines)) cool-ai--notes)))
         (face (or (nth 2 note) 'cool-ai-faint))
         (text (cool-ai--join (cool-ai--blocks (if note (cdr lines) lines)
                                               (- width 2)))))
    (unless note
      (add-face-text-property 0 (length text) 'cool-ai-dim t text))
    (when note
      (setq text (concat (propertize (nth 1 note) 'face (list 'bold face)) "\n"
                         text)))
    (cool-ai--indented text (cool-ai-look-prefix face)
                       (cool-ai-look-prefix face))))

(defun cool-ai--list (lines width)
  "Return the list at the start of LINES as text, and the lines after it.
WIDTH is how many columns there are."
  (let* ((base (progn (string-match cool-ai--item-regexp (car lines))
                      (length (match-string 1 (car lines)))))
         (loose nil) (items nil) (blank nil) (done nil))
    (while (and lines (not done))
      (let ((line (car lines)))
        (cond
         ((string-blank-p line) (pop lines) (setq blank t))
         ((and (string-match cool-ai--item-regexp line)
               (<= (length (match-string 1 line)) (1+ base))
               (not (string-match-p cool-ai--rule-regexp line)))
          (when (and blank items) (setq loose t))
          (setq blank nil)
          (let* ((mark (match-string 2 line))
                 (first (or (match-string 3 line) ""))
                 ;; What belongs to an item is further in than its mark.
                 (inner-indent (+ (length (match-string 1 line))
                                  (length mark) 1))
                 (inner (list first)))
            (pop lines)
            (while (and lines
                        (let ((next (car lines)))
                          (cond
                           ((string-blank-p next)
                            (let ((after (seq-find
                                          (lambda (line)
                                            (not (string-blank-p line)))
                                          lines)))
                              (and after
                                   (string-match-p
                                    (format "\\` \\{%d\\}" (+ base 2)) after))))
                           ((string-match-p
                             (format "\\` \\{%d\\}" (+ base 2)) next))
                           (t (not (cool-ai--starts-block-p lines))))))
              (push (cool-ai--dedent (pop lines) inner-indent) inner))
            (push (cool-ai--item mark (nreverse inner) width) items)))
         (t (setq done t)))))
    (cons (string-join (nreverse items) (if loose "\n" "")) lines)))

(defun cool-ai--item (mark lines width)
  "Return LINES as an item of a list that starts with MARK."
  (let* ((first (car lines))
         (task (and (string-match "\\`\\[\\([ xX-]\\)\\]\\(?:[ \t]+\\|\\'\\)"
                                  first)
                    (prog1 (match-string 1 first)
                      (setq lines (cons (substring first (match-end 0))
                                        (cdr lines))))))
         (bullet (cond ((null task)
                        (propertize (if (string-match-p "[0-9]" mark) mark "•")
                                    'face 'cool-ai-accent))
                       ((equal task " ") (propertize "○" 'face 'cool-ai-dim))
                       ((equal task "-") (propertize "◐" 'face 'cool-ai-warn))
                       (t (propertize "✓" 'face 'cool-ai-good))))
         (indent (+ 2 (string-width bullet)))
         (text (cool-ai--join (cool-ai--blocks lines (- width indent)) t))
         (text (if (string-empty-p text) "\n" text))
         (gap (make-string indent ?\s)))
    ;; The mark is real text, so that a copy of the list is one too.
    (setq text (concat bullet " " text))
    (when (member task '("x" "X"))
      (add-face-text-property 0 (length text) 'cool-ai-dim t text))
    (let ((end (or (string-search "\n" text) (length text))))
      (concat (cool-ai--indented (substring text 0 end) " " gap)
              (cool-ai--indented (substring text end) gap gap)))))

(defun cool-ai--join (blocks &optional tight)
  "Return BLOCKS as one string, with empty lines between them.
TIGHT is non-nil to have none before a list."
  (let ((text ""))
    (while blocks
      (setq text (concat text
                         (and (not (string-empty-p text)) (not tight) "\n")
                         (pop blocks))))
    text))

;;;; All of it

(defun cool-ai-markdown (text &optional width)
  "Return TEXT, which is Markdown, as text that looks like it means.
WIDTH is how many columns there are for tables, 80 by default. Names
of files are links if they exist in ‘default-directory’."
  (if (string-blank-p text) ""
    (cool-ai--join
     (cool-ai--blocks (split-string (string-replace "\t" "    " text) "\n")
                      (or cool-ai-table-width width 80)))))

(defun cool-ai-markdown-settled (text &optional start)
  "Return where in TEXT the part ends that won’t look different later.
TEXT still grows. That is after the last empty line that is in no
block of code, no math and no list. START is where to start to look, a
value this returned before."
  (let ((pos (or start 0)) (settled (or start 0)) (fence nil) (math nil)
        (list nil) (length (length text)))
    (while (< pos length)
      (let* ((end (string-search "\n" text pos))
             (line (substring text pos end)))
        (cond
         ((null end))                   ; Not whole yet.
         (fence (when (cool-ai--fence-end-p line fence)
                  (setq fence nil)
                  (unless list (setq settled (1+ end)))))
         (math (when (string-search math line)
                 (setq math nil)
                 (unless list (setq settled (1+ end)))))
         ((string-match cool-ai--fence-regexp line)
          (setq fence (match-string 2 line)))
         ((string-match cool-ai--math-regexp line)
          (let ((close (if (equal (match-string 1 line) "$$") "$$" "\\]")))
            (unless (string-search close line (match-end 0))
              (setq math close))))
         ((string-blank-p line)
          (unless list (setq settled (1+ end))))
         ((string-match-p cool-ai--item-regexp line) (setq list t))
         ((and list (string-match-p "\\`[^ ]" line))
          ;; The list ended with the empty line before this one.
          (when (string-match-p "\n[ \t]*\n\\'" (substring text 0 pos))
            (setq list nil settled pos))))
        (setq pos (if end (1+ end) length))))
    settled))

(provide 'cool-ai-markdown)
;;; cool-ai-markdown.el ends here
