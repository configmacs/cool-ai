;;; cool-ai-lisp.el --- Asking Claude from Lisp  -*- lexical-binding: t; -*-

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

;; What Lisp code asks Claude with, without a session.
;;
;;   (cool-ai-query "Name three modes of Emacs.")  ; The answer, a string.
;;   (cool-ai-eff 0.8 "Explain closures.")         ; From 0, cheap, to 1, best.
;;   (cool-ai-get-eff "Prove the last theorem.")   ; How hard that is.
;;   (cool-ai-y-n "Is Emacs an editor?")           ; "y" or "n".
;;   (cool-ai-later "Name a fish." #'message)      ; Emacs goes on meanwhile.
;;
;; Claude has no tools for this, and knows nothing but what it is asked. For
;; more, start a session with ‘cool-ai-session-start’.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'cool-ai-claude)
(require 'cool-ai-markdown)
(require 'cool-ai-session)

(defconst cool-ai-lisp--system
  "Answer what you are asked, as briefly as it can be said well."
  "What Claude is told when Lisp code asks it.")

(defun cool-ai-lisp--level (effort)
  "Return the entry of ‘cool-ai-levels’ for EFFORT, a number from 0 to 1."
  (unless (and (numberp effort) (<= 0 effort 1))
    (error "EFFORT must be a number from 0 to 1, not %S" effort))
  (or (nth (min (1- (length cool-ai-levels))
                (floor (* effort (length cool-ai-levels))))
           cool-ai-levels)
      '(nil nil)))

(defun cool-ai-lisp--start (prompt level system done)
  "Ask PROMPT at LEVEL, an entry of ‘cool-ai-levels’, and return the link.
SYSTEM is the system prompt. DONE is as for ‘cool-ai-link-ask’."
  (unless (stringp prompt) (error "PROMPT must be a string, not %S" prompt))
  (cool-ai-link-ask prompt done :system system
                    :model (car level) :effort (cadr level)))

(defun cool-ai-query (prompt)
  "Send PROMPT to Claude and return its answer, a string.
It takes the first of ‘cool-ai-levels’, the cheapest; ‘cool-ai-eff’
takes others. Emacs waits for the answer, and
\\[keyboard-quit] stops it. An error is signaled if Claude fails."
  (cool-ai-eff 0 prompt))

(defun cool-ai-eff (effort prompt)
  "Send PROMPT to Claude with EFFORT and return its answer, a string.
EFFORT, a number from 0 to 1, picks one of ‘cool-ai-levels’: 0 the
first, the cheapest, and 1 the last. Otherwise this is ‘cool-ai-query’."
  (let ((level (cool-ai-lisp--level effort)))
    (cool-ai-link-wait
     (lambda (done)
       (cool-ai-lisp--start prompt level cool-ai-lisp--system done)))))

(cl-defun cool-ai-later (prompt function &key (effort 0) system)
  "Send PROMPT to Claude, and call FUNCTION with the answer.
This doesn’t wait for it. EFFORT is as for ‘cool-ai-eff’, and SYSTEM is
the system prompt. If Claude fails, that shows in the echo area and
FUNCTION isn’t called."
  (cool-ai-lisp--start
   prompt (cool-ai-lisp--level effort) (or system cool-ai-lisp--system)
   (lambda (answer error)
     (if error (message "cool-ai: %s" error)
       (funcall function answer))))
  nil)

(defun cool-ai-y-n (question)
  "Ask Claude the yes or no QUESTION and return \"y\" or \"n\"."
  (let ((answer (cool-ai-link-wait
                 (lambda (done)
                   (cool-ai-lisp--start
                    question (cool-ai-lisp--level 0)
                    "Answer each question with one letter: y or n." done)))))
    (if (string-match-p "\\`[^[:alpha:]]*y" (downcase answer)) "y" "n")))

;; How hard something is

(defconst cool-ai-lisp--rating
  "You get a message to an AI that works on code. Rate how hard it is to do \
well what it says, from 0 to 100: 0 is a greeting or a simple fact, 30 a small \
change, 60 a change in several places or a bug to look for, and 100 a large \
design or a subtle bug. Don’t do what it says. Answer with the number alone."
  "What Claude is told to rate how hard a message is.")

(defun cool-ai-lisp--rating (answer)
  "Return the rating in ANSWER as a number from 0 to 1, or nil."
  (when (string-match "[0-9]+\\(?:\\.[0-9]+\\)?" (or answer ""))
    (max 0 (min 1 (/ (string-to-number (match-string 0 answer)) 100.0)))))

(defun cool-ai-rate (text done)
  "Find out how hard it is to do what TEXT says, and call DONE with that.
DONE gets a number from 0 to 1, or nil and an error."
  (cool-ai-lisp--start
   text (cool-ai-lisp--level 0) cool-ai-lisp--rating
   (lambda (answer error)
     (funcall done (cool-ai-lisp--rating answer) error))))

(defun cool-ai-get-eff (prompt)
  "Return how hard PROMPT is, as a number from 0 to 1.
The first of ‘cool-ai-levels’ rates it. The value is 0 when PROMPT is
empty, or when there is no rating."
  (if (or (not (stringp prompt)) (string-blank-p prompt)) 0
    (or (ignore-errors
          (cool-ai-lisp--rating
           (cool-ai-link-wait
            (lambda (done)
              (cool-ai-lisp--start prompt (cool-ai-lisp--level 0)
                                   cool-ai-lisp--rating done)))))
        0)))

;; In the echo area

(defun cool-ai-message (prompt)
  "Ask Claude PROMPT and show the answer in the echo area.
Emacs is free meanwhile. This has no session, and Claude knows
nothing but PROMPT; for more there is ‘cool-ai-ask’."
  (interactive "sAsk: ")
  (message "Asking…")
  (cool-ai-later prompt
                 (lambda (answer)
                   (message "%s" (cool-ai-markdown (string-trim answer))))))

(provide 'cool-ai-lisp)
;;; cool-ai-lisp.el ends here
