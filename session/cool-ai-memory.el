;;; cool-ai-memory.el --- What Claude keeps in mind  -*- lexical-binding: t; -*-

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

;; What Claude keeps in mind, and what Emacs keeps for it.
;;
;; A model remembers nothing. With each step it reads the whole conversation
;; again: from a cache, for a tenth of the price, as long as that is warm, and
;; at the full price after a break. So a long conversation is what most tokens
;; are spent on. But most of what was said and read in it isn’t needed again,
;; and what is needed can be looked up.
;;
;; - ‘cool-ai-memory’ is how much Claude carries along. Beyond that it sums up
;;   the older part.
;; - After a break it goes on with the gist, which Emacs makes from the
;;   transcript, without a model: ‘cool-ai-memory-gist’.
;; - The tool ‘history’ finds everything word for word, in this conversation
;;   or in all of the directory: ‘cool-ai-memory-history’.
;;
;; The transcripts are the files that claude itself writes, one line of JSON
;; for each entry. ‘cool-ai-transcript-read’ returns those of a conversation.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cool-ai-claude)
(require 'cool-ai-look)
(require 'cool-ai-emacs)
(require 'cool-ai-steps)
(require 'cool-ai-thread)

(declare-function cool-ai-session-with-id "cool-ai-session")

(defcustom cool-ai-memory 100000
  "How many tokens of a conversation Claude keeps in mind.
It reads all of them again with each step, so this is what most
tokens are spent on. When there are more, Claude sums up the older
part. Nothing is lost by that, as it can look up everything in Emacs.
It can’t be less than 80000. With nil it keeps as many as the model
can hold."
  :type '(choice (const :tag "As many as there is room for" nil) natnum)
  :group 'cool-ai)

(defcustom cool-ai-gist t
  "If non-nil, Claude goes on with the gist of a conversation after a break.
What it read before is kept in a cache for some time, an hour with a
plan. After that it would have to read the whole conversation again at
the full price. So instead it gets the gist, which Emacs makes, and it
looks up the rest when it needs it. A sign below the conversation
shows when that is so, and a click on it changes it. See also
‘cool-ai-gist-from’ and the command ‘cool-ai-gist’."
  :type 'boolean
  :group 'cool-ai)

(defcustom cool-ai-gist-from 25000
  "How many tokens a conversation has at least to go on with its gist.
Some 15000 of them are what Claude always knows."
  :type 'natnum
  :group 'cool-ai)

(defcustom cool-ai-gist-size 4000
  "About how many tokens the gist of a conversation has at most."
  :type 'natnum
  :group 'cool-ai)

(defcustom cool-ai-output-limit 16000
  "How many characters of the output of a command Claude reads at most.
Of longer output it gets the start, and a file with all of it. With
nil that is up to claude."
  :type '(choice (const :tag "What claude does" nil) natnum)
  :group 'cool-ai)

(defun cool-ai-memory-environment ()
  "Return the variables that tell claude how much to keep in mind."
  (seq-remove
   (lambda (variable)
     (let ((name (car (split-string variable "="))))
       (or (getenv name)
           (seq-some (lambda (own) (string-prefix-p (concat name "=") own))
                     cool-ai-environment))))
   (delq nil
         (list
          (when cool-ai-memory
            ;; It starts 20000 before that.
            (format "CLAUDE_CODE_AUTO_COMPACT_WINDOW=%d"
                    (max 100000 (+ cool-ai-memory 20000))))
          (when cool-ai-output-limit
            (format "BASH_MAX_OUTPUT_LENGTH=%d" cool-ai-output-limit))))))

;;;; Transcripts

(defun cool-ai-transcript--folder (path)
  "Return what claude calls the folder for what is said in PATH.
All but letters and digits is a dash in it. One that would be too long
is cut, and ends in a number made of all of PATH."
  (let* ((codes (cl-loop for (high low)
                         on (append (encode-coding-string path 'utf-16be) nil)
                         by #'cddr collect (+ (* 256 high) low)))
         (name (concat (mapcar (lambda (code)
                                 (if (or (<= ?a code ?z) (<= ?A code ?Z)
                                         (<= ?0 code ?9))
                                     code ?-))
                               codes))))
    (if (length< name 201) name
      (let ((number 0) (digits nil))
        (dolist (code codes)
          (setq number (logand (+ (* 31 number) code) #xffffffff)))
        ;; It is one with 32 bits and a sign, but the sign is left out.
        (setq number (min number (- #x100000000 number)))
        (while (> number 0)
          (push (aref "0123456789abcdefghijklmnopqrstuvwxyz" (% number 36))
                digits)
          (setq number (/ number 36)))
        (concat (substring name 0 200) "-" (or digits "0"))))))

(defun cool-ai-transcript-directory (directory)
  "Return where claude keeps the conversations of DIRECTORY."
  (expand-file-name
   (concat "projects/"
           (cool-ai-transcript--folder
            (file-truename (directory-file-name (expand-file-name directory))))
           "/")
   (cool-ai-config-directory)))

(defvar cool-ai-transcript--from (make-hash-table :test #'equal)
  "The id of the conversation that one went on from, by its file.")

(defun cool-ai-transcript-from (file)
  "Return the id of the one that the conversation in FILE went on from.
That is with its gist. Return nil if it began by itself."
  (let ((known (gethash file cool-ai-transcript--from 'unknown)))
    (if (not (eq known 'unknown)) known
      (let* ((text (cool-ai-transcript--part file 65536 nil))
             (from (and (string-match ":\"<conversation-so-far from=\
\\\\\"\\([-0-9a-f]+\\)" text)
                        (match-string 1 text))))
        ;; It says so in the first message, or never.
        (when (or from (string-search "\"type\":\"assistant\"" text))
          (puthash file from cool-ai-transcript--from))
        from))))

(defun cool-ai-transcripts (directory)
  "Return the files of the conversations of DIRECTORY, the newest first.
Each is (FILE TIME SIZE). Those that are open now aren’t among them,
nor those where nothing was said, or which went on with their gist."
  (let* ((folder (cool-ai-transcript-directory directory))
         (all (when (file-directory-p folder)
                (sort (cl-loop
                       for (name . attributes)
                       in (directory-files-and-attributes folder t
                                                          "\\.jsonl\\'")
                       for size = (file-attribute-size attributes)
                       when (> size 300)
                       collect (list name
                                     (float-time
                                      (file-attribute-modification-time
                                       attributes))
                                     size))
                      :key #'cadr :reverse t)))
         (before nil))
    ;; One that was gone back to is newer than what went on from it.
    (cl-loop for (file) in all
             for id = (file-name-base file)
             for from = (cool-ai-transcript-from file)
             unless (or (member id before) (cool-ai-session-with-id id))
             collect (assoc file all)
             when from do (push from before))))

(defun cool-ai-session-last-id (directory)
  "Return the id of the last conversation in DIRECTORY, or nil."
  (when-let* ((entry (car (cool-ai-transcripts directory))))
    (file-name-base (car entry))))

(defun cool-ai-transcript-file (id directory)
  "Return the file with the conversation ID of DIRECTORY, or nil."
  (let ((file (expand-file-name (concat id ".jsonl")
                                (cool-ai-transcript-directory directory))))
    (if (file-readable-p file) file
      (car (file-expand-wildcards
            (expand-file-name (concat "projects/*/" id ".jsonl")
                              (cool-ai-config-directory)))))))

(defun cool-ai-transcript-read (file)
  "Return the entries in FILE, the ones that lead to its end, in order."
  (let ((by-id (make-hash-table :test #'equal))
        (way (make-hash-table :test #'equal))
        (answers (make-hash-table :test #'equal))
        (calls (make-hash-table :test #'equal))
        (entries nil) (last nil)
        ;; There may be a lot in there. It is all in use until this is done.
        (gc-cons-threshold (max gc-cons-threshold (* 512 1024 1024))))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'binary)) (insert-file-contents file))
      (goto-char (point-min))
      (while (not (eobp))
        (let ((entry (cool-ai-json-decode
                      (buffer-substring (point) (line-end-position)))))
          (when (and entry (cool-ai-get entry :uuid)
                     (not (cool-ai-get entry :isSidechain)))
            (puthash (cool-ai-get entry :uuid) entry by-id)
            (when (member (plist-get entry :type)
                          '("user" "assistant" "attachment" "system"))
              (push entry entries)
              (setq last entry))))
        (forward-line 1)))
    ;; Each one says which one came before it. What was gone back from isn’t
    ;; on that way.
    (while (and last (not (gethash (cool-ai-get last :uuid) way)))
      (puthash (cool-ai-get last :uuid) t way)
      (when (equal (plist-get last :type) "assistant")
        (puthash (cool-ai-get last :message :id) t answers))
      (setq last (gethash (or (cool-ai-get last :parentUuid)
                              (cool-ai-get last :logicalParentUuid))
                          by-id)))
    ;; Of the steps that ran at the same time only one is on it. The others
    ;; are parts of the same answer.
    (seq-filter
     (lambda (entry)
       (let ((on (gethash (cool-ai-get entry :uuid) way)))
         (pcase (plist-get entry :type)
           ("assistant"
            (when (or on (gethash (cool-ai-get entry :message :id) answers))
              (seq-doseq (part (cool-ai-get entry :message :content))
                (when-let* ((id (cool-ai-get part :id))) (puthash id t calls)))
              t))
           ("user"
            (or on (gethash (cool-ai-get entry :message :content 0 :tool_use_id)
                            calls)))
           (_ on))))
     (nreverse entries))))

(defun cool-ai-transcript--part (file size from-end)
  "Return SIZE bytes of FILE as text, from its start or, FROM-END, its end.
That is an empty string if the file is gone."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let* ((coding-system-for-read 'binary)
           (all (or (file-attribute-size (file-attributes file)) 0))
           (start (if from-end (max 0 (- all size)) 0)))
      (when (file-readable-p file)
        (insert-file-contents file nil start (min all (+ start size)))))
    (buffer-string)))

(defun cool-ai-transcript-place (file)
  "Return the directory that the conversation in FILE is in, or nil."
  (let ((folder (file-name-nondirectory
                 (directory-file-name (file-name-directory file))))
        (first nil) (last nil) (place nil))
    ;; What was said first comes before it, and may be long. One that went on
    ;; elsewhere names more than one, but its folder is that of the right one.
    (dolist (size '(20000 50000000))
      (unless place
        (let ((text (cool-ai-transcript--part file size nil)) (pos 0))
          (while (and (not place)
                      (string-match
                       "\"cwd\":\\(\"\\(?:[^\"\\]\\|\\\\.\\)*\"\\)"
                       text pos))
            (setq pos (match-end 0))
            (let ((name (match-string 1 text)))
              (unless (equal name last)
                (setq last name name (cool-ai-json-decode name))
                (unless first (setq first name))
                (when (equal (cool-ai-transcript--folder name) folder)
                  (setq place name))))))))
    (when-let* ((place (or place first))) (file-name-as-directory place))))

(defun cool-ai-transcript--string ()
  "Return the JSON string around point as (START . END), or nil."
  (let ((escaped (lambda (pos)
                   (save-excursion
                     (goto-char pos)
                     (cl-oddp (- (skip-chars-backward "\\\\"))))))
        (here (point)) (start nil) (end nil))
    (while (and (setq start (search-backward "\"" (line-beginning-position) t))
                (funcall escaped start)))
    (goto-char here)
    (while (and (setq end (search-forward "\"" (line-end-position) t))
                (funcall escaped (1- end))))
    (goto-char here)
    (when (and start end) (cons (1+ start) (1- end)))))

(defun cool-ai-transcript--said-by (start pos)
  "Return who said what is at POS in the string at START.
That is user, assistant, or nil if nobody did, but it is from a step
or something that went along."
  (save-excursion
    (goto-char pos)
    (unless (re-search-backward "<\\(?:emacs-context\\|system-reminder\\)"
                                start t)
      (goto-char (1- start))
      (let ((bound (line-beginning-position)))
        (cond ((looking-back "\"role\":\"user\",\"content\":" bound) 'user)
              ((looking-back "\"text\":" bound)
               (let ((here (point)))
                 (when (re-search-backward
                        "\"role\":\"\\(user\\|assistant\\)\"" bound t)
                   (let ((who (intern (match-string 1))))
                     (unless (search-forward "\"tool_result\"" here t)
                       who))))))))))

(defun cool-ai-transcript-find (file text)
  "Return the place in the conversation in FILE where TEXT was said.
That is (WHO BEFORE MATCH AFTER), or nil if it isn’t there. WHO is
user, assistant or nil if it is only in something Claude saw. BEFORE
and AFTER are what is around MATCH, a line at most."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (when (file-readable-p file)
      (insert-file-contents-literally file nil 0 50000000))
    (let ((case-fold-search t) (count 0) (found nil) (best nil)
          (needle (substring (cool-ai-json-encode text) 1 -1)))
      (while (and (null best) (< count 80) (search-forward needle nil t))
        (cl-incf count)
        (let ((beg (match-beginning 0)) (end (match-end 0)))
          (goto-char beg)
          (when-let* ((bounds (cool-ai-transcript--string)))
            (let* ((who (cool-ai-transcript--said-by (car bounds) beg))
                   (from (max (car bounds) (- beg 160)))
                   (to (min (cdr bounds) (+ end 400)))
                   (place (list who (buffer-substring from beg)
                                (buffer-substring beg end)
                                (buffer-substring end to))))
              (if who (setq best place) (unless found (setq found place)))))
          (goto-char end)))
      (when-let* ((place (or best found)))
        (cons (car place) (mapcar #'cool-ai-transcript--plain (cdr place)))))))

(defun cool-ai-transcript--plain (part)
  "Return PART, bytes out of a JSON string, as text on one line."
  (replace-regexp-in-string
   "[ \t\n]+" " "
   (replace-regexp-in-string
    "\\\\\\(u....\\|.\\|\\'\\)"
    (lambda (code)
      (pcase (and (length> code 1) (aref code 1))
        ((or ?\" ?\\ ?/) (substring code 1))
        (?u (string (string-to-number (substring code 2) 16)))
        (_ " ")))
    ;; Without characters that were cut through at the ends.
    (replace-regexp-in-string "[\x3fff80-\x3fffff]" ""
                              (decode-coding-string part 'utf-8))
    t t)))

(defun cool-ai-transcript-title (file)
  "Return the title of the conversation in FILE, or nil."
  (let ((title nil))
    (dolist (part (list (cool-ai-transcript--part file 65536 nil)
                        (cool-ai-transcript--part file 65536 t)))
      (let ((pos 0))
        ;; The last one counts, and one of the user more than any other.
        (while (string-match "^{[^\n]*\"\\(customTitle\\|aiTitle\\|summary\\)\"\
[^\n]*}$"
                             part pos)
          (setq pos (match-end 0))
          (when-let* ((entry (cool-ai-json-decode (match-string 0 part)))
                      (found (or (cool-ai-get entry :customTitle)
                                 (cool-ai-get entry :aiTitle)
                                 (and (equal (plist-get entry :type) "summary")
                                      (cool-ai-get entry :summary))))
                      ((stringp found)))
            (unless (and (cool-ai-get entry :aiTitle) (consp title))
              (setq title (if (cool-ai-get entry :customTitle) (list found)
                            found)))))))
    (if (consp title) (car title) title)))

(defun cool-ai-transcript-first (file)
  "Return what the user said first in the conversation in FILE, or nil."
  (let ((pos 0) (found nil) (command nil)
        (text (cool-ai-transcript--part file 65536 nil)))
    (while (and (null found)
                (string-match "^{[^\n]*\"type\":\"user\"[^\n]*}$" text pos))
      (setq pos (match-end 0))
      (when-let* ((entry (cool-ai-json-decode (match-string 0 text)))
                  (said (cool-ai-transcript-message entry))
                  (words (cool-ai-one-line (plist-get said :text) 90))
                  ((not (string-empty-p words))))
        (pcase (plist-get said :kind)
          ('message (setq found words))
          ('command (unless (or command (equal words "/clear"))
                      (setq command words))))))
    (or found command)))

;;;; What the user said

(defun cool-ai-transcript--element (name text)
  "Return where the element NAME is in TEXT, as (START END CONTENT).
START and END are around all of it."
  (when-let* ((start (string-match (format "<%s\\(?: [^>\n]*\\)?>" name) text))
              (from (match-end 0))
              (end (string-search (concat "</" name ">") text from)))
    (list start (+ end (length name) 3) (substring text from end))))

(defun cool-ai-transcript--chips (context)
  "Return the chips for CONTEXT, what went along with an old message.
See ‘cool-ai-emacs-context’."
  (or (delq nil
            (list
             (when (string-match
                    "^Buffer: \\(.+?\\) (.*\nPoint: line \\([0-9]+\\)" context)
               (list 'buffer (concat (match-string 1 context) ":"
                                     (match-string 2 context))
                     context))
             (when (string-match "^Selected text, lines \\([0-9]+\\) to \
\\([0-9]+\\) of " context)
               (list 'region
                     (concat (cool-ai-plural
                              (1+ (- (string-to-number (match-string 2 context))
                                     (string-to-number
                                      (match-string 1 context))))
                              "line")
                             " selected")
                     context))))
      (list (list 'emacs "Emacs" context))))

(defun cool-ai-transcript-message (entry)
  "Return what the user said in ENTRY of a transcript, or nil.
That is a property list with the :kind, which is message, command,
output, or stopped, the :text, the :images, and the :chips for what went
along. If that was the gist of another conversation, :from is its id."
  (let* ((content (or (cool-ai-get entry :message :content)
                      (cool-ai-get entry :attachment :prompt)))
         (parts (if (stringp content) (list (list :text content))
                  (append content nil)))
         (text (string-join (delq nil (mapcar (lambda (part)
                                                (cool-ai-get part :text))
                                              parts))
                            "\n"))
         (images (delq nil
                       (mapcar (lambda (part)
                                 (when (equal (cool-ai-get part :type) "image")
                                   (cons (cool-ai-get part :source :media_type)
                                         (cool-ai-get part :source :data))))
                               parts)))
         (chips nil) (from nil))
    (unless (or (cool-ai-get entry :isMeta)
                (cool-ai-get entry :isCompactSummary)
                (cool-ai-get entry :isVisibleInTranscriptOnly)
                (string-match-p "\\`[ \n]*<\\(?:task-notification\\|bash-\\)"
                                text))
      ;; There are more if claude took a few messages as one. Each ends there.
      (while-let ((found (cool-ai-transcript--element "emacs-context" text)))
        (setq chips (append chips (cool-ai-transcript--chips (nth 2 found)))
              text (string-trim-right
                    (concat (string-trim-right (substring text 0 (car found)))
                            "\n\n"
                            (string-trim-left
                             (substring text (nth 1 found)))))))
      (when-let* ((found (cool-ai-transcript--element "conversation-so-far"
                                                      text)))
        (let ((head (substring text (car found) (string-search ">" text))))
          (when (string-match "from=\"\\([^\"]+\\)\"" head)
            (setq from (match-string 1 head)))
          (push (list 'gist
                      (if (string-match "tokens=\"\\([0-9]+\\)\"" head)
                          (cool-ai-memory-gist-label
                           (string-to-number (match-string 1 head)))
                        "the gist")
                      (nth 2 found))
                chips))
        (setq text (concat (substring text 0 (car found))
                           (substring text (nth 1 found)))))
      (cond
       ((cool-ai-transcript--element "command-name" text)
        (list :kind 'command
              :text (string-trim
                     (concat "/" (string-remove-prefix
                                  "/" (nth 2 (cool-ai-transcript--element
                                              "command-name" text)))
                             " " (nth 2 (cool-ai-transcript--element
                                         "command-args" text))))))
       ((string-match-p "\\`[ \n]*<local-command" text)
        (list :kind 'output :text text))
       ;; Claude writes that in the name of the user.
       ((string-match-p "\\`\\[Request interrupted by user[^]\n]*\\]\\'" text)
        (list :kind 'stopped :text text))
       ((and (string-blank-p text) (null images)) nil)
       (t (list :kind 'message :text (string-trim text) :chips chips
                :images images :from from))))))

;;;; Turns

(cl-defstruct (cool-ai-turn (:constructor cool-ai-turn-make) (:copier nil))
  "What came of one message of the user."
  (number nil :documentation "Which one it is, from 1 on.")
  (id nil :documentation "The id of the message.")
  (time nil :documentation "When it was, in seconds.")
  (asked "" :documentation "What the user said.")
  (summary nil :documentation "Text that sums up all before it, or nil.")
  (items nil :documentation "What followed: (claude . TEXT), (user . TEXT) \
or (step . STEP), in order."))

(defun cool-ai-memory--content (content)
  "Return the text in CONTENT, the result of a tool."
  (cool-ai-step--without-system
   (if (stringp content) content
     (mapconcat (lambda (part)
                  (or (cool-ai-get part :text)
                      (if (equal (cool-ai-get part :type) "image") "[picture]"
                        "")))
                content "\n"))))

(defun cool-ai-memory--time (entry)
  "Return when ENTRY of a transcript was written, in seconds."
  (or (when-let* ((time (cool-ai-get entry :timestamp)))
        (ignore-errors (float-time (date-to-time time))))
      (float-time)))

(defun cool-ai-memory-turns (entries directory)
  "Return the turns in ENTRIES, of transcripts in DIRECTORY, in order."
  (let ((turns nil) (number 0) (steps (make-hash-table :test #'equal)))
    (cl-flet ((new (entry &rest more)
                (push (apply #'cool-ai-turn-make
                             :time (cool-ai-memory--time entry) more)
                      turns))
              (add (item)
                (unless turns (push (cool-ai-turn-make :number 0) turns))
                (push item (cool-ai-turn-items (car turns)))))
      (dolist (entry entries)
        (let ((content (cool-ai-get entry :message :content)))
          (pcase (plist-get entry :type)
            ("user"
             (cond
              ((cool-ai-get entry :isCompactSummary)
               (new entry :summary (cool-ai-memory--content content)))
              ((and (vectorp content)
                    (equal (cool-ai-get content 0 :type) "tool_result"))
               (seq-doseq (part content)
                 (when-let* ((step (gethash (cool-ai-get part :tool_use_id)
                                            steps)))
                   (setf (cool-ai-step-output step)
                         (cool-ai-memory--content (cool-ai-get part :content))
                         (cool-ai-step-result step)
                         (cool-ai-get entry :toolUseResult)
                         (cool-ai-step-state step)
                         (if (cool-ai-get part :is_error) 'failed 'done)))))
              (t (when-let* ((said (cool-ai-transcript-message entry))
                             ((not (memq (plist-get said :kind)
                                         '(output stopped))))
                             ((not (equal (plist-get said :text) "/clear"))))
                   (new entry :number (cl-incf number)
                        :id (plist-get entry :uuid)
                        :asked (plist-get said :text))))))
            ("attachment"
             (when-let* (((equal (cool-ai-get entry :attachment :type)
                                 "queued_command"))
                         (said (cool-ai-transcript-message entry)))
               (add (cons 'user (plist-get said :text)))))
            ("assistant"
             (seq-doseq (part content)
               (pcase (cool-ai-get part :type)
                 ("text"
                  (let ((text (string-trim (or (cool-ai-get part :text) ""))))
                    (unless (or (string-empty-p text)
                                (cool-ai-transcript-filler-p text))
                      (add (cons 'claude text)))))
                 ("tool_use"
                  (let ((step (cool-ai-step-make
                               :id (cool-ai-get part :id)
                               :name (cool-ai-get part :name)
                               :input (cool-ai-get part :input)
                               :directory directory :state 'stopped)))
                    (puthash (cool-ai-get part :id) step steps)
                    (add (cons 'step step)))))))))))
    (dolist (turn turns)
      (setf (cool-ai-turn-items turn) (nreverse (cool-ai-turn-items turn))))
    (nreverse turns)))

(defun cool-ai-transcript-filler-p (text)
  "Return non-nil if TEXT is what claude itself puts between two messages."
  (equal text "No response requested."))

(defun cool-ai-memory-entries (id directory &optional limit)
  "Return the entries of the conversation ID of DIRECTORY, in order.
If it went on from the gist of another one, those come before. With
LIMIT, stop looking for these once there are as many entries."
  (let ((entries nil) (seen nil))
    (while (and id (not (member id seen))
                (not (and limit (length> entries limit))))
      (push id seen)
      (let* ((file (cool-ai-transcript-file id directory))
             (more (and file (cool-ai-transcript-read file))))
        ;; Those from before say where they are.
        (when entries
          (dolist (entry more) (nconc entry (list :conversation id))))
        (setq entries (append more entries)
              id (and file (cool-ai-transcript-from file)))))
    entries))

;;;; Telling

(defun cool-ai-memory--cut (text room)
  "Return TEXT in at most ROOM characters, with its start and its end."
  (let ((text (string-trim text)))
    (if (length< text (1+ room)) text
      (let ((end (min (/ room 3) 1500)))
        (concat (string-trim-right (substring text 0 (max 0 (- room end 5))))
                " […] "
                (string-trim-left (substring text (- (length text) end))))))))

(defun cool-ai-memory--step (step &optional room)
  "Return STEP as a line, in about ROOM characters, 160 by default."
  (let* ((look (cool-ai-step-describe step))
         (object (substring-no-properties
                  (or (plist-get look :code) (plist-get look :object) ""))))
    (concat (or (plist-get look :verb) "") " "
            (cool-ai-one-line object (or room 160))
            (pcase (cool-ai-step-state step)
              ('failed ", failed") ('stopped ", stopped") (_ "")))))

(defun cool-ai-memory--result (step)
  "Return what STEP did or gave, as text."
  (if (and (eq (cool-ai-step-state step) 'done)
           (plist-get (cool-ai-step-describe step) :change)
           (cool-ai-step-file step))
      ;; That it went well says nothing, what it changed does.
      (string-join
       (cl-loop for hunk across (vconcat (cool-ai-step-hunks step)) append
                (seq-filter (lambda (line) (string-match-p "\\`[-+]" line))
                            (cool-ai-get hunk :lines)))
       "\n")
    (or (cool-ai-step-output step) "")))

(defun cool-ai-memory--given (step)
  "Return the words that STEP was given, as text."
  (cl-loop for (_ value) on (cool-ai-step-input step) by #'cddr
           when (stringp value) concat (concat value "\n")))

(defun cool-ai-memory--changed (turn)
  "Return the names of the files that TURN changed."
  (delete-dups
   (cl-loop for (kind . step) in (cool-ai-turn-items turn)
            when (and (eq kind 'step) (eq (cool-ai-step-state step) 'done)
                      (cool-ai-step-file step)
                      (plist-get (cool-ai-step-describe step) :change))
            collect (let ((default-directory (or (cool-ai-step-directory step)
                                                 default-directory)))
                      (cool-ai-file-label (cool-ai-step-file step))))))

(defun cool-ai-memory--when (turn)
  "Return which turn TURN is, and when it was."
  (format "Turn %s, %s" (or (cool-ai-turn-number turn) "?")
          (format-time-string "%b %-d %H:%M" (cool-ai-turn-time turn))))

(defun cool-ai-memory--tell (turn room &optional last)
  "Return what TURN was about, in about ROOM characters.
With LAST non-nil it is the last one, so its last steps count too."
  (let* ((items (cool-ai-turn-items turn))
         (said (seq-remove (lambda (item) (eq (car item) 'step)) items))
         (answer (car (last said)))
         (steps (- (length items) (length said)))
         (changed (cool-ai-memory--changed turn))
         (left (/ room 4)) (between nil))
    ;; What was said along the way, the last of it.
    (dolist (item (cdr (reverse said)))
      (let ((line (concat (if (eq (car item) 'user) "  - user: " "  - ")
                          (cool-ai-one-line (cdr item) 160))))
        (when (> left (length line))
          (push line between)
          (cl-decf left (length line)))))
    (string-join
     (delq
      nil
      (append
       (list (concat (cool-ai-memory--when turn))
             (concat "User: " (cool-ai-memory--cut (cool-ai-turn-asked turn)
                                                   (/ room 4))))
       (when between (cons "Along the way:" between))
       (list (when changed
               (concat "Changed: " (string-join (seq-take changed 20) ", ")
                       (if (length> changed 20) ", and more" "")))
             (when (> steps 0)
               (concat (cool-ai-plural steps "step")
                       (when (and last (> room 3000))
                         (concat ", at last:\n"
                                 (cl-loop
                                  for (kind . step)
                                  in (last (cl-remove 'step items :test-not #'eq
                                                      :key #'car)
                                           8)
                                  when (eq kind 'step)
                                  collect (concat "  - "
                                                  (cool-ai-memory--step step))
                                  into lines
                                  finally return (string-join lines "\n"))))))
             (when answer
               (concat (if (eq (car answer) 'user) "User: " "You: ")
                       (cool-ai-memory--cut (cdr answer) (/ room 2)))))))
     "\n")))

(defun cool-ai-memory-gist-label (tokens)
  "Return what the gist of a conversation with TOKENS is called."
  (format "the gist of %s tokens" (cool-ai-format-count tokens)))

(defun cool-ai-memory-gist (turns)
  "Return the gist of TURNS as text.
The last one is told in detail, those before it more and more shortly."
  (let* ((room (* 4 cool-ai-gist-size))
         (summary (car (last (delq nil (mapcar #'cool-ai-turn-summary turns)))))
         (turns (seq-remove #'cool-ai-turn-summary turns))
         (first (car turns)) (parts nil) (left room) (skipped 0))
    (when summary
      ;; Claude wrote that itself, there is nothing better.
      (cl-decf left (min (length summary) (/ room 2))))
    (dolist (turn (reverse turns))
      (let ((text (cool-ai-memory--tell turn (if parts (max 400 (/ left 5))
                                               (/ left 2))
                                        (null parts))))
        (if (and (length> text left) parts) (cl-incf skipped)
          (push text parts)
          (cl-decf left (length text)))))
    (when (> skipped 0)
      (push (format "%s left out here.%s"
                    (cool-ai-plural skipped "turn")
                    (if summary ""
                      (concat " It began with, user: "
                              (cool-ai-memory--cut (cool-ai-turn-asked first)
                                                   800))))
            parts))
    (string-join
     (delq nil (cons (when summary
                       (concat "What you wrote down of the first part:\n"
                               (cool-ai-memory--cut summary (/ room 2))))
                     parts))
     "\n\n")))

(defun cool-ai-memory-gist-message (id directory tokens &optional todos)
  "Return the gist of the conversation ID of DIRECTORY, for a message.
It had TOKENS. TODOS is its checklist, as far as that isn’t done.
Return nil if there is nothing to tell."
  (when-let* ((turns (cool-ai-memory-turns (cool-ai-memory-entries id directory)
                                           directory)))
    (format
     "<conversation-so-far from=\"%s\" tokens=\"%d\">
You talked with the user before, and go on now with the gist of that, which \
Emacs made. The tool mcp__emacs__history has all of it word for word, what \
was said as well as what steps gave: look there before you ask the user again, \
guess, or do something twice. Files may be different now, read them before you \
change them.

%s%s
</conversation-so-far>\n\n" id (or tokens 0) (cool-ai-memory-gist turns)
     (if (null todos) ""
       (concat "\n\nYour checklist, which is gone now. Write it again if it \
still counts:\n"
               (mapconcat (lambda (item)
                            (format "- %s (%s)" (cool-ai-get item :content)
                                    (cool-ai-get item :status)))
                          todos "\n"))))))

;;;; Looking things up

(defconst cool-ai-memory--room 12000
  "How many characters the tool history returns at most.")

(defun cool-ai-memory--outline (turns)
  "Return a line for each of TURNS, as many as there is room for."
  (let ((left cool-ai-memory--room) (lines nil) (skipped 0))
    (dolist (turn (reverse turns))
      (let* ((steps (cl-count 'step (cool-ai-turn-items turn) :key #'car))
             (changed (cool-ai-memory--changed turn))
             (line (if (cool-ai-turn-summary turn)
                       "(The conversation was summed up here)"
                     (concat (cool-ai-memory--when turn) ": "
                             (cool-ai-one-line (cool-ai-turn-asked turn) 140)
                             (if (> steps 0)
                                 (format " [%s%s]" (cool-ai-plural steps "step")
                                         (if changed
                                             (concat ", changed "
                                                     (string-join
                                                      (seq-take changed 6)
                                                      ", "))
                                           ""))
                               "")))))
        (if (< left (length line)) (cl-incf skipped)
          (push line lines)
          (cl-decf left (length line)))))
    (concat (if (> skipped 0) (format "%d older turns\n" skipped) "")
            (string-join lines "\n"))))

(defun cool-ai-memory--whole (turn)
  "Return all of TURN, what steps gave shortened."
  (let* ((items (cool-ai-turn-items turn)) (number 0)
         (each (max 200 (/ (- cool-ai-memory--room 3000)
                           (max 1 (length items))))))
    (string-join
     (cons
      (concat (cool-ai-memory--when turn) "\nUser: "
              (cool-ai-memory--cut (cool-ai-turn-asked turn) 3000))
      (mapcar
       (pcase-lambda (`(,kind . ,what))
         (pcase kind
           ('user (concat "User: " (cool-ai-memory--cut what 1500)))
           ('claude (concat "You: " (cool-ai-memory--cut what (max each 600))))
           (_ (concat (format "Step %d: " (cl-incf number))
                      (cool-ai-memory--step what 300) "\n"
                      (cool-ai-memory--cut (cool-ai-memory--result what)
                                           each)))))
       items))
     "\n")))

(defun cool-ai-memory--whole-step (turn number)
  "Return what step NUMBER of TURN got and gave."
  (let ((step (nth (1- number)
                   (cl-loop for (kind . what) in (cool-ai-turn-items turn)
                            when (eq kind 'step) collect what))))
    (unless step (error "Turn %s has no step %d" (cool-ai-turn-number turn)
                        number))
    (concat (cool-ai-step-name step) " "
            (cool-ai-memory--cut
             (decode-coding-string
              (cool-ai-json-encode (cool-ai-step-input step)) 'utf-8)
             (/ cool-ai-memory--room 3))
            "\n\n"
            (cool-ai-memory--cut (or (cool-ai-step-output step) "No output")
                                 (/ (* 2 cool-ai-memory--room) 3)))))

(defun cool-ai-memory--words (query)
  "Return what to look for with QUERY: its words, and phrases in quotes."
  (let ((pos 0) (words nil))
    (while (string-match "\"\\([^\"]+\\)\"\\|[^ \t\n\"]+" query pos)
      (push (or (match-string 1 query) (match-string 0 query)) words)
      (setq pos (match-end 0)))
    (nreverse words)))

(defun cool-ai-memory--excerpt (text word)
  "Return the part of TEXT around WORD, on one line."
  (let* ((case-fold-search t)
         (at (or (string-match (regexp-quote word) text) 0))
         (start (max 0 (- at 220)))
         (end (min (length text) (+ at (length word) 380))))
    (concat (if (> start 0) "…" "")
            (string-trim (replace-regexp-in-string
                          "[ \t\n]+" " " (substring text start end)))
            (if (< end (length text)) "…" ""))))

(defun cool-ai-memory-search (turns query &optional limit)
  "Return where in TURNS all words of QUERY are, the newest first.
That is a list of (LABEL . EXCERPT), at most LIMIT, 12 by default. The
places with most of the words count if none has them all."
  (let ((words (cool-ai-memory--words query)) (hits nil) (best 1)
        (case-fold-search t))
    (cl-flet
        ((look (text label)
           (let* ((there (seq-filter
                          (lambda (word)
                            (string-match-p (regexp-quote word) text))
                          words))
                  (count (length there)))
             (when (and (>= count best) (> count 0))
               (when (> count best) (setq hits nil best count))
               (push (cons label
                           (cool-ai-memory--excerpt
                            text (car (sort there :key #'length :reverse t))))
                     hits)))))
      (dolist (turn turns)
        (let ((name (format "Turn %s" (or (cool-ai-turn-number turn) "?")))
              (number 0))
          (when-let* ((summary (cool-ai-turn-summary turn)))
            (look summary "A summary you wrote"))
          (look (cool-ai-turn-asked turn) (concat name ", user"))
          (pcase-dolist (`(,kind . ,what) (cool-ai-turn-items turn))
            (pcase kind
              ('user (look what (concat name ", user")))
              ('claude (look what (concat name ", you")))
              (_ (cl-incf number)
                 ;; It looks for what was there before, not for itself.
                 (unless (equal (cool-ai-step-name what) "mcp__emacs__history")
                   (look (concat (cool-ai-memory--given what)
                                 (or (cool-ai-step-output what) ""))
                         (format "%s, step %d (%s)" name number
                                 (cool-ai-memory--step what 90))))))))))
    (seq-take hits (or limit 12))))

(defun cool-ai-memory--hits (hits)
  "Return HITS, from ‘cool-ai-memory-search’, as text."
  (mapconcat (lambda (hit) (concat (car hit) ":\n  " (cdr hit))) hits "\n"))

(defun cool-ai-memory--search-all (directory query)
  "Return what fits QUERY in the last conversations of DIRECTORY."
  (let ((parts nil) (left cool-ai-memory--room)
        (word (car (sort (cool-ai-memory--words query) :key #'length
                         :reverse t))))
    (cl-loop
     for (file time) in (seq-take (cool-ai-transcripts directory) 60)
     while (> left 0)
     ;; Most of them don’t have it, that shows without reading them well.
     when (and word (cool-ai-transcript-find file word))
     do (when-let* ((hits (cool-ai-memory-search
                           (cool-ai-memory-turns (cool-ai-transcript-read file)
                                                 directory)
                           query 4))
                    (text (format "Conversation %s, %s, %s\n%s"
                                  (file-name-base file)
                                  (format-time-string "%b %-d %H:%M" time)
                                  (or (cool-ai-transcript-title file)
                                      (cool-ai-transcript-first file) "")
                                  (cool-ai-memory--hits hits))))
          (push text parts)
          (cl-decf left (length text))))
    (if parts (string-join (nreverse parts) "\n\n") "Nothing found")))

(defun cool-ai-memory-history (id directory args &optional now)
  "Return what ARGS ask for of the conversation ID in DIRECTORY.
NOW is the id of the last message, which Claude has before it."
  (let* ((where (or (cool-ai-get args :conversation) "this"))
         (query (string-trim (or (cool-ai-get args :query) "")))
         (turn (cool-ai-get args :turn))
         (step (cool-ai-get args :step)))
    (if (equal where "all")
        (if (string-empty-p query) (error "What to look for is missing")
          (cool-ai-memory--search-all directory query))
      (let* ((turns (cool-ai-memory-turns
                     (cool-ai-memory-entries (if (equal where "this") id where)
                                             directory)
                     directory))
             (one (and turn (seq-find (lambda (it)
                                        (eql (cool-ai-turn-number it) turn))
                                      turns)))
             (turns (if (and now (equal where "this"))
                        (seq-take-while
                         (lambda (it) (not (equal (cool-ai-turn-id it) now)))
                         turns)
                      turns)))
        (cond ((and turn (null one)) (error "There is no turn %s" turn))
              ((and one step) (cool-ai-memory--whole-step one step))
              (one (cool-ai-memory--whole one))
              ((null turns) "Nothing was said before")
              ((string-empty-p query) (cool-ai-memory--outline turns))
              (t (let ((hits (cool-ai-memory-search turns query)))
                   (if hits (cool-ai-memory--hits hits) "Nothing found"))))))))

(defun cool-ai-memory-tool (session)
  "Return the tool that looks things up for the claude of SESSION."
  (list
   :name "history" :title "Look up" :read-only t
   :description "Everything of this conversation word for word, also what \
you don't have before you any more: what the user and you said, what you read, \
and the output of each step. Without arguments: a line for each turn. With a \
query: the places with these words. With a turn, and maybe a step: all of it. \
The user's other conversations in this directory are there too."
   :schema (cool-ai-emacs--schema
            nil
            '("query" "string" "Words to look for, \"in quotes\" for a phrase.")
            '("turn" "integer" "Number of a turn.")
            '("step" "integer" "Number of a step in that turn.")
            '("conversation" "string" "this, which is the default, all, or \
the id of one."))
   :function
   (lambda (args done _call)
     (condition-case error
         (let ((where (cool-ai-get args :conversation)))
           ;; What it knew it may know again. Others are for looking around.
           (if (and where (not (equal where "this"))
                    (eq (cool-ai-session-info session) 'never))
               (funcall done "The user doesn’t allow that" t)
             (funcall done
                      (cool-ai-memory-history
                       (cool-ai-session-id session)
                       (cool-ai-session-directory session) args
                       (when-let* ((said (cool-ai-session-get session
                                                              :last-user)))
                         (cool-ai-block-get said :id))))))
       (error (funcall done (error-message-string error) t))))))

;;;; When to go on with the gist

(defun cool-ai-memory-cold-p (session)
  "Return non-nil if claude has to read all of SESSION again."
  (when-let* ((last (cool-ai-session-get session :answered)))
    (> (- (float-time) last)
       (or (cool-ai-session-get session :cache-for) 3600))))

(defun cool-ai-memory-long-p (session)
  "Return non-nil if SESSION is long enough for a gist to be of use."
  (and (cool-ai-session-get session :talked)
       (>= (or (cool-ai-session-context session) 0) cool-ai-gist-from)))

(defun cool-ai-memory-light (session)
  "Return if SESSION goes on with its gist on the next message.
That is yes, no, or nil if there is no question of it."
  (and (cool-ai-session-get session :talked)
       (cool-ai-session-id session)
       (not (eq (cool-ai-session-state session) 'busy))
       ;; A message is about to do that.
       (null (cool-ai-session-get session :lighter))
       ;; What runs beside would be forgotten too.
       (null (cool-ai-session-tasks session))
       (or (cool-ai-session-get session :gist)
           (and (cool-ai-memory-long-p session)
                (cool-ai-memory-cold-p session)
                (if cool-ai-gist 'yes 'no)))))

(defun cool-ai-memory-room (session)
  "Return how many tokens SESSION can have until they are summed up."
  (let ((window (cool-ai-session-window session)))
    (cond ((null cool-ai-memory) window)
          (window (min window (max 80000 cool-ai-memory)))
          (t (max 80000 cool-ai-memory)))))

(defun cool-ai-memory-note-usage (session usage time id)
  "Remember USAGE, of the answer ID in SESSION at TIME."
  (let* ((written (cool-ai-get usage :cache_creation))
         (kept (or (cool-ai-get usage :cache_read_input_tokens) 0))
         (new (+ (or (cool-ai-get usage :input_tokens) 0)
                 (or (cool-ai-get usage :cache_creation_input_tokens) 0)))
         (turn (cool-ai-session-turn session)))
    (cool-ai-session-put session :answered time)
    (setf (cool-ai-session-context session) (+ kept new))
    ;; An old answer is there once for each part of it.
    (unless (or (null turn) (equal id (plist-get turn :answer)))
      (dolist (more `((:times . 1) (:kept . ,kept) (:new . ,new)))
        (setq turn (plist-put turn (car more)
                              (+ (or (plist-get turn (car more)) 0)
                                 (cdr more)))))
      (setf (cool-ai-session-turn session) (plist-put turn :answer id)))
    (cond ((> (or (cool-ai-get written :ephemeral_1h_input_tokens) 0) 0)
           (cool-ai-session-put session :cache-for 3600))
          ((> (or (cool-ai-get written :ephemeral_5m_input_tokens) 0) 0)
           (cool-ai-session-put session :cache-for 300)))))

(provide 'cool-ai-memory)
;;; cool-ai-memory.el ends here
