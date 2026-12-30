;;; fake-claude.el --- A claude without a model, for the tests  -*- lexical-binding: t; -*-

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

;; This is in the place of the claude command while the tests run. It speaks
;; the same protocol over its standard input and output, but says and does only
;; what a test wrote down for it, so that a test needs no account, no network
;; and no luck.
;;
;; The variable COOL_AI_FAKE names a folder with two files:
;;
;;   answers    An alist of what to do. The FORMS of the first (REGEXP . FORMS)
;;              that matches a message are the answer to it. They are run here,
;;              with the functions below. (SYMBOL . FORMS) is for a request with
;;              that name, and the value of FORMS is the answer. Those of
;;              ‘begin’ are run each time before it begins to answer a message.
;;   received   What this was started with and what it was told, a form for each
;;              thing: (PID start ARGUMENTS ENVIRONMENT) or (PID got OBJECT).
;;
;; It is started as "emacs -Q --batch -l fake-claude.el -- ARGUMENTS".

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar fake-arguments (cdr (member "--" command-line-args))
  "The arguments that are for claude.")

(defvar fake-said nil
  "The text of the message that is being answered.")

(defvar fake-asked nil
  "The request that is being answered.")

(defvar fake-line nil
  "Messages of the user that wait for an answer, in order.")

(defvar fake-turn nil
  "Non-nil while a message is being answered.")

(defvar fake-parent nil
  "Id of the call of the agent that is at work, or nil.")

(defvar fake-calls nil
  "Ids of the calls of tools that gave nothing yet, the last one first.")

(defvar fake-message nil
  "Id of the message that is being written, or nil.")

(defvar fake-index 0
  "Number of the block that is being written.")

(defvar fake-model "claude-opus-5-6"
  "The model this pretends to be.")

(defvar fake-effort "high"
  "The effort this pretends to work with.")

(defvar fake-cost 0
  "What all of it cost so far, in dollars.")

(defvar fake-count 0
  "A number to make ids of.")

(defvar fake-last ""
  "What was said last.")

(defun fake-option (name)
  "Return the argument after NAME, or nil if there is no NAME."
  (cadr (member name fake-arguments)))

(defun fake-uuid ()
  "Return a new id that looks like a UUID."
  (cl-incf fake-count)
  (format "%08x-0000-4000-8000-%012x" (emacs-pid) fake-count))

(defvar fake-id (if (member "--fork-session" fake-arguments) (fake-uuid)
                  (or (fake-option "--resume") (fake-uuid)))
  "Id of the conversation.")

(defvar fake-mode (or (fake-option "--permission-mode") "default")
  "The permission mode.")

;;;; Files

(defun fake-file (name)
  "Return the file NAME in the folder of the test."
  (expand-file-name name (getenv "COOL_AI_FAKE")))

(defun fake-note (&rest form)
  "Add FORM to what was received."
  (let ((print-escape-newlines t) (coding-system-for-write 'utf-8-emacs)
        ;; Another one of these may do the same right now.
        (create-lockfiles nil))
    (write-region (format "%S\n" (cons (emacs-pid) form)) nil
                  (fake-file "received") t 'quiet)))

(defun fake-answers ()
  "Return the alist of what to do."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-emacs))
      (insert-file-contents (fake-file "answers")))
    (read (current-buffer))))

(defvar fake-before nil
  "Id of the last entry in the transcript.")

(defun fake-folder (path)
  "Return the name of the folder for the conversations in PATH.
A long one is cut, and ends in the number that Java makes of PATH."
  (let ((name (replace-regexp-in-string "[^a-zA-Z0-9]" "-" path)))
    (if (length< name 201) name
      (let* ((number (seq-reduce (lambda (number char)
                                   (mod (+ (* 31 number) char) 4294967296))
                                 path 0))
             (rest (if (< number 2147483648) number (- 4294967296 number))))
        (concat (substring name 0 200) "-"
                (cl-loop with digits = ""
                         for digit = (mod rest 36)
                         do (setq digits (concat (string
                                                  (+ digit (if (< digit 10) ?0
                                                             (- ?a 10))))
                                                 digits)
                                  rest (/ rest 36))
                         until (zerop rest) finally return digits))))))

(defun fake-transcript (id)
  "Return the file with the conversation ID."
  (expand-file-name
   (concat "projects/"
           (fake-folder (file-truename (directory-file-name default-directory)))
           "/" id ".jsonl")
   (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude")))

(defun fake-keep (&rest entry)
  "Add ENTRY to the transcript."
  (unless (member "--no-session-persistence" fake-arguments)
    (let ((file (fake-transcript fake-id))
          (coding-system-for-write 'binary))
      (make-directory (file-name-directory file) t)
      (write-region
       (concat (json-serialize
                (append entry
                        (list :timestamp (format-time-string "%FT%T.%3NZ" nil t)
                              :sessionId fake-id :version "2.1.0"
                              :cwd (directory-file-name default-directory))))
               "\n")
       nil file t 'quiet))))

(defun fake-keep-message (type message uuid &rest more)
  "Add MESSAGE of TYPE with the id UUID and MORE to the transcript."
  (apply #'fake-keep :type type :message message :uuid uuid
         :parentUuid (or fake-before :null)
         :isSidechain (if fake-parent t :false) more)
  (unless fake-parent (setq fake-before uuid)))

(defun fake-resume ()
  "Go on with the conversation in the arguments, if there is one."
  (when-let* ((old (fake-option "--resume")))
    (let ((file (fake-transcript old)))
      (unless (file-exists-p file)
        (message "No conversation found with session ID: %s" old)
        (kill-emacs 1))
      (setq fake-before
            (or (fake-option "--resume-session-at")
                (with-temp-buffer
                  (insert-file-contents file)
                  (goto-char (point-max))
                  (when (re-search-backward "\"uuid\":\"\\([^\"]*\\)" nil t)
                    (match-string 1)))))
      (unless (equal old fake-id)
        (copy-file file (fake-transcript fake-id))))))

;;;; The pipe

(defun fake-send (&rest object)
  "Say OBJECT, given as keys and values."
  (send-string-to-terminal (concat (json-serialize object) "\n")))

(defun fake-read ()
  "Return the next thing Emacs says. At the end of all end too."
  (let* ((line (condition-case nil (read-from-minibuffer "")
                 (end-of-file (kill-emacs 0))))
         (object (json-parse-string line :object-type 'plist)))
    (fake-note 'got object)
    object))

(defun fake-get (object &rest keys)
  "Return what is in OBJECT at KEYS, and nil for null and false."
  (dolist (key keys)
    (setq object (if (integerp key) (and (< key (length object))
                                         (aref object key))
                   (plist-get object key))))
  (unless (memq object '(:null :false)) object))

(defun fake-state (messages state)
  "Say that MESSAGES of the user are in STATE now."
  (dolist (message messages)
    (fake-send :type "command_lifecycle" :state state
               :command_uuid (plist-get message :uuid)
               :uuid (fake-uuid) :session_id fake-id)))

(defun fake-hear ()
  "Take in the next thing Emacs says, and return it.
A request is answered at once, and a message of the user waits in line."
  (let ((message (fake-read)))
    (pcase (plist-get message :type)
      ("control_request" (fake-obey message))
      ("user"
       (unless (plist-get message :uuid)
         (setq message (plist-put message :uuid (fake-uuid))))
       (setq fake-line (append fake-line (list message)))
       (unless (eq (plist-get message :shouldQuery) :false)
         (fake-state (list message) "queued"))))
    message))

(defun fake-wait (id)
  "Return the answer to the request ID, and do what comes before that."
  (let ((answer nil))
    (while (null answer)
      (let ((message (fake-hear)))
        (when (equal (fake-get message :response :request_id) id)
          (setq answer (plist-get message :response)))))
    answer))

(defun fake-request (&rest request)
  "Ask Emacs REQUEST, keys and values, and return its answer."
  (let ((id (fake-uuid)))
    (fake-send :type "control_request" :request_id id :request request)
    (let ((answer (fake-wait id)))
      (or (fake-get answer :response) (list :error (fake-get answer :error))))))

(defun fake-emacs (tool &rest arguments)
  "Call TOOL of Emacs with ARGUMENTS, and return the text it gives."
  (fake-get (fake-request
             :subtype "mcp_message" :server_name "emacs"
             :message (list :jsonrpc "2.0" :id (cl-incf fake-count)
                            :method "tools/call"
                            :params (list :name tool :arguments arguments)))
            :mcp_response :result :content 0 :text))

(defun fake-server (method)
  "Send METHOD to the server of Emacs, and return the result."
  (fake-get (fake-request :subtype "mcp_message" :server_name "emacs"
                          :message (list :jsonrpc "2.0" :method method
                                         :id (cl-incf fake-count)))
            :mcp_response :result))

;;;; What Claude does

(defun fake-event (&rest event)
  "Say that EVENT, given as keys and values, came from the model."
  (fake-send :type "stream_event" :event event :session_id fake-id
             :parent_tool_use_id (or fake-parent :null) :uuid (fake-uuid)))

(defun fake-usage ()
  "Return what a request used."
  '( :input_tokens 4 :cache_read_input_tokens 12000
     :cache_creation_input_tokens 600 :output_tokens 40))

(defun fake-open ()
  "Start a message, unless one is being written."
  (unless fake-message
    (setq fake-message (concat "msg_" (fake-uuid)) fake-index 0)
    (fake-event :type "message_start"
                :message (list :id fake-message :type "message"
                               :role "assistant" :model fake-model
                               :content [] :usage (fake-usage)))))

(defun fake-close ()
  "End the message that is being written."
  (when fake-message
    (fake-event :type "message_delta" :delta '(:stop_reason "end_turn")
                :usage '(:output_tokens 40))
    (fake-event :type "message_stop")
    (setq fake-message nil)))

(defun fake-assistant (block &rest more)
  "Say that BLOCK of an answer is whole, with MORE keys and values."
  (let ((message (list :id (or fake-message (concat "msg_" (fake-uuid)))
                       :type "message" :role "assistant" :model fake-model
                       :content (vector block) :usage (fake-usage)))
        (uuid (fake-uuid)))
    (apply #'fake-send :type "assistant" :message message
           :parent_tool_use_id (or fake-parent :null) :session_id fake-id
           :uuid uuid more)
    (fake-keep-message "assistant" message uuid)))

(defun fake-block (start deltas block)
  "Write BLOCK: first START, then DELTAS, then all of it."
  (fake-open)
  (fake-event :type "content_block_start" :index fake-index
              :content_block start)
  (dolist (delta deltas)
    (fake-event :type "content_block_delta" :index fake-index :delta delta))
  (fake-assistant block)
  (fake-event :type "content_block_stop" :index fake-index)
  (cl-incf fake-index))

(defun fake-pieces (text)
  "Return TEXT cut into a few pieces."
  (seq-partition text (1+ (/ (length text) 6))))

(defun fake-say (text)
  "Answer with TEXT, piece by piece."
  (unless fake-parent (setq fake-last text))
  (fake-block '(:type "text" :text "")
              (mapcar (lambda (piece) (list :type "text_delta" :text piece))
                      (fake-pieces text))
              (list :type "text" :text text)))

(defun fake-think (text)
  "Think TEXT, piece by piece."
  (fake-block '(:type "thinking" :thinking "" :signature "")
              (mapcar (lambda (piece)
                        (list :type "thinking_delta" :thinking piece))
                      (fake-pieces text))
              (list :type "thinking" :thinking text :signature "")))

(defun fake-call (name input)
  "Write that the tool NAME is to be used with INPUT, and return the id."
  (let ((id (concat "toolu_" (fake-uuid))))
    (fake-block (list :type "tool_use" :id id :name name :input nil)
                (mapcar (lambda (piece)
                          (list :type "input_json_delta" :partial_json piece))
                        (fake-pieces (decode-coding-string
                                      (json-serialize input) 'utf-8)))
                (list :type "tool_use" :id id :name name :input input))
    (push id fake-calls)
    id))

(defun fake-result (id content &optional failed data)
  "Say that the call ID gave CONTENT, that it FAILED, and DATA for Emacs."
  (setq fake-calls (delete id fake-calls))
  (let* ((uuid (fake-uuid))
         (block (list :type "tool_result" :tool_use_id id :content content
                      :is_error (if failed t :false)))
         (message (list :role "user" :content (vector block))))
    (fake-close)
    (fake-send :type "user" :message message :uuid uuid :session_id fake-id
               :parent_tool_use_id (or fake-parent :null)
               :tool_use_result (or data (if (stringp content) content "")))
    (fake-keep-message "user" message uuid
                       :toolUseResult (or data (if (stringp content) content
                                                 "")))))

(defun fake-give (id content &optional failed data)
  "Say that the call ID gave CONTENT, that it FAILED, and DATA for Emacs.
What waits in line goes to the model with that, so it is no turn then."
  (fake-result id content failed data)
  (unless fake-parent
    (dolist (message (fake-take))
      (let ((uuid (fake-uuid)))
        (fake-state (list message) "started")
        (fake-keep :type "attachment" :uuid uuid
                   :parentUuid (or fake-before :null) :isSidechain :false
                   :attachment (list :type "queued_command"
                                     :commandMode "prompt"
                                     :prompt (fake-content (list message))
                                     :source_uuid (plist-get message :uuid)))
        (setq fake-before uuid)
        (fake-state (list message) "completed")))))

(cl-defun fake-use (name input result &key data failed ask)
  "Use the tool NAME with INPUT, and get RESULT.
RESULT is a string, a vector of blocks, or a function that gets the
input and returns one of these. DATA is what is only for Emacs, FAILED
is non-nil if it didn’t work, and ASK is non-nil if the user has to be
asked first. It can be a list of more keys and values to ask with.
Return the answer of the user."
  (let* ((id (fake-call name input))
         (answer (when ask
                   (apply #'fake-request :subtype "can_use_tool"
                          :tool_name name :input input :tool_use_id id
                          (and (consp ask) ask)))))
    (cond ((fake-get answer :interrupt) (throw 'fake-interrupt t))
          ((equal (fake-get answer :behavior) "deny")
           (fake-give id (fake-get answer :message) t))
          (t (seq-doseq (update (fake-get answer :updatedPermissions))
               (when (equal (fake-get update :type) "setMode")
                 (setq fake-mode (fake-get update :mode))
                 (fake-system "status" :status :null
                              :permissionMode fake-mode)))
             (let ((input (or (fake-get answer :updatedInput) input)))
               (fake-give id (if (functionp result) (funcall result input)
                               result)
                          failed data))))
    answer))

(defun fake-agent (input work result)
  "Start an agent with INPUT, which does WORK, a function, and gives RESULT."
  (let ((id (fake-call "Agent" input)))
    (fake-close)
    (let ((fake-parent id) (fake-message nil) (fake-index 0))
      (funcall work)
      (fake-close))
    (fake-give id result nil (list :status "completed" :totalTokens 900
                                   :totalToolUseCount 1 :totalDurationMs 1200
                                   :content (vector (list :type "text"
                                                          :text result))))))

(defun fake-system (subtype &rest more)
  "Say something about the state of things: SUBTYPE and MORE."
  (apply #'fake-send :type "system" :subtype subtype :session_id fake-id
         :uuid (fake-uuid) more))

(defun fake-hang ()
  "Do nothing until the user stops it, or a test says ‘go’."
  (while (not (equal (fake-get (fake-hear) :request :subtype) "go"))))

;;;; Messages

(defun fake-text (message)
  "Return the text of MESSAGE of the user."
  (let ((content (fake-get message :message :content)))
    (if (stringp content) content
      (mapconcat (lambda (part) (or (fake-get part :text) "")) content ""))))

(defun fake-content (messages)
  "Return the content of MESSAGES of the user, taken as one."
  (let ((all (mapcar (lambda (message) (fake-get message :message :content))
                     messages)))
    (cond ((null (cdr all)) (car all))
          ((seq-every-p #'stringp all) (string-join all "\n"))
          (t (vconcat (mapcan (lambda (content)
                                (if (stringp content)
                                    (list (list :type "text" :text content))
                                  (append content nil)))
                              all))))))

(defun fake-plain-p (message)
  "Return non-nil if MESSAGE is one of the user that is for the model."
  (not (or (eq (plist-get message :shouldQuery) :false)
           (string-prefix-p "/" (fake-text message)))))

(defun fake-take ()
  "Take what is for the model from the start of the line, and return it."
  (let ((messages (seq-take-while #'fake-plain-p fake-line)))
    (setq fake-line (nthcdr (length messages) fake-line))
    messages))

(defun fake-done (&rest more)
  "Say that this turn is over, with MORE keys and values."
  (apply #'fake-send
         (append
          more
          ;; There is either an answer or a list of errors.
          (unless (plist-get more :errors) (list :result fake-last))
          (list :type "result" :subtype "success" :is_error :false
                :session_id fake-id :uuid (fake-uuid) :duration_ms 1200
                :num_turns 1
                :total_cost_usd (cl-incf fake-cost 0.01)
                :modelUsage
                (list (intern (concat ":" fake-model))
                      '( :inputTokens 4 :outputTokens 40
                         :cacheReadInputTokens 12000 :contextWindow 200000
                         :costUSD 0.01))))))

(defun fake-command (name text)
  "End this turn as one of the command NAME of claude itself, which says TEXT."
  (fake-say text)
  (fake-close)
  (fake-done :local_command name :num_turns 0)
  (throw 'fake-interrupt 'done))

(defun fake-fail (&rest errors)
  "End this turn with ERRORS, each a string."
  (fake-close)
  (fake-done :subtype "error_during_execution" :is_error t
             :errors (vconcat errors))
  (throw 'fake-interrupt 'done))

(defun fake-stop ()
  "End this turn as one that the user stopped."
  (let ((message (list :role "user" :content
                       (vector (list :type "text" :text
                                     (if fake-calls "[Request interrupted by \
user for tool use]"
                                       "[Request interrupted by user]")))))
        (uuid nil))
    (dolist (id (reverse fake-calls))
      (fake-result id "The user doesn't want to proceed with this tool use. \
STOP what you are doing and wait for the user to tell you how to proceed."
                   t "User rejected tool use"))
    (setq uuid (fake-uuid))
    (fake-send :type "user" :message message :uuid uuid :session_id fake-id
               :parent_tool_use_id :null)
    (fake-keep-message "user" message uuid)
    (fake-done :subtype "error_during_execution" :is_error t
               :errors ["[ede_diagnostic] result_type=user stop_reason=null"])))

(defun fake-begin (&rest more)
  "Say that a turn begins, with MORE keys and values."
  (apply #'fake-system "init" :model fake-model :permissionMode fake-mode
         :cwd (directory-file-name default-directory)
         :tools ["Bash" "Read" "Edit"] more))

(defun fake-clear (message)
  "Forget the conversation, as MESSAGE says."
  (fake-state (list message) "started")
  ;; Claude gives it an id of its own here, that of the transcript comes next.
  (fake-send :type "conversation_reset" :new_conversation_id (fake-uuid)
             :uuid (fake-uuid) :trigger "clear")
  (setq fake-id (fake-uuid) fake-before nil)
  (fake-system "background_tasks_changed" :tasks [])
  (fake-begin)
  (fake-done :local_command "clear")
  (fake-state (list message) "completed"))

(defun fake-reply (messages)
  "Answer MESSAGES of the user, all of them as one."
  (let* ((fake-said (mapconcat #'fake-text messages "\n"))
         (fake-turn t) (fake-last "") (fake-calls nil)
         (ids (mapcar (lambda (message) (plist-get message :uuid)) messages))
         (forms (cdr (or (seq-find (lambda (entry)
                                     (and (stringp (car entry))
                                          (string-match-p (car entry)
                                                          fake-said)))
                                   (fake-answers))
                         '(nil (error "No answer for this: %s" fake-said))))))
    (fake-state messages "started")
    (fake-begin :user_message_uuids (vconcat ids))
    ;; They have the id of the last one from now on.
    (fake-keep-message "user" (list :role "user"
                                    :content (fake-content messages))
                       (car (last ids)))
    (let ((stopped (catch 'fake-interrupt
                     (condition-case error
                         (progn (eval (cons 'progn forms) t) nil)
                       (error (fake-close)
                              (fake-say (error-message-string error))
                              nil)))))
      (fake-close)
      (pcase stopped
        ('nil (fake-done))
        ;; Some answers say themselves how they end.
        ('done)
        (_ (fake-stop)))
      (fake-state messages (if stopped "cancelled" "completed")))))

;;;; Requests

(defconst fake-info
  '( :commands [( :name "compact" :argumentHint "<what to keep>"
                  :description "Make the conversation shorter")
                ( :name "clear" :argumentHint ""
                  :description "Forget the conversation")
                ( :name "model" :argumentHint "<name>"
                  :description "Take another model")
                ( :name "deploy" :argumentHint "[where]"
                  :description "Put it on the server (project)")]
     :agents [( :name "Explore" :model "haiku"
                :description "Looks around in the code")
              (:name "Plan" :description "Makes plans")]
     :models [( :value "default" :resolvedModel "claude-opus-5-6"
                :displayName "Default (recommended)"
                :description "Opus 5.6, the most capable"
                :supportsEffort t :supportsAutoMode t
                :supportedEffortLevels ["low" "medium" "high" "xhigh" "max"])
              ( :value "sonnet" :resolvedModel "claude-sonnet-5-6"
                :displayName "Sonnet" :description "Sonnet 5.6, for each day"
                :supportsEffort t
                :supportedEffortLevels ["low" "medium" "high"])
              ( :value "haiku" :resolvedModel "claude-haiku-5-5"
                :displayName "Haiku" :description "Haiku 5.5, the quickest")])
  "What claude says of itself when it starts.")

(defun fake-in (seconds)
  "Return the time in SECONDS from now, as claude writes it."
  (format-time-string "%FT%TZ" (time-add nil seconds) t))

(defun fake-kept ()
  "Return the entries of the transcript as a table, by their ids."
  (let ((table (make-hash-table :test #'equal)))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix))
        (insert-file-contents (fake-transcript fake-id)))
      (while (not (eobp))
        (let ((entry (json-parse-string
                      (buffer-substring (point) (line-end-position))
                      :object-type 'plist)))
          (puthash (plist-get entry :uuid) entry table))
        (forward-line)))
    table))

(defun fake-asks-p (entry)
  "Return non-nil if ENTRY of a transcript is a message of the user."
  (if (equal (plist-get entry :type) "attachment")
      (equal (fake-get entry :attachment :type) "queued_command")
    (and (equal (plist-get entry :type) "user")
         (not (equal (fake-get entry :message :content 0 :type) "tool_result"))
         (not (string-prefix-p "[Request interrupted by user"
                               (fake-text entry))))))

(defun fake-rewind (target)
  "Forget the last message of the user if its id is TARGET, or say why not."
  (let* ((entries (fake-kept)) (entry (gethash fake-before entries)))
    (while (and entry (not (fake-asks-p entry)))
      (setq entry (gethash (fake-get entry :parentUuid) entries)))
    (cond ((and entry (member target
                              (list (fake-get entry :uuid)
                                    (fake-get entry :attachment :source_uuid))))
           (setq fake-before (fake-get entry :parentUuid))
           (list :rewound t :targetMessageUuid target
                 :removedUserMessageUuids (vector target)))
          ((gethash target entries)
           '(:rewound :false :error "stale target" :reason "stale_target"))
          (t '( :rewound :false :error "target not found"
                :reason "target_not_found")))))

(defun fake-default (name)
  "Return the usual answer to the request with NAME, ‘fake-asked’ has it."
  (pcase name
    ("initialize" (append (list :current_permission_mode fake-mode) fake-info))
    ("get_settings"
     (list :applied (list :model fake-model :effort fake-effort)))
    ("set_model"
     (let ((model (fake-get fake-asked :model)))
       (setq fake-model
             (or (seq-some (lambda (entry)
                             (and (equal (plist-get entry :value)
                                         (or model "default"))
                                  (plist-get entry :resolvedModel)))
                           (plist-get fake-info :models))
                 model)))
     nil)
    ("apply_flag_settings"
     (setq fake-effort (or (fake-get fake-asked :settings :effortLevel) "high"))
     nil)
    ("set_permission_mode"
     (setq fake-mode (fake-get fake-asked :mode))
     (list :mode fake-mode))
    ("set_cwd"
     (let ((old (fake-transcript fake-id))
           (path (file-truename (fake-get fake-asked :path))))
       (cond
        ((not (file-directory-p path))
         (list :status "rejected" :reason "not_found"
               :message (format "Couldn't find a directory at %s." path)))
        (fake-turn
         (list :status "rejected" :reason "busy"
               :message "A turn is in progress."))
        (t
         (setq default-directory (file-name-as-directory path))
         ;; What was said moves along, to where that of this project is.
         (let ((new (fake-transcript fake-id)))
           (when (and (file-exists-p old) (not (equal old new)))
             (make-directory (file-name-directory new) t)
             (rename-file old new)))
         (fake-begin)
         (fake-done :num_turns 0)
         (list :status "ok" :cwd path :changed t :transcript_relocated t)))))
    ("get_context_usage"
     '( :totalTokens 24000 :maxTokens 200000
        :categories [(:kind "system" :name "System prompt" :tokens 3000)
                     (:kind "tools" :name "System tools" :tokens 12000)
                     (:kind "messages" :name "Messages" :tokens 9000)
                     (:kind "free" :name "Free space" :tokens 176000)]))
    ("get_usage"
     (list :subscription_type "max"
           :rate_limits
           (list :five_hour (list :utilization 42 :resets_at (fake-in 7200))
                 :seven_day (list :utilization 7 :resets_at (fake-in 400000)))
           :session '(:total_cost_usd 0.25 :total_api_duration_ms 61000)))
    ("generate_session_title" (list :title "A Title From Claude"))
    ("interrupt"
     (let ((ids (mapcar (lambda (message) (plist-get message :uuid))
                        fake-line)))
       (append (list :still_queued (vconcat ids))
               (when (fake-get fake-asked :send_now)
                 (list :send_now
                       (if (member (fake-get fake-asked :message_uuid) ids)
                           "stopped"
                         "nothing_waiting"))))))
    ("cancel_async_message"
     (let ((message (seq-find (lambda (message)
                                (equal (plist-get message :uuid)
                                       (fake-get fake-asked :message_uuid)))
                              fake-line)))
       (setq fake-line (delq message fake-line))
       (list :cancelled (if message t :false))))
    ("rewind_conversation"
     (fake-rewind (fake-get fake-asked :target_message_uuid)))
    ("rewind_files" '(:canRewind t :filesChanged []))
    ("side_question" '(:response "Only **between us**: yes."))
    ("file_suggestions" '(:suggestions []))
    ("mcp_status" '(:mcpServers []))
    ("list_permission_rules" '(:state (:rules [])))
    ("get_skills_dialog" '(:skills []))
    ("get_hooks_listing" '(:hooks [] :eventCatalog []))
    ("get_memory_dialog" '(:files [] :folders []))
    ("get_plan" '(:plan ""))
    ("get_task_output" '(:output "" :truncated :false))
    (_ nil)))

(defun fake-obey (message)
  "Do what MESSAGE, a request, says, and answer it."
  (let* ((fake-asked (plist-get message :request))
         (name (plist-get fake-asked :subtype))
         (entry (assq (intern name) (fake-answers)))
         (id (plist-get message :request_id))
         (answer
          (condition-case error
              (list :subtype "success" :request_id id
                    :response (if entry (eval (cons 'progn (cdr entry)) t)
                                (fake-default name)))
            (error (list :subtype "error" :request_id id
                         :error (error-message-string error))))))
    (fake-send :type "control_response" :response answer)
    ;; Until a turn has begun there is nothing to stop.
    (when (and fake-turn (equal name "interrupt")
               (not (equal (fake-get answer :response :send_now)
                           "nothing_waiting")))
      (throw 'fake-interrupt t))))

;;;; All of it

(defun fake-talk ()
  "Do what Emacs says until it has nothing more to say."
  (fake-resume)
  (while t
    (if (null fake-line)
        (let ((request (fake-get (fake-hear) :request)))
          (when (and (equal (fake-get request :subtype) "initialize")
                     (seq-contains-p (fake-get request :sdkMcpServers) "emacs"))
            (fake-server "initialize")
            (fake-note 'tools (fake-get (fake-server "tools/list") :tools))))
      (eval (cons 'progn (cdr (assq 'begin (fake-answers)))) t)
      (when-let* ((message (car fake-line)))
        (if (fake-plain-p message) (fake-reply (fake-take))
          (pop fake-line)
          (cond ((eq (plist-get message :shouldQuery) :false)
                 ;; It is only told about that.
                 (fake-keep-message "user" (plist-get message :message)
                                    (plist-get message :uuid)))
                ((equal (fake-text message) "/clear") (fake-clear message))
                (t (fake-reply (list message)))))))))

(fake-note 'start fake-arguments
           (seq-filter (lambda (variable)
                         (string-match-p "CLAUDE\\|MAX_\\|BASH_" variable))
                       process-environment))

(if (member "--input-format" fake-arguments) (fake-talk)
  ;; It is asked for something else, like "claude mcp add".
  (let ((entry (assq (intern (or (car fake-arguments) "")) (fake-answers))))
    (when entry (princ (eval (cons 'progn (cdr entry)) t)))
    (kill-emacs 0)))

;;; fake-claude.el ends here
