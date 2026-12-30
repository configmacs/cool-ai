;;; cool-ai-claude.el --- The link to claude  -*- lexical-binding: t; -*-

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

;; The link between Emacs and the ‘claude’ command, the only backend there is.
;;
;; A link is one running claude and the pipe to it. Both sides write JSON, one
;; object per line. Emacs is the host of claude, as its own interface would be:
;; it answers when claude asks for permission, and it is asked for everything
;; that claude knows of the session. Emacs is also a server of tools for claude,
;; over the same pipe, so no ports, sockets or other programs are needed.
;;
;; Nothing in here shows anything, and nothing in here waits, but for
;; ‘cool-ai-link-wait’.
;;
;; - ‘cool-ai-link-start’ starts claude.
;; - ‘cool-ai-link-send’ sends a message of the user.
;; - ‘cool-ai-link-request’ asks claude to do something, or for something.
;; - ‘cool-ai-link-answer’ answers what claude asked.
;; - ‘cool-ai-link-close’ ends it.
;; - ‘cool-ai-link-ask’ does all of this for one question.
;;
;; JSON objects are property lists here, read them with ‘cool-ai-get’.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

;;;; Options

(defcustom cool-ai-program "claude"
  "The command that is run for Claude, a name or a file.
A name is looked for in the variable ‘exec-path’, and in the places
where claude is usually installed. It is a part of Claude Code, and
https://code.claude.com/docs says how to install that."
  :type 'string
  :group 'cool-ai)

(defcustom cool-ai-arguments nil
  "More arguments for the claude of every session."
  :type '(repeat string)
  :group 'cool-ai)

(defcustom cool-ai-environment nil
  "More environment variables for claude, each like \"NAME=VALUE\"."
  :type '(repeat string)
  :group 'cool-ai)

(defcustom cool-ai-log nil
  "If non-nil, keep everything claude and Emacs say in a buffer.
See the command ‘cool-ai-log’. This is for finding mistakes."
  :type 'boolean
  :group 'cool-ai)

(defconst cool-ai-log-buffer " *cool-ai log*"
  "Name of the buffer for ‘cool-ai-log’.")

(defconst cool-ai--foreign-variables
  '("CLAUDECODE" "CLAUDE_PID" "CLAUDE_EFFORT" "CLAUDE_CODE_CHILD_SESSION"
    "CLAUDE_CODE_SESSION_ID" "CLAUDE_CODE_MESSAGING_SOCKET"
    "CLAUDE_CODE_MESSAGING_TOKEN" "CLAUDE_CODE_CHILD_NOTES_DIR"
    "CLAUDE_CODE_SESSION_ATTENDED" "CLAUDE_CODE_STARTER_READS_FOLDER_SETTINGS"
    "CLAUDE_CODE_ENTRYPOINT" "CLAUDE_CODE_EXECPATH" "CLAUDE_CODE_SSE_PORT")
  "Variables that claude sets for the programs it runs.
They belong to another session when Emacs itself was started from
one, so they aren’t passed on.")

(defvar cool-ai--true-names (make-hash-table :test #'equal)
  "The real names of directories, by the names they were called.")

(defun cool-ai-true-name (file)
  "Return the real name of FILE, whatever link leads to its directory.
Claude calls files that, and so must Emacs where it compares names.
The disk is asked only once for each directory."
  (let* ((file (expand-file-name file))
         (directory (file-name-directory file)))
    (if (file-remote-p file) file
      (concat (with-memoization (gethash directory cool-ai--true-names)
                (file-name-as-directory (file-truename directory)))
              (file-name-nondirectory file)))))

(defun cool-ai-true-directory (directory)
  "Return the real name of DIRECTORY, with a slash at the end."
  (cool-ai-true-name (file-name-as-directory (expand-file-name directory))))

(defun cool-ai-buffer-file (&optional buffer)
  "Return the real name of the file in BUFFER, or nil without one."
  (let ((buffer (or buffer (current-buffer))))
    (when-let* ((name (buffer-local-value 'buffer-file-name buffer)))
      (expand-file-name
       (or (buffer-local-value 'buffer-file-truename buffer) name)))))

(defun cool-ai-config-directory ()
  "Return the directory where claude keeps its things."
  (let ((process-environment (append cool-ai-environment process-environment)))
    (file-name-as-directory (or (getenv "CLAUDE_CONFIG_DIR")
                                (expand-file-name "~/.claude")))))

;;;; JSON

(defun cool-ai-get (object &rest keys)
  "Return what is in OBJECT at KEYS, one after the other.
OBJECT is parsed JSON. A key is a keyword for an object, or a number
for an array. Return nil when there is no such thing, and for null
and false."
  (while (and keys object)
    (let ((key (pop keys)))
      (setq object
            (cond ((integerp key)
                   (and (vectorp object) (< -1 key (length object))
                        (aref object key)))
                  ((and (consp object) (keywordp (car object)))
                   (plist-get object key))))))
  (unless (memq object '(:null :false)) object))

(defun cool-ai-bool (value)
  "Return VALUE as a boolean of JSON."
  (if value t :false))

(defun cool-ai--json-clean-string (string)
  "Return STRING with every character that JSON can’t hold replaced."
  (apply #'string (mapcar (lambda (char)
                            (if (or (> char #x10ffff) (<= #xd800 char #xdfff))
                                #xfffd
                              char))
                          string)))

(defun cool-ai--json-clean (object)
  "Return OBJECT with all its strings made fit for JSON."
  (cond ((stringp object) (cool-ai--json-clean-string object))
        ((vectorp object) (vconcat (mapcar #'cool-ai--json-clean object)))
        ((consp object) (mapcar #'cool-ai--json-clean object))
        (t object)))

(defun cool-ai-json-encode (object)
  "Return OBJECT, as from ‘cool-ai-json-decode’, as a string of JSON.
The string is unibyte, encoded in UTF-8."
  (condition-case nil
      (json-serialize object)
    (error (json-serialize (cool-ai--json-clean object)))))

(defun cool-ai-json-decode (string)
  "Return the JSON in STRING as Lisp, or nil if it isn’t any.
Objects are property lists, arrays are vectors, and null and false
are the keywords ‘:null’ and ‘:false’."
  (condition-case nil
      (json-parse-string string :object-type 'plist)
    (error nil)))

(defun cool-ai-uuid ()
  "Return a new random UUID."
  (let ((digits (sha1 (format "%s%s%s%s" (random t) (float-time) (emacs-pid)
                              (random)))))
    (format "%s-%s-4%s-%x%s-%s"
            (substring digits 0 8) (substring digits 8 12)
            (substring digits 13 16)
            (logior 8 (logand 3 (string-to-number (substring digits 16 17) 16)))
            (substring digits 17 20) (substring digits 20 32))))

;;;; Links

(cl-defstruct (cool-ai-link (:constructor cool-ai-link--make) (:copier nil))
  "A running claude and what is known of it."
  (process nil :documentation "The process.")
  (directory nil :documentation "The directory it was started in.")
  (handler nil :documentation "Function called with the link, KIND and DATA.")
  (tools nil :documentation "The tools that Emacs has for it.")
  (instructions nil :documentation "What claude is told about the tools.")
  (info nil :documentation "What it said of itself when it started.")
  (init nil :documentation "What it said of the session at the last turn.")
  (session-id nil :documentation "The id of the conversation.")
  (pending (make-hash-table :test #'equal)
           :documentation "Functions that wait for answers, by request id.")
  (lines nil :documentation "Lines that weren’t handled yet.")
  (partial nil :documentation "Pieces of a line, not whole yet, last first.")
  (errors nil :documentation "Buffer with what it wrote as errors.")
  (closing nil :documentation "Non-nil once it was told to end."))

(defun cool-ai-link-live-p (link)
  "Return non-nil if claude runs at the other end of LINK."
  (and link (process-live-p (cool-ai-link-process link))))

(defun cool-ai-program (&optional need)
  "Return the file of the claude command, or nil if there is none.
With NEED non-nil signal an error then."
  (or (executable-find cool-ai-program)
      (and (not (file-name-absolute-p cool-ai-program))
           (seq-find #'file-executable-p
                     (mapcar (lambda (directory)
                               (expand-file-name cool-ai-program directory))
                             '("~/.local/bin" "~/.claude/local" "~/bin"
                               "/usr/local/bin" "/opt/homebrew/bin"
                               "~/.npm-global/bin" "~/.bun/bin"))))
      (and need (user-error "There is no ‘%s’ command, see the option \
‘cool-ai-program’" cool-ai-program))))

(defun cool-ai--log (direction string)
  "Add STRING, going in DIRECTION, to the log if there is one."
  (when cool-ai-log
    (with-current-buffer (get-buffer-create cool-ai-log-buffer)
      (save-excursion
        (goto-char (point-max))
        (insert (format-time-string "%H:%M:%S.%3N ") direction " "
                (string-trim-right (if (multibyte-string-p string) string
                                     (decode-coding-string string 'utf-8)))
                "\n")))))

(defun cool-ai-link--write (link object)
  "Send OBJECT over LINK."
  (when (cool-ai-link-live-p link)
    (let ((line (concat (cool-ai-json-encode object) "\n")))
      (cool-ai--log ">" line)
      (condition-case nil
          (process-send-string (cool-ai-link-process link) line)
        ;; It ended just now, the sentinel deals with that.
        (file-error nil)))))

(defun cool-ai-link-send (link content &rest more)
  "Send CONTENT as a message of the user over LINK, and return its id.
CONTENT is a string, or a vector of blocks as in the Messages API.
MORE are more keys and values for the message; :uuid sets the id."
  (let ((id (or (plist-get more :uuid) (cool-ai-uuid))))
    (cool-ai-link--write
     link `( :type "user"
             :message (:role "user" :content ,content)
             :parent_tool_use_id :null
             ,@(plist-put (copy-sequence more) :uuid id)))
    id))

(defun cool-ai-link-request (link request &optional callback)
  "Send REQUEST over LINK, something for claude itself to do.
REQUEST is an object with a :subtype. CALLBACK is called with the
answer and nil, or with nil and a message when it didn’t work.
Return the id of the request."
  (let ((id (cool-ai-uuid)))
    (if (not (cool-ai-link-live-p link))
        (when callback (funcall callback nil "Claude isn’t running"))
      (puthash id (or callback #'ignore) (cool-ai-link-pending link))
      (cool-ai-link--write link (list :type "control_request" :request_id id
                                      :request request)))
    id))

(defun cool-ai-link-answer (link id response)
  "Answer the request with ID that came over LINK with RESPONSE."
  (cool-ai-link--write
   link (list :type "control_response"
              :response (list :subtype "success" :request_id id
                              :response response))))

(defun cool-ai-link-refuse (link id message)
  "Answer the request with ID that came over LINK with the error MESSAGE."
  (cool-ai-link--write
   link (list :type "control_response"
              :response (list :subtype "error" :request_id id
                              :error message))))

(defun cool-ai-link-interrupt (link &optional callback)
  "Stop what claude is doing at the other end of LINK.
CALLBACK is as for ‘cool-ai-link-request’."
  (cool-ai-link-request link '(:subtype "interrupt") callback))

(defun cool-ai-link-close (link &optional now)
  "End the claude of LINK, but let it save first unless NOW is non-nil."
  (setf (cool-ai-link-closing link) t)
  (let ((process (cool-ai-link-process link)))
    (when (process-live-p process)
      (if now
          (delete-process process)
        (ignore-errors (process-send-eof process))
        (run-at-time 4 nil (lambda ()
                             (when (process-live-p process)
                               (delete-process process))))))))

;;;; The tools of Emacs

(defun cool-ai-link--tool-list (link)
  "Return the tools of LINK as claude wants to know them."
  (vconcat
   (mapcar
    (lambda (tool)
      (list :name (plist-get tool :name)
            :description (plist-get tool :description)
            :inputSchema (or (plist-get tool :schema)
                             '(:type "object" :properties nil))
            :annotations (list :title (or (plist-get tool :title)
                                          (plist-get tool :name))
                               :readOnlyHint (cool-ai-bool
                                              (plist-get tool :read-only)))
            :_meta '(:anthropic/alwaysLoad t)))
    (cool-ai-link-tools link))))

(defun cool-ai-link--serve (link id message)
  "Answer MESSAGE, a call for the tools of Emacs, request ID of LINK."
  (let* ((method (plist-get message :method))
         (call (plist-get message :id))
         (reply (lambda (key value)
                  (cool-ai-link-answer
                   link id (list :mcp_response
                                 (list :jsonrpc "2.0" :id call key value))))))
    (pcase method
      ((guard (null call))              ; Only a notice.
       (cool-ai-link-answer
        link id '(:mcp_response (:jsonrpc "2.0" :result nil :id 0))))
      ("initialize"
       (funcall reply :result
                (list :protocolVersion
                      (or (cool-ai-get message :params :protocolVersion)
                          "2025-06-18")
                      :capabilities '(:tools nil)
                      :serverInfo (list :name "emacs" :version emacs-version)
                      :instructions (or (cool-ai-link-instructions link) ""))))
      ("ping" (funcall reply :result nil))
      ("tools/list"
       (funcall reply :result (list :tools (cool-ai-link--tool-list link))))
      ("tools/call"
       (let* ((name (cool-ai-get message :params :name))
              (tool (seq-find (lambda (tool)
                                (equal (plist-get tool :name) name))
                              (cool-ai-link-tools link)))
              (answered nil)
              (done (lambda (content &optional failed)
                      (unless answered
                        (setq answered t)
                        (funcall reply :result
                                 (list :content
                                       (if (stringp content)
                                           (vector (list :type "text"
                                                         :text content))
                                         content)
                                       :isError (cool-ai-bool failed)))))))
         (if (null tool)
             (funcall done (format "Emacs has no tool named %s" name) t)
           ;; Outside of the process filter: a tool may take its time, and
           ;; C-g has to work.
           (run-at-time
            0 nil
            (lambda ()
              (condition-case error
                  (funcall (plist-get tool :function)
                           (cool-ai-get message :params :arguments) done
                           (cool-ai-get message :params :_meta
                                        :claudecode/toolUseId))
                (quit (funcall done "The user stopped this with C-g" t))
                (error (funcall done (error-message-string error) t))))))))
      (_ (funcall reply :error (list :code -32601
                                     :message "Method not found"))))))

;;;; Reading

(defun cool-ai-link--emit (link kind data)
  "Tell the handler of LINK about DATA of KIND."
  (when-let* ((handler (cool-ai-link-handler link)))
    (condition-case error
        (funcall handler link kind data)
      ((debug error)
       (cool-ai--log "!" (format "%s: %S" (error-message-string error) data))
       (message "cool-ai: %s" (error-message-string error))))))

(defun cool-ai-link--response (link message)
  "Hand the answer in MESSAGE to the function in LINK that waits for it."
  (let* ((response (plist-get message :response))
         (id (plist-get response :request_id))
         (callback (gethash id (cool-ai-link-pending link))))
    (when callback
      (remhash id (cool-ai-link-pending link))
      (if (equal (plist-get response :subtype) "success")
          (funcall callback (cool-ai-get response :response) nil)
        (funcall callback nil (or (cool-ai-get response :error) "Failed"))))))

(defun cool-ai-link--dispatch (link message)
  "Do what MESSAGE, which came over LINK, says."
  (pcase (plist-get message :type)
    ("control_response" (cool-ai-link--response link message))
    ("control_request"
     (let ((id (plist-get message :request_id))
           (request (plist-get message :request)))
       (pcase (plist-get request :subtype)
         ("mcp_message"
          (cool-ai-link--serve link id (plist-get request :message)))
         ((or "can_use_tool" "elicitation")
          (if (cool-ai-link-handler link)
              (cool-ai-link--emit link 'ask (list :id id :request request))
            (cool-ai-link-answer
             link id '(:behavior "deny" :message "Nobody is there to ask"))))
         (_ (cool-ai-link-refuse link id "Emacs doesn’t know this request")))))
    ("control_cancel_request"
     (cool-ai-link--emit link 'cancel (plist-get message :request_id)))
    ("keep_alive" nil)
    (type
     (when-let* ((id (cool-ai-get message :session_id)))
       (setf (cool-ai-link-session-id link) id))
     (when (and (equal type "system")
                (equal (plist-get message :subtype) "init"))
       (setf (cool-ai-link-init link) message))
     (cool-ai-link--emit link 'message message))))

(defun cool-ai-link--filter (link string)
  "Read STRING, the next output of the claude of LINK."
  (if (not (string-search "\n" string))
      (push string (cool-ai-link-partial link))
    (let ((lines (split-string
                  (apply #'concat
                         (nreverse (cons string (cool-ai-link-partial link))))
                  "\n")))
      (setf (cool-ai-link-partial link) (last lines)
            (cool-ai-link-lines link) (nconc (cool-ai-link-lines link)
                                             (butlast lines)))
      ;; A handler that waits gets here again, and goes on with the same
      ;; lines, so the order stays right.
      (while (cool-ai-link-lines link)
        (let ((line (pop (cool-ai-link-lines link))))
          (unless (equal line "")
            (cool-ai--log "<" line)
            (when-let* ((message (cool-ai-json-decode line)))
              (with-demoted-errors "cool-ai: %S"
                (cool-ai-link--dispatch link message)))))))))

(defun cool-ai-link-error-text (link)
  "Return what the claude of LINK wrote as errors, or nil for nothing."
  (when (buffer-live-p (cool-ai-link-errors link))
    (let ((text (with-current-buffer (cool-ai-link-errors link)
                  (string-trim (buffer-string)))))
      (unless (string-empty-p text) text))))

(defun cool-ai-link--ended (link process)
  "Clean up after PROCESS, the claude of LINK, ended."
  (let ((text (cool-ai-link-error-text link))
        (waiting nil))
    (when (buffer-live-p (cool-ai-link-errors link))
      (kill-buffer (cool-ai-link-errors link)))
    (maphash (lambda (_id callback) (push callback waiting))
             (cool-ai-link-pending link))
    (clrhash (cool-ai-link-pending link))
    (dolist (callback waiting)
      (with-demoted-errors "cool-ai: %S"
        (funcall callback nil (or text "Claude ended"))))
    (cool-ai-link--emit link 'exit
                        (list :code (process-exit-status process)
                              :text text
                              :expected (cool-ai-link-closing link)))))

;;;; Starting

(defun cool-ai-link--environment (more)
  "Return the environment for claude, with the variables in MORE."
  (append more cool-ai-environment
          (seq-remove (lambda (variable)
                        (member (car (split-string variable "="))
                                cool-ai--foreign-variables))
                      process-environment)))

(cl-defun cool-ai-link-start (&key directory arguments environment handler tools
                                   instructions initialize ready)
  "Start claude in DIRECTORY and return the link to it.
ARGUMENTS and ENVIRONMENT are more of those for it.

HANDLER is called with the link, a KIND and DATA. The kinds are:

  message   DATA is something claude says, an object with a :type.
  ask       DATA has the :id and the :request of something claude wants
            to know, answer it with ‘cool-ai-link-answer’.
  cancel    DATA is the id of such a request that is void now.
  exit      claude ended. DATA has its :code, the :text of its errors,
            and :expected, non-nil if it was told to.

TOOLS are the tools that Emacs has for claude, each a property list
with a :name, a :description, a :schema for its arguments,
:read-only, and a :function. The function is called with the
arguments, a function DONE, and the id of the tool call. It calls
DONE with the result, a string or a vector of blocks, and with
non-nil as the second argument if it failed. INSTRUCTIONS are what
claude is told about the tools.

INITIALIZE has more keys and values for the first request. READY is
called with the link and an error or nil when that was answered."
  (let* ((program (cool-ai-program t))
         (default-directory
          (file-name-as-directory
           (expand-file-name (or directory default-directory))))
         (process-environment (cool-ai-link--environment environment))
         (process-connection-type nil)
         (link (cool-ai-link--make :directory default-directory
                                   :handler handler :tools tools
                                   :instructions instructions))
         (errors (generate-new-buffer " *cool-ai errors*" t)))
    (setf (cool-ai-link-errors link) errors)
    (setf (cool-ai-link-process link)
          (make-process
           :name "claude" :buffer nil :noquery t
           :connection-type 'pipe :coding 'no-conversion
           :stderr errors
           :command `( ,program "--output-format" "stream-json" "--verbose"
                       "--input-format" "stream-json"
                       "--include-partial-messages"
                       ,@arguments)
           :filter (lambda (_process string) (cool-ai-link--filter link string))
           :sentinel (lambda (process _event)
                       (unless (process-live-p process)
                         (cool-ai-link--ended link process)))))
    (when-let* ((process (get-buffer-process errors)))
      (set-process-query-on-exit-flag process nil)
      (set-process-sentinel process #'ignore))
    (cool-ai-link-request
     link `( :subtype "initialize" :hooks nil
             :sdkMcpServers ,(if tools ["emacs"] [])
             ,@initialize)
     (lambda (info error)
       (setf (cool-ai-link-info link) info)
       (when ready (funcall ready link error))))
    link))

;;;; One question

(defconst cool-ai-link-plain-arguments
  '("--no-session-persistence" "--setting-sources" "" "--strict-mcp-config")
  "Arguments for a claude that knows nothing but what it is told.")

(cl-defun cool-ai-link-ask (prompt done &key model effort system tools directory
                                   on-text link keep environment)
  "Ask claude PROMPT and call DONE with the answer and an error or nil.
MODEL and EFFORT are those to use, SYSTEM is the system prompt, and
TOOLS is the list of the names of the tools it may use, none by
default. It works in DIRECTORY, by default one for temporary files.
ON-TEXT is called with the text so far each time there is more of it.
LINK is a link to use, instead of starting claude just for this. If
KEEP is non-nil, claude doesn’t end after the answer, so that it can
be asked more over the link. ENVIRONMENT is a list of more variables
for it. Return the link."
  (let* ((text "")
         (problem nil)
         (finished nil)
         (own (not (or link keep)))
         (finish (lambda (answer error)
                   (unless finished
                     (setq finished t)
                     (when own (cool-ai-link-close link t))
                     (funcall done answer error))))
         (handler
          (lambda (_link kind data)
            (pcase kind
              ('ask (cool-ai-link-answer
                     link (plist-get data :id)
                     '(:behavior "deny" :message "Answer without this")))
              ('exit (funcall finish nil (or (plist-get data :text)
                                             "Claude ended")))
              ('message
               (pcase (plist-get data :type)
                 ("stream_event"
                  (when-let* ((more (cool-ai-get data :event :delta :text)))
                    (setq text (concat text more))
                    (when on-text (funcall on-text text))))
                 ;; What claude says itself then is for a terminal.
                 ("assistant"
                  (when (equal (plist-get data :error) "authentication_failed")
                    (setq problem "Claude isn’t logged in, M-x cool-ai-login \
does that")))
                 ("result"
                  (if (cool-ai-get data :is_error)
                      (funcall finish nil
                               (or problem (cool-ai-get data :result)
                                   (cool-ai-get data :errors 0) "Failed"))
                    (funcall finish (or (cool-ai-get data :result) text)
                             nil)))))))))
    (if link
        (setf (cool-ai-link-handler link) handler)
      (setq link (cool-ai-link-start
                  :directory (or directory temporary-file-directory)
                  :handler handler
                  :environment environment
                  :arguments
                  `(,@cool-ai-link-plain-arguments
                    "--tools" ,(string-join tools ",")
                    ,@(when tools (list "--allowedTools"
                                        (string-join tools ",")))
                    ,@(when model (list "--model" model))
                    ,@(when effort (list "--effort" effort))
                    ,@(when system (list "--system-prompt" system))))))
    (cool-ai-link-send link prompt)
    link))

(defun cool-ai-link-wait (start)
  "Call START with a function and wait until that was called.
START calls it with an answer and an error or nil, as DONE of
‘cool-ai-link-ask’, and returns a link. Return the answer, or signal
the error. \\`C-g' stops waiting and ends the link."
  (let* ((result nil)
         (link (funcall start (lambda (answer error)
                                (setq result (list answer error))))))
    (unwind-protect
        (while (null result)
          (accept-process-output (cool-ai-link-process link) 0.1)
          (redisplay))
      (unless result (cool-ai-link-close link t)))
    (if (cadr result)
        (error "cool-ai: %s" (cadr result))
      (car result))))

(provide 'cool-ai-claude)
;;; cool-ai-claude.el ends here
