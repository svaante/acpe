;;; acpe.el --- Agent Client Protocol for Emacs  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Daniel Pettersson <daniel@dpettersson.net>
;; Maintainer: Daniel Pettersson <daniel@dpettersson.net>
;; Created: 2026
;; License: GPL-3.0-or-later
;; Version: 0.1.0
;; Homepage: https://github.com/svaante/acpe
;; Package-Requires: ((emacs "29.1") (jsonrpc "1.0.25"))

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Acpe is an Agent Client Protocol (ACP) client for Emacs.
;;
;; Usage:
;;   Customize `acpe-command' to your-favorite-acp-server
;;   * M-x acpe to start a session in the current project
;;   * M-x acpe-list to show all sessions
;;

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'diff-mode)
(require 'eieio)
(require 'jsonrpc)
(require 'map)
(require 'project)
(require 'pulse)
(require 'server)
(require 'shr)
(require 'url-util)


;;; Customization

(defgroup acpe nil
  "Agent Client Protocol for Emacs."
  :prefix "acpe-"
  :group 'tools)

(defcustom acpe-command nil
  "Shell command used to start the ACP agent."
  :type '(choice (string :tag "Command") (const :tag "None" nil)))

(defcustom acpe-tool-call-functions
  (list #'acpe-dirtrack #'acpe-prtrack)
  "Functions called for each tool call and tool call update.
Each function is called with the connection and the tool call's data
so far, a plist with keys such as :rawInput, :rawOutput and :locations.
Use it to follow the agent around, or to pick things out of tool calls
and keep them in `acpe-info'."
  :type 'hook)

(defcustom acpe-dirtrack-functions
  (list #'acpe--dirtrack-same-repository)
  "Functions deciding whether `acpe-dirtrack' should follow a directory.
Each function is called with the connection and the absolute directory
name, which ends in a slash.  The directory is followed only if all
functions return non-nil."
  :type 'hook)

(defcustom acpe-session-store-file
  (locate-user-emacs-file "acpe-sessions.eld")
  "File where acpe stores known session IDs for later resume."
  :type 'file)

(defcustom acpe-scratch-directory temporary-file-directory
  "Working directory used for scratch ACP sessions."
  :type 'directory)

(defcustom acpe-system-prompt #'acpe-default-system-prompt
  "Text appended to the agent's system prompt.
A string, a function called with the connection that returns a string,
or nil for none.  Only sent to agents that support system prompts."
  :type '(choice string function (const :tag "None" nil)))

(defcustom acpe-markdown-command "pandoc --from markdown --to html"
  "Shell command to convert markdown to HTML.  Nil for raw text."
  :type '(choice string (const nil)))

(defcustom acpe-finished-hook '(acpe-notify-finished)
  "Hook run after the agent completes its response.
Called with the connection as argument."
  :type 'hook)

(defcustom acpe-output-hook '(acpe-smart-scroll)
  "Hook run in the prompt buffer after output is inserted."
  :type 'hook
  :options '(acpe-smart-scroll))

(defcustom acpe-permission-hook '(acpe-notify-permission)
  "Hook run when the agent requests permission to perform action.
Called with the connection as argument."
  :type 'hook)


;;; Notifications

(declare-function notifications-notify "notifications")

(defun acpe--notify (conn body)
  "Show desktop notification BODY for CONN.
Do nothing if CONN's buffer is visible in a focused frame."
  (unless (when-let* ((buffer (acpe--output-buffer conn))
                      (window (get-buffer-window buffer 'visible)))
            (frame-focus-state (window-frame window)))
    (let ((title (format "acpe: %s" (or (acpe--title conn)
                                        (acpe--agent-name conn)))))
      (cond ((featurep 'dbusbind)
             (require 'notifications)
             (notifications-notify :title title :body body :app-name "Emacs"))
            (t (message "%s: %s" title body))))))

(defun acpe-notify-finished (conn)
  "Notify that the agent on CONN finished.  For `acpe-finished-hook'."
  (acpe--notify conn "Finished"))

(defun acpe-notify-permission (conn)
  "Notify that the agent on CONN needs permission.
For `acpe-permission-hook'."
  (acpe--notify conn "Permission requested"))


;;; Connection

(defvar acpe--connections nil
  "List of active ACP connections.")

(defvar-local acpe--connection nil
  "Buffer-local `acpe-connection' for prompt and control buffers.")

(defclass acpe-connection (jsonrpc-process-connection)
  ((agent-name
    :accessor acpe--agent-name :initarg :agent-name :initform "unknown"
    :documentation "Name of the agent.")
   (capabilities
    :accessor acpe--capabilities :initform nil
    :documentation "Agent capabilities from initialize response.")
   (steering-p
    :accessor acpe--steering-p :initform nil
    :documentation "Non-nil if the agent accepts `_session/steering'.")
   (session-id
    :accessor acpe--session-id :initform nil
    :documentation "Current session identifier.")
   (initialized-p
    :accessor acpe--initialized-p :initform nil
    :documentation "Non-nil after successful initialization.")
   (working-directory
    :accessor acpe--working-directory :initarg :working-directory
    :initform nil
    :documentation "Project root used as session working directory.")
   (slash-commands
    :accessor acpe--slash-commands :initform nil
    :documentation "Slash commands provided by the agent.")
   (output-buffer
    :accessor acpe--output-buffer :initform nil
    :documentation "Buffer for displaying agent interaction.")
   (cancelling
    :accessor acpe--cancelling :initform nil
    :documentation "Non-nil while awaiting for cancel notification.")
   (pending-permissions
    :accessor acpe--pending-permissions :initform nil
    :documentation "List of deferred permission requests awaiting user response.")
   (config-options
    :accessor acpe--config-options :initform nil
    :documentation "Config options provided by the agent (list of PLISTs).")
   (title
    :accessor acpe--title :initform nil
    :documentation "Session title provided by the agent.")
   (last-prompt
    :accessor acpe--last-prompt :initform nil
    :documentation "Most recent prompt sent to the agent.")
   (usage
    :accessor acpe--usage :initform nil
    :documentation "Cons (USED . SIZE) from usage_update.")
   (updated
    :accessor acpe--updated :initform nil
    :documentation "Time of last message to or from the agent.")
   (waiting
    :accessor acpe--waiting :initform nil
    :documentation "Time since the session has been waiting on the user, or nil.
Set when a turn finishes or a permission is requested, cleared when the
user replies, cancels or calls `acpe-dismiss'.")
   (info
    :accessor acpe-info :initform nil
    :documentation "Plist of information gathered about the session.
Values are strings, shown in the header line and session list.  See
`acpe-tool-call-functions'."))
  :documentation "ACP connection to a coding agent.")


;;; Transport

(cl-defmethod initialize-instance :after ((conn acpe-connection) _slots)
  "Install newline-framed process filter on CONN."
  (when-let* ((proc (ignore-errors (jsonrpc--process conn))))
    (set-process-filter proc #'acpe--process-filter)))

(defun acpe--process-filter (proc string)
  "Newline-framed JSON process filter; parse STRING arriving on PROC."
  (when (buffer-live-p (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      (let ((conn (process-get proc 'jsonrpc-connection))
            (inhibit-read-only t)
            messages)
        (save-excursion
          (goto-char (process-mark proc))
          (insert string)
          (set-marker (process-mark proc) (point)))
        ;; Extract complete lines and parse each as a JSON message.
        (goto-char (point-min))
        (while (search-forward "\n" nil t)
          (let* ((end (point))
                 (line (buffer-substring-no-properties (point-min)
                                                       (1- end))))
            (delete-region (point-min) end)
            (goto-char (point-min))
            (unless (string-blank-p line)
              (condition-case err
                  (let ((msg (json-parse-string
                              line
                              :object-type 'plist
                              :null-object nil
                              :false-object :json-false)))
                    (push (plist-put msg :jsonrpc-json line) messages))
                (error
                 (message "[acpe] JSON parse error: %s" (cdr err)))))))
        (set-marker (process-mark proc) (point-max))
        (dolist (msg (nreverse messages))
          (run-at-time 0 nil (lambda (msg)
                               (with-temp-buffer
                                 (jsonrpc-connection-receive conn msg)))
                       msg))))))

(cl-defmethod jsonrpc-connection-send ((conn acpe-connection)
                                       &rest args
                                       &key id method _params
                                       (result nil result-supplied-p)
                                       error _partial)
  "Send ARGS to CONN using newline-delimited framing."
  (cl-block jsonrpc-connection-send
    ;; Intercept deferred permission replies: store them for the user to
    ;; respond to via `acpe-accept' or `acpe-cancel'.
    (when (and result-supplied-p (plist-get result :acpe-deferred))
      (setf (acpe--pending-permissions conn)
            (append (acpe--pending-permissions conn)
                    (list (list :id id :method method :deferred result))))
      (unless (acpe--waiting conn)
        (setf (acpe--waiting conn) (current-time)))
      (acpe--update-permission-queue-positions conn)
      (cl-return-from jsonrpc-connection-send))
    (when method
      (setq args
            (plist-put
             args :method
             (cond ((keywordp method) (substring (symbol-name method) 1))
                   ((symbolp method) (symbol-name method))
                   (t method)))))
    (let* ((kind (cond ((or result-supplied-p error) 'reply)
                       (id 'request)
                       (t 'notification)))
           (converted (jsonrpc-convert-to-endpoint conn args kind))
           (json (json-serialize converted
                                 :null-object nil
                                 :false-object :json-false)))
      (setf (acpe--updated conn) (current-time))
      (process-send-string (jsonrpc--process conn) (concat json "\n"))
      (jsonrpc--event conn 'client
                      :json json
                      :kind kind
                      :message args
                      :foreign-message converted))))


;;; Request and notification dispatch

(cl-defgeneric acpe-handle-request (_conn method &rest _params)
  "Handle request METHOD from CONN.  Return result or signal `jsonrpc-error'."
  (jsonrpc-error "Method not found: %s" method))

(cl-defgeneric acpe-handle-notification (_conn _method &rest _params)
  "Handle notification METHOD from CONN."
  nil)

(cl-defmethod acpe-handle-request :before (conn _method &rest _params)
  (setf (acpe--updated conn) (current-time)))

(cl-defmethod acpe-handle-notification :before (conn _method &rest _params)
  (setf (acpe--updated conn) (current-time)))


;;; Buffer content

(defun acpe--buffer-text (&optional start end)
  "Return buffer text, or lines START to END (1-based)."
  (if (and start end)
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- start))
        (let ((beg (point)))
          (forward-line (- end (1- start)))
          (buffer-substring-no-properties beg (point))))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun acpe--file-text (path &optional start end)
  "Return text of PATH from live buffer or disk, lines START to END if given."
  (if-let* ((buffer (find-buffer-visiting path)))
      (with-current-buffer buffer (acpe--buffer-text start end))
    (when (file-exists-p path)
      (with-temp-buffer
        (insert-file-contents path)
        (acpe--buffer-text start end)))))

(defun acpe--insert-file (path &optional start end)
  "Return an ACP resource block for PATH, lines START to END (1-based)."
  (when-let* ((text (acpe--file-text path start end)))
    `( :type "resource"
       :resource ( :uri ,(concat "file://" path
                                 (when start
                                   (format "#L%d:%d" start end)))
                   :text ,text
                   :mimeType "text/plain"))))

(defun acpe--insert-buffer (&optional buffer start end)
  "Return an ACP resource block for BUFFER (default current), lines START to END."
  (with-current-buffer (or buffer (current-buffer))
    `( :type "resource"
       :resource ( :uri ,(concat "emacs://buffer/"
                                 (url-hexify-string (buffer-name))
                                 (when start
                                   (format "#L%d:%d" start end)))
                   :text ,(acpe--buffer-text start end)
                   :mimeType "text/plain"))))


;;; Permission request

(cl-defmethod acpe-handle-request (conn (_method (eql session/request_permission))
                                        &key sessionId options toolCall &allow-other-keys)
  "Handle permission request OPTIONS on CONN for SESSIONID."
  (unless (equal sessionId (acpe--session-id conn))
    (jsonrpc-error "Unknown session: %s" sessionId))
  (if (acpe--cancelling conn)
      '(:outcome (:outcome "cancelled"))
    (when-let* ((content (plist-get toolCall :content)))
      (cl-loop for block across content do
               (when-let* ((diff (acpe--extract-diff block)))
                 (acpe--show-diff conn diff))
               (when-let* (((equal (plist-get toolCall :kind) "switch_mode"))
                           (plan (acpe--extract-plan block)))
                 (acpe--show-plan conn plan))))
    ;; Return a sentinel plist; jsonrpc-connection-send will defer
    ;; this reply.  Always store :toolCallId so the permission queue
    ;; can do a live buffer lookup later (session/update may not have
    ;; rendered the tool call yet when this request arrives).
    (run-hook-with-args 'acpe-permission-hook conn)
    `( :acpe-deferred t
       :options ,(append options nil)
       :toolCallId ,(plist-get toolCall :toolCallId))))


;;; Prompt vars

(defconst acpe--input-prompt "> "
  "Input prompt string for `acpe-prompt-mode'.")

(defvar-local acpe--output-end nil
  "Marker before the input prompt; insertion-type t advances it past inserts.")

(defvar-local acpe--turn-start nil
  "Marker where output of the last prompt sent from this buffer starts.")

(defvar acpe--prompt-overlay-arrow nil
  "`acpe-prompt-mode' marker for `overlay-arrow-variable-list'.")


;;; Inbound notifications

(defun acpe--update-permission-queue-positions (conn)
  "Move the overlay arrow to the first pending permission on CONN, or hide it."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (force-mode-line-update) ; put or remove ? from mode-line
      (if-let* ((first (car (acpe--pending-permissions conn))))
          (when-let* ((id (plist-get (plist-get first :deferred) :toolCallId)))
            ;; Find our tool call line
            (save-excursion
              (goto-char (point-min))
              (when-let* ((match (text-property-search-forward
                                  'acpe-tool-call-id id #'equal))
                          (tool-data (get-text-property (prop-match-beginning match)
                                                        'acpe-tool-call-data)))
                (goto-char (1+ (prop-match-beginning match)))
                (move-marker acpe--prompt-overlay-arrow (line-beginning-position))
                (pulse-momentary-highlight-one-line)
                (message "Permission requested for %s %s"
                         (plist-get tool-data :title)
                         (substitute-command-keys
                          "\\<acpe-control-mode-map>(\
`\\[acpe-accept]' to accept, \
`\\[acpe-cancel]' to cancel)")))))
        (when (markerp acpe--prompt-overlay-arrow)
          (set-marker acpe--prompt-overlay-arrow nil))))))

(defun acpe--output-end-get (conn prop)
  "Return text property PROP at the last output position in CONN's buffer."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (> acpe--output-end (point-min))
        (get-text-property (1- acpe--output-end) prop)))))

(cl-defmethod acpe-handle-notification (conn (_method (eql session/update))
                                             &key sessionId update &allow-other-keys)
  "Handle session/update UPDATE from CONN for SESSIONID."
  (when (equal sessionId (acpe--session-id conn))
    (pcase (plist-get update :sessionUpdate)
      ("available_commands_update"
       (setf (acpe--slash-commands conn)
             (append (plist-get update :availableCommands) nil)))
      ("config_option_update"
       (setf (acpe--config-options conn)
             (append (plist-get update :configOptions) nil))
       (acpe--prompt-update-mode-line conn))
      ("current_mode_update"
       (when-let* ((opt (cl-find "mode" (acpe--config-options conn)
                                 :key (lambda (o) (plist-get o :id))
                                 :test #'equal)))
         (setf (plist-get opt :currentValue) (plist-get update :currentModeId))
         (acpe--prompt-update-mode-line conn)))
      ("user_message_chunk"
       (acpe--flush-thought-chunks conn)
       (acpe--flush-message-chunks conn)
       (when-let* ((content (plist-get update :content))
                   ((equal (plist-get content :type) "text"))
                   (text (plist-get content :text)))
         (unless (acpe--output-end-get conn 'acpe-user-message)
           (acpe--prompt-insert
            conn "\n" (propertize acpe--input-prompt
                                  'font-lock-face 'comint-highlight-prompt)))
         (acpe--prompt-insert
          conn (propertize text
                           'font-lock-face 'comint-highlight-input
                           'acpe-user-message t))))
      ("agent_thought_chunk"
       (acpe--flush-message-chunks conn)
       (when-let* ((content (plist-get update :content))
                   ((equal (plist-get content :type) "text"))
                   (text (plist-get content :text)))
         (let* ((pending-p (acpe--output-end-get conn 'acpe-thought-pending))
                (invisible (cond ((not pending-p) 'acpe-detail)
                                 ((acpe--output-end-get conn 'invisible)))))
           (unless pending-p
             (acpe--prompt-insert conn "\n" (acpe--render-thought-line))
             (setq text (concat "\n" text)))
           (acpe--prompt-insert
            conn (propertize text
                             'font-lock-face 'shadow
                             'acpe-thought-pending t
                             'acpe-detail t
                             'acpe-details t
                             'invisible invisible)))))
      ("agent_message_chunk"
       (acpe--flush-thought-chunks conn)
       (when-let* ((content (plist-get update :content))
                   ((equal (plist-get content :type) "text"))
                   (text (plist-get content :text)))
         (unless (acpe--output-end-get conn 'acpe-message-chunk)
           ;; Separate message from preceding tool call or user
           ;; message with a blank line
           (let ((sep (if (or (acpe--output-end-get conn 'acpe-tool-call-id)
                              (acpe--output-end-get conn 'acpe-user-message))
                          "\n\n"
                        "\n")))
             (acpe--prompt-insert conn (propertize sep 'acpe-message-chunk t))))
         (acpe--prompt-insert conn (propertize text
                                               'acpe-message-chunk t
                                               'acpe-message-raw t))
         (when acpe-markdown-command
           (acpe--render-message-chunks conn))))
      ("tool_call"
       (acpe--flush-thought-chunks conn)
       (acpe--flush-message-chunks conn)
       (thread-last `( :toolCallId ,(plist-get update :toolCallId)
                       :status ,(or (plist-get update :status) "pending")
                       :title ,(or (plist-get update :title) "tool")
                       :kind ,(plist-get update :kind)
                       :rawInput ,(plist-get update :rawInput))
                    (acpe--render-tool-call-line)
                    (concat "\n")
                    (acpe--prompt-insert conn))
       (run-hook-with-args 'acpe-tool-call-functions conn update)
       ;; Retry permission positioning now that tool_call is rendered.
       (acpe--update-permission-queue-positions conn))
      ("tool_call_update"
       ;; Terminal output is a snapshot of the command output
       (when-let* ((output (thread-first update
                                         (plist-get :_meta)
                                         (plist-get :terminal_output)
                                         (plist-get :data))))
         (setq update (cl-list* :rawOutput output update)))
       (run-hook-with-args 'acpe-tool-call-functions conn
                           (or (when-let* ((id (plist-get update :toolCallId)))
                                 (apply #'acpe--update-tool-call conn id update))
                               update)))
      ("usage_update"
       (when-let* ((used (plist-get update :used))
                   (size (plist-get update :size)))
         (setf (acpe--usage conn) (cons used size))
         (acpe--prompt-update-mode-line conn)))
      ("session_info_update"
       (when-let* (((not (acpe--title conn)))
                   (title (plist-get update :title)))
         (setf (acpe--title conn) title)
         (acpe--prompt-update-mode-line conn)))
      ("notice"
       (acpe--flush-thought-chunks conn)
       (acpe--flush-message-chunks conn)
       (acpe--prompt-insert
        conn "\n"
        (propertize (concat (plist-get update :title)
                            (when-let* ((description (plist-get update :description)))
                              (concat ": " description)))
                    'font-lock-face (pcase (plist-get update :severity)
                                      ("error"   'error)
                                      ("warning" 'warning)
                                      (_         'shadow)))))
      ("plan"
       (acpe--flush-thought-chunks conn)
       (acpe--flush-message-chunks conn)
       ;; TODO Figure out what to do on plan
       )))
  nil)


;;; Tool call functions

(defun acpe--dirtrack-command (command)
  "Return the absolute directory of the first `cd' in COMMAND, or nil.
The first `cd' is where the work happens; later ones are usually the
agent changing back."
  (when (and (stringp command)
             (string-match
              (rx (or bos (any ";&|\n"))
                  (* space)
                  (* (+ (any alnum "_")) "=" (* (not space)) (+ space))
                  "cd" (+ space)
                  (or (seq ?\" (group (+ (not ?\"))) ?\")
                      (seq ?' (group (+ (not ?'))) ?')
                      (group (+ (not (any space ";&|()")))))
                  (* space) (or (any ";&|\n") eos))
              command))
    (let ((dir (or (match-string 1 command)
                   (match-string 2 command)
                   (match-string 3 command))))
      (when (file-name-absolute-p dir)
        dir))))

;; Like shell.el, try to figure out where the f the agent went
(defun acpe-dirtrack (conn data)
  "Make CONN's prompt buffer `default-directory' follow the agent.
The directory is taken from the first of tool call DATA's locations,
or else from the first `cd' in its command, so commands like `shell',
`find-file' and `vc-dir' start where the agent is doing its work, such
as a worktree.  For `acpe-tool-call-functions'."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when-let* ((dir
                   (if-let* ((path (plist-get (car (append (plist-get data :locations) nil))
                                              :path)))
                       (if (file-directory-p path)
                           path
                         (file-name-directory path))
                     (acpe--dirtrack-command
                      (plist-get (plist-get data :rawInput) :command))))
                  (dir (file-name-as-directory (expand-file-name dir)))
                  ((not (equal dir default-directory)))
                  ((file-directory-p dir))
                  ((run-hook-with-args-until-failure 'acpe-dirtrack-functions
                                                     conn dir)))
        (setq default-directory dir)))))

(defun acpe--dirtrack-same-repository (conn dir)
  "Return non-nil if DIR is inside CONN's working directory or repository.
DIR is in the repository if it shares its git common directory with
the working directory, as worktrees of the same repository do."
  (cl-labels ((common-dir (dir)
                (let ((default-directory dir))
                  (with-temp-buffer
                    (when (eql (ignore-errors
                                 (process-file "git" nil t nil
                                               "rev-parse" "--git-common-dir"))
                               0)
                      (file-name-as-directory
                       (expand-file-name (string-trim (buffer-string)) dir)))))))
    (let ((working-dir (acpe--working-directory conn)))
      (or (file-in-directory-p dir working-dir)
          (when-let* ((common (common-dir working-dir)))
            (equal common (common-dir dir)))))))

(defun acpe-prtrack (conn data)
  "Store the pull request a tool call DATA links to in CONN's info.
Look for a pull or merge request URL in the output of commands that
create, check out, view or push to one, and add a button browsing it
to the :prs string in `acpe-info', most recent first.
For `acpe-tool-call-functions'."
  (when-let* ((command (plist-get (plist-get data :rawInput) :command))
              ((stringp command))
              ((string-match-p
                (rx (or (seq "gh" (+ space) "pr" (+ space)
                             (or "create" "checkout" "view"))
                        (seq "glab" (+ space) "mr" (+ space)
                             (or "create" "checkout" "view"))
                        (seq "git" (+ space) "push"))
                    word-end)
                command))
              (output (plist-get data :rawOutput))
              (output (format "%s" output))
              ((string-match
                (rx "https://" (+ (not (any space "/"))) "/"
                    (+ (not space))
                    (or "/pull/" "/-/merge_requests/")
                    (group (+ digit)) word-end)
                output)))
    (let* ((url (match-string 0 output))
           ;; Unlike `buttonize', text buttons print readably, so they
           ;; survive the session store.
           (button (make-text-button (concat "#" (match-string 1 output)) nil
                                     'action #'browse-url
                                     'button-data url
                                     'help-echo url)))
      (setf (plist-get (acpe-info conn) :prs)
            (string-join (cons button
                               (delete button
                                       (split-string
                                        (or (plist-get (acpe-info conn) :prs) ""))))
                         " "))
      (acpe--prompt-update-mode-line conn))))


;;; Output rendering

(defun acpe--render-html ()
  "Render the HTML in the current buffer, returning a propertized string."
  (shr-render-region (point-min) (point-max))
  (goto-char (point-min))
  ;; Move 'face properties to 'font-lock-face
  (while (< (point) (point-max))
    (let* ((pos (point))
           (next (or (next-single-property-change pos 'face)
                     (point-max))))
      (when-let* ((face (get-text-property pos 'face)))
        (put-text-property pos next 'font-lock-face face))
      (goto-char next)))
  (buffer-string))

(defun acpe--render-markdown (text)
  "Render TEXT as markdown, returning a propertized string."
  (if (not acpe-markdown-command)
      text
    (condition-case _
        (with-temp-buffer
          (insert text)
          (let ((args (split-string-and-unquote acpe-markdown-command)))
            (apply #'call-process-region
                   (point-min) (point-max)
                   (car args) t t nil (cdr args)))
          (acpe--render-html))
      (error text))))

(defvar acpe--markdown-queue nil
  "Markdown waiting for a process, a list of (TEXT . CALLBACK).")

(defvar acpe--markdown-processes 0
  "Number of running markdown processes.")

(defun acpe--render-markdown-async (text callback)
  "Render TEXT as markdown and call CALLBACK with the propertized string.
Processes run in parallel, at most `num-processors' at a time.
CALLBACK is not called if rendering fails."
  (setq acpe--markdown-queue
        (nconc acpe--markdown-queue (list (cons text callback))))
  (acpe--markdown-run-queue))

(defun acpe--markdown-run-queue ()
  "Start markdown processes for `acpe--markdown-queue'."
  (while (and acpe--markdown-queue
              (< acpe--markdown-processes (num-processors)))
    (pcase-let ((`(,text . ,callback) (pop acpe--markdown-queue)))
      (condition-case err
          (let ((proc
                 (make-process
                  :name "acpe-markdown"
                  :buffer (generate-new-buffer " *acpe-markdown*")
                  :command (split-string-and-unquote acpe-markdown-command)
                  :stderr (get-buffer-create " *acpe-markdown stderr*")
                  :connection-type 'pipe
                  :noquery t
                  :coding 'utf-8-unix
                  :sentinel
                  (lambda (proc _event)
                    (unless (process-live-p proc)
                      (cl-decf acpe--markdown-processes)
                      (unwind-protect
                          (when (and (eq (process-status proc) 'exit)
                                     (eql (process-exit-status proc) 0))
                            (funcall callback
                                     (with-current-buffer (process-buffer proc)
                                       (acpe--render-html))))
                        (kill-buffer (process-buffer proc))
                        (acpe--markdown-run-queue)))))))
            (cl-incf acpe--markdown-processes)
            (process-send-string proc text)
            (process-send-eof proc))
        (error (message "[acpe] Markdown rendering failed: %s"
                        (error-message-string err)))))))

(defun acpe--render-markdown-region (start end &optional suffix)
  "Render the markdown between START and END in the current buffer.
Trailing whitespace is replaced by SUFFIX right away.  The text is
replaced by its rendering once that is done, unless it has changed,
taking on the text properties it has at its start by then."
  (let* ((text (string-trim-right (buffer-substring-no-properties start end)))
         (props (text-properties-at start))
         (inhibit-read-only t))
    (save-excursion
      (goto-char (+ start (length text)))
      (delete-region (point) end)
      (insert (apply #'propertize (or suffix "") props)))
    (when (and acpe-markdown-command (not (string-empty-p text)))
      (let ((start (copy-marker start t))
            (end (copy-marker (+ start (length text)))))
        (acpe--render-markdown-async
         text
         (lambda (rendered)
           (when-let* ((buffer (marker-buffer start)))
             (with-current-buffer buffer
               (when (equal text (buffer-substring-no-properties start end))
                 (let ((rendered (string-trim-right rendered))
                       (inhibit-read-only t))
                   (add-text-properties 0 (length rendered)
                                        (text-properties-at start) rendered)
                   (save-excursion
                     (goto-char start)
                     (insert rendered)
                     (delete-region (point) end))))))
           (set-marker start nil)
           (set-marker end nil)))))))

(defun acpe--markdown-block-end (start end)
  "Return start of the last top-level markdown block in START..END."
  (save-excursion
    (goto-char end)
    (catch 'found
      (while (re-search-backward "\n[ \t]*\n\\([^ \t\n]\\)" start t)
        (let ((pos (match-beginning 1)))
          (unless (cl-oddp (how-many "^\\(```\\|~~~\\)" start (point)))
            (throw 'found pos)))))))

(defun acpe--render-message-chunks (conn &optional final)
  "Render streaming message in CONN up to its last complete block.
With FINAL, render all of it."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when-let* (((acpe--output-end-get conn 'acpe-message-raw))
                  (start (previous-single-property-change
                          acpe--output-end 'acpe-message-raw))
                  (end (if final
                           acpe--output-end
                         (acpe--markdown-block-end start acpe--output-end)))
                  ((not (string-blank-p
                         (buffer-substring-no-properties start end))))
                  (inhibit-read-only t))
        (remove-text-properties start end '(acpe-message-raw nil))
        (acpe--render-markdown-region start end (if final "\n" "\n\n"))))))

(defun acpe--flush-message-chunks (conn)
  "Flush and render pending message chunks for CONN."
  (acpe--render-message-chunks conn t)
  (when (acpe--output-end-get conn 'acpe-message-chunk)
    (with-current-buffer (acpe--output-buffer conn)
      (let ((inhibit-read-only t))
        (remove-text-properties
         (previous-single-property-change acpe--output-end 'acpe-message-chunk)
         acpe--output-end '(acpe-message-chunk nil acpe-message-raw nil))))))


;;; Thought and Tool lines

(defvar-keymap acpe--toggle-detail-keymap
  :doc "Keymap on foldable tool-call and thought lines."
  "<return>"  #'acpe-toggle-detail-at-point
  "<mouse-1>" #'acpe-toggle-detail-at-point)

(defvar acpe-tool-call-kind-formatters
  `((other . ,(lambda (input)
                (format " %s" (prin1-to-string input))))
    (plan  . ,(lambda (input)
                (format "\n%s" (acpe--render-markdown (plist-get input :plan))))))
  "Alist mapping tool-call kind to a formatter function (rawInput to string).")

(defun acpe--render-tool-call-line (data &optional expanded)
  "Render tool call DATA to a propertized string;
If EXPANDED is non-nil details is hidden."
  (pcase-let* ((id (plist-get data :toolCallId))
               (status (or (plist-get data :status) "pending"))
               (title (or (plist-get data :title) "tool"))
               (`(,face ,label)
                (pcase status
                  ("in_progress" '(compilation-mode-line-run "busy"))
                  ("completed"   '(compilation-info          "done"))
                  ("failed"      '(compilation-error         "fail"))
                  (_             '(shadow                    "pend")))))
    (propertize
     (concat
      "    "
      (propertize
       (concat (propertize (format "[%s]" label) 'font-lock-face face)
               " "
               title)
       'keymap acpe--toggle-detail-keymap
       'mouse-face 'highlight
       'help-echo "TAB or click to toggle output")
      (when-let* ((input (plist-get data :rawInput))
                  (fmt (alist-get (intern (plist-get data :kind))
                                  acpe-tool-call-kind-formatters nil nil #'equal)))
        (propertize (funcall fmt input) 'font-lock-face 'shadow))
      (when-let* ((output (plist-get data :rawOutput)))
        (propertize (concat "\n" (format "%s" output))
                    'font-lock-face 'shadow
                    'invisible (unless expanded 'acpe-detail)
                    'acpe-detail t)))
     'acpe-tool-call-id id
     'acpe-tool-call-data data
     'acpe-details t)))

(defun acpe--update-tool-call (conn id &rest updates)
  "Update tool call ID in CONN's buffer with UPDATES.
Return the tool call's updated data, or nil if it is not in the buffer."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (when-let* ((match (text-property-search-forward
                            'acpe-tool-call-id id #'equal))
                    (start (prop-match-beginning match))
                    (end (prop-match-end match))
                    (data (append updates
                                  (get-text-property
                                   start 'acpe-tool-call-data))))
          (let* ((expanded (acpe--detail-expanded-p start end))
                 (rendered (acpe--render-tool-call-line data expanded))
                 (inhibit-read-only t))
            (delete-region start end)
            (goto-char start)
            (insert rendered))
          data)))))

(defun acpe--detail-expanded-p (start end)
  "Non-nil if acpe-detail is visible in START..END."
  (when-let* ((pos (text-property-any start end 'acpe-detail t)))
    (null (get-text-property pos 'invisible))))

(defun acpe--render-thought-line (&optional details expanded-p)
  "Render a thought summary, with DETAILS with visibility EXPANDED-P.
DETAILS is markdown left for `acpe--render-markdown-region'."
  (let* ((in-progress (null details))
         (face (if in-progress
                   'compilation-mode-line-run
                 'font-lock-comment-face))
         (label (if in-progress "thinking" "thought"))
         (summary (propertize (format "(%s)" label)
                              'font-lock-face face
                              'acpe-thought-pending in-progress
                              'mouse-face 'highlight
                              'help-echo "TAB or click to toggle"
                              'keymap acpe--toggle-detail-keymap)))
    (propertize
     (concat summary
             (when details
               (propertize (concat "\n" details)
                           'acpe-detail t
                           'font-lock-face 'shadow
                           'invisible (unless expanded-p 'acpe-detail))))
     'acpe-details t)))

(defun acpe--flush-thought-chunks (conn)
  "Flush and finalize the streaming thought in CONN's buffer."
  (when-let* ((conn conn)
              (buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (save-excursion
        (when (and (> acpe--output-end (point-min))
                   (get-text-property (1- acpe--output-end)
                                      'acpe-thought-pending))
          (let* ((start (previous-single-property-change
                         acpe--output-end 'acpe-thought-pending))
                 (detail-pos (text-property-any
                              start acpe--output-end 'acpe-detail t))
                 (text-start (if detail-pos
                                 (1+ detail-pos)
                               acpe--output-end))
                 (details (buffer-substring-no-properties
                           text-start acpe--output-end))
                 (expanded (acpe--detail-expanded-p start acpe--output-end))
                 (rendered (acpe--render-thought-line details expanded))
                 (inhibit-read-only t))
            (delete-region start acpe--output-end)
            (goto-char start)
            (insert rendered)
            (acpe--render-markdown-region (- (point) (length details))
                                          (point) "\n")))))))

(defun acpe-toggle-detail-at-point ()
  "Toggle the detail block for the thought or tool call at point."
  (interactive)
  (if-let* (((get-text-property (point) 'acpe-details))
            (pos (point))
            (start (previous-single-property-change (1+ pos) 'acpe-details))
            (end (next-single-property-change pos 'acpe-details)))
      (when-let* ((detail-pos (text-property-any start end 'acpe-detail t))
                  (detail-end (next-single-property-change detail-pos 'acpe-detail nil end)))
        (put-text-property detail-pos detail-end 'invisible
                           (if (acpe--detail-expanded-p start end)
                               'acpe-detail
                             nil)))
    (user-error "No foldable item at point")))


;;; Review buffers

(defun acpe--extract-diff (content-block)
  "Return a diff plist from CONTENT-BLOCK."
  (when (equal (plist-get content-block :type) "diff")
    (or (plist-get content-block :diff)
        content-block)))

(defun acpe--extract-plan (content-block)
  "Return markdown text from CONTENT-BLOCK."
  (when (equal (plist-get content-block :type) "content")
    (when-let* ((inner (plist-get content-block :content))
                ((equal (plist-get inner :type) "text")))
      (plist-get inner :text))))

(defun acpe--diff-string (old-text new-text path)
  "Return a unified diff string changing OLD-TEXT to NEW-TEXT for PATH."
  (let ((old-file (make-temp-file "acpe-diff-old-"))
        (new-file (make-temp-file "acpe-diff-new-")))
    (unwind-protect
        (progn
          (write-region old-text nil old-file nil 'silent)
          (write-region new-text nil new-file nil 'silent)
          (with-temp-buffer
            (call-process diff-command nil t nil "-u"
                          "--label" (concat "a/" path)
                          "--label" (concat "b/" path)
                          old-file new-file)
            (buffer-string)))
      (delete-file old-file t)
      (delete-file new-file t))))

(defun acpe--show-diff (conn diff)
  "Show DIFF from CONN in a `diff-mode' review buffer."
  (let* ((path (plist-get diff :path))
         (old-text (concat (or (plist-get diff :oldText) "") "\n"))
         (new-text (concat (plist-get diff :newText) "\n"))
         (name (format "*acpe diff: %s*"
                       (file-name-nondirectory path)))
         (unified (acpe--diff-string old-text new-text path))
         (buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert unified))
      (diff-mode)
      (setq-local acpe--connection conn
                  default-directory (acpe--working-directory conn))
      (acpe-control-mode 1)
      (goto-char (point-min)))
    (display-buffer buffer)))

(defun acpe--show-plan (conn text)
  "Show TEXT as a rendered plan buffer for CONN."
  (let* ((name (format "*acpe plan: %s*"
                       (file-name-nondirectory
                        (directory-file-name
                         (acpe--working-directory conn)))))
         (buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (acpe--render-markdown text)))
      (special-mode)
      (setq-local acpe--connection conn
                  default-directory (acpe--working-directory conn))
      (acpe-control-mode 1)
      (goto-char (point-min)))
    (display-buffer buffer)))


;;; Session

(defun acpe--request (conn method params &optional callback)
  "Send a request to agent CONN with METHOD and PARAMS.
If CALLBACK is given, call it with (result error).  Otherwise block."
  (if callback
      (jsonrpc-async-request
       conn method params
       :success-fn (lambda (r) (funcall callback r nil))
       :error-fn (lambda (e)
                   (funcall callback nil
                            (plist-get e :message)))
       :timeout nil
       :timeout-fn (lambda ()
                     (funcall callback nil "request timeout")))
    (jsonrpc-request conn method params :timeout nil)))

(defun acpe--initialize (conn)
  "Send initialize to CONN and record capabilities."
  (let* ((result (acpe--request
                  conn 'initialize
                  `( :protocolVersion 1
                     :clientInfo ( :name "acpe"
                                   :title "Agent Client Protocol for Emacs"
                                   :version "0.1.0")
                     ;; Empty hash tables serialize as {}, nil as null
                     :clientCapabilities
                     ( :session (:notices ,(make-hash-table))
                       :_meta (:terminal_output t)))))
         (agent-version (plist-get result :protocolVersion)))
    (unless (equal agent-version 1)
      (error "[acpe] Protocol version mismatch (client=%d agent=%d)"
             1 agent-version))
    (setf (acpe--capabilities conn) (plist-get result :agentCapabilities))
    (setf (acpe--steering-p conn)
          (eq t (map-nested-elt result '(:_meta :steering :supported))))
    (setf (acpe--initialized-p conn) t)
    result))

(defun acpe--session-store-read ()
  "Return the stored session registry."
  (when (file-exists-p acpe-session-store-file)
    (condition-case err
        (with-temp-buffer
          (insert-file-contents acpe-session-store-file)
          (read (current-buffer)))
      (error
       (message "[acpe] Could not read session store %s: %s"
                acpe-session-store-file
                (error-message-string err))
       nil))))

(defun acpe--session-store-write (records)
  "Write session RECORDS to `acpe-session-store-file'."
  (make-directory (file-name-directory acpe-session-store-file) t)
  (with-temp-file acpe-session-store-file
    (let ((print-length nil)
          (print-level nil))
      (prin1 records (current-buffer))
      (insert "\n"))))

(defun acpe--session-save (conn)
  "Persist SESSION-ID for CONN in the local session store."
  (let* ((records (or (acpe--session-store-read) '()))
         (record `( :sessionId ,(acpe--session-id conn)
                    :agentName ,(acpe--agent-name conn)
                    :command ,(process-command (jsonrpc--process conn))
                    :workingDirectory ,(acpe--working-directory conn)
                    :configOptions ,(acpe--config-options conn)
                    ;; XXX Title is stored as :firstPrompt for compat
                    :firstPrompt ,(acpe--title conn)
                    :lastPrompt ,(acpe--last-prompt conn)
                    :info ,(acpe-info conn)
                    :updatedAt ,(float-time))))
    (acpe--session-store-write
     (cons record (cl-remove (acpe--session-id conn) records
                             :key (lambda (entry) (plist-get entry :sessionId))
                             :test #'equal)))))

(defun acpe--server-socket ()
  "Return the socket of the running Emacs server, or nil."
  (when (and (bound-and-true-p server-process)
             (process-live-p server-process)
             (not server-use-tcp))
    (expand-file-name server-name server-socket-dir)))

(defun acpe--process-environment (name)
  "Return `process-environment' for the agent process of connection NAME."
  (append (list (format "INSIDE_EMACS=%s,acpe" emacs-version)
                (concat "ACPE_CONNECTION=" name))
          (when-let* ((socket (acpe--server-socket)))
            (list (concat "EMACS_SOCKET_NAME=" socket)))
          process-environment))

(defun acpe-default-system-prompt (conn)
  "Return the default value of `acpe-system-prompt' for CONN."
  (concat
   "You are running inside Emacs through acpe, an Agent Client Protocol \
client.  The user reads your replies in an Emacs buffer."
   (when (acpe--server-socket)
     (format "

`emacsclient --eval FORM' evaluates Emacs Lisp in that Emacs.  Use it \
to work with buffers there, such as shells, REPLs and sessions with \
other agents.  These functions are defined for you:

%s

Your session is connection %S.  Tell other agents you are an agent, \
and who you are.  Do not send input to your own session."
             (acpe--scripting-functions) (jsonrpc-name conn)))))

(defun acpe--scripting-functions ()
  "Describe all functions named acpe/NAME, for the system prompt."
  (let (functions)
    (mapatoms (lambda (symbol)
                (when (and (fboundp symbol)
                           (string-prefix-p "acpe/" (symbol-name symbol)))
                  (push symbol functions))))
    (mapconcat
     (lambda (function)
       (format "- %s\n%s"
               (cons function
                     (mapcar (lambda (arg)
                               (if (memq arg '(&optional &rest)) arg
                                 (intern (upcase (symbol-name arg)))))
                             (help-function-arglist function t)))
               (replace-regexp-in-string
                "^" "  " (or (documentation function t) ""))))
     (sort functions #'string<)
     "\n")))

(defun acpe--system-prompt-params (conn)
  "Return session params with `acpe-system-prompt' for CONN, or nil."
  ;; `json-parse-string' reads the empty {} capability as nil
  (when-let* (((plist-member (plist-get (acpe--capabilities conn)
                                        :sessionCapabilities)
                             :systemPrompt))
              (text (if (functionp acpe-system-prompt)
                        (funcall acpe-system-prompt conn)
                      acpe-system-prompt))
              ((not (string-empty-p text))))
    `(:systemPrompt ( :mode "append"
                      :content [(:type "text" :text ,text)]))))

(defun acpe--session-new (conn)
  "Create a new session on CONN and store the session ID."
  (let* ((result (acpe--request
                  conn 'session/new
                  `( :cwd ,(acpe--working-directory conn)
                     :mcpServers []
                     ,@(acpe--system-prompt-params conn))))
         (id (plist-get result :sessionId)))
    (unless id
      (error "Session/new did not return a sessionId"))
    (setf (acpe--session-id conn) id
          (acpe--config-options conn)
          (append (plist-get result :configOptions))))
  (acpe--prompt-update-mode-line conn))

(defun acpe--session-load (conn session-id cwd)
  "Load an existing SESSION-ID on CONN.
The prompt buffer is created first, as the agent replays the session
history into it before responding."
  (let ((existing (cl-find session-id (acpe--session-store-read)
                           :key (lambda (e) (plist-get e :sessionId))
                           :test #'equal)))
    (setf (acpe--session-id conn) session-id
          (acpe--config-options conn) (plist-get existing :configOptions)
          (acpe--title conn) (plist-get existing :firstPrompt)
          (acpe--last-prompt conn) (plist-get existing :lastPrompt)
          (acpe-info conn) (plist-get existing :info))
    (acpe--make-prompt-buffer conn)
    (when-let* ((result (acpe--request conn 'session/load
                                       `( :sessionId ,session-id
                                          :cwd ,cwd
                                          :mcpServers []
                                          ,@(acpe--system-prompt-params conn))))
                (options (append (plist-get result :configOptions) nil)))
      (setf (acpe--config-options conn) options))
    (acpe--flush-thought-chunks conn)
    (acpe--flush-message-chunks conn)
    ;; Replayed output does not end with a newline, live output ends
    ;; before the newline following the input
    (with-current-buffer (acpe--output-buffer conn)
      (unless (eq (char-before acpe--output-end) ?\n)
        (acpe--prompt-insert conn "\n"))))
  (acpe--prompt-update-mode-line conn))

(defun acpe--session-fork (conn source)
  "Fork the session of SOURCE into a new session on CONN."
  (let* ((result
          (acpe--request conn 'session/fork
                         `( :sessionId ,(acpe--session-id source)
                            :cwd ,(acpe--working-directory conn)
                            :mcpServers []
                            ,@(acpe--system-prompt-params conn))))
         (id (plist-get result :sessionId)))
    (unless id
      (error "Session/fork did not return a sessionId"))
    (setf (acpe--session-id conn) id
          (acpe--config-options conn)
          (or (append (plist-get result :configOptions) nil)
              (acpe--config-options source))
          (acpe--title conn) (acpe--title source)
          (acpe--last-prompt conn) (acpe--last-prompt source)
          (acpe-info conn) (copy-sequence (acpe-info source)))
    ;; Save now, the fork already has history
    (acpe--session-save conn))
  (acpe--prompt-update-mode-line conn))

(defun acpe--prompt-update-mode-line (conn)
  "Force mode-line update in CONN's prompt buffer.
Also show CONN's title and info in the header line, once it has
either."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when (and (or (acpe--title conn) (acpe-info conn))
                 (not header-line-format))
        (header-line-indent-mode)
        (setq header-line-format
              '("" header-line-indent
                (:eval (string-replace
                        "%" "%%" (acpe--list-first-line
                                  (and acpe--connection
                                       (acpe--title acpe--connection)))))
                (:eval (and acpe--connection
                            (acpe-info acpe--connection)
                            (concat " " (string-replace
                                         "%" "%%" (string-join
                                                   (map-values (acpe-info acpe--connection))
                                                   " "))))))))
      (force-mode-line-update))))

(defun acpe--build-prompt-content (text)
  "Convert TEXT to a content-block vector.
Spans with acpe-lazy-insert property become resource blocks."
  (let ((blocks nil)
        (pos 0)
        (len (length text)))
    (while (< pos len)
      (let* ((lazy-insert (get-text-property pos 'acpe-lazy-insert text))
             (end (next-single-property-change pos 'acpe-lazy-insert text len)))
        (if lazy-insert
            (push (apply #'funcall lazy-insert) blocks)
          (let ((str (decode-coding-string
                      (substring-no-properties text pos end)
                      'utf-8 t)))
            (unless (string-empty-p str)
              (push `(:type "text" :text ,str) blocks))))
        (setq pos end)))
    (vconcat (nreverse blocks))))

;;; Commands

(defun acpe-send-prompt (conn text)
  "Send TEXT as a prompt to CONN.
If a turn is running and the agent supports steering, inject TEXT
into that turn instead."
  (unless (acpe--initialized-p conn)
    (user-error "Connection not initialized"))
  (unless (acpe--session-id conn)
    (user-error "No active session"))
  (setf (acpe--last-prompt conn) (substring-no-properties text)
        (acpe--waiting conn) nil)
  (let* ((embedded-p
          (eq t (plist-get
                 (plist-get (acpe--capabilities conn) :promptCapabilities)
                 :embeddedContext)))
         (prompt (if embedded-p
                     (acpe--build-prompt-content text)
                   (vector `( :type "text"
                              :text ,(decode-coding-string
                                      (substring-no-properties text)
                                      'utf-8 t))))))
    (acpe--prompt-update-mode-line conn)
    (when-let* ((buffer (acpe--output-buffer conn))
                ((buffer-live-p buffer)))
      (acpe--smart-scroll-reset buffer)
      (with-current-buffer buffer
        (setq acpe--turn-start (copy-marker acpe--output-end))))
    (if (and (acpe--steering-p conn)
             (> (jsonrpc-continuation-count conn) 0))
        (acpe--steer conn prompt)
      (acpe--session-prompt conn prompt))))

(defun acpe--steer (conn prompt)
  "Inject PROMPT into CONN's running turn.
Fall back to `acpe--session-prompt' if the turn has already ended."
  (acpe--request
   conn '_session/steering
   `( :sessionId ,(acpe--session-id conn)
      :prompt ,prompt
      :_meta (:steering (:idleBehavior "promptRequired")))
   (lambda (result error)
     (cond (error
            (acpe--prompt-insert
             conn "\n" (propertize error 'font-lock-face 'error)))
           ((equal (plist-get result :outcome) "promptRequired")
            (acpe--session-prompt conn prompt))))))

(defun acpe--session-prompt (conn prompt)
  "Send content-block vector PROMPT to CONN as a new turn."
  (acpe--request
   conn 'session/prompt
   `( :sessionId ,(acpe--session-id conn)
      :prompt ,prompt)
   (lambda (result error)
     (acpe--flush-thought-chunks conn)
     (acpe--flush-message-chunks conn)
     (setf (acpe--waiting conn) (unless (acpe--cancelling conn) (current-time))
           (acpe--cancelling conn) nil)
     (acpe--session-save conn)
     (when error
       (acpe--prompt-insert
        conn "\n" (propertize error 'font-lock-face 'error)))
     (when-let* ((reason (plist-get result :stopReason))
                 ((not (equal reason "end_turn" ))))
       (acpe--prompt-insert
        conn "\n" (propertize reason 'font-lock-face 'warning)))
     (acpe--prompt-update-mode-line conn)
     (run-hook-with-args 'acpe-finished-hook conn))))

(defun acpe-restart (conn)
  "Start a new session on CONN, discarding the current context."
  (interactive (list (or acpe--connection (acpe--live-connection))))
  (let* ((proc (jsonrpc--process conn))
         (command (process-command proc)))
    (jsonrpc-shutdown conn)
    (while (jsonrpc-running-p conn)
      (accept-process-output nil 0.1))
    (acpe--prompt-insert conn (propertize "\nrestarted" 'font-lock-face 'warning))
    (let ((acpe-command (combine-and-quote-strings command))
          (default-directory (acpe--working-directory conn)))
      (acpe nil t))))

(defun acpe-fork (conn)
  "Fork CONN's session into a new session buffer.
The agent does not replay the history, so CONN's transcript is copied.
Return the new session buffer."
  (interactive (list (acpe--live-connection)))
  (unless (acpe--session-id conn)
    (user-error "No active session"))
  ;; `json-parse-string' reads the empty {} capability as nil
  (unless (plist-member (plist-get (acpe--capabilities conn) :sessionCapabilities)
                        :fork)
    (user-error "Agent %s does not support forking sessions"
                (acpe--agent-name conn)))
  (when (> (jsonrpc-continuation-count conn) 0)
    (user-error "Wait for the current turn to finish before forking"))
  (let* ((source-buffer (acpe--output-buffer conn))
         (transcript (when (buffer-live-p source-buffer)
                       (with-current-buffer source-buffer
                         (buffer-substring (point-min) acpe--output-end))))
         (input-ring (when (buffer-live-p source-buffer)
                       (buffer-local-value 'comint-input-ring source-buffer)))
         (default-directory (acpe--working-directory conn))
         (acpe-command (combine-and-quote-strings
                        (process-command (jsonrpc--process conn)))))
    (with-current-buffer (acpe nil t conn)
      (when transcript
        ;; Replace welcome text with transcript
        (let ((inhibit-read-only t))
          (delete-region (point-min) acpe--output-end))
        (acpe--prompt-insert acpe--connection transcript))
      (when input-ring
        (setq-local comint-input-ring (ring-copy input-ring)))
      (acpe--prompt-insert
       acpe--connection
       (propertize (format "\nForked from session %s\n" (acpe--session-id conn))
                   'font-lock-face 'warning))
      (current-buffer))))

(defun acpe-rename (conn title)
  "Set CONN's session title to TITLE."
  (interactive
   (let ((conn (if (derived-mode-p 'acpe-list-mode)
                   (let ((id (tabulated-list-get-id)))
                     (unless (cl-typep id 'acpe-connection)
                       (user-error "No live session at point"))
                     id)
                 (acpe--live-connection))))
     (list conn (read-string "Session title: " (acpe--title conn)))))
  (when (string-empty-p title)
    (user-error "Empty title"))
  (setf (acpe--title conn) title)
  (when (acpe--session-id conn)
    (acpe--session-save conn))
  (acpe--prompt-update-mode-line conn))

(defun acpe--read-connection ()
  "Return the current buffer's or project's connection, or read one.
With a prefix argument, always read one."
  (or (unless current-prefix-arg
        (acpe--live-connection t))
      (let ((collections
             (cl-loop for c in (acpe--connections-by-mru)
                      for buffer = (acpe--output-buffer c)
                      when (buffer-live-p buffer)
                      collect (cons (buffer-name buffer) c))))
        (when collections
          (cdr (assoc (completing-read "Connection: " collections nil t)
                      collections))))
      (user-error "No live connections")))

(defun acpe--reference (directory)
  "Return an @mention of the current buffer, or its region.
File names are relative to DIRECTORY.  The visible @mention text is
not sent; only the acpe-lazy-insert text property spanning it is
resolved at send time."
  (let* ((start (when (use-region-p)
                  (line-number-at-pos (region-beginning))))
         (end (when start
                (line-number-at-pos (1- (region-end)))))
         (filename (buffer-file-name))
         (target (if filename
                     (file-relative-name filename directory)
                   (format "<%s>" (buffer-name))))
         (lazy-insert (if filename
                          (list #'acpe--insert-file filename start end)
                        (list #'acpe--insert-buffer (buffer-name) start end))))
    (concat
     (propertize
      (cond ((and start end (not (= start end)))
             (format "@%s:%d:%d" target start end))
            (start (format "@%s:%d" target start))
            (t (format "@%s" target)))
      'acpe-lazy-insert lazy-insert
      'font-lock-face 'link
      'rear-nonsticky t)
     " ")))

(defun acpe--insert-reference (text)
  "Insert reference TEXT at point, separated from preceding text."
  (unless (or (bolp) (memq (char-before) '(?\s ?\t)))
    (insert " "))
  (insert text))

;;;###autoload
(defun acpe-insert (conn)
  "Insert a reference to the current buffer, or its region, into a prompt.
The reference goes into the most recent capture buffer, see
`acpe-capture', or if there is none or CONN is non-nil into CONN's
prompt buffer.
Interactively, CONN is nil while there is a capture buffer, otherwise
it is inferred.  With a prefix arg, CONN is always prompted for."
  (interactive
   (list (unless (and (not current-prefix-arg) (acpe--capture-buffer))
           (acpe--read-connection))))
  (let* ((capture (unless conn (acpe--capture-buffer)))
         (conn (or conn (unless capture (acpe--read-connection))))
         (text (acpe--reference
                (if capture
                    (buffer-local-value 'default-directory capture)
                  (acpe--working-directory conn)))))
    ;; Call directly, setting the variable `deactivate-mark' would
    ;; deactivate the mark in the prompt buffer, not this one.
    (deactivate-mark)
    (if capture
        (progn
          (pop-to-buffer capture)
          (acpe--insert-reference text))
      (let ((buffer (acpe--output-buffer conn)))
        (unless (buffer-live-p buffer)
          (kill-new text)
          (user-error "No active prompt buffer - reference killed"))
        (pop-to-buffer buffer)
        (unless (and comint-last-prompt
                     (>= (point) (cdr comint-last-prompt)))
          (goto-char (point-max)))
        (acpe--insert-reference text)))))

(defvar acpe-control-mode)              ; defined later; forward declaration

(defun acpe-cancel (conn)
  "Cancel the current turn on CONN, replying to pending permissions with cancelled."
  (interactive (list (acpe--live-connection)))
  (unless (acpe--session-id conn)
    (user-error "No active session"))
  (dolist (item (acpe--pending-permissions conn))
    (jsonrpc-connection-send conn
                             :id (plist-get item :id)
                             :method (plist-get item :method)
                             :result '(:outcome (:outcome "cancelled"))))
  (setf (acpe--pending-permissions conn) nil
        (acpe--cancelling conn) t
        (acpe--waiting conn) nil)
  (jsonrpc-notify conn 'session/cancel
                  `(:sessionId ,(acpe--session-id conn)))
  (acpe--update-permission-queue-positions conn)
  (when acpe-control-mode
    (quit-window)))

(defun acpe-accept (conn &optional allow-always)
  "Accept the oldest pending permission on CONN.
ALLOW-ALWAYS sends allow_always instead of allow_once."
  (interactive (list (acpe--live-connection) current-prefix-arg))
  (let ((pending (acpe--pending-permissions conn)))
    (unless pending
      (user-error "No pending permission request"))
    (let* ((item (car pending))
           (opts (plist-get (plist-get item :deferred) :options))
           (kind (if allow-always "allow_always" "allow_once"))
           (chosen (cl-find kind opts
                            :key (lambda (o) (plist-get o :kind))
                            :test #'equal)))
      (when (and allow-always chosen
                 (not (yes-or-no-p "Always Allow? ")))
        (user-error "Aborting"))
      (setf (acpe--pending-permissions conn) (cdr pending))
      (unless (cdr pending)
        (setf (acpe--waiting conn) nil))
      (if chosen
          (progn
            (jsonrpc-connection-send
             conn
             :id (plist-get item :id) :method (plist-get item :method)
             :result `(:outcome ( :outcome "selected"
                                  :optionId ,(plist-get chosen :optionId))))
            (message "Allowed"))
        (acpe-cancel conn)
        (message "No %s option in permission request `%s'"
                 kind (mapcar (lambda (o) (plist-get o :kind)) opts)))
      (acpe--update-permission-queue-positions conn)
      (when acpe-control-mode
        (quit-window)))))


;;; Connection management

(defun acpe--connections-by-mru ()
  "Return connections sorted by most recently visited prompt."
  (let ((buffers (buffer-list)))
    (cl-sort (copy-sequence acpe--connections) #'<
             :key (lambda (conn)
                    (or (cl-position (acpe--output-buffer conn) buffers)
                        most-positive-fixnum)))))

(defun acpe--prompt-buffer-p (buffer)
  "Return non-nil if BUFFER is a live acpe prompt buffer."
  (and (buffer-live-p buffer)
       (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                'acpe-prompt-mode)))

;;;###autoload
(defun acpe-dismiss (conn)
  "Stop CONN from waiting on you without replying.
It is skipped by `acpe-next-active-buffer' until its next turn ends."
  (interactive (list (acpe--live-connection)))
  (when (acpe--pending-permissions conn)
    (user-error "Pending permission request"))
  (setf (acpe--waiting conn) nil)
  (message "Dismissed"))

(defvar acpe--active-position nil
  "Waiting time of the session last visited by `acpe-next-active-buffer'.")

;;;###autoload
(defun acpe-next-active-buffer (&optional n)
  "Switch to the next session buffer waiting on you.
Waiting sessions are ordered by how long they have been waiting and
cycled through in that order, so visiting a session keeps its place.
A session stops waiting when you reply, cancel or `acpe-dismiss' it.
With prefix argument N, move N sessions; negative N moves backward.
If no session is waiting, switch back to the most recent non-session
buffer."
  (interactive "p")
  (let* ((n (or n 1))
         (conns (cl-sort
                 (cl-remove-if-not
                  (lambda (conn)
                    (and (acpe--waiting conn)
                         (acpe--prompt-buffer-p (acpe--output-buffer conn))))
                  acpe--connections)
                 #'time-less-p :key #'acpe--waiting))
         (current (or (and acpe--connection (acpe--waiting acpe--connection))
                      acpe--active-position))
         ;; Index of the first session after CURRENT, or 0 when wrapping.
         (after (or (and current
                         (cl-position-if (lambda (conn)
                                           (time-less-p current (acpe--waiting conn)))
                                         conns))
                    0))
         ;; Non-nil if CURRENT is still in the queue, just before AFTER.
         (here (and current (cl-find current conns
                                     :key #'acpe--waiting :test #'equal)))
         (conn (when conns
                 (nth (mod (if (or here (> n 0))
                               (+ after n -1)
                             (+ after n))
                           (length conns))
                      conns))))
    (cond (conn
           (setq acpe--active-position (acpe--waiting conn))
           (switch-to-buffer (acpe--output-buffer conn))
           (message "%d session%s waiting" (length conns)
                    (if (cdr conns) "s" "")))
          ((acpe--prompt-buffer-p (current-buffer))
           (switch-to-buffer
            (cl-find-if (lambda (buffer)
                          (not (or (acpe--prompt-buffer-p buffer)
                                   (string-prefix-p " " (buffer-name buffer)))))
                        (buffer-list))))
          (t (message "No acpe session waiting")))))

(defun acpe-previous-active-buffer (&optional n)
  "Switch to the previous session buffer waiting on you.
See `acpe-next-active-buffer'."
  (interactive "p")
  (acpe-next-active-buffer (- (or n 1))))

(defun acpe--project-dir (&optional dir)
  "Return the project root of DIR, or DIR itself if not in a project.
DIR defaults to `default-directory'."
  (let ((dir (or dir default-directory)))
    (expand-file-name ; normalize
     (if-let* ((proj (project-current nil dir)))
         (project-root proj)
       dir))))

(defun acpe--project-name (&optional dir)
  "Return the name of DIR's project, or of DIR itself if not in a project.
DIR defaults to `default-directory'."
  (let ((dir (or dir default-directory)))
    (if-let* ((proj (project-current nil dir)))
        (project-name proj)
      (file-name-nondirectory (directory-file-name dir)))))

(defun acpe--live-connection (&optional nowarn)
  "Return the current buffer's connection, or the one for the current project.
If there is none or it is not running, signal an error, or return nil if
NOWARN is non-nil.
A connection matches the project if its working directory is the
project root, or if its prompt buffer is tracking a directory in the
project, see `acpe-dirtrack'."
  (let* ((project-dir (acpe--project-dir))
         (conn
          (or acpe--connection
              (cl-find-if
               (lambda (conn)
                 (let ((buffer (acpe--output-buffer conn)))
                   (or (equal project-dir (acpe--working-directory conn))
                       (and (buffer-live-p buffer)
                            (equal project-dir
                                   (acpe--project-dir
                                    (buffer-local-value 'default-directory
                                                        buffer)))))))
               (acpe--connections-by-mru)))))
    (cond ((and conn (jsonrpc-running-p conn)) conn)
          (nowarn nil)
          (t (user-error "No active acpe connection")))))

(defun acpe--on-shutdown (conn)
  "Clean up after CONN shuts down."
  (setq acpe--connections (delq conn acpe--connections))
  (let* ((agent-proc (ignore-errors (jsonrpc--process conn)))
         (status (and agent-proc (process-status agent-proc)))
         (code (and agent-proc (process-exit-status agent-proc))))
    (when (and (buffer-live-p (acpe--output-buffer conn))
               (or (eq status 'signal)
                   (and (eq status 'exit) code (not (zerop code)))))
      (with-current-buffer (acpe--output-buffer conn)
        (setq mode-line-process
              `(:propertize ,(format ":%s [%s]"
                                     (if (eq status 'signal) "signal" "exit")
                                     code)
                            font-lock-face error)))))
  (message "[acpe] Connection to %s closed" (acpe--agent-name conn)))


;;; Prompt

(defvar acpe--prompt-commands
  '(("/cancel" acpe-cancel    "Cancel the current turn")
    ("/help"   acpe--cmd-help "Show available slash commands"))
  "List of prompt buffer slash commands (NAME FN DESCRIPTION).")

(defun acpe--cmd-help (conn)
  "Output available slash commands to CONN's prompt buffer."
  (acpe--prompt-insert
   conn
   (concat
    "\nAcpe Commands:\n"
    (mapconcat (lambda (cmd)
                 (format "  %-12s %s\n" (car cmd) (nth 2 cmd)))
               acpe--prompt-commands
               "")
    (when-let* ((agent-cmds (acpe--slash-commands conn)))
      (concat "Agent commands:\n"
              (mapconcat (lambda (c)
                           (format "  %-12s %s\n"
                                   (concat "/" (plist-get c :name))
                                   (or (plist-get c :description) "")))
                         agent-cmds
                         ""))))))

(defun acpe--prompt-dispatch-command (conn text)
  "Dispatch slash command TEXT for CONN."
  (let* ((name (string-trim text))
         (local (assoc name acpe--prompt-commands)))
    (cond (local (funcall (cadr local) conn))
          ((cl-find (car (split-string name)) (acpe--slash-commands conn)
                    :key (lambda (c)
                           (concat "/" (plist-get c :name)))
                    :test #'equal)
           (acpe-send-prompt conn text))
          (t (acpe--prompt-insert
              conn
              (propertize (format "\nUnknown command: %s\n" name)
                          'font-lock-face 'error))))))

(defun acpe--prompt-command-capf ()
  "Completion-at-point for slash commands in the prompt input line."
  (when-let*
      ((prompt-end (and comint-last-prompt
                        (cdr comint-last-prompt)))
       ((>= (point) prompt-end))
       (input-start (save-excursion
                      (goto-char prompt-end)
                      (skip-chars-forward " \t")
                      (point)))
       ((eq (char-after input-start) ?/))
       (bounds (cons input-start (point)))
       (collection
        (append
         (mapcar (lambda (cmd) (cons (car cmd) (nth 2 cmd)))
                 acpe--prompt-commands)
         (mapcar (lambda (c)
                   (cons (concat "/" (plist-get c :name))
                         (plist-get c :description)))
                 (and acpe--connection
                      (acpe--slash-commands acpe--connection))))))
    (list (car bounds) (cdr bounds) collection
          :exclusive 'no
          :annotation-function
          (lambda (str) (cdr (assoc (substring-no-properties str) collection)))
          :company-prefix-length t)))

(defun acpe-mode-next (conn &optional reverse-p)
  "Cycle CONN's agent mode to the next option; REVERSE-P goes backward."
  (interactive (list (acpe--live-connection)))
  (unless (acpe--session-id conn)
    (user-error "No active session"))
  (let* ((opts (or (acpe--config-options conn)
                   (user-error "Agent exposes no config options")))
         (opt (or (cl-find "mode" opts
                           :key (lambda (o) (plist-get o :id))
                           :test #'equal)
                  (user-error "Agent exposes no \"mode\" config option")))
         (options (append (plist-get opt :options) nil))
         (values (mapcar (lambda (v) (plist-get v :value)) options))
         (cur-idx (or (cl-position (plist-get opt :currentValue) values :test #'equal) 0))
         (dir (if reverse-p #'1- #'1+))
         (next-val (nth (mod (funcall dir cur-idx) (length values)) values))
         (result (acpe--request
                  conn 'session/set_config_option
                  `( :sessionId ,(acpe--session-id conn)
                     :configId  ,(plist-get opt :id)
                     :value     ,next-val))))
    (setf (acpe--config-options conn)
          (append (plist-get result :configOptions) nil))
    (acpe--prompt-update-mode-line conn)
    (message "New mode `%s'" next-val)))

(defun acpe-mode-previous (conn)
  "Cycle CONN's agent mode backward; see `acpe-mode-next'."
  (interactive (list (acpe--live-connection)))
  (acpe-mode-next conn t))

(defvar-keymap acpe-control-mode-map
  :doc "Keymap for `acpe-control-mode'."
  "C-c C-c" #'acpe-accept
  "C-c C-k" #'acpe-cancel
  "C-c n"   #'acpe-restart
  "C-c f"   #'acpe-fork
  "C-c r"   #'acpe-rename
  "C-c m"   #'acpe-mode-next
  "C-c M"   #'acpe-mode-previous
  "C-c d"   #'acpe-dismiss
  "C-c C-SPC" #'acpe-next-active-buffer)

(define-minor-mode acpe-control-mode
  "Minor mode providing acpe commands in prompt, diff, and plan buffers."
  :keymap acpe-control-mode-map
  (when acpe-control-mode
    (setq-local quit-window-kill-buffer t)))

(defvar-keymap acpe-active-buffer-repeat-map
  :doc "Repeat map for `acpe-next-active-buffer'."
  :repeat t
  "C-SPC"   #'acpe-next-active-buffer
  "C-S-SPC" #'acpe-previous-active-buffer)

(defvar-keymap acpe-mode-cycle-repeat-map
  :doc "Repeat map for `acpe-mode-next'/`acpe-mode-previous'."
  :repeat t
  "m" #'acpe-mode-next
  "M" #'acpe-mode-previous)

(defvar-keymap acpe-prompt-mode-map
  :doc "Keymap for `acpe-prompt-mode'."
  "S-<return>" #'newline
  "C-c C-c"    #'acpe-accept
  "C-c C-k"    #'acpe-cancel
  "C-c n"      #'acpe-restart
  "C-c f"      #'acpe-fork
  "C-c r"      #'acpe-rename
  "TAB"        #'acpe-toggle-detail-at-point
  "C-c m"      #'acpe-mode-next
  "C-c M"      #'acpe-mode-previous
  "C-c d"      #'acpe-dismiss
  "C-c C-SPC"  #'acpe-next-active-buffer)

(define-derived-mode acpe-prompt-mode comint-mode "Acpe"
  "Major mode for interacting with an ACP agent."
  :interactive nil
  (setq-local comint-prompt-read-only t
              comint-scroll-to-bottom-on-input t
              comint-input-sender #'acpe--prompt-input-sender
              comint-prompt-regexp (concat "^" (regexp-quote acpe--input-prompt))
              comint-process-echoes nil
              scroll-conservatively 101
              acpe--prompt-overlay-arrow (make-marker)
              imenu-generic-expression
              `(("Prompt" ,(concat comint-prompt-regexp " *\\(\\S-.*\\)") 1))
              buffer-invisibility-spec (cons '(acpe-detail . t)
                                             buffer-invisibility-spec))
  (add-to-list 'overlay-arrow-variable-list 'acpe--prompt-overlay-arrow)
  (add-hook 'comint-input-filter-functions
            (lambda (input) (not (string-prefix-p "/" (string-trim input))))
            nil t)
  (add-hook 'completion-at-point-functions #'acpe--prompt-command-capf nil t)
  ;; Comint requires a live process in the buffer; start a dummy one.
  (unless (comint-check-proc (current-buffer))
    (let ((proc (start-process "acpe-prompt" (current-buffer) nil)))
      (add-hook 'kill-buffer-hook (lambda () (delete-process proc)) nil t)
      (set-process-query-on-exit-flag proc nil)
      (set-process-filter proc #'comint-output-filter)
      (set-marker (process-mark proc) (point-max))
      (comint-output-filter proc acpe--input-prompt)
      (when comint-last-prompt
        (setq acpe--output-end
              (copy-marker (car comint-last-prompt) t))))))

(defun acpe--prompt-input-sender (_proc input)
  "Comint input-sender; dispatch INPUT for the current connection."
  (let ((conn acpe--connection)
        (text (string-trim input)))
    (acpe--emit-input-prompt conn)
    (cond ((string-empty-p text))
          ((string-prefix-p "/" text)
           (acpe--prompt-dispatch-command conn text))
          ((not (and conn (jsonrpc-running-p conn)))
           (acpe--prompt-insert
            conn (propertize "\nNo active connection.\n"
                             'font-lock-face 'error)))
          (t (acpe-send-prompt conn text)))))

(defun acpe--prompt-insert (conn &rest args)
  "Insert ARGS into CONN's prompt buffer before the input prompt."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (or acpe--output-end (point-max)))
          (apply #'insert args))
        ;; Keep comint's input-start marker aligned.
        (when (and comint-last-prompt acpe--output-end)
          (move-marker (car comint-last-prompt) acpe--output-end)))
      (run-hooks 'acpe-output-hook))))

(defun acpe--emit-input-prompt (conn)
  "Re-emit the input prompt via CONN's dummy comint process."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer))
              (proc (get-buffer-process buffer)))
    (with-current-buffer buffer
      (comint-output-filter proc acpe--input-prompt)
      ;; Reset acpe--output-end before the new indicator.
      (when comint-last-prompt
        (if acpe--output-end
            (set-marker acpe--output-end (1- (car comint-last-prompt)))
          (setq acpe--output-end
                (copy-marker (1- (car comint-last-prompt)) t)))))))

(defun acpe--make-prompt-buffer (conn)
  "Create the prompt buffer for CONN and return it."
  (let* ((base-name (let ((dir (acpe--working-directory conn)))
                      (if (file-equal-p dir acpe-scratch-directory)
                          "*acpe scratch*"
                        (format "*acpe: %s*" (acpe--project-name dir)))))
         (name (if-let* ((existing (get-buffer base-name))
                         (old-conn (buffer-local-value 'acpe--connection existing))
                         ((jsonrpc-running-p old-conn)))
                   (generate-new-buffer-name base-name)
                 base-name))
         (new-buffer-p (not (get-buffer name)))
         (buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (eq major-mode 'acpe-prompt-mode)
        (acpe-prompt-mode))
      (setq-local
       acpe--connection conn
       default-directory (acpe--working-directory conn)
       mode-line-process
       `((:eval
          (if (and acpe--connection
                   (> (jsonrpc-continuation-count acpe--connection) 0))
              ,(propertize ":%s" 'face 'warning)
            ":%s"))
         (acpe--connection
          (" "
           (:eval
            (when (acpe--pending-permissions acpe--connection)
              ,(propertize "?" 'face 'error
                           'mouse-face 'mode-line-highlight
                           'help-echo "mouse-1: accept permission"
                           'local-map (let ((map (make-sparse-keymap)))
                                        (define-key map [mode-line mouse-1] #'acpe-accept)
                                        map))))
           " ["
           (:eval
            (when-let* ((opts (acpe--config-options acpe--connection))
                        (mode-opt (cl-find "mode" opts
                                           :key (lambda (o) (plist-get o :id))
                                           :test #'equal))
                        (cur-val (plist-get mode-opt :currentValue))
                        (options (append (plist-get mode-opt :options) nil))
                        (cur-opt (cl-find cur-val options
                                          :key (lambda (v) (plist-get v :value))
                                          :test #'equal)))
              (plist-get cur-opt :name)))
           (:eval
            (when-let*
                ((usage (acpe--usage acpe--connection))
                 (used (car usage))
                 (size (cdr usage))
                 ((not (zerop size))))
              (format "/%d%%%%" (round (* 100.0 (/ (float used) size))))))
           "]"))))
      (add-hook 'kill-buffer-hook
                (lambda () (jsonrpc-shutdown acpe--connection))
                nil t)
      (setf (acpe--output-buffer conn) buffer)
      (when new-buffer-p
        (acpe--prompt-insert
         conn (concat
               "* Welcome to the Acpe prompt *\n"
               "Type /help for a list of commands.\n"
               "\n"
               (when-let* ((title (or (acpe--title conn)
                                      (acpe--last-prompt conn))))
                 (format "Session `%s' continued...\n\n" title)))))
      (acpe--prompt-update-mode-line conn))))


;;; Smart scroll

(defun acpe--smart-scroll-anchor ()
  "Return the start of output after the last tool call or user input."
  (save-excursion
    (goto-char
     (apply #'max (point-min)
            (or acpe--turn-start (point-min))
            (mapcar (lambda (prop)
                      (goto-char acpe--output-end)
                      (if-let* ((match (text-property-search-backward
                                        prop nil (lambda (_ v) v))))
                          (prop-match-end match)
                        (point-min)))
                    '(acpe-tool-call-id acpe-user-message))))
    (skip-chars-forward "\n" acpe--output-end)
    (point)))

(defvar-local acpe--smart-scroll-parked nil
  "Marker where smart scroll last left windows, or nil.")

(defun acpe--smart-scroll-reset (buffer)
  "Forget where windows showing BUFFER were parked by smart scroll."
  (with-current-buffer buffer
    (when acpe--smart-scroll-parked
      (set-marker acpe--smart-scroll-parked nil)
      (setq acpe--smart-scroll-parked nil))))

(defun acpe--smart-scroll-window (window anchor parked)
  "Scroll WINDOW to follow output or park it at ANCHOR.
PARKED is where WINDOW was last parked, or nil.  Return non-nil if
WINDOW was parked."
  (when (or (>= (window-point window) acpe--output-end)
            (eql (window-point window) parked))
    (let ((height (window-body-height window t)))
      (if (<= (cdr (window-text-pixel-size window anchor (point-max)
                                           nil (1+ height)))
              height)
          (progn
            (when parked
              (set-window-point window (point-max)))
            nil)
        (set-window-start window anchor)
        (set-window-point window anchor)
        t))))

(defun acpe-smart-scroll ()
  "Stop following output at the first text after the last tool call.
Like `eshell-smart-initialize', windows following the prompt scroll
along with output until that text reaches the top of the window,
then point is left there.  Typing jumps back to the prompt, see
`comint-scroll-to-bottom-on-input'.  If no window shows the buffer,
it is shown in a temporary one, so point is left there when it is
displayed.  For `acpe-output-hook'."
  (when-let* ((acpe--output-end)
              (anchor (acpe--smart-scroll-anchor)))
    (let* ((parked (and acpe--smart-scroll-parked
                        (marker-position acpe--smart-scroll-parked)))
           (windows (get-buffer-window-list nil nil t))
           (parked-p
            (if windows
                (let (parked-p)
                  (dolist (window windows parked-p)
                    (when (acpe--smart-scroll-window window anchor parked)
                      (setq parked-p t))))
              (save-window-excursion
                (let ((window (frame-first-window)))
                  (set-window-dedicated-p window nil)
                  (set-window-buffer window (current-buffer))
                  ;; Selected, so moving its point moves the buffer's
                  (with-selected-window window
                    (acpe--smart-scroll-window window anchor parked)))))))
      (acpe--smart-scroll-reset (current-buffer))
      (when parked-p
        (setq acpe--smart-scroll-parked (copy-marker anchor))))))


;;; Capture

(defvar-keymap acpe-capture-mode-map
  :doc "Keymap for `acpe-capture-mode'."
  "C-c C-c" #'acpe-capture-finalize
  "C-c C-k" #'acpe-capture-kill
  "M-p"     #'acpe-capture-previous-input
  "M-n"     #'acpe-capture-next-input)

(define-derived-mode acpe-capture-mode text-mode "Acpe Capture"
  "Major mode for writing the first prompt of a session, see `acpe-capture'."
  :interactive nil
  (setq-local header-line-format
              (substitute-command-keys
               "Capture prompt for a new session, finish \
`\\[acpe-capture-finalize]', abort `\\[acpe-capture-kill]'")))

(defvar acpe--capture-history nil
  "Prompts sent from capture buffers, most recent first.")

(defvar-local acpe--capture-history-index nil
  "Position in `acpe--capture-history', see `acpe-capture-previous-input'.")

(defun acpe--capture-buffer ()
  "Return the most recently selected capture buffer, or nil."
  (cl-find-if (lambda (buffer)
                (eq (buffer-local-value 'major-mode buffer) 'acpe-capture-mode))
              (buffer-list)))

;;;###autoload
(defun acpe-capture ()
  "Write the first prompt of a new session in a capture buffer.
The session is started in the current project when the prompt is sent.
With an active region, start with a reference to it.  While the buffer
is live, `acpe-insert' adds references to it.
\\<acpe-capture-mode-map>Type \\[acpe-capture-finalize] to start the \
session and send the prompt, or \\[acpe-capture-kill] to abort."
  (interactive)
  (let* ((default-directory (acpe--project-dir))
         (text (when (use-region-p)
                 (prog1 (acpe--reference default-directory)
                   (deactivate-mark))))
         (buffer (get-buffer-create
                  (format "*acpe capture: %s*" (acpe--project-name)))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'acpe-capture-mode)
        (acpe-capture-mode)))
    (pop-to-buffer buffer)
    (when text
      (acpe--insert-reference text))))

(defun acpe-capture-finalize ()
  "Start a new session and send the capture text as its first prompt."
  (interactive nil acpe-capture-mode)
  (let ((text (string-trim (buffer-string))))
    (when (string-empty-p text)
      (user-error "Empty prompt"))
    (let ((session (save-current-buffer
                     (let ((display-buffer-overriding-action
                            '(display-buffer-no-window (allow-no-window . t))))
                       (acpe)))))
      (add-to-history 'acpe--capture-history text)
      (acpe/send-input session text)
      (quit-window t)
      (message "Prompt sent to %s" (buffer-name session)))))

(defun acpe-capture-kill ()
  "Abort the capture and kill its buffer."
  (interactive nil acpe-capture-mode)
  (quit-window t))

(defun acpe-capture-previous-input (arg)
  "Replace the capture text with the ARGth previously captured prompt."
  (interactive "p" acpe-capture-mode)
  (unless acpe--capture-history
    (user-error "No capture history"))
  (setq acpe--capture-history-index
        (max 0 (min (1- (length acpe--capture-history))
                    (+ (or acpe--capture-history-index -1) arg))))
  (let ((inhibit-read-only t))
    (erase-buffer))
  (insert (nth acpe--capture-history-index acpe--capture-history)))

(defun acpe-capture-next-input (arg)
  "Replace the capture text with the ARGth next captured prompt."
  (interactive "p" acpe-capture-mode)
  (acpe-capture-previous-input (- arg)))


;;; List

(defun acpe--list-status (conn)
  "Return a propertized status string for CONN."
  (pcase-let ((`(,face ,label)
               (cond ((not (acpe--initialized-p conn))
                      '(shadow                    "Init"))
                     ((acpe--cancelling conn)
                      '(shadow                    "Stop"))
                     ((acpe--pending-permissions conn)
                      '(compilation-warning       "Perm"))
                     ((> (jsonrpc-continuation-count conn) 0)
                      '(compilation-mode-line-run "Busy"))
                     ((acpe--waiting conn)
                      '(success                   "Done"))
                     (t
                      '(compilation-info          "Idle")))))
    (propertize label 'font-lock-face face)))

(defvar acpe-list-max-entries 50)

(defvar-local acpe-list--show-inactive nil
  "Non-nil means also list stored sessions without a live connection.")

(defun acpe--list-entries ()
  "Return `tabulated-list-entries' for all live connections.
With `acpe-list--show-inactive', also include stored sessions.  The ID
of an entry is either a connection or a session store record."
  (append
   (mapcar
    (lambda (conn)
      (list conn
            (vector
             (acpe--list-status conn)
             (format-seconds "%Y, %D, %H, %M, %z%S ago"
                             (float-time (time-since (acpe--updated conn))))
             (if-let* ((dir (acpe--working-directory conn)))
                 (file-name-nondirectory (directory-file-name dir))
               "")
             (acpe--list-first-line (or (acpe--title conn)
                                        (acpe--last-prompt conn)))
             (string-join (map-values (acpe-info conn)) " "))))
    acpe--connections)
   (when acpe-list--show-inactive
     (cl-loop
      with live = (mapcar #'acpe--session-id acpe--connections)
      for record in (take acpe-list-max-entries (acpe--session-store-read))
      for title = (plist-get record :firstPrompt)
      for prompt = (plist-get record :lastPrompt)
      unless (member (plist-get record :sessionId) live)
      collect
      (list record
            (vector
             (propertize "Off" 'font-lock-face 'shadow)
             (format-seconds "%Y, %D, %H, %M, %z%S ago"
                             (float-time (time-since (plist-get record :updatedAt))))
             (file-name-nondirectory
              (directory-file-name (plist-get record :workingDirectory)))
             (acpe--list-first-line (or title prompt))
             (string-join (map-values (plist-get record :info)) " ")))))))

(defun acpe--list-first-line (text)
  "Return the first non-empty line of TEXT, or the empty string."
  (if (stringp text)
      (or (car (string-lines (substring-no-properties text) t)) "")
    ""))

(defun acpe--list-updated (id)
  "Return the last update time of list entry ID."
  (if (cl-typep id 'acpe-connection)
      (acpe--updated id)
    (plist-get id :updatedAt)))

(defun acpe--list-updated-less-p (a b)
  "Return non-nil if entry A was updated more recently than entry B."
  (time-less-p (acpe--list-updated (car b)) (acpe--list-updated (car a))))

(defvar-keymap acpe-list-mode-map
  :doc "Keymap for `acpe-list-mode'."
  :parent tabulated-list-mode-map
  "RET"     #'acpe-list-visit-buffer
  "C-c C-c" #'acpe-list-accept
  "C-c C-k" #'acpe-list-cancel
  "C-c r"   #'acpe-rename)

(define-derived-mode acpe-list-mode tabulated-list-mode "Acpe Menu"
  "Major mode listing acpe sessions.
\\{acpe-list-mode-map}"
  (setq tabulated-list-format
        [("Status"    6 t)
         ("Updated"   15 acpe--list-updated-less-p)
         ("Directory" 25 t)
         ("Title"     50 t)
         ("Info"      0 t)])
  (setq tabulated-list-entries #'acpe--list-entries)
  (setq tabulated-list-sort-key '("Updated"))
  (setq-local quit-window-kill-buffer t)
  (tabulated-list-init-header))

(defun acpe-list-visit-buffer (&optional single)
  "Visit the session buffer at point.
If optional argument SINGLE is non-nil, then also ensure there is only
one window."
  (interactive "P")
  (when-let* ((id (tabulated-list-get-id)))
    (if (cl-typep id 'acpe-connection)
        (switch-to-buffer (acpe--output-buffer id))
      (acpe--session-visit (plist-get id :sessionId)))
    (when single
      (delete-other-windows))))

(defun acpe-list-accept ()
  "Accept the oldest pending permission for the session at point."
  (interactive)
  (when-let* ((conn (tabulated-list-get-id))
              ((cl-typep conn 'acpe-connection)))
    (acpe-accept conn)
    (revert-buffer)))

(defun acpe-list-cancel ()
  "Cancel the current turn for the session at point."
  (interactive)
  (when-let* ((conn (tabulated-list-get-id))
              ((cl-typep conn 'acpe-connection)))
    (acpe-cancel conn)
    (revert-buffer)))

;;;###autoload
(defun acpe-list (&optional show-inactive other-window-p)
  "Display a list of all active acpe sessions.
With prefix argument SHOW-INACTIVE, also list stored sessions without a
live connection, across all directories.
OTHER-WINDOW-P says to use another window."
  (interactive "P")
  (with-current-buffer (get-buffer-create "*acpe list*")
    (unless (derived-mode-p 'acpe-list-mode)
      (acpe-list-mode))
    (setq acpe-list--show-inactive show-inactive)
    (revert-buffer)
    (if other-window-p
        (pop-to-buffer (current-buffer) t)
      (switch-to-buffer (current-buffer)))))

;;; Entry point

;;;###autoload
(defun acpe (&optional existing skip-project session)
  "Start an ACP session using `acpe-command'.
The working directory is the project root or `default-directory'.
EXISTING reuses a live connection instead of spawning a new process.
SKIP-PROJECT non-nil uses `default-directory' instead of the project root.
SESSION is a session ID to load or a connection to fork, otherwise a
new session is created.
Return the session buffer.

With \\[universal-argument], always start a new session even if one exists
for the current project."
  (interactive
   (let ((existing (unless current-prefix-arg (acpe--live-connection 'nowarn))))
     (list existing)))
  (if existing
      ;; Live connection exists, show its buffer.
      (pop-to-buffer (acpe--output-buffer existing)
                     '((display-buffer-reuse-window display-buffer-same-window)))
    (unless acpe-command (user-error "Set `acpe-command' first"))
    (let* ((cmd-list (split-string-and-unquote acpe-command))
           (name (car cmd-list))
           ;; XXX jsonrpc kills " *NAME stderr*" on connect, which
           ;; would close the stderr pipe of another live connection
           (conn-name (cl-loop for i from 1
                               for n = (if (= i 1) name (format "%s<%d>" name i))
                               unless (get-buffer (format " *%s stderr*" n))
                               return n))
           (working-dir (if skip-project
                            (expand-file-name default-directory)
                          (acpe--project-dir)))
           (conn
            (make-instance
             'acpe-connection
             :name conn-name
             :agent-name name
             :working-directory working-dir
             :request-dispatcher
             (lambda (conn method params)
               (apply #'acpe-handle-request conn method (append params nil)))
             :notification-dispatcher
             (lambda (conn method params)
               (apply #'acpe-handle-notification conn method (append params nil)))
             :on-shutdown #'acpe--on-shutdown
             :process
             (lambda (_c)
               (let ((process-environment (acpe--process-environment conn-name)))
                 (make-process
                  :name conn-name
                  :command cmd-list
                  :buffer (generate-new-buffer (format " *%s output*" conn-name))
                  ;; Must match the buffer `jsonrpc-process-connection'
                  ;; creates, otherwise it is killed along with the pipe
                  :stderr (get-buffer-create (format "*%s stderr*" conn-name))
                  :connection-type 'pipe
                  :noquery t
                  :coding 'utf-8-unix))))))
      (push conn acpe--connections)
      ;; Initialize and open session, then show buffer.
      (condition-case err
          (progn
            (acpe--initialize conn)
            (cond ((stringp session)
                   (acpe--session-load conn session working-dir))
                  ((cl-typep session 'acpe-connection)
                   (acpe--session-fork conn session))
                  (t (acpe--session-new conn)))
            (unless (acpe--output-buffer conn)
              (acpe--make-prompt-buffer conn))
            (message "[acpe] Connected to %s (session %s)"
                     name (acpe--session-id conn))
            (pop-to-buffer (acpe--output-buffer conn)
                           '((display-buffer-reuse-window display-buffer-same-window))))
        (t
         (jsonrpc-shutdown conn)
         (signal (car err) (cdr err)))))))

;;;###autoload
(defun acpe-scratch (&optional existing)
  "Start a scratch ACP session in `acpe-scratch-directory'.
EXISTING reuses a live connection instead of spawning a new process."
  (interactive
   (with-temp-buffer ; no buffer local `acpe--connection'
     (setq default-directory (expand-file-name acpe-scratch-directory))
     (list (unless current-prefix-arg (acpe--live-connection 'nowarn)))))
  (let ((default-directory (expand-file-name acpe-scratch-directory)))
    (acpe existing t)))

(defun acpe--session-visit (id)
  "Visit the acpe session ID, loading it if needed."
  (if-let* ((conn (cl-find id acpe--connections
                           :key #'acpe--session-id :test #'equal)))
      (pop-to-buffer (acpe--output-buffer conn)
                     '((display-buffer-reuse-window display-buffer-same-window)))
    (let* ((record (or (cl-find id (acpe--session-store-read)
                                :key (lambda (e) (plist-get e :sessionId))
                                :test #'equal)
                       (user-error "Unknown acpe session %s" id)))
           (acpe-command (if-let* ((command (plist-get record :command)))
                             (combine-and-quote-strings command)
                           acpe-command))
           (default-directory (plist-get record :workingDirectory)))
      (acpe nil t id))))

;;; Scripting

;; Functions named acpe/NAME are described to agents in the system
;; prompt, see `acpe-default-system-prompt'.  Agents call them through
;; emacsclient, so their docstrings are written for agents.

(defun acpe--get-buffer (buffer-or-name)
  "Return buffer BUFFER-OR-NAME or signal an error."
  (or (get-buffer buffer-or-name)
      (user-error "No buffer named %s" buffer-or-name)))

(defun acpe/session-status (buffer)
  "Return the status of the agent session in BUFFER.
One of `idle', `busy' while answering a prompt, `permission' while
waiting for the user to grant a permission, or `exited'.  Poll until
`idle' before reading the reply or sending more input.  If `permission',
tell the user instead of waiting."
  (with-current-buffer (acpe--get-buffer buffer)
    (unless (derived-mode-p 'acpe-prompt-mode)
      (user-error "Not an agent session: %s" (buffer-name)))
    (let ((conn acpe--connection))
      (cond ((not (and conn (jsonrpc-running-p conn))) 'exited)
            ((acpe--pending-permissions conn) 'permission)
            ((> (jsonrpc-continuation-count conn) 0) 'busy)
            (t 'idle)))))

(defun acpe/buffers ()
  "Return a list of plists describing buffers.
Each has :name, :mode and :directory.  Agent sessions also have
:connection, :agent, :title and :status, see `acpe/session-status'.
Buffers in modes derived from `comint-mode' run shells and REPLs."
  (cl-loop
   for buffer in (buffer-list)
   for name = (buffer-name buffer)
   unless (string-prefix-p " " name)
   collect (with-current-buffer buffer
             `( :name ,name :mode ,major-mode :directory ,default-directory
                ,@(when (and (derived-mode-p 'acpe-prompt-mode)
                             acpe--connection)
                    (list :connection (jsonrpc-name acpe--connection)
                          :agent (acpe--agent-name acpe--connection)
                          :title (acpe--title acpe--connection)
                          :status (acpe/session-status buffer)))))))

(defun acpe/buffer-tail (buffer &optional chars)
  "Return the last CHARS characters of BUFFER as plain text.
CHARS defaults to 4000."
  (with-current-buffer (acpe--get-buffer buffer)
    (save-restriction
      (widen)
      (buffer-substring-no-properties
       (max (point-min) (- (point-max) (or chars 4000)))
       (point-max)))))

(defun acpe/send-input (buffer input)
  "Send INPUT to a shell, REPL or agent session BUFFER, as if typed.
Input the user has typed but not sent is kept.  Signal an error if
BUFFER is an agent session that is not idle."
  (with-current-buffer (acpe--get-buffer buffer)
    (unless (derived-mode-p 'comint-mode)
      (user-error "Not a comint buffer: %s" (buffer-name)))
    (when (derived-mode-p 'acpe-prompt-mode)
      (let ((status (acpe/session-status (current-buffer))))
        (unless (eq status 'idle)
          (user-error "Session %s is %s" (buffer-name) status))))
    (let* ((proc (or (get-buffer-process (current-buffer))
                     (user-error "No process in %s" (buffer-name))))
           (draft (delete-and-extract-region (process-mark proc)
                                             (point-max))))
      (goto-char (point-max))
      (insert input)
      (comint-send-input)
      (goto-char (point-max))
      (insert draft)
      nil)))

(defun acpe/shell (directory)
  "Start a shell in DIRECTORY without displaying it.
Return the name of its buffer."
  (let ((default-directory (file-name-as-directory
                            (expand-file-name directory))))
    (save-window-excursion
      (buffer-name (shell (generate-new-buffer-name "*shell*"))))))

;;; Org links

(declare-function org-link-store-props "ol" (&rest plist))
(declare-function org-link-set-parameters "ol" (type &rest parameters))

(defun acpe--org-store-link ()
  "Store an Org link to the current acpe session."
  (when-let* (((derived-mode-p 'acpe-prompt-mode))
              (id (acpe--session-id acpe--connection)))
    (org-link-store-props :type "acpe"
                          :link (concat "acpe:" id)
                          :description (or (acpe--title acpe--connection)
                                           (acpe--last-prompt acpe--connection)))))

(defun acpe--org-follow-link (id _)
  "Visit the acpe session ID, loading it if needed."
  (acpe--session-visit id))

(with-eval-after-load 'ol
  (org-link-set-parameters "acpe"
                           :follow #'acpe--org-follow-link
                           :store #'acpe--org-store-link))

(provide 'acpe)

;; Local Variables:
;; checkdoc-force-docstrings-flag: nil
;; End:

;;; acpe.el ends here
