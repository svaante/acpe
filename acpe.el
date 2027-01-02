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
  '(acpe-dirtrack acpe-prtrack)
  "Functions called for each tool call and tool call update.
Each function is called with the connection and the tool call's data
so far, a plist with keys such as :rawInput, :rawOutput and :locations.
Use it to follow the agent around, or to pick things out of tool calls
and keep them in `acpe-info'."
  :type 'hook)

(defcustom acpe-protocol-version 2
  "Highest ACP version to ask the agent for at initialize.
An agent that does not speak it answers with an older version, which
acpe then speaks instead."
  :type '(choice (const :tag "ACP v2" 2) (const :tag "ACP v1" 1)))

(defcustom acpe-close-sessions-on-exit t
  "Non-nil means close all sessions when Emacs exits.
Set it to nil if `acpe-command' runs agents that outlive Emacs, to
leave their sessions as `acpe-disconnect' does."
  :type 'boolean)

(defcustom acpe-session-store-file
  (locate-user-emacs-file "acpe-sessions.eld")
  "File where acpe stores known session IDs for later resume."
  :type 'file)

(defcustom acpe-session-store-functions '(acpe-tramp-session-stores)
  "Functions returning more session stores to list sessions from.
Each is called with no arguments and returns a list of files, such
as the stores of other hosts.  They are only read: sessions in them can
be resumed, and are then saved in `acpe-session-store-file'."
  :type 'hook
  :options '(acpe-tramp-session-stores))

(defcustom acpe-scratch-directory temporary-file-directory
  "Working directory used for scratch ACP sessions."
  :type 'directory)

(defcustom acpe-system-prompt 'acpe-interop-system-prompt
  "Text appended to the agent's system prompt.
A string, a function called with the connection that returns a string,
or nil for none.  Only sent to agents that support system prompts."
  :type '(choice string function (const :tag "None" nil)))

(defcustom acpe-session-meta nil
  "Plist sent as `_meta' when creating, loading or forking a session.
A plist, a function called with the connection that returns one, or
nil for none.  Nil values in the plist are sent as JSON null."
  :type '(choice (const :tag "None" nil) plist function))

(defcustom acpe-markdown-command "pandoc --from markdown --to html"
  "Shell command to convert markdown to HTML.  Nil for raw text."
  :type '(choice string (const nil)))

(defcustom acpe-finished-hook '(acpe-notify-finished acpe-waiting-stamp)
  "Hook run after the agent completes its response.
Called with the connection as argument."
  :type 'hook)

(defcustom acpe-output-hook '(acpe-smart)
  "Hook run in the prompt buffer after output is inserted."
  :type 'hook
  :options '(acpe-smart))

(defcustom acpe-permission-hook '(acpe-notify-permission
                                  acpe-waiting-stamp
                                  acpe-waiting-permission-message)
  "Hook run when the agent requests permission to perform action.
Called with the connection as argument."
  :type 'hook)

(defcustom acpe-prompt-mode-hook '(acpe-interop-setup)
  "Hook run when entering `acpe-prompt-mode'."
  :type 'hook
  :options '(acpe-interop-setup))

(defcustom acpe-title-face-function 'acpe-facepaint
  "Function returning the face to show a session's title in.
Called with the session ID, returns a face or nil for none.  Used in
the header line and in `acpe-list', there also for stored sessions."
  :type '(choice function (const :tag "None" nil)))


;;; Connection

(defvar acpe-client-capabilities-meta '(:terminal_output t)
  "Plist sent as `_meta' of the client capabilities at initialize.")

(defvar acpe--connections nil
  "List of active ACP connections.")

(defvar acpe--quota nil
  "Alist of server keys to account quota pools.
Keys come from `acpe--quota-key' and values from the last `quota/status'
answer or `quota/status_update' notification for that server.")

(defvar acpe--listed-sessions nil
  "Alist of agents to the sessions they listed last.
Keys come from `acpe--quota-key' and values are lists of session store
records.  They are the agent's data and never saved to a store.")

(defvar acpe--listing nil
  "Alist of agents being asked for their sessions.
Keys come from `acpe--quota-key' and values are the live connection
asked, or nil for an agent started to be asked.")

(defvar-local acpe--connection nil
  "Buffer-local `acpe-connection' for prompt and control buffers.")

(defclass acpe-connection (jsonrpc-process-connection)
  ((agent-name
    :accessor acpe--agent-name :initarg :agent-name :initform "unknown"
    :documentation "Name of the agent.")
   (protocol-version
    :accessor acpe--protocol-version :initform 1
    :documentation "ACP version agreed on at initialize.")
   (capabilities
    :accessor acpe--capabilities :initform nil
    :documentation "Agent capabilities from initialize response.")
   (state
    :accessor acpe--state :initform nil
    :documentation "Session state from the last ACP v2 state_update.")
   (terminals
    :accessor acpe--terminals :initform nil
    :documentation "Alist of ACP v2 terminal IDs to their output bytes.")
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
   (pending-prompts
    :accessor acpe--pending-prompts :initform 0
    :documentation "Number of prompts sent that the agent has not answered.")
   (messages
    :accessor acpe--messages :initform (make-hash-table :test #'equal)
    :documentation "Messages in the buffer by `acpe--message-key'.
The value is `own' for a prompt sent from here, otherwise `shown'.")
   (held-messages
    :accessor acpe--held-messages :initform nil
    :documentation "User messages that may be prompts sent from here.
A list of (ID MARKER . UPDATES), latest first, see
`acpe--hold-user-message'.")
   (usage
    :accessor acpe--usage :initform nil
    :documentation "Cons (USED . SIZE) from usage_update.")
   (updated
    :accessor acpe--updated :initform nil
    :documentation "Time of last message to or from the agent.")
   (created
    :accessor acpe--created :initform nil
    :documentation "Time the session was created.")
   (info
    :accessor acpe-info :initform nil
    :documentation "Plist of information gathered about the session.
Values are strings, shown in the header line and session list.  See
`acpe-tool-call-functions'."))
  :documentation "ACP connection to a coding agent.")

(defun acpe--v2-p (conn)
  "Return non-nil if CONN speaks ACP v2."
  (eql (acpe--protocol-version conn) 2))

(defun acpe--busy-p (conn)
  "Return non-nil if the agent on CONN is working on a turn.
In ACP v2 the agent reports its state, also for turns it starts on
its own.  In ACP v1 a turn lasts as long as its prompt request."
  (if (acpe--v2-p conn)
      (member (acpe--state conn) '("running" "requires_action"))
    ;; Listing sessions is not a turn
    (> (jsonrpc-continuation-count conn)
       (if (rassq conn acpe--listing) 1 0))))

(defun acpe--capability-p (conn v1-path v2-path)
  "Return non-nil if the agent on CONN declares a capability.
V1-PATH and V2-PATH are the keys leading to it in the capabilities
of ACP v1 and v2."
  (let ((caps (acpe--capabilities conn))
        (path (if (acpe--v2-p conn) v2-path v1-path)))
    (while (cdr path)
      (setq caps (plist-get caps (pop path))))
    ;; `json-parse-string' reads the empty {} capability as nil
    (and (plist-member caps (car path))
         (not (eq (plist-get caps (car path)) :json-false)))))

(defun acpe--config-option (conn id)
  "Return CONN's config option ID, or nil."
  (cl-find id (acpe--config-options conn)
           :key (lambda (o) (or (plist-get o :configId) (plist-get o :id)))
           :test #'equal))

(defun acpe--waiting-p (conn)
  "Return non-nil if CONN is idle or waiting for a permission."
  (and (jsonrpc-running-p conn)
       (or (acpe--pending-permissions conn)
           (not (acpe--busy-p conn)))))


;;; Transport

(cl-defmethod initialize-instance :after ((conn acpe-connection) _slots)
  "Install newline-framed process filter on CONN."
  (when-let* ((proc (ignore-errors (jsonrpc--process conn))))
    (set-process-filter proc #'acpe--process-filter)))

(defun acpe--run-at-time (time function &rest args)
  "Like `run-at-time' without REPEAT, also while TRAMP waits.
TRAMP binds `timer-list' then, so timers made by process filters and
sentinels would be lost.  TIME, FUNCTION and ARGS are as there."
  (let ((timer-list (default-toplevel-value 'timer-list)))
    (prog1 (apply #'run-at-time time nil function args)
      (set-default-toplevel-value 'timer-list timer-list))))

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
          (acpe--run-at-time 0 (lambda (msg)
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
      (acpe--update-permission-queue-positions conn)
      (run-hook-with-args 'acpe-permission-hook conn)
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

(defun acpe--file-name (conn path)
  "Return PATH from the agent of CONN as a file name in this Emacs.
An agent working in a remote directory sends paths on that host."
  (concat (file-remote-p (acpe--working-directory conn)) path))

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
       :resource ( :uri ,(concat "file://" (file-local-name path)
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
                                        &key sessionId options toolCall subject
                                        &allow-other-keys)
  "Handle permission request OPTIONS on CONN for SESSIONID.
TOOLCALL is the tool call asking in ACP v1, SUBJECT says what asks in v2."
  (unless (equal sessionId (acpe--session-id conn))
    (jsonrpc-error "Unknown session: %s" sessionId))
  (setq toolCall (or toolCall
                     (plist-get subject :toolCall)
                     (when-let* ((id (plist-get subject :toolCallId)))
                       `(:toolCallId ,id))))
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
    `( :acpe-deferred t
       :options ,(append options nil)
       :toolCallId ,(plist-get toolCall :toolCallId))))

(defun acpe--reply-cancelled (conn item)
  "Reply to the pending permission ITEM on CONN with cancelled."
  (jsonrpc-connection-send conn
                           :id (plist-get item :id)
                           :method (plist-get item :method)
                           :result '(:outcome (:outcome "cancelled"))))

(cl-defmethod acpe-handle-notification (conn (_method (eql $/cancel_request))
                                             &key requestId &allow-other-keys)
  "Withdraw the pending permission REQUESTID on CONN.
The agent no longer needs an answer, but still expects a reply."
  (when-let* ((item (cl-find requestId (acpe--pending-permissions conn)
                             :key (lambda (item) (plist-get item :id))
                             :test #'equal)))
    (setf (acpe--pending-permissions conn)
          (remq item (acpe--pending-permissions conn)))
    (acpe--reply-cancelled conn item)
    (acpe--update-permission-queue-positions conn)))


;;; Prompt vars

(defconst acpe--input-prompt "> "
  "Input prompt string for `acpe-prompt-mode'.")

(defvar-local acpe--output-end nil
  "Marker before the input prompt; insertion-type t advances it past inserts.")

(defvar-local acpe--turn-start nil
  "Marker where output of the last prompt sent from this buffer starts.")

(defvar acpe--prompt-overlay-arrow nil
  "`acpe-prompt-mode' marker for `overlay-arrow-variable-list'.")


;;; Undo

(defun acpe--undo-shift (offset)
  "Move all positions in `buffer-undo-list' by OFFSET."
  ;; In place, as `pending-undo-list' shares it
  (cl-loop for cell on buffer-undo-list
           do (setcar cell (undo-adjust-elt (car cell)
                                            `((1 . ,(- offset)))))))

(defmacro acpe--with-output (&rest body)
  "Run BODY, which changes output above the input, without recording undo."
  (declare (indent 0) (debug t))
  (cl-with-gensyms (size)
    `(let ((,size (buffer-size)))
       (prog1 (let ((inhibit-read-only t)
                    (buffer-undo-list t))
                ,@body)
         (acpe--undo-shift (- (buffer-size) ,size))))))


;;; Inbound notifications

(defun acpe--update-permission-queue-positions (conn)
  "Move the overlay arrow to the first pending permission on CONN, or hide it."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (force-mode-line-update t) ; put or remove ? from mode-lines
      (if-let* ((first (car (acpe--pending-permissions conn))))
          (when-let* ((id (plist-get (plist-get first :deferred) :toolCallId)))
            ;; Find our tool call line
            (save-excursion
              (goto-char (point-min))
              (when-let* ((match (text-property-search-forward
                                  'acpe-tool-call-id id #'equal))
                          (tool-data (get-text-property (prop-match-beginning match)
                                                        'acpe-tool-call-data)))
                (goto-char (prop-match-beginning match))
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

(defun acpe--output-end-message-p (conn prop update)
  "Return non-nil if CONN's output ends in the message of chunk UPDATE.
That is text with property PROP from the message with UPDATE's
messageId, which ACP v1 chunks may leave out."
  (and (acpe--output-end-get conn prop)
       (equal (acpe--output-end-get conn 'acpe-message-id)
              (acpe--message-key update))))

(defun acpe--message-key (update)
  "Return what identifies the message of UPDATE, a cons (KIND . ID).
Message IDs are only unique among messages of the same kind."
  (cons (string-remove-suffix "_chunk" (plist-get update :sessionUpdate))
        (plist-get update :messageId)))

(defun acpe--insert-message (conn update &rest strings)
  "Insert STRINGS, a part of the message of UPDATE, in CONN's buffer."
  (let ((key (acpe--message-key update)))
    (when (cdr key)
      (puthash key 'shown (acpe--messages conn)))
    (acpe--prompt-insert conn (propertize (apply #'concat strings)
                                          'acpe-message-id key))))

(defun acpe--hold-user-message (conn update)
  "Return non-nil if UPDATE is for a user message not to show now.
The agent sends a copy of each prompt, which is in CONN's buffer already
if it was sent from here.  The messageId in the reply to the prompt tells
which one that is, and may come before or after the copy.  Until then
hold the message, see `acpe--prompt-answered'."
  (when (and (acpe--v2-p conn)
             (member (plist-get update :sessionUpdate)
                     '("user_message" "user_message_chunk")))
    (pcase (gethash (acpe--message-key update) (acpe--messages conn))
      ('own t)
      ('shown nil)
      ((guard (> (acpe--pending-prompts conn) 0))
       (let ((id (plist-get update :messageId)))
         (unless (assoc id (acpe--held-messages conn))
           (push (list id (with-current-buffer (acpe--output-buffer conn)
                            (copy-marker acpe--output-end)))
                 (acpe--held-messages conn)))
         (push update (cddr (assoc id (acpe--held-messages conn)))))
       t))))

(defun acpe--prompt-answered (conn id)
  "Note that CONN's agent answered a prompt, which got the messageId ID.
ID is nil if the prompt failed.  Once no prompt is left unanswered, show
the held user messages where they came in, as they are from others."
  (cl-decf (acpe--pending-prompts conn))
  (when id
    (puthash (cons "user_message" id) 'own (acpe--messages conn))
    (setf (acpe--held-messages conn)
          (assoc-delete-all id (acpe--held-messages conn))))
  (when (and (zerop (acpe--pending-prompts conn))
             (buffer-live-p (acpe--output-buffer conn)))
    ;; Latest first, so that those at the same position end up in order
    (pcase-dolist (`(,_ ,marker . ,updates)
                   (cl-shiftf (acpe--held-messages conn) nil))
      (with-current-buffer (marker-buffer marker)
        ;; The message before it may have ended since, with a newline
        (when (and (< marker acpe--output-end)
                   (not (eq (char-before marker) ?\n))
                   (eq (char-after marker) ?\n))
          (set-marker marker (1+ marker))))
      (acpe--call-at-output
       conn marker
       (lambda ()
         (dolist (update (reverse updates))
           (acpe-handle-notification conn 'session/update
                                     :sessionId (acpe--session-id conn)
                                     :update update))))
      (set-marker marker nil))))

(defun acpe--call-at-output (conn pos function)
  "Call FUNCTION with the output in CONN's buffer ending at POS.
Set off what it inserts from the output that follows."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (if (= pos acpe--output-end)
          (funcall function)
        (let ((start (if (markerp pos) (marker-position pos) pos))
              (acpe--output-end (copy-marker pos t))
              (comint-last-prompt nil))
          (funcall function)
          (acpe--flush-thought-chunks conn)
          (acpe--flush-message-chunks conn)
          (when (> acpe--output-end start)
            (save-excursion
              (goto-char acpe--output-end)
              (let ((newlines (- (skip-chars-forward "\n")
                                 (progn (goto-char acpe--output-end)
                                        (skip-chars-backward "\n")))))
                (goto-char acpe--output-end)
                (acpe--with-output
                  (insert (make-string (max 0 (- 2 newlines)) ?\n))))))
          (set-marker acpe--output-end nil))))))

(defun acpe--delete-message (conn update)
  "Delete the message of UPDATE from CONN's buffer.
Return the position it started at, or nil if it is not there."
  (let ((key (acpe--message-key update))
        (buffer (acpe--output-buffer conn))
        (start nil))
    (when (and (gethash key (acpe--messages conn))
               (buffer-live-p buffer))
      (remhash key (acpe--messages conn))
      (with-current-buffer buffer
        (acpe--with-output
          ;; Tool calls may have split it
          (let ((end (marker-position acpe--output-end)))
            (while (> end (point-min))
              (let ((beg (previous-single-property-change
                          end 'acpe-message-id nil (point-min))))
                (when (equal (get-text-property beg 'acpe-message-id) key)
                  (delete-region beg end)
                  (setq start beg))
                (setq end beg)))))))
    start))

(cl-defmethod acpe-handle-notification (conn (_method (eql quota/status_update))
                                        &key pools &allow-other-keys)
  "Record the account quota POOLS for CONN's server."
  (acpe--set-quota conn pools))

(cl-defmethod acpe-handle-notification (conn (_method (eql session/update))
                                             &key sessionId update &allow-other-keys)
  "Handle session/update UPDATE from CONN for SESSIONID."
  (when (and (equal sessionId (acpe--session-id conn))
             (not (acpe--hold-user-message conn update)))
    (pcase (plist-get update :sessionUpdate)
      ("available_commands_update"
       (setf (acpe--slash-commands conn)
             (append (plist-get update :availableCommands) nil)))
      ("config_option_update"
       (setf (acpe--config-options conn)
             (append (plist-get update :configOptions) nil))
       (acpe--prompt-update-mode-line conn))
      ("current_mode_update"
       (when-let* ((opt (acpe--config-option conn "mode")))
         (setf (plist-get opt :currentValue) (plist-get update :currentModeId))
         (acpe--prompt-update-mode-line conn)))
      ("state_update"
       (let ((busy-p (acpe--busy-p conn)))
         (setf (acpe--state conn) (plist-get update :state))
         (cond ((acpe--busy-p conn)
                (unless busy-p
                  (acpe--prompt-update-mode-line conn)))
               (busy-p
                (acpe--turn-finished
                 conn (plist-get update :stopReason)
                 (map-nested-elt update '(:error :message)))))))
      ("user_message_chunk"
       (acpe--flush-thought-chunks conn)
       (acpe--flush-message-chunks conn)
       (when-let* ((content (plist-get update :content))
                   ((equal (plist-get content :type) "text"))
                   (text (plist-get content :text)))
         (unless (acpe--output-end-message-p conn 'acpe-user-message update)
           (acpe--insert-message
            conn update
            "\n" (propertize acpe--input-prompt
                             'font-lock-face 'comint-highlight-prompt
                             'acpe-replay-prompt t)))
         (acpe--insert-message
          conn update (propertize text
                                  'font-lock-face 'comint-highlight-input
                                  'acpe-user-message t))
         ;; Fold the whole message again, chunks may split its prefix
         (with-current-buffer (acpe--output-buffer conn)
           (let ((start (previous-single-property-change
                         acpe--output-end 'acpe-user-message)))
             ;; Show it as output, without the input prompt
             (when (and (acpe--fold-delivered start acpe--output-end)
                        (get-text-property (1- start) 'acpe-replay-prompt))
               (acpe--with-output
                 (delete-region (previous-single-property-change
                                 start 'acpe-replay-prompt)
                                start)))))))
      ("agent_thought_chunk"
       (acpe--flush-message-chunks conn)
       (unless (acpe--output-end-message-p conn 'acpe-thought-pending update)
         (acpe--flush-thought-chunks conn))
       (when-let* ((content (plist-get update :content))
                   ((equal (plist-get content :type) "text"))
                   (text (plist-get content :text)))
         (let* ((pending-p (acpe--output-end-get conn 'acpe-thought-pending))
                (invisible (cond ((not pending-p) 'acpe-detail)
                                 ((acpe--output-end-get conn 'invisible)))))
           (unless pending-p
             (acpe--insert-message conn update
                                   "\n" (acpe--render-thought-line))
             (setq text (concat "\n" text)))
           (acpe--insert-message
            conn update (propertize text
                                    'font-lock-face 'shadow
                                    'acpe-thought-pending t
                                    'acpe-detail 'details
                                    'acpe-details t
                                    'invisible invisible)))))
      ("agent_message_chunk"
       (acpe--flush-thought-chunks conn)
       (when-let* ((content (plist-get update :content))
                   ((equal (plist-get content :type) "text"))
                   (text (plist-get content :text)))
         (unless (acpe--output-end-message-p conn 'acpe-message-chunk update)
           (acpe--flush-message-chunks conn)
           ;; Separate message from preceding tool call or user
           ;; message with a blank line
           (let ((sep (if (or (acpe--output-end-get conn 'acpe-tool-call-id)
                              (acpe--output-end-get conn 'acpe-user-message))
                          "\n\n"
                        "\n")))
             (acpe--insert-message
              conn update (propertize sep 'acpe-message-chunk t))))
         (acpe--insert-message conn update (propertize text
                                                       'acpe-message-chunk t
                                                       'acpe-message-raw t))
         (when acpe-markdown-command
           (acpe--render-message-chunks conn))))
      ((and (or "user_message" "agent_message" "agent_thought") kind)
       ;; Show the content as chunks, a new messageId starts the message.
       ;; Content replaces that of a message shown before.
       (let ((show (lambda ()
                     (seq-doseq (block (plist-get update :content))
                       (acpe-handle-notification
                        conn 'session/update
                        :sessionId sessionId
                        :update `( :sessionUpdate ,(concat kind "_chunk")
                                   :messageId ,(plist-get update :messageId)
                                   :content ,block)))))
             (start (and (plist-member update :content)
                         (acpe--delete-message conn update))))
         (if start
             (acpe--call-at-output conn start show)
           (funcall show))))
      ("tool_call"
       (acpe--insert-tool-call conn update))
      ("tool_call_content_chunk"
       ;; Add the content to the tool call's, as an update of all of it
       (let ((id (plist-get update :toolCallId)))
         (acpe-handle-notification
          conn 'session/update
          :sessionId sessionId
          :update `( :sessionUpdate "tool_call_update"
                     :toolCallId ,id
                     :content ,(vconcat
                                (plist-get (acpe--tool-call-data conn id)
                                           :content)
                                (list (plist-get update :content)))))))
      ("tool_call_update"
       ;; Terminal output is a snapshot of the command output
       (when-let* ((output (or (thread-first update
                                             (plist-get :_meta)
                                             (plist-get :terminal_output)
                                             (plist-get :data))
                               (acpe--terminal-output
                                conn (plist-get update :content)))))
         (setq update (cl-list* :rawOutput output update)))
       (if-let* ((id (plist-get update :toolCallId))
                 (data (apply #'acpe--update-tool-call conn id update)))
           (run-hook-with-args 'acpe-tool-call-functions conn data)
         (if (acpe--v2-p conn)
             ;; ACP v2 has no tool_call, the first update starts the call
             (acpe--insert-tool-call conn update)
           (run-hook-with-args 'acpe-tool-call-functions conn update))))
      ((or "terminal_update" "terminal_output_chunk")
       (when-let* ((id (plist-get update :terminalId))
                   (data (or (plist-get update :data)
                             (map-nested-elt update '(:output :data)))))
         (let ((cell (assoc id (acpe--terminals conn))))
           (unless cell
             (push (setq cell (list id)) (acpe--terminals conn)))
           ;; A chunk adds to the output, an update replaces it
           (setcdr cell (concat (when (plist-get update :data) (cdr cell))
                                (base64-decode-string data)))
           (when-let* ((call (acpe--terminal-tool-call conn id)))
             (run-hook-with-args
              'acpe-tool-call-functions conn
              (acpe--update-tool-call
               conn call :rawOutput (decode-coding-string (cdr cell) 'utf-8)))))))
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
      ((or "plan" "plan_update" "plan_removed")
       (acpe--flush-thought-chunks conn)
       (acpe--flush-message-chunks conn)
       ;; TODO Figure out what to do on plan
       )))
  nil)


;;; Output rendering

(defvar-keymap acpe--link-keymap
  :doc "Keymap on links, `shr-map' moving between all buttons."
  :parent shr-map
  "TAB" #'forward-button)

(defvar-keymap acpe--message-map
  :doc "Keymap on rendered messages, moving between all buttons."
  "TAB" #'forward-button)

(defun acpe--fill-width (&optional buffer)
  "Return the number of columns to fill text in BUFFER to.
That is `shr-width', or the width of the window showing BUFFER up to 80."
  (or shr-width
      (min 80 (window-max-chars-per-line
               (or (get-buffer-window buffer t) (selected-window))))))

(declare-function org-src-get-lang-mode "org-src" (lang))

(defun acpe--code-mode (lang)
  "Return the major mode for code in LANG, or nil.
That is the mode of LANG's Org source blocks, see `org-src-lang-modes'.
As LANG comes from the agent, it must be a major mode some file gets,
not any function named LANG-mode."
  (require 'org-src)
  (let ((mode (org-src-get-lang-mode lang)))
    (and (fboundp mode)
         (or (rassq mode auto-mode-alist)
             (rassq mode interpreter-mode-alist)
             (rassq mode major-mode-remap-alist))
         mode)))

(defun acpe--shr-tag-pre (dom)
  "Render the pre DOM, fontifying it in the mode of its language.
The language is a class on it, as pandoc writes it."
  (if-let* ((mode (cl-some #'acpe--code-mode
                           (split-string (or (dom-attr dom 'class) ""))))
            (code (condition-case nil
                      (with-temp-buffer
                        (insert (if (fboundp 'dom-inner-text)
                                    (dom-inner-text dom)
                                  (with-no-warnings (dom-texts dom ""))))
                        ;; sh-mode says how it indents
                        (let ((inhibit-message t)
                              (message-log-max nil))
                          (delay-mode-hooks (funcall mode)))
                        (font-lock-ensure)
                        (buffer-string))
                    (error nil))))
      (shr-tag-pre (dom-node 'pre nil code))
    (shr-tag-pre dom)))

(defun acpe--render-html ()
  "Render the HTML in the current buffer, returning a propertized string."
  (let ((shr-external-rendering-functions
         (cons '(pre . acpe--shr-tag-pre) shr-external-rendering-functions)))
    (shr-render-region (point-min) (point-max)))
  (goto-char (point-min))
  ;; Move 'face properties to 'font-lock-face
  (while (< (point) (point-max))
    (let* ((pos (point))
           (next (or (next-single-property-change pos 'face)
                     (point-max))))
      (when-let* ((face (get-text-property pos 'face)))
        (put-text-property pos next 'font-lock-face face))
      (goto-char next)))
  ;; Let TAB on links move to thoughts and tool calls too
  (alter-text-property (point-min) (point-max) 'keymap
                       (lambda (map) (if (eq map shr-map) acpe--link-keymap map)))
  (buffer-string))

(defun acpe--render-markdown (text)
  "Render TEXT as markdown, returning a propertized string.
It is filled to `acpe--fill-width' for the current buffer."
  (if (not acpe-markdown-command)
      text
    (condition-case _
        (let ((shr-width (acpe--fill-width)))
          (with-temp-buffer
            (insert text)
            (let ((args (split-string-and-unquote acpe-markdown-command))
                  (default-directory temporary-file-directory))
              (apply #'call-process-region
                     (point-min) (point-max)
                     (car args) t t nil (cdr args)))
            (acpe--render-html)))
      (error text))))

(defvar acpe--markdown-queue nil
  "Markdown waiting for a process, a list of (TEXT CALLBACK WIDTH).")

(defvar acpe--markdown-processes 0
  "Number of running markdown processes.")

(defun acpe--render-markdown-async (text callback)
  "Render TEXT as markdown and call CALLBACK with the propertized string.
It is filled to `acpe--fill-width' for the current buffer, as of now.
Processes run in parallel, at most `num-processors' at a time.
CALLBACK is called with nil if rendering fails."
  (setq acpe--markdown-queue
        (nconc acpe--markdown-queue
               (list (list text callback (acpe--fill-width)))))
  (acpe--markdown-run-queue))

(defun acpe--markdown-run-queue ()
  "Start markdown processes for `acpe--markdown-queue'."
  (while (and acpe--markdown-queue
              (< acpe--markdown-processes (num-processors)))
    (pcase-let* ((`(,text ,callback ,width) (pop acpe--markdown-queue))
                 (buffer (generate-new-buffer " *acpe-markdown*"))
                 (stderr (generate-new-buffer " *acpe-markdown stderr*"))
                 (proc nil))
      (condition-case err
          (let ((default-directory temporary-file-directory))
            (setq proc
                  (make-process
                   :name "acpe-markdown"
                   :buffer buffer
                   :command (split-string-and-unquote acpe-markdown-command)
                   :stderr stderr
                   :connection-type 'pipe
                   :noquery t
                   :coding 'utf-8-unix
                   :sentinel
                   (lambda (proc _event)
                     (unless (process-live-p proc)
                       (cl-decf acpe--markdown-processes)
                       (unwind-protect
                           (funcall
                            callback
                            (if (and (eq (process-status proc) 'exit)
                                     (eql (process-exit-status proc) 0))
                                (with-current-buffer buffer
                                  (let ((shr-width width))
                                    (acpe--render-html)))
                              (message "[acpe] Markdown rendering failed: %s"
                                       (with-current-buffer stderr
                                         (string-trim (buffer-string))))
                              nil))
                         (kill-buffer buffer)
                         (kill-buffer stderr)
                         (acpe--markdown-run-queue))))))
            (cl-incf acpe--markdown-processes)
            (process-send-string proc text)
            (process-send-eof proc))
        (error
         (message "[acpe] Markdown rendering failed: %s"
                  (error-message-string err))
         (if proc
             ;; The sentinel cleans up
             (delete-process proc)
           (kill-buffer buffer)
           (kill-buffer stderr)
           (funcall callback nil)))))))

(defun acpe--render-markdown-region (start end &optional suffix)
  "Render the markdown between START and END in the current buffer.
Trailing whitespace is replaced by SUFFIX right away.  The text is
replaced by its rendering once that is done, unless it has changed,
taking on the text properties it has at its start by then."
  (let* ((text (string-trim-right (buffer-substring-no-properties start end)))
         (props (text-properties-at start)))
    (acpe--with-output
      (save-excursion
        (goto-char (+ start (length text)))
        (delete-region (point) end)
        (insert (apply #'propertize (or suffix "") props))))
    (when (and acpe-markdown-command (not (string-empty-p text)))
      (let ((start (copy-marker start t))
            (end (copy-marker (+ start (length text)))))
        (acpe--render-markdown-async
         text
         (lambda (rendered)
           (when-let* ((rendered)
                       (buffer (marker-buffer start)))
             (with-current-buffer buffer
               (when (equal text (buffer-substring-no-properties start end))
                 (let ((rendered (string-trim-right rendered)))
                   (acpe--put-keymap rendered acpe--message-map)
                   (add-text-properties 0 (length rendered)
                                        (text-properties-at start) rendered)
                   (acpe--with-output
                     (save-excursion
                       (goto-char start)
                       (insert rendered)
                       (delete-region (point) end)))))))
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
                         (buffer-substring-no-properties start end)))))
        (acpe--with-output
          (remove-text-properties start end '(acpe-message-raw nil))
          (acpe--render-markdown-region start end (if final "\n" "\n\n")))))))

(defun acpe--flush-message-chunks (conn)
  "Flush and render pending message chunks for CONN."
  (acpe--render-message-chunks conn t)
  (when (acpe--output-end-get conn 'acpe-message-chunk)
    (with-current-buffer (acpe--output-buffer conn)
      (acpe--with-output
        (remove-text-properties
         (previous-single-property-change acpe--output-end 'acpe-message-chunk)
         acpe--output-end '(acpe-message-chunk nil acpe-message-raw nil))))))


;;; Thought and Tool lines

(defvar-keymap acpe--detail-map
  :doc "Keymap on thought and tool call lines."
  :parent button-map
  "TAB" #'acpe-cycle-detail-at-point
  "RET" #'acpe-toggle-detail-at-point)

(define-button-type 'acpe-detail
  'action #'acpe-toggle-detail-at-point
  'keymap acpe--detail-map
  'face nil
  'follow-link t
  'help-echo "TAB to cycle, RET or click to toggle")

(defvar acpe-tool-call-kind-formatters
  `((other . ,(lambda (input)
                (format " %s" (prin1-to-string input))))
    (plan  . ,(lambda (input)
                (format "\n%s" (acpe--render-markdown (plist-get input :plan))))))
  "Alist mapping tool-call kind to a formatter function (rawInput to string).")

(defun acpe--format-raw-output (output)
  "Format tool call OUTPUT for display.
Content blocks are shown by their text, and images by their size
rather than their data."
  (if (and (vectorp output)
           (seq-every-p (lambda (block) (plist-get block :type)) output))
      (mapconcat
       (lambda (block)
         (pcase (plist-get block :type)
           ("text" (plist-get block :text))
           ("image"
            (let ((source (or (plist-get block :source) block)))
              (format "[%s, %s]"
                      (or (plist-get source :mimeType)
                          (plist-get source :media_type)
                          "image")
                      (file-size-human-readable
                       (/ (* (length (plist-get source :data)) 3) 4)))))
           (_ (prin1-to-string block))))
       output "\n")
    (format "%s" output)))

(defun acpe--put-keymap (string map)
  "Put MAP on STRING where it has no other keymap."
  (let ((pos 0))
    (while (< pos (length string))
      (let ((next (next-single-property-change pos 'keymap string
                                               (length string))))
        (unless (get-text-property pos 'keymap string)
          (put-text-property pos next 'keymap map string))
        (setq pos next)))))

(defun acpe--put-detail-map (string)
  "Put `acpe--detail-map' on STRING where it has no other keymap.
Return STRING."
  (acpe--put-keymap string acpe--detail-map)
  ;; Sticky so that the keymap applies at the end of the line
  (put-text-property 0 (length string) 'rear-nonsticky nil string)
  string)

(defconst acpe--tool-call-indent 4
  "Number of columns tool call lines are indented by.")

(defun acpe--render-tool-call-line (data &optional shown width)
  "Render tool call DATA to a propertized string.
A title longer than a line of WIDTH columns is cut, by default where
messages in the current buffer are filled, see `acpe--fill-width'.
SHOWN lists the parts in view: `title' for the rest of the title and
`output' for the output."
  (pcase-let* ((width (or width (acpe--fill-width)))
               (id (plist-get data :toolCallId))
               (status (or (plist-get data :status) "pending"))
               (title (or (plist-get data :title) "tool"))
               (`(,face ,label)
                (pcase status
                  ("in_progress" '(compilation-mode-line-run "busy"))
                  ("completed"   '(compilation-info          "done"))
                  ("failed"      '(compilation-error         "fail"))
                  (_             '(compilation-mode-line-run "pend"))))
               (line
                (concat
                 (make-string acpe--tool-call-indent ?\s)
                 (make-text-button
                  (concat (propertize (format "[%s]" label) 'font-lock-face face)
                          " "
                          title)
                  nil :type 'acpe-detail)
                 (when-let* ((input (plist-get data :rawInput))
                             (fmt (alist-get (intern (plist-get data :kind))
                                             acpe-tool-call-kind-formatters
                                             nil nil #'equal)))
                   ;; Fill rendered markdown, as for plans, to the width
                   (let ((shr-width width))
                     (propertize (funcall fmt input) 'font-lock-face 'shadow)))))
               ;; Cut at the first newline or the edge, leaving a column
               ;; for the ellipsis
               (cut (min (or (string-search "\n" line) (length line))
                         (length (truncate-string-to-width line (1- width))))))
    (cl-flet ((part (name string)
                (propertize string
                            'acpe-detail name
                            'invisible (unless (memq name shown) 'acpe-detail))))
      (acpe--put-detail-map
       (propertize
        (concat
         (substring line 0 cut)
         (when (< cut (length line))
           (part 'title (substring line cut)))
         (when-let* ((output (plist-get data :rawOutput)))
           (part 'output (propertize (concat "\n" (acpe--format-raw-output output))
                                     'font-lock-face 'shadow))))
        'acpe-tool-call-id id
        'acpe-tool-call-data data
        'acpe-details t)))))

(defun acpe--tool-call-data (conn id)
  "Return the data of tool call ID in CONN's buffer, or nil if it is not there."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (when-let* ((match (text-property-search-forward
                            'acpe-tool-call-id id #'equal)))
          (get-text-property (prop-match-beginning match)
                             'acpe-tool-call-data))))))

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
          (let* ((rendered (acpe--render-tool-call-line
                            data (acpe--detail-shown start end))))
            (acpe--with-output
              (delete-region start end)
              (goto-char start)
              (insert rendered)))
          data)))))

(defun acpe--insert-tool-call (conn update)
  "Insert the tool call that UPDATE from CONN starts."
  (acpe--flush-thought-chunks conn)
  (acpe--flush-message-chunks conn)
  (acpe--prompt-insert
   conn "\n" (acpe--render-tool-call-line
              `( :toolCallId ,(plist-get update :toolCallId)
                 :status ,(or (plist-get update :status) "pending")
                 :title ,(or (plist-get update :title) "tool")
                 :kind ,(plist-get update :kind)
                 :rawInput ,(plist-get update :rawInput)
                 :rawOutput ,(plist-get update :rawOutput)
                 :content ,(plist-get update :content))
              nil (acpe--fill-width (acpe--output-buffer conn))))
  (run-hook-with-args 'acpe-tool-call-functions conn update)
  ;; Retry permission positioning now that tool_call is rendered.
  (acpe--update-permission-queue-positions conn))

(defun acpe--terminal-output (conn content)
  "Return the output of the first ACP v2 terminal in tool call CONTENT.
Return nil if CONN has no output from it."
  (when-let* ((terminal (seq-find (lambda (block)
                                    (equal (plist-get block :type) "terminal"))
                                  content))
              (bytes (alist-get (plist-get terminal :terminalId)
                                (acpe--terminals conn) nil nil #'equal)))
    (decode-coding-string bytes 'utf-8)))

(defun acpe--terminal-tool-call (conn terminal-id)
  "Return the ID of the last tool call in CONN's buffer showing TERMINAL-ID."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (let (id)
          (while-let ((match (text-property-search-forward
                              'acpe-tool-call-data nil nil t)))
            (let ((data (prop-match-value match)))
              (when (seq-some (lambda (block)
                                (equal (plist-get block :terminalId) terminal-id))
                              (plist-get data :content))
                (setq id (plist-get data :toolCallId)))))
          id)))))

(defun acpe--detail-parts (start end)
  "Return the foldable parts in START..END as (BEG . END), in order."
  (let ((pos start) parts)
    (while (setq pos (text-property-not-all pos end 'acpe-detail nil))
      (let ((next (next-single-property-change pos 'acpe-detail nil end)))
        (push (cons pos next) parts)
        (setq pos next)))
    (nreverse parts)))

(defun acpe--detail-shown (start end)
  "Return the names of the parts in START..END that are in view."
  (seq-keep (lambda (part)
              (unless (invisible-p (car part))
                (get-text-property (car part) 'acpe-detail)))
            (acpe--detail-parts start end)))

(defconst acpe--delivered-prefix "[acpe] "
  "Prefix of prompts that Emacs or another agent sent, not the user.
This is a convention, anyone can type it.")

(defvar-keymap acpe--delivered-map
  :parent acpe--detail-map
  "RET" #'acpe-visit-session-at-point)

(define-button-type 'acpe-delivered
  :supertype 'acpe-detail
  'action #'acpe-visit-session-at-point
  'keymap acpe--delivered-map
  'help-echo "RET or click to visit the session, TAB to cycle")

(defun acpe-visit-session-at-point (&optional pos)
  "Visit the session that the prompt at POS or point is from."
  (interactive)
  (setq pos (or pos (point)))
  (acpe--session-visit
   (or (get-pos-property pos 'acpe-session)
       (user-error "No session at point"))))

(defun acpe--fold-delivered (beg end)
  "Fold the prompt in BEG..END if it starts with `acpe--delivered-prefix'.
Leave its first line in view, cut like the title of a tool call, and
hide the rest as details, not indented.  If the first line names a
session as acpe:ID, RET and clicks visit it.  Return non-nil if it does start
with the prefix."
  (when-let* ((text (buffer-substring-no-properties beg end))
              ((string-prefix-p acpe--delivered-prefix text)))
    (let* ((indent (make-string acpe--tool-call-indent ?\s))
           (width (- (acpe--fill-width) acpe--tool-call-indent))
           ;; Cut at the end of the first line or the edge, leaving a
           ;; column for the ellipsis
           (cut (+ beg (length (truncate-string-to-width
                                (car (string-lines text)) (1- width)))))
           ;; Only as Emacs writes it, not where the sender did
           (session (and (string-match
                          (concat "\\`" (regexp-quote acpe--delivered-prefix)
                                  "\\(?:From \\)?acpe:\\([^ :]+\\)")
                          text)
                         (match-string 1 text)))
           (inhibit-read-only t)
           ;; Only text properties change, so there is nothing to shift
           (buffer-undo-list t))
      (put-text-property beg end 'font-lock-face 'shadow)
      ;; Indent the first line like a tool call, without changing the text
      (put-text-property beg cut 'line-prefix indent)
      (when (or session (< cut end))
        (make-text-button beg end :type (if session 'acpe-delivered
                                          'acpe-detail))
        ;; Sticky so that the keymap applies at the end of the line
        (add-text-properties beg end `( rear-nonsticky nil
                                        acpe-session ,session)))
      (when (< cut end)
        (put-text-property beg end 'acpe-details t)
        (add-text-properties cut end '(acpe-detail details
                                       invisible acpe-detail))))
    t))

(defun acpe--deliver (conn text)
  "Send TEXT to CONN, a prompt that Emacs or another agent sent.
Show it as output rather than as input, leaving any draft alone."
  (acpe--check-session conn)
  ;; Set it off from messages with blank lines, like tool calls, and
  ;; like a user message for what follows
  (acpe--prompt-insert
   conn
   (with-current-buffer (acpe--output-buffer conn)
     (save-excursion
       (goto-char acpe--output-end)
       (cond ((bobp) "")
             ((or (eq (char-before) ?\n)
                  (acpe--output-end-get conn 'acpe-tool-call-id))
              "\n")
             (t "\n\n"))))
   (propertize text 'acpe-user-message t))
  (with-current-buffer (acpe--output-buffer conn)
    (acpe--fold-delivered (- acpe--output-end (length text))
                          acpe--output-end)
    (acpe--separate-input-prompt))
  (acpe-send-prompt conn text))

(defun acpe--render-thought-line (&optional details shown)
  "Render a thought summary, with DETAILS in view if SHOWN has `details'.
DETAILS is markdown left for `acpe--render-markdown-region'."
  (let* ((in-progress (null details))
         (face (if in-progress
                   'compilation-mode-line-run
                 'font-lock-comment-face))
         (label (if in-progress "thinking" "thought"))
         (summary (propertize
                   (make-text-button
                    (propertize (format "(%s)" label)
                                'font-lock-face face
                                'acpe-thought-pending in-progress)
                    nil :type 'acpe-detail)
                   ;; Sticky so that the keymap applies at the end of the line
                   'rear-nonsticky nil)))
    (propertize
     (concat summary
             (when details
               (propertize (concat "\n" details)
                           'acpe-detail 'details
                           'font-lock-face 'shadow
                           'invisible (unless (memq 'details shown)
                                        'acpe-detail))))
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
                              start acpe--output-end 'acpe-detail 'details))
                 (text-start (if detail-pos
                                 (1+ detail-pos)
                               acpe--output-end))
                 (details (buffer-substring-no-properties
                           text-start acpe--output-end))
                 (rendered (propertize
                            (acpe--render-thought-line
                             details
                             (acpe--detail-shown start acpe--output-end))
                            'acpe-message-id
                            (get-text-property start 'acpe-message-id))))
            (acpe--with-output
              (delete-region start acpe--output-end)
              (goto-char start)
              (insert rendered)
              (acpe--render-markdown-region (- (point) (length details))
                                            (point) "\n"))))))))

(defun acpe--foldable-pos ()
  "Return a position of a thought or tool call on the current line, or nil."
  (seq-find (lambda (pos) (get-text-property pos 'acpe-details))
            (list (point) (line-beginning-position))))

(defun acpe-toggle-detail-at-point (&optional pos cycle)
  "Show or hide the details of the thought or tool call at POS or point.
With CYCLE, show one more part each time, the rest of the title and
then the output of a tool call, before hiding them all again."
  (interactive)
  (setq pos (or pos (acpe--foldable-pos) (point)))
  (if-let* (((get-text-property pos 'acpe-details))
            (start (previous-single-property-change (1+ pos) 'acpe-details))
            (end (next-single-property-change pos 'acpe-details nil
                                              (point-max))))
      (let* ((parts (acpe--detail-parts start end))
             (hidden (seq-filter (lambda (part) (invisible-p (car part)))
                                 parts))
             (buffer-undo-list t))
        (cl-flet ((fold-part (part fold)
                    (put-text-property (car part) (cdr part) 'invisible
                                       (when fold 'acpe-detail))))
          (if (and cycle hidden)
              (fold-part (car hidden) nil)
            (dolist (part parts) (fold-part part (not hidden))))))
    (user-error "No foldable item at point")))

(defun acpe-cycle-detail-at-point ()
  "Show one more part of the thought or tool call at point.
See `acpe-toggle-detail-at-point'."
  (interactive)
  (acpe-toggle-detail-at-point nil t))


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
  (let* ((patch (map-nested-elt diff '(:patch :text)))
         ;; An ACP v2 diff lists its changed files
         (path (or (plist-get diff :path)
                   (seq-some (lambda (change) (plist-get change :path))
                             (plist-get diff :changes))))
         (name (format "*acpe diff: %s*"
                       (file-name-nondirectory
                        (or path (directory-file-name
                                  (acpe--working-directory conn))))))
         (unified (or patch
                      (acpe--diff-string
                       (concat (or (plist-get diff :oldText) "") "\n")
                       (concat (plist-get diff :newText) "\n")
                       path)))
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

(defun acpe--request (conn method params &optional callback timeout)
  "Send a request to agent CONN with METHOD and PARAMS.
If CALLBACK is given, call it with (result error), after TIMEOUT
seconds with an error if that is non-nil.  Otherwise block."
  (if callback
      (jsonrpc-async-request
       conn method params
       :success-fn (lambda (r) (funcall callback r nil))
       :error-fn (lambda (e)
                   (funcall callback nil
                            (plist-get e :message)))
       :timeout timeout
       :timeout-fn (lambda ()
                     (funcall callback nil "request timeout")))
    (jsonrpc-request conn method params :timeout nil)))

(defconst acpe--close-timeout 1
  "Seconds to wait for agents to close their sessions.")

(defvar acpe--inhibit-close nil
  "Connection to shut down without closing its session, or nil.")

(defun acpe--close-sessions (conns)
  "Ask the agents on CONNS to close their sessions.
Return once all have answered, after `acpe--close-timeout' or on
\\[keyboard-quit]."
  (let ((deadline (+ (float-time) acpe--close-timeout))
        pending)
    (dolist (conn conns)
      (when (and (acpe--session-id conn)
                 (jsonrpc-running-p conn)
                 (acpe--capability-p conn '(:sessionCapabilities :close)
                                     '(:session)))
        (push conn pending)
        ;; Sending blocks if the agent has stopped reading, which must
        ;; not keep the others from being closed
        (unless (condition-case nil
                    (with-timeout ((/ acpe--close-timeout 4.0))
                      (acpe--request
                       conn 'session/close
                       `(:sessionId ,(acpe--session-id conn))
                       ;; An error is as good, there is nothing to retry
                       (lambda (_result _error)
                         (setq pending (delq conn pending))))
                      t)
                  ((error quit) nil))
          (setq pending (delq conn pending)))))
    ;; The sessions are closing, a quit must not keep them or Emacs around
    (condition-case nil
        (while (and (cl-some #'jsonrpc-running-p pending)
                    (< (float-time) deadline))
          (accept-process-output nil 0.05))
      (quit nil))))

(cl-defmethod jsonrpc-shutdown :around ((conn acpe-connection)
                                        &optional _cleanup)
  "Close the session of CONN and let the agent exit before killing it."
  ;; Replies to other connections can throw out of the wait
  (unwind-protect
      (unless (eq conn acpe--inhibit-close)
        (acpe--close-sessions (list conn)))
    (when (jsonrpc-running-p conn)
      (ignore-errors (process-send-eof (jsonrpc--process conn))))
    ;; The agent cannot be written to any more, so do not leave it running
    (unwind-protect
        (condition-case nil
            (cl-call-next-method)
          (quit nil))
      (delete-process (jsonrpc--process conn)))))

(defun acpe--kill-emacs ()
  "Close or save all sessions before Emacs exits.
See `acpe-close-sessions-on-exit'.  Killing Emacs does not run
`kill-buffer-hook'."
  (if acpe-close-sessions-on-exit
      (acpe--close-sessions acpe--connections)
    ;; As in `acpe-disconnect'
    (dolist (conn acpe--connections)
      (when (acpe--session-id conn)
        (with-demoted-errors "[acpe] Saving session failed: %S"
          (acpe--session-save conn))))))

(defun acpe--initialize-params (version)
  "Return the params of initialize in ACP VERSION."
  (let ((info '( :name "acpe"
                 :title "Agent Client Protocol for Emacs"
                 :version "0.1.0")))
    (if (eql version 2)
        `( :protocolVersion 2
           :info ,info
           :capabilities (:_meta ,acpe-client-capabilities-meta))
      `( :protocolVersion 1
         :clientInfo ,info
         ;; Empty hash tables serialize as {}, nil as null
         :clientCapabilities
         ( :session (:notices ,(make-hash-table))
           :_meta ,acpe-client-capabilities-meta)))))

(defun acpe--initialize (conn)
  "Send initialize to CONN and record capabilities.
Ask for `acpe-protocol-version'.  An agent that answers with ACP v1,
or rejects the request, is asked again in ACP v1."
  (let* ((result (condition-case err
                     (acpe--request conn 'initialize
                                    (acpe--initialize-params
                                     acpe-protocol-version))
                   (jsonrpc-error
                    (if (eql acpe-protocol-version 1)
                        (signal (car err) (cdr err))
                      '(:protocolVersion 1))))))
    (when (and (eql (plist-get result :protocolVersion) 1)
               (not (eql acpe-protocol-version 1)))
      (setq result (acpe--request conn 'initialize (acpe--initialize-params 1))))
    (acpe--initialized conn result)))

(defun acpe--initialized (conn result)
  "Record RESULT, the reply of the agent on CONN to initialize."
  (let ((version (plist-get result :protocolVersion)))
    (unless (memql version '(1 2))
      (error "[acpe] Protocol version mismatch (client=%d agent=%s)"
             acpe-protocol-version version))
    (setf (acpe--protocol-version conn) version
          (acpe--capabilities conn)
          (plist-get result (if (eql version 2) :capabilities :agentCapabilities))
          ;; ACP v2 steers a running turn with session/prompt
          (acpe--steering-p conn)
          (and (eql version 1)
               (eq t (map-nested-elt result '(:_meta :steering :supported))))
          (acpe--initialized-p conn) t)
    (when (plist-member (acpe--capabilities conn) :quota)
      (acpe--request conn 'quota/status nil
                     (lambda (result _error)
                       (when result
                         (acpe--set-quota conn (plist-get result :pools))))))
    result))

(defun acpe--quota-key (conn)
  "Return the key identifying CONN's server in `acpe--quota'."
  (when (jsonrpc--process conn)
    (cons (when-let* ((dir (acpe--working-directory conn)))
            (file-remote-p dir))
          (acpe--command conn))))

(defun acpe--quota-pools (conn)
  "Return the quota pools for CONN's server."
  (when-let* ((key (acpe--quota-key conn)))
    (cdr (assoc key acpe--quota))))

(defun acpe--set-quota (conn pools)
  "Set the quota for CONN's server to POOLS and update all mode lines."
  (when-let* ((key (acpe--quota-key conn)))
    (setf (alist-get key acpe--quota nil nil #'equal)
          (append pools nil))
    (force-mode-line-update t)))

(defun acpe--quota-meter (conn)
  "Return the meter of CONN's quota that is closest to its limit."
  (let (meter)
    (dolist (pool (acpe--quota-pools conn) meter)
      (seq-doseq (m (plist-get pool :meters))
        (when (and (numberp (plist-get m :usedPercent))
                   (or (null meter)
                       (> (plist-get m :usedPercent)
                          (plist-get meter :usedPercent))))
          (setq meter m))))))

(defun acpe--session-store-files ()
  "Return `acpe-session-store-file' and the other session stores.
Those are from `acpe-session-store-functions'."
  (cons acpe-session-store-file
        (apply #'append (mapcar #'funcall acpe-session-store-functions))))

(defun acpe--session-store-read (&optional file)
  "Return the stored session registry in FILE.
FILE defaults to `acpe-session-store-file'.  If it is t, return the
records of all `acpe--session-store-files' and the sessions agents
have listed, latest first.  Working directories of records in remote
files are remote file names."
  (if (eq file t)
      (cl-flet ((latest-first (records)
                  (sort records
                        (lambda (a b)
                          (> (or (plist-get a :updatedAt) 0)
                             (or (plist-get b :updatedAt) 0))))))
        (latest-first
         (acpe--listed-sessions-merge
          (cl-delete-duplicates
           (latest-first (mapcan #'acpe--session-store-read
                                 (acpe--session-store-files)))
           :key (lambda (record) (plist-get record :sessionId))
           :test #'equal :from-end t))))
    (let ((file (or file acpe-session-store-file)))
      (when (file-exists-p file)
        (condition-case err
            (let ((records (with-temp-buffer
                             (if (not (file-remote-p file))
                                 (insert-file-contents file)
                               ;; Not "Inserting" on every remote read
                               (let ((inhibit-message t)
                                     (message-log-max nil))
                                 (insert-file-contents file)))
                             (read (current-buffer)))))
              (if-let* ((remote (file-remote-p file)))
                  (cl-loop for record in records
                           for dir = (plist-get record :workingDirectory)
                           ;; Hosts reached from there may not be from here
                           unless (file-remote-p dir)
                           collect (plist-put
                                    (copy-sequence record) :workingDirectory
                                    (concat (substring-no-properties remote)
                                            dir)))
                records))
          (error
           (message "[acpe] Could not read session store %s: %s"
                    file (error-message-string err))
           nil))))))

(defun acpe--session-store-write (records)
  "Write session RECORDS to `acpe-session-store-file'."
  (make-directory (file-name-directory acpe-session-store-file) t)
  (with-temp-file acpe-session-store-file
    (let ((print-length nil)
          (print-level nil))
      (prin1 records (current-buffer))
      (insert "\n"))))

(defun acpe--command (conn)
  "Return the command running the agent of CONN."
  (let ((proc (jsonrpc--process conn)))
    ;; A remote process runs the command in a shell
    (or (process-get proc 'acpe-command)
        (process-get proc 'remote-command)
        (process-command proc))))

(defun acpe--listed-sessions-merge (records)
  "Return session store RECORDS with `acpe--listed-sessions' merged in.
A record keeps its own fields, but takes a newer time and, if it has
none, a title.  Sessions on hosts that are not connected are left out."
  (let ((merged (make-hash-table :test #'equal))
        ;; Prefer to resume with `acpe-command' what several agents list
        (command (and acpe-command (split-string-and-unquote acpe-command))))
    (cl-flet ((preferred-p (agent) (equal (cdar agent) command)))
      (dolist (record records)
        (puthash (plist-get record :sessionId) record merged))
      (pcase-dolist (`((,remote . ,_) . ,listed)
                     (append (seq-filter #'preferred-p acpe--listed-sessions)
                             (seq-remove #'preferred-p acpe--listed-sessions)))
        (when (or (null remote) (file-remote-p remote nil t))
          (dolist (session listed)
            (let* ((id (plist-get session :sessionId))
                   (record (gethash id merged))
                   (updated (plist-get session :updatedAt)))
              (if (null record)
                  (puthash id session merged)
                (setq record (copy-sequence record))
                (when (> (or updated 0) (or (plist-get record :updatedAt) 0))
                  (setq record (plist-put record :updatedAt updated)))
                (unless (plist-get record :firstPrompt)
                  (setq record (plist-put record :firstPrompt
                                          (plist-get session :firstPrompt))))
                (puthash id record merged)))))))
    (hash-table-values merged)))

(defconst acpe--list-timeout 30
  "Seconds to wait for an agent to list its sessions.")

(defun acpe--session-list-record (conn session)
  "Return a session store record for SESSION, as listed by CONN's agent.
Return nil if it lacks what is needed to resume it."
  (let ((id (plist-get session :sessionId))
        (cwd (plist-get session :cwd))
        (title (plist-get session :title)))
    (when (and id cwd)
      `( :sessionId ,id
         :agentName ,(acpe--agent-name conn)
         :command ,(acpe--command conn)
         :workingDirectory ,(file-name-as-directory (acpe--file-name conn cwd))
         :firstPrompt ,(and title (not (string-blank-p title))
                            (string-replace "\n" " " title))
         :updatedAt ,(ignore-errors
                       (float-time
                        (date-to-time (plist-get session :updatedAt))))))))

(defun acpe--session-list (conn limit callback &optional cursor records)
  "Ask the agent on CONN for its sessions, without blocking.
Follow its pages until there are LIMIT sessions.  Call CALLBACK with a
list of session store records and nil, or with nil and an error message.
CURSOR is where to go on after RECORDS."
  (if (not (acpe--capability-p conn '(:sessionCapabilities :list) '(:session)))
      (funcall callback nil "Agent does not list sessions")
    (let ((updated (acpe--updated conn)))
      (acpe--request
       conn 'session/list
       ;; An empty hash table serializes as {}, nil as null
       (if cursor `(:cursor ,cursor) (make-hash-table))
       (lambda (result error)
         (condition-case err
             (let ((page (append (plist-get result :sessions) nil))
                   (next (plist-get result :nextCursor)))
               (setq records
                     (append records
                             (delq nil (mapcar
                                        (lambda (session)
                                          (acpe--session-list-record
                                           conn session))
                                        page))))
               (if (and next page (not error) (< (length records) limit))
                   (acpe--session-list conn limit callback next records)
                 (funcall callback (unless error records) error)))
           (error (funcall callback nil (error-message-string err)))))
       acpe--list-timeout)
      ;; Being asked is no activity in the session
      (setf (acpe--updated conn) updated))))

(defun acpe--session-save (conn)
  "Persist SESSION-ID for CONN in `acpe-session-store-file'."
  (let* ((records (acpe--session-store-read))
         (record `( :sessionId ,(acpe--session-id conn)
                    :agentName ,(acpe--agent-name conn)
                    :command ,(acpe--command conn)
                    :workingDirectory ,(acpe--working-directory conn)
                    :configOptions ,(acpe--config-options conn)
                    ;; XXX Title is stored as :firstPrompt for compat
                    :firstPrompt ,(acpe--title conn)
                    :lastPrompt ,(acpe--last-prompt conn)
                    :info ,(acpe-info conn)
                    :createdAt ,(and (acpe--created conn)
                                     (float-time (acpe--created conn)))
                    :updatedAt ,(float-time))))
    (acpe--session-store-write
     (cons record (cl-remove (acpe--session-id conn) records
                             :key (lambda (entry) (plist-get entry :sessionId))
                             :test #'equal)))))

(defun acpe--server-status ()
  "Return the status of the Emacs server, for emacsclient in agents.
`running' if this Emacs runs it, `other' if another Emacs runs a
server with the same `server-name', else nil."
  (cond ((and server-process (process-live-p server-process)) 'running)
        ((server-running-p) 'other)))

(defun acpe--server-environment ()
  "Return environment variables pointing emacsclient at this Emacs.
Also when the server is not running yet, so that emacsclient fails
rather than reach another Emacs, and works once `server-start' runs.
When another Emacs has the same `server-name', there is no such
environment."
  (unless (eq (acpe--server-status) 'other)
    (if (or server-use-tcp (not server-socket-dir))
        (list "EMACS_SOCKET_NAME"       ; Unset, it takes precedence
              (concat "EMACS_SERVER_FILE="
                      (expand-file-name server-name server-auth-dir)))
      (list (concat "EMACS_SOCKET_NAME="
                    (expand-file-name server-name server-socket-dir))))))

(defun acpe--process-environment (name directory)
  "Return `process-environment' for the agent process of connection NAME.
It runs in DIRECTORY, where emacsclient cannot reach this Emacs if
DIRECTORY is remote."
  (append (list (format "INSIDE_EMACS=%s,acpe" emacs-version)
                (concat "ACPE_CONNECTION=" name))
          (unless (file-remote-p directory)
            (acpe--server-environment))
          process-environment))

(defun acpe-default-system-prompt (_conn)
  "Return the default value of `acpe-system-prompt'."
  "You are running inside Emacs through acpe, an Agent Client Protocol \
client.  The user reads your replies in an Emacs buffer.")

(defun acpe--system-prompt-params (conn)
  "Return session params with `acpe-system-prompt' for CONN, or nil."
  (when-let* ((acpe-system-prompt)
              ((acpe--capability-p conn '(:sessionCapabilities :systemPrompt)
                                   '(:session :systemPrompt)))
              (text (if (stringp acpe-system-prompt)
                        acpe-system-prompt
                      (funcall acpe-system-prompt conn)))
              ((not (string-empty-p text))))
    `(:systemPrompt ( :mode "append"
                      :content [(:type "text" :text ,text)]))))

(defun acpe--session-params (conn)
  "Return params shared by the requests that start or open a session.
That is session/new, session/load, session/resume and session/fork.
CONN is the connection the session belongs to."
  (let ((meta (if (functionp acpe-session-meta)
                  (funcall acpe-session-meta conn)
                acpe-session-meta)))
    `( :mcpServers []
       ,@(acpe--system-prompt-params conn)
       ,@(when meta `(:_meta ,meta)))))

(defun acpe--session-new (conn)
  "Create a new session on CONN and store the session ID."
  (acpe--session-created
   conn (acpe--request conn 'session/new (acpe--session-new-params conn))))

(defun acpe--session-new-params (conn)
  "Return the params of session/new for CONN."
  `( :cwd ,(file-local-name (acpe--working-directory conn))
     ,@(acpe--session-params conn)))

(defun acpe--set-slash-commands (conn result)
  "Set the slash commands of CONN from RESULT, if it lists any.
In ACP v2 the replies that set up a session list them, in ACP v1 only
an available_commands_update does."
  (when-let* ((commands (plist-get result :availableCommands)))
    (setf (acpe--slash-commands conn) (append commands nil))))

(defun acpe--session-created (conn result)
  "Record RESULT, the reply of the agent on CONN to session/new."
  (let ((id (plist-get result :sessionId)))
    (unless id
      (error "Session/new did not return a sessionId"))
    (setf (acpe--session-id conn) id
          (acpe--created conn) (current-time)
          (acpe--config-options conn)
          (append (plist-get result :configOptions)))
    (acpe--set-slash-commands conn result))
  (acpe--prompt-update-mode-line conn))

(defun acpe--initialize-async (conn next callback &optional version)
  "Initialize CONN without blocking, then call NEXT with no arguments.
If that or NEXT fails, call CALLBACK with an error message.  Ask for
ACP VERSION, by default `acpe-protocol-version', and then for ACP v1
like `acpe--initialize'."
  (let ((version (or version acpe-protocol-version)))
    (cl-flet ((try (function)
                (condition-case err
                    (funcall function)
                  (error (funcall callback (error-message-string err))))))
      (acpe--request
       conn 'initialize (acpe--initialize-params version)
       (lambda (result error)
         (cond ((and (not (eql version 1))
                     (jsonrpc-running-p conn)
                     (or error (eql (plist-get result :protocolVersion) 1)))
                (try (lambda ()
                       (acpe--initialize-async conn next callback 1))))
               (error (funcall callback error))
               (t
                (try (lambda ()
                       (acpe--initialized conn result)
                       (funcall next))))))))))

(defun acpe--session-start (conn callback)
  "Initialize CONN and create a new session on it, without blocking.
Call CALLBACK with nil once the session is ready, or with an error
message."
  (acpe--initialize-async
   conn
   (lambda ()
     (acpe--request
      conn 'session/new (acpe--session-new-params conn)
      (lambda (result error)
        (unless error
          (condition-case err
              (acpe--session-created conn result)
            (error (setq error (error-message-string err)))))
        (funcall callback error))))
   callback))

(defun acpe--session-load (conn session-id cwd)
  "Load an existing SESSION-ID on CONN.
The prompt buffer is created first, as the agent replays the session
history into it before responding."
  (let ((existing (cl-find session-id (acpe--session-store-read t)
                           :key (lambda (e) (plist-get e :sessionId))
                           :test #'equal)))
    (setf (acpe--session-id conn) session-id
          (acpe--config-options conn) (plist-get existing :configOptions)
          (acpe--title conn) (plist-get existing :firstPrompt)
          (acpe--last-prompt conn) (plist-get existing :lastPrompt)
          (acpe--created conn) (plist-get existing :createdAt)
          (acpe-info conn) (plist-get existing :info))
    (acpe--make-prompt-buffer conn)
    ;; ACP v2 resumes a session, replaying its history if asked to
    (let ((result (acpe--request
                   conn (if (acpe--v2-p conn) 'session/resume 'session/load)
                   `( :sessionId ,session-id
                      :cwd ,(file-local-name cwd)
                      ,@(when (acpe--v2-p conn)
                          '(:replayFrom (:type "start")))
                      ,@(acpe--session-params conn)))))
      (when-let* ((options (append (plist-get result :configOptions) nil)))
        (setf (acpe--config-options conn) options))
      (acpe--set-slash-commands conn result))
    ;; The agent may be in the middle of a message, which goes on below
    (unless (acpe--busy-p conn)
      (acpe--flush-thought-chunks conn)
      (acpe--flush-message-chunks conn)))
  (acpe--prompt-update-mode-line conn))

(defun acpe--session-fork (conn source)
  "Fork the session of SOURCE into a new session on CONN."
  (let* ((result
          (acpe--request conn 'session/fork
                         `( :sessionId ,(acpe--session-id source)
                            :cwd ,(file-local-name
                                   (acpe--working-directory conn))
                            ,@(acpe--session-params conn))))
         (id (plist-get result :sessionId)))
    (unless id
      (error "Session/fork did not return a sessionId"))
    (setf (acpe--session-id conn) id
          (acpe--created conn) (current-time)
          (acpe--config-options conn)
          (or (append (plist-get result :configOptions) nil)
              (acpe--config-options source))
          (acpe--title conn) (acpe--title source)
          (acpe--last-prompt conn) (acpe--last-prompt source)
          (acpe-info conn) (copy-sequence (acpe-info source)))
    (acpe--set-slash-commands conn result)
    ;; Save now, the fork already has history
    (acpe--session-save conn))
  (acpe--prompt-update-mode-line conn))

(defun acpe--title-propertize (title session-id)
  "Return TITLE in the face `acpe-title-face-function' has for SESSION-ID."
  (if-let* ((session-id)
            (acpe-title-face-function)
            (face (funcall acpe-title-face-function session-id)))
      (propertize title 'face face)
    title))

(defun acpe--prompt-update-mode-line (conn)
  "Force mode-line update in all buffers, after a change to CONN.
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
                        "%" "%%"
                        (if-let* ((conn acpe--connection)
                                  (title (acpe--title conn)))
                            (acpe--title-propertize
                             title (acpe--session-id conn))
                          "")))
                (:eval (and acpe--connection
                            (acpe-info acpe--connection)
                            (concat " " (string-replace
                                         "%" "%%" (string-join
                                                   (map-values (acpe-info acpe--connection))
                                                   " "))))))))
      ;; All, for mode lines counting busy sessions
      (force-mode-line-update t))))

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

(defun acpe--check-session (conn)
  "Signal an error unless CONN can take a prompt."
  (unless (jsonrpc-running-p conn)
    (user-error "Connection closed"))
  (unless (acpe--initialized-p conn)
    (user-error "Connection not initialized"))
  (unless (acpe--session-id conn)
    (user-error "No active session")))

(defun acpe-send-prompt (conn text)
  "Send TEXT as a prompt to CONN.
If a turn is running and the agent supports steering, inject TEXT
into that turn instead."
  (acpe--check-session conn)
  (setf (acpe--last-prompt conn) (substring-no-properties text))
  (let* ((embedded-p
          (acpe--capability-p conn '(:promptCapabilities :embeddedContext)
                              '(:session :prompt :embeddedContext)))
         (prompt (if embedded-p
                     (acpe--build-prompt-content text)
                   (vector `( :type "text"
                              :text ,(decode-coding-string
                                      (substring-no-properties text)
                                      'utf-8 t))))))
    (acpe--prompt-update-mode-line conn)
    (when-let* ((buffer (acpe--output-buffer conn))
                ((buffer-live-p buffer)))
      (with-current-buffer buffer
        (setq acpe--turn-start (copy-marker acpe--output-end))))
    (if (and (acpe--steering-p conn) (acpe--busy-p conn))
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
  "Send content-block vector PROMPT to CONN as a new turn.
In ACP v2 the agent answers once it takes PROMPT in, which steers a
running turn, and reports the end of the turn in a state_update."
  (let ((starts-turn (and (acpe--v2-p conn) (not (acpe--busy-p conn)))))
    ;; Busy until the agent reports its state
    (when starts-turn
      (setf (acpe--state conn) "running"))
    (cl-incf (acpe--pending-prompts conn))
    (acpe--request
     conn 'session/prompt
     `( :sessionId ,(acpe--session-id conn)
        :prompt ,prompt)
     (lambda (result error)
       (acpe--prompt-answered conn (and (acpe--v2-p conn)
                                        (plist-get result :messageId)))
       (cond ((not (acpe--v2-p conn))
              (acpe--turn-finished conn (plist-get result :stopReason) error))
             ((not error))
             ((and starts-turn (equal (acpe--state conn) "running"))
              (setf (acpe--state conn) "idle")
              (acpe--turn-finished conn nil error))
             (t (acpe--prompt-insert
                 conn "\n" (propertize error 'font-lock-face 'error))))))))

(defun acpe--turn-finished (conn reason error)
  "Finish the turn on CONN, which ended for REASON or with ERROR."
  (acpe--flush-thought-chunks conn)
  (acpe--flush-message-chunks conn)
  (setf (acpe--cancelling conn) nil)
  (acpe--session-save conn)
  (when error
    (acpe--prompt-insert
     conn "\n" (propertize error 'font-lock-face 'error)))
  (when (and reason (not (equal reason "end_turn")))
    (acpe--prompt-insert
     conn "\n" (propertize reason 'font-lock-face 'warning)))
  (acpe--prompt-update-mode-line conn)
  (run-hook-with-args 'acpe-finished-hook conn))

(defun acpe-restart (conn)
  "Start a new session on CONN, discarding the current context."
  (interactive (list (or acpe--connection (acpe--live-connection))))
  (let ((command (acpe--command conn)))
    (jsonrpc-shutdown conn)
    (while (jsonrpc-running-p conn)
      (accept-process-output nil 0.1))
    (acpe--prompt-insert conn (propertize "\nrestarted" 'font-lock-face 'warning))
    (let ((acpe-command (combine-and-quote-strings command))
          (default-directory (acpe--working-directory conn)))
      (acpe nil t))))

(defun acpe-disconnect (conn)
  "Disconnect from CONN's session and kill its buffer, without closing it.
Killing the buffer instead asks the agent to close the session.  Whether
the agent goes on working once disconnected is up to the agent, which
sees its input end.  It is killed if it does not exit then.  Over TRAMP
the agent may not see its input end, and is killed."
  (interactive (list (or acpe--connection (acpe--live-connection))))
  (let ((buffer (acpe--output-buffer conn)))
    ;; `acpe-restart' gives the buffer to a new connection
    (unless (and (buffer-live-p buffer)
                 (eq conn (buffer-local-value 'acpe--connection buffer)))
      (user-error "Session is no longer connected"))
    ;; Otherwise saved as turns end, which this one may not have seen
    (when (acpe--session-id conn)
      (with-demoted-errors "[acpe] Saving session failed: %S"
        (acpe--session-save conn)))
    (let ((acpe--inhibit-close conn))
      (kill-buffer buffer))))

(defun acpe-fork (conn)
  "Fork CONN's session into a new session buffer.
The agent does not replay the history, so CONN's transcript is copied.
Return the new session buffer."
  (interactive (list (acpe--live-connection)))
  (unless (acpe--session-id conn)
    (user-error "No active session"))
  (unless (acpe--capability-p conn '(:sessionCapabilities :fork)
                              '(:session :fork))
    (user-error "Agent %s does not support forking sessions"
                (acpe--agent-name conn)))
  (when (acpe--busy-p conn)
    (user-error "Wait for the current turn to finish before forking"))
  (let* ((source-buffer (acpe--output-buffer conn))
         (transcript (when (buffer-live-p source-buffer)
                       (with-current-buffer source-buffer
                         (buffer-substring (point-min) acpe--output-end))))
         (input-ring (when (buffer-live-p source-buffer)
                       (buffer-local-value 'comint-input-ring source-buffer)))
         (default-directory (acpe--working-directory conn))
         (acpe-command (combine-and-quote-strings (acpe--command conn))))
    (with-current-buffer (acpe nil t conn)
      (when transcript
        ;; Replace welcome text with transcript
        (acpe--with-output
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
   (let ((conn (acpe--live-connection)))
     (list conn (read-string "Session title: " (acpe--title conn)))))
  (when (string-empty-p title)
    (user-error "Empty title"))
  (setf (acpe--title conn) title)
  (when (acpe--session-id conn)
    (acpe--session-save conn))
  (acpe--prompt-update-mode-line conn))

(defun acpe--connection-affixation (names collections)
  "Return NAMES with their session titles, aligned.
COLLECTIONS maps names to connections."
  (let ((width (seq-max (cons 0 (mapcar #'string-pixel-width names))))
        (sep-width (string-pixel-width " ")))
    (mapcar
     (lambda (name)
       (list name ""
             (if-let* ((title (acpe--title (cdr (assoc name collections)))))
                 (propertize
                  (concat
                   (propertize
                    " " 'display
                    `(space :width
                            (,(+ sep-width
                                 (- width (string-pixel-width name))))))
                   title)
                  'face 'completions-annotations)
               "")))
     names)))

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
          (cdr (assoc (completing-read
                       "Connection: "
                       (lambda (string pred action)
                         (if (eq action 'metadata)
                             `(metadata
                               (display-sort-function . identity)
                               (cycle-sort-function . identity)
                               (affixation-function
                                . ,(lambda (names)
                                     (acpe--connection-affixation
                                      names collections))))
                           (complete-with-action action collections
                                                 string pred)))
                       nil t)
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

(defvar acpe-insert-functions nil
  "Abnormal hook run by `acpe-insert' before inserting into a prompt buffer.
Each function is called with no arguments in the buffer being
referenced.  If one returns non-nil, it has inserted the reference
elsewhere and `acpe-insert' does nothing more.")

;;;###autoload
(defun acpe-insert (conn)
  "Insert a reference to the current buffer, or its region, into a prompt.
Unless CONN is non-nil, `acpe-insert-functions' may insert the
reference elsewhere, otherwise it goes into CONN's prompt buffer.
Interactively, CONN is prompted for with a prefix arg, otherwise it is
inferred."
  (interactive (list (when current-prefix-arg (acpe--read-connection))))
  (unless (and (not conn)
               (run-hook-with-args-until-success 'acpe-insert-functions))
    (let* ((conn (or conn (acpe--read-connection)))
           (text (acpe--reference (acpe--working-directory conn)))
           (buffer (acpe--output-buffer conn)))
      ;; Call directly, setting the variable `deactivate-mark' would
      ;; deactivate the mark in the prompt buffer, not this one.
      (deactivate-mark)
      (unless (buffer-live-p buffer)
        (kill-new text)
        (user-error "No active prompt buffer - reference killed"))
      (pop-to-buffer buffer)
      (unless (and comint-last-prompt
                   (>= (point) (cdr comint-last-prompt)))
        (goto-char (point-max)))
      (acpe--insert-reference text))))

(defvar acpe-control-mode)              ; defined later; forward declaration

(defun acpe-cancel (conn)
  "Cancel the current turn on CONN, replying to pending permissions with cancelled."
  (interactive (list (acpe--live-connection)))
  (unless (acpe--session-id conn)
    (user-error "No active session"))
  (dolist (item (acpe--pending-permissions conn))
    (acpe--reply-cancelled conn item))
  (setf (acpe--pending-permissions conn) nil
        (acpe--cancelling conn) t)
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
      ;; It may have been withdrawn or answered during the question
      (unless (memq item (acpe--pending-permissions conn))
        (user-error "The permission request is no longer pending"))
      (setf (acpe--pending-permissions conn)
            (remq item (acpe--pending-permissions conn)))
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
project root, or if its prompt buffer's `default-directory' is in the
project."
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
  (let* ((opt (or (acpe--config-option conn "mode")
                  (and (null (acpe--config-options conn))
                       (user-error "Agent exposes no config options"))
                  (user-error "Agent exposes no \"mode\" config option")))
         (options (append (plist-get opt :options) nil))
         (values (mapcar (lambda (v) (plist-get v :value)) options))
         (cur-idx (or (cl-position (plist-get opt :currentValue) values :test #'equal) 0))
         (dir (if reverse-p #'1- #'1+))
         (next-val (nth (mod (funcall dir cur-idx) (length values)) values))
         (result (acpe--request
                  conn 'session/set_config_option
                  `( :sessionId ,(acpe--session-id conn)
                     :configId  "mode"
                     ;; ACP v2 says what type of value it is
                     ,@(when (acpe--v2-p conn) '(:type "id"))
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
  "C-c k"   #'acpe-restart
  "C-c d"   #'acpe-disconnect
  "C-c f"   #'acpe-fork
  "C-c r"   #'acpe-rename
  "C-c m"   #'acpe-mode-next
  "C-c M"   #'acpe-mode-previous)

(define-minor-mode acpe-control-mode
  "Minor mode providing acpe commands in prompt, diff, and plan buffers."
  :keymap acpe-control-mode-map
  (when acpe-control-mode
    (setq-local quit-window-kill-buffer t)))

(defvar-keymap acpe-mode-cycle-repeat-map
  :doc "Repeat map for `acpe-mode-next'/`acpe-mode-previous'."
  :repeat t
  "m" #'acpe-mode-next
  "M" #'acpe-mode-previous)

(defvar-keymap acpe-prompt-mode-map
  :doc "Keymap for `acpe-prompt-mode'."
  "S-<return>" #'newline
  "<backtab>"  #'backward-button
  "C-c C-c"    #'acpe-accept
  "C-c C-k"    #'acpe-cancel
  "C-c k"      #'acpe-restart
  "C-c d"      #'acpe-disconnect
  "C-c f"      #'acpe-fork
  "C-c r"      #'acpe-rename
  "C-c m"      #'acpe-mode-next
  "C-c M"      #'acpe-mode-previous)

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
              buffer-display-table (if standard-display-table
                                       (copy-sequence standard-display-table)
                                     (make-display-table)))
  ;; Show folded details as an ellipsis
  (add-to-invisibility-spec '(acpe-detail . t))
  (set-display-table-slot buffer-display-table 'selective-display [?…])
  (add-to-list 'overlay-arrow-variable-list 'acpe--prompt-overlay-arrow)
  ;; Keep commands out of the input history
  (setq-local comint-input-filter
              (lambda (input)
                (and (comint-nonblank-p input)
                     (not (string-prefix-p "/" (string-trim input))))))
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
              (copy-marker (car comint-last-prompt) t)))
      ;; The first input prompt is not input
      (setq buffer-undo-list nil))))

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
      (acpe--with-output
        (save-excursion
          (goto-char (or acpe--output-end (point-max)))
          (apply #'insert args))
        ;; Keep comint's input-start marker aligned.
        (when (and comint-last-prompt acpe--output-end)
          (move-marker (car comint-last-prompt) acpe--output-end)))
      (run-hooks 'acpe-output-hook))))

(defun acpe--separate-input-prompt ()
  "Keep the input prompt on a line of its own.
The newline goes after the output, which can then still be added to."
  (save-excursion
    (goto-char acpe--output-end)
    (unless (eq (char-after) ?\n)
      (acpe--with-output
        (insert "\n"))
      (set-marker acpe--output-end (1- (point)))
      (when comint-last-prompt
        (move-marker (car comint-last-prompt) (point))))))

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
                (copy-marker (1- (car comint-last-prompt)) t))))
      ;; What was sent is output from now on
      (setq buffer-undo-list nil))))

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
                   (acpe--busy-p acpe--connection))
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
            (when-let* ((mode-opt (acpe--config-option acpe--connection "mode"))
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
              (propertize (format "/%d%%%%" (round (* 100.0 (/ (float used) size))))
                          'help-echo (format "%d of %d context tokens used"
                                             used size))))
           (:eval
            (when-let* ((meter (acpe--quota-meter acpe--connection)))
              (propertize
               (format "(%d%%%%)" (round (plist-get meter :usedPercent)))
               'face (pcase (plist-get meter :status)
                       ("warning" 'warning)
                       ("exceeded" 'error))
               'help-echo
               (mapconcat
                (lambda (m)
                  (format "%s: %s%% used%s"
                          (or (plist-get m :label) (plist-get m :meterId))
                          (plist-get m :usedPercent)
                          (if-let* ((reset (plist-get m :resetsAt)))
                              (concat ", resets " reset)
                            "")))
                (seq-filter (lambda (m) (plist-get m :usedPercent))
                            (seq-mapcat (lambda (p) (plist-get p :meters))
                                        (acpe--quota-pools acpe--connection)))
                "\n"))))
           (:eval
            (when-let* ((busy (cl-remove-if-not
                               (lambda (conn)
                                 (and (buffer-live-p (acpe--output-buffer conn))
                                      (jsonrpc-running-p conn)
                                      (not (acpe--waiting-p conn))))
                               acpe--connections)))
              (concat "/"
                      (propertize (format "%d" (length busy))
                                  'face 'warning
                                  'help-echo
                                  (concat "Number of busy sessions\n"
                                          (mapconcat
                                           (lambda (conn)
                                             (or (acpe--title conn)
                                                 (acpe--agent-name conn)))
                                           busy "\n"))))))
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
               (when-let* ((title (or (acpe--title conn)
                                      (acpe--last-prompt conn))))
                 (format "\nSession `%s' continued...\n" title)))))
      ;; Output may come at any time, also before anything is sent
      (acpe--separate-input-prompt)
      (acpe--prompt-update-mode-line conn))))


;;; Entry point

(defvar tramp-use-ssh-controlmaster-options)
(defvar tramp-ssh-controlmaster-options)

(defun acpe--connect (command directory on-shutdown)
  "Start the agent COMMAND, a list, in DIRECTORY and return its connection.
In a remote DIRECTORY it runs on that host, which blocks until it has
started.  ON-SHUTDOWN is called with the connection once it is closed."
  (let* ((name (car command))
         ;; XXX jsonrpc kills " *NAME stderr*" on connect, which
         ;; would close the stderr pipe of another live connection
         (conn-name (cl-loop for i from 1
                             for n = (if (= i 1) name (format "%s<%d>" name i))
                             unless (get-buffer (format " *%s stderr*" n))
                             return n)))
    (make-instance
     'acpe-connection
     :name conn-name
     :agent-name name
     :working-directory directory
     :request-dispatcher
     (lambda (conn method params)
       (apply #'acpe-handle-request conn method (append params nil)))
     :notification-dispatcher
     (lambda (conn method params)
       (apply #'acpe-handle-notification conn method (append params nil)))
     :on-shutdown on-shutdown
     :process
     (lambda (_c)
       (when (file-remote-p directory) (require 'tramp-sh))
       (let ((process-environment (acpe--process-environment
                                   conn-name directory))
             ;; Run the agent on the host of a remote directory
             (default-directory directory)
             (remote (file-remote-p directory))
             ;; Sharing an ssh connection with TRAMP's own deadlocks
             ;; it when TRAMP is used while the agent writes a lot.
             ;; Without keepalives ssh does not notice a lost network.
             (tramp-use-ssh-controlmaster-options t)
             (tramp-ssh-controlmaster-options
              (concat "-o ControlMaster=no -o ControlPath=none"
                      " -o ServerAliveInterval=15"
                      " -o ServerAliveCountMax=3"))
             (output ""))
         (let ((proc
                (make-process
                 :name conn-name
                 ;; TRAMP's shell reads input sent before it execs a
                 ;; pipe process, so it says when it has
                 :command (if remote
                              `("sh" "-c" "echo acpe-ready; exec \"$@\""
                                "sh" ,@command)
                            command)
                 :file-handler t
                 :buffer (generate-new-buffer
                          (format " *%s output*" conn-name))
                 ;; Must match the buffer `jsonrpc-process-connection'
                 ;; creates, otherwise it is killed along with the pipe
                 :stderr (get-buffer-create
                          (format "*%s stderr*" conn-name))
                 :filter (lambda (_proc string)
                           (setq output (concat output string)))
                 :connection-type 'pipe
                 :noquery t
                 :coding 'utf-8-unix)))
           (when remote
             (process-put proc 'acpe-command command)
             (with-timeout (jsonrpc-default-request-timeout)
               (while (and (process-live-p proc)
                           (not (string-search "acpe-ready\n" output)))
                 (accept-process-output proc 0.1))))
           proc))))))

(defun acpe--listed-sessions-update (limit callback)
  "Ask agents for their sessions, without waiting for the answers.
Each agent is asked for about LIMIT sessions, unless it is being asked
already.  CALLBACK is called with no arguments each time an answer has
changed `acpe--listed-sessions'.

The agents are those with a live connection, `acpe-command', and the
last one used on each other host with a session store.  Without a live
connection an agent is started for it, which blocks on other hosts."
  (let (agents)
    (cl-flet ((add (key conn)
                (unless (assoc key agents)
                  (push (cons key conn) agents))))
      (dolist (conn acpe--connections)
        (when (and (acpe--initialized-p conn) (jsonrpc-running-p conn))
          (add (acpe--quota-key conn) conn)))
      (when acpe-command
        (add (cons nil (split-string-and-unquote acpe-command)) nil))
      (dolist (file (cdr (acpe--session-store-files)))
        (when-let* ((remote (file-remote-p file))
                    (command (cl-some (lambda (record)
                                        (plist-get record :command))
                                      (acpe--session-store-read file))))
          (add (cons remote command) nil))))
    (pcase-dolist (`(,key . ,conn) (nreverse agents))
      (unless (assoc key acpe--listing)
        (push (cons key conn) acpe--listing)
        ;; Let the caller show what there is first
        (acpe--run-at-time 0 #'acpe--listed-sessions-ask
                           key conn limit callback)))))

(defun acpe--listed-sessions-ask (key conn limit callback)
  "Ask the agent KEY for its sessions on CONN, or on its own if nil.
LIMIT and CALLBACK are as for `acpe--listed-sessions-update'.  Errors
leave the sessions listed before."
  (let* ((own nil)
         (finish
          (lambda (records error)
            (setq acpe--listing
                  (cl-remove key acpe--listing :key #'car :test #'equal))
            (when own
              (ignore-errors (process-send-eof (jsonrpc--process own))))
            (unless (or error
                        (equal records
                               (cdr (assoc key acpe--listed-sessions))))
              (setf (alist-get key acpe--listed-sessions nil nil #'equal)
                    records)
              (funcall callback)))))
    (condition-case err
        (if conn
            (acpe--session-list conn limit finish)
          (setq own (acpe--connect-briefly key))
          (acpe--initialize-async
           own (lambda () (acpe--session-list own limit finish))
           (lambda (error) (funcall finish nil error))))
      (error (funcall finish nil (error-message-string err))))))

(defun acpe--kill-connection-buffers (conn)
  "Kill the buffers of CONN, which has shut down."
  (jsonrpc-shutdown conn t)
  ;; Older versions of jsonrpc leave this one
  (kill-buffer (jsonrpc-events-buffer conn)))

(defun acpe--connect-briefly (key)
  "Start the agent KEY to ask it something, and return its connection.
It is not a session: it is not in `acpe--connections' and goes away
quietly, at the latest after `acpe--list-timeout'.  KEY is as from
`acpe--quota-key'."
  (let* ((remote (car key))
         (start (float-time))
         (text (and remote (format "[acpe] Starting %s on %s to list sessions..."
                                   (cadr key) remote)))
         (conn (progn
                 ;; This blocks, say what for
                 (when text (message "%s" text))
                 (acpe--connect
                  (cdr key) (expand-file-name (concat remote "~/"))
                  ;; jsonrpc is not done with the buffers yet
                  (lambda (conn)
                    (acpe--run-at-time 0 #'acpe--kill-connection-buffers
                                       conn)))))
         (proc (jsonrpc--process conn))
         (sentinel (process-sentinel proc)))
    (when text (message "%sdone (%.1f s)" text (- (float-time) start)))
    (set-process-sentinel proc (lambda (proc change)
                                 (let ((inhibit-message t))
                                   (funcall sentinel proc change))))
    (acpe--run-at-time acpe--list-timeout #'delete-process proc)
    conn))

(defun acpe--shutdown-failed (conn)
  "Shut down CONN, whose session could not start.
Return the end of its stderr if the agent had exited, or nil.  An
agent that exits on start says why there."
  (let ((exited (memq (process-status (jsonrpc--process conn))
                      '(exit signal))))
    ;; The sentinel may be what brought us here, do not wait for it
    (unless (and exited (process-get (jsonrpc--process conn)
                                     'jsonrpc-sentinel-cleanup-started))
      (jsonrpc-shutdown conn))
    (when-let* ((exited)
                (buffer (jsonrpc-stderr-buffer conn))
                ((buffer-live-p buffer)))
      ;; TRAMP relays remote stderr through a process of its own
      (when-let* ((relay (get-buffer-process buffer)))
        (while (accept-process-output relay 0.1)))
      (let ((stderr (with-current-buffer buffer
                      (goto-char (point-max))
                      (forward-line -5)
                      (string-trim (buffer-substring-no-properties
                                    (point) (point-max))))))
        (unless (string-empty-p stderr) stderr)))))

(defun acpe--session-started (conn error callback)
  "Finish starting the session of CONN, which failed if ERROR is non-nil.
Show ERROR as the output of the session and call CALLBACK with it."
  (if (not error)
      (message "[acpe] Connected to %s (session %s)"
               (acpe--agent-name conn) (acpe--session-id conn))
    (when-let* ((stderr (acpe--shutdown-failed conn)))
      (setq error (format "%s: %s" error stderr)))
    (when (buffer-live-p (acpe--output-buffer conn))
      (with-current-buffer (acpe--output-buffer conn)
        (setq acpe--turn-start (copy-marker acpe--output-end)))
      (acpe--prompt-insert
       conn "\n" (propertize error 'font-lock-face 'error))))
  (when (buffer-live-p (acpe--output-buffer conn))
    (with-current-buffer (acpe--output-buffer conn)
      (funcall callback error))))

;;;###autoload
(defun acpe (&optional existing skip-project session callback)
  "Start an ACP session using `acpe-command'.
The working directory is the project root or `default-directory'.
In a remote directory the agent runs on its host, through TRAMP; the
TRAMP of Emacs before 29.3 cuts long lines to the agent, see
`tramp-direct-async-process' to avoid that.
EXISTING reuses a live connection instead of spawning a new process.
SKIP-PROJECT non-nil uses `default-directory' instead of the project root.
SESSION is a session ID to load or a connection to fork, otherwise a
new session is created.
CALLBACK non-nil returns before the agent has answered, for a new
session only.  It is called in the session buffer with nil once the
session is ready, or with an error message if it could not start.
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
           (working-dir (if skip-project
                            (expand-file-name default-directory)
                          (acpe--project-dir)))
           (conn (acpe--connect cmd-list working-dir #'acpe--on-shutdown)))
      (push conn acpe--connections)
      (add-hook 'kill-emacs-hook #'acpe--kill-emacs)
      ;; Initialize and open session, then show buffer.
      (condition-case err
          (progn
            (if callback
                (progn
                  (acpe--make-prompt-buffer conn)
                  (acpe--session-start
                   conn (lambda (error)
                          (acpe--session-started conn error callback))))
              (acpe--initialize conn)
              (cond ((stringp session)
                     (acpe--session-load conn session working-dir))
                    ((cl-typep session 'acpe-connection)
                     (acpe--session-fork conn session))
                    (t (acpe--session-new conn)))
              (unless (acpe--output-buffer conn)
                (acpe--make-prompt-buffer conn))
              (message "[acpe] Connected to %s (session %s)"
                       name (acpe--session-id conn)))
            (pop-to-buffer (acpe--output-buffer conn)
                           '((display-buffer-reuse-window display-buffer-same-window))))
        (t
         (if-let* ((stderr
                    ;; Do not end a session that was there before
                    (let ((acpe--inhibit-close (and (stringp session) conn)))
                      (acpe--shutdown-failed conn))))
             (error "%s: %s" (string-trim (error-message-string err)) stderr)
           (signal (car err) (cdr err))))))))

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
                           :key #'acpe--session-id :test #'equal))
            (buffer (acpe--output-buffer conn))
            ((buffer-live-p buffer)))
      (pop-to-buffer buffer
                     '((display-buffer-reuse-window display-buffer-same-window)))
    (let* ((record (or (cl-find id (acpe--session-store-read t)
                                :key (lambda (e) (plist-get e :sessionId))
                                :test #'equal)
                       (user-error "Unknown acpe session %s" id)))
           (acpe-command (if-let* ((command (plist-get record :command)))
                             (combine-and-quote-strings command)
                           acpe-command))
           (default-directory (plist-get record :workingDirectory)))
      (acpe nil t id))))


(provide 'acpe)

;; Local Variables:
;; checkdoc-force-docstrings-flag: nil
;; End:

;;; acpe.el ends here
