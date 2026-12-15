;;; acpe-interop.el --- Let agents drive Emacs through emacsclient -*- lexical-binding: t -*-

;;; Commentary:

;; Lets agents work with buffers in the Emacs they run in, such as
;; shells, REPLs and sessions with other agents.  Agents call Emacs
;; with `emacsclient --eval FORM', using the functions named
;; acpe/NAME defined here.
;;
;; `acpe-interop-system-prompt' tells the agent about emacsclient
;; and the acpe/NAME functions, when the Emacs server is running, see
;; `server-start'.

;;; Code:

(require 'acpe)

(defun acpe--interop-functions ()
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

;;;###autoload
(defun acpe-interop-system-prompt (conn)
  "Return a system prompt for CONN describing emacsclient.
Extends `acpe-default-system-prompt' with the functions named
acpe/NAME, when the Emacs server is running.  Meant as the value of
`acpe-system-prompt'."
  (concat
   (acpe-default-system-prompt conn)
   (when (acpe--server-socket)
     (format "

`emacsclient --eval FORM' evaluates Emacs Lisp in \
that Emacs.  Use it to work with buffers there, such as shells, REPLs \
and sessions with other agents.  These functions are defined for you:

%s

Your session is connection %S.  Tell other agents you are an agent, \
and who you are.  Do not send input to your own session."
             (acpe--interop-functions) (jsonrpc-name conn)))))

(defun acpe--interop-buffer-capf ()
  "Complete buffer names in the prompt input line.
Lets the user name buffers for the agent to work with through
emacsclient.  Words starting with / are left to slash command and
file name completion.  Without a comint prompt, as in capture
buffers, the whole buffer is input."
  (when-let* ((prompt-end (or (cdr comint-last-prompt) (point-min)))
              ((>= (point) prompt-end))
              (start (save-excursion
                       (skip-chars-backward "^ \t\n" prompt-end)
                       (point)))
              ((not (eq (char-after start) ?/))))
    (list start (point) #'internal-complete-buffer
          :exclusive 'no
          :annotation-function
          (lambda (name)
            (when-let* ((buffer (get-buffer name)))
              (format " %s" (buffer-local-value 'major-mode buffer)))))))

;;;###autoload
(defun acpe-interop-setup ()
  "Complete buffer names in the current session or capture buffer.
For `acpe-prompt-mode-hook' and `acpe-capture-mode-hook'."
  (add-hook 'completion-at-point-functions
            #'acpe--interop-buffer-capf nil t))

;; Functions named acpe/NAME are described to agents in the system
;; prompt, see `acpe-interop-system-prompt'.  Agents call them
;; through emacsclient, so their docstrings are written for agents.

(defun acpe--get-buffer (buffer-or-name)
  "Return buffer BUFFER-OR-NAME or signal an error."
  (or (get-buffer buffer-or-name)
      (user-error "No buffer named %s" buffer-or-name)))

;;;###autoload
(defun acpe/session-status (buffer)
  "Return the status of the agent session in BUFFER.
One of `idle', `busy' while answering a prompt, `permission' while
waiting for the user to grant a permission, or `exited'.  Only send
input to an `idle' session.  To wait for a reply, use
`acpe/notify-when-done' instead of polling.  If `permission', tell the
user instead of waiting."
  (with-current-buffer (acpe--get-buffer buffer)
    (unless (derived-mode-p 'acpe-prompt-mode)
      (user-error "Not an agent session: %s" (buffer-name)))
    (let ((conn acpe--connection))
      (cond ((not (and conn (jsonrpc-running-p conn))) 'exited)
            ((acpe--pending-permissions conn) 'permission)
            ((> (jsonrpc-continuation-count conn) 0) 'busy)
            (t 'idle)))))

;;;###autoload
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

;;;###autoload
(defun acpe/buffer-tail (buffer &optional chars)
  "Return the last CHARS characters of BUFFER as plain text.
CHARS defaults to 4000."
  (with-current-buffer (acpe--get-buffer buffer)
    (save-restriction
      (widen)
      (buffer-substring-no-properties
       (max (point-min) (- (point-max) (or chars 4000)))
       (point-max)))))

;;;###autoload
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

;; Agents work with buffers they cannot see, so buffers they create
;; or open are not displayed, not even in another frame.
(defconst acpe--interop-no-window
  '(display-buffer-no-window (allow-no-window . t))
  "Value of `display-buffer-overriding-action' for buffers agents open.")

;;;###autoload
(defun acpe/shell (directory)
  "Start a shell in DIRECTORY without displaying it.
Return the name of its buffer."
  (let ((default-directory (file-name-as-directory
                            (expand-file-name directory)))
        (display-buffer-overriding-action acpe--interop-no-window))
    (buffer-name (shell (generate-new-buffer-name "*shell*")))))

;;;###autoload
(defun acpe/start-session (directory &optional prompt)
  "Start a new agent session in DIRECTORY without displaying it.
DIRECTORY must exist.  If PROMPT is non-nil, send it as the first
prompt.  Return the name of the session buffer."
  (let ((default-directory (file-name-as-directory
                            (expand-file-name directory)))
        (display-buffer-overriding-action acpe--interop-no-window))
    (unless (file-directory-p default-directory)
      (user-error "No directory %s" default-directory))
    (let ((buffer (acpe nil t)))
      (when prompt
        (acpe/send-input buffer prompt))
      (buffer-name buffer))))

;;;###autoload
(defun acpe/sessions (&optional directory)
  "Return a list of plists describing agent sessions, open or saved.
Each has :id, :title, :directory, :agent and :updated, the time of
its last activity.  Open sessions also have :buffer and :status, see
`acpe/session-status'.  The most recently active session comes first.
With DIRECTORY, only sessions started there.  Open one with
`acpe/open-session'."
  (let* ((directory (and directory
                         (file-name-as-directory (expand-file-name directory))))
         (open
          (cl-loop
           for conn in acpe--connections
           for buffer = (acpe--output-buffer conn)
           when (and (acpe--session-id conn) (buffer-live-p buffer))
           collect (list :id (acpe--session-id conn)
                         :title (acpe--title conn)
                         :directory (acpe--working-directory conn)
                         :agent (acpe--agent-name conn)
                         :updated (float-time (or (acpe--updated conn) 0))
                         :buffer (buffer-name buffer)
                         :status (acpe/session-status buffer))))
         (saved
          (cl-loop
           for record in (acpe--session-store-read)
           for id = (plist-get record :sessionId)
           unless (cl-find id open :key (lambda (session)
                                          (plist-get session :id))
                           :test #'equal)
           collect (list :id id
                         :title (plist-get record :firstPrompt)
                         :directory (plist-get record :workingDirectory)
                         :agent (plist-get record :agentName)
                         :updated (or (plist-get record :updatedAt) 0)))))
    (cl-loop
     for session in (sort (append open saved)
                          (lambda (a b)
                            (> (plist-get a :updated) (plist-get b :updated))))
     for session-directory = (plist-get session :directory)
     when (or (null directory)
              ;; `file-equal-p' is nil for directories that are gone
              (and session-directory
                   (or (equal (file-name-as-directory
                               (expand-file-name session-directory))
                              directory)
                       (file-equal-p session-directory directory))))
     collect (plist-put session :updated
                        (format-time-string
                         "%F %T" (plist-get session :updated))))))

;;;###autoload
(defun acpe/open-session (id)
  "Open agent session ID without displaying it.
ID is an :id from `acpe/sessions'.  A saved session is loaded with
its history.  Return the name of the session buffer."
  (let ((display-buffer-overriding-action acpe--interop-no-window))
    (buffer-name (acpe--session-visit id))))

(defun acpe--interop-visible-text (start end)
  "Return the visible text from START to END, without properties.
Leaves out collapsed tool call details."
  (let ((pos start)
        (chunks nil))
    (while (< pos end)
      (let ((next (next-single-char-property-change pos 'invisible nil end)))
        (unless (invisible-p pos)
          (push (buffer-substring-no-properties pos next) chunks))
        (setq pos next)))
    (apply #'concat (nreverse chunks))))

;;;###autoload
(defun acpe/last-output (buffer)
  "Return the output of the last input in BUFFER as plain text.
For an agent session that is the reply to the last prompt, so far
if the session is busy, or \"\" if it has had no prompt since it was
opened.  For a shell or REPL it is the output of the last command,
so far if it is still running."
  (with-current-buffer (acpe--get-buffer buffer)
    (save-restriction
      (widen)
      (cond ((derived-mode-p 'acpe-prompt-mode)
             (if acpe--turn-start
                 (acpe--interop-visible-text acpe--turn-start acpe--output-end)
               ""))
            ((derived-mode-p 'comint-mode)
             (buffer-substring-no-properties
              comint-last-input-end
              (if-let* ((proc (get-buffer-process (current-buffer))))
                  (save-excursion
                    (goto-char (process-mark proc))
                    (if (acpe--interop-prompt-p) (pos-bol)
                      (point)))
                (point-max))))
            (t (user-error "Not a comint buffer: %s" (buffer-name)))))))

(defun acpe--interop-prompt-p ()
  "Return non-nil if the line at point is a prompt with no input.
Uses `comint-prompt-regexp', as `comint-redirect' does.  An empty
match, as with the default regexp \"^\", is not a prompt."
  (save-excursion
    (and (eolp)
         (progn (forward-line 0) (looking-at comint-prompt-regexp))
         (< (match-beginning 0) (match-end 0))
         (= (match-end 0) (pos-eol)))))

(defun acpe--interop-done-p (buffer)
  "Return non-nil if BUFFER is done with its last input.
An agent session is done when it is idle or has exited, a shell or
REPL when it shows a prompt or its process has exited."
  (with-current-buffer buffer
    (if (derived-mode-p 'acpe-prompt-mode)
        (memq (acpe/session-status buffer) '(idle exited))
      (let ((proc (get-buffer-process buffer)))
        (or (not (and proc (process-live-p proc)))
            (save-excursion
              (goto-char (process-mark proc))
              (acpe--interop-prompt-p)))))))

(defvar acpe--interop-quiet-time 0.3
  "Seconds without output before a shell or REPL showing a prompt is done.
Partial output can look like a prompt, such as a progress line
ending in %, until more output follows.")

(defvar acpe--interop-waiters nil
  "Functions to call when any turn ends, see `acpe--interop-when'.")

(defun acpe--interop-turn-ended (&rest _)
  "Call each function in `acpe--interop-waiters'.
In `acpe-finished-hook' only while there are waiters."
  (mapc #'funcall (copy-sequence acpe--interop-waiters)))

(defun acpe--interop-when (buffer predicate function)
  "Call FUNCTION once PREDICATE returns non-nil or BUFFER is killed.
PREDICATE is checked now, when any turn ends, and, if BUFFER is not
a session, when it gets output or its process changes state.  While
the process of such a buffer runs, PREDICATE must still hold after
`acpe--interop-quiet-time' seconds without output."
  (let ((proc (and (buffer-live-p buffer)
                   (not (with-current-buffer buffer
                          (derived-mode-p 'acpe-prompt-mode)))
                   (get-buffer-process buffer)))
        (timer nil))
    (letrec ((done
              (lambda ()
                (when timer (cancel-timer timer))
                (setq acpe--interop-waiters (delq check acpe--interop-waiters))
                (unless acpe--interop-waiters
                  (remove-hook 'acpe-finished-hook #'acpe--interop-turn-ended))
                (when proc
                  (remove-function (process-sentinel proc) check)
                  (when (buffer-live-p buffer)
                    (with-current-buffer buffer
                      (remove-hook 'comint-output-filter-functions check t))))
                ;; Not from inside hooks and process filters
                (run-at-time 0 nil function)))
             (check
              (lambda (&rest _)
                (when timer
                  (cancel-timer timer)
                  (setq timer nil))
                (cond ((not (buffer-live-p buffer)) (funcall done))
                      ((not (funcall predicate)))
                      ((and proc (process-live-p proc))
                       (setq timer
                             (run-at-time acpe--interop-quiet-time nil
                                          (lambda ()
                                            (setq timer nil)
                                            (when (or (not (buffer-live-p buffer))
                                                      (funcall predicate))
                                              (funcall done))))))
                      (t (funcall done))))))
      (push check acpe--interop-waiters)
      (add-hook 'acpe-finished-hook #'acpe--interop-turn-ended)
      (when proc
        (add-function :after (process-sentinel proc) check)
        (with-current-buffer buffer
          (add-hook 'comint-output-filter-functions check nil t)))
      (funcall check))))

(defun acpe--interop-deliver (conn text)
  "Send TEXT as input to the session of CONN, once it is idle."
  (let ((buffer (acpe--output-buffer conn)))
    (acpe--interop-when
     buffer
     (lambda () (memq (acpe/session-status buffer) '(idle exited)))
     (lambda ()
       (cond ((not (and (buffer-live-p buffer) (jsonrpc-running-p conn))))
             ;; Another delivery or the user got there first
             ((not (eq (acpe/session-status buffer) 'idle))
              (acpe--interop-deliver conn text))
             (t (acpe/send-input buffer text)))))))

;;;###autoload
(defun acpe/notify-when-done (buffer connection)
  "Send the output of BUFFER to session CONNECTION when BUFFER is done.
BUFFER is a shell, REPL or agent session you sent input to.  It is
done when it shows a new prompt, or, for an agent session, when its
turn ends.  The output then comes as a prompt to the session of
CONNECTION, normally your own, once that session is idle.  If BUFFER
is killed first, that comes instead.  Use this instead of polling:
call it, end your turn, and continue when the output arrives."
  (let* ((buffer (acpe--get-buffer buffer))
         (name (buffer-name buffer))
         (conn (or (cl-find connection acpe--connections
                            :key #'jsonrpc-name :test #'equal)
                   (user-error "No connection named %s" connection))))
    (acpe--interop-when
     buffer
     (lambda () (acpe--interop-done-p buffer))
     (lambda ()
       (acpe--interop-deliver
        conn (if (buffer-live-p buffer)
                 (format "[acpe] %s is done.  Its output:\n\n%s"
                         name (string-trim (acpe/last-output buffer)))
               (format "[acpe] %s was killed." name)))))
    nil))

(provide 'acpe-interop)

;;; acpe-interop.el ends here
