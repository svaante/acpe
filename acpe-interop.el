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
file name completion."
  (when-let* ((prompt-end (cdr comint-last-prompt))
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
  "Complete buffer names in the current session buffer.
For `acpe-prompt-mode-hook'."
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

;;;###autoload
(defun acpe/shell (directory)
  "Start a shell in DIRECTORY without displaying it.
Return the name of its buffer."
  (let ((default-directory (file-name-as-directory
                            (expand-file-name directory))))
    (save-window-excursion
      (buffer-name (shell (generate-new-buffer-name "*shell*"))))))

;;;###autoload
(defun acpe/start-session (directory &optional prompt)
  "Start a new agent session in DIRECTORY without displaying it.
DIRECTORY must exist.  If PROMPT is non-nil, send it as the first
prompt.  Return the name of the session buffer."
  (let ((default-directory (file-name-as-directory
                            (expand-file-name directory))))
    (unless (file-directory-p default-directory)
      (user-error "No directory %s" default-directory))
    (let ((buffer (save-window-excursion (acpe nil t))))
      (when prompt
        (acpe/send-input buffer prompt))
      (buffer-name buffer))))

;;;###autoload
(defun acpe/sessions (&optional directory)
  "Return a list of plists describing agent sessions, open or saved.
Each has :id, :title, :directory, :agent and :updated, the time of
its last activity, most recent first.  Open sessions also have
:buffer and :status, see `acpe/session-status'.  With DIRECTORY,
only sessions started there.  Open one with `acpe/open-session'."
  (let* ((open
          (cl-loop
           for conn in acpe--connections
           for buffer = (acpe--output-buffer conn)
           when (and (acpe--session-id conn) (buffer-live-p buffer))
           collect (list :id (acpe--session-id conn)
                         :title (acpe--title conn)
                         :directory (acpe--working-directory conn)
                         :agent (acpe--agent-name conn)
                         :updated (float-time (acpe--updated conn))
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
                         :updated (plist-get record :updatedAt)))))
    (cl-loop
     for session in (sort (append open saved) :key
                          (lambda (session) (plist-get session :updated))
                          :reverse t)
     when (or (null directory)
              (file-equal-p (plist-get session :directory)
                            (expand-file-name directory)))
     collect (plist-put session :updated
                        (format-time-string
                         "%F %T" (plist-get session :updated))))))

;;;###autoload
(defun acpe/open-session (id)
  "Open agent session ID without displaying it.
ID is an :id from `acpe/sessions'.  A saved session is loaded with
its history.  Return the name of the session buffer."
  (save-window-excursion
    (acpe--session-visit id)
    (buffer-name)))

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
if the session is busy.  For a shell or REPL it is the output of the
last command, so far if it is still running."
  (with-current-buffer (acpe--get-buffer buffer)
    (save-restriction
      (widen)
      (cond ((derived-mode-p 'acpe-prompt-mode)
             (acpe--interop-visible-text (or acpe--turn-start (point-min))
                                         acpe--output-end))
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

;;;###autoload
(defun acpe/grep (regexp &optional buffer)
  "Search agent session buffers for REGEXP.
With BUFFER, search only BUFFER, which can be any buffer.  Return the
matching lines as a string, one per line, as BUFFER:LINE:TEXT."
  (mapconcat
   (lambda (buffer)
     (with-current-buffer buffer
       (save-excursion
         (save-restriction
           (widen)
           (goto-char (point-min))
           (let ((case-fold-search nil)
                 (matches nil))
             (while (re-search-forward regexp nil t)
               (push (format "%s:%d:%s" (buffer-name)
                             (line-number-at-pos)
                             (buffer-substring-no-properties
                              (pos-bol) (pos-eol)))
                     matches)
               (forward-line 1))
             (mapconcat #'identity (nreverse matches) "\n"))))))
   (if buffer
       (list (acpe--get-buffer buffer))
     (seq-filter (lambda (buffer)
                   (provided-mode-derived-p
                    (buffer-local-value 'major-mode buffer) 'acpe-prompt-mode))
                 (buffer-list)))
   "\n"))

(defun acpe--interop-prompt-p ()
  "Return non-nil if the line at point is a prompt with no input.
Uses `comint-prompt-regexp', as `comint-redirect' does."
  (save-excursion
    (and (eolp)
         (progn (forward-line 0) (looking-at comint-prompt-regexp))
         (= (match-end 0) (pos-eol)))))

(defun acpe--interop-done-p (buffer)
  "Return non-nil if BUFFER is done with its last input.
An agent session is done when it is idle or has exited, a shell or
REPL when it shows a prompt or its process has exited."
  (with-current-buffer buffer
    (if (derived-mode-p 'acpe-prompt-mode)
        (memq (acpe/session-status buffer) '(idle exited))
      (let ((proc (get-buffer-process buffer)))
        (or (not (process-live-p proc))
            (save-excursion
              (goto-char (process-mark proc))
              (acpe--interop-prompt-p)))))))

(defun acpe--interop-when (buffer predicate function)
  "Call FUNCTION once PREDICATE returns non-nil.
PREDICATE is checked now, when any turn ends, and, if BUFFER is not
a session, when it gets output or its process changes state."
  (letrec ((check
            (lambda (&rest _)
              (when (and (buffer-live-p buffer) (funcall predicate))
                (remove-hook 'acpe-finished-hook check)
                (when-let* ((proc (get-buffer-process buffer)))
                  (remove-function (process-sentinel proc) check)
                  (with-current-buffer buffer
                    (remove-hook 'comint-output-filter-functions check t)))
                ;; Not from inside hooks and process filters
                (run-at-time 0 nil function)))))
    (add-hook 'acpe-finished-hook check)
    (unless (with-current-buffer buffer (derived-mode-p 'acpe-prompt-mode))
      (when-let* ((proc (get-buffer-process buffer)))
        (add-function :after (process-sentinel proc) check)
        (with-current-buffer buffer
          (add-hook 'comint-output-filter-functions check nil t))))
    (funcall check)))

(defun acpe--interop-deliver (conn text)
  "Send TEXT as input to the session of CONN, once it is idle."
  (let ((buffer (acpe--output-buffer conn)))
    (acpe--interop-when
     buffer
     (lambda () (memq (acpe/session-status buffer) '(idle exited)))
     (lambda ()
       (cond ((not (jsonrpc-running-p conn)))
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
CONNECTION, normally your own, once that session is idle.  Use this
instead of polling: call it, end your turn, and continue when the
output arrives."
  (let* ((buffer (acpe--get-buffer buffer))
         (conn (or (cl-find connection acpe--connections
                            :key #'jsonrpc-name :test #'equal)
                   (user-error "No connection named %s" connection))))
    (acpe--interop-when
     buffer
     (lambda () (acpe--interop-done-p buffer))
     (lambda ()
       (acpe--interop-deliver
        conn (format "[acpe] %s is done.  Its output:\n\n%s"
                     (buffer-name buffer)
                     (string-trim (acpe/last-output buffer))))))
    nil))

(provide 'acpe-interop)

;;; acpe-interop.el ends here
