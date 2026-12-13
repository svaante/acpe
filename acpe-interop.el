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

(provide 'acpe-interop)

;;; acpe-interop.el ends here
