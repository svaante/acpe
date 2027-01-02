;;; acpe-interop.el --- Let agents drive Emacs through emacsclient -*- lexical-binding: t -*-

;;; Commentary:

;; Lets agents work with buffers in the Emacs they run in, such as
;; shells, REPLs and sessions with other agents.  Agents call Emacs
;; with `emacsclient --eval FORM', using the functions named
;; acpe/NAME defined here.
;;
;; `acpe-interop-system-prompt' tells the agent about emacsclient
;; and the acpe/NAME functions.  The agent's environment points
;; emacsclient at this Emacs, also before `server-start'.

;;; Code:

(require 'acpe)

(defun acpe--interop-functions ()
  "Describe all functions named acpe/NAME, for the system prompt."
  (let (functions)
    (mapatoms (lambda (symbol)
                (when (and (fboundp symbol)
                           (string-prefix-p "acpe/" (symbol-name symbol)))
                  (push symbol functions))))
    ;; The arglist of an autoload is not known until it is loaded
    (dolist (function functions)
      (autoload-do-load (symbol-function function) function))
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
acpe/NAME, unless emacsclient would reach another Emacs, see
`server-name', or the agent runs on another host.  Meant as the
value of `acpe-system-prompt'."
  (concat
   (acpe-default-system-prompt conn)
   (pcase (if (file-remote-p (acpe--working-directory conn))
              'remote
            (acpe--server-status))
     ('remote "

Never run emacsclient: you run on another host than this Emacs, so it \
would reach another Emacs or none.")
     ('other "

Never run emacsclient: it would reach another Emacs, as one has the \
same server name as this Emacs.")
     (status
      (format "

Run `emacsclient --eval FORM' to evaluate Emacs Lisp in this Emacs \
and work with its buffers: shells, REPLs and other agents' sessions.  \
Your environment points emacsclient at this Emacs, so never pass it \
-s or -f.%s  Functions for you:

%s

A BUFFER can also be an open session as acpe:ID.  Your session is \
connection %S; never send input to it."
              (if status ""
                "  The Emacs server was not running when this session \
started; if emacsclient cannot connect, ask the user to run M-x \
server-start.")
              (acpe--interop-functions) (jsonrpc-name conn))))))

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

(defun acpe--interop-session-candidates ()
  "Return an alist of session titles and plists of open sessions.
Titles are made unique like buffer names."
  (let (candidates)
    (dolist (session (seq-filter (lambda (session)
                                   (plist-get session :buffer))
                                 (acpe/sessions))
                     (nreverse candidates))
      (let* ((buffer (plist-get session :buffer))
             (title (or (car (split-string
                              (seq-find #'stringp
                                        (list (plist-get session :title) buffer)
                                        "")
                              "\n" t "[ \t]+"))
                        (plist-get session :id)))
             (name title)
             (n 1))
        (while (assoc name candidates)
          (setq name (format "%s<%d>" title (cl-incf n))))
        (push (cons name session) candidates)))))

(defun acpe--interop-insert-session (id)
  "Return an ACP resource block for session ID, as in `acpe/sessions'."
  `( :type "resource"
     :resource ( :uri ,(concat "acpe:" id)
                 :text ,(prin1-to-string
                         (or (seq-find (lambda (session)
                                         (equal (plist-get session :id) id))
                                       (acpe/sessions))
                             (format "Unknown session %s" id)))
                 :mimeType "text/plain")))

(defun acpe--interop-session-capf ()
  "Complete titles of open sessions after # in the prompt input line.
Like the references of `acpe-insert', #TITLE is sent as a resource
acpe:ID, like an Org link to the session, along with the session as it
is in `acpe/sessions'.  Unlike its buffer name, the ID still names the
session after Emacs restarts, and the agent opens it with
`acpe/open-session'."
  (when-let* ((prompt-end (or (cdr comint-last-prompt) (point-min)))
              ((>= (point) prompt-end))
              (start (save-excursion
                       (skip-chars-backward "^ \t\n#" prompt-end)
                       (point)))
              ((eq (char-before start) ?#))
              ((or (= (1- start) prompt-end)
                   (memq (char-before (1- start)) '(?\s ?\t ?\n))))
              (candidates (acpe--interop-session-candidates)))
    (list start (point)
          (lambda (string pred action)
            (if (eq action 'metadata)
                '(metadata (category . acpe-session)
                           (display-sort-function . identity))
              (complete-with-action action candidates string pred)))
          :exclusive 'no
          :annotation-function
          (lambda (name)
            (when-let* ((session (cdr (assoc name candidates))))
              (format " %s %s"
                      (plist-get session :status)
                      (abbreviate-file-name
                       (or (plist-get session :directory) "")))))
          :exit-function
          (lambda (name status)
            (when-let* (((not (eq status 'exact)))
                        (session (cdr (assoc name candidates)))
                        ((looking-back (concat "#" (regexp-quote name))
                                       (line-beginning-position))))
              (add-text-properties
               (match-beginning 0) (match-end 0)
               `( acpe-lazy-insert
                  (acpe--interop-insert-session ,(plist-get session :id))
                  font-lock-face link
                  rear-nonsticky t)))))))

;;;###autoload
(defun acpe-interop-setup ()
  "Complete buffer names and session titles in the current buffer.
For `acpe-prompt-mode-hook' and `acpe-capture-mode-hook'."
  (add-hook 'completion-at-point-functions
            #'acpe--interop-buffer-capf nil t)
  (add-hook 'completion-at-point-functions
            #'acpe--interop-session-capf nil t))

;; Functions named acpe/NAME are described to agents in the system
;; prompt, see `acpe-interop-system-prompt'.  Agents call them
;; through emacsclient, so their docstrings are written for agents.

(defun acpe--get-buffer (buffer-or-name)
  "Return buffer BUFFER-OR-NAME or signal an error.
A name can also be acpe:ID, for the buffer of the open session ID."
  (or (get-buffer buffer-or-name)
      (when-let* (((stringp buffer-or-name))
                  (id (string-remove-prefix "acpe:" buffer-or-name))
                  ((not (equal id buffer-or-name))))
        (if-let* ((conn (cl-find id acpe--connections
                                 :key #'acpe--session-id :test #'equal))
                  (buffer (acpe--output-buffer conn))
                  ((buffer-live-p buffer)))
            buffer
          (user-error "Session %s is not open, see `acpe/open-session'"
                      id)))
      (user-error "No buffer named %s" buffer-or-name)))

;;;###autoload
(defun acpe/session-status (buffer)
  "Return the status of agent session BUFFER.
One of `idle', `busy', `permission' or `exited'.  On `permission' it
waits for the user, so tell them.  Only send input when `idle'.  To
wait, use `acpe/notify-when-done' rather than polling."
  (with-current-buffer (acpe--get-buffer buffer)
    (unless (derived-mode-p 'acpe-prompt-mode)
      (user-error "Not an agent session: %s" (buffer-name)))
    (let ((conn acpe--connection))
      (cond ((not (and conn (jsonrpc-running-p conn))) 'exited)
            ((acpe--pending-permissions conn) 'permission)
            ;; Without an ID the session is still starting
            ((or (acpe--busy-p conn) (not (acpe--session-id conn))) 'busy)
            (t 'idle)))))

;;;###autoload
(defun acpe/buffers ()
  "Return a plist per buffer with :name, :mode and :directory.
Agent sessions also have :connection, :agent, :title and :status.
Modes derived from `comint-mode' are shells and REPLs."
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
  "Return the last CHARS characters of BUFFER, 4000 by default."
  (with-current-buffer (acpe--get-buffer buffer)
    (save-restriction
      (widen)
      (buffer-substring-no-properties
       (max (point-min) (- (point-max) (or chars 4000)))
       (point-max)))))

(defun acpe--interop-name (buffer)
  "Return a name for BUFFER that outlives it.
That is acpe:ID for an agent session, otherwise its buffer name."
  (if-let* ((conn (buffer-local-value 'acpe--connection buffer))
            (id (acpe--session-id conn)))
      (concat "acpe:" id)
    (buffer-name buffer)))

;;;###autoload
(defun acpe/send-input (buffer input &optional from)
  "Send INPUT to shell, REPL or agent session BUFFER, as if typed.
An agent session must be idle.  When sending to one, pass your own
connection name as FROM, so it shows who the input is from."
  (with-current-buffer (acpe--get-buffer buffer)
    (unless (derived-mode-p 'comint-mode)
      (user-error "Not a comint buffer: %s" (buffer-name)))
    (when (derived-mode-p 'acpe-prompt-mode)
      (let ((status (acpe/session-status (current-buffer))))
        (unless (eq status 'idle)
          (user-error "Session %s is %s" (buffer-name) status))))
    (if (and from (derived-mode-p 'acpe-prompt-mode))
        (let ((conn (cl-find from acpe--connections
                             :key #'jsonrpc-name :test #'equal)))
          (acpe--deliver
           acpe--connection
           (format "%sFrom %s: %s" acpe--delivered-prefix
                   (if conn (acpe--interop-name (acpe--output-buffer conn))
                     from)
                   input)))
      (acpe--interop-send input))
    nil))

(defun acpe--interop-send (input)
  "Send INPUT in the current comint buffer, keeping any draft there."
  (let* ((proc (or (get-buffer-process (current-buffer))
                   (user-error "No process in %s" (buffer-name))))
         (draft (delete-and-extract-region (process-mark proc) (point-max))))
    (goto-char (point-max))
    (insert input)
    (comint-send-input)
    (goto-char (point-max))
    (insert draft)))

;; Agents work with buffers they cannot see, so buffers they create
;; or open are not displayed, not even in another frame.
(defconst acpe--interop-no-window
  '(display-buffer-no-window (allow-no-window . t))
  "Value of `display-buffer-overriding-action' for buffers agents open.")

;;;###autoload
(defun acpe/shell (directory)
  "Start a shell in DIRECTORY and return its buffer name."
  (let ((default-directory (file-name-as-directory
                            (expand-file-name directory)))
        (display-buffer-overriding-action acpe--interop-no-window))
    (buffer-name (shell (generate-new-buffer-name "*shell*")))))

;;;###autoload
(defun acpe/start-session (directory &optional prompt)
  "Start an agent session in DIRECTORY and return its buffer name.
If PROMPT is non-nil, send it as the first prompt.  Returns at once;
the session is `busy' while it starts, and `exited' if that fails, with
the error as its last output."
  (let ((default-directory (file-name-as-directory
                            (expand-file-name directory)))
        (display-buffer-overriding-action acpe--interop-no-window))
    (unless (file-directory-p default-directory)
      (user-error "No directory %s" default-directory))
    (buffer-name
     (acpe nil t nil
           (lambda (error)
             (when (and prompt (not error))
               (acpe--interop-send prompt))
             ;; Without a turn nothing else tells those waiting
             (acpe--interop-turn-ended))))))

;;;###autoload
(defun acpe/sessions (&optional directory)
  "Return plists of open and saved agent sessions, latest first.
Each has :id, :title, :directory, :agent and :updated, open ones also
:buffer and :status.  With DIRECTORY, only sessions started there,
otherwise only the latest 50 saved ones."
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
           ;; Agents can list hundreds, which would fill the context
           for record in (take (if directory most-positive-fixnum 50)
                               (acpe--session-store-read t))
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
                       ;; Do not connect to the hosts of other sessions
                       (and (equal (file-remote-p session-directory)
                                   (file-remote-p directory))
                            (file-equal-p session-directory directory)))))
     collect (plist-put session :updated
                        (format-time-string
                         "%F %T" (plist-get session :updated))))))

;;;###autoload
(defun acpe/open-session (id)
  "Open agent session ID from `acpe/sessions', return its buffer name.
The user mentions sessions as acpe:ID."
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
  "Return the output of the last input in BUFFER, so far if busy.
For an agent session that is the reply to its last prompt, or \"\" if
none since it was opened.  For a shell or REPL, the last command's."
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
             (t (acpe--deliver conn text)))))))

;;;###autoload
(defun acpe/notify-when-done (buffer connection)
  "Send the output of BUFFER to session CONNECTION once BUFFER is done.
That is at a new prompt, or the end of a turn for an agent session.
It comes as a prompt to CONNECTION, normally your own, once that is
idle, or says BUFFER was killed.  Call this and end your turn rather
than polling."
  (let* ((buffer (acpe--get-buffer buffer))
         (name (acpe--interop-name buffer))
         (conn (or (cl-find connection acpe--connections
                            :key #'jsonrpc-name :test #'equal)
                   (user-error "No connection named %s" connection))))
    (acpe--interop-when
     buffer
     (lambda () (acpe--interop-done-p buffer))
     (lambda ()
       (acpe--interop-deliver
        conn (if (buffer-live-p buffer)
                 (format "%s%s is done.  Its output:\n%s"
                         ;; A session has no ID until it has started
                         acpe--delivered-prefix (acpe--interop-name buffer)
                         (string-trim (acpe/last-output buffer)))
               (format "%s%s was killed." acpe--delivered-prefix name)))))
    nil))

(provide 'acpe-interop)

;;; acpe-interop.el ends here
