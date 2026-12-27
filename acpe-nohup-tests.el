;;; acpe-nohup-tests.el --- Tests of remote agents losing their connection -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Runs fake_agent.py in a directory of a TRAMP method that is a local
;; shell run by socat, and kills the process of the connection.  To test on a real
;; host with python3, set $ACPE_NOHUP_REMOTE to its TRAMP prefix, such
;; as /ssh:host:.
;;
;; Run with:
;;   make autoloads
;;   emacs --batch -Q -L . -l acpe-autoloads.el -l acpe.el \
;;     -l acpe-nohup-tests.el -f ert-run-tests-batch-and-exit
;; with acpe-nohup.el added to EXTENSIONS in the Makefile.

;;; Code:

(require 'ert)
(require 'acpe)
(require 'acpe-nohup)
(require 'tramp-sh)

(defvar acpe-nohup-tests--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defvar acpe-nohup-tests--protocol "2"
  "ACP version of the fake agent.")

(add-to-list 'tramp-methods
             '("acpemock"
               ;; Has a session of its own, as with sshd.  Not a tty,
               ;; as that of macOS drops input
               (tramp-login-program "socat")
               (tramp-login-args
                (("-") ("\"EXEC:'sh -i',pipes,setsid,stderr\"")))
               (tramp-remote-shell "/bin/sh")
               (tramp-remote-shell-args ("-c"))
               (tramp-connection-timeout 10)))

(defvar acpe-nohup-tests--idle nil
  "Non-nil while waiting, as `current-idle-time' is while Emacs does.")

(defmacro acpe-nohup-tests--should (pred &optional seconds)
  "PRED should eventually be non-nil within SECONDS (default 15)."
  ;; Not `with-timeout', as TRAMP suspends timers
  `(let ((end (+ (float-time) ,(or seconds 15))))
     (while (not (or ,pred (> (float-time) end)))
       (let ((acpe-nohup-tests--idle t))
         (accept-process-output nil 0.05)))
     (should ,pred)))

(defmacro acpe-nohup-tests--with-session (&rest body)
  "Run BODY with `conn' connected to a fake agent in remote `dir'.
Each test runs with the cache directory in `dir'."
  (declare (indent 0))
  `(let* ((_ (unless (or (getenv "ACPE_NOHUP_REMOTE")
                         (executable-find "socat"))
               (ert-skip "socat not found")))
          (remote (or (getenv "ACPE_NOHUP_REMOTE")
                      (format "/acpemock:%s:" (system-name))))
          (dir (let ((default-directory (concat remote "/tmp/")))
                 (file-name-as-directory
                  (make-nearby-temp-file "acpe-nohup" t))))
          (cache (file-name-concat
                  dir "cache/acpe"
                  (let ((default-directory dir))
                    (string-trim (shell-command-to-string "uname -n")))))
          (process-environment
           (append (list (concat "XDG_CACHE_HOME="
                                 (file-local-name (file-name-concat dir "cache")))
                         (concat "FAKE_AGENT_LOG="
                                 (file-local-name (file-name-concat dir "log")))
                         (concat "FAKE_AGENT_PROTOCOL="
                                 acpe-nohup-tests--protocol))
                   process-environment))
          (acpe-command (concat "python3 " (file-local-name dir) "agent.py"))
          (acpe-session-store-functions nil)
          (acpe-finished-hook nil)
          (acpe-permission-hook nil)
          (acpe-nohup--running nil)
          (acpe-nohup-retry-delay 1)
          (remote-file-name-inhibit-cache t)
          conn)
     (copy-file (expand-file-name "fake_agent.py" acpe-nohup-tests--dir)
                (concat dir "agent.py"))
     (cl-letf (((symbol-function 'acpe--session-save) #'ignore)
               ((symbol-function 'current-idle-time)
                (lambda () acpe-nohup-tests--idle)))
       (unwind-protect
           (let ((default-directory dir))
             (setq conn (buffer-local-value 'acpe--connection (acpe nil t)))
             ,@body)
         (mapc #'jsonrpc-shutdown acpe--connections)
         (sleep-for 1)
         (delete-directory dir t)))))

(defun acpe-nohup-tests--count (conn text)
  "Return how often TEXT is in the output of CONN, however it is filled."
  (let ((text (string-replace " " "" text))
        (output (with-current-buffer (acpe--output-buffer conn)
                  (replace-regexp-in-string
                   "[ \n]+" "" (buffer-substring-no-properties
                                (point-min) acpe--output-end)))))
    (cl-loop with start = 0
             while (setq start (string-search text output start))
             do (cl-incf start (length text))
             count t)))

(defun acpe-nohup-tests--agents (cache)
  "Return the IDs of the agents in CACHE."
  (directory-files cache nil "\\`[0-9]"))

(ert-deftest acpe-nohup/reconnect-during-turn ()
  "A turn goes on while disconnected, and prompts wait."
  (acpe-nohup-tests--with-session
    (should (cl-typep conn 'acpe-nohup-connection))
    (acpe-send-prompt conn "sleep 2 one")
    (sleep-for 0.5)
    (let ((lost (jsonrpc--process conn)))
      (delete-process lost)
      (accept-process-output nil 0.1)
      (should (jsonrpc-running-p conn))
      (should-not (acpe-nohup--attached-p conn))
      (should (plist-get (acpe-info conn) :offline))
      (acpe-send-prompt conn "två")
      (acpe-nohup-tests--should (acpe-nohup--attached-p conn))
      (should-not (eq lost (jsonrpc--process conn)))
      (should-not (plist-get (acpe-info conn) :offline)))
    (acpe-nohup-tests--should
     (= 1 (acpe-nohup-tests--count conn "echo: sleep 2 one")))
    (acpe-nohup-tests--should (= 1 (acpe-nohup-tests--count conn "echo: två")))
    (should (= 1 (length (acpe-nohup-tests--agents cache))))))

(ert-deftest acpe-nohup/reconnect-repeatedly ()
  "Nothing is lost or repeated over many large messages and drops."
  (acpe-nohup-tests--with-session
    (let ((filler (make-string
                   ;; The local tty of macOS drops long input, unless
                   ;; ssh sets it up
                   (if (getenv "ACPE_NOHUP_REMOTE") 50000 200) ?å)))
      (dotimes (i 6)
        (acpe-send-prompt conn (format "n%d:%s" i filler))
        (sleep-for (* i 0.01))
        (delete-process (jsonrpc--process conn))
        (acpe-nohup-tests--should (acpe-nohup--attached-p conn) 30))
      (dotimes (i 6)
        (acpe-nohup-tests--should
         (= 1 (acpe-nohup-tests--count conn (format "n%d:%s" i filler)))
         30)))))

(ert-deftest acpe-nohup/reconnect-two ()
  "Two sessions on a host that lose their connection both reconnect."
  (acpe-nohup-tests--with-session
    (let ((other (buffer-local-value 'acpe--connection (acpe nil t))))
      (dolist (c (list conn other))
        (acpe-send-prompt c "sleep 1 one"))
      (dolist (c (list conn other))
        (delete-process (jsonrpc--process c)))
      (acpe-nohup-tests--should (and (acpe-nohup--attached-p conn)
                                     (acpe-nohup--attached-p other))
                                40)
      (dolist (c (list conn other))
        (acpe-nohup-tests--should
         (= 1 (acpe-nohup-tests--count c "echo: sleep 1 one")))))))

(ert-deftest acpe-nohup/shutdown-stops-agent ()
  "Shutting down stops the agent and removes its files."
  (acpe-nohup-tests--with-session
    (should (acpe-nohup-tests--agents cache))
    (jsonrpc-shutdown conn)
    (should-not (jsonrpc-running-p conn))
    (should-not (memq conn acpe--connections))
    (acpe-nohup-tests--should (not (acpe-nohup-tests--agents cache)))))

(ert-deftest acpe-nohup/shutdown-stops-stubborn-agent ()
  "An agent that goes on after the end of its input is terminated."
  (acpe-nohup-tests--with-session
    (jsonrpc-shutdown conn)
    (acpe-nohup-tests--should (not (acpe-nohup-tests--agents cache)))
    (let ((acpe-command (combine-and-quote-strings
                         `("sh" "-c" "\"$@\"; exec sleep 100" "sh"
                           ,@(split-string acpe-command)))))
      (setq conn (buffer-local-value 'acpe--connection (acpe nil t))))
    (jsonrpc-shutdown conn)
    (acpe-nohup-tests--should (not (acpe-nohup-tests--agents cache)) 20)))

(ert-deftest acpe-nohup/agent-exit ()
  "The connection closes when the agent exits, also while disconnected."
  (dolist (disconnect '(nil t))
    (acpe-nohup-tests--with-session
      (let ((input (file-name-concat
                    cache (car (acpe-nohup-tests--agents cache)) "input")))
        (when disconnect
          (setq acpe-nohup-retry-delay 2)
          (delete-process (jsonrpc--process conn)))
        ;; Ends the input of the agent
        (let ((default-directory dir))
          (process-file "sh" nil nil nil "-c"
                        (format "kill $(cat %s)" (file-local-name input))))
        (acpe-nohup-tests--should (not (jsonrpc-running-p conn)))
        (should (eql 0 (process-get (jsonrpc--process conn)
                                    'acpe-exit-status)))
        (acpe-nohup-tests--should (not (acpe-nohup-tests--agents cache)))))))

(ert-deftest acpe-nohup/start-error ()
  "An agent that fails to start says why."
  (acpe-nohup-tests--with-session
    (let ((acpe-command "acpe-no-such-command"))
      (should (string-match-p
               "not found"
               (error-message-string (should-error (acpe nil t))))))))

(defun acpe-nohup-tests--leave (conn)
  "Lose CONN for good and leave its agent running, as if Emacs was killed."
  (setf (acpe-nohup--closing conn) t)
  (delete-process (jsonrpc--process conn))
  (acpe-nohup-tests--should (not (jsonrpc-running-p conn)))
  (kill-buffer (acpe--output-buffer conn))
  (acpe-nohup-sessions t))

(ert-deftest acpe-nohup/join ()
  "Opening a session joins its running agent, also during a turn."
  (dolist (protocol '("1" "2"))
    (let ((acpe-nohup-tests--protocol protocol))
     (acpe-nohup-tests--with-session
      (should (eql (string-to-number protocol) (acpe--protocol-version conn)))
      (acpe-send-prompt conn "permission 6 one")
      (acpe-nohup-tests--should (acpe--pending-permissions conn))
      (acpe-nohup-tests--leave conn)
      (let* ((id (acpe--session-id conn))
             (agent (acpe-nohup--id conn))
             (record (cl-find id (acpe-nohup-sessions t)
                              :key (lambda (r) (plist-get r :sessionId))
                              :test #'equal))
             (finished 0)
             (acpe-finished-hook (list (lambda (_) (cl-incf finished)))))
        (should (equal agent (plist-get record :agent)))
        (should-not (plist-get record :attached))
        (should (equal dir (plist-get record :workingDirectory)))
        (should (equal "permission 6 one" (plist-get record :lastPrompt)))
        (should (equal (split-string acpe-command)
                       (plist-get record :command)))
        (acpe--session-visit id)
        (setq conn (car acpe--connections))
        (should (equal agent (acpe-nohup--id conn)))
        (should-not (acpe-nohup-sessions nil))
        (acpe-nohup-tests--should (acpe--pending-permissions conn))
        ;; ACP v1 does not tell
        (when (acpe--v2-p conn)
          (should (acpe--busy-p conn)))
        (acpe-accept conn)
        (acpe-nohup-tests--should
         (= 1 (acpe-nohup-tests--count conn "echo: permission 6 one")))
        (when (acpe--v2-p conn)
          (acpe-nohup-tests--should (= 1 finished)))
        (should-not (acpe--busy-p conn))
        (acpe-send-prompt conn "two")
        (acpe-nohup-tests--should
         (= 1 (acpe-nohup-tests--count conn "echo: two"))))))))

(ert-deftest acpe-nohup/join-while-talking ()
  "Joining an agent in the middle of a message gets the rest of it."
  (acpe-nohup-tests--with-session
    (acpe-send-prompt conn "stream 50 0.2")
    (acpe-nohup-tests--should (= 1 (acpe-nohup-tests--count conn "w3,")))
    (acpe-nohup-tests--leave conn)
    (acpe--session-visit (acpe--session-id conn))
    (setq conn (car acpe--connections))
    (should (acpe--busy-p conn))
    (acpe-nohup-tests--should (not (acpe--busy-p conn)) 30)
    (should (= 1 (acpe-nohup-tests--count conn "earlier answer")))
    (should (= 1 (acpe-nohup-tests--count conn "w48,w49,")))))

(ert-deftest acpe-nohup/taken ()
  "A connection does not come back to a session that was taken over."
  (acpe-nohup-tests--with-session
    (acpe-send-prompt conn "one")
    (acpe-nohup-tests--should (= 1 (acpe-nohup-tests--count conn "echo: one")))
    (let ((other conn))
      ;; As if it belonged to another Emacs
      (setq acpe--connections nil)
      (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
        (should-error (acpe nil t (acpe--session-id other)) :type 'user-error))
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (acpe nil t (acpe--session-id other)))
      (setq conn (car acpe--connections))
      (acpe-nohup-tests--should (not (jsonrpc-running-p other)))
      (should (acpe-nohup--attached-p conn))
      (acpe-send-prompt conn "two")
      (acpe-nohup-tests--should
       (= 1 (acpe-nohup-tests--count conn "echo: two"))))))

(ert-deftest acpe-nohup/failed-join ()
  "An agent that cannot be joined is left running."
  (acpe-nohup-tests--with-session
    (acpe-send-prompt conn "one")
    (acpe-nohup-tests--should (= 1 (acpe-nohup-tests--count conn "echo: one")))
    (acpe-nohup-tests--leave conn)
    (cl-letf (((symbol-function 'acpe-nohup--initialized)
               (lambda (_) (error "No"))))
      (should-error (acpe--session-visit (acpe--session-id conn))))
    (sleep-for 1)
    (should (= 1 (length (acpe-nohup-sessions t))))
    (acpe--session-visit (acpe--session-id conn))
    (should (equal (acpe-nohup--id conn)
                   (acpe-nohup--id (car acpe--connections))))))

(ert-deftest acpe-nohup/discover ()
  "Visiting a directory tells once about agents left on its host."
  (acpe-nohup-tests--with-session
    (acpe-nohup-tests--leave conn)
    (let (messages)
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest args)
                   (push (apply #'format-message args) messages))))
        (process-put (tramp-get-connection-process
                      (tramp-dissect-file-name dir))
                     'acpe-nohup-discovered nil)
        (let ((acpe-nohup-tests--idle t))
          (acpe-nohup--discover dir)
          (acpe-nohup--discover dir)))
      (should (= 1 (cl-count-if (lambda (m) (string-search "1 agent still running" m))
                                messages))))
    ;; It has not been sent a prompt, but is listed
    (should (equal (list (acpe--session-id conn))
                   (mapcar (lambda (r) (plist-get r :sessionId))
                           (acpe-nohup-sessions nil))))
    ;; Stop it
    (acpe--session-visit (acpe--session-id conn))))

(ert-deftest acpe-nohup/umask ()
  "The files of an agent are as open as others, unlike those of the script."
  (acpe-nohup-tests--with-session
    (let ((agent (file-name-concat
                  cache (car (acpe-nohup-tests--agents cache)))))
      (should (= #o600 (file-modes (file-name-concat agent "out"))))
      ;; Written by the agent
      (should (= (file-modes (concat dir "log"))
                 (let ((default-directory dir))
                   (process-file "touch" nil nil nil "other")
                   (file-modes (concat dir "other"))))))))

(ert-deftest acpe-nohup/line-received ()
  "Messages are counted as on the host, and nothing else."
  (acpe-nohup-tests--with-session
    (let ((received (acpe-nohup--received conn)))
      (dolist (line '("{\"a\":\"\\ud83d\"}" "{\"a\":1}"))
        (acpe--process-filter (jsonrpc--process conn) (concat line "\n")))
      (should (= (+ 2 received) (acpe-nohup--received conn)))
      (dolist (line '("Connection to host closed.\r"
                      "{\"a\":Connection to host closed.\r"))
        (acpe--process-filter (jsonrpc--process conn) (concat line "\n")))
      (should (= (+ 2 received) (acpe-nohup--received conn))))))

(ert-deftest acpe-nohup/start-given-up ()
  "An agent is stopped if Emacs gives up on starting it."
  (acpe-nohup-tests--with-session
    (jsonrpc-shutdown conn)
    (acpe-nohup-tests--should (not (acpe-nohup-tests--agents cache)))
    (cl-letf (((symbol-function 'acpe-nohup--continue)
               (lambda (conn)
                 (delete-process (jsonrpc--process conn))
                 (error "Gave up"))))
      (should-error (acpe nil t)))
    (acpe-nohup-tests--should (not (acpe-nohup-tests--agents cache)) 20)))

(ert-deftest acpe-nohup/reconnect-command-fails ()
  "Retries go on after a failed `acpe-nohup-reconnect'."
  (acpe-nohup-tests--with-session
    (delete-process (jsonrpc--process conn))
    (accept-process-output nil 0.1)
    (cl-letf (((symbol-function 'acpe--make-process)
               (lambda (&rest _) (error "No route"))))
      (should-error (acpe-nohup-reconnect conn)))
    (acpe-nohup-tests--should (acpe-nohup--attached-p conn) 25)))

(ert-deftest acpe-nohup/ssh-command ()
  "Hosts are asked for with the user and port of the remote directory."
  (should (equal (last (acpe-nohup--ssh-command "/ssh:me@host#2222:/x/") 6)
                 '("-l" "me" "-p" "2222" "host" "exit")))
  (should-not (acpe-nohup--ssh-command
               (format "/acpemock:%s:/x/" (system-name)))))



;;; acpe--run-at-time

(ert-deftest acpe--run-at-time/while-timers-are-suspended ()
  "Timers made while TRAMP has bound `timer-list' run afterwards."
  (let (ran)
    (let (timer-list)
      (acpe--run-at-time 0 (lambda (arg) (push arg ran)) 1)
      (acpe--run-at-time 0 (lambda (arg) (push arg ran)) 2))
    (acpe--run-at-time 0 (lambda (arg) (push arg ran)) 3)
    (sleep-for 0.05)
    (should (equal ran '(3 2 1)))))

;;; acpe-nohup-tests.el ends here
