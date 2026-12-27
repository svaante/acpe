;;; acpe-nohup.el --- Remote acpe agents that outlive ssh  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Daniel Pettersson <daniel@dpettersson.net>
;; Maintainer: Daniel Pettersson <daniel@dpettersson.net>
;; License: GPL-3.0-or-later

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

;; Agents in remote directories keep working when the connection to
;; their host is lost, and Emacs picks them up again once the host is
;; back.  Nothing has to be installed on the host.
;;
;; `acpe-nohup--script' runs the agent there in a session of its own,
;; reading its input from one file and writing its output to another,
;; in ~/.cache/acpe/HOST/ID/.  The process of the connection only copies to
;; and from those files.  When it dies, a new one tells how many bytes
;; of input the host has and is told how many messages Emacs has, so
;; both sides continue exactly where they left off.  What is sent in
;; the meantime is delivered then.
;;
;; The agent is stopped when its connection is shut down, such as by
;; killing its buffer or exiting Emacs.  An agent is left running if the
;; host was out of reach then, or if Emacs was killed.  Visiting a file
;; or directory on the host tells about such agents.  They are listed by
;; `acpe-list', and opening their session there joins them: the agent
;; replays the history and goes on with its turn, though what it said of
;; an unfinished message before that is missing.  The next agent started
;; on the host stops those without output for a week.

;;; Code:

(require 'acpe)
;; Not at run time, it is loaded once there is a remote directory
(eval-when-compile (require 'tramp))

(declare-function tramp-cleanup-connection "tramp-cmds")
(declare-function tramp-compute-multi-hops "tramp")
(declare-function tramp-dissect-file-name "tramp")
(declare-function tramp-get-connection-process "tramp")
(declare-function tramp-get-method-parameter "tramp")
(declare-function tramp-list-connections "tramp-cache")
(declare-function tramp-make-tramp-file-name "tramp")
(declare-function tramp-sh-file-name-handler-p "tramp-sh")
(declare-function tramp-file-name-host "tramp" t t)
(declare-function tramp-file-name-port "tramp" t t)
(declare-function tramp-file-name-user "tramp" t t)

(defcustom acpe-nohup-retry-delay 10
  "Seconds between attempts to reach the host of a lost connection."
  :type 'natnum
  :group 'acpe)

(defconst acpe-nohup--quit
  "{\"jsonrpc\":\"2.0\",\"method\":\"acpe/quit\"}"
  "Last line of input to an agent that should stop.")

(defconst acpe-nohup--script
  "trap '' HUP
mask=$(umask)
umask 077
quit='{\"jsonrpc\":\"2.0\",\"method\":\"acpe/quit\"}'
# Hosts may share a home directory, but not processes
base=${XDG_CACHE_HOME:-$HOME/.cache}/acpe/$(uname -n)
mode=$1 id=$2 session=$3 owner=$4 dir=$base/$2

# Is the first process in file $1 that of agent $2, not a reused pid?
owned() {
  [ -s \"$1\" ] && read -r pid _ < \"$1\" || return 1
  case $({ tr '\\0' ' ' < \"/proc/$pid/cmdline\" ||
           ps -o args= -p \"$pid\"; } 2>/dev/null) in
    *\"$2\"*) return 0 ;;
  esac
  return 1
}

# End the input of the agent in $1, which removes $1 on exit.  Node on
# macOS does not notice the end of a named pipe, so terminate it then.
stop() {
  : > \"$1/quit\"
  if [ -e \"$1/exited\" ] || ! owned \"$1/pid\" \"${1##*/}\"; then
    rm -rf \"$1\"
  else
    kill \"$(cat \"$1/input\")\"
    (for _ in 1 2 3 4 5; do sleep 1; [ -d \"$1\" ] || exit; done
     owned \"$1/pid\" \"${1##*/}\" && kill \"$(cat \"$1/agent\")\"
     for _ in 1 2 3 4 5; do sleep 1; [ -d \"$1\" ] || exit; done
     owned \"$1/pid\" \"${1##*/}\" && kill -9 \"$(cat \"$1/agent\")\"
    ) </dev/null >/dev/null 2>&1 &
  fi
}

if [ $mode = list ]; then
  for dir in \"$base\"/*; do
    [ ! -e \"$dir/exited\" ] && owned \"$dir/pid\" \"${dir##*/}\" || continue
    owned \"$dir/client\" \"${dir##*/}\" && client=attached || client=
    echo \"agent ${dir##*/} $client\"
    date -r \"$dir/out\" '+time %s'
    sed 's/^/command /' \"$dir/command\"
    grep '\"method\":\"session/[nlrf][eo][wasr]' \"$dir/in\" | sed 's/^/in /'
    grep '\"method\":\"session/prompt\"' \"$dir/in\" | tail -n 1 | sed 's/^/in /'
    grep -m 1 '\"sessionId\"' \"$dir/out\" | sed 's/^/out /'
    grep '\"session_info_update\"' \"$dir/out\" | tail -n 1 | sed 's/^/out /'
  done 2>/dev/null
  exit 0
elif [ $mode = log ]; then
  lines=$(($(wc -l < \"$dir/out\")))
  head -n $lines \"$dir/out\" | grep -c '^{'
  head -n $lines \"$dir/out\" | grep '^{' |
    grep -v '\"method\": *\"session/update\"' | sed 's/^/out /'
  sed 's/^/in /' \"$dir/in\"
  exit 0
elif [ $mode = start ]; then
  shift 4
  if ! command -v setsid >/dev/null && ! command -v perl >/dev/null; then
    echo 'needs setsid or perl'
    exit 1
  fi
  for old in \"$base\"/*; do
    [ -d \"$old\" ] || continue
    # A fork that has not been prompted has the ID of its source
    last=$(grep -v '\"method\":\"session/fork\"' \"$old/in\" |
      grep -o '\"sessionId\":\"[^\"]*\"' | tail -n 1)
    if [ \"$last\" = \"\\\"sessionId\\\":\\\"$session\\\"\" ]; then
      stop \"$old\"
      for _ in 1 2 3 4 5 6 7 8; do [ -d \"$old\" ] && sleep 1; done
    elif [ -n \"$(find \"$old/out\" -mtime +7)\" ] &&
         ! owned \"$old/client\" \"${old##*/}\"; then
      stop \"$old\"
    fi
  done 2>/dev/null
  mkdir -p \"$dir\" && mkfifo \"$dir/pipe\" || exit 1
  : > \"$dir/in\"; : > \"$dir/out\"; : > \"$dir/err\"
  printf '%s\\n' \"$@\" > \"$dir/command\"
  run='dir=$1 mask=$2; shift 2
echo $$ > \"$dir/pid\"
tail -c +1 -f \"$dir/in\" > \"$dir/pipe\" &
input=$!
echo $input > \"$dir/input\"
(umask $mask; exec \"$@\") < \"$dir/pipe\" >> \"$dir/out\" 2>> \"$dir/err\" &
agent=$!
echo $agent > \"$dir/agent\"
wait $agent
status=$?
kill $input
printf \"\\n{\\\"jsonrpc\\\":\\\"2.0\\\",\\\"method\\\":\\\"acpe/exit\\\",\\\"params\\\":{\\\"status\\\":%d}}\\n\" $status >> \"$dir/out\"
: > \"$dir/exited\"
[ -e \"$dir/quit\" ] && rm -rf \"$dir\"'
  # A session of its own, which is not hung up with the connection.
  # Not nohup, as Node resets ignored signals.
  if command -v setsid >/dev/null; then
    setsid sh -c \"$run\" sh \"$dir\" $mask \"$@\" </dev/null >/dev/null 2>&1 &
  else
    perl -e 'use POSIX; POSIX::setsid(); exec @ARGV' \\
      sh -c \"$run\" sh \"$dir\" $mask \"$@\" </dev/null >/dev/null 2>&1 &
  fi
  errors=+1
else
  if [ ! -e \"$dir/exited\" ] && ! owned \"$dir/pid\" \"$id\"; then
    echo gone
    exit
  fi
  # Another Emacs may have joined since this one lost its connection
  if [ $mode = attach ] && [ -s \"$dir/owner\" ] &&
       [ \"$(cat \"$dir/owner\")\" != \"$owner\" ]; then
    echo taken
    exit
  fi
  # First, so that a client coming back now sees it is taken
  [ $mode = join ] && echo \"$owner\" > \"$dir/owner\"
  # The host may not have noticed yet that the last connection is lost
  if owned \"$dir/client\" \"$id\"; then
    kill $(cat \"$dir/client\") 2>/dev/null
    sleep 1
  fi
  # The last message of an Emacs that was killed may be incomplete
  [ $mode = join ] && [ -n \"$(tail -c 1 \"$dir/in\")\" ] && echo >> \"$dir/in\"
  errors=0
fi
[ $mode = start ] && echo \"$owner\" > \"$dir/owner\"
# Either this sees that another client took over, or that one sees this
trap 'stopped=t' TERM
stopped=
echo $$ > \"$dir/client\"
if [ $mode != start ] && [ -s \"$dir/owner\" ] &&
     [ \"$(cat \"$dir/owner\")\" != \"$owner\" ]; then
  echo taken
  exit
fi

echo $(($(wc -c < \"$dir/in\")))
if ! read -r count; then
  # Emacs gave up on an agent it knows nothing about
  [ $mode = start ] && sleep 1 && stop \"$dir\"
  exit
fi
[ -z \"$stopped\" ] || exit
line=$(awk -v count=\"$count\" \
  '/^[{]/ && n++ == count { exit } { last = NR } END { print last + 1 }' \
  \"$dir/out\")
exec 3<&0
tail -n \"+$line\" -f \"$dir/out\" &
out=$!
tail -n $errors -f \"$dir/err\" >&2 &
err=$!
cat <&3 >> \"$dir/in\" &
in=$!
echo $$ $in $out $err > \"$dir/client\"
# Not before, when it could miss one that has just been started.  With
# -9, as one that has not yet replaced the shell would trap TERM.
trap 'exec 2>/dev/null; kill -9 $in $out $err; exit' TERM
[ -z \"$stopped\" ] || { exec 2>/dev/null; kill -9 $in $out $err; exit; }
wait $in
exec 2>/dev/null
kill -9 $out $err
rm -f \"$dir/client\"
[ \"$(tail -n 1 \"$dir/in\")\" = \"$quit\" ] && stop \"$dir\"
"
  "Shell script for the agents on a host.
Its arguments are a mode, the ID of an agent, the ID of the session
to be opened, a string identifying the connection and the command of the
agent.  The mode is one of:

start   Start the agent and connect to it.
attach  Connect to the agent again, after losing the connection.
join    Connect to an agent started by another connection.
list    Write what is known about each running agent.
log     Write the number of messages from the agent, and all messages
        to and from it but its session updates.

Those that connect write the size of the input the agent has been
sent, \"gone\" or \"taken\", and read how many messages of output to
skip.")


;;; Connection

(defclass acpe-nohup-connection (acpe-connection)
  ((id
    :accessor acpe-nohup--id :initform nil
    :documentation "Name of the directory of the agent on the host.")
   (sent
    :accessor acpe-nohup--sent :initform nil
    :documentation "Unibyte strings sent to the agent, latest first.")
   (sent-size
    :accessor acpe-nohup--sent-size :initform 0
    :documentation "Number of bytes sent to the agent.")
   (received
    :accessor acpe-nohup--received :initform 0
    :documentation "Number of messages received from the agent.")
   (closing
    :accessor acpe-nohup--closing :initform nil
    :documentation "Non-nil if the process is not to be replaced.")
   (owner
    :accessor acpe-nohup--owner
    :initform nil
    :documentation "String telling this connection from others.")
   (joined
    :accessor acpe-nohup--joined :initform nil
    :documentation "Messages to and from an agent that is being joined.
A plist with the keys :in and :out.")
   (retry
    :accessor acpe-nohup--retry :initform nil
    :documentation "Timer or process of the next attempt to reconnect."))
  :documentation "ACP connection to an agent that outlives its process.")

;;;###autoload
(progn
  (defun acpe-nohup-class (directory)
    "Return the class of connections that outlive ssh if DIRECTORY is remote.
For `acpe-connection-class-functions'."
    ;; Local sessions do not load this file
    (when (file-remote-p directory)
      (require 'acpe-nohup)
      'acpe-nohup-connection)))

(defun acpe-nohup--attached-p (conn)
  "Return non-nil if CONN has a live process."
  (process-live-p (jsonrpc--process conn)))

(defun acpe-nohup--discard (proc)
  "Delete PROC, which did not become the process of a connection."
  (let ((buffer (process-buffer proc)))
    (delete-process proc)
    (when (buffer-live-p buffer)
      (kill-buffer buffer))))

(cl-defmethod acpe--make-process ((conn acpe-nohup-connection) command
                                  &optional stderr)
  "Connect to the agent of CONN, starting it with COMMAND if non-nil.
If the session to open has a running agent, join that instead of
starting another.  STDERR is as in the default method.  The answer of
the script is in the process property `acpe-nohup-answer', a string that
is the size of the input the agent has if connected."
  (let* ((session (acpe--session-id conn))
         (running (and command session
                       (acpe-nohup--find (acpe--working-directory conn)
                                         session)))
         (mode (cond (running "join") (command "start") (t "attach"))))
    (when (and running (plist-get running :attached)
               (not (yes-or-no-p "Session is open in another Emacs, or \
was a moment ago.  Take it over? ")))
      (user-error "Session is open in another Emacs"))
    (when command
      (setf (acpe-nohup--owner conn) (format "%06x" (random #x1000000))
            (acpe-nohup--id conn)
            (or (plist-get running :agent)
                (format "%s-%s" (format-time-string "%Y%m%d%H%M%S")
                        (acpe-nohup--owner conn)))))
    (let ((proc (cl-call-next-method
                 conn `("sh" "-c" ,acpe-nohup--script "acpe-nohup" ,mode
                        ,(acpe-nohup--id conn) ,(or session "")
                        ,(acpe-nohup--owner conn)
                        ,@(unless running command))
                 stderr))
          (regexp "acpe-ready\n\\([0-9]+\\|gone\\|taken\\)\n"))
      (process-put proc 'acpe-command command)
      (with-timeout (jsonrpc-default-request-timeout)
        (while (and (not (string-match
                          regexp (or (process-get proc 'acpe-output) "")))
                    (or (accept-process-output proc 0.1)
                        (process-live-p proc)))))
      (let ((output (or (process-get proc 'acpe-output) "")))
        (unless (string-match regexp output)
          (acpe-nohup--discard proc)
          (error "No answer from host: %s" (string-trim output)))
        (process-put proc 'acpe-nohup-answer (match-string 1 output)))
      (when running
        (condition-case err
            (acpe-nohup--read-log conn proc)
          ((error quit)
           (acpe-nohup--discard proc)
           (signal (car err) (cdr err)))))
      proc)))

(cl-defmethod initialize-instance :after ((conn acpe-nohup-connection) _slots)
  "Start the output of the agent of CONN."
  (acpe-nohup--continue conn))

(defun acpe-nohup--continue (conn)
  "Continue on the process of CONN where the last one left off."
  (let ((proc (jsonrpc--process conn)))
    (set-process-filter proc #'acpe--process-filter)
    (set-process-sentinel proc #'acpe-nohup--sentinel)
    (process-send-string proc (format "%d\n" (acpe-nohup--received conn)))
    ;; Send what the host did not get
    (let ((missing (- (acpe-nohup--sent-size conn)
                      (string-to-number
                       (process-get proc 'acpe-nohup-answer))))
          (strings nil)
          (size 0))
      (cl-loop for string in (acpe-nohup--sent conn)
               while (< size missing)
               do (push string strings)
               (cl-incf size (length string)))
      ;; The host has the rest
      (setf (acpe-nohup--sent conn)
            (when strings (list (apply #'concat strings))))
      (when strings
        (process-send-string
         proc (substring (apply #'concat strings) (- size missing)))))))

(cl-defmethod acpe--line-received ((conn acpe-nohup-connection) line)
  "Count LINE from CONN if it is a message, as the host does.
Also if it cannot be parsed, but not what ssh writes when it loses the
connection, which may follow the start of a message."
  (when (and (string-prefix-p "{" line)
             (string-suffix-p "}" (string-trim-right line)))
    (cl-incf (acpe-nohup--received conn))))

(cl-defmethod acpe--send-string ((conn acpe-nohup-connection) string)
  "Send STRING to the agent of CONN, once connected."
  (let ((string (if (multibyte-string-p string)
                    (encode-coding-string string 'utf-8-unix)
                  string)))
    (push string (acpe-nohup--sent conn))
    (cl-incf (acpe-nohup--sent-size conn) (length string))
    (if (acpe-nohup--attached-p conn)
        ;; If the process dies now, the next one is sent STRING
        (ignore-errors (process-send-string (jsonrpc--process conn) string))
      (message "[acpe] Not connected to %s, sending later"
               (file-remote-p (acpe--working-directory conn))))))

(cl-defmethod jsonrpc-running-p ((conn acpe-nohup-connection))
  "Return non-nil unless CONN is closed, also while it reconnects."
  (not (process-get (jsonrpc--process conn)
                    'jsonrpc-sentinel-cleanup-started)))


;;; Running agents

(defun acpe-nohup--call (directory mode &optional id)
  "Return the lines `acpe-nohup--script' writes on the host of DIRECTORY.
MODE and ID are its arguments."
  (with-temp-buffer
    (setq default-directory (concat (file-remote-p directory) "/"))
    (let ((coding-system-for-read 'utf-8-unix))
      (process-file "sh" nil t nil "-c" acpe-nohup--script "acpe-nohup"
                    mode (or id "") "" ""))
    (split-string (buffer-string) "\n" t)))

(defun acpe-nohup--parse (line &optional object-type)
  "Return the message on LINE, or nil if it is not JSON.
OBJECT-TYPE is as in `json-parse-string', by default `plist'."
  (ignore-errors
    (json-parse-string line :object-type (or object-type 'plist)
                       :null-object nil :false-object :json-false)))

(defun acpe-nohup--list (directory)
  "Return records of the sessions of running agents on the host of DIRECTORY.
See `acpe-running-session-functions'.  They also have the ID of the
:agent, and :attached if an Emacs is connected to it."
  (let ((remote (substring-no-properties (file-remote-p directory)))
        records record command)
    (cl-flet ((finish ()
                (when (plist-get record :sessionId)
                  (push (append record
                                (when command
                                  (list :command (reverse command)
                                        :agentName (car (last command)))))
                        records))
                (setq record nil command nil)))
      (dolist (line (acpe-nohup--call directory "list"))
        (pcase line
          ((rx bos "agent " (let id (+ (not " "))) " " (let client (* any)))
           (finish)
           (setq record (list :running t :agent id
                              :attached (not (string-empty-p client)))))
          ((rx bos "time " (let time (+ digit)))
           (setq record (plist-put record :updatedAt
                                   (string-to-number time))))
          ((rx bos "command " (let arg (* any)))
           (push arg command))
          ((rx bos (or "in " "out ") (let json (* any)))
           (let* ((message (acpe-nohup--parse json))
                  (params (plist-get message :params)))
             (when-let* ((cwd (plist-get params :cwd)))
               (setq record (plist-put record :workingDirectory
                                       (concat remote cwd))))
             ;; A fork has another ID than the session it is of
             (when-let* (((not (equal (plist-get message :method)
                                      "session/fork")))
                         ((not (plist-get record :sessionId)))
                         (id (or (plist-get params :sessionId)
                                 (map-nested-elt message
                                                 '(:result :sessionId)))))
               (setq record (plist-put record :sessionId id)))
             (when-let* ((title (map-nested-elt params '(:update :title))))
               (setq record (plist-put record :firstPrompt title)))
             (when-let* ((prompt (plist-get params :prompt))
                         (text (mapconcat (lambda (block)
                                            (or (plist-get block :text) ""))
                                          prompt)))
               (setq record (plist-put record :lastPrompt text)))))))
      (finish))
    records))

(defvar acpe-nohup--running nil
  "Alist of hosts, as remote prefixes, to `acpe-nohup--list' of them.")

(defun acpe-nohup--refresh (directory)
  "Return `acpe-nohup--list' of DIRECTORY and remember it.
Leave out sessions of this Emacs."
  (setf (alist-get (file-remote-p directory) acpe-nohup--running
                   nil t #'equal)
        (cl-remove-if (lambda (record)
                        (cl-find (plist-get record :sessionId)
                                 acpe--connections
                                 :key #'acpe--session-id :test #'equal))
                      (acpe-nohup--list directory))))

(defun acpe-nohup--find (directory session)
  "Return the record of SESSION if its agent runs on the host of DIRECTORY."
  (cl-find session (acpe-nohup--refresh directory)
           :key (lambda (record) (plist-get record :sessionId))
           :test #'equal))

;;;###autoload
(defun acpe-nohup-sessions (refresh)
  "Return the sessions of agents running on remote hosts.
Look for them on hosts with an open TRAMP connection if REFRESH is
non-nil.  For `acpe-running-session-functions'."
  (when (and refresh (featurep 'tramp))
    (dolist (vec (tramp-list-connections))
      (let ((directory (tramp-make-tramp-file-name vec "/")))
        (when (and (tramp-sh-file-name-handler-p vec)
                   (file-remote-p directory nil t))
          (with-demoted-errors "[acpe] Could not list agents: %S"
            (acpe-nohup--refresh directory))))))
  (cl-loop with live = (mapcar #'acpe--session-id acpe--connections)
           for (_ . records) in acpe-nohup--running
           append (cl-remove-if (lambda (record)
                                  (member (plist-get record :sessionId) live))
                                records)))

(defvar acpe-nohup--using-tramp nil
  "Non-nil while a timer uses TRAMP, which waits and so runs others.")

(defun acpe-nohup--idle-p ()
  "Return non-nil if a timer can use TRAMP.
It cannot in the middle of a command or of another timer using it."
  (and (current-idle-time) (not acpe-nohup--using-tramp)))

(defun acpe-nohup--discover (directory)
  "Tell about agents left running on the host of DIRECTORY.
Look once for each TRAMP connection."
  (if (acpe-nohup--idle-p)
      (let ((acpe-nohup--using-tramp t))
        (acpe-nohup--discover-1 directory))
    (acpe--run-at-time 1 #'acpe-nohup--discover directory)))

(defun acpe-nohup--discover-1 (directory)
  "Do the work of `acpe-nohup--discover' for DIRECTORY."
  (with-demoted-errors "[acpe] Could not look for agents: %S"
    (when-let* (((file-remote-p directory nil t))
                (vec (tramp-dissect-file-name directory))
                ((tramp-sh-file-name-handler-p vec))
                (proc (tramp-get-connection-process vec))
                ((not (process-get proc 'acpe-nohup-discovered))))
      (process-put proc 'acpe-nohup-discovered t)
      (when-let* ((left (cl-count-if-not
                         (lambda (record) (plist-get record :attached))
                         (acpe-nohup--refresh directory)))
                  ((> left 0)))
        (message "[acpe] %d agent%s still running on %s, see %s"
                 left (if (= left 1) "" "s")
                 (file-remote-p directory 'host)
                 (substitute-command-keys "\\[acpe-list]"))))))

;;;###autoload
(progn
  (defun acpe-nohup-discover ()
    "Look for running agents on the host of the current directory.
For `find-file-hook' and `dired-mode-hook'."
    (when (file-remote-p default-directory)
      ;; Later, not to slow down opening the file
      (run-with-idle-timer 1 nil 'acpe-nohup--discover default-directory)))
  (autoload 'acpe-nohup--discover "acpe-nohup")
  (add-hook 'find-file-hook #'acpe-nohup-discover)
  (add-hook 'dired-mode-hook #'acpe-nohup-discover))


;;; Join

(defun acpe-nohup--read-log (conn proc)
  "Prepare CONN to continue where the last connection to its agent was.
PROC is the process connected to the agent."
  (let ((lines (acpe-nohup--call (acpe--working-directory conn) "log"
                                 (acpe-nohup--id conn)))
        in out)
    (setf (acpe-nohup--received conn) (string-to-number (pop lines))
          (acpe-nohup--sent-size conn)
          (string-to-number (process-get proc 'acpe-nohup-answer)))
    (dolist (line lines)
      (if (string-prefix-p "in " line)
          (push (substring line 3) in)
        (when-let* ((message (acpe-nohup--parse (substring line 4))))
          (push (plist-put message :jsonrpc-json (substring line 4)) out))))
    (setq in (nreverse in))
    ;; The replies to requests of the last connection may still come
    (setf (jsonrpc--next-request-id conn)
          (cl-loop for line in in
                   for id = (plist-get (acpe-nohup--parse line) :id)
                   maximize (if (integerp id) id 0))
          (acpe-nohup--joined conn) (list :in in :out (nreverse out)))))

(defun acpe-nohup--unanswered (requests messages)
  "Return the REQUESTS without a reply in MESSAGES."
  (let ((replied (cl-loop for message in messages
                          ;; Replies to permission requests have a :method
                          when (or (plist-member message :result)
                                   (plist-member message :error))
                          collect (plist-get message :id))))
    (cl-remove-if (lambda (message)
                    (or (not (plist-get message :method))
                        (not (plist-get message :id))
                        (member (plist-get message :id) replied)))
                  requests)))

(defun acpe-nohup--initialized (log)
  "Return the last answer to initialize in LOG."
  (let ((ids (cl-loop for line in (plist-get log :in)
                      when (string-search "\"method\":\"initialize\"" line)
                      collect (plist-get (acpe-nohup--parse line) :id)))
        result)
    (dolist (message (plist-get log :out))
      (when (and (member (plist-get message :id) ids)
                 (plist-get message :result))
        (setq result (plist-get message :result))))
    (or result (error "The agent has not been initialized"))))

(defun acpe-nohup--opened-params (log)
  "Return the params the session was last opened with in LOG.
Without those that say which session and what to replay."
  (cl-loop with params
           for line in (plist-get log :in)
           ;; Only hash tables tell {} from null
           for message = (and (string-match-p
                               "\"method\":\"session/\\(new\\|load\\|resume\\|fork\\)\""
                               line)
                              (acpe-nohup--parse line 'hash-table))
           when message do (setq params (gethash "params" message))
           finally return
           (cl-loop for key being the hash-keys of params using (hash-values value)
                    unless (member key '("sessionId" "replayFrom"))
                    append (list (intern (concat ":" key)) value))))

(cl-defmethod acpe--request :around ((conn acpe-nohup-connection) method params
                                     &optional _callback)
  "Open the session of CONN in an agent that is being joined.
Answer initialize from the log.  Open the session with the PARAMS it was
opened with before, as others make the agent start it over."
  (let ((log (acpe-nohup--joined conn)))
    (cond
     ((and log (eq method 'initialize))
      (acpe-nohup--initialized log))
     ((and log (memq method '(session/load session/resume)))
      (prog1 (cl-call-next-method
              conn method
              (append (list :sessionId (plist-get params :sessionId))
                      (when-let* ((from (plist-get params :replayFrom)))
                        (list :replayFrom from))
                      (acpe-nohup--opened-params log)))
        (setf (acpe-nohup--joined conn) nil)
        ;; It is no longer one without this Emacs
        (dolist (host acpe-nohup--running)
          (setcdr host (cl-remove (acpe--session-id conn) (cdr host)
                                  :key (lambda (record)
                                         (plist-get record :sessionId))
                                  :test #'equal)))
        ;; What the agent waits for, once the history is shown
        (dolist (message (acpe-nohup--unanswered
                          (plist-get log :out)
                          (mapcar #'acpe-nohup--parse (plist-get log :in))))
          (run-at-time 0 nil #'jsonrpc-connection-receive conn message))))
     (t (cl-call-next-method)))))


;;; Shutdown

(defun acpe-nohup--stop (conn)
  "Ask the host of CONN to stop the agent once the process is gone.
Leave an agent running that could not be joined."
  (setf (acpe-nohup--closing conn) t)
  (when (and (acpe-nohup--attached-p conn)
             (not (acpe-nohup--joined conn)))
    (ignore-errors
      (process-send-string (jsonrpc--process conn)
                           (concat acpe-nohup--quit "\n")))))

(defun acpe-nohup--close (conn)
  "Close CONN, which has no live process."
  (acpe-nohup--cancel-retry conn)
  (setf (acpe-nohup--closing conn) t)
  (acpe-nohup--set-offline conn nil)
  (jsonrpc--process-sentinel (jsonrpc--process conn) "closed\n"))

(cl-defmethod jsonrpc-shutdown ((conn acpe-nohup-connection) &rest _)
  "Stop the agent of CONN."
  (when (jsonrpc-running-p conn)
    (if (acpe-nohup--attached-p conn)
        (progn
          (unless (acpe-nohup--closing conn)
            (acpe-nohup--stop conn)
            ;; Let ssh read it before it is killed
            (sleep-for 0.3))
          (delete-process (jsonrpc--process conn)))
      (acpe-nohup--close conn)))
  (cl-call-next-method))

(cl-defmethod acpe-handle-notification
  ((conn acpe-nohup-connection) (_method (eql acpe/exit)) &key status)
  "Close CONN, as its agent exited with STATUS."
  (let ((proc (jsonrpc--process conn)))
    (process-put proc 'acpe-exit-status status)
    (acpe-nohup--stop conn)
    ;; Leave time for stderr, which has a connection of its own
    (acpe--run-at-time 0.5 #'delete-process proc)))

(defun acpe-nohup--kill-emacs ()
  "Stop the agents of all connections."
  (when-let* ((conns (cl-remove-if-not
                      (lambda (conn)
                        (and (cl-typep conn 'acpe-nohup-connection)
                             (acpe-nohup--attached-p conn)))
                      acpe--connections)))
    (mapc #'acpe-nohup--stop conns)
    ;; Let ssh read it before it is killed
    (sleep-for 0.3)))

(add-hook 'kill-emacs-hook #'acpe-nohup--kill-emacs)


;;; Reconnect

(defun acpe-nohup--set-offline (conn offline)
  "Show in the header line of CONN whether it is OFFLINE."
  (setf (acpe-info conn)
        (append (when offline
                  (list :offline (propertize "offline" 'face 'error)))
                (cl-loop for (key value) on (acpe-info conn) by #'cddr
                         unless (eq key :offline)
                         append (list key value))))
  (acpe--prompt-update-mode-line conn))

(defun acpe-nohup--sentinel (proc change)
  "Reconnect the connection of PROC if PROC was lost.
CHANGE is as in `set-process-sentinel'."
  (let ((conn (process-get proc 'jsonrpc-connection)))
    (cond ((process-live-p proc))
          ((acpe-nohup--closing conn)
           (jsonrpc--process-sentinel proc change))
          (t
           (message "[acpe] Lost connection to %s, reconnecting"
                    (file-remote-p (acpe--working-directory conn)))
           (acpe-nohup--set-offline conn t)
           (acpe-nohup--schedule conn 1)))))

(defun acpe-nohup--cancel-retry (conn)
  "Cancel the next attempt to reconnect CONN."
  (pcase (acpe-nohup--retry conn)
    ((and (pred timerp) timer) (cancel-timer timer))
    ((and (pred processp) proc)
     (set-process-sentinel proc #'ignore)
     (delete-process proc)))
  (setf (acpe-nohup--retry conn) nil))

(defun acpe-nohup--schedule (conn &optional delay)
  "Try to reconnect CONN in DELAY or `acpe-nohup-retry-delay' seconds."
  (acpe-nohup--cancel-retry conn)
  (setf (acpe-nohup--retry conn)
        (acpe--run-at-time (or delay acpe-nohup-retry-delay)
                           #'acpe-nohup--try conn)))

(defun acpe-nohup--ssh-command (directory)
  "Return a command that tells if the host of DIRECTORY can be reached.
Return nil if it is not reached by ssh.  With multiple hops that is
the first host."
  (let ((vec (car (tramp-compute-multi-hops
                   (tramp-dissect-file-name directory)))))
    (when (equal (tramp-get-method-parameter vec 'tramp-login-program) "ssh")
      `("ssh" "-o" "BatchMode=yes" "-o" "ConnectTimeout=10"
        "-o" "ControlMaster=no" "-o" "ControlPath=none"
        ,@(when-let* ((user (tramp-file-name-user vec))) (list "-l" user))
        ,@(when-let* ((port (tramp-file-name-port vec)))
            (list "-p" (format "%s" port)))
        ,(tramp-file-name-host vec) "exit"))))

(defun acpe-nohup--try (conn)
  "Reconnect CONN if its host can be reached.
TRAMP blocks Emacs while it connects, so ask ssh in the background
first."
  (let ((default-directory temporary-file-directory)
        (command (acpe-nohup--ssh-command (acpe--working-directory conn))))
    (if (not command)
        (acpe-nohup--try-attach conn)
      (setf (acpe-nohup--retry conn)
            (make-process
             :name "acpe-nohup-probe"
             :command command
             :buffer (generate-new-buffer " *acpe-nohup-probe*")
             :connection-type 'pipe
             :noquery t
             :sentinel
             (lambda (proc _change)
               (unless (process-live-p proc)
                 (let ((output (with-current-buffer (process-buffer proc)
                                 (buffer-string))))
                   (kill-buffer (process-buffer proc))
                   (cond ((/= (process-exit-status proc) 255)
                          (acpe-nohup--try-attach conn))
                         ;; Do not ask for passwords out of the blue
                         ((string-search "Permission denied" output)
                          (setf (acpe-nohup--retry conn) nil)
                          (message "[acpe] %s needs a password, use %s"
                                   (file-remote-p
                                    (acpe--working-directory conn))
                                   (substitute-command-keys
                                    "\\[acpe-nohup-reconnect]")))
                         (t (acpe-nohup--schedule conn)))))))))))

(defun acpe-nohup--try-attach (conn)
  "Attach CONN to its agent, or try again later."
  (cond
   ;; By an attempt that could not be canceled while TRAMP waited
   ((or (acpe-nohup--attached-p conn) (not (jsonrpc-running-p conn))))
   ((not (acpe-nohup--idle-p))
    (acpe-nohup--cancel-retry conn)
    (setf (acpe-nohup--retry conn)
          (acpe--run-at-time 1 #'acpe-nohup--try-attach conn)))
   (t
    (condition-case err
        (let ((acpe-nohup--using-tramp t))
          (acpe-nohup--attach conn))
      ((error quit)
       (message "[acpe] Could not reconnect: %s" (error-message-string err))
       (when (jsonrpc-running-p conn)
         (acpe-nohup--schedule conn)))))))

(defun acpe-nohup--attach (conn)
  "Attach CONN, which has lost its process, to its agent."
  (acpe-nohup--cancel-retry conn)
  (let* ((old (jsonrpc--process conn))
         (stderr (jsonrpc-stderr-buffer conn))
         (directory (acpe--working-directory conn)))
    ;; TRAMP's own connection is most likely lost too, and would block
    (tramp-cleanup-connection (tramp-dissect-file-name directory) t t t)
    (when-let* (((buffer-live-p stderr))
                (proc (get-buffer-process stderr)))
      (delete-process proc))
    (let ((proc (acpe--make-process conn nil stderr)))
      (if-let* ((reason (pcase (process-get proc 'acpe-nohup-answer)
                          ("gone" "The agent is gone from its host.")
                          ("taken" "Another Emacs took over the session."))))
          (progn
            (acpe-nohup--discard proc)
            (acpe--prompt-insert
             conn (propertize (format "\n%s\n" reason)
                              'font-lock-face 'error))
            (acpe-nohup--close conn))
        (process-put proc 'acpe-command (process-get old 'acpe-command))
        (process-put proc 'jsonrpc-connection conn)
        (process-put proc 'jsonrpc-stderr stderr)
        (set-process-coding-system proc 'binary 'binary)
        ;; An incomplete line in the old buffer is received again
        (when (buffer-live-p (process-buffer old))
          (kill-buffer (process-buffer old)))
        (with-current-buffer (process-buffer proc)
          (set-buffer-multibyte nil)
          (buffer-disable-undo)
          (let ((inhibit-read-only t))
            (erase-buffer))
          (set-marker (process-mark proc) (point-min))
          (setq buffer-read-only t))
        (setf (jsonrpc--process conn) proc)
        (acpe-nohup--continue conn)
        (acpe-nohup--set-offline conn nil)
        (message "[acpe] Reconnected to %s" (file-remote-p directory))))))

;;;###autoload
(defun acpe-nohup-reconnect (conn)
  "Reconnect CONN to its agent on a remote host now.
Lost connections are reconnected on their own, unless that takes a
password."
  (interactive (list (acpe--live-connection)))
  (unless (cl-typep conn 'acpe-nohup-connection)
    (user-error "Not connected to a remote host"))
  (if (acpe-nohup--attached-p conn)
      ;; Lost, but not noticed yet
      (delete-process (jsonrpc--process conn))
    (condition-case err
        (acpe-nohup--attach conn)
      ((error quit)
       (when (jsonrpc-running-p conn)
         (acpe-nohup--schedule conn))
       (signal (car err) (cdr err))))))

(provide 'acpe-nohup)

;;; acpe-nohup.el ends here
