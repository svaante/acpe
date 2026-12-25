;;; acpe-schedule.el --- Send acpe prompts on a schedule -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Daniel Pettersson <daniel@dpettersson.net>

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

;; M-x acpe-schedule sends a prompt later, once or every so often, to
;; the current session or to a new session in the current project.
;; M-x acpe-unschedule cancels it.  Agents schedule prompts through
;; emacsclient with `acpe/schedule'.
;;
;; Schedules are kept in `acpe-schedule-file' and run by
;; `acpe-schedule-mode', which scheduling turns on.  Turn it on in
;; your init file to keep running them after a restart; a run missed
;; while Emacs was not running is done when the mode is turned on.
;; A run is put off a minute at a time while its session is busy.

;;; Code:

(require 'acpe)

(defcustom acpe-schedule-file
  (locate-user-emacs-file "acpe-schedules.eld")
  "File where `acpe-schedule' keeps scheduled prompts."
  :type 'file
  :group 'acpe)

(defvar acpe--schedules nil
  "Scheduled prompts, a list of plists.
Keys are :id, :prompt, :next, the time of the next run in seconds
since the epoch, :repeat, seconds between runs or nil, and either
:session, a session ID, or :directory and :command to start a new
session with for each run.")

(defvar acpe--schedule-timers (make-hash-table :test #'equal)
  "Timer of each schedule in `acpe--schedules', by ID.")

(defvar acpe--schedule-retry 60
  "Seconds to put off a run while its session is busy.")

(defvar acpe--schedule-history nil
  "History of prompts read by `acpe-schedule'.")

(defun acpe--schedule-read ()
  "Return the schedules stored in `acpe-schedule-file'."
  (when (file-exists-p acpe-schedule-file)
    (condition-case err
        (with-temp-buffer
          (insert-file-contents acpe-schedule-file)
          (read (current-buffer)))
      (error
       (message "[acpe] Could not read schedules %s: %s"
                acpe-schedule-file (error-message-string err))
       nil))))

(defun acpe--schedule-write ()
  "Write `acpe--schedules' to `acpe-schedule-file'."
  (make-directory (file-name-directory acpe-schedule-file) t)
  (with-temp-file acpe-schedule-file
    (let ((print-length nil)
          (print-level nil))
      (prin1 acpe--schedules (current-buffer))
      (insert "\n"))))

(defun acpe--schedule-get (id)
  "Return the schedule with ID, or nil."
  (cl-find id acpe--schedules
           :key (lambda (job) (plist-get job :id)) :test #'equal))

(defun acpe--schedule-arm (job &optional delay)
  "Set the timer of JOB for its next run, or in DELAY seconds."
  (let ((id (plist-get job :id)))
    (when-let* ((timer (gethash id acpe--schedule-timers)))
      (cancel-timer timer))
    (puthash id (run-at-time (or delay
                                 (max 0 (- (plist-get job :next) (float-time))))
                             nil #'acpe--schedule-run id)
             acpe--schedule-timers)))

(defun acpe--schedule-remove (id)
  "Remove the schedule with ID and cancel its timer."
  (when-let* ((timer (gethash id acpe--schedule-timers)))
    (cancel-timer timer)
    (remhash id acpe--schedule-timers))
  (setq acpe--schedules (cl-remove id acpe--schedules
                                   :key (lambda (job) (plist-get job :id))
                                   :test #'equal))
  (acpe--schedule-write))

(defun acpe--schedule-advance (job)
  "Move JOB to its first run after now, or remove it if it does not repeat."
  (if-let* ((repeat (plist-get job :repeat)))
      (let ((next (plist-get job :next))
            (now (float-time)))
        (when (<= next now)
          (setq next (+ next (* repeat (1+ (floor (- now next) repeat))))))
        (plist-put job :next next)
        (acpe--schedule-write)
        (acpe--schedule-arm job))
    (acpe--schedule-remove (plist-get job :id))))

(defun acpe--schedule-buffer (job)
  "Return the session buffer for JOB's prompt, or nil if it is busy.
Load JOB's session, or start a new one, without displaying it."
  (let ((display-buffer-overriding-action
         '(display-buffer-no-window (allow-no-window . t))))
    (if-let* ((session (plist-get job :session)))
        (let ((conn (cl-find session acpe--connections
                             :key #'acpe--session-id :test #'equal)))
          (cond ((null conn) (acpe--session-visit session))
                ((zerop (jsonrpc-continuation-count conn))
                 (acpe--output-buffer conn))))
      (let ((default-directory (plist-get job :directory))
            (acpe-command (or (plist-get job :command) acpe-command)))
        (acpe nil t)))))

(defun acpe--schedule-send (buffer prompt)
  "Send PROMPT to session BUFFER as if typed, keeping any draft."
  (with-current-buffer buffer
    (let ((draft (delete-and-extract-region
                  (process-mark (get-buffer-process buffer)) (point-max))))
      (goto-char (point-max))
      (insert acpe--delivered-prefix "Scheduled: " prompt)
      (comint-send-input)
      (goto-char (point-max))
      (insert draft))))

(defun acpe--schedule-run (id)
  "Send the prompt of the schedule with ID.
While its session is busy, try again in `acpe--schedule-retry' seconds."
  (when-let* ((job (acpe--schedule-get id)))
    (if (condition-case err
            (when-let* ((buffer (save-current-buffer
                                  (acpe--schedule-buffer job))))
              (acpe--schedule-send buffer (plist-get job :prompt))
              (message "[acpe] Sent scheduled prompt to %s"
                       (buffer-name buffer))
              t)
          (error
           (message "[acpe] Scheduled prompt %s failed: %s"
                    id (error-message-string err))
           t))
        (acpe--schedule-advance job)
      (acpe--schedule-arm job acpe--schedule-retry))))

;;;###autoload
(define-minor-mode acpe-schedule-mode
  "Send the prompts scheduled with `acpe-schedule'.
Scheduling turns this on.  Turn it on in your init file to keep
running schedules after a restart; runs missed while Emacs was not
running are done when it is turned on."
  :global t
  :group 'acpe
  (maphash (lambda (_id timer) (cancel-timer timer)) acpe--schedule-timers)
  (clrhash acpe--schedule-timers)
  (setq acpe--schedules (and acpe-schedule-mode (acpe--schedule-read)))
  (mapc #'acpe--schedule-arm acpe--schedules))

(defun acpe--schedule-list ()
  "Return `acpe--schedules', turning on `acpe-schedule-mode' if needed."
  (unless acpe-schedule-mode
    (acpe-schedule-mode))
  acpe--schedules)

(defun acpe--schedule-target (target)
  "Return the plist keys for sending prompts to TARGET.
TARGET is a connection, a connection name, a session ID, or a
directory to start a new session in for each run."
  (cond ((cl-typep target 'acpe-connection)
         (list :session (or (acpe--session-id target)
                            (user-error "No active session"))))
        ((when-let* ((conn (cl-find target acpe--connections
                                    :key #'jsonrpc-name :test #'equal)))
           (acpe--schedule-target conn)))
        ((or (cl-find target acpe--connections
                      :key #'acpe--session-id :test #'equal)
             (cl-find target (acpe--session-store-read)
                      :key (lambda (record) (plist-get record :sessionId))
                      :test #'equal))
         (list :session target))
        ((file-directory-p target)
         (list :directory (file-name-as-directory (expand-file-name target))
               :command acpe-command))
        (t (user-error "No session or directory %s" target))))

(defun acpe--schedule-time (time)
  "Return TIME, as `run-at-time' takes it, in seconds since the epoch.
A time of day that has passed is taken as tomorrow."
  (let* ((timer (run-at-time time nil #'ignore))
         (next (float-time (timer--time timer))))
    (cancel-timer timer)
    (if (< next (float-time)) (+ next (* 24 60 60)) next)))

(defun acpe--schedule-add (target time prompt repeat)
  "Schedule PROMPT for TARGET at TIME, every REPEAT, and return its ID.
See `acpe-schedule'."
  (let ((repeat (cond ((null repeat) nil)
                      ((numberp repeat) repeat)
                      ((timer-duration repeat))
                      (t (user-error "Invalid repeat interval %s" repeat))))
        (job (acpe--schedule-target target))
        (next (acpe--schedule-time time)))
    (acpe--schedule-list)
    (let ((id (cl-loop for id = (format "%04x" (random #x10000))
                       unless (acpe--schedule-get id) return id)))
      (setq job `( :id ,id :prompt ,prompt :next ,next :repeat ,repeat
                   ,@job))
      (setq acpe--schedules (append acpe--schedules (list job)))
      (acpe--schedule-write)
      (acpe--schedule-arm job)
      id)))

(defun acpe--schedule-describe (job)
  "Return a one-line description of JOB."
  (format "%s %s%s %s: %s"
          (plist-get job :id)
          (format-time-string "%F %R" (plist-get job :next))
          (if-let* ((repeat (plist-get job :repeat)))
              (format " every %s" (format-seconds "%Y %D %H %M%z%x" repeat))
            "")
          (or (plist-get job :directory)
              (when-let* ((conn (cl-find (plist-get job :session)
                                         acpe--connections
                                         :key #'acpe--session-id
                                         :test #'equal)))
                (buffer-name (acpe--output-buffer conn)))
              (plist-get job :session))
          (car (split-string (plist-get job :prompt) "\n"))))

;;;###autoload
(defun acpe-schedule (target time prompt &optional repeat)
  "Send PROMPT to TARGET at TIME, and every REPEAT after that.
TARGET is a connection, a session ID, or a directory to start a new
session in for each run.  TIME is a time of day like \"09:00\", which
is tomorrow if it has passed, or anything else `run-at-time' takes,
like \"20 min\".  REPEAT is nil for once, seconds, or a string like
\"1 day\", see `timer-duration'.

Interactively, TARGET is the current session, or with
\\[universal-argument] or outside a session, a new session in the
current project."
  (interactive
   (list (if (and acpe--connection (not current-prefix-arg))
             acpe--connection
           (acpe--project-dir))
         (read-string "Send at (\"09:00\", \"20 min\"): ")
         (read-string "Prompt: " nil 'acpe--schedule-history)
         (let ((repeat (read-string "Repeat every (\"1 day\", empty for once): ")))
           (unless (string-empty-p repeat) repeat))))
  (let ((id (acpe--schedule-add target time prompt repeat)))
    (when (called-interactively-p 'interactive)
      (message "Scheduled %s" (acpe--schedule-describe (acpe--schedule-get id))))
    id))

;;;###autoload
(defun acpe-unschedule (id)
  "Cancel the scheduled prompt with ID."
  (interactive
   (let ((jobs (mapcar (lambda (job)
                         (cons (acpe--schedule-describe job)
                               (plist-get job :id)))
                       (acpe--schedule-list))))
     (unless jobs
       (user-error "No scheduled prompts"))
     (list (cdr (assoc (completing-read "Unschedule: " jobs nil t) jobs)))))
  (unless (cl-find id (acpe--schedule-list)
                   :key (lambda (job) (plist-get job :id)) :test #'equal)
    (user-error "No scheduled prompt %s" id))
  (acpe--schedule-remove id))

;; Functions for agents, see `acpe-interop-system-prompt'.

;;;###autoload
(defun acpe/schedule (target time prompt &optional repeat)
  "Send PROMPT to TARGET at TIME, return the schedule's ID.
TARGET is a session's connection name or ID, such as your own, or a
directory to start a new session in for each run.  TIME is \"HH:MM\"
or relative, like \"20 min\".  REPEAT, like \"1 day\", sends it again
at that interval.  Prompts to a busy session wait until it is idle."
  (acpe--schedule-add target time prompt repeat))

;;;###autoload
(defun acpe/schedules ()
  "Return plists of scheduled prompts.
Each has :id, :prompt, :next, :repeat in seconds or nil, and either
:session, a session ID, or :directory."
  (mapcar (lambda (job)
            (list :id (plist-get job :id)
                  :prompt (plist-get job :prompt)
                  :next (format-time-string "%F %T" (plist-get job :next))
                  :repeat (plist-get job :repeat)
                  (if (plist-get job :session) :session :directory)
                  (or (plist-get job :session) (plist-get job :directory))))
          (acpe--schedule-list)))

;;;###autoload
(defun acpe/unschedule (id)
  "Cancel the scheduled prompt ID from `acpe/schedules'."
  (acpe-unschedule id)
  nil)

(provide 'acpe-schedule)
;;; acpe-schedule.el ends here
