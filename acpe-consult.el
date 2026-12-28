;;; acpe-consult.el --- Find acpe sessions with Consult  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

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

;; M-x acpe-consult-ripgrep searches the transcripts of acpe sessions,
;; live or stored, with rg as you type, like `consult-ripgrep', and
;; visits the session of the hit, loading it if needed.  There is one
;; hit per session, its first, grouped by session title, the most
;; recently used first.
;;
;; Transcripts are those Claude Code writes, one JSON object per line,
;; in files named after their session ID.  Only the text of prompts and
;; replies is searched.

;;; Code:

(require 'acpe)

(defcustom acpe-consult-transcript-directory "~/.claude/projects/"
  "Directory of agent transcripts searched by `acpe-consult-ripgrep'."
  :type 'directory
  :group 'acpe)

(declare-function consult--read "ext:consult")
(declare-function consult--buffer-preview "ext:consult")
(declare-function consult--process-collection "ext:consult")
(declare-function consult--async-transform "ext:consult")
(declare-function consult--lookup-member "ext:consult")
(declare-function consult--prefix-group "ext:consult")
(declare-function consult--compile-regexp "ext:consult")
(declare-function consult--async-pipeline "ext:consult")
(declare-function consult--async-highlight "ext:consult")
(declare-function consult--command-split "ext:consult")
(declare-function consult--highlight-regexps "ext:consult")

(defconst acpe-consult--ignored-flags
  '("-F" "--fixed-strings" "-S" "--smart-case" "-v" "--invert-match"
    "-x" "--line-regexp" "-w" "--word-regexp")
  "Flags to rg that `acpe-consult--ripgrep-builder' does not pass on.
They would apply to its pattern, not to the input.")

(defun acpe-consult--flags (flags)
  "Return FLAGS to rg without `acpe-consult--ignored-flags'.
Also without patterns, given by -e or --regexp, which would match
anywhere in a transcript."
  (let (kept)
    (while flags
      (let ((flag (pop flags)))
        (cond ((member flag '("-e" "--regexp")) (pop flags))
              ((member flag acpe-consult--ignored-flags))
              (t (push flag kept)))))
    (nreverse kept)))

(defvar acpe-consult--history nil
  "History of input to `acpe-consult-ripgrep'.")

(defun acpe-consult--ripgrep-builder (input)
  "Return the rg command line finding INPUT in transcript text.
As in `consult-ripgrep', INPUT is regexps, optionally followed by
\" -- \" and rg flags, and the value is a pair of the command line and
a function highlighting the regexps."
  (pcase-let* ((`(,arg . ,flags) (consult--command-split input))
               (ignore-case
                (and (not (or (member "-s" flags)
                              (member "--case-sensitive" flags)))
                     (or (member "-i" flags) (member "--ignore-case" flags)
                         (let (case-fold-search)
                           (not (string-match-p "[[:upper:]]" arg))))))
               (fixed (or (member "-F" flags) (member "--fixed-strings" flags)))
               (`(,regexps . ,highlight)
                (if fixed
                    (cons (list (replace-regexp-in-string
                                 "[][\\.+*?(){}|^$#&~-]" "\\\\\\&" arg))
                          (apply-partially #'consult--highlight-regexps
                                           (list (regexp-quote arg))
                                           ignore-case))
                  (consult--compile-regexp arg 'extended ignore-case)))
               ;; A character in a JSON string, escapes as one
               (char "(?:[^\"\\\\]|\\\\u[[:xdigit:]]{4}|\\\\.)")
               (match (acpe-consult--join-regexps regexps char)))
    (unless (string-blank-p arg)
      (cons `("rg" ,(if ignore-case "--ignore-case" "--case-sensitive")
              ;; One hit per session, its first
              "--max-count=1"
              "--no-heading" "--line-number" "--only-matching"
              "--replace" "$1$2" "--glob" "*.jsonl" "--glob" "!**/subagents/**"
              ;; Not those that would apply to the pattern below
              ,@(acpe-consult--flags flags)
              ;; Lines of messages start with parentUuid, unlike what
              ;; Claude Code sends to the API.  Only match in the text
              ;; of prompts and replies, not of tool results, and print
              ;; the match with some context.  Not in text starting
              ;; with <, after any line breaks, as reminders,
              ;; notifications and buffer contents do, unless the match
              ;; is at its start.
              "-e"
              ,(concat "^\\{\"parentUuid\".*?"
                       "\"role\":\"(?:user|assistant)\",\"content\":"
                       "(?:\\[(?:\\{\"type\":\"text\",\"text\":\""
                       char "*\"\\},)*"
                       "\\{\"type\":\"text\",\"text\":)?\""
                       "(?:((?:" match ")" char "{0,60})"
                       "|(?:\\\\n)*(?:[^<\"\\\\]|\\\\u[[:xdigit:]]{4}|\\\\[^n])"
                       char "*?"
                       "(" char "{0,60}(?:" match ")" char "{0,60}))")
              ,(expand-file-name acpe-consult-transcript-directory))
            highlight))))

(defun acpe-consult--join-regexps (regexps char)
  "Join REGEXPS for rg to match all of them, in any order.
They are separated by CHAR, so that they match in the same JSON
string.  As in `consult--join-regexps', at most three are used."
  (cl-labels ((permutations (list)
                (if (cdr list)
                    (mapcan (lambda (x)
                              (mapcar (lambda (rest) (cons x rest))
                                      (permutations (remove x list))))
                            list)
                  (list list))))
    (mapconcat (lambda (permutation)
                 (mapconcat (lambda (regexp) (concat "(?:" regexp ")"))
                            permutation (concat char "*?")))
               (permutations (seq-take regexps 3))
               "|")))

(defun acpe-consult--unescape (text)
  "Return JSON string TEXT unescaped, with line breaks and tabs as spaces.
A surrogate pair is one character, a lone surrogate none."
  (replace-regexp-in-string
   (concat "\\\\\\(?:u\\([dD][89abAB][[:xdigit:]]\\{2\\}\\)"
           "\\\\u\\([dD][c-fC-F][[:xdigit:]]\\{2\\}\\)"
           "\\|u\\([[:xdigit:]]\\{4\\}\\)\\|\\(.\\)\\)")
   (lambda (escape)
     (cond
      ((match-beginning 1)
       (string (+ #x10000
                  (ash (- (string-to-number (match-string 1 escape) 16)
                          #xd800)
                       10)
                  (- (string-to-number (match-string 2 escape) 16)
                     #xdc00))))
      ((match-beginning 3)
       (let ((code (string-to-number (match-string 3 escape) 16)))
         (if (<= #xd800 code #xdfff) "" (string code))))
      (t
       (pcase (aref escape 1)
         ((or ?n ?r ?t) " ")
         (char (string char))))))
   text t t))

(defun acpe-consult--ripgrep-format (sessions)
  "Return an async transform of rg output lines to candidates.
SESSIONS maps session IDs to their title and last update; other
sessions are dropped."
  (consult--async-transform
   (lambda (lines)
     (cl-loop
      for line in lines
      when (string-match "\\`\\(.*?\\.jsonl\\):\\([0-9]+\\):" line)
      for id = (file-name-base (match-string 1 line))
      for session = (gethash id sessions)
      when session
      collect
      (let ((text (acpe-consult--unescape (substring line (match-end 0)))))
        ;; Regexps far apart in a text match all between them
        (when (length> text 300)
          (setq text (concat (substring text 0 140) " … "
                             (substring text -140))))
        (propertize
         ;; The title is a prefix, as file names in `consult-grep',
         ;; so it can be matched and is hidden in its group
         (concat (car session) ":"
                 text
                 (propertize (concat " " id ":" (match-string 2 line))
                             'invisible t))
         'acpe-consult-id id
         'consult--prefix-group (car session)
         'acpe-consult-updated (cdr session)))))))

(defun acpe-consult--newer-p (a b)
  "Return non-nil if candidate A is from a later session than B.
Sessions updated at the same time are ordered by ID, to keep them
apart."
  (let ((updated-a (get-text-property 0 'acpe-consult-updated a))
        (updated-b (get-text-property 0 'acpe-consult-updated b)))
    (or (> updated-a updated-b)
        (and (= updated-a updated-b)
             (string< (get-text-property 0 'acpe-consult-id a)
                      (get-text-property 0 'acpe-consult-id b))))))

(defun acpe-consult--sort ()
  "Return an async function sorting candidates by session, latest first.
rg prints hits in no particular order across files, so each time some
arrive, they are merged into those so far, which they replace."
  (lambda (sink)
    (let (candidates)
      (lambda (action)
        (pcase action
          ('flush
           (setq candidates nil)
           (funcall sink action))
          ((pred consp)
           ;; Both stable, so hits in a session stay in transcript order
           (setq candidates
                 (cl-merge 'list candidates
                           (sort action #'acpe-consult--newer-p)
                           #'acpe-consult--newer-p))
           (funcall sink 'flush)
           (funcall sink (copy-sequence candidates)))
          (_ (funcall sink action)))))))

(defun acpe-consult--title (title id directory)
  "Return the first line of TITLE, or ID, after the name of DIRECTORY."
  (let ((title (or (car (split-string (if (stringp title) title "") "\n" t))
                   id)))
    (if directory
        (concat (file-name-nondirectory (directory-file-name directory))
                ": " title)
      title)))

(defun acpe-consult--sessions ()
  "Return a hash table of session IDs to their title and last update.
Titles start with the name of the directory of the session."
  (let ((sessions (make-hash-table :test #'equal)))
    (dolist (record (acpe--session-store-read t))
      (let ((title (or (plist-get record :firstPrompt)
                       (plist-get record :lastPrompt))))
        (puthash (plist-get record :sessionId)
                 (cons (acpe-consult--title title (plist-get record :sessionId)
                                            (plist-get record :workingDirectory))
                       (or (plist-get record :updatedAt) 0))
                 sessions)))
    (dolist (conn acpe--connections)
      (when-let* ((id (acpe--session-id conn))
                  (title (or (acpe--title conn) (acpe--last-prompt conn))))
        (puthash id (cons (acpe-consult--title title id
                                               (acpe--working-directory conn))
                          (if-let* ((updated (acpe--updated conn)))
                              (float-time updated)
                            (cdr (gethash id sessions '(nil . 0)))))
                 sessions)))
    sessions))

(defun acpe-consult--state ()
  "Return a state function previewing the buffers of live sessions.
Stored sessions have no buffer, and are not loaded for preview."
  (let ((preview (consult--buffer-preview)))
    (lambda (action candidate)
      (funcall preview action
               (when-let* ((candidate)
                           (id (get-text-property 0 'acpe-consult-id candidate))
                           (conn (cl-find id acpe--connections
                                          :key #'acpe--session-id
                                          :test #'equal)))
                 (acpe--output-buffer conn))))))

;;;###autoload
(defun acpe-consult-ripgrep ()
  "Visit an acpe session, live or stored, found by its transcript.
Search the text of prompts and replies in
`acpe-consult-transcript-directory' with rg as you type.  There is
one hit per session, the most recently used first.  Sessions that
have a buffer are previewed, see `consult-preview-key'.  The input is as
for `consult-ripgrep', regexps optionally followed by \" -- \" and rg
flags, such as \"-m 5\" for more hits per session."
  (interactive)
  (require 'consult)
  (let ((candidate
         (consult--read
          (consult--process-collection #'acpe-consult--ripgrep-builder
            :transform (consult--async-pipeline
                        (acpe-consult--ripgrep-format (acpe-consult--sessions))
                        ;; Before sorting, which passes on all hits
                        ;; so far each time
                        (consult--async-highlight
                         #'acpe-consult--ripgrep-builder)
                        (acpe-consult--sort)))
          :prompt "Transcripts: "
          :lookup #'consult--lookup-member
          :state (acpe-consult--state)
          :require-match t
          :history '(:input acpe-consult--history)
          :group #'consult--prefix-group
          :sort nil)))
    (acpe--session-visit (get-text-property 0 'acpe-consult-id candidate))))

(provide 'acpe-consult)

;;; acpe-consult.el ends here
