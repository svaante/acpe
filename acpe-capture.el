;;; acpe-capture.el --- Capture the first prompt of an acpe session -*- lexical-binding: t -*-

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

;; M-x acpe-capture writes the first prompt of a new session in a
;; capture buffer, like `org-capture'.  While it is live, `acpe-insert'
;; adds references to it.  C-c C-c starts the session and sends the
;; prompt, C-c C-k aborts.

;;; Code:

(require 'acpe)

(defvar-keymap acpe-capture-mode-map
  :doc "Keymap for `acpe-capture-mode'."
  "C-c C-c" #'acpe-capture-finalize
  "C-c C-k" #'acpe-capture-kill
  "M-p"     #'acpe-capture-previous-input
  "M-n"     #'acpe-capture-next-input
  "M-r"     #'acpe-capture-search-input)

(defcustom acpe-capture-mode-hook '(acpe-interop-setup)
  "Hook run when entering `acpe-capture-mode'."
  :type 'hook
  :group 'acpe)

(define-derived-mode acpe-capture-mode text-mode "Acpe Capture"
  "Major mode for writing the first prompt of a session, see `acpe-capture'."
  :interactive nil
  (setq-local header-line-format
              (substitute-command-keys
               "Capture prompt for a new session, finish \
`\\[acpe-capture-finalize]', abort `\\[acpe-capture-kill]'")))

(defvar acpe--capture-history nil
  "Prompts sent from capture buffers, most recent first.")

;; Autoloaded, as savehist drops saved variables it does not know of
;;;###autoload
(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables 'acpe--capture-history))

(defvar-local acpe--capture-history-index nil
  "Position in `acpe--capture-history', see `acpe-capture-previous-input'.")

(defun acpe--capture-buffer ()
  "Return the most recently selected capture buffer, or nil."
  (cl-find-if (lambda (buffer)
                (eq (buffer-local-value 'major-mode buffer) 'acpe-capture-mode))
              (buffer-list)))

(defun acpe--capture-insert ()
  "Insert a reference into the most recent capture buffer, if any.
For `acpe-insert-functions'."
  (when-let* ((capture (acpe--capture-buffer)))
    (let ((text (acpe--reference
                 (buffer-local-value 'default-directory capture))))
      (deactivate-mark)
      (pop-to-buffer capture)
      (acpe--insert-reference text)
      t)))

(add-hook 'acpe-insert-functions #'acpe--capture-insert)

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
      ;; Send as if typed, so the prompt is echoed in the session buffer
      (with-current-buffer session
        (goto-char (point-max))
        (insert text)
        (comint-send-input))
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

(defun acpe-capture-search-input ()
  "Replace the capture text with a previously captured prompt.
The prompt is read with completion, most recent first."
  (interactive nil acpe-capture-mode)
  (unless acpe--capture-history
    (user-error "No capture history"))
  (let ((text (completing-read
               "Prompt: "
               (lambda (string pred action)
                 (if (eq action 'metadata)
                     '(metadata (display-sort-function . identity))
                   (complete-with-action action acpe--capture-history
                                         string pred)))
               nil t)))
    (setq acpe--capture-history-index
          (seq-position acpe--capture-history text))
    (let ((inhibit-read-only t))
      (erase-buffer))
    (insert text)))

(declare-function evil-set-initial-state "ext:evil-core")

(with-eval-after-load 'evil
  (evil-set-initial-state 'acpe-capture-mode 'insert))

(provide 'acpe-capture)
;;; acpe-capture.el ends here
