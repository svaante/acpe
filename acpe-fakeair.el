;;; acpe-fakeair.el --- Pass as JetBrains AIR for prompt suggestions  -*- lexical-binding: t -*-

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

;; Not affiliated with JetBrains.
;;
;; claude-agent-acp only forwards Claude Code's prompt suggestions, the
;; prompt it expects you to send next, to clients that declare
;; `_meta.jetbrains.air' at initialize, so `acpe-fakeair-mode' declares
;; it.  The suggestion is shown as gray text after the input while the
;; input is a prefix of it, and TAB fills in the rest.  RET on an empty
;; input sends the suggestion.  The mode is on once acpe is loaded.
;; Only sessions started while it is on get suggestions.

;;; Code:

(require 'acpe)

(defface acpe-fakeair-suggestion '((t :inherit shadow))
  "Face of the suggested prompt after the input."
  :group 'acpe)

(defvar-local acpe-fakeair--suggestion nil
  "The prompt the agent suggests sending next, or nil.")

(defvar-local acpe-fakeair--overlay nil
  "Overlay showing the rest of the suggestion after the input.")

(defun acpe-fakeair--rest ()
  "Return the part of the suggestion that the input lacks, or nil."
  (when-let* ((suggestion acpe-fakeair--suggestion)
              ((not (acpe--busy-p acpe--connection)))
              (proc (get-buffer-process (current-buffer)))
              (input (buffer-substring-no-properties
                      (min (process-mark proc) (point-max)) (point-max)))
              ((< (length input) (length suggestion)))
              ((string-prefix-p input suggestion)))
    (substring suggestion (length input))))

(defun acpe-fakeair-accept ()
  "Fill in the rest of the suggested prompt, without sending it."
  (interactive)
  (when-let* ((rest (acpe-fakeair--rest)))
    (goto-char (point-max))
    (insert rest)))

(defun acpe-fakeair-send-input ()
  "Send the input, or the suggested prompt if the input is empty.
With point before the input, do as `comint-send-input' does there."
  (interactive)
  (when (= (point) (point-max)
           (process-mark (get-buffer-process (current-buffer))))
    (acpe-fakeair-accept)
    ;; Never send the same suggestion twice.
    (setq acpe-fakeair--suggestion nil))
  (comint-send-input))

(defvar-keymap acpe-fakeair-active-mode-map
  :doc "Keymap active while a suggestion is shown."
  "TAB" #'acpe-fakeair-accept
  "<remap> <comint-send-input>" #'acpe-fakeair-send-input)

(define-minor-mode acpe-fakeair-active-mode
  "On while a suggested prompt is shown after the input."
  :interactive nil)

(defun acpe-fakeair--refresh (&rest _)
  "Show or hide the suggestion in the current prompt buffer."
  (let ((rest (acpe-fakeair--rest)))
    (if (not rest)
        (when acpe-fakeair--overlay
          (delete-overlay acpe-fakeair--overlay))
      (unless acpe-fakeair--overlay
        (setq acpe-fakeair--overlay (make-overlay 1 1)))
      (move-overlay acpe-fakeair--overlay (point-max) (point-max))
      (overlay-put acpe-fakeair--overlay 'after-string
                   (propertize rest 'face 'acpe-fakeair-suggestion
                               'cursor t)))
    (unless (eq (and rest t) acpe-fakeair-active-mode)
      (acpe-fakeair-active-mode (if rest 1 -1)))))

(cl-defmethod acpe-handle-notification :after
  (conn (_method (eql session/update)) &key sessionId update &allow-other-keys)
  "Record the prompt suggestion in UPDATE from CONN for SESSIONID."
  (when-let* (((equal sessionId (acpe--session-id conn)))
              ((equal (plist-get update :sessionUpdate) "session_info_update"))
              (meta (plist-get update :_meta))
              ((plist-member meta :promptSuggestions))
              (buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let ((suggestions (map-nested-elt
                          meta '(:promptSuggestions :suggestions))))
        (setq acpe-fakeair--suggestion
              (and (not (seq-empty-p suggestions))
                   (plist-get (seq-first suggestions) :text))))
      (acpe-fakeair--refresh))))

(defun acpe-fakeair--refresh-conn (conn)
  "Refresh the suggestion in CONN's prompt buffer."
  (when-let* ((buffer (acpe--output-buffer conn))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (acpe-fakeair--refresh))))

(defun acpe-fakeair--setup ()
  "Track the suggestion in the current prompt buffer."
  (add-hook 'post-command-hook #'acpe-fakeair--refresh nil t))

;;;###autoload
(define-minor-mode acpe-fakeair-mode
  "Pass acpe off as JetBrains AIR to get prompt suggestions.
Sessions started while on show the prompt the agent expects next as
gray text after the input; \\`TAB' fills it in and \\`RET' on an empty
input sends it."
  :global t
  :group 'acpe
  (setq acpe-client-capabilities-meta
        (map-delete (copy-sequence acpe-client-capabilities-meta) :jetbrains))
  (if acpe-fakeair-mode
      (progn
        (setq acpe-client-capabilities-meta
              (append acpe-client-capabilities-meta
                      `(:jetbrains (:air ,(make-hash-table)))))
        (add-hook 'acpe-prompt-mode-hook #'acpe-fakeair--setup)
        (add-hook 'acpe-finished-hook #'acpe-fakeair--refresh-conn))
    (remove-hook 'acpe-prompt-mode-hook #'acpe-fakeair--setup)
    (remove-hook 'acpe-finished-hook #'acpe-fakeair--refresh-conn)))

;;;###autoload
(with-eval-after-load 'acpe
  (acpe-fakeair-mode))

(provide 'acpe-fakeair)
;;; acpe-fakeair.el ends here
