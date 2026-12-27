;;; acpe-smart.el --- Stop following acpe output at new text  -*- lexical-binding: t -*-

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

;; Smart scrolling for the acpe prompt buffer, in the spirit of
;; `eshell-smart-initialize'.  Windows following the prompt scroll
;; along with agent output until the first text after the last tool
;; call or user message reaches the top of the window; point is then
;; left there so the response can be read from its start.  Typing
;; jumps back to the prompt, see `comint-scroll-to-bottom-on-input',
;; and windows that leave are not parked again until the next tool
;; call or user message.

;;; Code:

(require 'acpe)

(defun acpe--smart-anchor ()
  "Return the start of output after the last tool call or user input."
  (save-excursion
    (goto-char
     (apply #'max (point-min)
            (or acpe--turn-start (point-min))
            (mapcar (lambda (prop)
                      (goto-char acpe--output-end)
                      (if-let* ((match (text-property-search-backward
                                        prop nil (lambda (_ v) v))))
                          (prop-match-end match)
                        (point-min)))
                    '(acpe-tool-call-id acpe-user-message))))
    (skip-chars-forward "\n" acpe--output-end)
    (point)))

(defvar-local acpe--smart-parked nil
  "Where `acpe-smart' last left windows, or nil.
A cons (TURN-START . MARKER), where TURN-START is `acpe--turn-start'
when parked.  Windows that leave MARKER are not parked there again.
Parking is forgotten once a new prompt starts a turn.")

(defun acpe--smart-reset ()
  "Forget where windows showing the current buffer were parked."
  (when acpe--smart-parked
    (set-marker (cdr acpe--smart-parked) nil)
    (setq acpe--smart-parked nil)))

(defun acpe--smart-window (window anchor parked)
  "Scroll WINDOW to follow output or park it at ANCHOR.
WINDOW is parked once the prompt does not fit below ANCHOR.
PARKED is where windows were last parked, or nil; a window following
the prompt is not parked at ANCHOR again if it is PARKED.  Return
non-nil if WINDOW was parked."
  (when (or (eql (window-point window) parked)
            (and (>= (window-point window) acpe--output-end)
                 (not (eql anchor parked))))
    (let ((start (window-start window)))
      ;; Try ANCHOR, without forcing redisplay to start there
      (set-window-start window anchor t)
      (if (or (= anchor acpe--output-end)
              (pos-visible-in-window-p (point-max) window))
          (progn
            (set-window-start window start t)
            (when parked
              (set-window-point window (point-max)))
            nil)
        (set-window-start window anchor)
        (set-window-point window anchor)
        t))))

;;;###autoload
(defun acpe-smart ()
  "Stop following output at the first text after the last tool call.
Like `eshell-smart-initialize', windows following the prompt scroll
along with output until that text reaches the top of the window,
then point is left there.  Typing jumps back to the prompt, see
`comint-scroll-to-bottom-on-input', and windows that leave are not
parked again until the next tool call or user message.  If no window
shows the buffer, it is shown in a temporary one, so point is left
there when it is displayed.  For `acpe-output-hook'."
  (when-let* ((acpe--output-end)
              (anchor (acpe--smart-anchor)))
    (let* ((parked (when-let* ((cell acpe--smart-parked)
                               ((eq (car cell) acpe--turn-start)))
                     (marker-position (cdr cell))))
           (windows (get-buffer-window-list nil nil t))
           (parked-p
            (if windows
                (let (parked-p)
                  (dolist (window windows parked-p)
                    (when (acpe--smart-window window anchor parked)
                      (setq parked-p t))))
              (save-window-excursion
                (let ((window (frame-first-window)))
                  (set-window-dedicated-p window nil)
                  (set-window-buffer window (current-buffer))
                  ;; Selected, so moving its point moves the buffer's
                  (with-selected-window window
                    (acpe--smart-window window anchor parked)))))))
      ;; Keep parking at ANCHOR, even if no window is there anymore
      (unless (and (not parked-p) (eql anchor parked))
        (acpe--smart-reset)
        (when parked-p
          (setq acpe--smart-parked
                (cons acpe--turn-start (copy-marker anchor))))))))

(provide 'acpe-smart)
;;; acpe-smart.el ends here
