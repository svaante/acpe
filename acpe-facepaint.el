;;; acpe-facepaint.el --- Color acpe session titles  -*- lexical-binding: t -*-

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

;; A function for `acpe-title-face-function' that shows the title of
;; each session in one of `acpe-facepaint-faces', to tell sessions apart at
;; a glance.  The face is picked by a hash of the session ID, so a
;; session has the same one everywhere and keeps it when resumed,
;; without storing anything.

;;; Code:

(require 'acpe)

(defcustom acpe-facepaint-faces
  '(font-lock-keyword-face font-lock-string-face font-lock-type-face
    font-lock-function-name-face font-lock-variable-name-face
    font-lock-constant-face font-lock-builtin-face font-lock-warning-face
    font-lock-preprocessor-face)
  "Faces to show session titles in.
Changing the number of faces changes which one a session gets."
  :type '(repeat face)
  :group 'acpe)

;;;###autoload
(defun acpe-facepaint (session-id)
  "Return the face from `acpe-facepaint-faces' that SESSION-ID hashes to.
For `acpe-title-face-function'."
  (when acpe-facepaint-faces
    (let ((hash (string-to-number (substring (md5 session-id nil nil 'utf-8) 0 6)
                                  16)))
      (list (nth (mod hash (length acpe-facepaint-faces)) acpe-facepaint-faces)
            'bold))))

(provide 'acpe-facepaint)
;;; acpe-facepaint.el ends here
