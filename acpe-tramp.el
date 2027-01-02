;;; acpe-tramp.el --- List acpe sessions of hosts reached over TRAMP  -*- lexical-binding: t -*-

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

;; Sessions of other hosts, for `acpe-session-store-functions'.  Each
;; host with an open TRAMP connection has its session store listed,
;; such as an Emacs on a devbox that is also visited from a laptop, so
;; `acpe-list' shows and resumes its sessions.  The stores are only
;; read, sessions resumed from them are saved in the local one.
;; Connections are never opened for it: visit a host to see the sessions
;; of its Emacs.

;;; Code:

(require 'acpe)

(declare-function tramp-list-connections "tramp-cache")
(declare-function tramp-make-tramp-file-name "tramp")

;;;###autoload
(defun acpe-tramp-session-stores ()
  "Return the session stores on hosts with an open TRAMP connection.
For `acpe-session-store-functions'."
  (when (featurep 'tramp)
    (cl-loop for vec in (tramp-list-connections)
             for remote = (file-remote-p (tramp-make-tramp-file-name vec "/"))
             ;; At the same place relative to the home directory
             for file = (concat (substring-no-properties remote) "~/"
                                (file-relative-name acpe-session-store-file "~"))
             when (file-remote-p file nil t)
             collect file)))

(provide 'acpe-tramp)

;;; acpe-tramp.el ends here
