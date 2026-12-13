;;; acpe-org.el --- Org links to acpe sessions -*- lexical-binding: t -*-

;;; Commentary:

;; Adds an "acpe" Org link type.  `org-store-link' in an acpe prompt
;; buffer stores a link to its session, and following an acpe: link
;; visits that session, loading it if needed.

;;; Code:

(require 'acpe)
(require 'ol)

;;;###autoload
(defun acpe-org-store-link ()
  "Store an Org link to the current acpe session."
  (when-let* (((derived-mode-p 'acpe-prompt-mode))
              (id (acpe--session-id acpe--connection)))
    (org-link-store-props :type "acpe"
                          :link (concat "acpe:" id)
                          :description (or (acpe--title acpe--connection)
                                           (acpe--last-prompt acpe--connection)))))

;;;###autoload
(defun acpe-org-follow-link (id _)
  "Visit the acpe session ID, loading it if needed."
  (acpe--session-visit id))

;;;###autoload
(with-eval-after-load 'ol
  (org-link-set-parameters "acpe"
                           :follow #'acpe-org-follow-link
                           :store #'acpe-org-store-link))

(provide 'acpe-org)

;;; acpe-org.el ends here
