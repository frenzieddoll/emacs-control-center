;;; ecc-storage-ui.el --- Storage detail buffer  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `ecc-storage' lists removable volumes.  The buffer only renders
;; cached state and re-renders when the backend reports a change.

;;; Code:

(require 'cl-lib)
(require 'tabulated-list)
(require 'ecc-core)
(require 'ecc-storage)

(defconst ecc-storage-ui--buffer "*ecc-storage*")

(defvar-keymap ecc-storage-mode-map
  :parent tabulated-list-mode-map
  "RET" #'ecc-storage-ui-open
  "o"   #'ecc-storage-ui-open
  "m"   #'ecc-storage-ui-mount
  "u"   #'ecc-storage-ui-unmount
  "e"   #'ecc-storage-ui-remove
  "g"   #'ecc-storage-ui-refresh)

(define-derived-mode ecc-storage-mode tabulated-list-mode "ecc-Storage"
  "Major mode listing removable volumes.

\\{ecc-storage-mode-map}"
  (setq tabulated-list-format
        [("" 1 nil)
         ("Device" 12 nil)
         ("Label" 18 nil)
         ("Type" 12 nil)
         ("Size" 8 nil :right-align t)
         ("State" 12 nil)
         ("Mount point" 30 nil)
         ("Drive" 0 nil)])
  (setq tabulated-list-padding 1)
  (setq tabulated-list-sort-key nil)
  (tabulated-list-init-header)
  (add-hook 'ecc-state-changed-functions #'ecc-storage-ui--on-change)
  (add-hook 'kill-buffer-hook #'ecc-storage-ui--cleanup nil t)
  (ecc-storage-watch 'ecc-storage-ui))

(defun ecc-storage-ui--cleanup ()
  "Release subscriptions held by the storage buffer."
  (remove-hook 'ecc-state-changed-functions #'ecc-storage-ui--on-change)
  (ecc-storage-unwatch 'ecc-storage-ui))

(defun ecc-storage-ui--on-change (domain _key _value)
  "Re-render the storage buffer when DOMAIN is `storage'."
  (when (eq domain 'storage)
    (let ((buf (get-buffer ecc-storage-ui--buffer)))
      (when (buffer-live-p buf)
        (with-current-buffer buf (ecc-storage-ui--render))))))

(defun ecc-storage-ui--entry (vol)
  "Return a tabulated list entry for VOL."
  (let ((op (ecc-storage-busy (ecc-storage-volume-id vol))))
    (list (ecc-storage-volume-id vol)
          (vector (if (ecc-storage-volume-mounted-p vol) "*" " ")
                  (or (ecc-storage-volume-device vol) "")
                  (or (ecc-storage-volume-fs-label vol) "")
                  (concat (if (ecc-storage-volume-encrypted vol) "LUKS " "")
                          (or (ecc-storage-volume-fstype vol) ""))
                  (ecc-storage-format-size vol)
                  (if op
                      (propertize (format "%s..." (capitalize (symbol-name op)))
                                  'face 'warning)
                    (ecc-storage-volume-state vol))
                  (string-join (ecc-storage-volume-mount-points vol) " ")
                  (or (ecc-storage-volume-drive-name vol) "")))))

(defun ecc-storage-ui--header ()
  "Return the header line text."
  (let ((err (or (ecc-backend-unavailable-reason 'storage)
                 (ecc-state-get 'storage 'list-error)
                 (ecc-state-get 'storage 'error))))
    (concat " Removable storage"
            (if err (propertize (format "  %s" err) 'face 'error) ""))))

(defun ecc-storage-ui--render ()
  "Redraw the volume list from the cache."
  (setq tabulated-list-entries (mapcar #'ecc-storage-ui--entry (ecc-storage-volumes)))
  (setq header-line-format '(:eval (ecc-storage-ui--header)))
  (tabulated-list-print t)
  (force-mode-line-update))

(defun ecc-storage-ui--at-point ()
  "Return the id of the volume at point."
  (or (tabulated-list-get-id) (user-error "No volume at point")))

(defun ecc-storage-ui--report (result)
  "Echo RESULT if it failed."
  (unless (ecc-ok-p result)
    (message "ecc: %s" (ecc-result-describe result))))

(defun ecc-storage-ui-open ()
  "Open the volume at point in Dired, mounting it first if needed."
  (interactive)
  (ecc-storage-mount (ecc-storage-ui--at-point)
                     (lambda (r)
                       (if (ecc-ok-p r)
                           (dired (ecc-result-value r))
                         (ecc-storage-ui--report r)))))

(defun ecc-storage-ui-mount ()
  "Mount the volume at point."
  (interactive)
  (ecc-storage-mount (ecc-storage-ui--at-point) #'ecc-storage-ui--report))

(defun ecc-storage-ui-unmount ()
  "Unmount the volume at point."
  (interactive)
  (ecc-storage-unmount (ecc-storage-ui--at-point) #'ecc-storage-ui--report))

(defun ecc-storage-ui-remove ()
  "Safely remove the drive of the volume at point after confirmation."
  (interactive)
  (let* ((id (ecc-storage-ui--at-point))
         (vol (ecc-storage-find id)))
    (when (y-or-n-p (format "Unmount all volumes of %s and remove it? "
                            (if vol (ecc-storage-volume-drive-name vol) id)))
      (ecc-storage-remove-drive
       id (lambda (r)
            (if (ecc-ok-p r)
                (message "Storage: %s can be unplugged" (ecc-result-target r))
              (ecc-storage-ui--report r)))))))

(defun ecc-storage-ui-refresh ()
  "Re-read the volumes from the backend."
  (interactive)
  (ecc-storage-refresh #'ecc-storage-ui--report))

;;;###autoload (autoload 'ecc-storage "ecc" nil t)
(defun ecc-storage ()
  "Show the removable storage buffer."
  (interactive)
  (let ((buf (get-buffer ecc-storage-ui--buffer)))
    (unless buf
      (setq buf (get-buffer-create ecc-storage-ui--buffer))
      (with-current-buffer buf
        (ecc-storage-mode)
        (ecc-storage-ui--render)))
    (pop-to-buffer buf)))

(provide 'ecc-storage-ui)
;;; ecc-storage-ui.el ends here
