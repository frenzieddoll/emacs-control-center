;;; ecc-brightness-ui.el --- Brightness detail buffer  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `ecc-brightness' lists backlight devices.  Like every ecc buffer it
;; only renders cached state and re-renders when the backend reports.

;;; Code:

(require 'cl-lib)
(require 'tabulated-list)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-brightness)

(defconst ecc-brightness-ui--buffer "*ecc-brightness*")

(defvar-keymap ecc-brightness-mode-map
  :parent tabulated-list-mode-map
  "RET" #'ecc-brightness-ui-make-default
  "+"   #'ecc-brightness-ui-increase
  "="   #'ecc-brightness-ui-increase
  "-"   #'ecc-brightness-ui-decrease
  "v"   #'ecc-brightness-ui-set
  "g"   #'ecc-brightness-ui-refresh)

(define-derived-mode ecc-brightness-mode tabulated-list-mode "ecc-Brightness"
  "Major mode listing brightness devices.

\\{ecc-brightness-mode-map}"
  (setq tabulated-list-format [("" 1 t) ("Device" 24 t) ("Level" 28 nil)
                               ("Raw" 0 nil)])
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header)
  (add-hook 'ecc-state-changed-functions #'ecc-brightness-ui--on-change)
  (add-hook 'kill-buffer-hook #'ecc-brightness-ui--cleanup nil t)
  (ecc-brightness-watch 'ecc-brightness-ui))

(defun ecc-brightness-ui--cleanup ()
  "Release subscriptions held by the brightness buffer."
  (remove-hook 'ecc-state-changed-functions #'ecc-brightness-ui--on-change)
  (ecc-brightness-unwatch 'ecc-brightness-ui))

(defun ecc-brightness-ui--on-change (domain _key _value)
  "Re-render the buffer when DOMAIN is `brightness'."
  (when (eq domain 'brightness)
    (let ((buf (get-buffer ecc-brightness-ui--buffer)))
      (when (buffer-live-p buf)
        (with-current-buffer buf (ecc-brightness-ui--render))))))

(defun ecc-brightness-ui--render ()
  "Redraw the device list from the cache."
  (let* ((devs (ecc-brightness-devices))
         (current (ecc-brightness-current))
         (err (or (ecc-state-get 'brightness 'list-error)
                  (ecc-state-get 'brightness 'error))))
    (setq tabulated-list-entries
          (mapcar (lambda (d)
                    (list (ecc-brightness-device-name d)
                          (vector (if (eq d current) "*" " ")
                                  (ecc-brightness-device-name d)
                                  (ecc-brightness-format d)
                                  (format "%d / %d"
                                          (ecc-brightness-device-value d)
                                          (ecc-brightness-device-max d)))))
                  devs))
    (setq header-line-format
          (cond (err (propertize (format " Error: %s" err) 'face 'error))
                ((null devs)
                 (format " %s" (or (ecc-backend-unavailable-reason 'brightness)
                                   "No backlight devices")))))
    (unless header-line-format (tabulated-list-init-header))
    (tabulated-list-print t)))

(defun ecc-brightness-ui--at-point ()
  "Return the device name at point."
  (or (tabulated-list-get-id) (user-error "No device at point")))

(defun ecc-brightness-ui--report (result)
  "Echo RESULT if it failed."
  (unless (ecc-ok-p result)
    (message "ecc: %s" (ecc-result-describe result))))

(defun ecc-brightness-ui-make-default ()
  "Control the device at point by default for this session."
  (interactive)
  (setq ecc-brightness-device (ecc-brightness-ui--at-point))
  (ecc-brightness-ui--render)
  (message "Default brightness device: %s" ecc-brightness-device))

(defun ecc-brightness-ui-increase (&optional step)
  "Raise the device at point by STEP."
  (interactive "P")
  (ecc-brightness-change (if step (prefix-numeric-value step) ecc-brightness-step)
                         (ecc-brightness-ui--at-point)
                         #'ecc-brightness-ui--report))

(defun ecc-brightness-ui-decrease (&optional step)
  "Lower the device at point by STEP."
  (interactive "P")
  (ecc-brightness-change (- (if step (prefix-numeric-value step)
                              ecc-brightness-step))
                         (ecc-brightness-ui--at-point)
                         #'ecc-brightness-ui--report))

(defun ecc-brightness-ui-set (percent)
  "Set the device at point to PERCENT."
  (interactive (list (read-number "Brightness (%): ")))
  (ecc-brightness-set percent (ecc-brightness-ui--at-point)
                      #'ecc-brightness-ui--report))

(defun ecc-brightness-ui-refresh ()
  "Re-read devices from the backend."
  (interactive)
  (ecc-brightness-refresh #'ecc-brightness-ui--report))

;;;###autoload (autoload 'ecc-brightness "ecc" nil t)
(defun ecc-brightness ()
  "Show the brightness devices buffer."
  (interactive)
  (let ((buf (get-buffer ecc-brightness-ui--buffer)))
    (unless buf
      (setq buf (get-buffer-create ecc-brightness-ui--buffer))
      (with-current-buffer buf
        (ecc-brightness-mode)
        (ecc-brightness-ui--render)))
    (pop-to-buffer buf)))

(provide 'ecc-brightness-ui)
;;; ecc-brightness-ui.el ends here
