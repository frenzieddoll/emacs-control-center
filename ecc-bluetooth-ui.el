;;; ecc-bluetooth-ui.el --- Bluetooth detail buffers  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `ecc-bluetooth' lists the devices of the adapter in a tabulated
;; list; `i' opens a detail buffer for one device.  Both only render
;; cached state and re-render when the backend reports a change.

;;; Code:

(require 'cl-lib)
(require 'tabulated-list)
(require 'ecc-core)
(require 'ecc-bluetooth)

(defconst ecc-bluetooth-ui--buffer "*ecc-bluetooth*")

(defvar-local ecc-bluetooth-ui--device nil
  "Id of the device a detail buffer describes.")

(defvar-keymap ecc-bluetooth-mode-map
  :parent tabulated-list-mode-map
  "RET" #'ecc-bluetooth-ui-toggle-connection
  "c"   #'ecc-bluetooth-ui-connect
  "d"   #'ecc-bluetooth-ui-disconnect
  "P"   #'ecc-bluetooth-ui-pair
  "t"   #'ecc-bluetooth-ui-toggle-trusted
  "B"   #'ecc-bluetooth-ui-toggle-blocked
  "x"   #'ecc-bluetooth-ui-remove
  "i"   #'ecc-bluetooth-ui-describe
  "o"   #'ecc-bluetooth-ui-toggle-power
  "s"   #'ecc-bluetooth-ui-toggle-scan
  "u"   #'ecc-bluetooth-ui-toggle-unnamed
  "g"   #'ecc-bluetooth-ui-refresh)

(define-derived-mode ecc-bluetooth-mode tabulated-list-mode "ecc-Bluetooth"
  "Major mode listing Bluetooth devices.

\\{ecc-bluetooth-mode-map}"
  (setq tabulated-list-format
        [("" 1 nil)
         ("Device" 28 nil)
         ("Type" 10 nil)
         ("State" 14 nil)
         ("Battery" 8 nil :right-align t)
         ("Address" 0 nil)])
  (setq tabulated-list-padding 1)
  (setq tabulated-list-sort-key nil)
  (tabulated-list-init-header)
  (add-hook 'ecc-state-changed-functions #'ecc-bluetooth-ui--on-change)
  (add-hook 'kill-buffer-hook #'ecc-bluetooth-ui--cleanup nil t)
  (ecc-bluetooth-watch (current-buffer)))

(defun ecc-bluetooth-ui--buffer-p (buffer)
  "Return non-nil if BUFFER is a Bluetooth list or detail buffer."
  (with-current-buffer buffer
    (derived-mode-p 'ecc-bluetooth-mode 'ecc-bluetooth-detail-mode)))

(defun ecc-bluetooth-ui--cleanup ()
  "Release the subscriptions held by the current Bluetooth buffer."
  (ecc-bluetooth-unwatch (current-buffer))
  (let ((me (current-buffer)))
    (unless (cl-some (lambda (b) (and (not (eq b me)) (ecc-bluetooth-ui--buffer-p b)))
                     (buffer-list))
      (remove-hook 'ecc-state-changed-functions #'ecc-bluetooth-ui--on-change))))

(defun ecc-bluetooth-ui--on-change (domain _key _value)
  "Re-render Bluetooth buffers when DOMAIN is `bluetooth'."
  (when (eq domain 'bluetooth)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (cond ((derived-mode-p 'ecc-bluetooth-mode) (ecc-bluetooth-ui--render))
              ((derived-mode-p 'ecc-bluetooth-detail-mode)
               (ecc-bluetooth-ui--render-detail)))))))

(defun ecc-bluetooth-ui--state (dev)
  "Return the state column for DEV, showing a running operation."
  (let ((op (ecc-bluetooth-busy (ecc-bluetooth-device-id dev))))
    (if op
        (propertize (format "%s..." (capitalize (symbol-name op)))
                    'face 'warning)
      (let ((s (ecc-bluetooth-device-state dev)))
        (if (equal s "Connected") (propertize s 'face 'success) s)))))

(defun ecc-bluetooth-ui--entry (dev)
  "Return a tabulated list entry for DEV."
  (list (ecc-bluetooth-device-id dev)
        (vector (if (ecc-bluetooth-device-connected dev) "*" " ")
                (ecc-bluetooth-device-label dev)
                (ecc-bluetooth-device-kind dev)
                (ecc-bluetooth-ui--state dev)
                (ecc-bluetooth-format-battery dev)
                (or (ecc-bluetooth-device-address dev) ""))))

(defun ecc-bluetooth-ui--header ()
  "Return the header line describing the adapter."
  (let ((a (ecc-bluetooth-default-adapter))
        (err (or (ecc-state-get 'bluetooth 'list-error)
                 (ecc-state-get 'bluetooth 'error))))
    (concat
     (if a
         (format " %s  Power: %s%s%s" (ecc-bluetooth-adapter-name a)
                 (if (ecc-bluetooth-adapter-powered a) "On" "Off")
                 (if (ecc-bluetooth-adapter-discovering a) "  Scanning..." "")
                 (let ((op (ecc-bluetooth-busy (ecc-bluetooth-adapter-id a))))
                   (if op (format "  (%s...)" op) "")))
       (format " %s" (ecc-bluetooth-status)))
     (if err (propertize (format "  Error: %s" err) 'face 'error) ""))))

(defun ecc-bluetooth-ui--render ()
  "Redraw the device list from the cache."
  (setq tabulated-list-entries
        (mapcar #'ecc-bluetooth-ui--entry (ecc-bluetooth-visible-devices)))
  (setq header-line-format '(:eval (ecc-bluetooth-ui--header)))
  (tabulated-list-print t)
  (force-mode-line-update))

(defun ecc-bluetooth-ui--at-point ()
  "Return the id of the device at point."
  (or (if ecc-bluetooth-ui--device ecc-bluetooth-ui--device (tabulated-list-get-id))
      (user-error "No device at point")))

(defun ecc-bluetooth-ui--report (result)
  "Echo RESULT if it failed."
  (unless (ecc-ok-p result)
    (message "ecc: %s" (ecc-result-describe result))))

(defun ecc-bluetooth-ui-connect ()
  "Connect the device at point, pairing it first if needed."
  (interactive)
  (ecc-bluetooth-connect (ecc-bluetooth-ui--at-point) #'ecc-bluetooth-ui--report))

(defun ecc-bluetooth-ui-disconnect ()
  "Disconnect the device at point."
  (interactive)
  (ecc-bluetooth-disconnect (ecc-bluetooth-ui--at-point) #'ecc-bluetooth-ui--report))

(defun ecc-bluetooth-ui-toggle-connection ()
  "Connect or disconnect the device at point."
  (interactive)
  (let ((dev (ecc-bluetooth-find-device (ecc-bluetooth-ui--at-point))))
    (if (and dev (ecc-bluetooth-device-connected dev))
        (ecc-bluetooth-ui-disconnect)
      (ecc-bluetooth-ui-connect))))

(defun ecc-bluetooth-ui-pair ()
  "Pair with the device at point without connecting it."
  (interactive)
  (ecc-bluetooth-pair (ecc-bluetooth-ui--at-point) #'ecc-bluetooth-ui--report))

(defun ecc-bluetooth-ui-toggle-trusted ()
  "Toggle whether the device at point is trusted."
  (interactive)
  (ecc-bluetooth-set-trusted 'toggle (ecc-bluetooth-ui--at-point)
                             #'ecc-bluetooth-ui--report))

(defun ecc-bluetooth-ui-toggle-blocked ()
  "Toggle whether the device at point is blocked."
  (interactive)
  (ecc-bluetooth-set-blocked 'toggle (ecc-bluetooth-ui--at-point)
                             #'ecc-bluetooth-ui--report))

(defun ecc-bluetooth-ui-remove ()
  "Forget the device at point after confirmation."
  (interactive)
  (let* ((id (ecc-bluetooth-ui--at-point))
         (dev (ecc-bluetooth-find-device id)))
    (when (yes-or-no-p (format "Forget %s (it must be paired again)? "
                               (if dev (ecc-bluetooth-device-label dev) id)))
      (ecc-bluetooth-remove id #'ecc-bluetooth-ui--report))))

(defun ecc-bluetooth-ui-toggle-power ()
  "Toggle the adapter power."
  (interactive)
  (ecc-bluetooth-set-powered 'toggle nil #'ecc-bluetooth-ui--report))

(defun ecc-bluetooth-ui-toggle-scan ()
  "Start or stop scanning for devices."
  (interactive)
  (ecc-bluetooth-set-discovery 'toggle nil #'ecc-bluetooth-ui--report))

(defun ecc-bluetooth-ui-toggle-unnamed ()
  "Toggle the display of devices without a name in this buffer."
  (interactive)
  (setq-local ecc-bluetooth-show-unnamed (not ecc-bluetooth-show-unnamed))
  (ecc-bluetooth-ui--render))

(defun ecc-bluetooth-ui-refresh ()
  "Re-read adapters and devices from the backend."
  (interactive)
  (ecc-bluetooth-refresh #'ecc-bluetooth-ui--report))

;;;; Device detail buffer

(defvar-keymap ecc-bluetooth-detail-mode-map
  :parent special-mode-map
  "c" #'ecc-bluetooth-ui-connect
  "d" #'ecc-bluetooth-ui-disconnect
  "P" #'ecc-bluetooth-ui-pair
  "t" #'ecc-bluetooth-ui-toggle-trusted
  "B" #'ecc-bluetooth-ui-toggle-blocked
  "x" #'ecc-bluetooth-ui-remove
  "g" #'ecc-bluetooth-ui-refresh)

(define-derived-mode ecc-bluetooth-detail-mode special-mode "ecc-BT-Device"
  "Major mode describing one Bluetooth device.

\\{ecc-bluetooth-detail-mode-map}"
  (add-hook 'ecc-state-changed-functions #'ecc-bluetooth-ui--on-change)
  (add-hook 'kill-buffer-hook #'ecc-bluetooth-ui--cleanup nil t))

(defun ecc-bluetooth-ui--render-detail ()
  "Redraw the current detail buffer from the cache."
  (let ((dev (ecc-bluetooth-find-device ecc-bluetooth-ui--device))
        (inhibit-read-only t)
        (pos (point)))
    (erase-buffer)
    (if (null dev)
        (insert "This device is no longer known to the adapter.\n")
      (let ((op (ecc-bluetooth-busy (ecc-bluetooth-device-id dev)))
            (yes-no (lambda (v) (if v "yes" "no"))))
        (insert (propertize (ecc-bluetooth-device-label dev) 'face 'bold) "\n\n")
        (pcase-dolist (`(,label . ,value)
                       `(("Address" . ,(ecc-bluetooth-device-address dev))
                         ("Type" . ,(ecc-bluetooth-device-kind dev))
                         ("State" . ,(if op (format "%s..." op)
                                       (ecc-bluetooth-device-state dev)))
                         ("Paired" . ,(funcall yes-no (ecc-bluetooth-device-paired dev)))
                         ("Trusted" . ,(funcall yes-no (ecc-bluetooth-device-trusted dev)))
                         ("Blocked" . ,(funcall yes-no (ecc-bluetooth-device-blocked dev)))
                         ("Battery" . ,(ecc-bluetooth-format-battery dev))
                         ("Signal" . ,(let ((r (ecc-bluetooth-device-rssi dev)))
                                        (if r (format "%d dBm" r) "")))))
          (unless (member value '(nil ""))
            (insert (format "  %-9s %s\n" (concat label ":") value))))
        (let ((err (ecc-state-get 'bluetooth 'error)))
          (when err
            (insert "\n" (propertize (format "Last error: %s" err) 'face 'error) "\n")))
        (insert "\n"
                (substitute-command-keys
                 "\\<ecc-bluetooth-detail-mode-map>\\[ecc-bluetooth-ui-connect] connect  \
\\[ecc-bluetooth-ui-disconnect] disconnect  \\[ecc-bluetooth-ui-pair] pair  \
\\[ecc-bluetooth-ui-toggle-trusted] trust  \\[ecc-bluetooth-ui-toggle-blocked] block  \
\\[ecc-bluetooth-ui-remove] forget")
                "\n")))
    (goto-char (min pos (point-max)))))

(defun ecc-bluetooth-ui-describe (&optional device)
  "Show a detail buffer for DEVICE (default: the device at point)."
  (interactive)
  (let* ((id (or device (ecc-bluetooth-ui--at-point)))
         (dev (ecc-bluetooth-find-device id))
         (buf (get-buffer-create
               (format "*ecc-bluetooth: %s*"
                       (if dev (ecc-bluetooth-device-label dev) id)))))
    (with-current-buffer buf
      (unless (derived-mode-p 'ecc-bluetooth-detail-mode)
        (ecc-bluetooth-detail-mode)
        (ecc-bluetooth-watch buf))
      (setq ecc-bluetooth-ui--device id)
      (ecc-bluetooth-ui--render-detail))
    (pop-to-buffer buf)))

;;;###autoload (autoload 'ecc-bluetooth "ecc" nil t)
(defun ecc-bluetooth ()
  "Show the Bluetooth devices buffer."
  (interactive)
  (let ((buf (get-buffer ecc-bluetooth-ui--buffer)))
    (unless buf
      (setq buf (get-buffer-create ecc-bluetooth-ui--buffer))
      (with-current-buffer buf
        (ecc-bluetooth-mode)
        (ecc-bluetooth-ui--render)))
    (pop-to-buffer buf)))

(provide 'ecc-bluetooth-ui)
;;; ecc-bluetooth-ui.el ends here
