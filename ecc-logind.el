;;; ecc-logind.el --- sysfs + systemd-logind brightness backend  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Reads backlight levels from sysfs and changes them through the
;; logind D-Bus method Session.SetBrightness, which lets the user of
;; the active session adjust the backlight without extra privileges
;; or external commands.

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-brightness)

(declare-function dbus-call-method "dbus")
(declare-function dbus-ping "dbus")

(defvar ecc-logind-backlight-directory "/sys/class/backlight"
  "Directory listing backlight devices.  Tests point it elsewhere.")

(defconst ecc-logind--service "org.freedesktop.login1")
(defconst ecc-logind--session-path "/org/freedesktop/login1/session/auto")
(defconst ecc-logind--session-interface "org.freedesktop.login1.Session")

(defun ecc-logind--read-number (file)
  "Return the integer stored in FILE, or nil."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (string-to-number (buffer-string)))))

(defun ecc-logind-read-devices ()
  "Return the backlight devices found in `ecc-logind-backlight-directory'."
  (when (file-directory-p ecc-logind-backlight-directory)
    (delq nil
          (mapcar
           (lambda (name)
             (let* ((dir (expand-file-name name ecc-logind-backlight-directory))
                    (max (ecc-logind--read-number
                          (expand-file-name "max_brightness" dir)))
                    ;; brightness is the requested level; actual_brightness
                    ;; may lag or be absent on some drivers.
                    (value (ecc-logind--read-number
                            (expand-file-name "brightness" dir))))
               (when (and max value)
                 (ecc-brightness-device-create
                  :name name :class "backlight" :value value :max max
                  :percent (ecc-brightness-percent value max)))))
           (sort (directory-files ecc-logind-backlight-directory nil
                                  "\\`[^.]")
                 #'string<)))))

(defun ecc-logind--available-p ()
  "Return non-nil if this backend can be used."
  (and (featurep 'dbusbind)
       (require 'dbus nil t)
       (ecc-logind-read-devices)
       (dbus-ping :system ecc-logind--service 500)))

(defun ecc-logind--list (callback)
  "List devices and call CALLBACK."
  (funcall callback
           (condition-case e
               (ecc-ok (ecc-logind-read-devices))
             (file-error (ecc-fail 'error (error-message-string e))))))

(defun ecc-logind--set (device percent callback)
  "Set DEVICE to PERCENT through logind and call CALLBACK."
  (let ((dev (cl-find device (ecc-logind-read-devices)
                      :key #'ecc-brightness-device-name :test #'equal)))
    (funcall
     callback
     (if (null dev)
         (ecc-fail 'error "device not found" device)
       (condition-case e
           (progn
             (dbus-call-method
              :system ecc-logind--service ecc-logind--session-path
              ecc-logind--session-interface "SetBrightness"
              :timeout 2000
              "backlight" device
              :uint32 (ecc-brightness-value
                       percent (ecc-brightness-device-max dev)))
             (ecc-ok nil device))
         (dbus-error
          (ecc-fail 'error (error-message-string e) device)))))))

(ecc-register-backend
 (ecc-backend-create
  :name 'logind
  :domain 'brightness
  :available-p #'ecc-logind--available-p
  :capabilities '(list-devices brightness)
  :operations (list :list-devices #'ecc-logind--list
                    :set-brightness #'ecc-logind--set)))

(provide 'ecc-logind)
;;; ecc-logind.el ends here
