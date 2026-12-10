;;; ecc-brightnessctl.el --- brightnessctl brightness backend  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Backlight control through the `brightnessctl' command.  Its
;; machine-readable listing has one line per device:
;;   NAME,CLASS,CURRENT,PERCENT%,MAX

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-process)
(require 'ecc-brightness)

(defun ecc-brightnessctl-parse (output)
  "Parse brightnessctl machine-readable OUTPUT into devices."
  (delq nil
        (mapcar
         (lambda (line)
           (pcase (split-string line ",")
             (`(,name ,class ,cur ,_pct ,max . ,_)
              (let ((value (string-to-number cur))
                    (max (string-to-number max)))
                (when (equal class "backlight")
                  (ecc-brightness-device-create
                   :name name :class class :value value :max max
                   :percent (ecc-brightness-percent value max)))))))
         (split-string output "\n" t))))

(defun ecc-brightnessctl--list (callback)
  "List backlight devices and call CALLBACK."
  (ecc-process-run
   "brightnessctl" '("--list" "--machine-readable" "--class=backlight")
   (lambda (r)
     (funcall callback
              (if (ecc-ok-p r)
                  (ecc-ok (ecc-brightnessctl-parse (ecc-result-value r)))
                r)))))

(defun ecc-brightnessctl--run (device value callback)
  "Set DEVICE to the brightnessctl VALUE expression and call CALLBACK."
  (ecc-process-run
   "brightnessctl" (list "--quiet" (concat "--device=" device) "set" value)
   (lambda (r)
     (funcall callback (if (ecc-ok-p r) (ecc-ok nil device) r)))))

(defun ecc-brightnessctl--set (device percent callback)
  "Set DEVICE to PERCENT and call CALLBACK."
  (ecc-brightnessctl--run device (format "%d%%" percent) callback))

(defun ecc-brightnessctl--change (device delta callback)
  "Change DEVICE by DELTA percent and call CALLBACK."
  (ecc-brightnessctl--run device
                          (format "%d%%%s" (abs delta) (if (< delta 0) "-" "+"))
                          callback))

(ecc-register-backend
 (ecc-backend-create
  :name 'brightnessctl
  :domain 'brightness
  :available-p (lambda () (executable-find "brightnessctl"))
  :capabilities '(list-devices brightness relative-brightness)
  :operations (list :list-devices #'ecc-brightnessctl--list
                    :set-brightness #'ecc-brightnessctl--set
                    :change-brightness #'ecc-brightnessctl--change)))

(provide 'ecc-brightnessctl)
;;; ecc-brightnessctl.el ends here
