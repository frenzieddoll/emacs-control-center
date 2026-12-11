;;; ecc-audio-ui.el --- Audio detail buffer  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `ecc-audio' shows output and input devices in a tabulated list.
;; The buffer only renders cached state; every change goes through the
;; audio API and the buffer re-renders when the real state is read back.

;;; Code:

(require 'cl-lib)
(require 'tabulated-list)
(require 'ecc-core)
(require 'ecc-audio)

(defconst ecc-audio-ui--buffer "*ecc-audio*")

(defvar-keymap ecc-audio-mode-map
  :parent tabulated-list-mode-map
  "RET" #'ecc-audio-ui-set-default
  "d"   #'ecc-audio-ui-set-default
  "+"   #'ecc-audio-ui-increase
  "="   #'ecc-audio-ui-increase
  "-"   #'ecc-audio-ui-decrease
  "v"   #'ecc-audio-ui-set-volume
  "m"   #'ecc-audio-ui-toggle-mute
  "M"   #'ecc-audio-ui-toggle-monitors
  "g"   #'ecc-audio-ui-refresh)

(define-derived-mode ecc-audio-mode tabulated-list-mode "ecc-Audio"
  "Major mode listing audio devices.

\\{ecc-audio-mode-map}"
  (setq tabulated-list-format
        [("" 1 t)
         ("Kind" 7 t)
         ("Volume" 34 nil)
         ("Device" 0 t)])
  (setq tabulated-list-padding 1)
  (setq tabulated-list-sort-key nil)
  (tabulated-list-init-header)
  (add-hook 'ecc-state-changed-functions #'ecc-audio-ui--on-change)
  (add-hook 'kill-buffer-hook #'ecc-audio-ui--cleanup nil t)
  (ecc-audio-watch 'ecc-audio-ui))

(defun ecc-audio-ui--cleanup ()
  "Release subscriptions held by the audio buffer."
  (remove-hook 'ecc-state-changed-functions #'ecc-audio-ui--on-change)
  (ecc-audio-unwatch 'ecc-audio-ui))

(defun ecc-audio-ui--on-change (domain _key _value)
  "Re-render the audio buffer when DOMAIN is `audio'."
  (when (eq domain 'audio)
    (let ((buf (get-buffer ecc-audio-ui--buffer)))
      (when (buffer-live-p buf)
        (with-current-buffer buf (ecc-audio-ui--render))))))

(defun ecc-audio-ui--entry (dev)
  "Return a tabulated list entry for DEV."
  (list (cons (ecc-audio-device-kind dev) (ecc-audio-device-name dev))
        (vector (if (ecc-audio-device-default-p dev) "*" " ")
                (capitalize (symbol-name (ecc-audio-device-kind dev)))
                (ecc-audio-format-volume dev)
                (propertize (ecc-audio-device-label dev)
                            'help-echo (ecc-audio-device-name dev)))))

(defun ecc-audio-ui--render ()
  "Redraw the device list from the cache."
  (let ((devs (append (ecc-audio-devices 'output)
                      (ecc-audio-devices 'input)))
        (err (or (ecc-state-get 'audio 'list-error)
                 (ecc-state-get 'audio 'error))))
    (setq tabulated-list-entries
          (mapcar #'ecc-audio-ui--entry
                  (cl-remove-if-not #'ecc-audio--visible-p devs)))
    (setq header-line-format
          (cond (err (propertize (format " Error: %s" err) 'face 'error))
                ((null devs)
                 (format " %s" (or (ecc-backend-unavailable-reason 'audio)
                                   "Loading...")))
                (t nil)))
    (unless header-line-format
      (tabulated-list-init-header))
    (tabulated-list-print t)))

(defun ecc-audio-ui--at-point ()
  "Return (KIND . NAME) for the device at point."
  (or (tabulated-list-get-id) (user-error "No device at point")))

(defun ecc-audio-ui--report (result)
  "Echo RESULT if it failed."
  (unless (ecc-ok-p result)
    (message "ecc: %s" (ecc-result-describe result))))

(defun ecc-audio-ui-set-default ()
  "Make the device at point the default of its kind."
  (interactive)
  (pcase-let ((`(,kind . ,name) (ecc-audio-ui--at-point)))
    (ecc-audio-set-default kind name #'ecc-audio-ui--report)))

(defun ecc-audio-ui-increase (&optional step)
  "Raise the volume of the device at point by STEP."
  (interactive "P")
  (pcase-let ((`(,kind . ,name) (ecc-audio-ui--at-point)))
    (ecc-audio-change-volume (if step (prefix-numeric-value step)
                               ecc-audio-volume-step)
                             kind name #'ecc-audio-ui--report)))

(defun ecc-audio-ui-decrease (&optional step)
  "Lower the volume of the device at point by STEP."
  (interactive "P")
  (pcase-let ((`(,kind . ,name) (ecc-audio-ui--at-point)))
    (ecc-audio-change-volume (- (if step (prefix-numeric-value step)
                                  ecc-audio-volume-step))
                             kind name #'ecc-audio-ui--report)))

(defun ecc-audio-ui-set-volume (percent)
  "Set the volume of the device at point to PERCENT."
  (interactive (list (read-number "Volume (%): ")))
  (pcase-let ((`(,kind . ,name) (ecc-audio-ui--at-point)))
    (ecc-audio-set-volume percent kind name #'ecc-audio-ui--report)))

(defun ecc-audio-ui-toggle-mute ()
  "Toggle mute of the device at point."
  (interactive)
  (pcase-let ((`(,kind . ,name) (ecc-audio-ui--at-point)))
    (ecc-audio-set-mute 'toggle kind name #'ecc-audio-ui--report)))

(defun ecc-audio-ui-toggle-monitors ()
  "Toggle the display of monitor sources in this buffer."
  (interactive)
  (setq-local ecc-audio-show-monitors (not ecc-audio-show-monitors))
  (ecc-audio-ui--render))

(defun ecc-audio-ui-refresh ()
  "Re-read devices from the backend."
  (interactive)
  (ecc-audio-refresh #'ecc-audio-ui--report))

;;;###autoload (autoload 'ecc-audio "ecc" nil t)
(defun ecc-audio ()
  "Show the audio devices buffer."
  (interactive)
  (let ((buf (get-buffer ecc-audio-ui--buffer)))
    (unless buf
      (setq buf (get-buffer-create ecc-audio-ui--buffer))
      (with-current-buffer buf
        (ecc-audio-mode)
        (ecc-audio-ui--render)))
    (pop-to-buffer buf)))

(provide 'ecc-audio-ui)
;;; ecc-audio-ui.el ends here
