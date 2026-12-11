;;; ecc.el --- Emacs control center for Linux desktop services  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.1.0
;; URL: https://github.com/frenzieddoll/emacs-control-center
;; Package-Requires: ((emacs "29.1"))
;; Keywords: hardware, convenience

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A window-manager independent front end for Linux desktop services:
;; an Elisp API, Hydra remote controls and detail buffers.  External
;; backends (pactl, ...) own the real state; Emacs requests changes
;; and displays what the backend reports back.
;;
;; Suggested setup:
;;
;;   (require 'ecc)
;;   (keymap-global-set "C-c d" #'ecc-remote)
;;   (keymap-global-set "C-c s" #'ecc)

;;; Code:

(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-dashboard)
(require 'ecc-audio)
(require 'ecc-pactl)
(require 'ecc-brightness)
(require 'ecc-brightnessctl)
(require 'ecc-logind)
(require 'ecc-appearance)
(require 'ecc-gsettings)
(require 'ecc-gtk)
(require 'ecc-qtct)
(require 'ecc-bluetooth)
(require 'ecc-bluez)
(require 'ecc-storage)
(require 'ecc-udisks)

(declare-function ecc-remote-hydra/body "ecc-hydra")
(declare-function ecc-audio-hydra/body "ecc-hydra")
(declare-function ecc-brightness-hydra/body "ecc-hydra")
(declare-function ecc-bluetooth-hydra/body "ecc-hydra")

(autoload 'ecc-audio "ecc-audio-ui" "Show the audio devices buffer." t)
(autoload 'ecc-brightness "ecc-brightness-ui" "Show the brightness buffer." t)
(autoload 'ecc-appearance "ecc-appearance-ui" "Show the appearance buffer." t)
(autoload 'ecc-bluetooth "ecc-bluetooth-ui" "Show the Bluetooth buffer." t)
(autoload 'ecc-storage "ecc-storage-ui" "Show the removable storage buffer." t)

(ecc-define-module
 :name "Appearance" :key "a" :domain 'appearance
 :description "GTK / Qt / Font / Icon / Cursor"
 :command #'ecc-appearance
 :status #'ecc-appearance-status
 :watch #'ecc-appearance-watch :unwatch #'ecc-appearance-unwatch)

(ecc-define-module
 :name "Audio" :key "s" :domain 'audio
 :description "Output / Input devices"
 :command #'ecc-audio
 :status (lambda () (ecc-audio-status 'output))
 :watch #'ecc-audio-watch :unwatch #'ecc-audio-unwatch)

(ecc-define-module
 :name "Brightness" :key "l" :domain 'brightness
 :description "Backlight"
 :command #'ecc-brightness
 :status #'ecc-brightness-status
 :watch #'ecc-brightness-watch :unwatch #'ecc-brightness-unwatch)

(ecc-define-module
 :name "Bluetooth" :key "b" :domain 'bluetooth
 :description "Adapter / Devices"
 :command #'ecc-bluetooth
 :status #'ecc-bluetooth-status
 :watch #'ecc-bluetooth-watch :unwatch #'ecc-bluetooth-unwatch)

(ecc-define-module
 :name "Storage" :key "m" :domain 'storage
 :description "Removable media"
 :command #'ecc-storage
 :status #'ecc-storage-status
 :watch #'ecc-storage-watch :unwatch #'ecc-storage-unwatch)

(defun ecc--require-hydra ()
  "Load the Hydra front end or signal a user error."
  (unless (and (require 'hydra nil t) (require 'ecc-hydra nil t))
    (user-error "The Hydra front end needs the `hydra' package")))

;;;###autoload
(defun ecc-remote ()
  "Open the Desktop Remote Hydra."
  (interactive)
  (ecc--require-hydra)
  (ecc-remote-hydra/body))

;;;###autoload
(defun ecc-audio-remote ()
  "Open the Audio Remote Hydra."
  (interactive)
  (ecc--require-hydra)
  (ecc-audio-hydra/body))

;;;###autoload
(defun ecc-bluetooth-remote ()
  "Open the Bluetooth Remote Hydra."
  (interactive)
  (ecc--require-hydra)
  (ecc-bluetooth-hydra/body))

;;;###autoload
(defun ecc-brightness-remote ()
  "Open the Brightness Remote Hydra."
  (interactive)
  (ecc--require-hydra)
  (ecc-brightness-hydra/body))

(provide 'ecc)
;;; ecc.el ends here
