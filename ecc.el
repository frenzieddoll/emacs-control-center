;;; ecc.el --- Emacs control center for Linux desktop services  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Version: 0.1.0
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
;;   (keymap-global-set "C-c s" #'ecc-audio)

;;; Code:

(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-audio)
(require 'ecc-pactl)

(declare-function ecc-remote-hydra/body "ecc-hydra")
(declare-function ecc-audio-hydra/body "ecc-hydra")

(defun ecc--require-hydra ()
  "Load the Hydra front end or signal a user error."
  (unless (require 'ecc-hydra nil t)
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

(autoload 'ecc-audio "ecc-audio-ui" "Show the audio devices buffer." t)

(provide 'ecc)
;;; ecc.el ends here
