;;; ecc-hydra.el --- Remote-control style Hydras  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Package-Requires: ((hydra "0.15"))

;;; Commentary:

;; Optional front end.  It is only loaded when `hydra' is installed;
;; the rest of ecc works without it.  While a Hydra is open its hint is
;; re-drawn whenever the backend reports the real state, so the volume
;; shown is the one actually applied.

;;; Code:

(require 'hydra)
(require 'ecc-core)
(require 'ecc-audio)

(declare-function ecc-audio "ecc-audio-ui")

(defvar ecc-hydra--active nil
  "Symbol of the ecc Hydra currently open, or nil.")

(defun ecc-hydra--open (name)
  "Note that Hydra NAME was opened."
  (setq ecc-hydra--active name)
  (ecc-audio-watch 'ecc-hydra))

(defun ecc-hydra--close ()
  "Note that the ecc Hydra was closed."
  (setq ecc-hydra--active nil)
  (ecc-audio-unwatch 'ecc-hydra))

(defun ecc-hydra--inhibit-feedback ()
  "Return non-nil while an ecc Hydra shows the state itself."
  (and ecc-hydra--active hydra-curr-map t))

(add-hook 'ecc-feedback-inhibit-functions #'ecc-hydra--inhibit-feedback)

(defun ecc-hydra--redisplay (domain _key _value)
  "Redraw the open Hydra's hint after a DOMAIN state change."
  (when (and (eq domain 'audio) ecc-hydra--active hydra-curr-map)
    (let ((hint (intern-soft (format "%s/hint" ecc-hydra--active))))
      (when (and hint (boundp hint))
        (hydra-show-hint (symbol-value hint) ecc-hydra--active)))))

(add-hook 'ecc-state-changed-functions #'ecc-hydra--redisplay)

(defun ecc-hydra--escape (string)
  "Escape `%' in STRING.
Hydra's display functions (`lv-message', `message') pass the
evaluated hint to `format' again, so literal percent signs must be
doubled."
  (string-replace "%" "%%" string))

(defun ecc-hydra--audio-line (kind)
  "Return the status line of KIND for Hydra hints."
  (ecc-hydra--escape (ecc-audio-status kind)))

(defhydra ecc-audio-hydra (:color red :hint nil
                           :body-pre (ecc-hydra--open 'ecc-audio-hydra)
                           :post (ecc-hydra--close))
  "
 Audio Remote
 Out: %s(ecc-hydra--audio-line 'output)
 In:  %s(ecc-hydra--audio-line 'input)

 _+_: Raise     _o_: Output device    _M_: Mute input
 _-_: Lower     _i_: Input device     _s_: Detailed settings
 _m_: Mute      _q_: Quit
"
  ("+" ecc-audio-increase)
  ("=" ecc-audio-increase)
  ("-" ecc-audio-decrease)
  ("m" ecc-audio-toggle-mute)
  ("M" ecc-audio-toggle-input-mute)
  ("o" ecc-audio-select-output :color blue)
  ("i" ecc-audio-select-input :color blue)
  ("s" ecc-audio :color blue)
  ("q" nil :color blue))

(defhydra ecc-remote-hydra (:color blue :hint nil)
  "
 Desktop Remote

 _a_: Audio
 _q_: Quit
"
  ("a" ecc-audio-hydra/body)
  ("q" nil))

(provide 'ecc-hydra)
;;; ecc-hydra.el ends here
