;;; ecc-hydra.el --- Remote-control style Hydras  -*- lexical-binding: t; byte-compile-docstring-max-column: 100; no-byte-compile: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Optional front end.  It is only loaded when `hydra' (0.15 or later)
;; is installed, which is why hydra is not a package dependency.  The
;; file is not byte-compiled, so installing ecc without hydra causes
;; no compile error and installing hydra later needs no recompilation;
;; the rest of ecc works without it.  While a Hydra is open its hint is
;; re-drawn whenever the backend reports the real state, so the values
;; shown are the ones actually applied.

;;; Code:

(require 'hydra)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-audio)
(require 'ecc-brightness)
(require 'ecc-bluetooth)

(declare-function ecc "ecc-dashboard")
(declare-function ecc-audio "ecc-audio-ui")
(declare-function ecc-brightness "ecc-brightness-ui")
(declare-function ecc-bluetooth "ecc-bluetooth-ui")

(defvar ecc-hydra--active nil
  "Symbol of the ecc Hydra currently open, or nil.")

(defvar ecc-hydra--domains nil
  "Domains watched for the open Hydra.")

(defun ecc-hydra--open (name &rest domains)
  "Note that Hydra NAME was opened and watch DOMAINS."
  (unless (equal domains ecc-hydra--domains)
    (ecc-hydra--unwatch-all))
  (setq ecc-hydra--active name
        ecc-hydra--domains domains)
  (dolist (d domains)
    (pcase d
      ('audio (ecc-audio-watch 'ecc-hydra))
      ('brightness (ecc-brightness-watch 'ecc-hydra))
      ('bluetooth (ecc-bluetooth-watch 'ecc-hydra)))))

(defun ecc-hydra--unwatch-all ()
  "Stop every watch held by the Hydra front end."
  (dolist (d ecc-hydra--domains)
    (ecc-unwatch d 'ecc-hydra))
  (setq ecc-hydra--domains nil))

(defun ecc-hydra--close ()
  "Note that the ecc Hydra was closed."
  (setq ecc-hydra--active nil)
  (ecc-hydra--unwatch-all))

(defun ecc-hydra--inhibit-feedback ()
  "Return non-nil while an ecc Hydra shows the state itself."
  (and ecc-hydra--active hydra-curr-map t))

(add-hook 'ecc-feedback-inhibit-functions #'ecc-hydra--inhibit-feedback)

(defun ecc-hydra--redisplay (domain _key _value)
  "Redraw the open Hydra's hint after a DOMAIN state change."
  (when (and ecc-hydra--active hydra-curr-map
             (memq domain ecc-hydra--domains))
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

(defun ecc-hydra--brightness-line ()
  "Return the brightness status line for Hydra hints."
  (ecc-hydra--escape (ecc-brightness-status)))

(defun ecc-hydra--bluetooth-line ()
  "Return the Bluetooth status line for Hydra hints."
  (ecc-hydra--escape (ecc-bluetooth-status)))

(defhydra ecc-audio-hydra (:color red :hint nil
                           :body-pre (ecc-hydra--open 'ecc-audio-hydra 'audio)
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

(defhydra ecc-brightness-hydra (:color red :hint nil
                                :body-pre (ecc-hydra--open 'ecc-brightness-hydra
                                                           'brightness)
                                :post (ecc-hydra--close))
  "
 Brightness Remote
 %s(ecc-hydra--brightness-line)

 _+_: Raise     _v_: Set value
 _-_: Lower     _s_: Detailed settings
 _q_: Quit
"
  ("+" ecc-brightness-increase)
  ("=" ecc-brightness-increase)
  ("-" ecc-brightness-decrease)
  ("v" ecc-brightness-set-percent)
  ("s" ecc-brightness :color blue)
  ("q" nil :color blue))

(defhydra ecc-bluetooth-hydra (:color red :hint nil
                               :body-pre (ecc-hydra--open 'ecc-bluetooth-hydra
                                                          'bluetooth)
                               :post (ecc-hydra--close))
  "
 Bluetooth Remote
 %s(ecc-hydra--bluetooth-line)

 _o_: Power on/off   _c_: Connect      _s_: Detailed settings
 _S_: Scan           _d_: Disconnect   _q_: Quit
"
  ("o" ecc-bluetooth-toggle-power)
  ("S" ecc-bluetooth-toggle-scan)
  ("c" ecc-bluetooth-connect-device :color blue)
  ("d" ecc-bluetooth-disconnect-device :color blue)
  ("s" ecc-bluetooth :color blue)
  ("q" nil :color blue))

(defhydra ecc-remote-hydra (:color blue :hint nil
                            :body-pre (ecc-hydra--open 'ecc-remote-hydra
                                                       'audio 'brightness
                                                       'bluetooth)
                            :post (ecc-hydra--close))
  "
 Desktop Remote
 Audio:      %s(ecc-hydra--audio-line 'output)
 Brightness: %s(ecc-hydra--brightness-line)
 Bluetooth:  %s(ecc-hydra--bluetooth-line)

 _a_: Audio       _b_: Brightness   _t_: Bluetooth
 _s_: Settings    _q_: Quit
"
  ("a" ecc-audio-hydra/body)
  ("b" ecc-brightness-hydra/body)
  ("t" ecc-bluetooth-hydra/body)
  ("s" ecc)
  ("q" nil))

(provide 'ecc-hydra)
;;; ecc-hydra.el ends here
