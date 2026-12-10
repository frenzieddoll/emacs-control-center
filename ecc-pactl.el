;;; ecc-pactl.el --- pactl audio backend  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Audio backend using `pactl', which works with both PulseAudio and
;; PipeWire (through pipewire-pulse).  Device lists are read from the
;; JSON output of `pactl -f json'; events come from `pactl subscribe'.

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-process)
(require 'ecc-audio)

(defun ecc-pactl--noun (kind)
  "Return the pactl object noun for KIND."
  (pcase kind ('output "sink") ('input "source")))

(defun ecc-pactl--target (kind device)
  "Return the pactl target for DEVICE of KIND."
  (or device (pcase kind
               ('output "@DEFAULT_SINK@")
               ('input "@DEFAULT_SOURCE@"))))

(defun ecc-pactl--volume (entry)
  "Return the mean channel volume of ENTRY in percent."
  (let ((values (mapcar (lambda (ch)
                          (string-to-number
                           (or (alist-get 'value_percent (cdr ch)) "0")))
                        (alist-get 'volume entry))))
    (if values (round (/ (apply #'+ values) (float (length values)))) 0)))

(defun ecc-pactl--monitor-p (kind entry)
  "Return non-nil if ENTRY of KIND is a monitor source."
  (and (eq kind 'input)
       (or (equal (alist-get 'device.class (alist-get 'properties entry))
                  "monitor")
           (string-suffix-p ".monitor" (or (alist-get 'name entry) "")))))

(defun ecc-pactl-parse-devices (kind entries default-name)
  "Convert pactl JSON ENTRIES of KIND to `ecc-audio-device' objects.
DEFAULT-NAME is the name of the current default device."
  (mapcar (lambda (e)
            (let ((name (alist-get 'name e)))
              (ecc-audio-device-create
               :name name
               :description (alist-get 'description e)
               :kind kind
               :volume (ecc-pactl--volume e)
               :mute (and (alist-get 'mute e) t)
               :default-p (equal name default-name)
               :monitor-p (ecc-pactl--monitor-p kind e))))
          entries))

(defun ecc-pactl--list-devices (kind callback)
  "List devices of KIND and call CALLBACK with a result."
  (let ((noun (ecc-pactl--noun kind)))
    (ecc-process-run
     "pactl" (list (format "get-default-%s" noun))
     (lambda (r)
       (if (not (ecc-ok-p r))
           (funcall callback r)
         (let ((default (string-trim (ecc-result-value r))))
           (ecc-process-run-json
            "pactl" (list "-f" "json" "list" (concat noun "s"))
            (lambda (r2)
              (funcall callback
                       (if (ecc-ok-p r2)
                           (ecc-ok (ecc-pactl-parse-devices
                                    kind (ecc-result-value r2) default))
                         r2))))))))))

(defun ecc-pactl--simple (args callback)
  "Run pactl with ARGS and report success or failure to CALLBACK."
  (ecc-process-run "pactl" args
                   (lambda (r)
                     (funcall callback (if (ecc-ok-p r) (ecc-ok nil "pactl") r)))))

(defun ecc-pactl--set-volume (kind device percent callback)
  "Set DEVICE of KIND to PERCENT and call CALLBACK."
  (ecc-pactl--simple
   (list (format "set-%s-volume" (ecc-pactl--noun kind))
         (ecc-pactl--target kind device)
         (format "%d%%" percent))
   callback))

(defun ecc-pactl--change-volume (kind device delta callback)
  "Change DEVICE of KIND by DELTA percent and call CALLBACK."
  (ecc-pactl--simple
   (list (format "set-%s-volume" (ecc-pactl--noun kind))
         (ecc-pactl--target kind device)
         (format "%+d%%" delta))
   callback))

(defun ecc-pactl--set-mute (kind device state callback)
  "Set mute STATE of DEVICE of KIND and call CALLBACK."
  (ecc-pactl--simple
   (list (format "set-%s-mute" (ecc-pactl--noun kind))
         (ecc-pactl--target kind device)
         (pcase state ('toggle "toggle") ('nil "0") (_ "1")))
   callback))

(defun ecc-pactl--set-default (kind device callback)
  "Make DEVICE the default of KIND and call CALLBACK."
  (ecc-pactl--simple
   (list (format "set-default-%s" (ecc-pactl--noun kind)) device)
   callback))

(defconst ecc-pactl--event-regexp
  "\\`Event '[a-z]+' on \\(sink\\|source\\|server\\) "
  "Events that can change device lists or levels.")

(defun ecc-pactl--subscribe (handler)
  "Watch pactl events and call HANDLER for relevant ones."
  (ecc-process-watch "pactl" '("subscribe")
                     (lambda (line)
                       (when (string-match-p ecc-pactl--event-regexp line)
                         (funcall handler line)))))

(defun ecc-pactl--unsubscribe (proc)
  "Stop the event process PROC."
  (when (process-live-p proc) (delete-process proc)))

(ecc-register-backend
 (ecc-backend-create
  :name 'pactl
  :domain 'audio
  :available-p (lambda () (executable-find "pactl"))
  :capabilities '(list-devices volume relative-volume mute default-device events)
  :operations (list :list-devices #'ecc-pactl--list-devices
                    :set-volume #'ecc-pactl--set-volume
                    :change-volume #'ecc-pactl--change-volume
                    :set-mute #'ecc-pactl--set-mute
                    :set-default #'ecc-pactl--set-default)
  :subscribe #'ecc-pactl--subscribe
  :unsubscribe #'ecc-pactl--unsubscribe))

(provide 'ecc-pactl)
;;; ecc-pactl.el ends here
