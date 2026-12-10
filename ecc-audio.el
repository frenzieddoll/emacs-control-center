;;; ecc-audio.el --- Audio domain for emacs-control-center  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Domain API for audio output and input devices.  The backend owns the
;; real state; this module validates requests, serializes operations
;; per device kind, enforces the volume limit and keeps a presentation
;; cache in sync.
;;
;; KIND is `output' or `input'.  A DEVICE is identified by its backend
;; name (a string); nil means the current default device.
;;
;; Backend operations (all take a trailing callback):
;;   :list-devices  KIND                -> list of `ecc-audio-device'
;;   :set-volume    KIND DEVICE PERCENT
;;   :change-volume KIND DEVICE DELTA
;;   :set-mute      KIND DEVICE STATE   (STATE is t, nil or `toggle')
;;   :set-default   KIND DEVICE

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)

(defgroup ecc-audio nil
  "Audio control."
  :group 'ecc
  :prefix "ecc-audio-")

(defcustom ecc-audio-backend nil
  "Audio backend to use, or nil to detect one automatically."
  :type '(choice (const :tag "Auto detect" nil) symbol))

(defcustom ecc-audio-volume-step 5
  "Percentage points used by the increase and decrease commands."
  :type 'natnum)

(defcustom ecc-audio-max-volume 100
  "Upper limit in percent for volume changes made through ecc."
  :type 'natnum)

(defcustom ecc-audio-show-monitors nil
  "Non-nil means list monitor sources among input devices.
The current default input is always listed."
  :type 'boolean)

(defcustom ecc-audio-refresh-delay 0.05
  "Seconds to coalesce bursts of backend change events."
  :type 'number)

(cl-defstruct (ecc-audio-device (:constructor ecc-audio-device-create)
                                (:copier nil))
  "An audio device as reported by a backend."
  name description kind volume mute default-p monitor-p)

(defun ecc-audio--check-kind (kind)
  "Signal unless KIND is a valid device kind."
  (unless (memq kind '(output input))
    (signal 'ecc-invalid-argument (list "kind must be output or input" kind))))

(defun ecc-audio--queue (kind)
  "Return the queue key for KIND."
  (format "audio:%s" kind))

(defun ecc-audio--clamp (percent)
  "Clamp PERCENT to the range 0..`ecc-audio-max-volume'."
  (max 0 (min ecc-audio-max-volume (round percent))))

(defun ecc-audio--find (devices device)
  "Return the entry of DEVICES named DEVICE, or the default if DEVICE is nil."
  (if device
      (cl-find device devices :key #'ecc-audio-device-name :test #'equal)
    (cl-find-if #'ecc-audio-device-default-p devices)))

;;;; State

(defun ecc-audio-devices (kind)
  "Return the cached devices of KIND."
  (ecc-state-get 'audio kind))

(defun ecc-audio-default (kind)
  "Return the cached default device of KIND, or nil."
  (ecc-audio--find (ecc-audio-devices kind) nil))

(defun ecc-audio--visible-p (dev)
  "Return non-nil if DEV should be presented to the user."
  (or ecc-audio-show-monitors
      (not (ecc-audio-device-monitor-p dev))
      (ecc-audio-device-default-p dev)))

(defun ecc-audio-list-devices (kind callback)
  "Fetch the devices of KIND and call CALLBACK with a result.
The cache is updated only if no newer request was issued meanwhile."
  (ecc-audio--check-kind kind)
  (let* ((key (cons 'audio kind))
         (gen (ecc-next-generation key)))
    (ecc-backend-call
     'audio :list-devices
     (lambda (result)
       (cond
        ((not (ecc-ok-p result))
         (ecc-state-put 'audio 'list-error (ecc-result-describe result)))
        ((ecc-current-generation-p key gen)
         (ecc-state-put 'audio 'list-error nil)
         (ecc-state-put 'audio kind (ecc-result-value result))))
       (funcall callback result))
     kind)))

(defun ecc-audio-refresh (&optional callback)
  "Re-read output and input devices from the backend.
CALLBACK, if non-nil, is called with the output result."
  (ecc-audio-list-devices 'input #'ignore)
  (ecc-audio-list-devices 'output (or callback #'ignore)))

;;;; Operations

(defun ecc-audio--run (kind callback body)
  "Queue BODY for KIND, then refresh and pass its result to CALLBACK.
BODY is a function of one argument, a function to call with the
operation's result."
  (ecc-audio--check-kind kind)
  (ecc-queue-push
   (ecc-audio--queue kind)
   (lambda (done)
     (funcall body
              (lambda (result)
                (funcall done)
                ;; Keep the last operation failure visible until an
                ;; operation succeeds.
                (ecc-state-put 'audio 'error
                               (unless (ecc-ok-p result)
                                 (ecc-result-describe result)))
                ;; Always read back the real state, even after a failure.
                (ecc-audio-list-devices
                 kind
                 (lambda (_)
                   (when callback (funcall callback result)))))))))

(defun ecc-audio-set-volume (percent &optional kind device callback)
  "Set the volume of DEVICE of KIND to PERCENT.
KIND defaults to `output', DEVICE to the default device.  PERCENT is
clamped to 0..`ecc-audio-max-volume'."
  (unless (numberp percent)
    (signal 'ecc-invalid-argument (list "percent must be a number" percent)))
  (let ((kind (or kind 'output)))
    (ecc-audio--run
     kind callback
     (lambda (finish)
       (ecc-backend-call 'audio :set-volume finish
                         kind device (ecc-audio--clamp percent))))))

(defun ecc-audio-change-volume (delta &optional kind device callback)
  "Change the volume of DEVICE of KIND by DELTA percentage points.
The current volume is read inside the serialized job so that rapid
repeated requests respect `ecc-audio-max-volume'."
  (unless (numberp delta)
    (signal 'ecc-invalid-argument (list "delta must be a number" delta)))
  (let ((kind (or kind 'output)))
    (ecc-audio--run
     kind callback
     (lambda (finish)
       (ecc-backend-call
        'audio :list-devices
        (lambda (result)
          (let ((dev (and (ecc-ok-p result)
                          (ecc-audio--find (ecc-result-value result) device))))
            (cond
             ((not (ecc-ok-p result)) (funcall finish result))
             ((null dev)
              (funcall finish (ecc-fail 'error "device not found"
                                        (or device kind))))
             (t
              (let* ((current (ecc-audio-device-volume dev))
                     (name (ecc-audio-device-name dev))
                     (target (ecc-audio--clamp (+ current delta))))
                (cond
                 ((= target current) (funcall finish (ecc-ok current name)))
                 ;; Relative change when it cannot overshoot the limit.
                 ((and (= target (+ current delta))
                       (ecc-supports-p 'audio 'relative-volume))
                  (ecc-backend-call 'audio :change-volume finish
                                    kind name delta))
                 (t
                  (ecc-backend-call 'audio :set-volume finish
                                    kind name target))))))))
        kind)))))

(defun ecc-audio-set-mute (state &optional kind device callback)
  "Set mute of DEVICE of KIND to STATE: t, nil or `toggle'."
  (unless (memq state '(t nil toggle))
    (signal 'ecc-invalid-argument (list "state must be t, nil or toggle" state)))
  (let ((kind (or kind 'output)))
    (ecc-audio--run
     kind callback
     (lambda (finish)
       (ecc-backend-call 'audio :set-mute finish kind device state)))))

(defun ecc-audio-set-default (kind device &optional callback)
  "Make DEVICE the default device of KIND.
The device is checked to still exist right before the change,
because identifiers can change when devices reconnect.  Existing
streams are not moved."
  (unless (stringp device)
    (signal 'ecc-invalid-argument (list "device must be a string" device)))
  (ecc-audio--run
   kind callback
   (lambda (finish)
     (ecc-backend-call
      'audio :list-devices
      (lambda (result)
        (cond
         ((not (ecc-ok-p result)) (funcall finish result))
         ((not (ecc-audio--find (ecc-result-value result) device))
          (funcall finish (ecc-fail 'error "device no longer exists" device)))
         (t (ecc-backend-call 'audio :set-default finish kind device))))
      kind))))

;;;; Change events

(defvar ecc-audio--watchers nil
  "Owners currently interested in live updates.")
(defvar ecc-audio--subscription nil)
(defvar ecc-audio--refresh-timer nil)

(defun ecc-audio--schedule-refresh (&rest _)
  "Coalesce backend events into one refresh."
  (unless (timerp ecc-audio--refresh-timer)
    (setq ecc-audio--refresh-timer
          (run-at-time ecc-audio-refresh-delay nil
                       (lambda ()
                         (setq ecc-audio--refresh-timer nil)
                         (ecc-audio-refresh))))))

(defun ecc-audio-watch (owner)
  "Start live updates on behalf of OWNER (any object)."
  (unless ecc-audio--watchers
    (setq ecc-audio--subscription
          (ecc-subscribe 'audio #'ecc-audio--schedule-refresh)))
  (cl-pushnew owner ecc-audio--watchers :test #'equal)
  (ecc-audio-refresh))

(defun ecc-audio-unwatch (owner)
  "Stop live updates on behalf of OWNER."
  (setq ecc-audio--watchers (delete owner ecc-audio--watchers))
  (unless ecc-audio--watchers
    (ecc-unsubscribe ecc-audio--subscription)
    (setq ecc-audio--subscription nil)
    (when (timerp ecc-audio--refresh-timer)
      (cancel-timer ecc-audio--refresh-timer)
      (setq ecc-audio--refresh-timer nil))))

;;;; Presentation helpers

(defun ecc-audio-device-label (dev)
  "Return a human readable label for DEV."
  (or (ecc-audio-device-description dev) (ecc-audio-device-name dev)))

(defun ecc-audio-format-volume (dev &optional width)
  "Return DEV's volume as text with a bar of WIDTH cells."
  (let* ((vol (or (ecc-audio-device-volume dev) 0))
         (width (or width 20))
         (filled (min width (round (* width (/ vol 100.0))))))
    (format "%3d%% [%s%s]%s" vol
            (make-string filled ?#) (make-string (- width filled) ?-)
            (if (ecc-audio-device-mute dev) " MUTED" ""))))

(defun ecc-audio-status (&optional kind)
  "Return a one-line status string for the default device of KIND."
  (let ((dev (ecc-audio-default (or kind 'output))))
    (if dev
        (format "%s  %s" (ecc-audio-device-label dev)
                (ecc-audio-format-volume dev))
      (or (ecc-state-get 'audio 'list-error)
          (ecc-backend-unavailable-reason 'audio)
          "loading..."))))

(defun ecc-audio--feedback (kind)
  "Return a callback that echoes the status of KIND after an operation."
  (lambda (result)
    (if (ecc-ok-p result)
        (ecc-feedback "%s" (ecc-audio-status kind))
      (message "ecc: %s" (ecc-result-describe result)))))

;;;; Commands

;;;###autoload
(defun ecc-audio-increase (&optional step)
  "Raise the default output volume by STEP (default `ecc-audio-volume-step')."
  (interactive "P")
  (ecc-audio-change-volume (if step (prefix-numeric-value step)
                             ecc-audio-volume-step)
                           'output nil (ecc-audio--feedback 'output)))

;;;###autoload
(defun ecc-audio-decrease (&optional step)
  "Lower the default output volume by STEP (default `ecc-audio-volume-step')."
  (interactive "P")
  (ecc-audio-change-volume (- (if step (prefix-numeric-value step)
                                ecc-audio-volume-step))
                           'output nil (ecc-audio--feedback 'output)))

;;;###autoload
(defun ecc-audio-toggle-mute ()
  "Toggle mute of the default output."
  (interactive)
  (ecc-audio-set-mute 'toggle 'output nil (ecc-audio--feedback 'output)))

;;;###autoload
(defun ecc-audio-toggle-input-mute ()
  "Toggle mute of the default input."
  (interactive)
  (ecc-audio-set-mute 'toggle 'input nil (ecc-audio--feedback 'input)))

(defun ecc-audio--read-device (kind)
  "Read a device of KIND with completion and return its name."
  (let* ((devices (cl-remove-if-not
                   #'ecc-audio--visible-p
                   (ecc-await (lambda (cb) (ecc-audio-list-devices kind cb)))))
         (table (mapcar (lambda (d) (cons (ecc-audio-device-label d) d))
                        devices))
         (default (cl-find-if #'ecc-audio-device-default-p devices)))
    (unless devices (user-error "No %s devices" kind))
    (let* ((completion-extra-properties
            `(:annotation-function
              ,(lambda (cand)
                 (let ((d (cdr (assoc cand table))))
                   (when (and d (ecc-audio-device-default-p d))
                     "  (current)")))))
           (choice (completing-read
                    (format "Default %s: " kind) table nil t nil nil
                    (and default (ecc-audio-device-label default)))))
      (ecc-audio-device-name (cdr (assoc choice table))))))

;;;###autoload
(defun ecc-audio-select-output (device)
  "Make DEVICE the default output."
  (interactive (list (ecc-audio--read-device 'output)))
  (ecc-audio-set-default 'output device (ecc-audio--feedback 'output)))

;;;###autoload
(defun ecc-audio-select-input (device)
  "Make DEVICE the default input."
  (interactive (list (ecc-audio--read-device 'input)))
  (ecc-audio-set-default 'input device (ecc-audio--feedback 'input)))

(provide 'ecc-audio)
;;; ecc-audio.el ends here
