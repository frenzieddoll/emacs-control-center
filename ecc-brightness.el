;;; ecc-brightness.el --- Brightness domain for emacs-control-center  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Domain API for backlight brightness.  Values are percentages of the
;; device maximum.  A DEVICE is identified by its kernel name (for
;; example "intel_backlight"); nil means `ecc-brightness-device' or,
;; failing that, the first device the backend reports.
;;
;; Backend operations (all take a trailing callback):
;;   :list-devices                     -> list of `ecc-brightness-device'
;;   :set-brightness    DEVICE PERCENT
;;   :change-brightness DEVICE DELTA   (optional, capability
;;                                      `relative-brightness')

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)

(defgroup ecc-brightness nil
  "Brightness control."
  :group 'ecc
  :prefix "ecc-brightness-")

(defcustom ecc-brightness-backend nil
  "Brightness backend to use, or nil to detect one automatically."
  :type '(choice (const :tag "Auto detect" nil) symbol))

(defcustom ecc-brightness-device nil
  "Name of the device controlled by default, or nil for the first one."
  :type '(choice (const :tag "First device" nil) string))

(defcustom ecc-brightness-step 5
  "Percentage points used by the increase and decrease commands."
  :type 'natnum)

(defcustom ecc-brightness-min 1
  "Lowest percentage ecc will set, so the screen never goes fully dark."
  :type 'natnum)

(cl-defstruct (ecc-brightness-device (:constructor ecc-brightness-device-create)
                                     (:copier nil))
  "A brightness device as reported by a backend.
PERCENT is derived from VALUE and MAX."
  name class value max percent)

(defun ecc-brightness-percent (value max)
  "Return VALUE of MAX as a rounded percentage."
  (if (and max (> max 0)) (round (* 100.0 (/ (float value) max))) 0))

(defun ecc-brightness-value (percent max)
  "Return the raw value for PERCENT of MAX."
  (round (* max (/ percent 100.0))))

(defun ecc-brightness--clamp (percent)
  "Clamp PERCENT to `ecc-brightness-min'..100."
  (max ecc-brightness-min (min 100 (round percent))))

(defun ecc-brightness--find (devices device)
  "Return the entry of DEVICES for DEVICE (nil means the default)."
  (let ((name (or device ecc-brightness-device)))
    (if name
        (cl-find name devices :key #'ecc-brightness-device-name :test #'equal)
      (car devices))))

;;;; State

(defun ecc-brightness-devices ()
  "Return the cached brightness devices."
  (ecc-state-get 'brightness 'devices))

(defun ecc-brightness-current ()
  "Return the cached default device, or nil."
  (ecc-brightness--find (ecc-brightness-devices) nil))

(defun ecc-brightness-list-devices (callback)
  "Fetch brightness devices and call CALLBACK with a result."
  (let* ((key '(brightness . devices))
         (gen (ecc-next-generation key)))
    (ecc-backend-call
     'brightness :list-devices
     (lambda (result)
       (cond
        ((not (ecc-ok-p result))
         (ecc-state-put 'brightness 'list-error (ecc-result-describe result)))
        ((ecc-current-generation-p key gen)
         (ecc-state-put 'brightness 'list-error nil)
         (ecc-state-put 'brightness 'devices (ecc-result-value result))))
       (funcall callback result)))))

(defun ecc-brightness-refresh (&optional callback)
  "Re-read brightness devices; call CALLBACK with the result if given."
  (ecc-brightness-list-devices (or callback #'ignore)))

;;;; Operations

(defun ecc-brightness--run (callback body)
  "Queue BODY, record its outcome, re-read state, then call CALLBACK.
BODY receives a function to call with the operation result."
  (ecc-queue-push
   "brightness"
   (lambda (done)
     (funcall body
              (lambda (result)
                (funcall done)
                (ecc-state-put 'brightness 'error
                               (unless (ecc-ok-p result)
                                 (ecc-result-describe result)))
                (ecc-brightness-list-devices
                 (lambda (_) (when callback (funcall callback result)))))))))

(defun ecc-brightness--with-device (device finish fn)
  "Look up DEVICE freshly, then call FN with it or report to FINISH."
  (ecc-backend-call
   'brightness :list-devices
   (lambda (result)
     (let ((dev (and (ecc-ok-p result)
                     (ecc-brightness--find (ecc-result-value result) device))))
       (cond
        ((not (ecc-ok-p result)) (funcall finish result))
        ((null dev)
         (funcall finish (ecc-fail 'error "no brightness device"
                                   (or device ecc-brightness-device
                                       'brightness))))
        (t (funcall fn dev)))))))

(defun ecc-brightness-set (percent &optional device callback)
  "Set DEVICE to PERCENT, clamped to `ecc-brightness-min'..100."
  (unless (numberp percent)
    (signal 'ecc-invalid-argument (list "percent must be a number" percent)))
  (ecc-brightness--run
   callback
   (lambda (finish)
     (ecc-brightness--with-device
      device finish
      (lambda (dev)
        (ecc-backend-call 'brightness :set-brightness finish
                          (ecc-brightness-device-name dev)
                          (ecc-brightness--clamp percent)))))))

(defun ecc-brightness-change (delta &optional device callback)
  "Change DEVICE by DELTA percentage points within the allowed range."
  (unless (numberp delta)
    (signal 'ecc-invalid-argument (list "delta must be a number" delta)))
  (ecc-brightness--run
   callback
   (lambda (finish)
     (ecc-brightness--with-device
      device finish
      (lambda (dev)
        (let* ((current (ecc-brightness-device-percent dev))
               (name (ecc-brightness-device-name dev))
               (target (ecc-brightness--clamp (+ current delta))))
          (cond
           ((= target current) (funcall finish (ecc-ok current name)))
           ((and (= target (+ current delta))
                 (ecc-supports-p 'brightness 'relative-brightness))
            (ecc-backend-call 'brightness :change-brightness finish
                              name delta))
           (t (ecc-backend-call 'brightness :set-brightness finish
                                name target)))))))))

;;;; Live updates

(defun ecc-brightness-watch (owner)
  "Keep brightness state live on behalf of OWNER."
  (ecc-watch 'brightness owner #'ecc-brightness-refresh))

(defun ecc-brightness-unwatch (owner)
  "Stop live brightness updates on behalf of OWNER."
  (ecc-unwatch 'brightness owner))

;;;; Presentation helpers

(defun ecc-brightness-format (dev &optional width)
  "Return DEV's brightness as text with a bar of WIDTH cells."
  (let* ((pct (or (ecc-brightness-device-percent dev) 0))
         (width (or width 20))
         (filled (min width (round (* width (/ pct 100.0))))))
    (format "%3d%% [%s%s]" pct
            (make-string filled ?#) (make-string (- width filled) ?-))))

(defun ecc-brightness-status ()
  "Return a one-line status string for the default device."
  (let ((dev (ecc-brightness-current)))
    (if dev
        (format "%s  %s" (ecc-brightness-device-name dev)
                (ecc-brightness-format dev))
      (or (ecc-state-get 'brightness 'list-error)
          (ecc-backend-unavailable-reason 'brightness)
          "loading..."))))

(defun ecc-brightness--feedback (result)
  "Echo the status after an operation with RESULT."
  (if (ecc-ok-p result)
      (ecc-feedback "%s" (ecc-brightness-status))
    (message "ecc: %s" (ecc-result-describe result))))

;;;; Commands

;;;###autoload (autoload 'ecc-brightness-increase "ecc" nil t)
(defun ecc-brightness-increase (&optional step)
  "Raise brightness by STEP (default `ecc-brightness-step')."
  (interactive "P")
  (ecc-brightness-change (if step (prefix-numeric-value step) ecc-brightness-step)
                         nil #'ecc-brightness--feedback))

;;;###autoload (autoload 'ecc-brightness-decrease "ecc" nil t)
(defun ecc-brightness-decrease (&optional step)
  "Lower brightness by STEP (default `ecc-brightness-step')."
  (interactive "P")
  (ecc-brightness-change (- (if step (prefix-numeric-value step)
                              ecc-brightness-step))
                         nil #'ecc-brightness--feedback))

;;;###autoload (autoload 'ecc-brightness-set-percent "ecc" nil t)
(defun ecc-brightness-set-percent (percent)
  "Set brightness of the default device to PERCENT."
  (interactive (list (read-number "Brightness (%): ")))
  (ecc-brightness-set percent nil #'ecc-brightness--feedback))

(provide 'ecc-brightness)
;;; ecc-brightness.el ends here
