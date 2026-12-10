;;; ecc-dbus.el --- Asynchronous D-Bus calls with ecc results  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `dbus-call-method-asynchronously' calls its handler only on success;
;; error replies (including the NoReply produced by a timeout) go to
;; `dbus-event-error-functions'.  This module pairs both with the call
;; by its serial number, so every call ends in exactly one callback
;; with an `ecc-result'.

;;; Code:

(require 'ecc-core)

(declare-function dbus-call-method-asynchronously "dbus")
(declare-function dbus-event-bus-name "dbus")
(declare-function dbus-event-serial-number "dbus")
(declare-function dbus-get-name-owner "dbus")
(defvar dbus-event-error-functions)

(defvar ecc-dbus--pending (make-hash-table :test #'equal)
  "Map the key of a pending call to its callback.")

(defun ecc-dbus-available-p (bus service)
  "Return non-nil if SERVICE currently runs on BUS.
Unlike `dbus-ping' this never starts an activatable service, so a
disabled daemon stays stopped."
  (and (featurep 'dbusbind)
       (require 'dbus nil t)
       (ignore-errors (dbus-get-name-owner bus service))
       t))

(defun ecc-dbus-error-result (err &optional target)
  "Return a failed result for the `dbus-error' ERR about TARGET."
  (let* ((data (cdr err))
         (name (and (stringp (car data)) (cdr data) (car data)))
         (text (mapconcat (lambda (x) (string-trim (format "%s" x)))
                          (if name (cdr data) data) ": ")))
    (ecc-fail (if (equal name "org.freedesktop.DBus.Error.NoReply")
                  'timeout
                'error)
              (if name
                  (format "%s: %s"
                          (replace-regexp-in-string "\\`.*\\." "" name)
                          text)
                text)
              target)))

(defun ecc-dbus--on-error (event err)
  "Pass the error ERR of a pending call answered by EVENT to its callback."
  (let* ((key (ignore-errors
                (list :serial (dbus-event-bus-name event)
                      (dbus-event-serial-number event))))
         (callback (and key (gethash key ecc-dbus--pending))))
    (when callback
      (remhash key ecc-dbus--pending)
      (funcall callback (ecc-dbus-error-result err)))))

(defun ecc-dbus-call (bus service path interface method callback &rest args)
  "Call METHOD asynchronously and pass an `ecc-result' to CALLBACK.
BUS, SERVICE, PATH and INTERFACE are as for `dbus-call-method'.  ARGS
may start with `:timeout' MILLISECONDS.  On success the result value
is the first return value, or the list of them when there are several."
  (require 'dbus)
  (add-hook 'dbus-event-error-functions #'ecc-dbus--on-error)
  (condition-case err
      (let (key)
        (setq key (apply #'dbus-call-method-asynchronously
                         bus service path interface method
                         (lambda (&rest values)
                           (remhash key ecc-dbus--pending)
                           (funcall callback
                                    (ecc-ok (if (cdr values) values
                                              (car values)))))
                         args))
        (puthash key callback ecc-dbus--pending)
        key)
    (dbus-error (funcall callback (ecc-dbus-error-result err)) nil)))

(defun ecc-dbus-property (properties name)
  "Return property NAME from PROPERTIES as returned by GetAll and friends.
Values arrive wrapped in a variant, i.e. as a one-element list."
  (car (cadr (assoc name properties))))

(provide 'ecc-dbus)
;;; ecc-dbus.el ends here
