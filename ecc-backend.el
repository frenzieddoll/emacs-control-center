;;; ecc-backend.el --- Backend registry for emacs-control-center  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A backend connects one domain (audio, brightness, ...) to an
;; external system.  It declares availability, the capabilities it
;; supports and a plist of operation functions.  Every operation is
;; asynchronous: its last argument is a callback receiving an
;; `ecc-result'.
;;
;; Selection: the user variable `ecc-DOMAIN-backend' names a backend
;; explicitly; when nil the first available registered backend wins.

;;; Code:

(require 'cl-lib)
(require 'ecc-core)

(cl-defstruct (ecc-backend (:constructor ecc-backend-create)
                           (:copier nil))
  "An adapter from a domain API to an external system.
NAME is a symbol.  DOMAIN is a symbol.  AVAILABLE-P is a function
of no arguments.  CAPABILITIES is a list of symbols.  OPERATIONS
is a plist mapping operation symbols to functions.  SUBSCRIBE is a
function of one argument (an event callback) that returns a handle;
UNSUBSCRIBE takes that handle."
  name domain available-p capabilities operations subscribe unsubscribe)

(defvar ecc--backends nil
  "Alist of DOMAIN to a list of registered backends, in priority order.")

(defvar ecc--selected-backends nil
  "Alist of DOMAIN to the backend chosen by auto detection.")

(defun ecc-register-backend (backend)
  "Register BACKEND, replacing one with the same name and domain."
  (let* ((domain (ecc-backend-domain backend))
         (name (ecc-backend-name backend))
         (others (cl-remove name (alist-get domain ecc--backends)
                            :key #'ecc-backend-name)))
    (setf (alist-get domain ecc--backends) (append others (list backend)))
    (setf (alist-get domain ecc--selected-backends nil t) nil)
    backend))

(defun ecc-unregister-backend (domain name)
  "Remove the backend NAME from DOMAIN."
  (setf (alist-get domain ecc--backends)
        (cl-remove name (alist-get domain ecc--backends)
                   :key #'ecc-backend-name))
  (setf (alist-get domain ecc--selected-backends nil t) nil))

(defun ecc-backends (domain)
  "Return the backends registered for DOMAIN."
  (alist-get domain ecc--backends))

(defun ecc-backend-usable-p (backend)
  "Return non-nil if BACKEND reports itself available."
  (let ((fn (ecc-backend-available-p backend)))
    (or (null fn) (ignore-errors (funcall fn)))))

(defun ecc--preferred-backend-name (domain)
  "Return the user's explicit backend choice for DOMAIN, or nil."
  (let ((var (intern-soft (format "ecc-%s-backend" domain))))
    (and var (boundp var) (symbol-value var))))

(defun ecc-backend-for (domain)
  "Return the backend to use for DOMAIN, or nil if none is usable."
  (let ((preferred (ecc--preferred-backend-name domain)))
    (if preferred
        (cl-find preferred (ecc-backends domain) :key #'ecc-backend-name)
      (or (alist-get domain ecc--selected-backends)
          (let ((b (cl-find-if #'ecc-backend-usable-p (ecc-backends domain))))
            (when b (setf (alist-get domain ecc--selected-backends) b))
            b)))))

(defun ecc-backend-unavailable-reason (domain)
  "Return a string explaining why DOMAIN has no usable backend, or nil."
  (let ((preferred (ecc--preferred-backend-name domain))
        (backend (ecc-backend-for domain)))
    (cond
     ((and preferred (null backend))
      (format "backend `%s' is not registered for %s" preferred domain))
     ((null (ecc-backends domain))
      (format "no backend is registered for %s" domain))
     ((null backend)
      (format "none of the %s backends is available (%s)" domain
              (mapconcat (lambda (b) (symbol-name (ecc-backend-name b)))
                         (ecc-backends domain) ", ")))
     ((not (ecc-backend-usable-p backend))
      (format "backend `%s' is not available" (ecc-backend-name backend))))))

(defun ecc-supports-p (domain capability)
  "Return non-nil if the backend of DOMAIN has CAPABILITY."
  (let ((b (ecc-backend-for domain)))
    (and b (memq capability (ecc-backend-capabilities b)) t)))

(defun ecc-backend-call (domain operation callback &rest args)
  "Invoke OPERATION of DOMAIN's backend with ARGS and CALLBACK.
Missing backends and operations are reported through CALLBACK
rather than signaled."
  (let* ((reason (ecc-backend-unavailable-reason domain))
         (backend (ecc-backend-for domain))
         (fn (and backend (plist-get (ecc-backend-operations backend)
                                     operation))))
    (cond
     (reason (funcall callback (ecc-fail 'unavailable reason domain)))
     ((null fn)
      (funcall callback
               (ecc-fail 'unsupported
                         (format "`%s' does not support %s"
                                 (ecc-backend-name backend) operation)
                         domain)))
     (t (apply fn (append args (list callback)))))))

(defun ecc-subscribe (domain handler)
  "Subscribe HANDLER to change events of DOMAIN's backend.
Return a handle for `ecc-unsubscribe', or nil when the
backend has no event source."
  (let* ((b (ecc-backend-for domain))
         (fn (and b (ecc-backend-usable-p b) (ecc-backend-subscribe b))))
    (when fn (cons b (funcall fn handler)))))

(defun ecc-unsubscribe (handle)
  "Cancel the subscription HANDLE."
  (when handle
    (let ((fn (ecc-backend-unsubscribe (car handle))))
      (when fn (funcall fn (cdr handle))))))

(provide 'ecc-backend)
;;; ecc-backend.el ends here
