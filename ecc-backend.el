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
UNSUBSCRIBE takes that handle.
OPERATIONS may contain `:unavailable-reason', a function of no
arguments returning a string that tells the user why the backend
cannot be used (for example, that its service is stopped)."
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

(defun ecc--backend-why (backend)
  "Return \"NAME (REASON)\" or \"NAME\" for the unusable BACKEND."
  (let* ((fn (plist-get (ecc-backend-operations backend) :unavailable-reason))
         (why (and fn (ignore-errors (funcall fn)))))
    (if why
        (format "%s: %s" (ecc-backend-name backend) why)
      (symbol-name (ecc-backend-name backend)))))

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
      (let ((backends (ecc-backends domain)))
        (if (cdr backends)
            (format "none of the %s backends is available (%s)" domain
                    (mapconcat #'ecc--backend-why backends ", "))
          (format "%s is not available (%s)" domain
                  (ecc--backend-why (car backends))))))
     ((not (ecc-backend-usable-p backend))
      (format "backend `%s' is not available (%s)" (ecc-backend-name backend)
              (ecc--backend-why backend))))))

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

(defvar ecc-multi-target-domains '(appearance)
  "Domains that use every usable backend at once instead of one.")

(defun ecc-domain-backends (domain)
  "Return the usable backends DOMAIN works with right now."
  (if (memq domain ecc-multi-target-domains)
      (cl-remove-if-not #'ecc-backend-usable-p (ecc-backends domain))
    (let ((b (ecc-backend-for domain)))
      (and b (ecc-backend-usable-p b) (list b)))))

(defun ecc-subscribe (domain handler)
  "Subscribe HANDLER to change events of DOMAIN's backends.
Return a list of subscriptions for `ecc-unsubscribe'; it is empty
when no backend has an event source."
  (delq nil
        (mapcar (lambda (b)
                  (let* ((fn (ecc-backend-subscribe b))
                         (handle (and fn (funcall fn handler))))
                    (and handle (cons b handle))))
                (ecc-domain-backends domain))))

(defun ecc-unsubscribe (subscriptions)
  "Cancel SUBSCRIPTIONS returned by `ecc-subscribe'."
  (dolist (sub subscriptions)
    (let ((fn (ecc-backend-unsubscribe (car sub))))
      (when fn (funcall fn (cdr sub))))))

;;;; Live updates

(defcustom ecc-poll-interval 2
  "Seconds between re-reads for backends without change events.
Polling only happens while some front end is watching."
  :type 'number
  :group 'ecc)

(defcustom ecc-refresh-delay 0.05
  "Seconds used to coalesce bursts of change events."
  :type 'number
  :group 'ecc)

(cl-defstruct (ecc--watch (:copier nil))
  owners subscription poll-timer refresh-timer refresh-fn)

(defvar ecc--watches nil
  "Alist of DOMAIN to its `ecc--watch' state.")

(defun ecc--watch-schedule (watch)
  "Run WATCH's refresh soon, coalescing repeated requests."
  (unless (timerp (ecc--watch-refresh-timer watch))
    (setf (ecc--watch-refresh-timer watch)
          (run-at-time ecc-refresh-delay nil
                       (lambda ()
                         (setf (ecc--watch-refresh-timer watch) nil)
                         (funcall (ecc--watch-refresh-fn watch)))))))

(defun ecc-watch (domain owner refresh-fn)
  "Keep DOMAIN's cache live on behalf of OWNER.
REFRESH-FN re-reads the domain state.  The backend's change events
are used when it has them; otherwise the state is polled every
`ecc-poll-interval' seconds.  Watching is shared: the event source
stays open until every owner has called `ecc-unwatch'."
  (let ((watch (alist-get domain ecc--watches)))
    (unless watch
      (setq watch (make-ecc--watch :refresh-fn refresh-fn))
      (setf (alist-get domain ecc--watches) watch)
      (let ((sub (ecc-subscribe domain (lambda (&rest _)
                                         (ecc--watch-schedule watch)))))
        (if sub
            (setf (ecc--watch-subscription watch) sub)
          (setf (ecc--watch-poll-timer watch)
                (run-at-time ecc-poll-interval ecc-poll-interval
                             (lambda () (ecc--watch-schedule watch)))))))
    (cl-pushnew owner (ecc--watch-owners watch) :test #'equal)
    (funcall refresh-fn)))

(defun ecc-unwatch (domain owner)
  "Stop keeping DOMAIN live on behalf of OWNER."
  (let ((watch (alist-get domain ecc--watches)))
    (when watch
      (setf (ecc--watch-owners watch) (delete owner (ecc--watch-owners watch)))
      (unless (ecc--watch-owners watch)
        (ecc-unsubscribe (ecc--watch-subscription watch))
        (dolist (timer (list (ecc--watch-poll-timer watch)
                             (ecc--watch-refresh-timer watch)))
          (when (timerp timer) (cancel-timer timer)))
        (setf (alist-get domain ecc--watches nil t) nil)))))

(defun ecc-watching-p (domain)
  "Return non-nil if some front end is watching DOMAIN."
  (and (alist-get domain ecc--watches) t))

(provide 'ecc-backend)
;;; ecc-backend.el ends here
