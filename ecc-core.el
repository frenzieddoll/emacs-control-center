;;; ecc-core.el --- Core definitions for emacs-control-center  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Errors, operation results, the per-resource operation queue,
;; generation counters and the presentation state cache.
;;
;; Asynchronous convention: every asynchronous function takes a
;; CALLBACK as its last argument and calls it exactly once with an
;; `ecc-result'.

;;; Code:

(require 'cl-lib)

(defgroup ecc nil
  "Unified front end for Linux desktop services."
  :group 'environment
  :prefix "ecc-")

;;;; Errors

(define-error 'ecc-error "Control center error")
(define-error 'ecc-unavailable "Backend unavailable" 'ecc-error)
(define-error 'ecc-unsupported "Operation not supported" 'ecc-error)
(define-error 'ecc-backend-error "Backend operation failed" 'ecc-error)
(define-error 'ecc-timeout "Backend operation timed out" 'ecc-error)
(define-error 'ecc-invalid-argument "Invalid argument" 'ecc-error)

;;;; Results

(cl-defstruct (ecc-result (:constructor ecc-result--create)
                          (:copier nil))
  "Outcome of one operation.
STATUS is one of `ok', `error', `unsupported', `unavailable',
`timeout' or `restart-required'.  VALUE is the payload on success.
MESSAGE is a human readable explanation on failure.  TARGET names
what the operation acted on."
  (status 'ok)
  value
  message
  target)

(defun ecc-ok (&optional value target)
  "Return a successful result carrying VALUE for TARGET."
  (ecc-result--create :status 'ok :value value :target target))

(defun ecc-fail (status message &optional target)
  "Return a failed result with STATUS, MESSAGE and TARGET."
  (ecc-result--create :status status :message message :target target))

(defun ecc-ok-p (result)
  "Return non-nil if RESULT succeeded."
  (eq (ecc-result-status result) 'ok))

(defun ecc-result-describe (result)
  "Return a one-line description of RESULT."
  (let ((target (ecc-result-target result)))
    (format "%s%s%s"
            (if target (format "%s: " target) "")
            (ecc-result-status result)
            (if (ecc-result-message result)
                (format " (%s)" (ecc-result-message result))
              ""))))

(defun ecc-result-signal (result)
  "Signal an error corresponding to failed RESULT."
  (signal (pcase (ecc-result-status result)
            ('unavailable 'ecc-unavailable)
            ('unsupported 'ecc-unsupported)
            ('timeout 'ecc-timeout)
            ('invalid-argument 'ecc-invalid-argument)
            (_ 'ecc-backend-error))
          (list (ecc-result-describe result))))

(defun ecc-report (result &optional success-fn)
  "Report RESULT to the user.
On success call SUCCESS-FN with the value if given.  On failure
display the reason in the echo area."
  (if (ecc-ok-p result)
      (when success-fn (funcall success-fn (ecc-result-value result)))
    (message "ecc: %s" (ecc-result-describe result))))

;;;; User feedback

(defvar ecc-feedback-inhibit-functions nil
  "Hook of predicates; if any returns non-nil, echo feedback is skipped.
Front ends that render state themselves (such as an active Hydra)
add a predicate here.")

(defun ecc-feedback (format-string &rest args)
  "Show FORMAT-STRING with ARGS unless a front end inhibits feedback."
  (unless (run-hook-with-args-until-success 'ecc-feedback-inhibit-functions)
    (apply #'message format-string args)))

;;;; Synchronous wrapper

(defcustom ecc-sync-timeout 10
  "Seconds `ecc-await' waits for an asynchronous operation."
  :type 'number)

(defun ecc--wait (seconds)
  "Wait up to SECONDS while running timers, process output and D-Bus events.
D-Bus replies arrive as special input events, which only reading
input dispatches, so this reads events like `dbus-call-method' does
and puts any other input back for later."
  (let ((event (let ((inhibit-redisplay t) unread-command-events)
                 (read-event nil nil seconds))))
    (when event
      (setq unread-command-events
            (append unread-command-events (list event))))))

(defun ecc-await (start &optional timeout)
  "Call START with a callback and wait for its result.
START is a function of one argument, the callback.  Return the
value on success, otherwise signal an `ecc-error'.  Wait at most
TIMEOUT seconds (default `ecc-sync-timeout')."
  (let ((done nil) (result nil)
        (deadline (+ (float-time) (or timeout ecc-sync-timeout))))
    (funcall start (lambda (r) (setq done t result r)))
    (while (not done)
      (when (> (float-time) deadline)
        (signal 'ecc-timeout (list "ecc-await")))
      (ecc--wait 0.02))
    (if (ecc-ok-p result)
        (ecc-result-value result)
      (ecc-result-signal result))))

;;;; Per-resource queue

(defvar ecc--queues (make-hash-table :test #'equal)
  "Map resource key to a list of pending jobs.
The head of a non-empty list is the job currently running.")

(defun ecc-queue-push (resource job)
  "Run JOB serialized with other jobs on RESOURCE.
JOB is a function of one argument, a DONE function it must call
exactly once when finished.  Jobs on the same RESOURCE run in
submission order; jobs on different resources run independently."
  (let ((pending (gethash resource ecc--queues)))
    (puthash resource (append pending (list job)) ecc--queues)
    (unless pending
      (ecc--queue-run resource))))

(defun ecc--queue-run (resource)
  "Start the job at the head of RESOURCE's queue."
  (let ((job (car (gethash resource ecc--queues)))
        (finished nil))
    (when job
      (condition-case err
          (funcall job (lambda ()
                         (unless finished
                           (setq finished t)
                           (ecc--queue-next resource))))
        (error
         (message "ecc: job on %s failed: %s"
                  resource (error-message-string err))
         (unless finished
           (setq finished t)
           (ecc--queue-next resource)))))))

(defun ecc--queue-next (resource)
  "Drop the finished head of RESOURCE's queue and start the next job."
  (let ((rest (cdr (gethash resource ecc--queues))))
    (if rest
        (progn (puthash resource rest ecc--queues)
               ;; Run outside the caller's dynamic extent so a long chain
               ;; of synchronous jobs cannot exhaust the stack.
               (run-at-time 0 nil #'ecc--queue-run resource))
      (remhash resource ecc--queues))))

(defun ecc-queue-busy-p (resource)
  "Return non-nil if RESOURCE has running or pending jobs."
  (and (gethash resource ecc--queues) t))

;;;; Generations

(defvar ecc--generations (make-hash-table :test #'equal))

(defun ecc-next-generation (key)
  "Increment and return the generation number of KEY."
  (puthash key (1+ (gethash key ecc--generations 0)) ecc--generations))

(defun ecc-current-generation-p (key generation)
  "Return non-nil if GENERATION is still the newest for KEY."
  (eql generation (gethash key ecc--generations 0)))

;;;; State cache

(defvar ecc-state-changed-functions nil
  "Abnormal hook run when cached state changes.
Each function receives DOMAIN, KEY and the new VALUE.")

(defvar ecc--state (make-hash-table :test #'equal)
  "Presentation cache.  The external backend owns the real state.")

(defun ecc-state-get (domain key &optional default)
  "Return the cached value of KEY in DOMAIN, or DEFAULT."
  (gethash (cons domain key) ecc--state default))

(defun ecc-state-put (domain key value)
  "Cache VALUE for KEY in DOMAIN and notify listeners if it changed."
  (let ((k (cons domain key)))
    (unless (equal (gethash k ecc--state :ecc--none) value)
      (puthash k value ecc--state)
      (run-hook-with-args 'ecc-state-changed-functions domain key value))))

(defun ecc-state-clear (domain)
  "Forget all cached state of DOMAIN."
  (let (keys)
    (maphash (lambda (k _) (when (eq (car k) domain) (push k keys)))
             ecc--state)
    (dolist (k keys) (remhash k ecc--state))))

(provide 'ecc-core)
;;; ecc-core.el ends here
