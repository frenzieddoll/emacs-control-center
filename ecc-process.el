;;; ecc-process.el --- Asynchronous external commands  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run external programs without blocking Emacs.  Arguments are always
;; passed as a list, never through a shell.  The C locale is forced so
;; that output can be parsed regardless of the user's language.

;;; Code:

(require 'ecc-core)

(defcustom ecc-process-timeout 5
  "Seconds before an external command is killed."
  :type 'number
  :group 'ecc)

(defun ecc--process-environment ()
  "Return `process-environment' with the C locale for messages."
  (cons "LC_ALL=C" process-environment))

(defun ecc-process-run (program args callback &optional timeout)
  "Run PROGRAM with ARGS asynchronously and call CALLBACK with a result.
On exit status 0 the result value is the standard output string.
Otherwise the result fails with the standard error text.  The
command is killed after TIMEOUT seconds (default
`ecc-process-timeout')."
  (let ((exe (executable-find program)))
    (if (null exe)
        (funcall callback
                 (ecc-fail 'unavailable (format "%s not found" program)
                           program))
      (let* ((out (generate-new-buffer " *ecc-out*" t))
             (err (generate-new-buffer " *ecc-err*" t))
             (process-environment (ecc--process-environment))
             (timed-out nil)
             (called nil)
             (timer nil)
             (proc nil)
             (errp nil)
             (maybe-finish
              ;; Report only after both the command and its stderr pipe
              ;; have closed, so no error text is lost.
              (lambda (&rest _)
                (when (and proc errp (not called)
                           (not (process-live-p proc))
                           (or timed-out (not (process-live-p errp))))
                  (setq called t)
                  (when timer (cancel-timer timer))
                  (let ((code (process-exit-status proc))
                        (status (process-status proc))
                        (stdout (with-current-buffer out (buffer-string)))
                        (stderr (string-trim
                                 (with-current-buffer err (buffer-string)))))
                    (when (process-live-p errp) (delete-process errp))
                    (kill-buffer out)
                    (kill-buffer err)
                    (funcall
                     callback
                     (cond
                      (timed-out
                       (ecc-fail 'timeout
                                 (format "%s did not answer within %ss"
                                         program (or timeout ecc-process-timeout))
                                 program))
                      ((and (eq status 'exit) (zerop code))
                       (ecc-ok stdout program))
                      (t
                       (ecc-fail 'error
                                 (if (string-empty-p stderr)
                                     (format "%s exited with %s" program code)
                                   stderr)
                                 program)))))))))
        (setq errp (make-pipe-process :name (format "ecc-%s-stderr" program)
                                      :buffer err
                                      :noquery t
                                      :sentinel maybe-finish))
        (setq proc (make-process
                    :name (format "ecc-%s" program)
                    :command (cons exe args)
                    :buffer out
                    :stderr errp
                    :connection-type 'pipe
                    :noquery t
                    :sentinel maybe-finish))
        (setq timer
              (run-at-time (or timeout ecc-process-timeout) nil
                           (lambda ()
                             (when (process-live-p proc)
                               (setq timed-out t)
                               (delete-process proc))
                             (funcall maybe-finish))))
        proc))))

(defun ecc-process-run-json (program args callback &optional timeout)
  "Like `ecc-process-run' but parse standard output as JSON.
Objects become alists with symbol keys, arrays become lists, false
and null become nil."
  (ecc-process-run
   program args
   (lambda (result)
     (funcall
      callback
      (if (not (ecc-ok-p result))
          result
        (condition-case e
            (ecc-ok (json-parse-string (ecc-result-value result)
                                       :object-type 'alist
                                       :array-type 'list
                                       :null-object nil
                                       :false-object nil)
                    program)
          (json-error
           (ecc-fail 'error (format "unparsable output: %s"
                                    (error-message-string e))
                     program))))))
   timeout))

(defun ecc-process-watch (program args line-handler)
  "Start long-running PROGRAM with ARGS, feeding each output line.
LINE-HANDLER is called with every complete line.  Return the
process; stop it with `delete-process'."
  (let ((exe (executable-find program))
        (partial ""))
    (when exe
      (let ((process-environment (ecc--process-environment)))
        (make-process
         :name (format "ecc-watch-%s" program)
         :command (cons exe args)
         :connection-type 'pipe
         :noquery t
         :filter
         (lambda (_p chunk)
           (let ((lines (split-string (concat partial chunk) "\n")))
             (setq partial (car (last lines)))
             (dolist (line (butlast lines))
               (funcall line-handler line))))
         :sentinel #'ignore)))))

(provide 'ecc-process)
;;; ecc-process.el ends here
