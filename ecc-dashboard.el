;;; ecc-dashboard.el --- Control Center main buffer  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `M-x ecc' lists the registered modules with their live status and
;; opens each module's detail buffer.  Modules register themselves
;; with `ecc-define-module'; the dashboard knows nothing about them.

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)

(cl-defstruct (ecc-module (:constructor ecc-module-create)
                          (:copier nil))
  "A Control Center entry.
KEY is the key that opens it.  DOMAIN names its backend domain.
COMMAND opens its detail buffer.  STATUS returns a one-line string.
WATCH and UNWATCH take an owner and keep the status live."
  name key domain description command status watch unwatch)

(defvar ecc--modules nil
  "Registered modules in display order.")

(defun ecc-define-module (&rest props)
  "Register a module described by PROPS (see `ecc-module')."
  (let ((module (apply #'ecc-module-create props)))
    (setq ecc--modules
          (append (cl-remove (ecc-module-name module) ecc--modules
                             :key #'ecc-module-name :test #'equal)
                  (list module)))
    module))

(defconst ecc-dashboard--buffer "*Control Center*")

(defvar-keymap ecc-dashboard-mode-map
  :parent special-mode-map
  "RET" #'ecc-dashboard-open
  "TAB"       #'ecc-dashboard-next
  "<backtab>" #'ecc-dashboard-previous
  "g"   #'ecc-dashboard-refresh)

(define-derived-mode ecc-dashboard-mode special-mode "ecc"
  "Major mode for the Control Center overview.

\\{ecc-dashboard-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (ecc-dashboard-refresh)))
  ;; Module keys open their buffers directly.
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map ecc-dashboard-mode-map)
    (dolist (m ecc--modules)
      (keymap-set map (ecc-module-key m) (ecc-module-command m)))
    (use-local-map map))
  (add-hook 'ecc-state-changed-functions #'ecc-dashboard--on-change)
  (add-hook 'kill-buffer-hook #'ecc-dashboard--cleanup nil t)
  (dolist (m ecc--modules)
    (when (ecc-module-watch m)
      (funcall (ecc-module-watch m) 'ecc-dashboard))))

(defun ecc-dashboard--cleanup ()
  "Stop live updates started by the dashboard."
  (remove-hook 'ecc-state-changed-functions #'ecc-dashboard--on-change)
  (dolist (m ecc--modules)
    (when (ecc-module-unwatch m)
      (funcall (ecc-module-unwatch m) 'ecc-dashboard))))

(defun ecc-dashboard--on-change (&rest _)
  "Re-render the dashboard after any state change."
  (let ((buf (get-buffer ecc-dashboard--buffer)))
    (when (buffer-live-p buf)
      (with-current-buffer buf (ecc-dashboard--render)))))

(defun ecc-dashboard--status (module)
  "Return MODULE's status line, or why it is unavailable."
  (let ((reason (and (ecc-module-domain module)
                     (ecc-backend-unavailable-reason (ecc-module-domain module)))))
    (if reason
        (propertize (concat "Unavailable: " reason) 'face 'shadow)
      (condition-case e
          (funcall (ecc-module-status module))
        (error (propertize (error-message-string e) 'face 'error))))))

(defun ecc-dashboard--render ()
  "Redraw the dashboard."
  (let ((inhibit-read-only t)
        (line (line-number-at-pos))
        (width (apply #'max 8 (mapcar (lambda (m) (length (ecc-module-name m)))
                                      ecc--modules))))
    (erase-buffer)
    (insert (propertize " Control Center" 'face 'bold) "\n\n")
    (dolist (m ecc--modules)
      (let ((start (point)))
        (insert (format " %s  " (propertize (ecc-module-key m)
                                            'face 'help-key-binding))
                (propertize (string-pad (ecc-module-name m) width) 'face 'bold)
                "  " (or (ecc-module-description m) "") "\n"
                (make-string (+ 5 width) ?\s)
                (ecc-dashboard--status m) "\n")
        (put-text-property start (point) 'ecc-module m)))
    (insert "\n "
            (substitute-command-keys
             "\\<ecc-dashboard-mode-map>\\[ecc-dashboard-open]: Open   \\[ecc-dashboard-refresh]: Refresh   \\[quit-window]: Quit"))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun ecc-dashboard--module-at-point ()
  "Return the module on the current line."
  (or (get-text-property (point) 'ecc-module)
      (user-error "No module on this line")))

(defun ecc-dashboard-open ()
  "Open the module at point."
  (interactive)
  (call-interactively (ecc-module-command (ecc-dashboard--module-at-point))))

(defun ecc-dashboard--move (n)
  "Move to the N-th next module line."
  (let ((dir (if (> n 0) 1 -1)))
    (dotimes (_ (abs n))
      (let ((here (get-text-property (point) 'ecc-module)))
        (while (and (zerop (forward-line dir))
                    (let ((m (get-text-property (point) 'ecc-module)))
                      (or (null m) (eq m here)))))))
    ;; Land on the first line of the entry.
    (let ((m (get-text-property (point) 'ecc-module)))
      (when m
        (while (and (not (bobp))
                    (eq m (get-text-property (line-beginning-position 0)
                                             'ecc-module)))
          (forward-line -1))))))

(defun ecc-dashboard-next (n)
  "Move to the next N modules."
  (interactive "p")
  (ecc-dashboard--move n))

(defun ecc-dashboard-previous (n)
  "Move to the previous N modules."
  (interactive "p")
  (ecc-dashboard--move (- n)))

(defun ecc-dashboard-refresh ()
  "Re-detect backends and re-read every module."
  (interactive)
  (setq ecc--selected-backends nil)
  (dolist (m ecc--modules)
    (when (ecc-module-watch m)
      ;; Watching again triggers a refresh without adding an owner.
      (funcall (ecc-module-watch m) 'ecc-dashboard)))
  (ecc-dashboard--render))

;;;###autoload (autoload 'ecc "ecc" nil t)
(defun ecc ()
  "Open the Control Center."
  (interactive)
  (let ((buf (get-buffer ecc-dashboard--buffer)))
    (unless buf
      (setq buf (get-buffer-create ecc-dashboard--buffer))
      (with-current-buffer buf
        (ecc-dashboard-mode)
        (ecc-dashboard--render)
        (goto-char (point-min))
        (forward-line 2)))
    (pop-to-buffer-same-window buf)))

(provide 'ecc-dashboard)
;;; ecc-dashboard.el ends here
