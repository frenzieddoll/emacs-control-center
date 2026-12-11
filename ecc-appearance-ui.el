;;; ecc-appearance-ui.el --- Appearance detail buffer  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `ecc-appearance' shows every appearance setting against every
;; target (GSettings, GTK ini files, qt5ct ...), so diverging
;; configurations are visible at a glance.  Edits are collected as
;; pending values, previewed as a per-target diff and applied
;; explicitly; nothing is written until `ecc-appearance-ui-apply'.

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-appearance)

(defconst ecc-appearance-ui--buffer "*ecc-appearance*")

(defvar-local ecc-appearance-ui--pending nil
  "Settings alist edited but not yet applied.")

(defface ecc-appearance-pending '((t :inherit success :weight bold))
  "Face for pending values."
  :group 'ecc-appearance)

(defface ecc-appearance-will-change '((t :inherit warning))
  "Face for target values that the pending edit would change."
  :group 'ecc-appearance)

(defvar-keymap ecc-appearance-mode-map
  :parent special-mode-map
  "RET" #'ecc-appearance-ui-edit
  "e"   #'ecc-appearance-ui-edit
  "k"   #'ecc-appearance-ui-unset
  "DEL" #'ecc-appearance-ui-unset
  "U"   #'ecc-appearance-ui-unset-all
  "="   #'ecc-appearance-ui-preview
  "a"   #'ecc-appearance-ui-apply
  "C-c C-c" #'ecc-appearance-ui-apply
  "R"   #'ecc-appearance-ui-restore
  "g"   #'ecc-appearance-ui-refresh
  "n"   #'next-line
  "p"   #'previous-line)

(define-derived-mode ecc-appearance-mode special-mode "ecc-Appearance"
  "Major mode for GTK / Qt appearance settings.

Edit values with \\[ecc-appearance-ui-edit], preview with \\[ecc-appearance-ui-preview]
and apply with \\[ecc-appearance-ui-apply].

\\{ecc-appearance-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (ecc-appearance-ui-refresh)))
  (setq truncate-lines t)
  (add-hook 'ecc-state-changed-functions #'ecc-appearance-ui--on-change)
  (add-hook 'kill-buffer-hook #'ecc-appearance-ui--cleanup nil t)
  (ecc-appearance-watch 'ecc-appearance-ui))

(defun ecc-appearance-ui--cleanup ()
  "Release subscriptions held by the appearance buffer."
  (remove-hook 'ecc-state-changed-functions #'ecc-appearance-ui--on-change)
  (ecc-appearance-unwatch 'ecc-appearance-ui))

(defun ecc-appearance-ui--on-change (domain _key _value)
  "Re-render when DOMAIN is `appearance'."
  (when (eq domain 'appearance)
    (let ((buf (get-buffer ecc-appearance-ui--buffer)))
      (when (buffer-live-p buf)
        (with-current-buffer buf (ecc-appearance-ui--render))))))

;;;; Rendering

(defun ecc-appearance-ui--cell (text width &optional face)
  "Return TEXT truncated or padded to WIDTH, with FACE."
  (let ((s (truncate-string-to-width text (1- width) nil ?\s "..")))
    (setq s (concat s " "))
    (if face (propertize s 'face face) s)))

(defun ecc-appearance-ui--render ()
  "Redraw the buffer from the cache and the pending edits."
  (let* ((inhibit-read-only t)
         (line (line-number-at-pos))
         (targets (ecc-appearance-targets))
         (current (ecc-appearance-current))
         (errors (ecc-state-get 'appearance 'read-errors))
         (plan (ecc-appearance-plan ecc-appearance-ui--pending current targets))
         (label-w 18) (col-w 18))
    (erase-buffer)
    (insert (propertize " Control Center - Appearance" 'face 'bold) "\n")
    (insert (propertize " Look of GTK and Qt applications. Emacs' own theme and fonts are not managed here.\n"
                        'face 'shadow)
            "\n")
    (if (null targets)
        (insert " " (or (ecc-backend-unavailable-reason 'appearance)
                        "No appearance targets are available.")
                "\n")
      ;; Header
      (insert "   " (ecc-appearance-ui--cell "Setting" label-w 'bold)
              (ecc-appearance-ui--cell "New" col-w 'bold))
      (dolist (target targets)
        (insert (ecc-appearance-ui--cell (ecc-appearance-target-label target)
                                         col-w 'bold)))
      (insert "\n")
      (dolist (group '((common . "Common preferences")
                       (toolkit . "Toolkit-specific")))
        (insert " " (propertize (cdr group) 'face 'font-lock-keyword-face) "\n")
        (dolist (spec ecc-appearance-settings)
          (when (eq (nth 2 spec) (car group))
            (let* ((setting (car spec))
                   (start (point))
                   (pending (assq setting ecc-appearance-ui--pending)))
              (insert "   " (ecc-appearance-ui--cell (nth 1 spec) label-w)
                      (if pending
                          (ecc-appearance-ui--cell
                           (ecc-appearance-format-value setting (cdr pending))
                           col-w 'ecc-appearance-pending)
                        (ecc-appearance-ui--cell "" col-w)))
              (dolist (target targets)
                (let* ((name (ecc-backend-name target))
                       (changes (plist-get
                                 (cl-find name plan
                                          :key (lambda (p) (plist-get p :target)))
                                 :changes)))
                  (insert
                   (cond
                    ((not (ecc-appearance-supports-p target setting))
                     (ecc-appearance-ui--cell "-" col-w 'shadow))
                    ((assq name errors)
                     (ecc-appearance-ui--cell "error" col-w 'error))
                    (t
                     (let ((v (alist-get setting (alist-get name current))))
                       (ecc-appearance-ui--cell
                        (ecc-appearance-format-value setting v) col-w
                        (cond ((assq setting changes) 'ecc-appearance-will-change)
                              ((null v) 'shadow)))))))))
              (insert "\n")
              (put-text-property start (point) 'ecc-setting setting)))))
      ;; Notes and errors
      (let ((notes (delq nil (mapcar (lambda (target)
                                       (let ((n (ecc-appearance-target-note target)))
                                         (and n (format "%s: %s"
                                                        (ecc-appearance-target-label target)
                                                        n))))
                                     targets))))
        (when (or notes errors)
          (insert "\n " (propertize "Notes" 'face 'font-lock-keyword-face) "\n")
          (dolist (n notes) (insert "   " n "\n"))
          (dolist (e errors)
            (insert "   " (propertize (format "%s: %s" (car e) (cdr e)) 'face 'error)
                    "\n"))))
      ;; Last results
      (let ((results (ecc-state-get 'appearance 'last-results)))
        (when results
          (insert "\n " (propertize "Last apply" 'face 'font-lock-keyword-face) "\n")
          (dolist (r results)
            (insert "   "
                    (propertize (format "%-10s" (ecc-result-status r))
                                'face (pcase (ecc-result-status r)
                                        ('ok 'success)
                                        ('restart-required 'warning)
                                        ('unsupported 'shadow)
                                        (_ 'error)))
                    (format "%s" (ecc-result-target r))
                    (if (ecc-result-message r)
                        (format "  %s" (ecc-result-message r))
                      "")
                    "\n")))))
    (insert "\n "
            (substitute-command-keys
             (concat "\\<ecc-appearance-mode-map>"
                     "\\[ecc-appearance-ui-edit]: Edit   "
                     "\\[ecc-appearance-ui-unset]: Clear   "
                     "\\[ecc-appearance-ui-preview]: Preview   "
                     "\\[ecc-appearance-ui-apply]: Apply   "
                     "\\[ecc-appearance-ui-restore]: Restore last   "
                     "\\[ecc-appearance-ui-refresh]: Refresh   "
                     "\\[quit-window]: Quit"))
            "\n")
    (goto-char (point-min))
    (forward-line (1- line))))

;;;; Commands

(defun ecc-appearance-ui--setting-at-point ()
  "Return the setting on the current line."
  (or (get-text-property (point) 'ecc-setting)
      (user-error "No setting on this line")))

(defun ecc-appearance-ui--initial (setting)
  "Return the value of SETTING to offer as default."
  (or (alist-get setting ecc-appearance-ui--pending)
      (cl-loop for (_ . values) in (ecc-appearance-current)
               thereis (alist-get setting values))))

(defun ecc-appearance-ui--read (setting)
  "Read a new value for SETTING."
  (let* ((type (ecc-appearance-setting-type setting))
         (label (ecc-appearance-setting-label setting))
         (initial (ecc-appearance-ui--initial setting)))
    (pcase type
      ('number (read-number (format "%s: " label) initial))
      (`(choice . ,choices)
       (intern (completing-read (format "%s: " label)
                                (mapcar #'symbol-name choices) nil t nil nil
                                (and initial (symbol-name initial)))))
      (_
       (let* ((cands (ecc-appearance-candidates setting))
              (fmt (alist-get setting ecc-appearance-value-formatters))
              (table (mapcar (lambda (c) (cons (if fmt (funcall fmt c) c) c)) cands))
              (choice (completing-read
                       (format "%s: " label) table nil nil nil nil
                       (and initial (ecc-appearance-format-value setting initial)))))
         (or (cdr (assoc choice table)) choice))))))

(defun ecc-appearance-ui-edit (setting value)
  "Set the pending VALUE of SETTING (the setting at point)."
  (interactive
   (let ((s (ecc-appearance-ui--setting-at-point)))
     (list s (ecc-appearance-ui--read s))))
  (ecc-appearance-validate (list (cons setting value)))
  (setf (alist-get setting ecc-appearance-ui--pending) value)
  (ecc-appearance-ui--render))

(defun ecc-appearance-ui-unset ()
  "Drop the pending value of the setting at point."
  (interactive)
  (setf (alist-get (ecc-appearance-ui--setting-at-point)
                   ecc-appearance-ui--pending nil t)
        nil)
  (ecc-appearance-ui--render))

(defun ecc-appearance-ui-unset-all ()
  "Drop every pending value."
  (interactive)
  (setq ecc-appearance-ui--pending nil)
  (ecc-appearance-ui--render))

(defun ecc-appearance-ui--pending-or-error ()
  "Return the pending changes in setting order, or signal."
  (or (cl-loop for spec in ecc-appearance-settings
               for cell = (assq (car spec) ecc-appearance-ui--pending)
               when cell collect cell)
      (user-error "No pending changes; edit a setting with %s"
                  (substitute-command-keys "\\[ecc-appearance-ui-edit]"))))

(defun ecc-appearance-ui-preview ()
  "Show what applying the pending changes would do to each target."
  (interactive)
  (let ((plan (ecc-appearance-plan (ecc-appearance-ui--pending-or-error))))
    (with-help-window "*ecc-appearance-preview*"
      (princ (ecc-appearance-format-plan plan)))))

(defun ecc-appearance-ui-apply ()
  "Apply the pending changes after confirmation."
  (interactive)
  (let* ((changes (ecc-appearance-ui--pending-or-error))
         (plan (ecc-appearance-plan changes))
         (count (cl-loop for p in plan sum (length (plist-get p :changes))))
         (buf (current-buffer)))
    (if (zerop count)
        (progn (setq ecc-appearance-ui--pending nil)
               (ecc-appearance-ui--render)
               (message "Every target already has these values"))
      (when (y-or-n-p (format "Change %d value%s in %d target%s? "
                              count (if (= count 1) "" "s")
                              (cl-count-if (lambda (p) (plist-get p :changes)) plan)
                              (if (= 1 (cl-count-if (lambda (p) (plist-get p :changes))
                                                    plan))
                                  "" "s")))
        (message "Applying...")
        (ecc-appearance-apply
         changes
         (lambda (result)
           (let ((results (ecc-result-value result)))
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (setq ecc-appearance-ui--pending nil)
                 (ecc-appearance-ui--render)))
             (message "Appearance: %s"
                      (mapconcat (lambda (r) (format "%s %s" (ecc-result-target r)
                                                     (ecc-result-status r)))
                                 results ", ")))))))))

(defun ecc-appearance-ui-restore ()
  "Restore the values replaced by the last apply."
  (interactive)
  (unless (ecc-appearance-has-snapshot-p)
    (user-error "Nothing to restore"))
  (when (y-or-n-p "Restore the values replaced by the last apply? ")
    (ecc-appearance-restore
     (lambda (result)
       (message "Restored: %s"
                (mapconcat (lambda (r) (format "%s %s" (ecc-result-target r)
                                               (ecc-result-status r)))
                           (ecc-result-value result) ", "))))))

(defun ecc-appearance-ui-refresh ()
  "Re-read every target."
  (interactive)
  (ecc-appearance-read))

;;;###autoload (autoload 'ecc-appearance "ecc" nil t)
(defun ecc-appearance ()
  "Show the appearance settings buffer."
  (interactive)
  (let ((buf (get-buffer ecc-appearance-ui--buffer)))
    (unless buf
      (setq buf (get-buffer-create ecc-appearance-ui--buffer))
      (with-current-buffer buf
        (ecc-appearance-mode)
        (ecc-appearance-ui--render)))
    (pop-to-buffer buf)))

(provide 'ecc-appearance-ui)
;;; ecc-appearance-ui.el ends here
