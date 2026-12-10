;;; ecc-appearance.el --- GTK / Qt appearance domain  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Manage the look of non-Emacs applications (fonts, color scheme,
;; icon and cursor themes, toolkit themes) across several independent
;; configuration mechanisms at once.  Emacs' own theme and fonts are
;; deliberately out of scope.
;;
;; Unlike other domains, appearance writes to every usable backend (a
;; "target") at the same time: gsettings, GTK settings.ini, qt5ct ...
;; Each target declares the settings it understands as capabilities.
;; Common settings are translated to each target's native form;
;; toolkit-specific settings are only sent to the toolkits they belong
;; to.  Atomicity across targets is not attempted; instead every
;; target reports its own outcome and the previous values are kept so
;; the last change can be restored.
;;
;; Target operations (all asynchronous, trailing callback):
;;   :read                     -> alist (SETTING . VALUE)
;;   :write CHANGES CURRENT    CHANGES and CURRENT are such alists
;; Optional synchronous operations:
;;   :label                    -> column title
;;   :canonical SETTING VALUE  -> VALUE as the target would read it back
;;   :note                     -> string explaining a caveat, or nil
;;   :restart-required         -> non-nil if running apps must restart

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-process)

(defgroup ecc-appearance nil
  "Appearance of GTK and Qt applications."
  :group 'ecc
  :prefix "ecc-appearance-")

(defcustom ecc-appearance-target-names nil
  "Names of appearance targets to use, or nil for every usable one.
Known targets: `gsettings', `gtk3', `gtk4', `qt5ct', `qt6ct'."
  :type '(repeat symbol))

(defconst ecc-appearance-settings
  '((font             "UI Font"          common  string)
    (font-size        "Font Size"        common  number)
    (color-scheme     "Color Scheme"     common  (choice default dark light))
    (icon-theme       "Icon Theme"       common  string)
    (cursor-theme     "Cursor Theme"     common  string)
    (cursor-size      "Cursor Size"      common  number)
    (gtk-theme        "GTK Theme"        toolkit string)
    (gtk-text-scaling "GTK Text Scaling" toolkit number)
    (qt-style         "Qt Style"         toolkit string)
    (qt-color-scheme  "Qt Color Scheme"  toolkit string))
  "Settings managed by the appearance domain: (NAME LABEL GROUP TYPE).")

(defun ecc-appearance-setting-label (setting)
  "Return the display label of SETTING."
  (nth 1 (assq setting ecc-appearance-settings)))

(defun ecc-appearance-setting-type (setting)
  "Return the type of SETTING."
  (nth 3 (assq setting ecc-appearance-settings)))

(defun ecc-appearance-validate (changes)
  "Signal `ecc-invalid-argument' unless CHANGES is a valid alist."
  (dolist (c changes)
    (let ((type (ecc-appearance-setting-type (car c)))
          (v (cdr c)))
      (unless (cond
               ((null type) nil)
               ((eq type 'string) (and (stringp v) (not (string-blank-p v))))
               ((eq type 'number) (and (numberp v) (> v 0)))
               ((eq (car-safe type) 'choice) (memq v (cdr type))))
        (signal 'ecc-invalid-argument
                (list (format "invalid value for %s" (car c)) v)))))
  changes)

;;;; Targets

(defun ecc-appearance-targets ()
  "Return the usable appearance targets, honoring the user's choice."
  (cl-remove-if-not
   (lambda (b) (or (null ecc-appearance-target-names)
                   (memq (ecc-backend-name b) ecc-appearance-target-names)))
   (ecc-domain-backends 'appearance)))

(defun ecc-appearance--op (target op)
  "Return operation OP of TARGET, or nil."
  (plist-get (ecc-backend-operations target) op))

(defun ecc-appearance-target-label (target)
  "Return the column title of TARGET."
  (let ((fn (ecc-appearance--op target :label)))
    (if fn (funcall fn) (symbol-name (ecc-backend-name target)))))

(defun ecc-appearance-target-note (target)
  "Return TARGET's caveat string, or nil."
  (let ((fn (ecc-appearance--op target :note)))
    (and fn (funcall fn))))

(defun ecc-appearance-supports-p (target setting)
  "Return non-nil if TARGET handles SETTING."
  (memq setting (ecc-backend-capabilities target)))

(defun ecc-appearance-canonical (target setting value)
  "Return VALUE of SETTING as TARGET would read it back."
  (let ((fn (ecc-appearance--op target :canonical)))
    (if fn (funcall fn setting value) value)))

(defun ecc-appearance--same-p (a b)
  "Return non-nil if setting values A and B are equivalent."
  (if (and (numberp a) (numberp b))
      (< (abs (- a b)) 0.001)
    (equal a b)))

;;;; Reading

(defun ecc-appearance-current ()
  "Return the cached values: alist of TARGET-NAME to settings alist."
  (ecc-state-get 'appearance 'current))

(defun ecc-appearance-get (target-name setting)
  "Return the cached value of SETTING for TARGET-NAME."
  (alist-get setting (alist-get target-name (ecc-appearance-current))))

(defun ecc-appearance--read-all (targets callback)
  "Read every target in TARGETS and call CALLBACK with two alists.
The first maps target names to values, the second to error strings."
  (let ((pending (length targets)) values errors)
    (if (zerop pending)
        (funcall callback nil nil)
      (dolist (target targets)
        (let ((name (ecc-backend-name target)))
          (funcall (ecc-appearance--op target :read)
                   (lambda (result)
                     (if (ecc-ok-p result)
                         (push (cons name (ecc-result-value result)) values)
                       (push (cons name (ecc-result-describe result)) errors))
                     (when (zerop (cl-decf pending))
                       (funcall callback values errors)))))))))

(defun ecc-appearance-read (&optional callback)
  "Re-read every target; call CALLBACK with an ok result of the values."
  (let ((gen (ecc-next-generation '(appearance . current))))
    (ecc-appearance--read-all
     (ecc-appearance-targets)
     (lambda (values errors)
       (when (ecc-current-generation-p '(appearance . current) gen)
         (ecc-state-put 'appearance 'current values)
         (ecc-state-put 'appearance 'read-errors errors))
       (when callback (funcall callback (ecc-ok values)))))))

;;;; Planning

(defun ecc-appearance-plan (changes &optional current targets)
  "Return what applying CHANGES would do to each target.
CURRENT defaults to the cached values and TARGETS to
`ecc-appearance-targets'.  The result is a list of plists
\(:target NAME :changes ((SETTING OLD NEW) ...) :unsupported (SETTING ...))
in target order.  NEW is already in the target's canonical form;
settings whose value would not change are left out."
  (let ((current (or current (ecc-appearance-current))))
    (mapcar
     (lambda (target)
       (let* ((name (ecc-backend-name target))
              (values (alist-get name current))
              diff unsupported)
         (dolist (c changes)
           (if (not (ecc-appearance-supports-p target (car c)))
               (push (car c) unsupported)
             (let ((old (alist-get (car c) values))
                   (new (ecc-appearance-canonical target (car c) (cdr c))))
               (unless (ecc-appearance--same-p old new)
                 (push (list (car c) old new) diff)))))
         (list :target name :changes (nreverse diff)
               :unsupported (nreverse unsupported))))
     (or targets (ecc-appearance-targets)))))

(defun ecc-appearance-format-plan (plan)
  "Return a human readable description of PLAN."
  (mapconcat
   (lambda (p)
     (concat
      (format "%s:\n" (plist-get p :target))
      (if (plist-get p :changes)
          (mapconcat (lambda (c)
                       (format "  %-16s %s -> %s\n"
                              (ecc-appearance-setting-label (nth 0 c))
                              (ecc-appearance-format-value (nth 0 c) (nth 1 c))
                              (ecc-appearance-format-value (nth 0 c) (nth 2 c))))
                     (plist-get p :changes) "")
        "  no change\n")
      (if (plist-get p :unsupported)
          (format "  not handled: %s\n"
                  (mapconcat #'ecc-appearance-setting-label
                             (plist-get p :unsupported) ", "))
        "")))
   plan "\n"))

;;;; Applying

(defvar ecc-appearance--snapshot nil
  "Values replaced by the last apply: alist TARGET-NAME -> changes alist.")

(defun ecc-appearance-has-snapshot-p ()
  "Return non-nil if `ecc-appearance-restore' has something to restore."
  (and ecc-appearance--snapshot t))

(defun ecc-appearance--verify (target wanted values)
  "Return the settings of WANTED that TARGET's re-read VALUES lack."
  (cl-loop for (setting . value) in wanted
           unless (ecc-appearance--same-p
                   (alist-get setting values)
                   (ecc-appearance-canonical target setting value))
           collect setting))

(defun ecc-appearance--apply-target (target wanted unsupported current callback)
  "Write WANTED to TARGET, re-read and verify, then call CALLBACK.
UNSUPPORTED lists requested settings TARGET does not handle.
CURRENT are TARGET's values before the change."
  (let ((name (ecc-backend-name target))
        (note (ecc-appearance-target-note target)))
    (cl-flet ((done (status &rest messages)
                (funcall callback
                         (ecc-result--create
                          :status status :target name
                          :value (mapcar #'car wanted)
                          :message (let ((m (delq nil (append messages
                                                              (list note)))))
                                     (and m (string-join m "; ")))))))
      (if (null wanted)
          (if unsupported
              (done 'unsupported
                    (format "does not handle %s"
                            (mapconcat #'ecc-appearance-setting-label
                                       unsupported ", ")))
            (done 'ok "already up to date"))
        (funcall
         (ecc-appearance--op target :write) wanted current
         (lambda (write-result)
           (funcall
            (ecc-appearance--op target :read)
            (lambda (read-result)
              (let ((missing (and (ecc-ok-p read-result)
                                  (ecc-appearance--verify
                                   target wanted (ecc-result-value read-result))))
                    (skipped (and unsupported
                                  (format "not handled: %s"
                                          (mapconcat #'ecc-appearance-setting-label
                                                     unsupported ", ")))))
                (cond
                 ((not (ecc-ok-p write-result))
                  (done 'error (ecc-result-message write-result)))
                 ((not (ecc-ok-p read-result))
                  (done 'error (format "could not re-read: %s"
                                       (ecc-result-message read-result))))
                 (missing
                  (done 'error
                        (format "not applied: %s"
                                (mapconcat #'ecc-appearance-setting-label
                                           missing ", "))
                        skipped))
                 (t
                  (let ((restart (ecc-appearance--op target :restart-required)))
                    (done (if (and restart (funcall restart))
                              'restart-required 'ok)
                          skipped)))))))))))))

(defun ecc-appearance--apply-per-target (per-target callback &optional snapshot)
  "Apply PER-TARGET changes and call CALLBACK with an ok result.
PER-TARGET maps target names to (WANTED . UNSUPPORTED).  The result
value is a list of per-target `ecc-result's.  When SNAPSHOT is
non-nil, the replaced values are remembered for restoring."
  (ecc-queue-push
   "appearance"
   (lambda (done)
     (let ((targets (cl-remove-if-not
                     (lambda (b) (assq (ecc-backend-name b) per-target))
                     (ecc-appearance-targets))))
       (ecc-appearance--read-all
        targets
        (lambda (values _errors)
          (let ((pending (length targets)) results old)
            (if (zerop pending)
                (progn (funcall done) (funcall callback (ecc-ok nil)))
              (dolist (target targets)
                (let* ((name (ecc-backend-name target))
                       (current (alist-get name values))
                       (entry (alist-get name per-target))
                       (wanted (cl-remove-if
                                (lambda (c)
                                  (ecc-appearance--same-p
                                   (alist-get (car c) current)
                                   (ecc-appearance-canonical target (car c) (cdr c))))
                                (car entry))))
                  (push (cons name (mapcar (lambda (c)
                                             (cons (car c)
                                                   (alist-get (car c) current)))
                                           wanted))
                        old)
                  (ecc-appearance--apply-target
                   target wanted (cdr entry) current
                   (lambda (result)
                     (push result results)
                     (when (zerop (cl-decf pending))
                       (let ((ordered
                              (mapcar (lambda (b)
                                        (cl-find (ecc-backend-name b) results
                                                 :key #'ecc-result-target))
                                      targets)))
                         (when snapshot
                           ;; Previously unset values cannot be restored
                           ;; by writing, so they are left out.
                           (setq ecc-appearance--snapshot
                                 (cl-loop for (tname . vals) in old
                                          for kept = (cl-remove-if-not #'cdr vals)
                                          when kept collect (cons tname kept))))
                         (ecc-state-put 'appearance 'last-results ordered)
                         (funcall done)
                         (ecc-appearance-read)
                         (funcall callback (ecc-ok ordered))))))))))))))))

(defun ecc-appearance-apply (changes &optional callback)
  "Apply the settings alist CHANGES to every target that handles them.
CALLBACK receives an ok result whose value lists one `ecc-result'
per target: `ok', `restart-required', `unsupported' or `error'."
  (ecc-appearance-validate changes)
  (ecc-appearance--apply-per-target
   (mapcar (lambda (target)
             (cons (ecc-backend-name target)
                   (cons (cl-remove-if-not
                          (lambda (c) (ecc-appearance-supports-p target (car c)))
                          changes)
                         (cl-loop for c in changes
                                  unless (ecc-appearance-supports-p target (car c))
                                  collect (car c)))))
           (ecc-appearance-targets))
   (or callback #'ignore)
   t))

(defun ecc-appearance-set (&rest args)
  "Keyword front end to `ecc-appearance-apply'.
ARGS are setting keywords such as :font \"HackGen\" :font-size 11
:color-scheme \\='dark, plus an optional :callback."
  (let ((callback (plist-get args :callback)) changes)
    (cl-loop for (k v) on args by #'cddr
             unless (eq k :callback)
             do (push (cons (intern (substring (symbol-name k) 1)) v) changes))
    (ecc-appearance-apply (nreverse changes) callback)))

(defun ecc-appearance-restore (&optional callback)
  "Restore the values replaced by the last apply.
Settings that were unset before cannot be unset again and are kept."
  (unless ecc-appearance--snapshot
    (user-error "Nothing to restore"))
  (let ((snapshot ecc-appearance--snapshot))
    (setq ecc-appearance--snapshot nil)
    (ecc-appearance--apply-per-target
     (mapcar (lambda (o) (cons (car o) (cons (cdr o) nil))) snapshot)
     (or callback #'ignore))))

(defun ecc-appearance-describe-results (results)
  "Return a multi-line summary of per-target RESULTS."
  (mapconcat #'ecc-result-describe results "\n"))

;;;; Live updates

(defun ecc-appearance-watch (owner)
  "Keep appearance values live on behalf of OWNER."
  (ecc-watch 'appearance owner #'ecc-appearance-read))

(defun ecc-appearance-unwatch (owner)
  "Stop live appearance updates on behalf of OWNER."
  (ecc-unwatch 'appearance owner))

;;;; Candidates

(defun ecc-appearance--data-dirs (sub)
  "Return existing directories SUB under the XDG data locations."
  (let ((dirs (append
               (list (expand-file-name (concat "." sub) "~")
                     (expand-file-name sub (or (getenv "XDG_DATA_HOME")
                                               "~/.local/share")))
               (mapcar (lambda (d) (expand-file-name sub d))
                       (split-string (or (getenv "XDG_DATA_DIRS")
                                         "/usr/local/share:/usr/share")
                                     ":" t)))))
    (cl-remove-duplicates (cl-remove-if-not #'file-directory-p dirs)
                          :test #'equal :from-end t)))

(defun ecc-appearance--theme-dirs (sub predicate)
  "Return sorted names of theme dirs under SUB satisfying PREDICATE."
  (sort (cl-remove-duplicates
         (cl-loop for dir in (ecc-appearance--data-dirs sub)
                  append (cl-loop for name in (directory-files dir nil "\\`[^.]")
                                  for path = (expand-file-name name dir)
                                  when (and (file-directory-p path)
                                            (funcall predicate path))
                                  collect name))
         :test #'equal)
        #'string-collate-lessp))

(defun ecc-appearance-icon-themes ()
  "Return installed icon theme names."
  (ecc-appearance--theme-dirs
   "icons"
   (lambda (path)
     (let ((index (expand-file-name "index.theme" path)))
       (and (file-exists-p index)
            (with-temp-buffer
              (insert-file-contents index)
              (re-search-forward "^Directories[ \t]*=" nil t)))))))

(defun ecc-appearance-cursor-themes ()
  "Return installed cursor theme names."
  (ecc-appearance--theme-dirs
   "icons" (lambda (path) (file-directory-p (expand-file-name "cursors" path)))))

(defun ecc-appearance-gtk-themes ()
  "Return installed GTK 3 theme names, including built-in ones."
  (sort (cl-remove-duplicates
         (append '("Adwaita" "HighContrast" "HighContrastInverse")
                 (ecc-appearance--theme-dirs
                  "themes"
                  (lambda (p) (file-directory-p (expand-file-name "gtk-3.0" p)))))
         :test #'equal)
        #'string-collate-lessp))

(defun ecc-appearance-fonts (callback)
  "Call CALLBACK with a result listing font family names."
  (ecc-process-run
   "fc-list" '(":" "family")
   (lambda (r)
     (funcall callback
              (if (not (ecc-ok-p r))
                  r
                (ecc-ok (sort (cl-remove-duplicates
                               (mapcar (lambda (line)
                                         (car (split-string line "," t)))
                                       (split-string (ecc-result-value r) "\n" t))
                               :test #'equal)
                              #'string-collate-lessp)))))))

(defvar ecc-appearance-candidate-functions nil
  "Alist of SETTING to a function returning extra completion candidates.
Backends add entries for toolkit-specific settings.")

(defun ecc-appearance-candidates (setting)
  "Return completion candidates for SETTING (may block on fc-list)."
  (pcase setting
    ('font (ecc-await #'ecc-appearance-fonts))
    ('icon-theme (ecc-appearance-icon-themes))
    ('cursor-theme (ecc-appearance-cursor-themes))
    ('gtk-theme (ecc-appearance-gtk-themes))
    ('color-scheme '("default" "dark" "light"))
    (_ (let ((fn (alist-get setting ecc-appearance-candidate-functions)))
         (and fn (funcall fn))))))

;;;; Presentation helpers

(defvar ecc-appearance-value-formatters nil
  "Alist of SETTING to a function formatting its value for display.")

(defun ecc-appearance-format-value (setting value)
  "Return VALUE of SETTING as display text."
  (let ((fn (alist-get setting ecc-appearance-value-formatters)))
    (cond ((null value) "unset")
          (fn (funcall fn value))
          ((symbolp value) (symbol-name value))
          ((floatp value) (format "%g" value))
          (t (format "%s" value)))))

(defun ecc-appearance-status ()
  "Return a one-line summary of the appearance of the first target."
  (let* ((current (ecc-appearance-current))
         (values (cdar current)))
    (cond
     (values
      (string-join
       (delq nil
             (list (let ((f (alist-get 'font values))
                         (s (alist-get 'font-size values)))
                     (and f (if s (format "%s %s" f
                                          (ecc-appearance-format-value
                                           'font-size s))
                              f)))
                   (let ((c (alist-get 'color-scheme values)))
                     (and c (symbol-name c)))
                   (let ((i (alist-get 'icon-theme values)))
                     (and i (format "icons %s" i)))))
       " · "))
     ((ecc-state-get 'appearance 'read-errors)
      (format "%s" (cdar (ecc-state-get 'appearance 'read-errors))))
     (t "loading..."))))

(provide 'ecc-appearance)
;;; ecc-appearance.el ends here
