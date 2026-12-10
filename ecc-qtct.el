;;; ecc-qtct.el --- qt5ct / qt6ct appearance targets  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Targets for qt5ct.conf and qt6ct.conf.  Qt applications only read
;; these files when the qt5ct/qt6ct platform theme is active
;; (QT_QPA_PLATFORMTHEME), which the target reports as a note, as it
;; does when Qt follows the GTK3 settings instead.  The
;; font is stored in QFont::toString form; only its family and size
;; fields are changed, the remaining fields are kept.

;;; Code:

(require 'cl-lib)
(require 'filenotify)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-ini)
(require 'ecc-appearance)

(defvar ecc-qtct-config-directory
  (expand-file-name (or (getenv "XDG_CONFIG_HOME") "~/.config"))
  "Base directory holding qt5ct/ and qt6ct/.")

(defun ecc-qtct-file (tool)
  "Return the configuration file of TOOL (\"qt5ct\" or \"qt6ct\")."
  (expand-file-name (format "%s/%s.conf" tool tool) ecc-qtct-config-directory))

(defconst ecc-qtct--default-font-tail
  '(("qt5ct" . "-1,5,50,0,0,0,0,0")
    ("qt6ct" . "-1,5,400,0,0,0,0,0,0,0,0,0,0,1"))
  "QFont::toString fields after family and size used for new fonts.")

(defun ecc-qtct--unquote (value)
  "Remove QSettings double quotes around VALUE."
  (if (and value (string-match "\\`\"\\(.*\\)\"\\'" value))
      (replace-regexp-in-string "\\\\\\(.\\)" "\\1" (match-string 1 value) t)
    value))

(defun ecc-qtct-parse-font (value)
  "Parse a QFont::toString VALUE into (FAMILY SIZE . REST-FIELDS)."
  (let ((fields (split-string (ecc-qtct--unquote value) ",")))
    (cons (car fields)
          (cons (and (cadr fields) (string-to-number (cadr fields)))
                (cddr fields)))))

(defun ecc-qtct-format-font (tool family size old)
  "Return a quoted QFont string for FAMILY at SIZE.
Fields beyond family and size are taken from the OLD font string, or
defaults for TOOL."
  (when (string-match-p "[\",]" family)
    (signal 'ecc-invalid-argument (list "font family cannot contain , or \"" family)))
  (let ((tail (if old
                  (string-join (cddr (ecc-qtct-parse-font old)) ",")
                (alist-get tool ecc-qtct--default-font-tail nil nil #'equal))))
    (format "\"%s,%s%s\"" family
            (if (= size (truncate size)) (truncate size) size)
            (if (string-empty-p tail) "" (concat "," tail)))))

(defun ecc-qtct-color-schemes (tool)
  "Return color scheme files available to TOOL."
  (cl-loop for dir in (append
                       (list (expand-file-name (concat tool "/colors")
                                               ecc-qtct-config-directory))
                       (mapcar (lambda (d) (expand-file-name (concat tool "/colors") d))
                               (split-string (or (getenv "XDG_DATA_DIRS")
                                                 "/usr/local/share:/usr/share")
                                             ":" t)))
           when (file-directory-p dir)
           append (directory-files dir t "\\.conf\\'")))

(defun ecc-qtct-styles (tool)
  "Return Qt style names likely available to TOOL."
  (let ((dirs (if (equal tool "qt6ct")
                  '("/usr/lib/qt6/plugins/styles" "/usr/lib64/qt6/plugins/styles")
                '("/usr/lib/qt/plugins/styles" "/usr/lib/qt5/plugins/styles"
                  "/usr/lib64/qt5/plugins/styles"))))
    (cl-remove-duplicates
     (append '("Fusion" "Windows")
             (cl-loop for dir in dirs
                      when (file-directory-p dir)
                      append (cl-loop for f in (directory-files dir nil "\\.so\\'")
                                      collect
                                      (pcase f
                                        ((rx "breeze") "Breeze")
                                        ((rx "kvantum") "kvantum")
                                        ((rx "qt5ct-style") "qt5ct-style")
                                        ((rx "qt6ct-style") "qt6ct-style")
                                        ((rx "oxygen") "Oxygen")
                                        (_ (file-name-base f))))))
     :test #'equal)))

(defun ecc-qtct-decode (parsed)
  "Return the settings alist found in PARSED qtct configuration."
  (let (out)
    (let ((style (ecc-ini-get parsed "Appearance" "style"))
          (icons (ecc-ini-get parsed "Appearance" "icon_theme"))
          (scheme (ecc-ini-get parsed "Appearance" "color_scheme_path"))
          (custom (ecc-ini-get parsed "Appearance" "custom_palette"))
          (font (ecc-ini-get parsed "Fonts" "general")))
      (when (and style (not (string-empty-p style)))
        (push (cons 'qt-style (ecc-qtct--unquote style)) out))
      (when (and icons (not (string-empty-p icons)))
        (push (cons 'icon-theme (ecc-qtct--unquote icons)) out))
      ;; The scheme only takes effect with a custom palette.
      (when (and scheme (not (string-empty-p scheme))
                 (member custom '("true" "1")))
        (push (cons 'qt-color-scheme (ecc-qtct--unquote scheme)) out))
      (when (and font (not (string-empty-p font)))
        (let ((f (ecc-qtct-parse-font font)))
          (push (cons 'font (car f)) out)
          (when (cadr f) (push (cons 'font-size (cadr f)) out)))))
    out))

(defun ecc-qtct-encode (tool changes current old-font)
  "Return assignments for CHANGES of TOOL given CURRENT and OLD-FONT."
  (let (out)
    (pcase-dolist (`(,setting . ,value) changes)
      (pcase setting
        ('qt-style (push (list "Appearance" "style" value) out))
        ('icon-theme (push (list "Appearance" "icon_theme" value) out))
        ('qt-color-scheme
         (push (list "Appearance" "color_scheme_path" value) out)
         (push (list "Appearance" "custom_palette" "true") out))))
    (when (or (assq 'font changes) (assq 'font-size changes))
      (let ((family (or (alist-get 'font changes) (alist-get 'font current)))
            (size (or (alist-get 'font-size changes)
                      (alist-get 'font-size current) 10)))
        (when family
          (push (list "Fonts" "general"
                      (ecc-qtct-format-font tool family size old-font))
                out))))
    (nreverse out)))

(defun ecc-qtct--read (tool callback)
  "Read TOOL's configuration and call CALLBACK."
  (funcall callback
           (condition-case e
               (ecc-ok (ecc-qtct-decode
                        (ecc-ini-parse (ecc-ini-read-file (ecc-qtct-file tool)))))
             (file-error (ecc-fail 'error (error-message-string e))))))

(defun ecc-qtct--write (tool changes current callback)
  "Write CHANGES to TOOL's configuration and call CALLBACK."
  (funcall
   callback
   (condition-case e
       (let* ((file (ecc-qtct-file tool))
              (old-font (ecc-ini-get (ecc-ini-parse (ecc-ini-read-file file))
                                     "Fonts" "general")))
         (ecc-ini-update-file file (ecc-qtct-encode tool changes current old-font))
         (ecc-ok))
     (ecc-invalid-argument (ecc-fail 'error (error-message-string e)))
     (file-error (ecc-fail 'error (error-message-string e))))))

(defconst ecc-qtct-gtk-desktops
  '("GNOME" "X-CINNAMON" "UNITY" "MATE" "XFCE" "LXDE")
  "Desktop names for which Qt picks its GTK3 platform theme.")

(defun ecc-qtct-qt-theme-source ()
  "Return where Qt applications take fonts and icons from.
The symbol `qtct' means qt5ct/qt6ct, `gtk3' means the GTK3 settings:
either directly, or through the xdgdesktopportal theme, which hands
everything but dialogs to the theme of a GTK-based XDG_CURRENT_DESKTOP.
nil means neither."
  (let ((theme (getenv "QT_QPA_PLATFORMTHEME"))
        (desktops (split-string (upcase (or (getenv "XDG_CURRENT_DESKTOP") ""))
                                ":" t)))
    (cond ((member theme '("qt5ct" "qt6ct")) 'qtct)
          ((equal theme "gtk3") 'gtk3)
          ((and (equal theme "xdgdesktopportal")
                (cl-intersection desktops ecc-qtct-gtk-desktops
                                 :test #'equal))
           'gtk3))))

(defun ecc-qtct--note (tool)
  "Explain when TOOL's file is probably ignored by Qt applications."
  (let ((theme (getenv "QT_QPA_PLATFORMTHEME")))
    (pcase (ecc-qtct-qt-theme-source)
      ('qtct nil)
      ('gtk3 (format "Qt apps follow the GTK3 settings (QT_QPA_PLATFORMTHEME=%s), \
not %s.conf"
                     theme tool))
      (_ (format "QT_QPA_PLATFORMTHEME is %s, so Qt apps may not read %s.conf"
                 (if theme (format "\"%s\"" theme) "unset") tool)))))

(defun ecc-qtct--subscribe (tool handler)
  "Watch TOOL's configuration file and call HANDLER on changes."
  (let ((dir (file-name-directory (ecc-qtct-file tool))))
    (when (file-directory-p dir)
      (ignore-errors
        (file-notify-add-watch
         dir '(change)
         (lambda (event)
           (when (equal (file-name-nondirectory (nth 2 event))
                        (concat tool ".conf"))
             (funcall handler event))))))))

(dolist (tool '("qt5ct" "qt6ct"))
  (ecc-register-backend
   (ecc-backend-create
    :name (intern tool)
    :domain 'appearance
    :available-p (lambda () (or (executable-find tool)
                                (file-exists-p (ecc-qtct-file tool))))
    :capabilities '(font font-size icon-theme qt-style qt-color-scheme)
    :operations (list :read (lambda (cb) (ecc-qtct--read tool cb))
                      :write (lambda (ch cur cb) (ecc-qtct--write tool ch cur cb))
                      :note (lambda () (ecc-qtct--note tool))
                      :restart-required #'always
                      :label (lambda () tool))
    :subscribe (lambda (handler) (ecc-qtct--subscribe tool handler))
    :unsubscribe #'file-notify-rm-watch)))

(setf (alist-get 'qt-style ecc-appearance-candidate-functions)
      (lambda () (cl-remove-duplicates
                  (append (ecc-qtct-styles "qt5ct") (ecc-qtct-styles "qt6ct"))
                  :test #'equal)))

(setf (alist-get 'qt-color-scheme ecc-appearance-candidate-functions)
      (lambda () (cl-remove-duplicates
                  (append (ecc-qtct-color-schemes "qt5ct")
                          (ecc-qtct-color-schemes "qt6ct"))
                  :test #'equal)))

(setf (alist-get 'qt-color-scheme ecc-appearance-value-formatters)
      #'file-name-base)

(provide 'ecc-qtct)
;;; ecc-qtct.el ends here
