;;; ecc-gtk.el --- GTK settings.ini appearance targets  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Targets for ~/.config/gtk-3.0/settings.ini and gtk-4.0/settings.ini.
;; GTK reads these files at start-up (they matter most on X11/XWayland
;; and outside GNOME), so running applications must be restarted.
;; Unknown keys and comments in the files are preserved.

;;; Code:

(require 'cl-lib)
(require 'filenotify)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-ini)
(require 'ecc-appearance)

(defvar ecc-gtk-config-directory
  (expand-file-name (or (getenv "XDG_CONFIG_HOME") "~/.config"))
  "Base directory holding gtk-3.0/ and gtk-4.0/.")

(defconst ecc-gtk--keys
  '((gtk-theme . "gtk-theme-name")
    (icon-theme . "gtk-icon-theme-name")
    (cursor-theme . "gtk-cursor-theme-name")
    (cursor-size . "gtk-cursor-theme-size")
    (color-scheme . "gtk-application-prefer-dark-theme"))
  "Settings that map one-to-one onto a key.  Fonts use gtk-font-name.")

(defun ecc-gtk-settings-file (version)
  "Return the settings.ini path for GTK VERSION (3 or 4)."
  (expand-file-name (format "gtk-%d.0/settings.ini" version)
                    ecc-gtk-config-directory))

(defun ecc-gtk--split-font (font-name)
  "Split FONT-NAME like \"HackGen 14\" into (FAMILY . SIZE)."
  (if (string-match "\\`\\(.*?\\),? +\\([0-9.]+\\)\\'" font-name)
      (cons (match-string 1 font-name)
            (string-to-number (match-string 2 font-name)))
    (cons font-name nil)))

(defun ecc-gtk-decode (parsed)
  "Return the settings alist found in PARSED settings.ini."
  (let (out)
    (pcase-dolist (`(,setting . ,key) ecc-gtk--keys)
      (let ((v (ecc-ini-get parsed "Settings" key)))
        (when (and v (not (string-empty-p v)))
          (push (cons setting
                      (pcase setting
                        ('cursor-size (string-to-number v))
                        ('color-scheme
                         (if (member (downcase v) '("true" "1")) 'dark 'light))
                        (_ v)))
                out))))
    (let ((font (ecc-ini-get parsed "Settings" "gtk-font-name")))
      (when (and font (not (string-empty-p font)))
        (let ((split (ecc-gtk--split-font font)))
          (push (cons 'font (car split)) out)
          (when (cdr split) (push (cons 'font-size (cdr split)) out)))))
    out))

(defun ecc-gtk-encode (changes current)
  "Return (SECTION KEY VALUE) assignments for CHANGES given CURRENT."
  (let (out)
    (pcase-dolist (`(,setting . ,value) changes)
      (let ((key (alist-get setting ecc-gtk--keys)))
        (when key
          (push (list "Settings" key
                      (pcase setting
                        ('color-scheme (if (eq value 'dark) "true" "false"))
                        (_ (format "%s" value))))
                out))))
    (when (or (assq 'font changes) (assq 'font-size changes))
      (let ((family (or (alist-get 'font changes) (alist-get 'font current)))
            (size (or (alist-get 'font-size changes)
                      (alist-get 'font-size current) 11)))
        (when family
          (push (list "Settings" "gtk-font-name"
                      (format "%s %s" family
                              (if (= size (truncate size)) (truncate size) size)))
                out))))
    (nreverse out)))

(defun ecc-gtk--read (version callback)
  "Read GTK VERSION settings and call CALLBACK."
  (funcall callback
           (condition-case e
               (ecc-ok (ecc-gtk-decode
                        (ecc-ini-parse
                         (ecc-ini-read-file (ecc-gtk-settings-file version)))))
             (file-error (ecc-fail 'error (error-message-string e))))))

(defun ecc-gtk--write (version changes current callback)
  "Write CHANGES to GTK VERSION settings and call CALLBACK."
  (funcall callback
           (condition-case e
               (progn
                 (ecc-ini-update-file (ecc-gtk-settings-file version)
                                      (ecc-gtk-encode changes current))
                 (ecc-ok))
             (file-error (ecc-fail 'error (error-message-string e))))))

(defun ecc-gtk--canonical (setting value)
  "Return VALUE of SETTING the way settings.ini reads it back."
  (pcase setting
    ;; Only a dark preference can be expressed.
    ('color-scheme (if (eq value 'dark) 'dark 'light))
    (_ value)))

(defun ecc-gtk--installed-p (version)
  "Return non-nil if GTK VERSION seems to be in use."
  (or (file-directory-p (file-name-directory (ecc-gtk-settings-file version)))
      (file-expand-wildcards (format "/usr/lib*/libgtk-%d.so*" version))
      (file-expand-wildcards (format "/usr/lib/*/libgtk-%d.so*" version))))

(defun ecc-gtk--subscribe (version handler)
  "Watch GTK VERSION's settings file and call HANDLER on changes."
  (let* ((file (ecc-gtk-settings-file version))
         (dir (file-name-directory file)))
    (when (file-directory-p dir)
      (ignore-errors
        (file-notify-add-watch
         dir '(change)
         (lambda (event)
           (when (equal (file-name-nondirectory (nth 2 event)) "settings.ini")
             (funcall handler event))))))))

(dolist (version '(3 4))
  (ecc-register-backend
   (ecc-backend-create
    :name (intern (format "gtk%d" version))
    :domain 'appearance
    :available-p (lambda () (ecc-gtk--installed-p version))
    :capabilities '(font font-size color-scheme icon-theme cursor-theme
                    cursor-size gtk-theme)
    :operations (list :read (lambda (cb) (ecc-gtk--read version cb))
                      :write (lambda (ch cur cb) (ecc-gtk--write version ch cur cb))
                      :canonical #'ecc-gtk--canonical
                      :restart-required #'always
                      :label (lambda () (format "GTK%d ini" version)))
    :subscribe (lambda (handler) (ecc-gtk--subscribe version handler))
    :unsubscribe #'file-notify-rm-watch)))

(provide 'ecc-gtk)
;;; ecc-gtk.el ends here
