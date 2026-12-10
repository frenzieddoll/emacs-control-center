;;; ecc-gsettings.el --- GSettings appearance target  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Reads and writes org.gnome.desktop.interface through the
;; `gsettings' command.  GTK applications on Wayland, the Settings
;; portal and many desktop components follow these keys live.

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-process)
(require 'ecc-appearance)

(defvar ecc-gsettings-program "gsettings"
  "The gsettings executable.")

(defconst ecc-gsettings-schema "org.gnome.desktop.interface")

(defconst ecc-gsettings--keys
  '((gtk-theme . "gtk-theme")
    (icon-theme . "icon-theme")
    (cursor-theme . "cursor-theme")
    (cursor-size . "cursor-size")
    (color-scheme . "color-scheme")
    (gtk-text-scaling . "text-scaling-factor"))
  "Settings that map one-to-one onto a key.  Fonts use font-name.")

;;;; GVariant text

(defun ecc-gsettings-parse-value (text)
  "Parse the GVariant TEXT printed by gsettings into a Lisp value."
  (let ((text (string-trim text)))
    (cond
     ((string-match "\\`'\\(\\(?:[^'\\\\]\\|\\\\.\\)*\\)'\\'" text)
      (replace-regexp-in-string "\\\\\\(.\\)" "\\1" (match-string 1 text) t))
     ((string-match "\\`\"\\(\\(?:[^\"\\\\]\\|\\\\.\\)*\\)\"\\'" text)
      (replace-regexp-in-string "\\\\\\(.\\)" "\\1" (match-string 1 text) t))
     ((string-match "\\`\\(?:u?int[0-9]+\\|double\\|byte\\) \\(.*\\)\\'" text)
      (ecc-gsettings-parse-value (match-string 1 text)))
     ((string-match-p "\\`-?[0-9]+\\'" text) (string-to-number text))
     ((string-match-p "\\`-?[0-9]*\\.[0-9]+\\(?:e[-+]?[0-9]+\\)?\\'" text)
      (string-to-number text))
     ((equal text "true") t)
     ((equal text "false") nil)
     (t text))))

(defun ecc-gsettings-format-value (value)
  "Return VALUE as GVariant text for `gsettings set'."
  (cond
   ((stringp value)
    (concat "'" (replace-regexp-in-string "[\\\\']" "\\\\\\&" value t) "'"))
   ((integerp value) (number-to-string value))
   ((floatp value) (format "%.6g" value))
   ((eq value t) "true")
   ((null value) "false")
   (t (error "Cannot encode %S" value))))

;;;; Mapping

(defun ecc-gsettings-split-font (font-name)
  "Split a Pango FONT-NAME like \"HackGen Bold 12\" into (FAMILY . SIZE)."
  (if (string-match "\\`\\(.*?\\),? +\\([0-9.]+\\)\\'" font-name)
      (cons (match-string 1 font-name)
            (string-to-number (match-string 2 font-name)))
    (cons font-name nil)))

(defun ecc-gsettings--decode (raw)
  "Convert RAW alist of key strings to settings alist."
  (let (out)
    (pcase-dolist (`(,setting . ,key) ecc-gsettings--keys)
      (let ((cell (assoc key raw)))
        (when cell
          (let ((v (cdr cell)))
            (push (cons setting
                        (pcase setting
                          ('color-scheme
                           (pcase v ("prefer-dark" 'dark) ("prefer-light" 'light)
                                  (_ 'default)))
                          ((or 'gtk-theme 'icon-theme 'cursor-theme)
                           (and (stringp v) (not (string-empty-p v)) v))
                          ('cursor-size (and (numberp v) (> v 0) v))
                          (_ v)))
                  out)))))
    (let ((font (cdr (assoc "font-name" raw))))
      (when (and (stringp font) (not (string-empty-p font)))
        (let ((split (ecc-gsettings-split-font font)))
          (push (cons 'font (car split)) out)
          (when (cdr split) (push (cons 'font-size (cdr split)) out)))))
    (cl-remove-if (lambda (c) (null (cdr c))) out)))

(defun ecc-gsettings--encode (changes current)
  "Return ((KEY . GVARIANT-TEXT) ...) for CHANGES given CURRENT values."
  (let (out)
    (pcase-dolist (`(,setting . ,value) changes)
      (let ((key (alist-get setting ecc-gsettings--keys)))
        (when key
          (push (cons key
                      (ecc-gsettings-format-value
                       (pcase setting
                         ('color-scheme
                          (pcase value ('dark "prefer-dark") ('light "prefer-light")
                                 (_ "default")))
                         ('gtk-text-scaling (float value))
                         (_ value))))
                out))))
    (when (or (assq 'font changes) (assq 'font-size changes))
      (let ((family (or (alist-get 'font changes) (alist-get 'font current)))
            (size (or (alist-get 'font-size changes)
                      (alist-get 'font-size current) 11)))
        (when family
          (push (cons "font-name"
                      (ecc-gsettings-format-value
                       (format "%s %s" family
                               (if (= size (truncate size)) (truncate size) size))))
                out))))
    (nreverse out)))

;;;; Operations

(defun ecc-gsettings--read (callback)
  "Read the interface schema and call CALLBACK."
  (ecc-process-run
   ecc-gsettings-program (list "list-recursively" ecc-gsettings-schema)
   (lambda (r)
     (funcall
      callback
      (if (not (ecc-ok-p r))
          r
        (ecc-ok
         (ecc-gsettings--decode
          (delq nil
                (mapcar (lambda (line)
                          (when (string-match "\\`[^ ]+ \\([^ ]+\\) \\(.*\\)\\'" line)
                            (cons (match-string 1 line)
                                  (ecc-gsettings-parse-value (match-string 2 line)))))
                        (split-string (ecc-result-value r) "\n" t))))
         'gsettings))))))

(defun ecc-gsettings--write (changes current callback)
  "Write CHANGES (given CURRENT values) one key at a time."
  (let ((pairs (ecc-gsettings--encode changes current))
        (failures nil))
    (cl-labels ((next ()
                  (if (null pairs)
                      (funcall callback
                               (if failures
                                   (ecc-fail 'error (string-join (nreverse failures) "; ")
                                             'gsettings)
                                 (ecc-ok nil 'gsettings)))
                    (let ((pair (pop pairs)))
                      (ecc-process-run
                       ecc-gsettings-program
                       (list "set" ecc-gsettings-schema (car pair) (cdr pair))
                       (lambda (r)
                         (unless (ecc-ok-p r)
                           (push (format "%s: %s" (car pair) (ecc-result-message r))
                                 failures))
                         (next)))))))
      (next))))

(defvar ecc-gsettings--available 'unknown
  "Cached result of the schema check; reset to `unknown' to re-check.")

(defun ecc-gsettings--available-p ()
  "Return non-nil if gsettings knows the interface schema."
  (when (eq ecc-gsettings--available 'unknown)
    (setq ecc-gsettings--available
          (and (executable-find ecc-gsettings-program)
               (eq 0 (ignore-errors
                       (call-process ecc-gsettings-program nil nil nil
                                     "list-keys" ecc-gsettings-schema))))))
  ecc-gsettings--available)

(defun ecc-gsettings--canonical (setting value)
  "Return VALUE of SETTING the way gsettings reads it back."
  (pcase setting
    ('gtk-text-scaling (float value))
    (_ value)))

(defun ecc-gsettings--subscribe (handler)
  "Call HANDLER whenever a key of the schema changes."
  (ecc-process-watch ecc-gsettings-program
                     (list "monitor" ecc-gsettings-schema)
                     handler))

(ecc-register-backend
 (ecc-backend-create
  :name 'gsettings
  :domain 'appearance
  :available-p #'ecc-gsettings--available-p
  :capabilities '(font font-size color-scheme icon-theme cursor-theme
                  cursor-size gtk-theme gtk-text-scaling)
  :operations (list :read #'ecc-gsettings--read
                    :write #'ecc-gsettings--write
                    :canonical #'ecc-gsettings--canonical
                    :label (lambda () "GSettings"))
  :subscribe #'ecc-gsettings--subscribe
  :unsubscribe (lambda (proc) (when (process-live-p proc) (delete-process proc)))))

(provide 'ecc-gsettings)
;;; ecc-gsettings.el ends here
