;;; ecc-ini.el --- Minimal format-preserving INI editing  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Read and edit INI style configuration files (GTK settings.ini,
;; qt5ct.conf, ...) without disturbing anything ecc does not touch:
;; comments, unknown sections and keys, ordering and the spacing
;; around `=' are kept.  Values are handled as raw strings; quoting
;; rules of a particular format belong to its backend.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst ecc-ini--section-regexp "\\`[ \t]*\\[\\([^]]*\\)\\][ \t]*\\'")

(defun ecc-ini--key-regexp (key)
  "Return a regexp matching a line that assigns KEY."
  (concat "\\`\\([ \t]*" (regexp-quote key) "[ \t]*=[ \t]*\\)\\(.*\\)\\'"))

(defun ecc-ini-parse (text)
  "Parse INI TEXT into an alist of (SECTION . ((KEY . VALUE) ...)).
Keys and values are trimmed strings.  Lines before any section are
filed under the section named \"\"."
  (let ((section "") (result (list (list ""))))
    (dolist (line (split-string text "\n"))
      (cond
       ((string-match ecc-ini--section-regexp line)
        (setq section (match-string 1 line))
        (unless (assoc section result)
          (setq result (append result (list (list section))))))
       ((string-match "\\`[ \t]*[#;]" line))
       ((string-match "\\`[ \t]*\\([^=]*?\\)[ \t]*=[ \t]*\\(.*?\\)[ \t\r]*\\'" line)
        (let ((cell (assoc section result)))
          (setcdr cell (append (cdr cell)
                               (list (cons (match-string 1 line)
                                           (match-string 2 line)))))))))
    result))

(defun ecc-ini-get (parsed section key)
  "Return the value of KEY in SECTION of PARSED, or nil."
  (cdr (assoc key (cdr (assoc section parsed)))))

(defun ecc-ini--separator (lines)
  "Guess the assignment style used in LINES: \" = \" or \"=\"."
  (if (cl-some (lambda (l) (string-match-p "\\`[^=[#;]*[^ \t=] = " l)) lines)
      " = "
    "="))

(defun ecc-ini-set (text section key value)
  "Return TEXT with KEY in SECTION set to the raw string VALUE.
An existing assignment is rewritten in place keeping its spacing; a
new key is added at the end of its section; a missing section is
appended to the end of TEXT."
  (let* ((lines (split-string text "\n"))
         (n (length lines))
         (start (cl-position-if
                 (lambda (l) (and (string-match ecc-ini--section-regexp l)
                                  (equal (match-string 1 l) section)))
                 lines))
         (sep (ecc-ini--separator lines)))
    (if (null start)
        (let ((body (string-trim-right text)))
          (concat body (if (string-empty-p body) "" "\n\n")
                  "[" section "]\n" key sep value "\n"))
      (let* ((end (or (cl-position-if
                       (lambda (l) (string-match-p ecc-ini--section-regexp l))
                       lines :start (1+ start))
                      n))
             (re (ecc-ini--key-regexp key))
             (hit (cl-position-if (lambda (l) (string-match-p re l))
                                  lines :start (1+ start) :end end)))
        (if hit
            (let ((line (nth hit lines)))
              (string-match re line)
              (setf (nth hit lines) (concat (match-string 1 line) value)))
          ;; Insert after the last non-blank line of the section.
          (let ((last start))
            (cl-loop for i from (1+ start) below end
                     unless (string-blank-p (nth i lines)) do (setq last i))
            (setq lines (append (cl-subseq lines 0 (1+ last))
                                (list (concat key sep value))
                                (nthcdr (1+ last) lines)))))
        (let ((out (string-join lines "\n")))
          (if (string-suffix-p "\n" out) out (concat out "\n")))))))

(defun ecc-ini-read-file (file)
  "Return the contents of FILE, or the empty string if it is missing."
  (if (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string))
    ""))

(defun ecc-ini-write-file (file text)
  "Atomically replace FILE with TEXT.
Before the first change made by ecc, the original is copied to
FILE.ecc-orig so it can always be recovered by hand."
  (make-directory (file-name-directory file) t)
  (let ((orig (concat file ".ecc-orig")))
    (when (and (file-exists-p file) (not (file-exists-p orig)))
      (copy-file file orig nil t)))
  (let ((tmp (make-temp-name (concat file ".ecc-tmp"))))
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region text nil tmp nil 'silent))
    (when (file-exists-p file)
      (set-file-modes tmp (file-modes file)))
    (rename-file tmp file t)))

(defun ecc-ini-update-file (file assignments)
  "Apply ASSIGNMENTS to FILE and write it back if anything changed.
ASSIGNMENTS is a list of (SECTION KEY VALUE)."
  (let* ((old (ecc-ini-read-file file))
         (new (cl-reduce (lambda (text a) (apply #'ecc-ini-set text a))
                         assignments :initial-value old)))
    (unless (equal old new)
      (ecc-ini-write-file file new))))

(provide 'ecc-ini)
;;; ecc-ini.el ends here
