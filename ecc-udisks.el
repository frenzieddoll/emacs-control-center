;;; ecc-udisks.el --- UDisks2 (D-Bus) storage backend  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Talks to udisksd over the system bus.  Only volumes the user may
;; manage are listed: filesystems and encrypted containers on a drive
;; that UDisks2 does not mark as a system device (internal disks) or
;; as hidden.  The daemon is never started by ecc: when it does not
;; run, the backend is reported as unavailable.
;;
;; Every request carries auth.no_user_interaction, so an operation
;; that would need an administrator's authorization fails at once
;; instead of waiting for a polkit agent.

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-dbus)
(require 'ecc-storage)

(declare-function dbus-register-signal "dbus")
(declare-function dbus-unregister-object "dbus")

(defconst ecc-udisks--service "org.freedesktop.UDisks2")
(defconst ecc-udisks--root "/org/freedesktop/UDisks2")
(defconst ecc-udisks--prefix "org.freedesktop.UDisks2.")

(defvar ecc-udisks-timeout 30000
  "Milliseconds an operation may take (unmounting flushes caches).")

;;;; Decoding

(defun ecc-udisks--bytes (value)
  "Decode the NUL terminated byte array VALUE into a string, or nil."
  (when (consp value)
    (let ((bytes (seq-take-while (lambda (b) (/= b 0)) value)))
      (and bytes
           (decode-coding-string (apply #'unibyte-string bytes) 'utf-8)))))

(defun ecc-udisks--iface (ifaces name)
  "Return the properties of interface NAME in IFACES, or nil."
  (let ((cell (assoc (concat ecc-udisks--prefix name) ifaces)))
    (and cell (or (cadr cell) '(:present)))))

(defun ecc-udisks--prop (props name)
  "Return property NAME of PROPS."
  (ecc-dbus-property props name))

(defun ecc-udisks--path (value)
  "Return VALUE unless it is the null object path \"/\"."
  (and (stringp value) (not (equal value "/")) value))

(defun ecc-udisks--listed-p (usage ifaces block)
  "Return non-nil if a block with USAGE, IFACES and BLOCK props is listed.
Filesystems and encrypted containers are listed, and so are
partitions without a recognizable filesystem, so that they do not
silently disappear.  Whole disks holding a partition table, extended
partitions and empty media are not."
  (or (member usage '("filesystem" "crypto"))
      (and (ecc-udisks--iface ifaces "Partition")
           (not (ecc-udisks--prop (ecc-udisks--iface ifaces "Partition")
                                  "IsContainer"))
           (not (ecc-udisks--iface ifaces "PartitionTable"))
           (not (equal usage "raid"))
           (let ((size (ecc-udisks--prop block "Size")))
             (and (numberp size) (> size 0))))))

(defun ecc-udisks-decode-objects (objects)
  "Turn GetManagedObjects OBJECTS into a list of `ecc-storage-volume'."
  (let ((table (make-hash-table :test #'equal))
        volumes)
    (dolist (obj objects) (puthash (car obj) (cadr obj) table))
    (cl-flet ((drive-of (path) (and path (gethash path table))))
      (dolist (obj objects)
        (let* ((path (car obj))
               (ifaces (cadr obj))
               (block (ecc-udisks--iface ifaces "Block"))
               (usage (and block (ecc-udisks--prop block "IdUsage")))
               (drive-path (and block (ecc-udisks--path
                                       (ecc-udisks--prop block "Drive"))))
               (drive (ecc-udisks--iface (drive-of drive-path) "Drive")))
          (when (and block drive
                     (ecc-udisks--listed-p usage ifaces block)
                     (not (ecc-udisks--prop block "HintSystem"))
                     (not (ecc-udisks--prop block "HintIgnore"))
                     ;; An unlocked filesystem is shown through its container.
                     (not (ecc-udisks--path
                           (ecc-udisks--prop block "CryptoBackingDevice"))))
            (let* ((encrypted (equal usage "crypto"))
                   (plain (equal usage "filesystem"))
                   (clear (and encrypted
                               (ecc-udisks--path
                                (ecc-udisks--prop
                                 (ecc-udisks--iface ifaces "Encrypted")
                                 "CleartextDevice"))))
                   (fs-path (if encrypted clear path))
                   (fs-ifaces (and fs-path (gethash fs-path table)))
                   (fs-block (or (ecc-udisks--iface fs-ifaces "Block") block))
                   (fs (ecc-udisks--iface fs-ifaces "Filesystem")))
              (push (ecc-storage-volume-create
                     :id path
                     :device (ecc-udisks--bytes
                              (ecc-udisks--prop block "PreferredDevice"))
                     :fs-label (ecc-udisks--prop fs-block "IdLabel")
                     :fstype (ecc-udisks--prop fs-block "IdType")
                     :size (ecc-udisks--prop block "Size")
                     :read-only (ecc-udisks--prop block "ReadOnly")
                     :encrypted encrypted
                     :filesystem (and fs fs-path (or plain encrypted) fs-path)
                     :mount-points (delq nil (mapcar #'ecc-udisks--bytes
                                                     (and fs (listp fs)
                                                          (ecc-udisks--prop
                                                           fs "MountPoints"))))
                     :drive drive-path
                     :drive-name (string-trim
                                  (format "%s %s"
                                          (or (ecc-udisks--prop drive "Vendor") "")
                                          (or (ecc-udisks--prop drive "Model") "")))
                     :can-power-off (ecc-udisks--prop drive "CanPowerOff")
                     :ejectable (ecc-udisks--prop drive "Ejectable"))
                    volumes))))))
    (sort volumes (lambda (a b) (string< (or (ecc-storage-volume-device a) "")
                                         (or (ecc-storage-volume-device b) ""))))))

;;;; Calls

(defconst ecc-udisks--options
  '(:array (:dict-entry "auth.no_user_interaction" (:variant :boolean t)))
  "Options passed with every request.")

(defun ecc-udisks--call (path iface method callback &rest args)
  "Call METHOD of IFACE (without prefix) on PATH."
  (apply #'ecc-dbus-call :system ecc-udisks--service path
         (concat ecc-udisks--prefix iface) method callback
         :timeout ecc-udisks-timeout args))

(defun ecc-udisks--list (callback)
  "Read the volumes and call CALLBACK."
  (ecc-dbus-call
   :system ecc-udisks--service ecc-udisks--root
   "org.freedesktop.DBus.ObjectManager" "GetManagedObjects"
   (lambda (r)
     (funcall callback (if (ecc-ok-p r)
                           (ecc-ok (ecc-udisks-decode-objects (ecc-result-value r)))
                         r)))
   :timeout 5000))

(defun ecc-udisks--unavailable-reason ()
  "Explain why the backend cannot be used."
  (if (featurep 'dbusbind)
      "udisks2.service is not running"
    "Emacs was built without D-Bus support"))

;;;; Events

(defun ecc-udisks--subscribe (handler)
  "Call HANDLER on volume and drive changes.  Return the registrations."
  (cl-flet ((ours (path) (and (stringp path)
                              (string-prefix-p ecc-udisks--root path))))
    (list
     (dbus-register-signal
      :system nil nil "org.freedesktop.DBus.Properties" "PropertiesChanged"
      (lambda (iface &rest _)
        (when (and (stringp iface) (string-prefix-p ecc-udisks--prefix iface))
          (funcall handler)))
      :path-namespace ecc-udisks--root)
     (dbus-register-signal
      :system nil ecc-udisks--root "org.freedesktop.DBus.ObjectManager"
      "InterfacesAdded"
      (lambda (path &rest _) (when (ours path) (funcall handler))))
     (dbus-register-signal
      :system nil ecc-udisks--root "org.freedesktop.DBus.ObjectManager"
      "InterfacesRemoved"
      (lambda (path &rest _) (when (ours path) (funcall handler)))))))

(ecc-register-backend
 (ecc-backend-create
  :name 'udisks2
  :domain 'storage
  :available-p (lambda () (ecc-dbus-available-p :system ecc-udisks--service))
  :capabilities '(list mount unlock power-off eject events)
  :operations
  (list :list #'ecc-udisks--list
        :mount (lambda (fs cb)
                 (ecc-udisks--call fs "Filesystem" "Mount" cb ecc-udisks--options))
        :unmount (lambda (fs cb)
                   (ecc-udisks--call fs "Filesystem" "Unmount" cb ecc-udisks--options))
        :unlock (lambda (vol pass cb)
                  (ecc-udisks--call vol "Encrypted" "Unlock" cb pass
                                    ecc-udisks--options))
        :lock (lambda (vol cb)
                (ecc-udisks--call vol "Encrypted" "Lock" cb ecc-udisks--options))
        :power-off (lambda (drive cb)
                     (ecc-udisks--call drive "Drive" "PowerOff" cb
                                       ecc-udisks--options))
        :eject (lambda (drive cb)
                 (ecc-udisks--call drive "Drive" "Eject" cb ecc-udisks--options))
        :unavailable-reason #'ecc-udisks--unavailable-reason)
  :subscribe #'ecc-udisks--subscribe
  :unsubscribe (lambda (regs) (mapc #'dbus-unregister-object regs))))

(provide 'ecc-udisks)
;;; ecc-udisks.el ends here
