;;; ecc-bluez.el --- BlueZ (D-Bus) Bluetooth backend  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Talks to bluetoothd over the system bus.  State is read with
;; ObjectManager.GetManagedObjects and kept live through the
;; PropertiesChanged / InterfacesAdded / InterfacesRemoved signals.
;; While a pairing started by ecc runs, Emacs registers itself as the
;; BlueZ agent so that PIN codes and passkey confirmations are asked in
;; the minibuffer; the agent is unregistered as soon as pairing ends.

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-dbus)
(require 'ecc-bluetooth)

(declare-function dbus-register-signal "dbus")
(declare-function dbus-register-method "dbus")
(declare-function dbus-unregister-object "dbus")
(declare-function dbus-get-unique-name "dbus")

(defconst ecc-bluez--service "org.bluez")
(defconst ecc-bluez--adapter-iface "org.bluez.Adapter1")
(defconst ecc-bluez--device-iface "org.bluez.Device1")
(defconst ecc-bluez--battery-iface "org.bluez.Battery1")
(defconst ecc-bluez--agent-iface "org.bluez.Agent1")
(defconst ecc-bluez--agent-path "/org/gnu/emacs/ecc/agent")
(defconst ecc-bluez--props-iface "org.freedesktop.DBus.Properties")

(defvar ecc-bluez-pair-timeout 60000
  "Milliseconds a pairing may take, prompts included.")

(defvar ecc-bluez-connect-timeout 30000
  "Milliseconds a connection attempt may take.")

;;;; Decoding

(defun ecc-bluez-decode-objects (objects)
  "Turn GetManagedObjects OBJECTS into (ADAPTERS . DEVICES)."
  (let (adapters devices)
    (dolist (obj objects)
      (let* ((path (car obj))
             (ifaces (cadr obj))
             (adapter (cadr (assoc ecc-bluez--adapter-iface ifaces)))
             (device (cadr (assoc ecc-bluez--device-iface ifaces)))
             (battery (cadr (assoc ecc-bluez--battery-iface ifaces))))
        (when (assoc ecc-bluez--adapter-iface ifaces)
          (push (ecc-bluetooth-adapter-create
                 :id path
                 :name (or (ecc-dbus-property adapter "Alias")
                           (ecc-dbus-property adapter "Name")
                           path)
                 :address (ecc-dbus-property adapter "Address")
                 :powered (ecc-dbus-property adapter "Powered")
                 :discovering (ecc-dbus-property adapter "Discovering"))
                adapters))
        (when (assoc ecc-bluez--device-iface ifaces)
          (let ((address (ecc-dbus-property device "Address"))
                (alias (ecc-dbus-property device "Alias")))
            (push (ecc-bluetooth-device-create
                   :id path
                   :adapter (ecc-dbus-property device "Adapter")
                   :address address
                   ;; Without a Name, BlueZ derives Alias from the address.
                   :name (and (or (ecc-dbus-property device "Name")
                                  (not (equal (string-replace ":" "-" (or address ""))
                                              alias)))
                              alias)
                   :icon (ecc-dbus-property device "Icon")
                   :paired (ecc-dbus-property device "Paired")
                   :trusted (ecc-dbus-property device "Trusted")
                   :connected (ecc-dbus-property device "Connected")
                   :blocked (ecc-dbus-property device "Blocked")
                   :rssi (ecc-dbus-property device "RSSI")
                   :battery (and battery
                                 (ecc-dbus-property battery "Percentage")))
                  devices)))))
    (cons (sort adapters (lambda (a b) (string< (ecc-bluetooth-adapter-id a)
                                                (ecc-bluetooth-adapter-id b))))
          (nreverse devices))))

;;;; Calls

(defun ecc-bluez--call (path iface method callback &rest args)
  "Call METHOD of IFACE on PATH and pass the result to CALLBACK."
  (apply #'ecc-dbus-call :system ecc-bluez--service path iface method
         callback args))

(defun ecc-bluez--set (path iface property value callback)
  "Set the boolean PROPERTY of IFACE on PATH to VALUE."
  (ecc-bluez--call path ecc-bluez--props-iface "Set" callback
                   iface property (list :variant :boolean (and value t))))

(defun ecc-bluez--list (callback)
  "Read every adapter and device and call CALLBACK."
  (ecc-bluez--call
   "/" "org.freedesktop.DBus.ObjectManager" "GetManagedObjects"
   (lambda (r)
     (funcall callback
              (if (ecc-ok-p r)
                  (ecc-ok (ecc-bluez-decode-objects (ecc-result-value r)))
                r)))
   :timeout 5000))

(defun ecc-bluez--set-discovery (adapter on callback)
  "Start or stop discovery on ADAPTER."
  (ecc-bluez--call adapter ecc-bluez--adapter-iface
                   (if on "StartDiscovery" "StopDiscovery")
                   callback))

(defun ecc-bluez--connect (device callback)
  "Connect DEVICE."
  (ecc-bluez--call device ecc-bluez--device-iface "Connect" callback
                   :timeout ecc-bluez-connect-timeout))

(defun ecc-bluez--disconnect (device callback)
  "Disconnect DEVICE."
  (ecc-bluez--call device ecc-bluez--device-iface "Disconnect" callback
                   :timeout ecc-bluez-connect-timeout))

(defun ecc-bluez--remove (device callback)
  "Remove DEVICE from its adapter."
  (ecc-bluez--call (file-name-directory device) ecc-bluez--adapter-iface
                   "RemoveDevice" callback :object-path device))

;;;; Pairing agent

(defvar ecc-bluez--agent-objects nil
  "D-Bus registrations of the agent, while it is registered.")

(defun ecc-bluez--device-label (path)
  "Return a label for the device at PATH from the cache."
  (let ((dev (ecc-bluetooth-find-device path)))
    (if dev (ecc-bluetooth-device-label dev) path)))

(defun ecc-bluez--rejected ()
  "Return the D-Bus error answer refusing an agent request."
  (list :error "org.bluez.Error.Rejected" "Rejected by user"))

(defmacro ecc-bluez--agent-answer (&rest body)
  "Run BODY for an agent request; a quit or error rejects the request."
  (declare (indent 0))
  `(condition-case nil
       (let ((inhibit-quit nil)) ,@body)
     ((quit error) (ecc-bluez--rejected))))

(defun ecc-bluez--agent-methods ()
  "Return (METHOD . HANDLER) pairs implementing org.bluez.Agent1."
  `(("Release" . ,(lambda () :ignore))
    ("Cancel" . ,(lambda () (message "Bluetooth: pairing canceled") :ignore))
    ("RequestPinCode"
     . ,(lambda (dev)
          (ecc-bluez--agent-answer
            (or (funcall ecc-bluetooth-read-code-function
                         (ecc-bluez--device-label dev) 'pin)
                (ecc-bluez--rejected)))))
    ("RequestPasskey"
     . ,(lambda (dev)
          (ecc-bluez--agent-answer
            (let ((code (funcall ecc-bluetooth-read-code-function
                                 (ecc-bluez--device-label dev) 'passkey)))
              (if (and code (string-match-p "\\`[0-9]+\\'" code))
                  (list :uint32 (string-to-number code))
                (ecc-bluez--rejected))))))
    ("DisplayPinCode"
     . ,(lambda (dev code)
          (ecc-bluetooth-display-code (ecc-bluez--device-label dev) code)
          :ignore))
    ("DisplayPasskey"
     . ,(lambda (dev passkey _entered)
          (ecc-bluetooth-display-code (ecc-bluez--device-label dev)
                                      (format "%06d" passkey))
          :ignore))
    ("RequestConfirmation"
     . ,(lambda (dev passkey)
          (ecc-bluez--agent-answer
            (if (funcall ecc-bluetooth-confirm-function
                         (ecc-bluez--device-label dev) (format "%06d" passkey))
                :ignore
              (ecc-bluez--rejected)))))
    ("RequestAuthorization"
     . ,(lambda (dev)
          (ecc-bluez--agent-answer
            (if (funcall ecc-bluetooth-confirm-function
                         (ecc-bluez--device-label dev) nil)
                :ignore
              (ecc-bluez--rejected)))))
    ("AuthorizeService" . ,(lambda (_dev _uuid) :ignore))))

(defun ecc-bluez--agent-unregister ()
  "Unregister the pairing agent if it is registered."
  (when ecc-bluez--agent-objects
    (mapc #'dbus-unregister-object ecc-bluez--agent-objects)
    (setq ecc-bluez--agent-objects nil)
    (ecc-bluez--call "/org/bluez" "org.bluez.AgentManager1" "UnregisterAgent"
                     #'ignore :object-path ecc-bluez--agent-path)))

(defun ecc-bluez--agent-register (callback)
  "Register Emacs as the BlueZ agent, then call CALLBACK with a result."
  (if ecc-bluez--agent-objects
      (funcall callback (ecc-ok))
    (let ((me (dbus-get-unique-name :system)))
      (setq ecc-bluez--agent-objects
            (mapcar (lambda (m)
                      (dbus-register-method :system me ecc-bluez--agent-path
                                            ecc-bluez--agent-iface
                                            (car m) (cdr m) t))
                    (ecc-bluez--agent-methods)))
      (ecc-bluez--call "/org/bluez" "org.bluez.AgentManager1" "RegisterAgent"
                       (lambda (r)
                         (unless (ecc-ok-p r)
                           (mapc #'dbus-unregister-object ecc-bluez--agent-objects)
                           (setq ecc-bluez--agent-objects nil))
                         (funcall callback r))
                       :object-path ecc-bluez--agent-path "KeyboardDisplay"))))

(defun ecc-bluez--pair (device callback)
  "Pair with DEVICE, answering its prompts through the agent."
  (ecc-bluez--agent-register
   (lambda (r)
     (if (not (ecc-ok-p r))
         (funcall callback r)
       (ecc-bluez--call
        device ecc-bluez--device-iface "Pair"
        (lambda (r)
          (ecc-bluez--agent-unregister)
          (funcall callback
                   (if (and (not (ecc-ok-p r))
                            (string-prefix-p "AlreadyExists"
                                             (or (ecc-result-message r) "")))
                       (ecc-ok)
                     r)))
        :timeout ecc-bluez-pair-timeout)))))

;;;; Events

(defun ecc-bluez--interesting-change-p (iface changed)
  "Return non-nil if CHANGED properties of IFACE matter to ecc.
Signal strength and advertising data change constantly while
scanning, so they alone do not trigger a refresh."
  (and (member iface (list ecc-bluez--adapter-iface ecc-bluez--device-iface
                           ecc-bluez--battery-iface))
       (cl-set-difference (mapcar #'car changed)
                          '("RSSI" "TxPower" "ManufacturerData" "ServiceData"
                            "AdvertisingData" "AdvertisingFlags")
                          :test #'equal)))

(defun ecc-bluez--subscribe (handler)
  "Call HANDLER on adapter and device changes.  Return the registrations."
  (list
   (dbus-register-signal
    :system nil nil ecc-bluez--props-iface "PropertiesChanged"
    (lambda (iface changed &rest _)
      (when (ecc-bluez--interesting-change-p iface changed)
        (funcall handler)))
    :path-namespace "/org/bluez")
   (dbus-register-signal
    :system nil "/" "org.freedesktop.DBus.ObjectManager" "InterfacesAdded"
    (lambda (path &rest _)
      (when (string-prefix-p "/org/bluez/" path) (funcall handler))))
   (dbus-register-signal
    :system nil "/" "org.freedesktop.DBus.ObjectManager" "InterfacesRemoved"
    (lambda (path &rest _)
      (when (string-prefix-p "/org/bluez/" path) (funcall handler))))))

(defun ecc-bluez--unsubscribe (registrations)
  "Drop the signal REGISTRATIONS."
  (mapc #'dbus-unregister-object registrations))

(ecc-register-backend
 (ecc-backend-create
  :name 'bluez
  :domain 'bluetooth
  :available-p (lambda () (ecc-dbus-available-p :system ecc-bluez--service))
  :capabilities '(list power discovery connect pair trust block remove
                       battery events)
  :operations
  (list :list #'ecc-bluez--list
        :set-powered (lambda (a on cb)
                       (ecc-bluez--set a ecc-bluez--adapter-iface "Powered" on cb))
        :set-discovery #'ecc-bluez--set-discovery
        :connect #'ecc-bluez--connect
        :disconnect #'ecc-bluez--disconnect
        :pair #'ecc-bluez--pair
        :set-trusted (lambda (d on cb)
                       (ecc-bluez--set d ecc-bluez--device-iface "Trusted" on cb))
        :set-blocked (lambda (d on cb)
                       (ecc-bluez--set d ecc-bluez--device-iface "Blocked" on cb))
        :remove #'ecc-bluez--remove)
  :subscribe #'ecc-bluez--subscribe
  :unsubscribe #'ecc-bluez--unsubscribe))

(provide 'ecc-bluez)
;;; ecc-bluez.el ends here
