;;; ecc-bluetooth.el --- Bluetooth domain for emacs-control-center  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Domain API for Bluetooth adapters and devices.  The backend (BlueZ)
;; owns the real state; this module serializes operations per device,
;; re-reads the state after each of them and keeps a presentation
;; cache.  Adapters and devices are identified by an opaque backend id
;; (for BlueZ, the D-Bus object path).
;;
;; Backend operations (all take a trailing callback):
;;   :list                      -> (ADAPTERS . DEVICES)
;;   :set-powered    ADAPTER BOOL
;;   :set-discovery  ADAPTER BOOL
;;   :connect        DEVICE
;;   :disconnect     DEVICE
;;   :pair           DEVICE     (may ask through the prompt functions)
;;   :set-trusted    DEVICE BOOL
;;   :set-blocked    DEVICE BOOL
;;   :remove         DEVICE

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)

(defgroup ecc-bluetooth nil
  "Bluetooth control."
  :group 'ecc
  :prefix "ecc-bluetooth-")

(defcustom ecc-bluetooth-backend nil
  "Bluetooth backend to use, or nil to detect one automatically."
  :type '(choice (const :tag "Auto detect" nil) symbol))

(defcustom ecc-bluetooth-adapter nil
  "Address of the adapter to use, or nil for the first one."
  :type '(choice (const :tag "First adapter" nil) string))

(defcustom ecc-bluetooth-discovery-timeout 30
  "Seconds after which a scan started by ecc is stopped, or nil."
  :type '(choice (const :tag "Never" nil) natnum))

(defcustom ecc-bluetooth-show-unnamed nil
  "Non-nil means also list discovered devices that have no name."
  :type 'boolean)

(defcustom ecc-bluetooth-trust-on-pair t
  "Non-nil means mark devices as trusted after pairing through ecc.
Trusted devices may reconnect by themselves."
  :type 'boolean)

;;;; Pairing prompts (used by backends while pairing)

(defcustom ecc-bluetooth-confirm-function #'ecc-bluetooth-confirm
  "Function asking the user to accept a pairing request.
It is called with the device label and a passkey string (or nil) and
returns non-nil to accept."
  :type 'function)

(defcustom ecc-bluetooth-read-code-function #'ecc-bluetooth-read-code
  "Function reading a PIN code or passkey for a device.
It is called with the device label and the symbol `pin' or `passkey'
and returns a string, or nil to cancel."
  :type 'function)

(defun ecc-bluetooth-confirm (label passkey)
  "Ask whether to pair with LABEL, showing PASSKEY if non-nil."
  (y-or-n-p (if passkey
                (format "Bluetooth: does %s show passkey %s? " label passkey)
              (format "Bluetooth: allow pairing with %s? " label))))

(defun ecc-bluetooth-read-code (label kind)
  "Read the code of KIND (`pin' or `passkey') for LABEL."
  (let ((code (read-string (format "Bluetooth %s for %s: "
                                   (if (eq kind 'pin) "PIN code" "passkey")
                                   label))))
    (and (not (string-empty-p code)) code)))

(defun ecc-bluetooth-display-code (label code)
  "Tell the user to type CODE on LABEL."
  (message "Bluetooth: type %s on %s, then press Enter" code label))

;;;; Data

(cl-defstruct (ecc-bluetooth-adapter (:constructor ecc-bluetooth-adapter-create)
                                     (:copier nil))
  "A Bluetooth adapter as reported by a backend."
  id name address powered discovering)

(cl-defstruct (ecc-bluetooth-device (:constructor ecc-bluetooth-device-create)
                                    (:copier nil))
  "A Bluetooth device as reported by a backend.
BATTERY is a percentage or nil.  ICON is a freedesktop icon name such
as \"audio-headset\"."
  id adapter address name icon paired trusted connected blocked battery rssi)

(defun ecc-bluetooth-device-label (dev)
  "Return a human readable label for DEV."
  (or (ecc-bluetooth-device-name dev) (ecc-bluetooth-device-address dev)))

(defun ecc-bluetooth-device-kind (dev)
  "Return a short type name for DEV derived from its icon."
  (let ((icon (or (ecc-bluetooth-device-icon dev) "")))
    (cond ((string-match "\\`audio-\\(headset\\|headphones\\)" icon) "Headset")
          ((string-prefix-p "audio-" icon) "Audio")
          ((string-prefix-p "input-gaming" icon) "Gamepad")
          ((string-match "\\`input-\\([a-z]+\\)" icon)
           (capitalize (match-string 1 icon)))
          ((string-prefix-p "phone" icon) "Phone")
          ((string-prefix-p "computer" icon) "Computer")
          ((string-empty-p icon) "")
          (t (capitalize (car (split-string icon "-")))))))

(defun ecc-bluetooth-device-state (dev)
  "Return a short connection state string for DEV."
  (cond ((ecc-bluetooth-device-blocked dev) "Blocked")
        ((ecc-bluetooth-device-connected dev) "Connected")
        ((ecc-bluetooth-device-paired dev) "Paired")
        (t "Available")))

;;;; State

(defun ecc-bluetooth-adapters ()
  "Return the cached adapters."
  (ecc-state-get 'bluetooth 'adapters))

(defun ecc-bluetooth-devices ()
  "Return the cached devices of all adapters."
  (ecc-state-get 'bluetooth 'devices))

(defun ecc-bluetooth--pick-adapter (adapters &optional id)
  "Return the adapter of ADAPTERS with ID, or the configured one."
  (cond (id (cl-find id adapters :key #'ecc-bluetooth-adapter-id :test #'equal))
        (ecc-bluetooth-adapter
         (cl-find ecc-bluetooth-adapter adapters
                  :key #'ecc-bluetooth-adapter-address :test #'string-equal-ignore-case))
        (t (car adapters))))

(defun ecc-bluetooth-default-adapter ()
  "Return the cached adapter ecc works with, or nil."
  (ecc-bluetooth--pick-adapter (ecc-bluetooth-adapters)))

(defun ecc-bluetooth-find-device (id &optional devices)
  "Return the device of DEVICES (default: the cache) with ID or address ID."
  (let ((devices (or devices (ecc-bluetooth-devices))))
    (or (cl-find id devices :key #'ecc-bluetooth-device-id :test #'equal)
        (cl-find id devices :key #'ecc-bluetooth-device-address
                 :test (lambda (a b) (and (stringp a) (stringp b)
                                          (string-equal-ignore-case a b)))))))

(defun ecc-bluetooth-visible-devices (&optional adapter)
  "Return the cached devices of ADAPTER worth showing, sorted.
ADAPTER defaults to `ecc-bluetooth-default-adapter'."
  (let ((aid (let ((a (or adapter (ecc-bluetooth-default-adapter))))
               (and a (ecc-bluetooth-adapter-id a)))))
    (sort (cl-remove-if-not
           (lambda (d)
             (and (equal (ecc-bluetooth-device-adapter d) aid)
                  (or ecc-bluetooth-show-unnamed
                      (ecc-bluetooth-device-paired d)
                      (ecc-bluetooth-device-connected d)
                      (ecc-bluetooth-device-name d))))
           (copy-sequence (ecc-bluetooth-devices)))
          (lambda (a b)
            (let ((ka (ecc-bluetooth--sort-key a))
                  (kb (ecc-bluetooth--sort-key b)))
              (if (= (car ka) (car kb))
                  (string-collate-lessp (cdr ka) (cdr kb) nil t)
                (< (car ka) (car kb))))))))

(defun ecc-bluetooth--sort-key (dev)
  "Return (RANK . LABEL): connected, then paired, then the rest."
  (cons (cond ((ecc-bluetooth-device-connected dev) 0)
              ((ecc-bluetooth-device-paired dev) 1)
              (t 2))
        (ecc-bluetooth-device-label dev)))

(defun ecc-bluetooth-busy (id)
  "Return the operation running on adapter or device ID, or nil."
  (alist-get id (ecc-state-get 'bluetooth 'busy) nil nil #'equal))

(defun ecc-bluetooth--set-busy (id op)
  "Record that OP runs on ID (OP nil clears it)."
  (let ((busy (copy-alist (ecc-state-get 'bluetooth 'busy))))
    (setf (alist-get id busy nil t #'equal) op)
    (ecc-state-put 'bluetooth 'busy busy)))

(defun ecc-bluetooth-list (callback)
  "Fetch adapters and devices and call CALLBACK with a result.
The cache is updated only if no newer request was issued meanwhile."
  (let ((gen (ecc-next-generation 'bluetooth)))
    (ecc-backend-call
     'bluetooth :list
     (lambda (result)
       (cond
        ((not (ecc-ok-p result))
         (ecc-state-put 'bluetooth 'list-error (ecc-result-describe result)))
        ((ecc-current-generation-p 'bluetooth gen)
         (let ((value (ecc-result-value result)))
           (ecc-state-put 'bluetooth 'list-error nil)
           (ecc-state-put 'bluetooth 'loaded t)
           (ecc-state-put 'bluetooth 'adapters (car value))
           (ecc-state-put 'bluetooth 'devices (cdr value))
           (ecc-bluetooth--check-discovery-timer (car value)))))
       (funcall callback result)))))

(defun ecc-bluetooth-refresh (&optional callback)
  "Re-read adapters and devices from the backend."
  (ecc-bluetooth-list (or callback #'ignore)))

;;;; Operations

(defun ecc-bluetooth--run (id op callback body)
  "Queue BODY on ID, marked as OP, then refresh and call CALLBACK.
BODY is called with the freshly read (ADAPTERS . DEVICES) and a
function to call with the operation's result."
  (ecc-queue-push
   (format "bluetooth:%s" id)
   (lambda (done)
     (ecc-bluetooth--set-busy id op)
     (let ((finish
            (lambda (result)
              (funcall done)
              (ecc-bluetooth--set-busy id nil)
              (ecc-state-put 'bluetooth 'error
                             (unless (ecc-ok-p result)
                               (ecc-result-describe result)))
              (ecc-bluetooth-list
               (lambda (_) (when callback (funcall callback result)))))))
       (ecc-backend-call
        'bluetooth :list
        (lambda (listed)
          (if (ecc-ok-p listed)
              (condition-case err
                  (funcall body (ecc-result-value listed) finish)
                (ecc-error (funcall finish (ecc-fail 'error (cadr err) id))))
            (funcall finish listed))))))))

(defun ecc-bluetooth--need-adapter (value adapter)
  "Return ADAPTER's entry in the listed VALUE, or signal."
  (or (ecc-bluetooth--pick-adapter (car value) adapter)
      (signal 'ecc-error (list "no Bluetooth adapter"))))

(defun ecc-bluetooth--need-device (value device)
  "Return DEVICE's entry in the listed VALUE, or signal."
  (or (ecc-bluetooth-find-device device (cdr value))
      (signal 'ecc-error (list "device no longer exists"))))

(defun ecc-bluetooth--state-arg (state current)
  "Resolve STATE (t, nil or `toggle') against CURRENT."
  (if (eq state 'toggle) (not current) (and state t)))

(defun ecc-bluetooth--check-state (state)
  "Signal unless STATE is t, nil or `toggle'."
  (unless (memq state '(t nil toggle))
    (signal 'ecc-invalid-argument (list "state must be t, nil or toggle" state))))

(defun ecc-bluetooth--adapter-key (adapter)
  "Return the queue id for ADAPTER (nil means the default one)."
  (or adapter
      (let ((a (ecc-bluetooth-default-adapter)))
        (and a (ecc-bluetooth-adapter-id a)))
      'adapter))

(defun ecc-bluetooth-set-powered (state &optional adapter callback)
  "Power ADAPTER on or off according to STATE: t, nil or `toggle'."
  (ecc-bluetooth--check-state state)
  (ecc-bluetooth--run
   (ecc-bluetooth--adapter-key adapter) 'power callback
   (lambda (value finish)
     (let* ((a (ecc-bluetooth--need-adapter value adapter))
            (on (ecc-bluetooth--state-arg state (ecc-bluetooth-adapter-powered a))))
       (ecc-backend-call 'bluetooth :set-powered
                         (lambda (r) (funcall finish (ecc-bluetooth--target r a)))
                         (ecc-bluetooth-adapter-id a) on)))))

(defvar ecc-bluetooth--discovery-timer nil
  "Timer stopping a scan started by ecc.")

(defun ecc-bluetooth--cancel-discovery-timer ()
  "Cancel the pending automatic scan stop."
  (when (timerp ecc-bluetooth--discovery-timer)
    (cancel-timer ecc-bluetooth--discovery-timer))
  (setq ecc-bluetooth--discovery-timer nil))

(defun ecc-bluetooth--check-discovery-timer (adapters)
  "Drop the scan stop timer when no adapter of ADAPTERS is scanning."
  (unless (cl-some #'ecc-bluetooth-adapter-discovering adapters)
    (ecc-bluetooth--cancel-discovery-timer)))

(defun ecc-bluetooth-set-discovery (state &optional adapter callback)
  "Start or stop scanning on ADAPTER according to STATE.
A scan started here stops after `ecc-bluetooth-discovery-timeout'."
  (ecc-bluetooth--check-state state)
  (ecc-bluetooth--run
   (ecc-bluetooth--adapter-key adapter) 'scan callback
   (lambda (value finish)
     (let* ((a (ecc-bluetooth--need-adapter value adapter))
            (on (ecc-bluetooth--state-arg
                 state (ecc-bluetooth-adapter-discovering a)))
            (id (ecc-bluetooth-adapter-id a)))
       (cond
        ((and on (not (ecc-bluetooth-adapter-powered a)))
         (funcall finish (ecc-fail 'error "adapter is powered off"
                                   (ecc-bluetooth-adapter-name a))))
        ((eq on (and (ecc-bluetooth-adapter-discovering a) t))
         (funcall finish (ecc-ok on (ecc-bluetooth-adapter-name a))))
        (t
         (ecc-bluetooth--cancel-discovery-timer)
         (ecc-backend-call
          'bluetooth :set-discovery
          (lambda (r)
            (when (and on (ecc-ok-p r) ecc-bluetooth-discovery-timeout)
              (setq ecc-bluetooth--discovery-timer
                    (run-at-time ecc-bluetooth-discovery-timeout nil
                                 #'ecc-bluetooth-set-discovery nil id)))
            (funcall finish (ecc-bluetooth--target r a)))
          id on)))))))

(defun ecc-bluetooth--target (result entry)
  "Return RESULT with ENTRY (adapter or device) as its target."
  (setf (ecc-result-target result)
        (if (ecc-bluetooth-adapter-p entry)
            (ecc-bluetooth-adapter-name entry)
          (ecc-bluetooth-device-label entry)))
  result)

(defun ecc-bluetooth--device-op (device op callback body)
  "Queue BODY for DEVICE, marked as OP.
BODY is called with the fresh device entry and a finish function."
  (unless (stringp device)
    (signal 'ecc-invalid-argument (list "device must be an id string" device)))
  (ecc-bluetooth--run
   device op callback
   (lambda (value finish)
     (let ((dev (ecc-bluetooth--need-device value device)))
       (funcall body dev (lambda (r) (funcall finish (ecc-bluetooth--target r dev))))))))

(defun ecc-bluetooth--chain (steps finish)
  "Run STEPS, functions of a callback, one after another.
Stop at the first failure.  Call FINISH with the last result."
  (if (null steps)
      (funcall finish (ecc-ok))
    (funcall (car steps)
             (lambda (r)
               (if (and (ecc-ok-p r) (cdr steps))
                   (ecc-bluetooth--chain (cdr steps) finish)
                 (funcall finish r))))))

(defun ecc-bluetooth--pair-steps (dev)
  "Return the steps pairing DEV (and trusting it if configured)."
  (let ((id (ecc-bluetooth-device-id dev)))
    (append
     (unless (ecc-bluetooth-device-paired dev)
       (list (lambda (cb) (ecc-backend-call 'bluetooth :pair cb id))))
     (when (and ecc-bluetooth-trust-on-pair
                (not (ecc-bluetooth-device-trusted dev)))
       (list (lambda (cb) (ecc-backend-call 'bluetooth :set-trusted cb id t)))))))

(defun ecc-bluetooth-connect (device &optional callback)
  "Connect DEVICE (an id), pairing it first when needed."
  (ecc-bluetooth--device-op
   device 'connect callback
   (lambda (dev finish)
     (if (ecc-bluetooth-device-blocked dev)
         (funcall finish (ecc-fail 'error "device is blocked"))
       (ecc-bluetooth--chain
        (append (ecc-bluetooth--pair-steps dev)
                (list (lambda (cb)
                        (ecc-backend-call 'bluetooth :connect cb
                                          (ecc-bluetooth-device-id dev)))))
        finish)))))

(defun ecc-bluetooth-disconnect (device &optional callback)
  "Disconnect DEVICE (an id)."
  (ecc-bluetooth--device-op
   device 'disconnect callback
   (lambda (dev finish)
     (if (not (ecc-bluetooth-device-connected dev))
         (funcall finish (ecc-ok))
       (ecc-backend-call 'bluetooth :disconnect finish
                         (ecc-bluetooth-device-id dev))))))

(defun ecc-bluetooth-pair (device &optional callback)
  "Pair with DEVICE (an id) without connecting it."
  (ecc-bluetooth--device-op
   device 'pair callback
   (lambda (dev finish)
     (ecc-bluetooth--chain (ecc-bluetooth--pair-steps dev) finish))))

(defun ecc-bluetooth-set-trusted (state device &optional callback)
  "Set the trusted flag of DEVICE according to STATE: t, nil or `toggle'."
  (ecc-bluetooth--check-state state)
  (ecc-bluetooth--device-op
   device 'trust callback
   (lambda (dev finish)
     (ecc-backend-call 'bluetooth :set-trusted finish
                       (ecc-bluetooth-device-id dev)
                       (ecc-bluetooth--state-arg
                        state (ecc-bluetooth-device-trusted dev))))))

(defun ecc-bluetooth-set-blocked (state device &optional callback)
  "Set the blocked flag of DEVICE according to STATE: t, nil or `toggle'."
  (ecc-bluetooth--check-state state)
  (ecc-bluetooth--device-op
   device 'block callback
   (lambda (dev finish)
     (ecc-backend-call 'bluetooth :set-blocked finish
                       (ecc-bluetooth-device-id dev)
                       (ecc-bluetooth--state-arg
                        state (ecc-bluetooth-device-blocked dev))))))

(defun ecc-bluetooth-remove (device &optional callback)
  "Forget DEVICE (an id): unpair it and drop it from the adapter."
  (ecc-bluetooth--device-op
   device 'remove callback
   (lambda (dev finish)
     (ecc-backend-call 'bluetooth :remove finish
                       (ecc-bluetooth-device-id dev)))))

;;;; Change events

(defun ecc-bluetooth-watch (owner)
  "Keep Bluetooth state live on behalf of OWNER (any object)."
  (ecc-watch 'bluetooth owner #'ecc-bluetooth-refresh))

(defun ecc-bluetooth-unwatch (owner)
  "Stop live Bluetooth updates on behalf of OWNER."
  (ecc-unwatch 'bluetooth owner))

;;;; Presentation helpers

(defun ecc-bluetooth-format-battery (dev)
  "Return DEV's battery level as text, or an empty string."
  (let ((b (ecc-bluetooth-device-battery dev)))
    (if b (format "%d%%" b) "")))

(defun ecc-bluetooth-status ()
  "Return a one-line Bluetooth status string."
  (let ((a (ecc-bluetooth-default-adapter)))
    (cond
     ((null a)
      (or (ecc-state-get 'bluetooth 'list-error)
          (ecc-backend-unavailable-reason 'bluetooth)
          (if (ecc-state-get 'bluetooth 'loaded) "No adapter" "loading...")))
     ((not (ecc-bluetooth-adapter-powered a)) "Off")
     (t
      (let ((connected (cl-remove-if-not #'ecc-bluetooth-device-connected
                                         (ecc-bluetooth-visible-devices a))))
        (concat
         (if connected
             (mapconcat (lambda (d)
                          (let ((b (ecc-bluetooth-device-battery d)))
                            (if b
                                (format "%s (%d%%)" (ecc-bluetooth-device-label d) b)
                              (ecc-bluetooth-device-label d))))
                        connected ", ")
           "On, nothing connected")
         (if (ecc-bluetooth-adapter-discovering a) "  [scanning]" "")))))))

(defun ecc-bluetooth--feedback (result)
  "Echo RESULT of an operation."
  (if (ecc-ok-p result)
      (ecc-feedback "Bluetooth: %s" (ecc-bluetooth-status))
    (message "ecc: %s" (ecc-result-describe result))))

;;;; Commands

;;;###autoload (autoload 'ecc-bluetooth-toggle-power "ecc" nil t)
(defun ecc-bluetooth-toggle-power ()
  "Toggle the power of the Bluetooth adapter."
  (interactive)
  (ecc-bluetooth-set-powered 'toggle nil #'ecc-bluetooth--feedback))

;;;###autoload (autoload 'ecc-bluetooth-toggle-scan "ecc" nil t)
(defun ecc-bluetooth-toggle-scan ()
  "Start or stop scanning for Bluetooth devices."
  (interactive)
  (ecc-bluetooth-set-discovery 'toggle nil #'ecc-bluetooth--feedback))

(defun ecc-bluetooth--read-device (prompt pred)
  "Read a device satisfying PRED with PROMPT and return its id."
  (ecc-await #'ecc-bluetooth-list)
  (let* ((devices (cl-remove-if-not pred (ecc-bluetooth-visible-devices)))
         (table (mapcar (lambda (d)
                          (cons (format "%s  %s" (ecc-bluetooth-device-label d)
                                        (ecc-bluetooth-device-address d))
                                d))
                        devices)))
    (unless devices (user-error "No matching Bluetooth devices"))
    (let* ((completion-extra-properties
            `(:annotation-function
              ,(lambda (cand)
                 (let ((d (cdr (assoc cand table))))
                   (and d (format "  %s %s" (ecc-bluetooth-device-state d)
                                  (ecc-bluetooth-format-battery d)))))))
           (choice (completing-read prompt table nil t)))
      (ecc-bluetooth-device-id (cdr (assoc choice table))))))

;;;###autoload (autoload 'ecc-bluetooth-connect-device "ecc" nil t)
(defun ecc-bluetooth-connect-device (device)
  "Connect DEVICE, read with completion among devices not connected."
  (interactive (list (ecc-bluetooth--read-device
                      "Connect: "
                      (lambda (d) (not (ecc-bluetooth-device-connected d))))))
  (message "Bluetooth: connecting...")
  (ecc-bluetooth-connect device #'ecc-bluetooth--feedback))

;;;###autoload (autoload 'ecc-bluetooth-disconnect-device "ecc" nil t)
(defun ecc-bluetooth-disconnect-device (device)
  "Disconnect DEVICE, read with completion among connected devices."
  (interactive (list (ecc-bluetooth--read-device
                      "Disconnect: " #'ecc-bluetooth-device-connected)))
  (ecc-bluetooth-disconnect device #'ecc-bluetooth--feedback))

(provide 'ecc-bluetooth)
;;; ecc-bluetooth.el ends here
