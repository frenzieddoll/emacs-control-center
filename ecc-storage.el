;;; ecc-storage.el --- Storage domain for emacs-control-center  -*- lexical-binding: t; -*-

;; This file is not part of GNU Emacs.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Domain API for removable storage: mounting, unmounting, unlocking
;; encrypted volumes and safely removing drives.  The backend (UDisks2)
;; owns the real state and lists only volumes the user may manage
;; (internal and system disks are left out).  Operations on one drive
;; are serialized and every operation is followed by a re-read.
;;
;; A VOLUME is a filesystem, or an encrypted container whose unlocked
;; filesystem it then describes.  Ids are opaque backend ids (for
;; UDisks2, D-Bus object paths).
;;
;; Backend operations (all take a trailing callback):
;;   :list                         -> list of `ecc-storage-volume'
;;   :mount     VOLUME-ID          -> mount point
;;   :unmount   VOLUME-ID
;;   :unlock    VOLUME-ID PASSPHRASE -> id of the unlocked filesystem
;;   :lock      VOLUME-ID
;;   :power-off DRIVE-ID
;;   :eject     DRIVE-ID

;;; Code:

(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)

(defgroup ecc-storage nil
  "Removable storage."
  :group 'ecc
  :prefix "ecc-storage-")

(defcustom ecc-storage-backend nil
  "Storage backend to use, or nil to detect one automatically."
  :type '(choice (const :tag "Auto detect" nil) symbol))

(defcustom ecc-storage-lock-after-unmount t
  "Non-nil means lock an encrypted volume after unmounting it."
  :type 'boolean)

(defcustom ecc-storage-read-passphrase-function #'ecc-storage-read-passphrase
  "Function reading the passphrase of an encrypted volume.
It is called with the volume label and returns a string, or nil to
cancel.  The passphrase is handed to the backend and not kept."
  :type 'function)

(defun ecc-storage-read-passphrase (label)
  "Read the passphrase for LABEL without echoing it."
  (let ((p (read-passwd (format "Passphrase for %s: " label))))
    (and (not (string-empty-p p)) p)))

(cl-defstruct (ecc-storage-volume (:constructor ecc-storage-volume-create)
                                  (:copier nil))
  "A removable volume as reported by a backend.
ID identifies the volume (for encrypted volumes, the container).
FILESYSTEM is the id to mount: ID itself, or for an unlocked
encrypted volume the id of its unlocked filesystem, else nil.  A
volume that is neither encrypted nor has a FILESYSTEM is a partition
without a recognizable filesystem; it is listed but cannot be mounted.
MOUNT-POINTS is a list of directories.  DRIVE is the drive id and
DRIVE-NAME its description; CAN-POWER-OFF and EJECTABLE describe
how the drive can be removed."
  id device fs-label fstype size read-only encrypted filesystem mount-points
  drive drive-name can-power-off ejectable)

(defun ecc-storage-volume-label (vol)
  "Return a human readable label for VOL: its filesystem label and device."
  (let ((label (ecc-storage-volume-fs-label vol)))
    (if (and label (not (string-empty-p label)))
        (format "%s (%s)" label (ecc-storage-volume-device vol))
      (ecc-storage-volume-device vol))))

(defun ecc-storage-volume-mounted-p (vol)
  "Return non-nil if VOL is mounted."
  (and (ecc-storage-volume-mount-points vol) t))

(defun ecc-storage-volume-locked-p (vol)
  "Return non-nil if VOL is an encrypted volume that is locked."
  (and (ecc-storage-volume-encrypted vol)
       (not (ecc-storage-volume-filesystem vol))))

(defun ecc-storage-volume-unusable-p (vol)
  "Return non-nil if VOL holds no filesystem the backend recognizes."
  (and (not (ecc-storage-volume-encrypted vol))
       (not (ecc-storage-volume-filesystem vol))))

(defun ecc-storage-volume-state (vol)
  "Return a short state string for VOL."
  (cond ((ecc-storage-volume-unusable-p vol) "No filesystem")
        ((ecc-storage-volume-locked-p vol) "Locked")
        ((ecc-storage-volume-mounted-p vol) "Mounted")
        (t "Not mounted")))

;;;; State

(defun ecc-storage-volumes ()
  "Return the cached volumes."
  (ecc-state-get 'storage 'volumes))

(defun ecc-storage-find (id &optional volumes)
  "Return the volume of VOLUMES (default: the cache) with ID or device ID."
  (let ((volumes (or volumes (ecc-storage-volumes))))
    (or (cl-find id volumes :key #'ecc-storage-volume-id :test #'equal)
        (cl-find id volumes :key #'ecc-storage-volume-device :test #'equal))))

(defun ecc-storage-busy (id)
  "Return the operation running on volume or drive ID, or nil."
  (alist-get id (ecc-state-get 'storage 'busy) nil nil #'equal))

(defun ecc-storage--set-busy (id op)
  "Record that OP runs on ID (OP nil clears it)."
  (let ((busy (copy-alist (ecc-state-get 'storage 'busy))))
    (setf (alist-get id busy nil t #'equal) op)
    (ecc-state-put 'storage 'busy busy)))

(defun ecc-storage-list (callback)
  "Fetch the volumes and call CALLBACK with a result."
  (let ((gen (ecc-next-generation 'storage)))
    (ecc-backend-call
     'storage :list
     (lambda (result)
       (cond
        ((not (ecc-ok-p result))
         (ecc-state-put 'storage 'list-error (ecc-result-describe result)))
        ((ecc-current-generation-p 'storage gen)
         (ecc-state-put 'storage 'list-error nil)
         (ecc-state-put 'storage 'loaded t)
         (ecc-state-put 'storage 'volumes (ecc-result-value result))))
       (funcall callback result)))))

(defun ecc-storage-refresh (&optional callback)
  "Re-read the volumes from the backend."
  (ecc-storage-list (or callback #'ignore)))

;;;; Operations

(defun ecc-storage--chain (steps finish)
  "Run STEPS (functions of the previous value and a callback) in order.
Stop at the first failure; call FINISH with the last result."
  (cl-labels ((run (steps value)
                (if (null steps)
                    (funcall finish (ecc-ok value))
                  (funcall (car steps) value
                           (lambda (r)
                             (if (and (ecc-ok-p r) (cdr steps))
                                 (run (cdr steps) (ecc-result-value r))
                               (funcall finish r)))))))
    (run steps nil)))

(defun ecc-storage--run (volume op callback body)
  "Queue BODY for VOLUME (an id), marked as OP.
BODY is called with the freshly listed volume, a finish function and
the list of all volumes.
Operations on volumes of the same drive run one after another."
  (unless (stringp volume)
    (signal 'ecc-invalid-argument (list "volume must be an id string" volume)))
  (let* ((cached (ecc-storage-find volume))
         (queue (format "storage:%s" (or (and cached (ecc-storage-volume-drive cached))
                                         volume))))
    (ecc-queue-push
     queue
     (lambda (done)
       (ecc-storage--set-busy volume op)
       (let ((finish
              (lambda (result)
                (funcall done)
                (ecc-storage--set-busy volume nil)
                (ecc-state-put 'storage 'error
                               (unless (ecc-ok-p result)
                                 (ecc-result-describe result)))
                (ecc-storage-list
                 (lambda (_) (when callback (funcall callback result)))))))
         (ecc-backend-call
          'storage :list
          (lambda (listed)
            (let ((vol (and (ecc-ok-p listed)
                            (ecc-storage-find volume (ecc-result-value listed)))))
              (cond
               ((not (ecc-ok-p listed)) (funcall finish listed))
               ((null vol)
                (funcall finish (ecc-fail 'error "volume no longer exists" volume)))
               (t
                (condition-case err
                    (funcall body vol
                             (lambda (r)
                               (unless (ecc-result-target r)
                                 (setf (ecc-result-target r)
                                       (ecc-storage-volume-label vol)))
                               (funcall finish r))
                             (ecc-result-value listed))
                  (error (funcall finish (ecc-fail 'error (error-message-string err)
                                                   volume))))))))))))))

(defun ecc-storage--unlock-step (vol)
  "Return a chain step unlocking VOL, asking for its passphrase."
  (lambda (_ cb)
    (let ((pass (funcall ecc-storage-read-passphrase-function
                         (ecc-storage-volume-label vol))))
      (if (null pass)
          (funcall cb (ecc-fail 'error "canceled"))
        (ecc-backend-call 'storage :unlock cb (ecc-storage-volume-id vol) pass)))))

(defun ecc-storage-mount (volume &optional callback)
  "Mount VOLUME (an id), unlocking it first if it is encrypted.
The result value is the mount point."
  (ecc-storage--run
   volume 'mount callback
   (lambda (vol finish &rest _)
     (cond
      ((ecc-storage-volume-mounted-p vol)
       (funcall finish (ecc-ok (car (ecc-storage-volume-mount-points vol)))))
      ((ecc-storage-volume-unusable-p vol)
       (funcall finish (ecc-fail 'error "no recognizable filesystem")))
      ((ecc-storage-volume-locked-p vol)
       (ecc-storage--chain
        (list (ecc-storage--unlock-step vol)
              (lambda (filesystem cb)
                (ecc-backend-call 'storage :mount cb filesystem)))
        finish))
      (t (ecc-backend-call 'storage :mount finish
                           (ecc-storage-volume-filesystem vol)))))))

(defun ecc-storage--unmount-steps (vol)
  "Return the chain steps unmounting VOL (and locking it if configured)."
  (append
   (when (ecc-storage-volume-mounted-p vol)
     (list (lambda (_ cb)
             (ecc-backend-call 'storage :unmount cb
                               (ecc-storage-volume-filesystem vol)))))
   (when (and (ecc-storage-volume-encrypted vol)
              (not (ecc-storage-volume-locked-p vol))
              ecc-storage-lock-after-unmount)
     (list (lambda (_ cb)
             (ecc-backend-call 'storage :lock cb (ecc-storage-volume-id vol)))))))

(defun ecc-storage-unmount (volume &optional callback)
  "Unmount VOLUME (an id); lock it too per `ecc-storage-lock-after-unmount'."
  (ecc-storage--run
   volume 'unmount callback
   (lambda (vol finish &rest _)
     (ecc-storage--chain (ecc-storage--unmount-steps vol) finish))))

(defun ecc-storage-remove-drive (volume &optional callback)
  "Unmount every volume on VOLUME's drive and remove the drive safely.
The drive is powered off when possible, otherwise its media ejected."
  (ecc-storage--run
   volume 'remove callback
   (lambda (vol finish volumes)
     (let* ((drive (ecc-storage-volume-drive vol))
            (siblings (cl-remove-if-not
                       (lambda (v) (equal (ecc-storage-volume-drive v) drive))
                       volumes))
            (ecc-storage-lock-after-unmount t))
       (ecc-storage--chain
        (append
         (mapcan #'ecc-storage--unmount-steps siblings)
         (list (lambda (_ cb)
                 (cond
                  ((ecc-storage-volume-can-power-off vol)
                   (ecc-backend-call 'storage :power-off cb drive))
                  ((ecc-storage-volume-ejectable vol)
                   (ecc-backend-call 'storage :eject cb drive))
                  (t (funcall cb (ecc-ok)))))))
        (lambda (r)
          (when (ecc-ok-p r)
            (setf (ecc-result-target r) (ecc-storage-volume-drive-name vol)))
          (funcall finish r)))))))

;;;; Change events

(defun ecc-storage-watch (owner)
  "Keep storage state live on behalf of OWNER (any object)."
  (ecc-watch 'storage owner #'ecc-storage-refresh))

(defun ecc-storage-unwatch (owner)
  "Stop live storage updates on behalf of OWNER."
  (ecc-unwatch 'storage owner))

;;;; Presentation helpers

(defun ecc-storage-format-size (vol)
  "Return VOL's size as human readable text."
  (let ((size (ecc-storage-volume-size vol)))
    (if (and size (> size 0))
        (file-size-human-readable size 'si)
      "")))

(defun ecc-storage-status ()
  "Return a one-line storage status string."
  (let ((vols (ecc-storage-volumes)))
    (cond
     ((ecc-backend-unavailable-reason 'storage))
     ((ecc-state-get 'storage 'list-error))
     ((not (ecc-state-get 'storage 'loaded)) "loading...")
     ((null vols) "No removable media")
     (t (let ((mounted (cl-count-if #'ecc-storage-volume-mounted-p vols)))
          (format "%d volume%s, %d mounted" (length vols)
                  (if (cdr vols) "s" "") mounted))))))

(defun ecc-storage--feedback (result)
  "Echo RESULT of an operation."
  (if (ecc-ok-p result)
      (ecc-feedback "Storage: %s %s" (or (ecc-result-target result) "")
                    (if (stringp (ecc-result-value result))
                        (concat "-> " (ecc-result-value result))
                      "done"))
    (message "ecc: %s" (ecc-result-describe result))))

;;;; Commands

(defun ecc-storage--read-volume (prompt pred)
  "Read a volume satisfying PRED with PROMPT and return its id."
  (ecc-await #'ecc-storage-list)
  (let* ((vols (cl-remove-if-not pred (ecc-storage-volumes)))
         (table (mapcar (lambda (v) (cons (ecc-storage-volume-label v) v)) vols)))
    (unless vols (user-error "No matching volumes"))
    (ecc-storage-volume-id
     (cdr (assoc (completing-read prompt table nil t) table)))))

;;;###autoload (autoload 'ecc-storage-mount-volume "ecc" nil t)
(defun ecc-storage-mount-volume (volume)
  "Mount VOLUME and open it in Dired."
  (interactive (list (ecc-storage--read-volume
                      "Mount: " (lambda (v) (not (ecc-storage-volume-mounted-p v))))))
  (ecc-storage-mount volume
                     (lambda (r)
                       (if (ecc-ok-p r)
                           (dired (ecc-result-value r))
                         (ecc-storage--feedback r)))))

;;;###autoload (autoload 'ecc-storage-unmount-volume "ecc" nil t)
(defun ecc-storage-unmount-volume (volume)
  "Unmount VOLUME."
  (interactive (list (ecc-storage--read-volume
                      "Unmount: " #'ecc-storage-volume-mounted-p)))
  (ecc-storage-unmount volume #'ecc-storage--feedback))

;;;###autoload (autoload 'ecc-storage-remove "ecc" nil t)
(defun ecc-storage-remove (volume)
  "Safely remove the drive holding VOLUME."
  (interactive (list (ecc-storage--read-volume "Remove drive of: " #'always)))
  (ecc-storage-remove-drive volume #'ecc-storage--feedback))

(provide 'ecc-storage)
;;; ecc-storage.el ends here
