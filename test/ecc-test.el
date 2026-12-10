;;; ecc-test.el --- Tests for emacs-control-center  -*- lexical-binding: t; -*-

;;; Commentary:

;; Uses a mock audio backend; no external service is touched.  The
;; mock answers asynchronously (via timers) to exercise ordering.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ecc-core)
(require 'ecc-backend)
(require 'ecc-process)
(require 'ecc-audio)
(require 'ecc-pactl)

;;;; Mock backend

(defvar ecc-test--devices nil "Mock state: alist of name -> plist.")
(defvar ecc-test--default nil "Mock default output name.")
(defvar ecc-test--log nil "Operations received by the mock, newest first.")
(defvar ecc-test--delay 0.01)
(defvar ecc-test--fail nil "If non-nil, operations in this list fail.")

(defun ecc-test--later (callback result)
  (run-at-time (* ecc-test--delay (1+ (random 3))) nil callback result))

(defun ecc-test--dev (name) (cdr (assoc name ecc-test--devices)))

(defun ecc-test--resolve (device) (or device ecc-test--default))

(defun ecc-test--list (kind cb)
  (ecc-test--later
   cb (ecc-ok (mapcar (lambda (e)
                        (ecc-audio-device-create
                         :name (car e) :description (upcase (car e))
                         :kind kind
                         :volume (plist-get (cdr e) :volume)
                         :mute (plist-get (cdr e) :mute)
                         :default-p (equal (car e) ecc-test--default)))
                      (if (eq kind 'output) ecc-test--devices nil)))))

(defun ecc-test--op (op fn cb)
  (push op ecc-test--log)
  (if (memq (car op) ecc-test--fail)
      (ecc-test--later cb (ecc-fail 'error "mock failure"))
    (funcall fn)
    (ecc-test--later cb (ecc-ok))))

(defun ecc-test--setter (name prop value)
  (let ((cell (assoc name ecc-test--devices)))
    (setcdr cell (plist-put (cdr cell) prop value))))

(defun ecc-test--make-backend (&optional capabilities)
  (ecc-backend-create
   :name 'mock :domain 'audio
   :available-p (lambda () t)
   :capabilities (or capabilities '(list-devices volume relative-volume mute))
   :operations
   (list
    :list-devices #'ecc-test--list
    :set-volume
    (lambda (_kind dev pct cb)
      (let ((n (ecc-test--resolve dev)))
        (ecc-test--op (list 'set n pct)
                      (lambda () (ecc-test--setter n :volume pct)) cb)))
    :change-volume
    (lambda (_kind dev delta cb)
      (let ((n (ecc-test--resolve dev)))
        (ecc-test--op (list 'change n delta)
                      (lambda ()
                        (ecc-test--setter
                         n :volume (max 0 (+ delta (plist-get (ecc-test--dev n)
                                                              :volume)))))
                      cb)))
    :set-mute
    (lambda (_kind dev state cb)
      (let ((n (ecc-test--resolve dev)))
        (ecc-test--op (list 'mute n state)
                      (lambda ()
                        (ecc-test--setter
                         n :mute (if (eq state 'toggle)
                                     (not (plist-get (ecc-test--dev n) :mute))
                                   state)))
                      cb)))
    :set-default
    (lambda (_kind dev cb)
      (ecc-test--op (list 'default dev)
                    (lambda () (setq ecc-test--default dev)) cb)))))

(defmacro ecc-test-with-mock (capabilities &rest body)
  "Run BODY with a fresh mock audio backend having CAPABILITIES."
  (declare (indent 1))
  `(let ((ecc--backends nil)
         (ecc--selected-backends nil)
         (ecc--queues (make-hash-table :test #'equal))
         (ecc--generations (make-hash-table :test #'equal))
         (ecc--state (make-hash-table :test #'equal))
         (ecc-state-changed-functions nil)
         (ecc-audio-backend nil)
         (ecc-audio-max-volume 100)
         (ecc-test--devices (list (list "spk" :volume 50 :mute nil)
                                  (list "hp" :volume 30 :mute nil)))
         (ecc-test--default "spk")
         (ecc-test--log nil)
         (ecc-test--fail nil))
     (ecc-register-backend (ecc-test--make-backend ,capabilities))
     ,@body))

(defun ecc-test--wait (pred &optional timeout)
  "Wait until PRED returns non-nil."
  (let ((deadline (+ (float-time) (or timeout 3))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (should (funcall pred))))

(defun ecc-test--settled ()
  (not (ecc-queue-busy-p "audio:output")))

;;;; Core

(ert-deftest ecc-test-queue-order ()
  (let ((ecc--queues (make-hash-table :test #'equal))
        (seen nil))
    (dotimes (i 5)
      (ecc-queue-push "r" (lambda (done)
                            (run-at-time (* 0.01 (- 5 i)) nil
                                         (lambda () (push i seen) (funcall done))))))
    (ecc-test--wait (lambda () (= (length seen) 5)))
    (should (equal (nreverse seen) '(0 1 2 3 4)))))

(ert-deftest ecc-test-queue-survives-error ()
  (let ((ecc--queues (make-hash-table :test #'equal))
        (ran nil))
    (ecc-queue-push "r" (lambda (_done) (error "boom")))
    (ecc-queue-push "r" (lambda (done) (setq ran t) (funcall done)))
    (ecc-test--wait (lambda () ran))))

(ert-deftest ecc-test-generations ()
  (let ((ecc--generations (make-hash-table :test #'equal)))
    (let ((a (ecc-next-generation 'k))
          (b (ecc-next-generation 'k)))
      (should-not (ecc-current-generation-p 'k a))
      (should (ecc-current-generation-p 'k b)))))

(ert-deftest ecc-test-state-hook-only-on-change ()
  (let ((ecc--state (make-hash-table :test #'equal))
        (calls 0))
    (let ((ecc-state-changed-functions (list (lambda (&rest _) (cl-incf calls)))))
      (ecc-state-put 'd 'k 1)
      (ecc-state-put 'd 'k 1)
      (ecc-state-put 'd 'k 2))
    (should (= calls 2))))

(ert-deftest ecc-test-await-signals-failure ()
  (should-error (ecc-await (lambda (cb) (funcall cb (ecc-fail 'unsupported "x"))))
                :type 'ecc-unsupported)
  (should (= 3 (ecc-await (lambda (cb) (funcall cb (ecc-ok 3)))))))

;;;; Backend selection

(ert-deftest ecc-test-backend-unavailable ()
  (let ((ecc--backends nil) (ecc--selected-backends nil) (ecc-audio-backend nil)
        result)
    (ecc-register-backend (ecc-backend-create :name 'dead :domain 'audio
                                              :available-p #'ignore))
    (ecc-backend-call 'audio :list-devices (lambda (r) (setq result r)) 'output)
    (should (eq (ecc-result-status result) 'unavailable))))

(ert-deftest ecc-test-backend-explicit-choice ()
  (let ((ecc--backends nil) (ecc--selected-backends nil)
        (ecc-audio-backend 'second))
    (ecc-register-backend (ecc-backend-create :name 'first :domain 'audio))
    (ecc-register-backend (ecc-backend-create :name 'second :domain 'audio))
    (should (eq (ecc-backend-name (ecc-backend-for 'audio)) 'second))))

(ert-deftest ecc-test-backend-unsupported-op ()
  (ecc-test-with-mock nil
    (let (result)
      (ecc-backend-call 'audio :no-such-op (lambda (r) (setq result r)))
      (should (eq (ecc-result-status result) 'unsupported)))))

;;;; Audio

(ert-deftest ecc-test-audio-refresh-caches ()
  (ecc-test-with-mock nil
    (ecc-await (lambda (cb) (ecc-audio-list-devices 'output cb)))
    (should (equal (ecc-audio-device-name (ecc-audio-default 'output)) "spk"))
    (should (= 50 (ecc-audio-device-volume (ecc-audio-default 'output))))))

(ert-deftest ecc-test-audio-rapid-increase-respects-limit ()
  (ecc-test-with-mock nil
    (setq ecc-test--devices (list (list "spk" :volume 88 :mute nil)))
    (dotimes (_ 5) (ecc-audio-change-volume 5))
    (ecc-test--wait #'ecc-test--settled)
    (ecc-await (lambda (cb) (ecc-audio-list-devices 'output cb)))
    (should (= 100 (plist-get (ecc-test--dev "spk") :volume)))
    (should (= 100 (ecc-audio-device-volume (ecc-audio-default 'output))))
    ;; 88 -> 93 -> 98 relative, then clamped absolute 100, then no-ops.
    (should (equal (reverse ecc-test--log)
                   '((change "spk" 5) (change "spk" 5) (set "spk" 100))))))

(ert-deftest ecc-test-audio-no-lost-presses ()
  (ecc-test-with-mock nil
    (dotimes (_ 6) (ecc-audio-change-volume 5))
    (dotimes (_ 2) (ecc-audio-change-volume -5))
    (ecc-test--wait #'ecc-test--settled)
    (should (= 70 (plist-get (ecc-test--dev "spk") :volume)))))

(ert-deftest ecc-test-audio-absolute-without-relative-capability ()
  (ecc-test-with-mock '(list-devices volume mute)
    (ecc-await (lambda (cb) (ecc-audio-change-volume 5 'output nil cb)))
    (should (equal ecc-test--log '((set "spk" 55))))))

(ert-deftest ecc-test-audio-set-volume-clamps ()
  (ecc-test-with-mock nil
    (ecc-await (lambda (cb) (ecc-audio-set-volume 150 'output nil cb)))
    (ecc-await (lambda (cb) (ecc-audio-set-volume -3 'output "hp" cb)))
    (should (= 100 (plist-get (ecc-test--dev "spk") :volume)))
    (should (= 0 (plist-get (ecc-test--dev "hp") :volume)))))

(ert-deftest ecc-test-audio-invalid-arguments ()
  (ecc-test-with-mock nil
    (should-error (ecc-audio-set-volume "50") :type 'ecc-invalid-argument)
    (should-error (ecc-audio-set-mute 'maybe) :type 'ecc-invalid-argument)
    (should-error (ecc-audio-list-devices 'speaker #'ignore)
                  :type 'ecc-invalid-argument)))

(ert-deftest ecc-test-audio-mute-toggle ()
  (ecc-test-with-mock nil
    (ecc-await (lambda (cb) (ecc-audio-set-mute 'toggle 'output nil cb)))
    (should (plist-get (ecc-test--dev "spk") :mute))
    (should (ecc-audio-device-mute (ecc-audio-default 'output)))))

(ert-deftest ecc-test-audio-set-default-validates ()
  (ecc-test-with-mock nil
    (should-error (ecc-await (lambda (cb) (ecc-audio-set-default 'output "gone" cb)))
                  :type 'ecc-backend-error)
    (should (equal ecc-test--default "spk"))
    (ecc-await (lambda (cb) (ecc-audio-set-default 'output "hp" cb)))
    (should (equal ecc-test--default "hp"))
    (should (equal (ecc-audio-device-name (ecc-audio-default 'output)) "hp"))))

(ert-deftest ecc-test-audio-failure-rereads-state ()
  (ecc-test-with-mock nil
    (setq ecc-test--fail '(change))
    (should-error (ecc-await (lambda (cb) (ecc-audio-change-volume 5 'output nil cb)))
                  :type 'ecc-backend-error)
    ;; The cache reflects the real (unchanged) state, and the error is kept.
    (should (= 50 (ecc-audio-device-volume (ecc-audio-default 'output))))
    (should (ecc-state-get 'audio 'error))))

(ert-deftest ecc-test-audio-stale-response-discarded ()
  (ecc-test-with-mock nil
    (let ((ecc-test--delay 0.05)
          (first-done nil))
      ;; First request answered late; second issued after it with new data.
      (ecc-audio-list-devices 'output (lambda (_) (setq first-done t)))
      (setq ecc-test--devices (list (list "spk" :volume 77 :mute nil)))
      (let ((ecc-test--delay 0.001))
        (ecc-await (lambda (cb) (ecc-audio-list-devices 'output cb))))
      (ecc-test--wait (lambda () first-done))
      (should (= 77 (ecc-audio-device-volume (ecc-audio-default 'output)))))))

(ert-deftest ecc-test-audio-watch-unwatch ()
  (ecc-test-with-mock nil
    (let* ((subscribed 0) (unsubscribed 0)
           (b (ecc-backend-for 'audio)))
      (setf (ecc-backend-subscribe b) (lambda (_h) (cl-incf subscribed) 'h)
            (ecc-backend-unsubscribe b) (lambda (_h) (cl-incf unsubscribed)))
      (let ((ecc--watches nil))
        (ecc-audio-watch 'a)
        (ecc-audio-watch 'b)
        (ecc-audio-watch 'a)
        (ecc-audio-unwatch 'a)
        (should (= unsubscribed 0))
        (should (ecc-watching-p 'audio))
        (ecc-audio-unwatch 'b)
        (should (= subscribed 1))
        (should (= unsubscribed 1))
        (should-not (ecc-watching-p 'audio))))))

(ert-deftest ecc-test-watch-polls-without-events ()
  (ecc-test-with-mock nil
    (let ((ecc--watches nil)
          (ecc-poll-interval 0.02)
          (ecc-refresh-delay 0.001)
          (count 0))
      (ecc-watch 'audio 'me (lambda () (cl-incf count)))
      (ecc-test--wait (lambda () (>= count 3)))
      (ecc-unwatch 'audio 'me)
      (let ((after count))
        (dotimes (_ 5) (accept-process-output nil 0.02))
        (should (= count after))))))

;;;; pactl parsing

(ert-deftest ecc-test-pactl-parse ()
  (let* ((json "[{\"name\":\"a\",\"description\":\"A\",\"mute\":false,
                  \"volume\":{\"front-left\":{\"value_percent\":\"60%\"},
                              \"front-right\":{\"value_percent\":\"70%\"}},
                  \"properties\":{}},
                 {\"name\":\"a.monitor\",\"description\":\"Mon\",\"mute\":true,
                  \"volume\":{\"mono\":{\"value_percent\":\"100%\"}},
                  \"properties\":{\"device.class\":\"monitor\"}}]")
         (entries (json-parse-string json :object-type 'alist :array-type 'list
                                     :null-object nil :false-object nil))
         (devs (ecc-pactl-parse-devices 'input entries "a.monitor")))
    (should (= 65 (ecc-audio-device-volume (nth 0 devs))))
    (should-not (ecc-audio-device-mute (nth 0 devs)))
    (should-not (ecc-audio-device-monitor-p (nth 0 devs)))
    (should (ecc-audio-device-monitor-p (nth 1 devs)))
    (should (ecc-audio-device-default-p (nth 1 devs)))
    (should (ecc-audio-device-mute (nth 1 devs)))))

(ert-deftest ecc-test-pactl-event-filter ()
  (should (string-match-p ecc-pactl--event-regexp "Event 'change' on sink #1"))
  (should (string-match-p ecc-pactl--event-regexp "Event 'new' on source #4"))
  (should (string-match-p ecc-pactl--event-regexp "Event 'change' on server #-1"))
  (should-not (string-match-p ecc-pactl--event-regexp
                              "Event 'change' on sink-input #12")))

;;;; Process runner

(ert-deftest ecc-test-process-missing-program ()
  (let (r)
    (ecc-process-run "ecc-no-such-program" nil (lambda (x) (setq r x)))
    (should (eq (ecc-result-status r) 'unavailable))))

(ert-deftest ecc-test-process-success-and-failure ()
  (should (equal "hi\n" (ecc-await (lambda (cb) (ecc-process-run "echo" '("hi") cb)))))
  (let ((r nil))
    (ecc-process-run "sh" '("-c" "echo oops >&2; exit 3") (lambda (x) (setq r x)))
    (ecc-test--wait (lambda () r))
    (should (eq (ecc-result-status r) 'error))
    (should (equal (ecc-result-message r) "oops"))))

(ert-deftest ecc-test-process-args-not-shell-expanded ()
  (should (equal "$HOME;ls\n"
                 (ecc-await (lambda (cb) (ecc-process-run "echo" '("$HOME;ls") cb))))))

(ert-deftest ecc-test-process-timeout ()
  (let ((r nil))
    (ecc-process-run "sleep" '("5") (lambda (x) (setq r x)) 0.1)
    (ecc-test--wait (lambda () r))
    (should (eq (ecc-result-status r) 'timeout))))

;;;; Brightness

(require 'ecc-brightness)
(require 'ecc-brightnessctl)
(require 'ecc-logind)
(require 'ecc-dashboard)

(defmacro ecc-test-with-backlight (devices &rest body)
  "Run BODY with a fake sysfs backlight dir holding DEVICES.
DEVICES is a list of (NAME VALUE MAX)."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "ecc-backlight" t))
          (ecc-logind-backlight-directory dir))
     (unwind-protect
         (progn
           (dolist (d ,devices)
             (let ((sub (expand-file-name (nth 0 d) dir)))
               (make-directory sub)
               (with-temp-file (expand-file-name "brightness" sub)
                 (insert (format "%d\n" (nth 1 d))))
               (with-temp-file (expand-file-name "max_brightness" sub)
                 (insert (format "%d\n" (nth 2 d))))))
           ,@body)
       (delete-directory dir t))))

(defmacro ecc-test-with-logind (devices &rest body)
  "Run BODY with the logind backend on fake DEVICES and a fake D-Bus.
SetBrightness calls write the sysfs file and are logged in `calls'."
  (declare (indent 1))
  `(ecc-test-with-backlight ,devices
     (let ((ecc--backends nil)
           (ecc--selected-backends nil)
           (ecc--queues (make-hash-table :test #'equal))
           (ecc--generations (make-hash-table :test #'equal))
           (ecc--state (make-hash-table :test #'equal))
           (ecc-state-changed-functions nil)
           (ecc-brightness-backend 'logind)
           (ecc-brightness-device nil)
           (ecc-brightness-min 1)
           (calls nil))
       (ignore calls)
       (ecc-register-backend
        (ecc-backend-create
         :name 'logind :domain 'brightness
         :capabilities '(list-devices brightness)
         :operations (list :list-devices #'ecc-logind--list
                           :set-brightness #'ecc-logind--set)))
       (cl-letf (((symbol-function 'dbus-call-method)
                  (lambda (&rest args)
                    (let* ((tail (member "backlight" args))
                           (name (nth 1 tail))
                           (value (nth 3 tail)))
                      (push (list name value) calls)
                      (with-temp-file (expand-file-name
                                       "brightness"
                                       (expand-file-name
                                        name ecc-logind-backlight-directory))
                        (insert (format "%d\n" value)))))))
         ,@body))))

(ert-deftest ecc-test-brightness-percent-conversion ()
  (should (= 50 (ecc-brightness-percent 1200 2400)))
  (should (= 0 (ecc-brightness-percent 5 0)))
  (should (= 1200 (ecc-brightness-value 50 2400))))

(ert-deftest ecc-test-brightnessctl-parse ()
  (let ((devs (ecc-brightnessctl-parse
               "intel_backlight,backlight,1200,50%,2400\ninput3::capslock,leds,0,0%,1\n")))
    (should (= 1 (length devs)))
    (should (equal "intel_backlight" (ecc-brightness-device-name (car devs))))
    (should (= 50 (ecc-brightness-device-percent (car devs))))))

(ert-deftest ecc-test-logind-read-devices ()
  (ecc-test-with-backlight '(("b_dev" 30 100) ("a_dev" 1200 2400))
    (let ((devs (ecc-logind-read-devices)))
      (should (equal '("a_dev" "b_dev")
                     (mapcar #'ecc-brightness-device-name devs)))
      (should (= 50 (ecc-brightness-device-percent (car devs)))))))

(ert-deftest ecc-test-logind-no-devices-unavailable ()
  (ecc-test-with-backlight nil
    (should-not (ecc-logind--available-p))))

(ert-deftest ecc-test-brightness-change-and-clamp ()
  (ecc-test-with-logind '(("panel" 1200 2400))
    (ecc-await (lambda (cb) (ecc-brightness-change 10 nil cb)))
    (should (equal (car calls) '("panel" 1440)))
    (should (= 60 (ecc-brightness-device-percent (ecc-brightness-current))))
    ;; Never below the minimum.
    (ecc-await (lambda (cb) (ecc-brightness-change -100 nil cb)))
    (should (= 1 (ecc-brightness-device-percent (ecc-brightness-current))))
    (ecc-await (lambda (cb) (ecc-brightness-set 150 nil cb)))
    (should (equal (car calls) '("panel" 2400)))))

(ert-deftest ecc-test-brightness-rapid-presses ()
  (ecc-test-with-logind '(("panel" 50 100))
    (dotimes (_ 4) (ecc-brightness-change 5))
    (ecc-test--wait (lambda () (not (ecc-queue-busy-p "brightness"))))
    (should (= 70 (ecc-brightness-device-percent
                   (car (ecc-logind-read-devices)))))))

(ert-deftest ecc-test-brightness-named-device ()
  (ecc-test-with-logind '(("a" 10 100) ("b" 20 100))
    (let ((ecc-brightness-device "b"))
      (ecc-await (lambda (cb) (ecc-brightness-change 5 nil cb)))
      (should (equal (car calls) '("b" 25))))
    (should-error (ecc-await (lambda (cb) (ecc-brightness-set 50 "zzz" cb)))
                  :type 'ecc-backend-error)))

(ert-deftest ecc-test-brightness-dbus-error-reported ()
  (ecc-test-with-logind '(("panel" 50 100))
    (cl-letf (((symbol-function 'dbus-call-method)
               (lambda (&rest _) (signal 'dbus-error '("Access denied")))))
      (should-error (ecc-await (lambda (cb) (ecc-brightness-change 5 nil cb)))
                    :type 'ecc-backend-error)
      (should (string-match-p "Access denied"
                              (ecc-state-get 'brightness 'error))))))

;;;; Dashboard

(ert-deftest ecc-test-dashboard-shows-status-and-reason ()
  (ecc-test-with-mock nil
    (let ((ecc--modules nil)
          (ecc--watches nil))
      (ecc-define-module :name "Audio" :key "s" :domain 'audio
                         :command #'ignore
                         :status (lambda () "Speakers 50%"))
      (ecc-define-module :name "Nothing" :key "x" :domain 'nothing
                         :command #'ignore :status (lambda () "never"))
      (with-temp-buffer
        (ecc-dashboard-mode)
        (ecc-dashboard--render)
        (let ((text (buffer-string)))
          (should (string-match-p "Speakers 50%" text))
          (should (string-match-p "Unavailable: no backend is registered for nothing"
                                  text))
          (should-not (string-match-p "never" text)))))))

;;;; INI editing

(require 'ecc-ini)

(ert-deftest ecc-test-ini-preserves-unknown-content ()
  (let* ((text "# comment\n[Settings]\ngtk-theme-name = Breeze\nfoo = bar\n\n[Other]\nx=1\n")
         (new (ecc-ini-set text "Settings" "gtk-theme-name" "Adwaita")))
    (should (equal new "# comment\n[Settings]\ngtk-theme-name = Adwaita\nfoo = bar\n\n[Other]\nx=1\n"))))

(ert-deftest ecc-test-ini-adds-key-and-section ()
  (let ((text "[Settings]\na = 1\n\n[Other]\nx=1\n"))
    (should (equal (ecc-ini-set text "Settings" "b" "2")
                   "[Settings]\na = 1\nb = 2\n\n[Other]\nx=1\n"))
    (should (equal (ecc-ini-set text "New" "k" "v")
                   "[Settings]\na = 1\n\n[Other]\nx=1\n\n[New]\nk = v\n"))
    (should (equal (ecc-ini-set "" "S" "k" "v") "[S]\nk=v\n"))))

(ert-deftest ecc-test-ini-key-is-not-prefix-matched ()
  (let ((text "[S]\nstyle_extra=1\nstyle=Old\n"))
    (should (equal (ecc-ini-set text "S" "style" "New")
                   "[S]\nstyle_extra=1\nstyle=New\n"))))

(ert-deftest ecc-test-ini-parse ()
  (let ((p (ecc-ini-parse "[A]\nk = v \n; c\n[B]\nk=\"q,1\"\n")))
    (should (equal (ecc-ini-get p "A" "k") "v"))
    (should (equal (ecc-ini-get p "B" "k") "\"q,1\""))))

(ert-deftest ecc-test-ini-write-keeps-original-backup ()
  (let* ((dir (make-temp-file "ecc-ini" t))
         (file (expand-file-name "sub/a.ini" dir)))
    (unwind-protect
        (progn
          (ecc-ini-update-file file '(("S" "k" "1")))
          (should-not (file-exists-p (concat file ".ecc-orig")))
          (ecc-ini-update-file file '(("S" "k" "2")))
          (ecc-ini-update-file file '(("S" "k" "3")))
          (should (equal (ecc-ini-read-file (concat file ".ecc-orig")) "[S]\nk=1\n"))
          (should (equal (ecc-ini-read-file file) "[S]\nk=3\n"))
          (should (equal (directory-files (file-name-directory file) nil "tmp")
                         nil)))
      (delete-directory dir t))))

;;;; Appearance mapping

(require 'ecc-appearance)
(require 'ecc-gsettings)
(require 'ecc-gtk)
(require 'ecc-qtct)

(ert-deftest ecc-test-gsettings-gvariant ()
  (should (equal (ecc-gsettings-parse-value "'HackGen 12'") "HackGen 12"))
  (should (equal (ecc-gsettings-parse-value "'it\\'s'") "it's"))
  (should (equal (ecc-gsettings-parse-value "uint32 24") 24))
  (should (equal (ecc-gsettings-parse-value "1.2") 1.2))
  (should (equal (ecc-gsettings-format-value "it's") "'it\\'s'"))
  (should (equal (ecc-gsettings-format-value 1.25) "1.25"))
  (should (equal (ecc-gsettings-format-value 24) "24")))

(ert-deftest ecc-test-gsettings-mapping ()
  (let ((decoded (ecc-gsettings--decode '(("font-name" . "HackGen Bold 12")
                                          ("color-scheme" . "prefer-dark")
                                          ("cursor-theme" . "")
                                          ("cursor-size" . 0)))))
    (should (equal (alist-get 'font decoded) "HackGen Bold"))
    (should (equal (alist-get 'font-size decoded) 12))
    (should (eq (alist-get 'color-scheme decoded) 'dark))
    (should-not (assq 'cursor-theme decoded))
    (should-not (assq 'cursor-size decoded)))
  (should (equal (ecc-gsettings--encode '((font-size . 11) (color-scheme . light))
                                        '((font . "HackGen")))
                 '(("color-scheme" . "'prefer-light'")
                   ("font-name" . "'HackGen 11'")))))

(ert-deftest ecc-test-gtk-mapping ()
  (let ((decoded (ecc-gtk-decode
                  (ecc-ini-parse "[Settings]\ngtk-font-name = Hackgen 14\ngtk-application-prefer-dark-theme = true\n"))))
    (should (equal (alist-get 'font decoded) "Hackgen"))
    (should (= 14 (alist-get 'font-size decoded)))
    (should (eq 'dark (alist-get 'color-scheme decoded))))
  (should (eq 'light (ecc-gtk--canonical 'color-scheme 'default)))
  (should (equal (ecc-gtk-encode '((font . "HackGen") (color-scheme . dark)) '((font-size . 14)))
                 '(("Settings" "gtk-application-prefer-dark-theme" "true")
                   ("Settings" "gtk-font-name" "HackGen 14")))))

(ert-deftest ecc-test-qtct-font ()
  (let ((old "\"HackGen,10,-1,5,75,0,0,0,0,0,Bold\""))
    (should (equal (ecc-qtct-parse-font old)
                   '("HackGen" 10 "-1" "5" "75" "0" "0" "0" "0" "0" "Bold")))
    (should (equal (ecc-qtct-format-font "qt5ct" "Noto Sans" 11 old)
                   "\"Noto Sans,11,-1,5,75,0,0,0,0,0,Bold\""))
    (should (equal (ecc-qtct-format-font "qt6ct" "Noto Sans" 11 nil)
                   "\"Noto Sans,11,-1,5,400,0,0,0,0,0,0,0,0,0,0,1\""))
    (should-error (ecc-qtct-format-font "qt5ct" "A,B" 11 nil)
                  :type 'ecc-invalid-argument)))

(ert-deftest ecc-test-qtct-color-scheme-needs-custom-palette ()
  (should-not (assq 'qt-color-scheme
                    (ecc-qtct-decode (ecc-ini-parse "[Appearance]\ncolor_scheme_path=/x.conf\ncustom_palette=false\n"))))
  (should (equal "/x.conf"
                 (alist-get 'qt-color-scheme
                            (ecc-qtct-decode (ecc-ini-parse "[Appearance]\ncolor_scheme_path=/x.conf\ncustom_palette=true\n"))))))

(ert-deftest ecc-test-appearance-validate ()
  (should-error (ecc-appearance-validate '((font . ""))) :type 'ecc-invalid-argument)
  (should-error (ecc-appearance-validate '((font-size . -1))) :type 'ecc-invalid-argument)
  (should-error (ecc-appearance-validate '((color-scheme . blue))) :type 'ecc-invalid-argument)
  (should-error (ecc-appearance-validate '((nonsense . 1))) :type 'ecc-invalid-argument)
  (should (ecc-appearance-validate '((font . "A") (font-size . 10.5) (color-scheme . dark)))))

;;;; Appearance end to end (temporary files, fake gsettings)

(defconst ecc-test--fake-gsettings "#!/bin/sh
db=\"$ECC_FAKE_GSETTINGS_DB\"
case \"$1\" in
  list-recursively)
    for f in \"$db\"/*; do printf '%s %s %s\\n' \"$2\" \"$(basename \"$f\")\" \"$(cat \"$f\")\"; done ;;
  list-keys) ls \"$db\" ;;
  set)
    if [ -e \"$db.fail-$3\" ]; then echo \"No such key '$3'\" >&2; exit 1; fi
    printf '%s' \"$4\" > \"$db/$3\" ;;
  monitor) sleep 1000 ;;
esac
")

(defmacro ecc-test-with-appearance (&rest body)
  "Run BODY with every appearance target pointed at temporary files."
  (declare (indent 0))
  `(let* ((root (make-temp-file "ecc-appearance" t))
          (db (expand-file-name "db" root))
          (script (expand-file-name "gsettings" root))
          (process-environment (cons (concat "ECC_FAKE_GSETTINGS_DB=" db)
                                     (cons "QT_QPA_PLATFORMTHEME=qt5ct"
                                           process-environment)))
          (ecc-gsettings-program script)
          (ecc-gsettings--available t)
          (ecc-gtk-config-directory root)
          (ecc-qtct-config-directory root)
          (ecc-appearance-target-names '(gsettings gtk3 qt5ct))
          (ecc-appearance--snapshot nil)
          (ecc--queues (make-hash-table :test #'equal))
          (ecc--generations (make-hash-table :test #'equal))
          (ecc--state (make-hash-table :test #'equal))
          (ecc-state-changed-functions nil))
     (unwind-protect
         (progn
           (make-directory db)
           (with-temp-file script (insert ecc-test--fake-gsettings))
           (set-file-modes script #o755)
           (dolist (kv '(("font-name" . "'Old Sans 12'")
                         ("color-scheme" . "'default'")
                         ("icon-theme" . "'Adwaita'")
                         ("gtk-theme" . "'Adwaita'")
                         ("text-scaling-factor" . "1.0")))
             (with-temp-file (expand-file-name (car kv) db) (insert (cdr kv))))
           (make-directory (expand-file-name "gtk-3.0" root))
           (with-temp-file (expand-file-name "gtk-3.0/settings.ini" root)
             (insert "[Settings]\ngtk-theme-name = Breeze\ngtk-font-name = Old Sans 14\ngtk-enable-animations = false\n"))
           (make-directory (expand-file-name "qt5ct" root))
           (with-temp-file (expand-file-name "qt5ct/qt5ct.conf" root)
             (insert "[Appearance]\nstyle=Breeze\n\n[Fonts]\ngeneral=\"Old Sans,10,-1,5,75,0,0,0,0,0,Bold\"\n\n[Interface]\nwheel_scroll_lines=3\n"))
           ,@body)
       (delete-directory root t))))

(defun ecc-test--results-alist (results)
  (mapcar (lambda (r) (cons (ecc-result-target r) (ecc-result-status r))) results))

(ert-deftest ecc-test-appearance-apply-end-to-end ()
  (ecc-test-with-appearance
    (let ((results (ecc-await
                    (lambda (cb)
                      (ecc-appearance-set :font "New Sans" :font-size 11
                                          :color-scheme 'dark :callback cb)))))
      (should (equal (ecc-test--results-alist results)
                     '((gsettings . ok) (gtk3 . restart-required)
                       (qt5ct . restart-required))))
      ;; Qt has no dark flag: reported, not silently dropped.
      (should (string-match-p "not handled: Color Scheme"
                              (ecc-result-message (nth 2 results))))
      (should (equal (ecc-ini-read-file (expand-file-name "db/font-name" root))
                     "'New Sans 11'"))
      (should (equal (ecc-ini-read-file (expand-file-name "gtk-3.0/settings.ini" root))
                     "[Settings]\ngtk-theme-name = Breeze\ngtk-font-name = New Sans 11\ngtk-enable-animations = false\ngtk-application-prefer-dark-theme = true\n"))
      ;; Unknown fields of the Qt font and other sections are kept.
      (should (equal (ecc-ini-read-file (expand-file-name "qt5ct/qt5ct.conf" root))
                     "[Appearance]\nstyle=Breeze\n\n[Fonts]\ngeneral=\"New Sans,11,-1,5,75,0,0,0,0,0,Bold\"\n\n[Interface]\nwheel_scroll_lines=3\n"))
      (ecc-test--wait (lambda () (equal (ecc-appearance-get 'gtk3 'font) "New Sans"))))))

(ert-deftest ecc-test-appearance-toolkit-specific-only-to-toolkit ()
  (ecc-test-with-appearance
    (let ((results (ecc-await (lambda (cb) (ecc-appearance-apply
                                            '((qt-style . "Fusion")) cb)))))
      (should (equal (ecc-test--results-alist results)
                     '((gsettings . unsupported) (gtk3 . unsupported)
                       (qt5ct . restart-required)))))))

(ert-deftest ecc-test-appearance-partial-failure ()
  (ecc-test-with-appearance
    (with-temp-file (concat db ".fail-color-scheme") (insert ""))
    (let ((results (ecc-await (lambda (cb) (ecc-appearance-apply
                                            '((color-scheme . light) (icon-theme . "Papirus"))
                                            cb)))))
      (should (eq 'error (ecc-result-status (nth 0 results))))
      (should (string-match-p "color-scheme: No such key"
                              (ecc-result-message (nth 0 results))))
      ;; The other key of the same target and the other targets still applied.
      (should (equal (ecc-ini-read-file (expand-file-name "db/icon-theme" root))
                     "'Papirus'"))
      (should (eq 'restart-required (ecc-result-status (nth 1 results)))))))

(ert-deftest ecc-test-appearance-restore ()
  (ecc-test-with-appearance
    (ecc-await (lambda (cb) (ecc-appearance-apply '((font-size . 20) (gtk-theme . "X")) cb)))
    (should (ecc-appearance-has-snapshot-p))
    (let ((results (ecc-await #'ecc-appearance-restore)))
      (should (cl-every (lambda (r) (memq (ecc-result-status r) '(ok restart-required)))
                        results)))
    (should (equal (ecc-ini-read-file (expand-file-name "db/font-name" root))
                   "'Old Sans 12'"))
    (should (equal (ecc-ini-read-file (expand-file-name "db/gtk-theme" root))
                   "'Adwaita'"))
    (should (string-match-p "gtk-theme-name = Breeze\ngtk-font-name = Old Sans 14"
                            (ecc-ini-read-file (expand-file-name "gtk-3.0/settings.ini" root))))
    (should (string-match-p "general=\"Old Sans,10,"
                            (ecc-ini-read-file (expand-file-name "qt5ct/qt5ct.conf" root))))
    (should-not (ecc-appearance-has-snapshot-p))))

(ert-deftest ecc-test-appearance-plan-skips-equal-values ()
  (ecc-test-with-appearance
    (ecc-await #'ecc-appearance-read)
    (let ((plan (ecc-appearance-plan '((font . "Old Sans") (gtk-theme . "Breeze")))))
      (should (equal (plist-get (nth 0 plan) :changes) '((gtk-theme "Adwaita" "Breeze"))))
      (should (null (plist-get (nth 1 plan) :changes)))
      (should (equal (plist-get (nth 2 plan) :unsupported) '(gtk-theme))))))

;;;; Hydra

(ert-deftest ecc-test-hydra-hint-survives-format ()
  "Hydra hints are passed to `format' again by lv; % must be escaped."
  (skip-unless (require 'ecc-hydra nil t))
  (ecc-test-with-mock nil
    (ecc-await (lambda (cb) (ecc-audio-list-devices 'output cb)))
    (let ((hint (eval ecc-audio-hydra/hint)))
      (should (string-match-p "50% \\[" (format hint))))))

(provide 'ecc-test)
;;; ecc-test.el ends here
