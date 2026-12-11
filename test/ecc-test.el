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

(ert-deftest ecc-test-qtct-theme-source ()
  (cl-flet ((src (theme desktop)
              (let ((process-environment
                     (append (list (if theme (concat "QT_QPA_PLATFORMTHEME=" theme)
                                     "QT_QPA_PLATFORMTHEME")
                                   (concat "XDG_CURRENT_DESKTOP=" desktop))
                             process-environment)))
                (list (ecc-qtct-qt-theme-source)
                      (and (ecc-qtct--note "qt5ct") t)))))
    (should (equal (src "qt5ct" "ewm") '(qtct nil)))
    (should (equal (src "xdgdesktopportal" "ewm:GNOME") '(gtk3 t)))
    (should (equal (src "xdgdesktopportal" "ewm:gnome") '(gtk3 t)))
    (should (equal (src "gtk3" "ewm") '(gtk3 t)))
    (should (equal (src "xdgdesktopportal" "ewm") '(nil t)))
    (should (equal (src nil "ewm") '(nil t)))))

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

;;;; Bluetooth

(require 'ecc-dbus)
(require 'ecc-bluetooth)
(require 'ecc-bluez)

(defvar ecc-test--bt nil
  "Mock Bluetooth state: plist with :powered :discovering :devices.
:devices is an alist of id -> plist of device flags.")

(defun ecc-test--bt-snapshot ()
  (cons (list (ecc-bluetooth-adapter-create
               :id "/hci0" :name "hci" :address "AA:AA:AA:AA:AA:AA"
               :powered (plist-get ecc-test--bt :powered)
               :discovering (plist-get ecc-test--bt :discovering)))
        (mapcar (lambda (e)
                  (let ((p (cdr e)))
                    (ecc-bluetooth-device-create
                     :id (car e) :adapter "/hci0"
                     :address (plist-get p :address) :name (plist-get p :name)
                     :icon (plist-get p :icon)
                     :paired (plist-get p :paired) :trusted (plist-get p :trusted)
                     :connected (plist-get p :connected)
                     :blocked (plist-get p :blocked) :battery (plist-get p :battery))))
                (plist-get ecc-test--bt :devices))))

(defun ecc-test--bt-set (id prop value)
  (let ((cell (assoc id (plist-get ecc-test--bt :devices))))
    (setcdr cell (plist-put (cdr cell) prop value))))

(defun ecc-test--bt-backend ()
  (cl-flet ((op (name fn)
              (lambda (&rest args)
                (let ((cb (car (last args)))
                      (args (butlast args)))
                  (ecc-test--op (cons name args)
                                (lambda () (apply fn args)) cb)))))
    (ecc-backend-create
     :name 'mock :domain 'bluetooth :available-p (lambda () t)
     :capabilities '(list power discovery connect pair trust)
     :operations
     (list :list (lambda (cb) (ecc-test--later cb (ecc-ok (ecc-test--bt-snapshot))))
           :set-powered (op 'power (lambda (_a on) (setq ecc-test--bt (plist-put ecc-test--bt :powered on))))
           :set-discovery (op 'scan (lambda (_a on) (setq ecc-test--bt (plist-put ecc-test--bt :discovering on))))
           :pair (op 'pair (lambda (d) (ecc-test--bt-set d :paired t)))
           :set-trusted (op 'trust (lambda (d on) (ecc-test--bt-set d :trusted on)))
           :connect (op 'connect (lambda (d) (ecc-test--bt-set d :connected t)))
           :disconnect (op 'disconnect (lambda (d) (ecc-test--bt-set d :connected nil)))))))

(defmacro ecc-test-with-bluetooth (&rest body)
  "Run BODY with a mock Bluetooth backend."
  (declare (indent 0))
  `(let ((ecc--backends nil)
         (ecc--selected-backends nil)
         (ecc--queues (make-hash-table :test #'equal))
         (ecc--generations (make-hash-table :test #'equal))
         (ecc--state (make-hash-table :test #'equal))
         (ecc-state-changed-functions nil)
         (ecc-bluetooth-backend nil)
         (ecc-bluetooth-adapter nil)
         (ecc-bluetooth-show-unnamed nil)
         (ecc-bluetooth-trust-on-pair t)
         (ecc-bluetooth-discovery-timeout nil)
         (ecc-test--log nil)
         (ecc-test--fail nil)
         (ecc-test--bt
          (list :powered t :discovering nil
                :devices (list (list "/hci0/kbd" :name "Keyboard" :address "11:11:11:11:11:11"
                                     :icon "input-keyboard" :paired t :trusted t
                                     :connected t :battery 80)
                               (list "/hci0/hp" :name "Headphones" :address "22:22:22:22:22:22"
                                     :icon "audio-headphones" :paired t :trusted t)
                               (list "/hci0/new" :name "Speaker" :address "33:33:33:33:33:33"
                                     :icon "audio-card")
                               (list "/hci0/anon" :address "44:44:44:44:44:44")))))
     (ecc-register-backend (ecc-test--bt-backend))
     (unwind-protect (progn ,@body)
       (ecc-bluetooth--cancel-discovery-timer))))

(defun ecc-test--bt-run (fn &rest args)
  "Call FN with ARGS and a callback, wait, and return the result."
  (ecc-await (lambda (cb) (apply fn (append args (list cb))))))

(ert-deftest ecc-test-bluetooth-list-and-status ()
  (ecc-test-with-bluetooth
    (should (equal (ecc-bluetooth-status) "loading..."))
    (ecc-await #'ecc-bluetooth-list)
    (should (equal (mapcar #'ecc-bluetooth-device-label (ecc-bluetooth-visible-devices))
                   '("Keyboard" "Headphones" "Speaker")))
    (should (equal (ecc-bluetooth-status) "Keyboard (80%)"))
    (let ((ecc-bluetooth-show-unnamed t))
      (should (= 4 (length (ecc-bluetooth-visible-devices)))))
    (should (equal (ecc-bluetooth-device-kind (ecc-bluetooth-find-device "/hci0/hp"))
                   "Headset"))
    (should (ecc-bluetooth-find-device "22:22:22:22:22:22"))))

(ert-deftest ecc-test-bluetooth-connect-pairs-and-trusts-first ()
  (ecc-test-with-bluetooth
    (ecc-test--bt-run #'ecc-bluetooth-connect "/hci0/new")
    (should (equal (reverse ecc-test--log)
                   '((pair "/hci0/new") (trust "/hci0/new" t) (connect "/hci0/new"))))
    (should (ecc-bluetooth-device-connected (ecc-bluetooth-find-device "/hci0/new")))
    (should-not (ecc-bluetooth-busy "/hci0/new"))
    ;; An already paired device is only connected.
    (setq ecc-test--log nil)
    (ecc-test--bt-run #'ecc-bluetooth-connect "/hci0/hp")
    (should (equal ecc-test--log '((connect "/hci0/hp"))))))

(ert-deftest ecc-test-bluetooth-failure-stops-chain-and-rereads ()
  (ecc-test-with-bluetooth
    (setq ecc-test--fail '(pair))
    (should-error (ecc-test--bt-run #'ecc-bluetooth-connect "/hci0/new")
                  :type 'ecc-error)
    (should (equal ecc-test--log '((pair "/hci0/new"))))
    (should (string-match-p "mock failure" (ecc-state-get 'bluetooth 'error)))
    (should (ecc-bluetooth-devices))))

(ert-deftest ecc-test-bluetooth-busy-while-running ()
  (ecc-test-with-bluetooth
    (let (seen)
      (add-hook 'ecc-state-changed-functions
                (lambda (_d key value)
                  (when (eq key 'busy) (push (copy-tree value) seen))))
      (ecc-test--bt-run #'ecc-bluetooth-disconnect "/hci0/kbd")
      (should (member '(("/hci0/kbd" . disconnect)) seen))
      (should-not (ecc-bluetooth-busy "/hci0/kbd")))))

(ert-deftest ecc-test-bluetooth-disconnect-noop-and-missing-device ()
  (ecc-test-with-bluetooth
    (ecc-test--bt-run #'ecc-bluetooth-disconnect "/hci0/hp")
    (should-not ecc-test--log)
    (should-error (ecc-test--bt-run #'ecc-bluetooth-connect "/hci0/gone")
                  :type 'ecc-error)
    (should-error (ecc-bluetooth-connect nil) :type 'ecc-invalid-argument)))

(ert-deftest ecc-test-bluetooth-power-and-scan ()
  (ecc-test-with-bluetooth
    (ecc-test--bt-run #'ecc-bluetooth-set-powered 'toggle nil)
    (should (equal ecc-test--log '((power "/hci0" nil))))
    (should (equal (ecc-bluetooth-status) "Off"))
    ;; Scanning needs power.
    (should-error (ecc-test--bt-run #'ecc-bluetooth-set-discovery t nil)
                  :type 'ecc-error)
    (ecc-test--bt-run #'ecc-bluetooth-set-powered t nil)
    (let ((ecc-bluetooth-discovery-timeout 0.05))
      (ecc-test--bt-run #'ecc-bluetooth-set-discovery 'toggle nil)
      (should (ecc-bluetooth-adapter-discovering (ecc-bluetooth-default-adapter)))
      (should (string-match-p "scanning" (ecc-bluetooth-status)))
      ;; The scan stops by itself after the timeout.
      (ecc-test--wait (lambda () (not (plist-get ecc-test--bt :discovering))))
      (should (equal (car ecc-test--log) '(scan "/hci0" nil))))))

(ert-deftest ecc-test-bluez-decode ()
  (let* ((objs '(("/org/bluez/hci0"
                  (("org.bluez.Adapter1"
                    (("Address" ("C4:BD:E5:72:85:11")) ("Name" ("host"))
                     ("Alias" ("My PC")) ("Powered" (t)) ("Discovering" (nil))))))
                 ("/org/bluez/hci0/dev_D2"
                  (("org.bluez.Device1"
                    (("Address" ("D2:2D:21:49:AB:C6")) ("Name" ("HHKB"))
                     ("Alias" ("HHKB")) ("Icon" ("input-keyboard")) ("Paired" (t))
                     ("Trusted" (t)) ("Blocked" (nil)) ("Connected" (t))
                     ("Adapter" ("/org/bluez/hci0"))))
                   ("org.bluez.Battery1" (("Percentage" (100))))))
                 ("/org/bluez/hci0/dev_44"
                  (("org.bluez.Device1"
                    (("Address" ("44:44:44:44:44:44")) ("Alias" ("44-44-44-44-44-44"))
                     ("Paired" (nil)) ("Connected" (nil)) ("RSSI" (-70))
                     ("Adapter" ("/org/bluez/hci0"))))))))
         (decoded (ecc-bluez-decode-objects objs))
         (a (car (car decoded)))
         (kbd (nth 0 (cdr decoded)))
         (anon (nth 1 (cdr decoded))))
    (should (equal (ecc-bluetooth-adapter-name a) "My PC"))
    (should (ecc-bluetooth-adapter-powered a))
    (should (equal (ecc-bluetooth-device-name kbd) "HHKB"))
    (should (equal (ecc-bluetooth-device-battery kbd) 100))
    (should (ecc-bluetooth-device-connected kbd))
    (should (equal (ecc-bluetooth-device-adapter kbd) "/org/bluez/hci0"))
    ;; An alias derived from the address is not a name.
    (should-not (ecc-bluetooth-device-name anon))
    (should (equal (ecc-bluetooth-device-rssi anon) -70))))

(ert-deftest ecc-test-bluez-change-filter ()
  (should (ecc-bluez--interesting-change-p "org.bluez.Device1" '(("Connected" (t)))))
  (should-not (ecc-bluez--interesting-change-p "org.bluez.Device1" '(("RSSI" (-60)))))
  (should-not (ecc-bluez--interesting-change-p "org.bluez.MediaTransport1"
                                               '(("Volume" (10))))))

(ert-deftest ecc-test-dbus-error-routing ()
  "Errors of asynchronous calls reach the callback of that call only."
  (let ((ecc-dbus--pending (make-hash-table :test #'equal))
        got)
    (puthash '(:serial :system 7) (lambda (r) (push r got)) ecc-dbus--pending)
    (cl-letf (((symbol-function 'dbus-event-bus-name) (lambda (_) :system))
              ((symbol-function 'dbus-event-serial-number) #'identity))
      (ecc-dbus--on-error 8 '(dbus-error "org.bluez.Error.Failed" "other call"))
      (should-not got)
      (ecc-dbus--on-error 7 '(dbus-error "org.bluez.Error.Failed" "Page Timeout")))
    (should (= 1 (length got)))
    (should (equal (ecc-result-message (car got)) "Failed: Page Timeout"))
    (should (= 0 (hash-table-count ecc-dbus--pending)))
    (should (eq (ecc-result-status
                 (ecc-dbus-error-result
                  '(dbus-error "org.freedesktop.DBus.Error.NoReply" "no reply")))
                'timeout))))

;;;; Storage

(require 'ecc-storage)
(require 'ecc-udisks)

(defvar ecc-test--vols nil
  "Mock storage: alist of id -> plist (:drive :encrypted :clear :mounted).")

(defun ecc-test--vol-set (id prop value)
  (let ((cell (assoc id ecc-test--vols)))
    (setcdr cell (plist-put (cdr cell) prop value))))

(defun ecc-test--vols-snapshot ()
  (mapcar (lambda (e)
            (let* ((p (cdr e))
                   (enc (plist-get p :encrypted))
                   (fs (if enc (plist-get p :clear) (car e))))
              (ecc-storage-volume-create
               :id (car e) :device (concat "/dev/" (substring (car e) 1))
               :fs-label (plist-get p :label) :fstype "ext4" :size 1000
               :encrypted enc :filesystem fs
               :mount-points (and (plist-get p :mounted) (list (concat "/run/media/" (car e))))
               :drive (plist-get p :drive) :drive-name "USB Stick"
               :can-power-off t :ejectable nil)))
          ecc-test--vols))

(defun ecc-test--storage-backend ()
  (cl-flet ((op (name fn)
              (lambda (&rest args)
                (let ((cb (car (last args))) (args (butlast args)))
                  (push (cons name args) ecc-test--log)
                  (if (memq name ecc-test--fail)
                      (ecc-test--later cb (ecc-fail 'error "Not authorized"))
                    (ecc-test--later cb (ecc-ok (apply fn args))))))))
    (ecc-backend-create
     :name 'mock :domain 'storage :available-p (lambda () t)
     :operations
     (list :list (lambda (cb) (ecc-test--later cb (ecc-ok (ecc-test--vols-snapshot))))
           :mount (op 'mount (lambda (fs)
                               (let ((id (car (cl-find-if (lambda (e) (equal (plist-get (cdr e) :clear) fs))
                                                          ecc-test--vols))))
                                 (ecc-test--vol-set (or id fs) :mounted t)
                                 (concat "/run/media/" (or id fs)))))
           :unmount (op 'unmount (lambda (fs)
                                   (let ((id (car (cl-find-if (lambda (e) (equal (plist-get (cdr e) :clear) fs))
                                                              ecc-test--vols))))
                                     (ecc-test--vol-set (or id fs) :mounted nil))))
           :unlock (op 'unlock (lambda (id _pass)
                                 (ecc-test--vol-set id :clear (concat id "-clear"))
                                 (concat id "-clear")))
           :lock (op 'lock (lambda (id) (ecc-test--vol-set id :clear nil)))
           :power-off (op 'power-off #'ignore)
           :eject (op 'eject #'ignore)))))

(defmacro ecc-test-with-storage (&rest body)
  "Run BODY with a mock storage backend."
  (declare (indent 0))
  `(let ((ecc--backends nil)
         (ecc--selected-backends nil)
         (ecc--queues (make-hash-table :test #'equal))
         (ecc--generations (make-hash-table :test #'equal))
         (ecc--state (make-hash-table :test #'equal))
         (ecc-state-changed-functions nil)
         (ecc-storage-backend nil)
         (ecc-storage-lock-after-unmount t)
         (ecc-storage-read-passphrase-function (lambda (_) "secret"))
         (ecc-test--log nil)
         (ecc-test--fail nil)
         (ecc-test--vols (list (list "/sdc1" :drive "/usb" :label "STICK")
                               (list "/sdc2" :drive "/usb" :mounted t)
                               (list "/sdd1" :drive "/usb2" :encrypted t))))
     (ecc-register-backend (ecc-test--storage-backend))
     ,@body))

(defun ecc-test--log-ops () (mapcar #'car (reverse ecc-test--log)))

(ert-deftest ecc-test-storage-mount-plain ()
  (ecc-test-with-storage
    (should (equal (ecc-await (lambda (cb) (ecc-storage-mount "/sdc1" cb)))
                   "/run/media//sdc1"))
    (should (equal ecc-test--log '((mount "/sdc1"))))
    (should (ecc-storage-volume-mounted-p (ecc-storage-find "/sdc1")))
    (should (equal (ecc-storage-status) "3 volumes, 2 mounted"))
    ;; Already mounted: no backend call, the mount point is returned.
    (setq ecc-test--log nil)
    (ecc-await (lambda (cb) (ecc-storage-mount "/sdc1" cb)))
    (should-not ecc-test--log)))

(ert-deftest ecc-test-storage-encrypted-unlock-mount-unmount-lock ()
  (ecc-test-with-storage
    (ecc-await (lambda (cb) (ecc-storage-mount "/sdd1" cb)))
    (should (equal (reverse ecc-test--log)
                   '((unlock "/sdd1" "secret") (mount "/sdd1-clear"))))
    (should (equal (ecc-storage-volume-state (ecc-storage-find "/sdd1")) "Mounted"))
    (setq ecc-test--log nil)
    (ecc-await (lambda (cb) (ecc-storage-unmount "/sdd1" cb)))
    (should (equal (reverse ecc-test--log)
                   '((unmount "/sdd1-clear") (lock "/sdd1"))))
    (should (ecc-storage-volume-locked-p (ecc-storage-find "/sdd1")))))

(ert-deftest ecc-test-storage-no-filesystem-not-mounted ()
  (ecc-test-with-storage
    (push (list "/sdc3" :drive "/usb" :encrypted nil :raw t) ecc-test--vols)
    (cl-letf* ((orig (symbol-function 'ecc-test--vols-snapshot))
               ((symbol-function 'ecc-test--vols-snapshot)
                (lambda ()
                  (mapcar (lambda (v)
                            (when (plist-get (cdr (assoc (ecc-storage-volume-id v)
                                                         ecc-test--vols))
                                             :raw)
                              (setf (ecc-storage-volume-filesystem v) nil))
                            v)
                          (funcall orig)))))
      (should-error (ecc-await (lambda (cb) (ecc-storage-mount "/sdc3" cb)))
                    :type 'ecc-error)
      (should-not ecc-test--log)
      (should (string-match-p "no recognizable filesystem"
                              (ecc-state-get 'storage 'error))))))

(ert-deftest ecc-test-storage-passphrase-canceled ()
  (ecc-test-with-storage
    (let ((ecc-storage-read-passphrase-function #'ignore))
      (should-error (ecc-await (lambda (cb) (ecc-storage-mount "/sdd1" cb)))
                    :type 'ecc-error)
      (should-not ecc-test--log)
      (should (string-match-p "canceled" (ecc-state-get 'storage 'error))))))

(ert-deftest ecc-test-storage-remove-drive-unmounts-siblings ()
  (ecc-test-with-storage
    (ecc-await (lambda (cb) (ecc-storage-mount "/sdc1" cb)))
    (setq ecc-test--log nil)
    (should (equal (ecc-result-target
                    (let (res)
                      (ecc-storage-remove-drive "/sdc1" (lambda (r) (setq res r)))
                      (ecc-test--wait (lambda () res))
                      res))
                   "USB Stick"))
    (should (equal (reverse ecc-test--log)
                   '((unmount "/sdc1") (unmount "/sdc2") (power-off "/usb"))))))

(ert-deftest ecc-test-storage-failure-stops-and-reports ()
  (ecc-test-with-storage
    (setq ecc-test--fail '(unmount))
    (should-error (ecc-await (lambda (cb) (ecc-storage-remove-drive "/sdc2" cb)))
                  :type 'ecc-error)
    ;; The drive is not powered off while a volume stays mounted.
    (should-not (memq 'power-off (ecc-test--log-ops)))
    (should (string-match-p "Not authorized" (ecc-state-get 'storage 'error)))))

(ert-deftest ecc-test-storage-unavailable-reason ()
  (let ((ecc--backends nil) (ecc--selected-backends nil) (ecc-storage-backend nil))
    (ecc-register-backend
     (ecc-backend-create :name 'udisks2 :domain 'storage :available-p #'ignore
                         :operations (list :unavailable-reason
                                           (lambda () "udisks2.service is not running"))))
    (should (equal (ecc-backend-unavailable-reason 'storage)
                   "storage is not available (udisks2: udisks2.service is not running)"))
    (should (string-match-p "not running" (ecc-storage-status)))))

(ert-deftest ecc-test-udisks-decode ()
  (cl-flet ((b (s) (append (encode-coding-string s 'utf-8) '(0))))
    (let* ((objs
            `(("/d/usb" (("org.freedesktop.UDisks2.Drive"
                          (("Vendor" ("SanDisk")) ("Model" ("Ultra"))
                           ("CanPowerOff" (t)) ("Ejectable" (nil))))))
              ("/d/sata" (("org.freedesktop.UDisks2.Drive" (("Model" ("HDD"))))))
              ("/b/sdc1" (("org.freedesktop.UDisks2.Block"
                           (("PreferredDevice" (,(b "/dev/sdc1"))) ("IdUsage" ("filesystem"))
                            ("IdType" ("vfat")) ("IdLabel" ("ＵＳＢ")) ("Size" (1000))
                            ("Drive" ("/d/usb")) ("HintSystem" (nil)) ("HintIgnore" (nil))
                            ("CryptoBackingDevice" ("/"))))
                          ("org.freedesktop.UDisks2.Filesystem"
                           (("MountPoints" ((,(b "/run/media/u/ＵＳＢ"))))))))
              ("/b/sdb1" (("org.freedesktop.UDisks2.Block"
                           (("PreferredDevice" (,(b "/dev/sdb1"))) ("IdUsage" ("filesystem"))
                            ("Drive" ("/d/sata")) ("HintSystem" (t))))
                          ("org.freedesktop.UDisks2.Filesystem" (("MountPoints" (nil))))))
              ("/b/sdc2" (("org.freedesktop.UDisks2.Block"
                           (("PreferredDevice" (,(b "/dev/sdc2"))) ("IdUsage" ("crypto"))
                            ("IdType" ("crypto_LUKS")) ("Drive" ("/d/usb"))
                            ("HintSystem" (nil)) ("CryptoBackingDevice" ("/"))))
                          ("org.freedesktop.UDisks2.Encrypted"
                           (("CleartextDevice" ("/b/dm0"))))))
              ("/b/dm0" (("org.freedesktop.UDisks2.Block"
                          (("PreferredDevice" (,(b "/dev/dm-0"))) ("IdUsage" ("filesystem"))
                           ("IdType" ("ext4")) ("IdLabel" ("secret")) ("Drive" ("/"))
                           ("CryptoBackingDevice" ("/b/sdc2"))))
                         ("org.freedesktop.UDisks2.Filesystem" (("MountPoints" (nil))))))
              ("/b/sdc3" (("org.freedesktop.UDisks2.Block"
                           (("PreferredDevice" (,(b "/dev/sdc3"))) ("IdUsage" (""))
                            ("IdType" ("")) ("Size" (5000)) ("Drive" ("/d/usb"))
                            ("HintSystem" (nil)) ("CryptoBackingDevice" ("/"))))
                          ("org.freedesktop.UDisks2.Partition" (("IsContainer" (nil))))))
              ("/b/sdc4" (("org.freedesktop.UDisks2.Block"
                           (("PreferredDevice" (,(b "/dev/sdc4"))) ("IdUsage" (""))
                            ("Size" (1024)) ("Drive" ("/d/usb"))))
                          ("org.freedesktop.UDisks2.Partition" (("IsContainer" (t))))))
              ("/b/sdc" (("org.freedesktop.UDisks2.Block"
                          (("PreferredDevice" (,(b "/dev/sdc"))) ("IdUsage" (""))
                           ("Size" (60000)) ("Drive" ("/d/usb"))))
                         ("org.freedesktop.UDisks2.PartitionTable" (("Type" ("gpt"))))))
              ("/b/loop0" (("org.freedesktop.UDisks2.Block"
                            (("IdUsage" ("filesystem")) ("Drive" ("/"))))))))
           (vols (ecc-udisks-decode-objects objs))
           (usb (car vols))
           (luks (cadr vols))
           (raw (nth 2 vols)))
      ;; Internal (system) disks, cleartext children, drive-less loops,
      ;; whole disks with a partition table and extended partitions are
      ;; left out; a partition without a filesystem is listed.
      (should (equal (mapcar #'ecc-storage-volume-device vols)
                     '("/dev/sdc1" "/dev/sdc2" "/dev/sdc3")))
      (should (ecc-storage-volume-unusable-p raw))
      (should (equal (ecc-storage-volume-state raw) "No filesystem"))
      (should-not (ecc-storage-volume-unusable-p luks))
      (should (equal (ecc-storage-volume-mount-points usb) '("/run/media/u/ＵＳＢ")))
      (should (equal (ecc-storage-volume-fs-label usb) "ＵＳＢ"))
      (should (equal (ecc-storage-volume-drive-name usb) "SanDisk Ultra"))
      (should (ecc-storage-volume-can-power-off usb))
      (should (ecc-storage-volume-encrypted luks))
      (should (equal (ecc-storage-volume-filesystem luks) "/b/dm0"))
      (should (equal (ecc-storage-volume-fs-label luks) "secret"))
      (should (equal (ecc-storage-volume-state luks) "Not mounted")))))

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
