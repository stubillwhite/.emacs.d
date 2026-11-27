;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'sbw-countdown)

(defvar sbw-countdown-test--now nil)
(defvar sbw-countdown-test--log nil)

(defmacro sbw-countdown-test--with-fixture (&rest body)
  `(let* ( (sbw/countdown--state (list :timer nil :display nil :end-time nil :on-expire nil))
           (sbw/countdown--mode-line-string "")
           (global-mode-string nil)
           (sbw-countdown-test--now (seconds-to-time 1000))
           (sbw-countdown-test--log nil) )
     (cl-letf ( ((symbol-function 'current-time)
                 (lambda () sbw-countdown-test--now))
                ((symbol-function 'run-with-timer)
                 (lambda (&rest args)
                   (let* ( (timer (list :fake-timer (length sbw-countdown-test--log))) )
                     (push (list :timer-start args) sbw-countdown-test--log)
                     timer)))
                ((symbol-function 'cancel-timer)
                 (lambda (timer) (push (list :timer-cancel timer) sbw-countdown-test--log)))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (push (list :message (apply #'format fmt args)) sbw-countdown-test--log)))
                ((symbol-function 'beep)
                 (lambda (&rest _) (push (list :beep) sbw-countdown-test--log)))
                ((symbol-function 'force-mode-line-update) #'ignore) )
       ,@body)))

(defun sbw-countdown-test--advance (seconds)
  (setq sbw-countdown-test--now (time-add sbw-countdown-test--now (seconds-to-time seconds))))

(defun sbw-countdown-test--events (&optional kind)
  (let* ( (events (reverse sbw-countdown-test--log)) )
    (if kind
        (-map #'cadr (-filter (lambda (e) (eq (car e) kind)) events))
      events)))

;; running state

(ert-deftest sbw/countdown-running-given-nothing-started-then-false ()
  (sbw-countdown-test--with-fixture
   (should-not (sbw/countdown-running?))))

(ert-deftest sbw/countdown-running-given-started-then-true-and-given-stopped-then-false ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 90)
   (should (sbw/countdown-running?))
   (sbw/countdown-stop)
   (should-not (sbw/countdown-running?))))

(ert-deftest sbw/countdown-start-and-stop-return-nil-so-they-are-quiet-in-the-minibuffer-and-keymaps ()
  (sbw-countdown-test--with-fixture
   (should (null (sbw/countdown-start 90)))
   (should (null (sbw/countdown-stop)))))

;; remaining time

(ert-deftest sbw/countdown-remaining-given-started-then-counts-down-as-the-clock-advances ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 90)
   (should (equal (sbw/countdown-remaining-as-string) "00:01:30"))
   (sbw-countdown-test--advance 30)
   (should (equal (sbw/countdown-remaining-as-string) "00:01:00"))
   (should (= 60 (time-to-seconds (sbw/countdown-remaining-as-time))))))

(ert-deftest sbw/countdown-remaining-as-string-given-more-than-a-day-then-hours-wrap-at-24 ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start (* 25 3600))
   (should (equal (sbw/countdown-remaining-as-string) "01:00:00"))))

;; mode line

(ert-deftest sbw/countdown-start-then-shows-remaining-time-in-mode-line-immediately ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 90)
   (should (equal sbw/countdown--mode-line-string " [00:01:30]"))
   (should (memq 'sbw/countdown--mode-line-string global-mode-string))))

(ert-deftest sbw/countdown-start-twice-then-mode-line-entry-is-not-duplicated ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 90)
   (sbw/countdown-start 60)
   (should (= 1 (length (-filter (lambda (x) (eq x 'sbw/countdown--mode-line-string)) global-mode-string))))
   (should (equal sbw/countdown--mode-line-string " [00:01:00]"))))

(ert-deftest sbw/countdown-stop-then-removes-mode-line-entry-but-leaves-other-entries ()
  (sbw-countdown-test--with-fixture
   (setq global-mode-string (list "other"))
   (sbw/countdown-start 90)
   (sbw/countdown-stop)
   (should (equal global-mode-string (list "other")))))

(ert-deftest sbw/countdown-tick-given-time-left-then-refreshes-mode-line-text ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 90)
   (sbw-countdown-test--advance 10)
   (sbw/countdown--update-timer)
   (should (equal sbw/countdown--mode-line-string " [00:01:20]"))))

;; timer scheduling

(ert-deftest sbw/countdown-start-then-schedules-a-one-second-repeating-tick ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 90)
   (should (equal (sbw-countdown-test--events :timer-start)
                  (list (list 1 1 #'sbw/countdown--update-timer))))))

(ert-deftest sbw/countdown-start-while-running-then-cancels-the-previous-timer-so-ticks-do-not-stack ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 90)
   (let* ( (first-timer (plist-get sbw/countdown--state :timer)) )
     (sbw/countdown-start 60)
     (should (equal (sbw-countdown-test--events :timer-cancel) (list first-timer))))))

(ert-deftest sbw/countdown-stop-then-cancels-the-timer ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 90)
   (let* ( (timer (plist-get sbw/countdown--state :timer)) )
     (sbw/countdown-stop)
     (should (equal (sbw-countdown-test--events :timer-cancel) (list timer))))))

;; messages

(ert-deftest sbw/countdown-start-and-stop-then-announce-themselves ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 90)
   (sbw/countdown-stop)
   (should (equal (sbw-countdown-test--events :message) (list "Timer started" "Timer stopped")))))

;; expiry

(ert-deftest sbw/countdown-tick-exactly-at-end-time-then-has-not-expired-yet ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 10)
   (sbw-countdown-test--advance 10)
   (sbw/countdown--update-timer)
   (should (sbw/countdown-running?))
   (should (equal (sbw/countdown-remaining-as-string) "00:00:00"))))

(ert-deftest sbw/countdown-tick-after-end-time-given-no-callback-then-announces-beeps-and-stops ()
  (sbw-countdown-test--with-fixture
   (sbw/countdown-start 10)
   (sbw-countdown-test--advance 11)
   (sbw/countdown--update-timer)
   (should-not (sbw/countdown-running?))
   (should (equal (sbw-countdown-test--events :message) (list "Timer started" "Timer expired.")))
   (should (= 1 (length (-filter (lambda (e) (eq (car e) :beep)) (sbw-countdown-test--events)))))
   (should (null global-mode-string))))

(ert-deftest sbw/countdown-tick-after-end-time-given-callback-then-calls-it-instead-of-announcing-or-beeping ()
  (sbw-countdown-test--with-fixture
   (let* ( (calls 0) )
     (sbw/countdown-start 10 (lambda () (setq calls (1+ calls))))
     (sbw-countdown-test--advance 11)
     (sbw/countdown--update-timer)
     (should (= calls 1))
     (should (equal (sbw-countdown-test--events :message) (list "Timer started")))
     (should-not (-any? (lambda (e) (eq (car e) :beep)) (sbw-countdown-test--events))))))

(ert-deftest sbw/countdown-expiry-then-state-is-already-cleared-when-callback-runs-so-it-can-start-the-next-timer ()
  (sbw-countdown-test--with-fixture
   (let* ( (running-inside-callback :unset) )
     (sbw/countdown-start 10 (lambda () (setq running-inside-callback (sbw/countdown-running?))))
     (sbw-countdown-test--advance 11)
     (sbw/countdown--update-timer)
     (should (null running-inside-callback)))))

(ert-deftest sbw/countdown-callback-is-forgotten-after-expiry-so-a-later-timer-gets-the-default-behaviour ()
  (sbw-countdown-test--with-fixture
   (let* ( (calls 0) )
     (sbw/countdown-start 10 (lambda () (setq calls (1+ calls))))
     (sbw-countdown-test--advance 11)
     (sbw/countdown--update-timer)
     (sbw/countdown-start 10)
     (sbw-countdown-test--advance 11)
     (sbw/countdown--update-timer)
     (should (= calls 1))
     (should (member "Timer expired." (sbw-countdown-test--events :message))))))

;; toggles

(ert-deftest sbw/summarise-timer-toggle-then-starts-thirty-seconds-and-stops-when-running ()
  (sbw-countdown-test--with-fixture
   (sbw/summarise-timer-toggle)
   (should (equal (sbw/countdown-remaining-as-string) "00:00:30"))
   (sbw/summarise-timer-toggle)
   (should-not (sbw/countdown-running?))))

(ert-deftest sbw/pomodoro-timer-toggle-then-starts-twenty-five-minutes-and-stops-when-running ()
  (sbw-countdown-test--with-fixture
   (sbw/pomodoro-timer-toggle)
   (should (equal (sbw/countdown-remaining-as-string) "00:25:00"))
   (sbw/pomodoro-timer-toggle)
   (should-not (sbw/countdown-running?))))

;; stretch routine

(ert-deftest sbw/stretch-toggle-then-starts-with-a-stretch-phase-of-the-configured-length ()
  (sbw-countdown-test--with-fixture
   (let* ( (sbw/stretch-seconds 6) (sbw/stretch-cycles 12) )
     (sbw/stretch-toggle)
     (should (equal (sbw/countdown-remaining-as-string) "00:00:06"))
     (should (equal (sbw-countdown-test--events :message) (list "Timer started" "Stretch (1/12)"))))))

(ert-deftest sbw/stretch-toggle-while-running-then-stops-the-routine ()
  (sbw-countdown-test--with-fixture
   (sbw/stretch-toggle)
   (sbw/stretch-toggle)
   (should-not (sbw/countdown-running?))))

(ert-deftest sbw/stretch-routine-then-alternates-stretch-and-relax-for-each-cycle-and-finishes-with-a-beep ()
  (sbw-countdown-test--with-fixture
   (let* ( (sbw/stretch-seconds 6) (sbw/stretch-cycles 2) )
     (sbw/stretch-toggle)
     (dotimes (_ 4)
       (sbw-countdown-test--advance 7)
       (sbw/countdown--update-timer))
     (should (equal (-filter (lambda (m) (not (equal m "Timer started"))) (sbw-countdown-test--events :message))
                    (list "Stretch (1/2)" "Relax (1/2)" "Stretch (2/2)" "Relax (2/2)" "Stretching complete")))
     (should-not (sbw/countdown-running?))
     (should (equal (car (last (sbw-countdown-test--events))) (list :beep))))))

(provide 'sbw-countdown-test)
