;;;; csp-test.lisp --- Tests of CSP channels, cancel gates and work groups

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

(in-package #:lispm-kernel/test)

(deftest csp-mbox-fifo-and-drain ()
  (let ((mb (lispm-kernel/csp:make-mbox :name "test-mbox")))
    (is (lispm-kernel/csp:mbox-empty-p mb))
    (lispm-kernel/csp:mbox-send mb :one)
    (lispm-kernel/csp:mbox-send mb :two)
    (lispm-kernel/csp:mbox-send mb :three)
    (is (= 3 (lispm-kernel/csp:mbox-count mb)))
    (is (eq :one (lispm-kernel/csp:mbox-recv mb :timeout 1)))
    (is (equal '(:two :three) (lispm-kernel/csp:mbox-drain mb)))
    (is (lispm-kernel/csp:mbox-empty-p mb))))

(deftest csp-mbox-nil-and-limited-drain ()
  (let ((mb (lispm-kernel/csp:make-mbox)))
    (is (equal '(nil nil) (multiple-value-list (lispm-kernel/csp:mbox-recv mb :timeout 0))))
    (is (null (lispm-kernel/csp:mbox-send mb nil)))
    (is (eq :one (lispm-kernel/csp:mbox-send mb :one)))
    (is (eq :two (lispm-kernel/csp:mbox-send mb :two)))
    (is (equal '() (lispm-kernel/csp:mbox-drain mb 0)))
    (is (equal '(nil t) (multiple-value-list (lispm-kernel/csp:mbox-try-recv mb))))
    (is (equal '(:one) (lispm-kernel/csp:mbox-drain mb 1)))
    (is (= 1 (lispm-kernel/csp:mbox-count mb)))
    (is (equal '(:two t) (multiple-value-list (lispm-kernel/csp:mbox-recv mb :timeout 0))))
    (is (lispm-kernel/csp:mbox-empty-p mb))))

(deftest csp-mbox-wakes-parked-receivers ()
  (let* ((mb (lispm-kernel/csp:make-mbox))
         (receivers (loop repeat 4
                          collect (sb-thread:make-thread
                                   (lambda ()
                                     (multiple-value-list
                                      (lispm-kernel/csp:mbox-recv mb :timeout 3)))))))
    ;; Native builds publish one flag per blocked receiver. Wait for all of
    ;; them before sending; this covers the register/recheck/park boundary
    ;; without assuming that a fixed sleep puts a thread there.
    (when (lispm-kernel/csp::mbox-native-p mb)
      (is (sb-ext:wait-for (= 4 (length (lispm-kernel/csp::mbox-waiters mb))) :timeout 2)))
    (dotimes (i 4) (lispm-kernel/csp:mbox-send mb i))
    (let ((received (mapcar (lambda (thread)
                              (sb-thread:join-thread thread :timeout 4 :default :timeout))
                            receivers)))
      (is (every (lambda (result) (and (consp result) (second result))) received))
      (when (every #'consp received)
        (is (equal '(0 1 2 3) (sort (mapcar #'first received) #'<)))))
    (is (null (lispm-kernel/csp::mbox-waiters mb)))
    (is (lispm-kernel/csp:mbox-empty-p mb))))

(deftest csp-mbox-timeout-unregisters-waiter ()
  (let* ((mb (lispm-kernel/csp:make-mbox))
         (receiver (sb-thread:make-thread
                    (lambda ()
                      (multiple-value-list (lispm-kernel/csp:mbox-recv mb :timeout 0.03))))))
    (is (equal '(nil nil) (sb-thread:join-thread receiver :timeout 2 :default :timeout)))
    (is (null (lispm-kernel/csp::mbox-waiters mb)))
    (signals sb-sys:deadline-timeout
      (sb-sys:with-deadline (:seconds 0.03)
        (lispm-kernel/csp:mbox-recv mb)))
    (is (null (lispm-kernel/csp::mbox-waiters mb)))
    (lispm-kernel/csp:mbox-send mb :after-timeout)
    (is (eq :after-timeout (lispm-kernel/csp:mbox-recv mb :timeout 0)))))

(deftest csp-mbox-wake-before-park-is-sticky ()
  (let ((mb (lispm-kernel/csp:make-mbox)))
    (when (lispm-kernel/csp::mbox-native-p mb)
      (let ((waiter (make-array 1 :element-type '(unsigned-byte 32) :initial-element 0)))
        (lispm-kernel/csp::add-mbox-waiter mb waiter)
        (unwind-protect
             (progn
               (lispm-kernel/csp:mbox-send mb :early)
               ;; The wake syscall has already returned. Compare-and-park
               ;; must still refuse to sleep on an already marked latch.
               (is (= 1 (aref waiter 0)))
               (sb-sys:with-pinned-objects (waiter)
                 (let ((word (sb-sys:vector-sap waiter)))
                   ;; Linux reports a comparison failure (-1); Darwin can
                   ;; report immediate success (0). A timed-out park (1)
                   ;; is wrong when the expected word does not match.
                   (is (member (lispm-kernel/csp::%mbox-futex-wait word 0 0 100000)
                               '(-1 0)))
                   ;; With a matching word and no waker, this same ABI
                   ;; must report timeout rather than silently skipping.
                   (is (= 1 (lispm-kernel/csp::%mbox-futex-wait word 1 0 10000)))))
               (is (eq :early (lispm-kernel/csp:mbox-recv mb :timeout 0))))
          (lispm-kernel/csp::remove-mbox-waiter mb waiter))))))

(deftest csp-mbox-portable-receive-fallback ()
  (let* ((mb (lispm-kernel/csp::%make-mbox (sb-concurrency:make-queue) nil))
         (receiver (sb-thread:make-thread
                    (lambda ()
                      (multiple-value-list (lispm-kernel/csp:mbox-recv mb :timeout 2))))))
    (lispm-kernel/csp:mbox-send mb nil)
    (is (equal '(nil t) (sb-thread:join-thread receiver :timeout 3 :default :timeout)))
    (is (equal '(nil nil) (multiple-value-list (lispm-kernel/csp:mbox-recv mb :timeout 0.005))))
    (signals sb-sys:deadline-timeout
      (sb-sys:with-deadline (:seconds 0.02)
        (lispm-kernel/csp:mbox-recv mb)))
    (is (null (lispm-kernel/csp::mbox-waiters mb)))
    (is (lispm-kernel/csp:mbox-empty-p mb))))

(deftest csp-mbox-parked-waiters-survive-gc-and-interrupt ()
  (let ((mb (lispm-kernel/csp:make-mbox)))
    (when (lispm-kernel/csp::mbox-native-p mb)
      (let* ((interrupted (lispm-kernel/csp:make-mbox))
             (receive (lambda () (lispm-kernel/csp:mbox-recv mb :timeout 5)))
             (first (sb-thread:make-thread receive))
             (second (sb-thread:make-thread receive)))
        (is (sb-ext:wait-for (= 2 (length (lispm-kernel/csp::mbox-waiters mb))) :timeout 2))
        (sb-ext:gc :full t)
        (sb-thread:interrupt-thread
         first (lambda () (lispm-kernel/csp:mbox-send interrupted :resumed)))
        (is (eq :resumed (lispm-kernel/csp:mbox-recv interrupted :timeout 2)))
        (lispm-kernel/csp:mbox-send mb :one)
        (lispm-kernel/csp:mbox-send mb :two)
        (let ((values (mapcar (lambda (th)
                               (sb-thread:join-thread th :timeout 6 :default :timeout))
                             (list first second))))
          (is (or (equal '(:one :two) values) (equal '(:two :one) values))))
        (is (null (lispm-kernel/csp::mbox-waiters mb)))))))

(deftest csp-mbox-mpmc-no-loss-or-duplicates ()
  (let* ((mb (lispm-kernel/csp:make-mbox))
         (per-sender 1500)
         (senders 5)
         (receivers 4)
         (consumers
           (loop repeat receivers
                 collect
                 (sb-thread:make-thread
                  (lambda ()
                    (loop with seen = nil
                          do (multiple-value-bind (item present-p)
                                 (lispm-kernel/csp:mbox-recv mb :timeout 5)
                               (cond ((not present-p) (return :timeout))
                                     ((eq item :end) (return seen))
                                     (t (push item seen)))))))))
         (producers
           (loop for id below senders
                 collect
                 (let ((first (* id per-sender)))
                   (sb-thread:make-thread
                    (lambda ()
                      (dotimes (i per-sender)
                        (lispm-kernel/csp:mbox-send mb (+ first i)))
                      :done))))))
    (dolist (thread producers)
      (is (eq :done (sb-thread:join-thread thread :timeout 5 :default :timeout))))
    (dotimes (i receivers) (lispm-kernel/csp:mbox-send mb :end))
    (let ((batches (mapcar (lambda (thread)
                            (sb-thread:join-thread thread :timeout 6 :default :timeout))
                          consumers)))
      (is (every #'listp batches))
      (when (every #'listp batches)
        (is (equal (loop for i below (* senders per-sender) collect i)
                   (sort (apply #'append batches) #'<)))))
    (is (= 0 (lispm-kernel/csp:mbox-count mb)))
    (is (null (lispm-kernel/csp::mbox-waiters mb)))))

(deftest csp-cancel-token-hooks-and-immediate-wake ()
  (let ((token (lispm-kernel/csp:make-cancel-token :name "test-cancel"))
        (fired '()))
    (is (not (lispm-kernel/csp:cancelled-p token)))
    (is (not (lispm-kernel/csp:await-cancel token :timeout 0.005)))
    (is (lispm-kernel/csp:register-cancel-hook token (lambda () (push :a fired))))
    (is (lispm-kernel/csp:register-cancel-hook token (lambda () (push :b fired))))
    (is (lispm-kernel/csp:cancel! token))
    ;; Idempotent second cancel does not re-fire hooks.
    (is (not (lispm-kernel/csp:cancel! token)))
    (is (lispm-kernel/csp:cancelled-p token))
    (is (lispm-kernel/csp:await-cancel token :timeout 0))
    (is (equal '(:b :a) fired))
    ;; Registering on an already-cancelled token fires immediately.
    (is (not (lispm-kernel/csp:register-cancel-hook token (lambda () (push :late fired)))))
    (is (equal '(:late :b :a) fired))))

(deftest csp-credit-sink-targeted-cancel-under-backpressure ()
  (let ((sink (lispm-kernel/csp:make-credit-sink :limit 10))
        (tok-cancelled (lispm-kernel/csp:make-cancel-token :name "c1"))
        (tok-live (lispm-kernel/csp:make-cancel-token :name "c2"))
        (outcomes (lispm-kernel/csp:make-mbox :name "outcomes")))
    ;; First chunk fills the 10-byte budget.
    (is (lispm-kernel/csp:credit-sink-put-chunk sink "0123456789" :token tok-live :limit 10))
    (is (= 10 (lispm-kernel/csp:credit-sink-waiting sink)))
    ;; Two senders now block on credit; cancelling only tok-cancelled wakes it immediately
    ;; while tok-live remains waiting until credit is drained.
    (let ((t1 (sb-thread:make-thread
               (lambda ()
                 (lispm-kernel/csp:mbox-send
                  outcomes
                  (cons :t1 (lispm-kernel/csp:credit-sink-put-chunk
                             sink "blocked-1" :token tok-cancelled :limit 10))))))
          (t2 (sb-thread:make-thread
               (lambda ()
                 (lispm-kernel/csp:mbox-send
                  outcomes
                  (cons :t2 (lispm-kernel/csp:credit-sink-put-chunk
                             sink "blocked-2" :token tok-live :limit 10)))))))
      (sleep 0.02)
      (lispm-kernel/csp:cancel! tok-cancelled)
      (is (equal '(:t1 . nil) (lispm-kernel/csp:mbox-recv outcomes :timeout 1)))
      ;; Control messages bypass backpressure even while t2 waits.
      (is (lispm-kernel/csp:credit-sink-put-control sink "(done 1 cancelled nil)"))
      (is (equal '("0123456789" "(done 1 cancelled nil)")
                 (lispm-kernel/csp:credit-sink-take sink)))
      ;; Draining freed room for t2.
      (is (equal '(:t2 . t) (lispm-kernel/csp:mbox-recv outcomes :timeout 1)))
      (is (equal '("blocked-2") (lispm-kernel/csp:credit-sink-take sink)))
      (lispm-kernel/csp:credit-sink-close sink)
      (is (null (lispm-kernel/csp:credit-sink-take sink)))
      (sb-thread:join-thread t1 :default nil :timeout 2)
      (sb-thread:join-thread t2 :default nil :timeout 2))))

(deftest csp-work-group-makes-progress-even-when-subworkers-busy ()
  (let ((wg (lispm-kernel/csp:make-work-group :workers 2 :name "test-wg"))
        (blocker (sb-concurrency:make-gate :name "blocker" :open nil)))
    (unwind-protect
         (let ((holder (sb-thread:make-thread
                        (lambda ()
                          (lispm-kernel/csp:work-group-map
                           wg (lambda (x)
                                (sb-concurrency:wait-on-gate blocker :timeout 5)
                                x)
                           '(1 2 3) :threads 3)))))
           (sleep 0.03)
           ;; Both subworkers are occupied on `blocker', yet caller work-helping
           ;; completes a fresh batch immediately without deadlock.
           (let ((started (get-internal-real-time)))
             (is (equal '(10 20 30 40)
                        (lispm-kernel/csp:work-group-map wg (lambda (x) (* x 10))
                                                         '(1 2 3 4) :threads 4)))
             (is (< (- (get-internal-real-time) started) internal-time-units-per-second)))
           (sb-concurrency:open-gate blocker)
           (is (equal '(1 2 3) (sb-thread:join-thread holder :default nil :timeout 2))))
      (sb-concurrency:open-gate blocker)
      (lispm-kernel/csp:stop-work-group wg :timeout 2))))

(deftest csp-cancel-hook-always-observes-cancelled-p ()
  (dotimes (_ 200)
    (let ((token (lispm-kernel/csp:make-cancel-token :name "race-cancel"))
          (saw-unopen nil))
      (let ((canceller (sb-thread:make-thread (lambda () (lispm-kernel/csp:cancel! token))))
            (watcher (sb-thread:make-thread
                      (lambda ()
                        (lispm-kernel/csp:register-cancel-hook
                         token
                         (lambda ()
                           (unless (lispm-kernel/csp:cancelled-p token)
                             (setf saw-unopen t))))))))
        (sb-thread:join-thread canceller :default nil :timeout 2)
        (sb-thread:join-thread watcher :default nil :timeout 2)
        (is (not saw-unopen))
        (is (lispm-kernel/csp:cancelled-p token))))))

(deftest csp-credit-sink-single-hook-and-closed-control ()
  (let ((sink (lispm-kernel/csp:make-credit-sink :limit 4))
        (token (lispm-kernel/csp:make-cancel-token :name "backpressure-hooks")))
    (is (lispm-kernel/csp:credit-sink-put-chunk sink "0123" :token token :limit 4))
    (let ((sender (sb-thread:make-thread
                   (lambda ()
                     (lispm-kernel/csp:credit-sink-put-chunk sink "blocked" :token token :limit 4)))))
      ;; Span multiple 50ms wait iterations to verify hooks do not accumulate.
      (sleep 0.16)
      (is (<= (length (lispm-kernel/csp::cancel-token-hooks token)) 1))
      (lispm-kernel/csp:cancel! token)
      (is (null (sb-thread:join-thread sender :default :hung :timeout 2))))
    (lispm-kernel/csp:credit-sink-close sink)
    (is (equal '("0123") (lispm-kernel/csp:credit-sink-take sink)))
    (is (not (lispm-kernel/csp:credit-sink-put-control sink "(pong)")))))

(deftest csp-work-group-fast-path-respects-context-and-token ()
  (let ((token (lispm-kernel/csp:make-cancel-token :name "fast-path"))
        (wrapped 0))
    (is (equal '(2)
               (lispm-kernel/csp:work-group-map
                nil #'1+ '(1) :threads 1 :token token
                :context (lambda (thunk) (incf wrapped) (funcall thunk)))))
    (is (= 1 wrapped))
    (lispm-kernel/csp:cancel! token)
    (is (equal '(nil nil)
               (lispm-kernel/csp:work-group-map
                nil (lambda (_) (declare (ignore _)) (error "must not run"))
                '(1 2) :threads 1 :token token)))))

(deftest csp-credit-sink-try-put-and-stream-credit-isolation ()
  (let* ((sink (lispm-kernel/csp:make-credit-sink :limit 30))
         (sc1 (lispm-kernel/csp:make-stream-credit :limit 10))
         (sc2 (lispm-kernel/csp:make-stream-credit :limit 10))
         (sc3 (lispm-kernel/csp:make-stream-credit :limit 100))
         (cancel-tok (lispm-kernel/csp:make-cancel-token :name "try-cancel"))
         (woken (lispm-kernel/csp:make-mbox :name "room-hook")))
    (lispm-kernel/csp:credit-sink-register-room-hook
     sink (lambda () (lispm-kernel/csp:mbox-send woken :woke)))
    ;; Stream 1 fills its 10-byte limit; extra chunks return :full immediately.
    (is (eq :sent (lispm-kernel/csp:credit-sink-try-put-chunk sink "12345" :stream-credit sc1)))
    (is (eq :sent (lispm-kernel/csp:credit-sink-try-put-chunk sink "67890" :stream-credit sc1)))
    (is (= 10 (lispm-kernel/csp:stream-credit-waiting sc1)))
    (is (eq :full (lispm-kernel/csp:credit-sink-try-put-chunk sink "x" :stream-credit sc1)))
    (is (= 10 (lispm-kernel/csp:stream-credit-waiting sc1)))
    ;; Sibling stream 2 remains unblocked while stream 1 is saturated.
    (is (eq :sent (lispm-kernel/csp:credit-sink-try-put-chunk sink "alpha" :stream-credit sc2)))
    (is (= 5 (lispm-kernel/csp:stream-credit-waiting sc2)))
    ;; Global limit exhaustion rolls back per-stream credit cleanly.
    (is (eq :sent (lispm-kernel/csp:credit-sink-try-put-chunk sink "0123456789abcde" :stream-credit sc3)))
    (is (= 30 (lispm-kernel/csp:credit-sink-waiting sink)))
    (is (eq :full (lispm-kernel/csp:credit-sink-try-put-chunk sink "z" :stream-credit sc3)))
    (is (= 15 (lispm-kernel/csp:stream-credit-waiting sc3)))
    ;; Cancelled token rejects without consuming credit.
    (lispm-kernel/csp:cancel! cancel-tok)
    (is (eq :cancelled (lispm-kernel/csp:credit-sink-try-put-chunk sink "skip" :token cancel-tok :stream-credit sc3)))
    (is (= 15 (lispm-kernel/csp:stream-credit-waiting sc3)))
    ;; Taking messages frees both global and per-stream credits and fires room hooks.
    (is (equal '("12345" "67890" "alpha" "0123456789abcde")
               (lispm-kernel/csp:credit-sink-take sink)))
    (is (= 0 (lispm-kernel/csp:credit-sink-waiting sink)))
    (is (= 0 (lispm-kernel/csp:stream-credit-waiting sc1)))
    (is (= 0 (lispm-kernel/csp:stream-credit-waiting sc2)))
    (is (= 0 (lispm-kernel/csp:stream-credit-waiting sc3)))
    (is (eq :woke (lispm-kernel/csp:mbox-recv woken :timeout 1)))
    ;; Closed sink rejects without queueing.
    (lispm-kernel/csp:credit-sink-close sink)
    (is (eq :closed (lispm-kernel/csp:credit-sink-try-put-chunk sink "after" :stream-credit sc1)))
    (is (null (lispm-kernel/csp:credit-sink-take sink)))))

(deftest csp-cancel-token-unregister-hook ()
  (let* ((token (lispm-kernel/csp:make-cancel-token :name "unregister-cancel"))
         (fired '())
         (h1 (lambda () (push :h1 fired)))
         (h2 (lambda () (push :h2 fired))))
    (is (lispm-kernel/csp:register-cancel-hook token h1))
    (is (lispm-kernel/csp:register-cancel-hook token h2))
    (is (lispm-kernel/csp:unregister-cancel-hook token h1))
    ;; Idempotent second unregister returns nil.
    (is (not (lispm-kernel/csp:unregister-cancel-hook token h1)))
    (is (lispm-kernel/csp:cancel! token))
    (is (equal '(:h2) fired))
    ;; Unregistering after cancellation is a harmless no-op returning nil.
    (is (not (lispm-kernel/csp:unregister-cancel-hook token h2)))))

(deftest csp-credit-sink-repeated-backpressure-unregisters-cancel-hooks ()
  (let ((sink (lispm-kernel/csp:make-credit-sink :limit 4))
        (token (lispm-kernel/csp:make-cancel-token :name "repeated-bp")))
    (dotimes (i 25)
      ;; Fill the 4-byte budget so the next put-chunk must block and register a cancel hook.
      (is (lispm-kernel/csp:credit-sink-put-chunk sink "0123" :token token :limit 4))
      (let ((sender (sb-thread:make-thread
                     (lambda ()
                       (lispm-kernel/csp:credit-sink-put-chunk
                        sink (format nil "m~3,'0D" i) :token token :limit 4)))))
        ;; Wait until the blocked sender has installed its temporary cancel hook.
        (is (sb-ext:wait-for (= 1 (length (lispm-kernel/csp::cancel-token-hooks token)))
                             :timeout 2))
        ;; Drain the first chunk to free credit and unblock the sender.
        (is (equal '("0123") (lispm-kernel/csp:credit-sink-take sink)))
        (is (eq t (sb-thread:join-thread sender :default :hung :timeout 2)))
        ;; Drain the unblocked chunk so the next cycle starts empty.
        (is (equal (list (format nil "m~3,'0D" i)) (lispm-kernel/csp:credit-sink-take sink)))
        ;; Temporary cancel hook must be unregistered after every cycle.
        (is (null (lispm-kernel/csp::cancel-token-hooks token)))))
    ;; Non-local exit via deadline while blocked must also clean up the hook.
    (is (lispm-kernel/csp:credit-sink-put-chunk sink "0123" :token token :limit 4))
    (signals sb-sys:deadline-timeout
      (sb-sys:with-deadline (:seconds 0.03)
        (lispm-kernel/csp:credit-sink-put-chunk sink "deadline" :token token :limit 4)))
    (is (null (lispm-kernel/csp::cancel-token-hooks token)))
    (is (equal '("0123") (lispm-kernel/csp:credit-sink-take sink)))
    (lispm-kernel/csp:credit-sink-close sink)
    (is (null (lispm-kernel/csp:credit-sink-take sink)))))

(deftest csp-credit-sink-concurrent-close-releases-credit ()
  ;; Blocked sender wakes on close, returns nil, and leaves waiting credit at 0 after drain.
  (let ((sink (lispm-kernel/csp:make-credit-sink :limit 4))
        (token (lispm-kernel/csp:make-cancel-token :name "close-wait")))
    (is (lispm-kernel/csp:credit-sink-put-chunk sink "0123" :token token :limit 4))
    (let ((sender (sb-thread:make-thread
                   (lambda ()
                     (lispm-kernel/csp:credit-sink-put-chunk sink "wait" :token token :limit 4)))))
      (is (sb-ext:wait-for (= 1 (length (lispm-kernel/csp::cancel-token-hooks token)))
                           :timeout 2))
      (lispm-kernel/csp:credit-sink-close sink)
      (is (null (sb-thread:join-thread sender :default :hung :timeout 2)))
      (is (null (lispm-kernel/csp::cancel-token-hooks token))))
    (is (equal '("0123") (lispm-kernel/csp:credit-sink-take sink)))
    (is (null (lispm-kernel/csp:credit-sink-take sink)))
    (is (= 0 (lispm-kernel/csp:credit-sink-waiting sink))))
  ;; Stress the try-acquire-credit / credit-sink-close race directly.
  (dotimes (_ 200)
    (let ((sink (lispm-kernel/csp:make-credit-sink :limit 16)))
      (let ((producer (sb-thread:make-thread
                       (lambda ()
                         (lispm-kernel/csp:credit-sink-put-chunk sink "01234567" :limit 16))))
            (closer (sb-thread:make-thread
                     (lambda ()
                       (lispm-kernel/csp:credit-sink-close sink)))))
        (is (not (eq :hung (sb-thread:join-thread producer :default :hung :timeout 2))))
        (is (not (eq :hung (sb-thread:join-thread closer :default :hung :timeout 2)))))
      (loop while (lispm-kernel/csp:credit-sink-take sink))
      (is (= 0 (lispm-kernel/csp:credit-sink-waiting sink))))))

(deftest csp-credit-sink-unregister-room-hook ()
  (let* ((sink (lispm-kernel/csp:make-credit-sink :limit 10))
         (fired '())
         (h1 (lambda () (push :h1 fired)))
         (h2 (lambda () (push :h2 fired))))
    (is (lispm-kernel/csp:credit-sink-register-room-hook sink h1))
    (is (lispm-kernel/csp:credit-sink-register-room-hook sink h2))
    (is (lispm-kernel/csp:credit-sink-unregister-room-hook sink h1))
    (is (not (lispm-kernel/csp:credit-sink-unregister-room-hook sink h1)))
    (is (eq :sent (lispm-kernel/csp:credit-sink-try-put-chunk sink "12345")))
    (is (equal '("12345") (lispm-kernel/csp:credit-sink-take sink)))
    (is (equal '(:h2) fired))
    (is (lispm-kernel/csp:credit-sink-unregister-room-hook sink h2))
    (is (null (lispm-kernel/csp::credit-sink-room-hooks sink)))
    (lispm-kernel/csp:credit-sink-close sink)
    (is (null (lispm-kernel/csp:credit-sink-take sink)))))

(deftest csp-mbox-single-send-wakes-single-waiter ()
  (let ((mb (lispm-kernel/csp:make-mbox :name "single-wake")))
    (when (lispm-kernel/csp::mbox-native-p mb)
      ;; 1. Verify each mbox-send marks at most one unmarked waiter (no thundering herd).
      (let ((waiters (loop repeat 4
                           collect (make-array 1 :element-type '(unsigned-byte 32)
                                                 :initial-element 0))))
        (unwind-protect
             (progn
               (dolist (w waiters)
                 (lispm-kernel/csp::add-mbox-waiter mb w))
               (lispm-kernel/csp:mbox-send mb :m1)
               (is (= 1 (count 1 waiters :key (lambda (w) (aref w 0)))))
               (lispm-kernel/csp:mbox-send mb :m2)
               (is (= 2 (count 1 waiters :key (lambda (w) (aref w 0)))))
               (is (equal '(:m1 :m2) (lispm-kernel/csp:mbox-drain mb))))
          (dolist (w waiters)
            (lispm-kernel/csp::remove-mbox-waiter mb w))))
      ;; 2. Verify parked receivers still drain cleanly when one exits on timeout.
      (let* ((short (sb-thread:make-thread
                     (lambda ()
                       (multiple-value-list (lispm-kernel/csp:mbox-recv mb :timeout 0.15)))))
             (long (sb-thread:make-thread
                    (lambda ()
                      (multiple-value-list (lispm-kernel/csp:mbox-recv mb :timeout 3))))))
        (is (sb-ext:wait-for (= 2 (length (lispm-kernel/csp::mbox-waiters mb))) :timeout 2))
        (is (equal '(nil nil) (sb-thread:join-thread short :timeout 2 :default :timeout)))
        (lispm-kernel/csp:mbox-send mb :after-short-timeout)
        (is (equal '(:after-short-timeout t)
                   (sb-thread:join-thread long :timeout 3 :default :timeout)))
        (is (null (lispm-kernel/csp::mbox-waiters mb)))
        (is (lispm-kernel/csp:mbox-empty-p mb)))
      ;; 3. Verify wakeup relay when the claimed head waiter exits without consuming.
      (let* ((long (sb-thread:make-thread
                    (lambda ()
                      (multiple-value-list (lispm-kernel/csp:mbox-recv mb :timeout 3)))))
             (long-waiter nil)
             (long-still-unmarked nil))
        (is (sb-ext:wait-for (= 1 (length (lispm-kernel/csp::mbox-waiters mb))) :timeout 2))
        (setf long-waiter (first (lispm-kernel/csp::mbox-waiters mb)))
        (let ((aborted (sb-thread:make-thread
                        (lambda ()
                          (catch 'abort-recv
                            (lispm-kernel/csp:mbox-recv mb :timeout 3))))))
          (is (sb-ext:wait-for (= 2 (length (lispm-kernel/csp::mbox-waiters mb))) :timeout 2))
          ;; Interrupt the head waiter: send claims only the head waiter, leaving
          ;; long-waiter unmarked, then throwing aborts without consuming so
          ;; unwind-protect must relay the wakeup to long-waiter.
          (sb-thread:interrupt-thread
           aborted
           (lambda ()
             (lispm-kernel/csp:mbox-send mb :relayed)
             (setf long-still-unmarked (zerop (aref long-waiter 0)))
             (throw 'abort-recv :aborted)))
          (is (eq :aborted (sb-thread:join-thread aborted :timeout 2 :default :timeout)))
          (is long-still-unmarked)
          (is (equal '(:relayed t)
                     (sb-thread:join-thread long :timeout 3 :default :timeout)))
          (is (null (lispm-kernel/csp::mbox-waiters mb)))
          (is (lispm-kernel/csp:mbox-empty-p mb)))))))

