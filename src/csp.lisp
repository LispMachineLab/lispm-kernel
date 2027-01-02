;;;; csp.lisp --- CSP channels, cancel gates, credit sinks and work groups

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

;;; CSP primitives built atop SBCL CAS queues, native mailbox wakeups,
;;; and broadcast gates. Only the mailbox path is addressed by the native
;;; wakeup implementation below; SBCL broadcast gates retain their locks.
;;;
;;;   mbox          multi-producer mailbox channel for fan-in event loops
;;;   cancel-token  broadcast cancellation channel (analogous to Go ctx.Done)
;;;   credit-sink   bounded byte-credit channel with targeted cancel wakeup
;;;   work-group    fixed-size subworker pool with caller work-helping

(in-package #:lispm-kernel/csp)

;;;; Mailboxes (unbounded MPSC/MPMC channels)

;;; SBCL's mailbox wraps its CAS queue in a semaphore whose signal and
;;; receive paths take a mutex. Use the queue directly. A sleeping receive
;;; publishes its own one-word flag before rechecking the queue. A send
;;; enqueues first, then claims and wakes a single unmarked waiter via CAS
;;; (while exiting receivers relay a wakeup if messages remain). The OS
;;; compares the word to zero when parking, so a wake racing that
;;; transition cannot disappear. Separate flags avoid a wrapping
;;; mailbox-wide sequence number and prevent one timed-out receive from
;;; consuming another's wakeup.
;;;
;;; SBCL's own futex ABI maps to futex on Linux and ulock on current macOS.
;;; It is not an external library or a stable SBCL API. On builds that lack
;;; it we retry the lock-free dequeue with a sleep; the send path still
;;; takes no mailbox mutex.

#+(or linux darwin)
(sb-alien:define-alien-routine ("futex_wait" %mbox-futex-wait) sb-alien:int
  (word sb-alien:system-area-pointer) (expected sb-alien:int)
  (seconds sb-alien:long) (microseconds sb-alien:unsigned-long))
#+(or linux darwin)
(sb-alien:define-alien-routine ("futex_wake" %mbox-futex-wake) sb-alien:int
  (word sb-alien:system-area-pointer) (count sb-alien:int))

#-(or linux darwin)
(defun %mbox-futex-wait (word expected seconds microseconds)
  (declare (ignore word expected seconds microseconds))
  -1)

#-(or linux darwin)
(defun %mbox-futex-wake (word count)
  (declare (ignore word count))
  0)

(defun native-mbox-wakeup-p ()
  #+(or linux darwin)
  (and (sb-sys:find-foreign-symbol-address "futex_wait")
       (sb-sys:find-foreign-symbol-address "futex_wake")
       t)
  #-(or linux darwin)
  nil)

(deftype mbox-waiter () '(simple-array (unsigned-byte 32) (1)))

(defstruct (mbox (:constructor %make-mbox (queue native-p)) (:copier nil))
  (queue (sb-concurrency:make-queue) :type sb-concurrency:queue :read-only t)
  (native-p nil :type boolean :read-only t)
  ;; Immutable list snapshots are installed with CAS. A sender may still
  ;; hold an old snapshot after a receiver removes its flag. These are
  ;; ordinary GC-managed arrays and no address is used outside its pin.
  (waiters nil :type list)
  (count 0 :type sb-ext:word))

(declaim (inline mbox-p mbox-try-recv mbox-count mbox-empty-p)
         (ftype (function (&key (:name string)) mbox) make-mbox)
         (ftype (function (mbox t) t) mbox-send)
         (ftype (function (mbox &key (:timeout (or null real))) (values t boolean)) mbox-recv)
         (ftype (function (mbox) (values t boolean)) mbox-try-recv)
         (ftype (function (mbox &optional (or null (integer 0))) list) mbox-drain)
         (ftype (function (mbox) boolean) mbox-empty-p))

(defun make-mbox (&key (name "csp-mbox"))
  "Create an unbounded FIFO CSP mailbox named NAME."
  (%make-mbox (sb-concurrency:make-queue :name name) (native-mbox-wakeup-p)))

(defun mbox-empty-p (mbox)
  "Return true when MBOX holds no published messages."
  (sb-concurrency:queue-empty-p (mbox-queue mbox)))

(defun add-mbox-waiter (mbox waiter)
  (loop for old = (mbox-waiters mbox)
        when (eq old (sb-ext:compare-and-swap (mbox-waiters mbox)
                                               old (cons waiter old)))
          do (return)))

(defun remove-mbox-waiter (mbox waiter)
  (loop for old = (mbox-waiters mbox)
        when (eq old (sb-ext:compare-and-swap (mbox-waiters mbox)
                                               old (remove waiter old :test #'eq :count 1)))
          do (return)))

(defun try-wake-mbox-waiter (waiter)
  "Atomically claim WAITER (0 -> 1) and wake it if this call won the transition.
Return true when WAITER was claimed and woken, nil when already marked."
  (declare (type mbox-waiter waiter))
  (when (zerop (sb-ext:compare-and-swap (aref waiter 0) 0 1))
    (sb-sys:with-pinned-objects (waiter)
      ;; Publish the mark before entering the kernel.
      (sb-thread:barrier (:memory))
      (%mbox-futex-wake (sb-sys:vector-sap waiter) 1))
    t))

(defun wake-one-mbox-waiter (mbox)
  "Wake at most one unmarked waiter currently registered on MBOX."
  (dolist (waiter (mbox-waiters mbox))
    (when (try-wake-mbox-waiter waiter)
      (return t))))

(defun mbox-send (mbox message)
  "Publish MESSAGE to MBOX without a mailbox mutex or waiting for a receiver."
  (sb-sys:without-interrupts
    ;; Count first so a dequeue never decrements an uncounted node. A
    ;; concurrent count can include a producer still publishing its node.
    (sb-ext:atomic-incf (mbox-count mbox))
    (sb-concurrency:enqueue message (mbox-queue mbox))
    (sb-thread:barrier (:memory))
    (wake-one-mbox-waiter mbox))
  message)

(defun mbox-try-recv (mbox)
  "Receive one message from MBOX without blocking; second value tells if found."
  (sb-sys:without-interrupts
    (multiple-value-bind (message present-p) (sb-concurrency:dequeue (mbox-queue mbox))
      (when present-p (sb-ext:atomic-decf (mbox-count mbox)))
      (values message present-p))))

(defun mbox-local-time-left (end)
  (when end
    (max 0 (/ (- end (get-internal-real-time)) internal-time-units-per-second))))

(defun mbox-recv (mbox &key timeout)
  "Receive the oldest message from MBOX, waiting up to TIMEOUT seconds."
  (check-type timeout (or null (real 0)))
  (let ((end (and timeout (+ (get-internal-real-time)
                             (ceiling (* timeout internal-time-units-per-second))))))
    (multiple-value-bind (message present-p) (mbox-try-recv mbox)
      (when present-p (return-from mbox-recv (values message t))))
    (when (and timeout (zerop timeout))
      (return-from mbox-recv (values nil nil)))
    (if (mbox-native-p mbox)
        (let ((waiter (make-array 1 :element-type '(unsigned-byte 32) :initial-element 0)))
          (sb-sys:without-interrupts
            (add-mbox-waiter mbox waiter)
            (unwind-protect
                 (sb-sys:allow-with-interrupts
                   (loop
                     ;; Clear the latch *before* checking for available work:
                     ;; a concurrent sender will either be observed in the
                     ;; queue, or leave a set latch and wake this receive.
                     (setf (aref waiter 0) 0)
                     (sb-thread:barrier (:memory))
                     (multiple-value-bind (message present-p) (mbox-try-recv mbox)
                       (when present-p (return (values message t))))
                     (let ((left (mbox-local-time-left end)))
                       (when (eql left 0) (return (values nil nil)))
                       (multiple-value-bind (seconds microseconds) (sb-impl::decode-timeout left)
                         (sb-sys:with-pinned-objects (waiter)
                           (sb-sys:with-interrupts
                             (%mbox-futex-wait (sb-sys:vector-sap waiter) 0
                                               (or seconds -1) (or microseconds 0))))))))
              (setf (aref waiter 0) 1)
              (remove-mbox-waiter mbox waiter)
              ;; Relay a wakeup if messages remain (for example, when this
              ;; waiter was claimed by a sender but exited on timeout,
              ;; deadline, or interrupt, or a second message arrived).
              (sb-thread:barrier (:memory))
              (unless (mbox-empty-p mbox)
                (wake-one-mbox-waiter mbox)))))
        ;; Old or differently configured SBCL builds may not expose the OS
        ;; wait ABI. Do not fall back to SBCL's mutex-backed mailbox.
        (loop for delay = 1/1000 then (min 1/100 (* 2 delay))
              do (let ((left (mbox-local-time-left end)))
                   (when (eql left 0) (return (values nil nil)))
                   (multiple-value-bind (seconds microseconds)
                       (sb-impl::decode-timeout (if left (min left delay) delay))
                     (sleep (+ seconds (/ microseconds 1000000)))))
                 (multiple-value-bind (message present-p) (mbox-try-recv mbox)
                   (when present-p (return (values message t))))))))

(defun mbox-drain (mbox &optional count)
  "Drain up to the number observed at entry, capped at COUNT if supplied."
  (let ((available (mbox-count mbox)))
    (let (messages)
      (loop repeat (if count (min count available) available)
            do (multiple-value-bind (message present-p) (mbox-try-recv mbox)
                 (unless present-p (return))
                 (push message messages)))
      (nreverse messages))))

;;;; Broadcast cancellation tokens

;;; Invariant: once `hooks' transitions to `:cancelled', `gate' is open and
;;; any subsequent `register-cancel-hook' runs its callback immediately.
(defstruct (cancel-token (:constructor make-cancel-token (&key name)) (:copier nil))
  "A one-shot broadcast cancellation channel."
  (gate (sb-concurrency:make-gate :name (or name "cancel-token") :open nil)
   :type sb-concurrency:gate :read-only t)
  (hooks '() :type (or list (eql :cancelled))))

(declaim (inline cancelled-p)
         (ftype (function (cancel-token) boolean) cancelled-p cancel!)
         (ftype (function (cancel-token &key (:timeout (or null real))) boolean) await-cancel)
         (ftype (function (cancel-token function) boolean)
                register-cancel-hook unregister-cancel-hook))

(defun cancelled-p (token)
  "Return true when TOKEN has been cancelled."
  (or (eq (cancel-token-hooks token) :cancelled)
      (and (sb-concurrency:gate-open-p (cancel-token-gate token)) t)))

(defun cancel! (token)
  "Open TOKEN's cancellation gate and invoke registered hooks at most once.
Return true when this call performed the transition, nil if already cancelled."
  ;; Open the gate before transitioning `hooks' so any observer woken by a hook
  ;; or `await-cancel' sees `(cancelled-p token)' as true immediately.
  (sb-concurrency:open-gate (cancel-token-gate token))
  (loop
    (let ((old (cancel-token-hooks token)))
      (when (eq old :cancelled)
        (return nil))
      (when (eq old (sb-ext:compare-and-swap (cancel-token-hooks token) old :cancelled))
        (dolist (hook (reverse old))
          (handler-case (funcall hook)
            (serious-condition () nil)))
        (return t)))))

(defun await-cancel (token &key timeout)
  "Wait until TOKEN is cancelled or TIMEOUT seconds elapse.
Return true when TOKEN was cancelled, nil on timeout."
  (and (sb-concurrency:wait-on-gate (cancel-token-gate token) :timeout timeout) t))

(defun register-cancel-hook (token callback)
  "Register zero-argument CALLBACK to run when TOKEN is cancelled.
If TOKEN is already cancelled, invoke CALLBACK immediately and return nil;
otherwise return true."
  (check-type callback function)
  (loop
    (let ((old (cancel-token-hooks token)))
      (when (eq old :cancelled)
        (handler-case (funcall callback)
          (serious-condition () nil))
        (return nil))
      (let ((next (cons callback old)))
        (when (eq old (sb-ext:compare-and-swap (cancel-token-hooks token) old next))
          (return t))))))

(defun unregister-cancel-hook (token callback)
  "Remove one registration of CALLBACK from TOKEN if not yet cancelled.
Return true when CALLBACK was found and removed, nil otherwise."
  (check-type callback function)
  (loop
    (let ((old (cancel-token-hooks token)))
      (when (eq old :cancelled)
        (return nil))
      (unless (member callback old :test #'eq)
        (return nil))
      (let ((next (remove callback old :test #'eq :count 1)))
        (when (eq old (sb-ext:compare-and-swap (cancel-token-hooks token) old next))
          (return t))))))

;;;; Credit-bounded outbox sink

(defstruct (stream-credit (:constructor make-stream-credit (&key (limit (* 256 1024))))
                          (:copier nil))
  "Lock-free per-stream byte budget isolating one noisy stream from sibling streams."
  (limit (* 256 1024) :type sb-ext:word :read-only t)
  (waiting 0 :type sb-ext:word))

(defstruct (credit-sink (:constructor make-credit-sink (&key (limit (* 4 1024 1024))))
                        (:copier nil))
  "A FIFO message channel where control messages pass freely while data chunks
respect a byte credit budget and wake individually on cancellation."
  (wire (make-mbox :name "credit-sink wire") :type mbox :read-only t)
  (room-waiters (sb-concurrency:make-queue :name "credit-sink waiters")
   :type sb-concurrency:queue :read-only t)
  (room-hooks '() :type list)
  (limit 0 :type sb-ext:word)
  (waiting 0 :type sb-ext:word)
  (peak 0 :type sb-ext:word)
  (closed nil :type boolean))

(declaim (ftype (function (credit-sink) boolean) credit-sink-closed-p)
         (ftype (function (credit-sink function) boolean)
                credit-sink-register-room-hook credit-sink-unregister-room-hook)
         (ftype (function (credit-sink string) boolean) credit-sink-put-control)
         (ftype (function (credit-sink string &key (:token (or null cancel-token))
                                                   (:limit (or null (integer 0)))
                                                   (:deadline (or null integer)))
                          (member t nil :timeout))
                credit-sink-put-chunk)
         (ftype (function (credit-sink string &key (:token (or null cancel-token))
                                                   (:limit (or null (integer 0)))
                                                   (:stream-credit (or null stream-credit)))
                          (member :sent :full :cancelled :closed))
                credit-sink-try-put-chunk)
         (ftype (function (credit-sink) list) credit-sink-take)
         (ftype (function (credit-sink) credit-sink) credit-sink-close))

(defun credit-sink-closed-p (sink)
  "Return true when SINK has been closed."
  (credit-sink-closed sink))

(defun credit-sink-register-room-hook (sink hook)
  "Register zero-argument HOOK to run when SINK frees credit or closes.
Invoke HOOK immediately and return nil when SINK is already closed."
  (check-type hook function)
  (loop
    (when (credit-sink-closed sink)
      (handler-case (funcall hook)
        (serious-condition () nil))
      (return nil))
    (let* ((old (credit-sink-room-hooks sink))
           (next (cons hook old)))
      (when (eq old (sb-ext:compare-and-swap (credit-sink-room-hooks sink) old next))
        (when (credit-sink-closed sink)
          (handler-case (funcall hook)
            (serious-condition () nil)))
        (return t)))))

(defun credit-sink-unregister-room-hook (sink hook)
  "Remove one registration of HOOK from SINK's room hooks.
Return true when HOOK was found and removed, nil otherwise."
  (check-type hook function)
  (loop
    (let ((old (credit-sink-room-hooks sink)))
      (unless (member hook old :test #'eq)
        (return nil))
      (let ((next (remove hook old :test #'eq :count 1)))
        (when (eq old (sb-ext:compare-and-swap (credit-sink-room-hooks sink) old next))
          (return t))))))

(defun update-peak-waiting (sink current)
  "Monotonically raise SINK's peak queued byte count to at least CURRENT."
  (declare (type credit-sink sink) (type sb-ext:word current))
  (loop
    (let ((old (credit-sink-peak sink)))
      (when (or (>= old current)
                (eql old (sb-ext:compare-and-swap (credit-sink-peak sink) old current)))
        (return)))))

(defun try-acquire-stream-credit (sc bytes)
  "Atomically reserve BYTES in per-stream budget SC when room allows."
  (declare (type stream-credit sc) (type sb-ext:word bytes))
  (let ((limit (stream-credit-limit sc)))
    (loop
      (let ((current (stream-credit-waiting sc)))
        (when (and (plusp current) (> (+ current bytes) limit))
          (return nil))
        (when (eql current (sb-ext:compare-and-swap (stream-credit-waiting sc)
                                                  current (+ current bytes)))
          (return t))))))

(defun try-acquire-credit (sink bytes limit)
  "Atomically reserve BYTES against LIMIT in SINK when room allows."
  (declare (type credit-sink sink) (type sb-ext:word bytes limit))
  (loop
    (let ((current (credit-sink-waiting sink)))
      (when (and (plusp current) (> (+ current bytes) limit))
        (return nil))
      (let ((next (+ current bytes)))
        (when (eql current (sb-ext:compare-and-swap (credit-sink-waiting sink) current next))
          (update-peak-waiting sink next)
          (return t))))))

(defun wake-room-waiters (sink)
  "Wake all senders and room hooks currently waiting on SINK."
  (let ((queue (credit-sink-room-waiters sink)))
    (loop
      (multiple-value-bind (gate found) (sb-concurrency:dequeue queue)
        (unless found (return))
        (sb-concurrency:open-gate gate))))
  (dolist (hook (credit-sink-room-hooks sink))
    (handler-case (funcall hook)
      (serious-condition () nil))))

(defun credit-sink-put-control (sink string)
  "Send control or final message STRING to SINK without waiting for credit.
Return nil when SINK is already closed."
  (if (credit-sink-closed sink)
      nil
      (progn
        (mbox-send (credit-sink-wire sink) (cons string nil))
        t)))

(defun release-chunk-credit (sink bytes stream-credit)
  "Return reserved BYTES to SINK and STREAM-CREDIT after an aborted send."
  (declare (type credit-sink sink)
           (type sb-ext:word bytes)
           (type (or null stream-credit) stream-credit))
  (sb-ext:atomic-decf (credit-sink-waiting sink) bytes)
  (when stream-credit
    (sb-ext:atomic-decf (stream-credit-waiting stream-credit) bytes))
  (wake-room-waiters sink))

(defun credit-sink-try-put-chunk (sink string &key token limit stream-credit)
  "Send chunk STRING to SINK without blocking.
Return `:sent' when accepted, `:full' when global or STREAM-CREDIT budget is
exhausted, `:cancelled' when TOKEN fired, or `:closed' when SINK is closed."
  (when (and token (cancelled-p token))
    (return-from credit-sink-try-put-chunk :cancelled))
  (when (credit-sink-closed sink)
    (return-from credit-sink-try-put-chunk :closed))
  (let ((bytes (length string))
        (effective-limit (max 0 (or limit (credit-sink-limit sink)))))
    (when (and stream-credit (not (try-acquire-stream-credit stream-credit bytes)))
      (return-from credit-sink-try-put-chunk :full))
    (unless (try-acquire-credit sink bytes effective-limit)
      (when stream-credit
        (sb-ext:atomic-decf (stream-credit-waiting stream-credit) bytes))
      (return-from credit-sink-try-put-chunk :full))
    (when (and token (cancelled-p token))
      (release-chunk-credit sink bytes stream-credit)
      (return-from credit-sink-try-put-chunk :cancelled))
    (when (credit-sink-closed sink)
      (release-chunk-credit sink bytes stream-credit)
      (return-from credit-sink-try-put-chunk :closed))
    (mbox-send (credit-sink-wire sink)
               (cons string (if stream-credit (cons bytes stream-credit) bytes)))
    :sent))

(defun credit-sink-put-chunk (sink string &key token limit deadline)
  "Send chunk STRING to SINK, waiting when queued chunks exceed LIMIT.
Return true when STRING is queued, `:timeout' when DEADLINE (internal-real-time)
is reached while waiting for credit, or nil when TOKEN is cancelled or SINK is closed."
  (let ((bytes (length string))
        (effective-limit (max 0 (or limit (credit-sink-limit sink))))
        (active-gate nil)
        (cancel-hook nil))
    (unwind-protect
         (loop
           (when (and token (cancelled-p token))
             (return nil))
           (when (credit-sink-closed sink)
             (return nil))
           (when (and deadline (>= (get-internal-real-time) deadline))
             (return :timeout))
           (when (try-acquire-credit sink bytes effective-limit)
             (when (or (and token (cancelled-p token))
                       (credit-sink-closed sink))
               (release-chunk-credit sink bytes nil)
               (return nil))
             (mbox-send (credit-sink-wire sink) (cons string bytes))
             (return t))
           (let ((gate (sb-concurrency:make-gate :name "chunk-credit" :open nil)))
             (setf active-gate gate)
             (when (and token (not cancel-hook))
               (let ((hook (lambda ()
                             (let ((current active-gate))
                               (when current
                                 (sb-concurrency:open-gate current))))))
                 (setf cancel-hook hook)
                 (unless (register-cancel-hook token hook)
                   (setf cancel-hook nil))))
             (when (and token (cancelled-p token))
               (sb-concurrency:open-gate gate))
             (sb-concurrency:enqueue gate (credit-sink-room-waiters sink))
             ;; Re-check after enqueue so a concurrent drain or close cannot miss this gate.
             (unless (or (and token (cancelled-p token))
                         (credit-sink-closed sink)
                         (let ((cur (credit-sink-waiting sink)))
                           (or (zerop cur) (<= (+ cur bytes) effective-limit))))
               (sb-concurrency:wait-on-gate gate :timeout 0.05))))
      (setf active-gate nil)
      (when (and token cancel-hook)
        (unregister-cancel-hook token cancel-hook)))))

(defun release-entry-credits (sink entries)
  "Credit back global and per-stream byte budgets for drained ENTRIES in SINK."
  (let ((freed 0))
    (declare (type sb-ext:word freed))
    (dolist (entry entries)
      (let ((meta (cdr entry)))
        (cond ((integerp meta)
               (incf freed (the sb-ext:word meta)))
              ((consp meta)
               (let ((bytes (the sb-ext:word (car meta)))
                     (sc (the stream-credit (cdr meta))))
                 (incf freed bytes)
                 (sb-ext:atomic-decf (stream-credit-waiting sc) bytes))))))
    (when (plusp freed)
      (sb-ext:atomic-decf (credit-sink-waiting sink) freed)
      (wake-room-waiters sink))))

(defun credit-sink-take (sink)
  "Block until at least one message arrives in SINK, then drain and return a
batch of strings in FIFO order.  Return nil once SINK is closed and empty."
  (let ((wire (credit-sink-wire sink)))
    (loop
      (let* ((first (mbox-recv wire))
             (rest (mbox-drain wire))
             (entries (cons first rest))
             (messages '())
             (credit-entries '())
             (saw-eof nil))
        (dolist (entry entries)
          (if (eq entry :eof)
              (setf saw-eof t)
              (progn
                (push (car entry) messages)
                (when (cdr entry)
                  (push entry credit-entries)))))
        (when credit-entries
          (release-entry-credits sink credit-entries))
        (when messages
          (when saw-eof
            (mbox-send wire :eof))
          (return (nreverse messages)))
        (when (or saw-eof (credit-sink-closed sink))
          (return nil))))))

(defun credit-sink-close (sink)
  "Mark SINK closed so its consumer exits after draining queued messages."
  (setf (credit-sink-closed sink) t)
  (mbox-send (credit-sink-wire sink) :eof)
  (wake-room-waiters sink)
  sink)

;;;; Fixed-size work-helping parallel pool

(defstruct (batch (:constructor make-batch (items results count function token context))
                  (:copier nil))
  (items #() :type simple-vector :read-only t)
  (results #() :type simple-vector :read-only t)
  (count 0 :type sb-ext:word :read-only t)
  (function #'identity :type function :read-only t)
  (token nil :type (or null cancel-token) :read-only t)
  (context #'funcall :type function :read-only t)
  (next-index 0 :type sb-ext:word)
  (in-flight 0 :type sb-ext:word)
  (failure nil)
  (done (sb-concurrency:make-gate :name "batch-done" :open nil)
   :type sb-concurrency:gate :read-only t))

(defun batch-aborted-p (batch)
  "Return true when BATCH recorded an error or its cancel token fired."
  (or (not (null (batch-failure batch)))
      (let ((token (batch-token batch)))
        (and token (cancelled-p token)))))

(defun record-batch-failure (batch condition)
  "Atomically store the first serious CONDITION raised within BATCH."
  (loop
    (let ((old (batch-failure batch)))
      (when (or old (eq nil (sb-ext:compare-and-swap (batch-failure batch) nil condition)))
        (return)))))

(defun run-batch-participant (batch)
  "Consume unclaimed items from BATCH until exhausted, cancelled, or failed."
  (let ((count (batch-count batch))
        (items (batch-items batch))
        (results (batch-results batch))
        (fn (batch-function batch)))
    (when (or (>= (batch-next-index batch) count) (batch-aborted-p batch))
      (when (zerop (batch-in-flight batch))
        (sb-concurrency:open-gate (batch-done batch)))
      (return-from run-batch-participant nil))
    (funcall (batch-context batch)
             (lambda ()
               (loop
                 (when (or (>= (batch-next-index batch) count) (batch-aborted-p batch))
                   (when (zerop (batch-in-flight batch))
                     (sb-concurrency:open-gate (batch-done batch)))
                   (return))
                 (sb-ext:atomic-incf (batch-in-flight batch))
                 (unwind-protect
                      (let ((index (sb-ext:atomic-incf (batch-next-index batch))))
                        (when (and (< index count) (not (batch-aborted-p batch)))
                          (handler-case
                              (setf (svref results index) (funcall fn (svref items index)))
                            (serious-condition (condition)
                              (record-batch-failure batch condition)))))
                   (let ((prev (sb-ext:atomic-decf (batch-in-flight batch))))
                     (when (and (= prev 1)
                                (or (>= (batch-next-index batch) count)
                                    (batch-aborted-p batch)))
                       (sb-concurrency:open-gate (batch-done batch))))))))))

(defstruct (work-group (:constructor %make-work-group (mbox size)) (:copier nil))
  "A fixed pool of persistent CSP subworker threads."
  (mbox nil :type mbox :read-only t)
  (size 0 :type (integer 0) :read-only t)
  (threads '() :type list))

(declaim (ftype (function (&key (:workers (integer 0)) (:name string)) work-group)
                make-work-group)
         (ftype (function (work-group &key (:timeout (or null real))) work-group)
                stop-work-group)
         (ftype (function ((or null work-group) function sequence
                           &key (:threads integer)
                                (:token (or null cancel-token))
                                (:context function))
                          list)
                work-group-map))

(defun subworker-loop (mbox)
  "Persistent subworker loop consuming `batch' items from MBOX until `:stop'."
  (loop for message = (mbox-recv mbox)
        until (eq message :stop)
        do (when (batch-p message)
             (run-batch-participant message))))

(defun make-work-group (&key (workers 3) (name "lispm-kernel subworker"))
  "Start a fixed work-group with WORKERS persistent subworker threads."
  (let* ((mbox (make-mbox :name name))
         (wg (%make-work-group mbox workers)))
    (setf (work-group-threads wg)
          (loop for idx from 1 to workers
                collect (sb-thread:make-thread
                         #'subworker-loop
                         :name (format nil "~A ~D" name idx)
                         :arguments (list mbox))))
    wg))

(defun stop-work-group (wg &key (timeout 5))
  "Stop all subworker threads in WG cleanly."
  (let ((threads (work-group-threads wg)))
    (setf (work-group-threads wg) '())
    (dolist (_ threads)
      (declare (ignore _))
      (mbox-send (work-group-mbox wg) :stop))
    (dolist (thread threads)
      (sb-thread:join-thread thread :default nil :timeout timeout))
    wg))

(defun work-group-map (wg function list &key (threads 4) token (context #'funcall))
  "Apply FUNCTION across LIST using WG plus the calling thread (work-helping).
Never spawns transient OS threads; propagates errors and respects TOKEN."
  (let* ((items (coerce list 'simple-vector))
         (count (length items)))
    (cond ((zerop count) '())
          ((or (<= threads 1) (= count 1) (null wg) (zerop (work-group-size wg)))
           (let ((results (make-array count :initial-element nil)))
             (funcall context
                      (lambda ()
                        (loop for idx below count
                              until (and token (cancelled-p token))
                              do (setf (svref results idx)
                                       (funcall function (svref items idx))))))
             (coerce results 'list)))
          (t
           (let* ((results (make-array count :initial-element nil))
                  (batch (make-batch items results count function token context))
                  (helpers (min (1- threads) (1- count) (work-group-size wg))))
             (loop repeat helpers
                   do (mbox-send (work-group-mbox wg) batch))
             (run-batch-participant batch)
             (sb-concurrency:wait-on-gate (batch-done batch))
             (when (batch-failure batch)
               (error (batch-failure batch)))
             (coerce results 'list))))))
