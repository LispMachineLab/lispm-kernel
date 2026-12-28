;;;; acp-proxy.lisp --- Multiplexed bidirectional ACP JSON-RPC subprocess proxy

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

;;; Single-owner `P_acp' event loop multiplexing persistent interactive ACP
;;; (Agent Client Protocol) child processes off Emacs's main thread:
;;;
;;;   Emacs ──(acp-start / acp-write / acp-stop)──▶ P_acp (queue + wakeup-pipe)
;;;     ▲                                                │
;;;     └──(acp-event ID PLIST)── P_writer ◀─── poll(2) ─┴──▶ child stdio
;;;
;;; Incoming NDJSON lines on child stdout are parsed off-thread with
;;; `lispm-kernel/json:parse-json'.  Consecutive pure-text
;;; `agent_message_chunk' and `agent_thought_chunk' notifications for the same
;;; session are coalesced within `coalesce-ms' / `coalesce-max-chars' and
;;; flushed strictly in order before any control message, tool call, or exit.

(in-package #:lispm-kernel)

(defparameter *acp-default-coalesce-ms* 16
  "Default coalescing window in milliseconds for consecutive ACP text chunks.")

(defparameter *acp-default-coalesce-max-chars* 65536
  "Default character threshold that flushes a coalesced ACP text chunk immediately.")

(defparameter *acp-read-octets* 65536
  "Maximum octets read per non-blocking read tick from an ACP child descriptor.")

(defparameter *acp-max-sessions* 64
  "Maximum concurrent ACP proxy child sessions managed by `P_acp'.")

(defparameter *acp-max-stdin-bytes* (* 4 1024 1024)
  "Maximum queued unread stdin octets per ACP child session.")

(defparameter *acp-max-line-chars* (* 4 1024 1024)
  "Maximum buffered partial-line characters per stdout/stderr stream.")

(defparameter *acp-coalesceable-updates*
  '("agent_message_chunk" "agent_thought_chunk")
  "ACP `sessionUpdate' names whose pure text deltas may be coalesced.")

;;;; Pure NDJSON classification, line framing, and coalescing core

(defstruct (acp-coalescer (:constructor make-acp-coalescer ()) (:copier nil))
  "Pure delta buffer coalescing consecutive ACP text/thought chunks in order."
  (session nil :type (or null string))
  (update nil :type (or null string))
  (chunks '() :type list)
  (chars 0 :type fixnum)
  (merged 0 :type fixnum)
  (deadline-ms nil :type (or null integer)))

(declaim (ftype (function (acp-coalescer) boolean) acp-coalescer-empty-p)
         (ftype (function (list) string) acp-join-chunks)
         (ftype (function (string) list) classify-acp-line)
         (ftype (function (acp-coalescer) list) acp-coalescer-flush)
         (ftype (function (acp-coalescer list integer fixnum fixnum) list) acp-coalescer-push)
         (ftype (function (string) string) acp-ensure-newline))

(defun acp-coalescer-empty-p (coalescer)
  "Return true when COALESCER holds no buffered text chunks."
  (null (acp-coalescer-chunks coalescer)))

(defun acp-join-chunks (reversed-chunks)
  "Join REVERSED-CHUNKS into one freshly allocated string in O(total length)."
  (let* ((ordered (reverse reversed-chunks))
         (total (loop for part in ordered sum (length part) of-type fixnum))
         (result (make-string total))
         (pos 0))
    (declare (type fixnum total pos))
    (dolist (part ordered result)
      (replace result part :start1 pos)
      (incf pos (length part)))))

(defun json-object-exact-keys-p (object key1 key2)
  "Return true when OBJECT is a JSON object with exactly two keys KEY1 and KEY2."
  (when (lispm-kernel/json:json-object-p object)
    (let ((pairs (lispm-kernel/json:json-object-pairs object)))
      (and (= (length pairs) 2)
           (assoc key1 pairs :test #'string=)
           (assoc key2 pairs :test #'string=)
           t))))

(defun json-object-exact-3-keys-p (object key1 key2 key3)
  "Return true when OBJECT is a JSON object with exact keys KEY1, KEY2, KEY3."
  (when (lispm-kernel/json:json-object-p object)
    (let ((pairs (lispm-kernel/json:json-object-pairs object)))
      (and (= (length pairs) 3)
           (assoc key1 pairs :test #'string=)
           (assoc key2 pairs :test #'string=)
           (assoc key3 pairs :test #'string=)
           t))))

(defun coalesceable-text-chunk-p (object)
  "Return (values SESSION UPDATE TEXT) when OBJECT is a pure coalesceable ACP
text or thought chunk notification with no extra top-level or nested fields."
  (when (and (json-object-exact-3-keys-p object "jsonrpc" "method" "params")
             (equal (lispm-kernel/json:json-get object "jsonrpc") "2.0")
             (equal (lispm-kernel/json:json-get object "method") "session/update"))
    (let ((params (lispm-kernel/json:json-get object "params")))
      (when (json-object-exact-keys-p params "sessionId" "update")
        (let ((session (lispm-kernel/json:json-get params "sessionId"))
              (update (lispm-kernel/json:json-get params "update")))
          (when (and (stringp session)
                     (json-object-exact-keys-p update "sessionUpdate" "content"))
            (let ((kind (lispm-kernel/json:json-get update "sessionUpdate"))
                  (content (lispm-kernel/json:json-get update "content")))
              (when (and (stringp kind)
                         (member kind *acp-coalesceable-updates* :test #'string=)
                         (json-object-exact-keys-p content "type" "text"))
                (let ((ctype (lispm-kernel/json:json-get content "type"))
                      (text (lispm-kernel/json:json-get content "text")))
                  (when (and (equal ctype "text") (stringp text))
                    (values session kind text)))))))))))

(defun classify-acp-line (line)
  "Parse LINE as JSON and classify it for ACP proxy transport.
Return `(:text-chunk SESSION UPDATE TEXT)', `(:json LINE)', or `(:invalid)'."
  (check-type line string)
  (handler-case
      (let ((object (lispm-kernel/json:parse-json line)))
        (multiple-value-bind (session update text)
            (coalesceable-text-chunk-p object)
          (if session
              (list :text-chunk session update text)
              (list :json line))))
    (lispm-kernel/json:json-error ()
      '(:invalid))))

(defun acp-coalescer-flush (coalescer)
  "Flush COALESCER and return one `:text-chunk' event plist, or nil when empty."
  (unless (acp-coalescer-empty-p coalescer)
    (let ((event (list :kind :text-chunk
                       :session (acp-coalescer-session coalescer)
                       :update (acp-coalescer-update coalescer)
                       :text (acp-join-chunks (acp-coalescer-chunks coalescer))
                       :merged (acp-coalescer-merged coalescer))))
      (setf (acp-coalescer-session coalescer) nil
            (acp-coalescer-update coalescer) nil
            (acp-coalescer-chunks coalescer) '()
            (acp-coalescer-chars coalescer) 0
            (acp-coalescer-merged coalescer) 0
            (acp-coalescer-deadline-ms coalescer) nil)
      event)))

(defun acp-coalescer-same-stream-p (coalescer session update)
  "Return true when COALESCER is currently buffering SESSION and UPDATE."
  (and (not (acp-coalescer-empty-p coalescer))
       (equal (acp-coalescer-session coalescer) session)
       (equal (acp-coalescer-update coalescer) update)))

;;; Invariant: any pending coalesced chunk is emitted strictly before a
;;; different stream or any non-coalesceable `:json' event.
(defun acp-coalescer-push (coalescer classified now-ms max-chars window-ms)
  "Feed CLASSIFIED line into COALESCER at NOW-MS and return event plists to emit."
  (ecase (first classified)
    (:invalid '())
    (:json
     (let ((flushed (acp-coalescer-flush coalescer))
           (raw (list :kind :json :line (second classified))))
       (if flushed (list flushed raw) (list raw))))
    (:text-chunk
     (destructuring-bind (_ session update text) classified
       (declare (ignore _))
       (let ((emitted '()))
         (when (and (not (acp-coalescer-empty-p coalescer))
                    (not (acp-coalescer-same-stream-p coalescer session update)))
           (push (acp-coalescer-flush coalescer) emitted))
         (cond
           ((or (<= window-ms 0) (>= (length text) max-chars))
            (when (not (acp-coalescer-empty-p coalescer))
              (push (acp-coalescer-flush coalescer) emitted))
            (push (list :kind :text-chunk
                        :session session :update update :text text :merged 1)
                  emitted))
           (t
            (when (acp-coalescer-empty-p coalescer)
              (setf (acp-coalescer-session coalescer) session
                    (acp-coalescer-update coalescer) update
                    (acp-coalescer-deadline-ms coalescer) (+ now-ms window-ms)))
            (push text (acp-coalescer-chunks coalescer))
            (incf (acp-coalescer-chars coalescer) (length text))
            (incf (acp-coalescer-merged coalescer))
            (when (>= (acp-coalescer-chars coalescer) max-chars)
              (push (acp-coalescer-flush coalescer) emitted))))
         (nreverse emitted))))))

(defun acp-ensure-newline (payload)
  "Return PAYLOAD with a trailing newline if it does not already end with one."
  (check-type payload string)
  (if (and (plusp (length payload))
           (char= (char payload (1- (length payload))) #\Newline))
      payload
      (concatenate 'string payload (string #\Newline))))

(defun acp-split-complete-lines (pending text &key keep-newline)
  "Split PENDING concatenated with TEXT on newlines.
Return (values COMPLETE-LINES REMAINDER)."
  (let* ((combined (if (plusp (length pending))
                       (concatenate 'string pending text)
                       text))
         (len (length combined))
         (start 0)
         (lines '()))
    (declare (type fixnum len start))
    (loop for pos = (position #\Newline combined :start start)
          while pos
          do (push (subseq combined start (if keep-newline (1+ pos) pos)) lines)
             (setf start (1+ pos)))
    (values (nreverse lines)
            (if (< start len) (subseq combined start) ""))))

;;;; Interactive child process session and multiplexed P_acp manager

(defstruct (acp-session (:copier nil))
  "Mutable state of one active ACP child subprocess owned exclusively by `P_acp'."
  (id 0 :type integer :read-only t)
  (process nil)
  (stdin-stream nil)
  (stdin-fd nil :type (or null fixnum))
  (stdin-queue '() :type list)
  (stdin-tail nil :type list)
  (stdin-queued-bytes 0 :type fixnum)
  (stdin-head nil :type (or null (simple-array (unsigned-byte 8) (*))))
  (stdin-pos 0 :type fixnum)
  (stdin-poll-idx -1 :type fixnum)
  (stdout-stream nil)
  (stdout-fd nil :type (or null fixnum))
  (stdout-buf (make-array (+ *acp-read-octets* 4) :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)) :read-only t)
  (stdout-carry 0 :type fixnum)
  (stdout-pending "" :type string)
  (stdout-dropping nil :type boolean)
  (stdout-poll-idx -1 :type fixnum)
  (stderr-stream nil)
  (stderr-fd nil :type (or null fixnum))
  (stderr-buf (make-array (+ *acp-read-octets* 4) :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)) :read-only t)
  (stderr-carry 0 :type fixnum)
  (stderr-pending "" :type string)
  (stderr-dropping nil :type boolean)
  (stderr-poll-idx -1 :type fixnum)
  (coalescer (make-acp-coalescer) :type acp-coalescer :read-only t)
  (coalesce-ms *acp-default-coalesce-ms* :type fixnum :read-only t)
  (coalesce-max-chars *acp-default-coalesce-max-chars* :type fixnum :read-only t)
  (stopping nil :type boolean)
  (kill-deadline-ms nil :type (or null integer)))

(defstruct (acp-manager (:copier nil))
  "Single-owner manager state for `P_acp'."
  (kernel nil :type kernel :read-only t)
  (commands (sb-concurrency:make-queue :name "acp-commands")
   :type sb-concurrency:queue :read-only t)
  (pipe nil :read-only t)
  (sessions (make-hash-table :test #'eql) :type hash-table :read-only t)
  (stop-requested nil :type boolean))

(defun acp-monotonic-ms ()
  "Return current monotonic time in milliseconds."
  (truncate (* (get-internal-real-time) 1000) internal-time-units-per-second))

(defun acp-emit-event (mgr id plist)
  "Emit `(acp-event ID PLIST)' through MGR's kernel outbox."
  (let ((wire (message-string (list 'acp-event id plist))))
    (credit-sink-put-control (kernel-outbox (acp-manager-kernel mgr)) wire)))

(defun acp-session-stdin-pending-p (session)
  "Return true when SESSION has queued bytes to write to child stdin."
  (and (acp-session-stdin-stream session)
       (or (acp-session-stdin-head session)
           (acp-session-stdin-queue session))
       t))

(defun acp-close-stream-quietly (stream)
  "Close STREAM ignoring stream errors."
  (when stream
    (handler-case (close stream :abort t)
      (serious-condition () nil))))

(defun acp-session-close-stdin (session)
  "Close SESSION's stdin stream and clear queued writes."
  (acp-close-stream-quietly (acp-session-stdin-stream session))
  (setf (acp-session-stdin-stream session) nil
        (acp-session-stdin-fd session) nil
        (acp-session-stdin-head session) nil
        (acp-session-stdin-queue session) '()
        (acp-session-stdin-tail session) nil
        (acp-session-stdin-queued-bytes session) 0
        (acp-session-stdin-pos session) 0))

(defun acp-session-enqueue-stdin (session octets)
  "Append OCTETS to SESSION's O(1) FIFO stdin queue; return nil if over limit."
  (let ((len (length octets)))
    (when (> (+ (acp-session-stdin-queued-bytes session) len) *acp-max-stdin-bytes*)
      (return-from acp-session-enqueue-stdin nil))
    (let ((cell (list octets)))
      (if (acp-session-stdin-tail session)
          (setf (cdr (acp-session-stdin-tail session)) cell)
          (setf (acp-session-stdin-queue session) cell))
      (setf (acp-session-stdin-tail session) cell)
      (incf (acp-session-stdin-queued-bytes session) len)
      t)))

(defun acp-session-dequeue-stdin (session)
  "Pop and return the oldest octet vector from SESSION's stdin queue."
  (let ((cell (acp-session-stdin-queue session)))
    (when cell
      (let ((octets (car cell))
            (next (cdr cell)))
        (setf (acp-session-stdin-queue session) next)
        (unless next
          (setf (acp-session-stdin-tail session) nil))
        octets))))

(defun acp-session-close-stdout (session)
  "Close SESSION's stdout stream."
  (acp-close-stream-quietly (acp-session-stdout-stream session))
  (setf (acp-session-stdout-stream session) nil
        (acp-session-stdout-fd session) nil))

(defun acp-session-close-stderr (session)
  "Close SESSION's stderr stream."
  (acp-close-stream-quietly (acp-session-stderr-stream session))
  (setf (acp-session-stderr-stream session) nil
        (acp-session-stderr-fd session) nil))

#+unix
(defun acp-session-pump-stdin (session)
  "Write as many queued bytes as possible to SESSION's non-blocking stdin fd.
Return nil if stdin broke fatally, else t."
  (loop repeat 16
        while (acp-session-stdin-pending-p session)
        do (unless (acp-session-stdin-head session)
             (setf (acp-session-stdin-head session) (acp-session-dequeue-stdin session)
                   (acp-session-stdin-pos session) 0))
           (let* ((octets (acp-session-stdin-head session))
                  (pos (acp-session-stdin-pos session))
                  (remaining (- (length octets) pos))
                  (fd (acp-session-stdin-fd session)))
             (cond
               ((<= remaining 0)
                (setf (acp-session-stdin-head session) nil
                      (acp-session-stdin-pos session) 0))
               (t
                (handler-case
                    (let ((wrote (sb-sys:with-pinned-objects (octets)
                                   (sb-posix:write fd
                                                   (sb-sys:sap+ (sb-sys:vector-sap octets) pos)
                                                   remaining))))
                      (incf (acp-session-stdin-pos session) wrote)
                      (decf (acp-session-stdin-queued-bytes session)
                            (min wrote (acp-session-stdin-queued-bytes session)))
                      (when (>= (acp-session-stdin-pos session) (length octets))
                        (setf (acp-session-stdin-head session) nil
                              (acp-session-stdin-pos session) 0)))
                  (sb-posix:syscall-error (err)
                    (let ((errno (sb-posix:syscall-errno err)))
                      (cond
                        ((or (= errno sb-posix:eagain) (= errno sb-posix:ewouldblock))
                         (return t))
                        ((= errno sb-posix:eintr))
                        (t
                         (acp-session-close-stdin session)
                         (return nil)))))))))
        finally (return t)))

#-unix
(defun acp-session-pump-stdin (session)
  "Write queued stdin chunks synchronously on non-Unix hosts.
Return nil if stdin broke fatally, else t."
  (let ((stream (acp-session-stdin-stream session)))
    (if (null stream)
        t
        (handler-case
            (progn
              (loop while (acp-session-stdin-pending-p session)
                    do (let ((octets (or (acp-session-stdin-head session)
                                         (acp-session-dequeue-stdin session))))
                         (setf (acp-session-stdin-head session) nil
                               (acp-session-stdin-pos session) 0)
                         (decf (acp-session-stdin-queued-bytes session)
                               (min (length octets) (acp-session-stdin-queued-bytes session)))
                         (write-sequence octets stream)
                         (finish-output stream)))
              t)
          (serious-condition ()
            (acp-session-close-stdin session)
            nil)))))

(defun acp-session-fail-and-stop (mgr session reason)
  "Emit terminal failure for SESSION and initiate graceful stop."
  (let ((id (acp-session-id session)))
    (unless (acp-session-stopping session)
      (acp-emit-start-failure mgr id reason)
      (acp-handle-stop mgr id))))

(defun acp-session-feed-stdout (mgr session text now-ms)
  "Process decoded stdout TEXT from SESSION, coalescing and emitting events."
  (let ((input text))
    (when (acp-session-stdout-dropping session)
      (let ((nl (position #\Newline input)))
        (if nl
            (setf (acp-session-stdout-dropping session) nil
                  input (subseq input (1+ nl)))
            (return-from acp-session-feed-stdout))))
    (multiple-value-bind (lines remainder)
        (acp-split-complete-lines (acp-session-stdout-pending session) input)
      (if (> (length remainder) *acp-max-line-chars*)
          (progn
            (setf (acp-session-stdout-pending session) ""
                  (acp-session-stdout-dropping session) t)
            (unless (acp-session-stopping session)
              (acp-emit-event mgr (acp-session-id session)
                              (list :kind :error
                                    :message "ACP stdout line exceeded maximum buffer size"))))
          (setf (acp-session-stdout-pending session) remainder))
      (unless (acp-session-stopping session)
        (let ((coal (acp-session-coalescer session))
              (max-chars (acp-session-coalesce-max-chars session))
              (window-ms (acp-session-coalesce-ms session))
              (id (acp-session-id session)))
          (dolist (line lines)
            (dolist (ev (acp-coalescer-push coal (classify-acp-line line)
                                            now-ms max-chars window-ms))
              (acp-emit-event mgr id ev))))))))

(defun acp-session-feed-stderr (mgr session text)
  "Process decoded stderr TEXT from SESSION, emitting complete lines."
  (let ((input text))
    (when (acp-session-stderr-dropping session)
      (let ((nl (position #\Newline input)))
        (if nl
            (setf (acp-session-stderr-dropping session) nil
                  input (subseq input (1+ nl)))
            (return-from acp-session-feed-stderr))))
    (multiple-value-bind (lines remainder)
        (acp-split-complete-lines (acp-session-stderr-pending session) input :keep-newline t)
      (if (> (length remainder) *acp-max-line-chars*)
          (progn
            (setf (acp-session-stderr-pending session) ""
                  (acp-session-stderr-dropping session) t)
            (unless (acp-session-stopping session)
              (acp-emit-event mgr (acp-session-id session)
                              (list :kind :stderr :line (subseq remainder 0 1024)))))
          (setf (acp-session-stderr-pending session) remainder))
      (unless (acp-session-stopping session)
        (let ((id (acp-session-id session)))
          (dolist (line lines)
            (acp-emit-event mgr id (list :kind :stderr :line line))))))))

(defun acp-session-read-stdout (mgr session now-ms)
  "Drain available non-blocking stdout bytes from SESSION."
  (let ((fd (acp-session-stdout-fd session))
        (buf (acp-session-stdout-buf session)))
    (when fd
      (loop repeat 16
            do (let* ((carry (acp-session-stdout-carry session))
                      (n (read-nonblocking fd buf carry)))
                 (cond
                   ((eq n :would-block) (return))
                   ((or (eq n :eof) (and (integerp n) (zerop n)))
                    (when (plusp carry)
                      (acp-session-feed-stdout mgr session (utf-8-text buf 0 carry) now-ms)
                      (setf (acp-session-stdout-carry session) 0))
                    (acp-session-close-stdout session)
                    (return))
                   (t
                    (let* ((total (+ carry n))
                           (valid (complete-utf-8-end buf total)))
                      (when (plusp valid)
                        (acp-session-feed-stdout mgr session (utf-8-text buf 0 valid) now-ms))
                      (let ((tail (- total valid)))
                        (when (plusp tail)
                          (replace buf buf :start1 0 :start2 valid :end2 total))
                        (setf (acp-session-stdout-carry session) tail))))))))))

(defun acp-session-read-stderr (mgr session)
  "Drain available non-blocking stderr bytes from SESSION."
  (let ((fd (acp-session-stderr-fd session))
        (buf (acp-session-stderr-buf session)))
    (when fd
      (loop repeat 16
            do (let* ((carry (acp-session-stderr-carry session))
                      (n (read-nonblocking fd buf carry)))
                 (cond
                   ((eq n :would-block) (return))
                   ((or (eq n :eof) (and (integerp n) (zerop n)))
                    (when (plusp carry)
                      (acp-session-feed-stderr mgr session (utf-8-text buf 0 carry))
                      (setf (acp-session-stderr-carry session) 0))
                    (acp-session-close-stderr session)
                    (return))
                   (t
                    (let* ((total (+ carry n))
                           (valid (complete-utf-8-end buf total)))
                      (when (plusp valid)
                        (acp-session-feed-stderr mgr session (utf-8-text buf 0 valid)))
                      (let ((tail (- total valid)))
                        (when (plusp tail)
                          (replace buf buf :start1 0 :start2 valid :end2 total))
                        (setf (acp-session-stderr-carry session) tail))))))))))

(defmacro when-let-ev ((var expr) &body body)
  "Bind VAR to EXPR and execute BODY when non-nil."
  `(let ((,var ,expr))
     (when ,var ,@body)))

(defun acp-session-finish (mgr session)
  "Flush any pending state for exited SESSION, release process, and remove it."
  (let ((id (acp-session-id session))
        (proc (acp-session-process session)))
    (acp-session-close-stdin session)
    (acp-session-close-stdout session)
    (acp-session-close-stderr session)
    (unless (acp-session-stopping session)
      (when-let-ev (flushed (acp-coalescer-flush (acp-session-coalescer session)))
        (acp-emit-event mgr id flushed))
      (when (plusp (length (acp-session-stderr-pending session)))
        (acp-emit-event mgr id (list :kind :stderr :line (acp-session-stderr-pending session)))
        (setf (acp-session-stderr-pending session) ""))
      (let* ((status (and proc (sb-ext:process-status proc)))
             (code (and proc (sb-ext:process-exit-code proc))))
        (acp-emit-event mgr id (list :kind :exit
                                     :code (if (eq status :exited) code nil)
                                     :signal (if (eq status :signaled) code nil)))))
    (when proc
      (handler-case (sb-ext:process-close proc)
        (serious-condition () nil)))
    (remhash id (acp-manager-sessions mgr))))

(defun acp-emit-start-failure (mgr id message)
  "Emit `:error' followed by terminal `:exit' when starting session ID fails."
  (acp-emit-event mgr id (list :kind :error :message message))
  (acp-emit-event mgr id (list :kind :exit :code nil :signal nil :reason message)))

(defun acp-handle-start (mgr id spec)
  "Start a new ACP child process for ID from plist SPEC."
  (when (gethash id (acp-manager-sessions mgr))
    (acp-emit-event mgr id (list :kind :error :message "ACP proxy session ID already exists"))
    (return-from acp-handle-start))
  (when (>= (hash-table-count (acp-manager-sessions mgr)) *acp-max-sessions*)
    (acp-emit-start-failure mgr id "Maximum concurrent ACP sessions reached")
    (return-from acp-handle-start))
  (handler-case
      (destructuring-bind (&key program args cwd env (env-inherit t) (search t)
                                (coalesce-ms *acp-default-coalesce-ms*)
                                (coalesce-max-chars *acp-default-coalesce-max-chars*))
          spec
        (check-type program string)
        (check-type args list)
        (dolist (a args) (check-type a string))
        (check-type cwd (or null string))
        (check-type coalesce-ms (integer 0 1000))
        (check-type coalesce-max-chars (integer 1 1048576))
        (let* ((pipe (acp-manager-pipe mgr))
               (proc (sb-ext:run-program
                      program args
                      :search (and search t)
                      :wait nil
                      :directory (and cwd (sb-ext:parse-native-namestring
                                           (if (and (plusp (length cwd))
                                                    (char= (char cwd (1- (length cwd))) #\/))
                                               cwd
                                               (concatenate 'string cwd "/"))))
                      :environment (exec-environment env env-inherit)
                      :input :stream
                      :output :stream
                      :error :stream
                      :status-hook (lambda (_p)
                                     (declare (ignore _p))
                                     (wakeup-poke pipe))))
               (registered nil)
               (in-stream nil)
               (out-stream nil)
               (err-stream nil))
          (unwind-protect
               (progn
                 (setf in-stream (sb-ext:process-input proc)
                       out-stream (sb-ext:process-output proc)
                       err-stream (sb-ext:process-error proc))
                 (let ((in-fd (and in-stream (sb-sys:fd-stream-fd in-stream)))
                       (out-fd (and out-stream (sb-sys:fd-stream-fd out-stream)))
                       (err-fd (and err-stream (sb-sys:fd-stream-fd err-stream))))
                   (when in-fd (set-fd-nonblocking in-fd))
                   (when out-fd (set-fd-nonblocking out-fd))
                   (when err-fd (set-fd-nonblocking err-fd))
                   (let ((session (make-acp-session
                                   :id id
                                   :process proc
                                   :stdin-stream in-stream :stdin-fd in-fd
                                   :stdout-stream out-stream :stdout-fd out-fd
                                   :stderr-stream err-stream :stderr-fd err-fd
                                   :coalesce-ms coalesce-ms
                                   :coalesce-max-chars coalesce-max-chars)))
                     (setf (gethash id (acp-manager-sessions mgr)) session
                           registered t)
                     (acp-emit-event mgr id (list :kind :started :pid (sb-ext:process-pid proc))))))
            (unless registered
              (acp-close-stream-quietly in-stream)
              (acp-close-stream-quietly out-stream)
              (acp-close-stream-quietly err-stream)
              (when (sb-ext:process-alive-p proc)
                (terminate-process-hard proc))
              (handler-case (sb-ext:process-close proc)
                (serious-condition () nil))))))
    (serious-condition (err)
      (acp-emit-start-failure mgr id (condition-text err)))))

(defun acp-handle-write (mgr id payload)
  "Enqueue UTF-8 PAYLOAD line to ACP session ID's child stdin."
  (let ((session (gethash id (acp-manager-sessions mgr))))
    (cond
      ((or (null session) (acp-session-stopping session) (null (acp-session-stdin-stream session)))
       (acp-emit-start-failure mgr id "ACP proxy session is not writable"))
      (t
       (let ((octets (sb-ext:string-to-octets (acp-ensure-newline payload) :external-format :utf-8)))
         (cond
           ((not (acp-session-enqueue-stdin session octets))
            (acp-session-fail-and-stop mgr session "ACP stdin backlog limit exceeded"))
           ((not (acp-session-pump-stdin session))
            (acp-session-fail-and-stop mgr session "ACP stdin pipe closed"))))))))

(defun acp-handle-stop (mgr id)
  "Gracefully stop ACP session ID with SIGTERM and schedule SIGKILL fallback."
  (let ((session (gethash id (acp-manager-sessions mgr))))
    (when (and session (not (acp-session-stopping session)))
      (setf (acp-session-stopping session) t)
      (acp-coalescer-flush (acp-session-coalescer session))
      (acp-session-close-stdin session)
      (let ((proc (acp-session-process session)))
        (if (and proc (sb-ext:process-alive-p proc))
            (progn
              (terminate-process-soft proc)
              (setf (acp-session-kill-deadline-ms session)
                    (+ (acp-monotonic-ms) (* *exec-kill-seconds* 1000))))
            (acp-session-finish mgr session))))))

(defun acp-drain-commands (mgr)
  "Process all queued commands from Emacs inside `P_acp'."
  (loop
    (multiple-value-bind (cmd ok) (sb-concurrency:dequeue (acp-manager-commands mgr))
      (unless ok (return))
      (ecase (first cmd)
        (:acp-start (acp-handle-start mgr (second cmd) (third cmd)))
        (:acp-write (acp-handle-write mgr (second cmd) (third cmd)))
        (:acp-stop (acp-handle-stop mgr (second cmd)))
        (:shutdown (setf (acp-manager-stop-requested mgr) t))))))

(defun acp-compute-timeout-ms (mgr now-ms)
  "Return the earliest poll(2) timeout in ms for pending coalescers/kills, or -1."
  (let ((earliest nil))
    (maphash (lambda (_id session)
               (declare (ignore _id))
               (let ((cd (and (not (acp-session-stopping session))
                              (acp-coalescer-deadline-ms (acp-session-coalescer session))))
                     (kd (acp-session-kill-deadline-ms session)))
                 (when cd (setf earliest (if earliest (min earliest cd) cd)))
                 (when kd (setf earliest (if earliest (min earliest kd) kd)))))
             (acp-manager-sessions mgr))
    (if earliest
        (max 0 (- earliest now-ms))
        -1)))

(defun acp-flush-deadlines (mgr now-ms)
  "Flush expired coalescers, escalate overdue stops, and reap exited sessions."
  (let ((finished '()))
    (maphash (lambda (_id session)
               (declare (ignore _id))
               (let* ((coal (acp-session-coalescer session))
                      (cd (acp-coalescer-deadline-ms coal)))
                 (when (and cd (<= cd now-ms) (not (acp-session-stopping session)))
                   (when-let-ev (ev (acp-coalescer-flush coal))
                     (acp-emit-event mgr (acp-session-id session) ev))))
               (let ((kd (acp-session-kill-deadline-ms session))
                     (proc (acp-session-process session)))
                 (when (and kd (<= kd now-ms))
                   (when (and proc (sb-ext:process-alive-p proc))
                     (terminate-process-hard proc))
                   (setf (acp-session-kill-deadline-ms session) nil)))
               (let ((proc (acp-session-process session)))
                 (when (and (or (null proc) (not (sb-ext:process-alive-p proc)))
                            (null (acp-session-stdout-fd session))
                            (null (acp-session-stderr-fd session)))
                   (push session finished))))
             (acp-manager-sessions mgr))
    (dolist (session finished)
      (acp-session-finish mgr session))))

(defun acp-teardown-all (mgr)
  "Stop and reap every active ACP child process when `P_acp' shuts down."
  (let ((sessions '()))
    (maphash (lambda (_id s) (declare (ignore _id)) (push s sessions))
             (acp-manager-sessions mgr))
    (dolist (session sessions)
      (setf (acp-session-stopping session) t)
      (let ((proc (acp-session-process session)))
        (when (and proc (sb-ext:process-alive-p proc))
          (stop-process proc (acp-manager-pipe mgr))))
      (acp-session-finish mgr session))))

#+unix
(defun acp-poll-once (mgr pollbuf scratch now-ms)
  "Run one multiplexed `poll(2)' cycle over wakeup pipe and all ACP child fds."
  (let ((pipe (acp-manager-pipe mgr))
        (nfds 1)
        (active '()))
    (set-pollfd pollbuf 0 (wakeup-pipe-rfd pipe) +pollin+)
    (maphash (lambda (_id session)
               (declare (ignore _id))
               (push session active)
               (setf (acp-session-stdin-poll-idx session) -1
                     (acp-session-stdout-poll-idx session) -1
                     (acp-session-stderr-poll-idx session) -1)
               (when (acp-session-stdin-pending-p session)
                 (setf (acp-session-stdin-poll-idx session) nfds)
                 (set-pollfd pollbuf nfds (acp-session-stdin-fd session) +pollout+)
                 (incf nfds))
               (when (acp-session-stdout-fd session)
                 (setf (acp-session-stdout-poll-idx session) nfds)
                 (set-pollfd pollbuf nfds (acp-session-stdout-fd session) +pollin+)
                 (incf nfds))
               (when (acp-session-stderr-fd session)
                 (setf (acp-session-stderr-poll-idx session) nfds)
                 (set-pollfd pollbuf nfds (acp-session-stderr-fd session) +pollin+)
                 (incf nfds)))
             (acp-manager-sessions mgr))
    (let* ((timeout-ms (acp-compute-timeout-ms mgr now-ms))
           (ready (unix-poll-fds pollbuf nfds timeout-ms))
           (after-ms (acp-monotonic-ms)))
      (when (plusp ready)
        (when (plusp (pollfd-revents pollbuf 0))
          (drain-wakeup-pipe pipe scratch))
        (dolist (session active)
          (let ((in-idx (acp-session-stdin-poll-idx session))
                (out-idx (acp-session-stdout-poll-idx session))
                (err-idx (acp-session-stderr-poll-idx session)))
            (when (and (>= in-idx 0) (plusp (pollfd-revents pollbuf in-idx)))
              (unless (acp-session-pump-stdin session)
                (acp-session-fail-and-stop mgr session "ACP stdin pipe closed")))
            (when (and (>= out-idx 0) (plusp (pollfd-revents pollbuf out-idx)))
              (acp-session-read-stdout mgr session after-ms))
            (when (and (>= err-idx 0) (plusp (pollfd-revents pollbuf err-idx)))
              (acp-session-read-stderr mgr session)))))
      after-ms)))

#-unix
(defun acp-poll-once (mgr pollbuf scratch now-ms)
  "Non-Unix fallback polling cycle for `P_acp'."
  (declare (ignore pollbuf scratch))
  (let* ((timeout-ms (let ((tmo (acp-compute-timeout-ms mgr now-ms)))
                       (if (minusp tmo) 10 (min 10 tmo)))))
    (wait-wakeup-pipe (acp-manager-pipe mgr) timeout-ms)
    (let ((after-ms (acp-monotonic-ms)))
      (maphash (lambda (_id session)
                 (declare (ignore _id))
                 (acp-session-pump-stdin session)
                 (acp-session-read-stdout mgr session after-ms)
                 (acp-session-read-stderr mgr session))
               (acp-manager-sessions mgr))
      after-ms)))

(defun acp-manager-loop (mgr)
  "Main sequential event loop of `P_acp'."
  (let* ((max-fds (+ 1 (* 3 *acp-max-sessions*)))
         (pollbuf (make-array (* max-fds 8) :element-type '(unsigned-byte 8) :initial-element 0))
         (scratch (make-array 64 :element-type '(unsigned-byte 8))))
    (unwind-protect
         (loop until (acp-manager-stop-requested mgr)
               do (acp-drain-commands mgr)
                  (unless (acp-manager-stop-requested mgr)
                    (let* ((now-ms (acp-monotonic-ms))
                           (after-ms (acp-poll-once mgr pollbuf scratch now-ms)))
                      (acp-flush-deadlines mgr after-ms))))
      (acp-teardown-all mgr)
      (close-wakeup-pipe (acp-manager-pipe mgr)))))

(defun start-acp-manager (kernel)
  "Start the `P_acp' multiplexed proxy thread for KERNEL."
  (let* ((pipe (open-wakeup-pipe))
         (mgr (make-acp-manager :kernel kernel :pipe pipe))
         (thread (sb-thread:make-thread #'acp-manager-loop
                                        :name "lispm-kernel acp-proxy"
                                        :arguments (list mgr))))
    (make-acp-manager-handle
     thread
     (lambda (command)
       (sb-concurrency:enqueue command (acp-manager-commands mgr))
       (wakeup-poke pipe))
     (lambda ()
       (sb-concurrency:enqueue '(:shutdown) (acp-manager-commands mgr))
       (wakeup-poke pipe)))))

(setf *acp-manager-starter* #'start-acp-manager)
