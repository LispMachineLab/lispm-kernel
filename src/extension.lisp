;;;; extension.lisp --- Process-isolated sidecar extension protocol (kernel-extension v1)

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

;;; Process-isolated microkernel sidecar extensions:
;;;   - Mounted explicitly via `--extension NAME=PATH' (no ambient discovery,
;;;     no in-process `load'/`eval').
;;;   - Reuses `lispm-kernel/wire' line-delimited S-exp protocol over explicit
;;;     UTF-8 stdio pipes:
;;;       Extension -> Kernel: (hello :protocol 1 :extension NAME :jobs (:j1 ...))
;;;       Kernel -> Extension: (submit ID JOB INPUT) / (cancel ID) / (quit)
;;;       Extension -> Kernel: (chunk ID VAL) / (ok ID VAL) / (err ID CODE MSG) / (cancelled ID)
;;;   - Fail-closed on protocol mismatch, partial/timed-out handshake (including
;;;     stalled partial multibyte UTF-8), unterminated/oversized/malformed
;;;     responses, unbounded keyword interning, or job-name collisions.
;;;   - Dedicated writer thread with count- and UTF-8-octet-bounded outbound
;;;     queue ensures stdin stalls never block cancellation or shutdown;
;;;     cancelling a still-queued submit purges it in place, while control
;;;     frames (`cancel', `quit') bypass submit saturation; fatal protocol
;;;     errors retire the subprocess and unregister its jobs transactionally.

(in-package #:lispm-kernel)

(define-condition extension-error (job-error)
  ()
  (:documentation "Structured error signalled when mounting or calling a kernel extension."))

(defun extension-error (control &rest arguments)
  "Signal `extension-error' formatted with CONTROL and ARGUMENTS."
  (signal-kernel-error 'extension-error control arguments))

(defparameter *extension-handshake-timeout* 5.0d0
  "Maximum seconds to wait for an extension's initial `(hello ...)' line.")

(defparameter *extension-max-handshake-chars* 65536
  "Maximum characters accepted in an extension's handshake line.")

(defparameter *extension-max-line-chars* (* 1024 1024)
  "Maximum characters accepted in any single response line from an extension.")

(defparameter *extension-max-queued-chunks* 4096
  "Maximum undrained chunks buffered per in-flight extension call.")

(defparameter *extension-max-queued-bytes* (* 4 1024 1024)
  "Maximum undrained response UTF-8 octets buffered per in-flight extension call.")

(defparameter *extension-max-queued-writes* 512
  "Maximum outbound `:submit' wire lines buffered for an extension's writer thread.")

(defparameter *extension-max-queued-write-bytes* (* 4 1024 1024)
  "Maximum outbound `:submit' UTF-8 octets buffered for an extension's writer thread.")

(defparameter *extension-max-new-keywords* 256
  "Maximum newly interned `:keyword' symbols allowed over an extension's lifetime.")

(defun utf8-octet-length (string)
  "Return the exact UTF-8 encoded octet length of STRING."
  (length (sb-ext:string-to-octets string :external-format :utf-8)))

(defstruct (ext-call (:constructor make-ext-call (id)) (:copier nil))
  "One in-flight request routed to a mounted sidecar extension."
  (id 0 :type integer :read-only t)
  (gate (sb-concurrency:make-gate :name "ext-call" :open nil) :read-only t)
  ;; Queue elements are `(OCTET-SIZE . CHUNK-DATUM)'.
  (chunks (sb-concurrency:make-queue :name "ext-call-chunks") :read-only t)
  (queued-chunks 0 :type fixnum)
  (queued-bytes 0 :type fixnum)
  ;; Atomic terminal publication: nil while pending, or
  ;; `(:ok VALUE)', `(:error CODE MESSAGE)', or `(:cancelled)'.
  (terminal nil))

(defstruct (ext-write-item (:constructor make-ext-write-item (kind id octets line))
                           (:copier nil))
  "One outbound wire frame waiting for the extension's writer thread."
  (kind :submit :type (member :submit :cancel :quit) :read-only t)
  (id nil :read-only t)
  (octets 0 :type fixnum :read-only t)
  (line "" :type string :read-only t))

(defstruct (kernel-extension (:constructor make-kernel-extension
                              (name program args process in-stream out-stream jobs))
                             (:copier nil))
  "One mounted process-isolated sidecar extension."
  (name "" :type string :read-only t)
  (program "" :type string :read-only t)
  (args '() :type list :read-only t)
  (process nil :read-only t)
  (in-stream nil :read-only t)
  (out-stream nil :read-only t)
  (jobs '() :type list :read-only t)
  ;; Lock hierarchy: `*extensions-lock*' may be taken before `state-lock', never reverse.
  ;; No blocking I/O is ever performed while holding `state-lock'.
  (state-lock (sb-thread:make-mutex :name "kernel-extension-state") :read-only t)
  ;; FIFO outbound queue protected by `state-lock' (head/tail cons pointers).
  (write-head nil :type list)
  (write-tail nil :type list)
  (write-gate (sb-concurrency:make-gate :name "kernel-extension-write-gate" :open nil) :read-only t)
  (queued-submits 0 :type fixnum)
  (queued-submit-bytes 0 :type fixnum)
  (interned-keywords 0 :type fixnum)
  (next-id 0 :type integer)
  (pending (make-hash-table :test 'eql) :type hash-table :read-only t)
  (alive-p t :type boolean)
  (terminated-p nil :type boolean)
  (reader-thread nil)
  (writer-thread nil))

(defvar *extensions-lock* (sb-thread:make-mutex :name "kernel-extensions")
  "Mutex protecting the global `*extensions*' registry, `*jobs*' mutations, and snapshots.")

(defvar *extensions* (make-hash-table :test 'equal)
  "Mounted sidecar extensions keyed by extension name string.")

(defun valid-extension-name-p (name)
  "Return true when NAME is a non-empty safe extension identifier."
  (and (stringp name)
       (<= 1 (length name) 64)
       (every (lambda (ch)
                (or (alphanumericp ch) (char= ch #\-) (char= ch #\_)))
              name)))

(defun wire-serializable-keyword-p (kw)
  "Return true when KW is a keyword that `lispm-kernel/wire:message-string' accepts."
  (and (keywordp kw)
       (handler-case
           (progn (message-string kw) t)
         (wire-error () nil))))

(defun wire-integer-token-p (token)
  "Return true when wire TOKEN represents an integer literal."
  (let ((len (length token)))
    (and (plusp len)
         (let ((start (if (or (char= (char token 0) #\-)
                              (char= (char token 0) #\+))
                          1
                          0)))
           (and (< start len)
                (loop for i from start below len
                      always (digit-char-p (char token i))))))))

(defun count-new-wire-keywords (line budget)
  "Count distinct symbols in wire LINE that would newly intern in `:keyword'.
Stops early and returns `:exceeded' if the count exceeds BUDGET.
Runs before `read-message' so rejected frames intern zero new keywords."
  (let ((len (length line))
        (i 0)
        (seen (make-hash-table :test 'equal))
        (count 0))
    (loop while (< i len)
          for ch = (char line i)
          do (cond
               ((or (char= ch #\Space) (char= ch #\Tab)
                    (char= ch #\Newline) (char= ch #\Return)
                    (char= ch #\() (char= ch #\)))
                (incf i))
               ((char= ch #\")
                (incf i)
                (loop while (< i len)
                      for c = (char line i)
                      do (cond
                           ((char= c #\\) (incf i 2))
                           ((char= c #\") (incf i) (return))
                           (t (incf i)))))
               (t
                (let ((start i))
                  (loop while (and (< i len)
                                   (let ((c (char line i)))
                                     (not (or (char= c #\Space) (char= c #\Tab)
                                              (char= c #\Newline) (char= c #\Return)
                                              (char= c #\() (char= c #\)) (char= c #\")))))
                        do (incf i))
                  (let ((tok (subseq line start i)))
                    (unless (or (string= tok "nil")
                                (string= tok "t")
                                (wire-integer-token-p tok))
                      (let* ((raw (if (and (> (length tok) 1) (char= (char tok 0) #\:))
                                      (subseq tok 1)
                                      tok))
                             (up (string-upcase raw)))
                        (unless (or (find-symbol up :keyword)
                                    (gethash up seen))
                          (setf (gethash up seen) t)
                          (incf count)
                          (when (> count budget)
                            (return-from count-new-wire-keywords :exceeded))))))))))
    count))

(defun parse-extension-spec (spec)
  "Parse CLI `--extension NAME=PATH' SPEC into (values NAME PATH).
Signals `message-error' if SPEC is malformed."
  (unless (stringp spec)
    (message-error "Option --extension requires NAME=PATH, not ~S" spec))
  (let ((eq-pos (position #\= spec)))
    (unless (and eq-pos (> eq-pos 0) (< (1+ eq-pos) (length spec)))
      (message-error "Option --extension requires NAME=PATH, got ~S" spec))
    (let ((name (subseq spec 0 eq-pos))
          (path (subseq spec (1+ eq-pos))))
      (unless (valid-extension-name-p name)
        (message-error "Invalid extension name ~S (use [A-Za-z0-9_-], 1..64 chars)" name))
      (values name path))))

(defun validate-extension-hello (expected-name datum)
  "Validate extension handshake DATUM; return sorted list of declared job keywords.
Signals `extension-error' on invalid syntax, protocol mismatch, missing/mismatched
`:extension' name, non-serializable job keywords, or duplicate/empty jobs."
  (unless (and (consp datum) (eq (first datum) :hello) (evenp (length (rest datum))))
    (extension-error "Extension ~A sent invalid handshake" expected-name))
  (let* ((plist (rest datum))
         (proto (getf plist :protocol))
         (ext-name (getf plist :extension))
         (jobs (getf plist :jobs)))
    (unless (eql proto +protocol+)
      (extension-error "Extension ~A protocol ~S does not match kernel protocol ~D"
                       expected-name proto +protocol+))
    (unless (and (stringp ext-name) (string= ext-name expected-name))
      (extension-error "Extension ~A must declare matching :extension name, got ~S"
                       expected-name ext-name))
    (unless (and (consp jobs) (every #'wire-serializable-keyword-p jobs))
      (extension-error "Extension ~A must declare a non-empty list of wire-safe keyword :jobs"
                       expected-name))
    (let ((unique (remove-duplicates jobs :test #'eq)))
      (unless (= (length unique) (length jobs))
        (extension-error "Extension ~A declared duplicate :jobs" expected-name))
      (sort (copy-list unique) #'string<))))

(defun read-bounded-line (stream &optional (max-chars *extension-max-line-chars*))
  "Read one newline-terminated line from STREAM capped at MAX-CHARS characters.
Returns string, `:too-long', `:unterminated' (non-empty data before EOF), or NIL (clean EOF)."
  (let ((buf (make-array 128 :element-type 'character :adjustable t :fill-pointer 0)))
    (handler-case
        (loop
          (let ((ch (read-char stream nil :eof)))
            (cond
              ((eq ch :eof)
               (return (if (plusp (length buf)) :unterminated nil)))
              ((char= ch #\Newline)
               (return (string-right-trim '(#\Return) (copy-seq buf))))
              ((>= (length buf) max-chars)
               (return :too-long))
              (t
               (vector-push-extend ch buf)))))
      (stream-error () nil))))

(defun read-handshake-with-timeout (stream name timeout-seconds
                                    &optional (max-chars *extension-max-handshake-chars*))
  "Read one newline-terminated handshake line from STREAM under a hard wall-clock deadline.
Uses a supervised reader thread so stalled partial multibyte UTF-8 sequences cannot
block past TIMEOUT-SECONDS.  Returns `(values RESULT THREAD)'."
  (let* ((gate (sb-concurrency:make-gate :name "ext-handshake" :open nil))
         (result :timeout)
         (thr (sb-thread:make-thread
               (lambda ()
                 (unwind-protect
                      (setf result (read-bounded-line stream max-chars))
                   (sb-concurrency:open-gate gate)))
               :name (format nil "ext-handshake-~A" name))))
    (if (sb-concurrency:wait-on-gate gate :timeout timeout-seconds)
        (values result thr)
        (values :timeout thr))))

(defun terminate-extension-process (proc in-stream out-stream &key (grace-seconds 0.15d0))
  "Kill and reap sidecar process PROC and close its stdio streams without blocking on stdin."
  (when proc
    (let ((deadline (+ (get-internal-real-time)
                       (round (* grace-seconds internal-time-units-per-second)))))
      (loop while (and (sb-ext:process-alive-p proc)
                       (< (get-internal-real-time) deadline))
            do (sleep 0.01)))
    (when (sb-ext:process-alive-p proc)
      (ignore-errors (sb-ext:process-kill proc 15))
      (sleep 0.05))
    (when (sb-ext:process-alive-p proc)
      (ignore-errors (sb-ext:process-kill proc 9))))
  (when in-stream
    (ignore-errors (close in-stream :abort t)))
  (when out-stream
    (ignore-errors (close out-stream :abort t)))
  (when proc
    (ignore-errors (sb-ext:process-wait proc))
    (ignore-errors (sb-ext:process-close proc))))

(defun %write-queue-push-locked (ext item)
  "Append ITEM to EXT's FIFO write queue (caller MUST hold `state-lock')."
  (let ((cell (list item)))
    (if (kernel-extension-write-tail ext)
        (setf (cdr (kernel-extension-write-tail ext)) cell
              (kernel-extension-write-tail ext) cell)
        (setf (kernel-extension-write-head ext) cell
              (kernel-extension-write-tail ext) cell))
    (when (eq (ext-write-item-kind item) :submit)
      (incf (kernel-extension-queued-submits ext))
      (incf (kernel-extension-queued-submit-bytes ext) (ext-write-item-octets item)))
    (sb-concurrency:open-gate (kernel-extension-write-gate ext))))

(defun %write-queue-pop-locked (ext)
  "Pop and return the head `ext-write-item' from EXT, or NIL (caller holds `state-lock')."
  (let ((head (kernel-extension-write-head ext)))
    (when head
      (let ((item (car head)))
        (setf (kernel-extension-write-head ext) (cdr head))
        (unless (kernel-extension-write-head ext)
          (setf (kernel-extension-write-tail ext) nil))
        (when (eq (ext-write-item-kind item) :submit)
          (setf (kernel-extension-queued-submits ext)
                (max 0 (1- (kernel-extension-queued-submits ext)))
                (kernel-extension-queued-submit-bytes ext)
                (max 0 (- (kernel-extension-queued-submit-bytes ext)
                          (ext-write-item-octets item)))))
        item))))

(defun %write-queue-purge-submit-locked (ext ext-id)
  "Remove any unsent `:submit' for EXT-ID from EXT's outbound queue (caller holds `state-lock').
Returns T if removed (so no `(cancel EXT-ID)' needs to be sent), or NIL if already sent."
  (let ((prev nil)
        (cur (kernel-extension-write-head ext)))
    (loop while cur
          for item = (car cur)
          do (when (and (eq (ext-write-item-kind item) :submit)
                        (eql (ext-write-item-id item) ext-id))
               (if prev
                   (setf (cdr prev) (cdr cur))
                   (setf (kernel-extension-write-head ext) (cdr cur)))
               (when (eq cur (kernel-extension-write-tail ext))
                 (setf (kernel-extension-write-tail ext) prev))
               (setf (kernel-extension-queued-submits ext)
                     (max 0 (1- (kernel-extension-queued-submits ext)))
                     (kernel-extension-queued-submit-bytes ext)
                     (max 0 (- (kernel-extension-queued-submit-bytes ext)
                               (ext-write-item-octets item))))
               (return-from %write-queue-purge-submit-locked t))
             (setf prev cur
                   cur (cdr cur)))
    nil))

(defun extension-fail-all-pending (ext code reason)
  "Mark EXT dead, clear unsent submits, wake writer thread, and atomically fail pending calls."
  (let ((calls '()))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (setf (kernel-extension-alive-p ext) nil)
      ;; Retain only control items (e.g. `:quit') so large unsent submits are freed immediately.
      (let ((kept-head nil)
            (kept-tail nil))
        (dolist (item (kernel-extension-write-head ext))
          (unless (eq (ext-write-item-kind item) :submit)
            (let ((cell (list item)))
              (if kept-tail
                  (setf (cdr kept-tail) cell
                        kept-tail cell)
                  (setf kept-head cell
                        kept-tail cell)))))
        (setf (kernel-extension-write-head ext) kept-head
              (kernel-extension-write-tail ext) kept-tail
              (kernel-extension-queued-submits ext) 0
              (kernel-extension-queued-submit-bytes ext) 0))
      (maphash (lambda (id call)
                 (declare (ignore id))
                 (unless (ext-call-terminal call)
                   (setf (ext-call-terminal call) (list :error code reason))
                   (push call calls)))
               (kernel-extension-pending ext))
      (clrhash (kernel-extension-pending ext)))
    (sb-concurrency:open-gate (kernel-extension-write-gate ext))
    (dolist (call calls)
      (sb-concurrency:open-gate (ext-call-gate call)))))

(defun extension-enqueue-submit (ext ext-id job-kw input)
  "Serialize and enqueue a `:submit' frame subject to count and UTF-8 octet caps."
  (let* ((line (message-string (list 'submit ext-id job-kw input)))
         (octets (utf8-octet-length line)))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (unless (kernel-extension-alive-p ext)
        (extension-error "Extension ~A is not running" (kernel-extension-name ext)))
      (when (or (>= (kernel-extension-queued-submits ext) *extension-max-queued-writes*)
                (> (+ (kernel-extension-queued-submit-bytes ext) octets)
                   *extension-max-queued-write-bytes*))
        (extension-error "Extension ~A outbound write queue limit exceeded"
                         (kernel-extension-name ext)))
      (%write-queue-push-locked ext (make-ext-write-item :submit ext-id octets line)))
    t))

(defun extension-enqueue-cancel (ext ext-id)
  "Cancel EXT-ID: purge its unsent submit in place if still queued, else enqueue `(cancel ID)'.
Control cancellations bypass `:submit' queue saturation so they are never silently dropped."
  (let* ((line (message-string (list 'cancel ext-id)))
         (octets (utf8-octet-length line)))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (when (kernel-extension-alive-p ext)
        (unless (%write-queue-purge-submit-locked ext ext-id)
          (%write-queue-push-locked ext (make-ext-write-item :cancel ext-id octets line)))))
    t))

(defun extension-enqueue-quit (ext)
  "Enqueue a control `(quit)' frame unconditionally for graceful shutdown."
  (let* ((line (message-string '(quit)))
         (octets (utf8-octet-length line)))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (%write-queue-push-locked ext (make-ext-write-item :quit nil octets line)))
    t))

(defun extension-unregister (ext)
  "Remove EXT and its jobs from global registries if EXT is still the registered instance."
  (sb-thread:with-mutex (*extensions-lock*)
    (when (eq (gethash (kernel-extension-name ext) *extensions*) ext)
      (remhash (kernel-extension-name ext) *extensions*)
      (dolist (job-kw (kernel-extension-jobs ext))
        (remhash job-kw *jobs*))
      t)))

(defun extension-retire (ext code reason &key (send-quit nil))
  "Unregister EXT, fail all pending calls, and terminate its subprocess at most once."
  (extension-unregister ext)
  (when send-quit
    (ignore-errors (extension-enqueue-quit ext)))
  (extension-fail-all-pending ext code reason)
  (let ((should-terminate nil))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (unless (kernel-extension-terminated-p ext)
        (setf (kernel-extension-terminated-p ext) t
              should-terminate t)))
    (when should-terminate
      (terminate-extension-process (kernel-extension-process ext)
                                   (kernel-extension-in-stream ext)
                                   (kernel-extension-out-stream ext)
                                   :grace-seconds (if send-quit 0.15d0 0.0d0)))))

(defun extension-writer-loop (ext)
  "Dedicated writer thread draining outbound wire frames to EXT's stdin."
  (let ((in (kernel-extension-in-stream ext)))
    (loop
      (let ((item nil)
            (done nil))
        (sb-thread:with-mutex ((kernel-extension-state-lock ext))
          (setf item (%write-queue-pop-locked ext))
          (unless item
            (if (not (kernel-extension-alive-p ext))
                (setf done t)
                (sb-concurrency:close-gate (kernel-extension-write-gate ext)))))
        (cond
          (item
           (handler-case
               (progn
                 (write-string (ext-write-item-line item) in)
                 (write-char #\Newline in)
                 (finish-output in))
             (error (err)
               (extension-retire
                ext :extension-exited
                (format nil "Write to extension ~A failed: ~A" (kernel-extension-name ext) err))
               (return))))
          (done (return))
          (t
           (sb-concurrency:wait-on-gate (kernel-extension-write-gate ext) :timeout 0.05)))))))

(defun extension-handle-line (ext line)
  "Dispatch one wire response LINE from EXT.
Enforces `*extension-max-new-keywords*' before calling `read-message'.
Returns T on valid message, or NIL on protocol violation (caller retires EXT)."
  (let* ((remaining (max 0 (- *extension-max-new-keywords*
                              (kernel-extension-interned-keywords ext))))
         (new-kws (count-new-wire-keywords line remaining)))
    (when (eq new-kws :exceeded)
      (return-from extension-handle-line nil))
    (incf (kernel-extension-interned-keywords ext) new-kws))
  (let ((datum (handler-case (read-message line)
                 (error () :parse-error)))
        (line-octets (utf8-octet-length line)))
    (when (or (eq datum :parse-error)
              (not (consp datum))
              (not (integerp (second datum))))
      (return-from extension-handle-line nil))
    (let* ((tag (first datum))
           (id (second datum))
           (len (length datum)))
      (unless (or (and (eq tag :chunk) (= len 3))
                  (and (eq tag :ok) (= len 3))
                  (and (eq tag :err) (= len 4))
                  (and (eq tag :cancelled) (= len 2)))
        (return-from extension-handle-line nil))
      (let ((wake-call nil)
            (cancel-overflow-id nil))
        (sb-thread:with-mutex ((kernel-extension-state-lock ext))
          (let ((call (gethash id (kernel-extension-pending ext))))
            (when (and call (null (ext-call-terminal call)))
              (case tag
                (:chunk
                 (if (or (>= (ext-call-queued-chunks call) *extension-max-queued-chunks*)
                         (> (+ (ext-call-queued-bytes call) line-octets)
                            *extension-max-queued-bytes*))
                     (progn
                       (remhash id (kernel-extension-pending ext))
                       (setf (ext-call-terminal call)
                             (list :error :chunk-limit-exceeded
                                   "Extension exceeded maximum buffered chunks or octets")
                             wake-call call
                             cancel-overflow-id id))
                     (progn
                       (incf (ext-call-queued-chunks call))
                       (incf (ext-call-queued-bytes call) line-octets)
                       (sb-concurrency:enqueue (cons line-octets (third datum))
                                               (ext-call-chunks call))
                       (setf wake-call call))))
                (:ok
                 (remhash id (kernel-extension-pending ext))
                 (setf (ext-call-terminal call) (list :ok (third datum))
                       wake-call call))
                (:err
                 (remhash id (kernel-extension-pending ext))
                 (setf (ext-call-terminal call)
                       (list :error (third datum)
                             (if (stringp (fourth datum))
                                 (fourth datum)
                                 (format nil "~A" (or (fourth datum) "extension error"))))
                       wake-call call))
                (:cancelled
                 (remhash id (kernel-extension-pending ext))
                 (setf (ext-call-terminal call) (list :cancelled)
                       wake-call call))))))
        (when cancel-overflow-id
          (extension-enqueue-cancel ext cancel-overflow-id))
        (when wake-call
          (sb-concurrency:open-gate (ext-call-gate wake-call)))
        t))))

(defun extension-reader-loop (ext)
  "Dedicated reader thread pumping bounded newline-terminated frames from EXT's stdout."
  (let ((out (kernel-extension-out-stream ext))
        (fail-code :extension-exited)
        (fail-msg (format nil "Extension ~A exited unexpectedly" (kernel-extension-name ext))))
    (unwind-protect
         (handler-case
             (loop for line = (read-bounded-line out *extension-max-line-chars*)
                   while line
                   do (cond
                        ((eq line :too-long)
                         (setf fail-code :protocol-error
                               fail-msg (format nil "Extension ~A response exceeded ~D chars"
                                                (kernel-extension-name ext)
                                                *extension-max-line-chars*))
                         (return))
                        ((eq line :unterminated)
                         (setf fail-code :protocol-error
                               fail-msg (format nil "Extension ~A sent unterminated response frame"
                                                (kernel-extension-name ext)))
                         (return))
                        ((not (extension-handle-line ext line))
                         (setf fail-code :protocol-error
                               fail-msg (format nil "Extension ~A sent malformed or over-budget wire response"
                                                (kernel-extension-name ext)))
                         (return))))
           (error () nil))
      (extension-retire ext fail-code fail-msg))))

(defun extension-drain-chunks (ext call)
  "Emit all queued chunks from CALL to the current kernel request."
  (loop
    (multiple-value-bind (entry ok) (sb-concurrency:dequeue (ext-call-chunks call))
      (unless ok (return))
      (let ((octet-size (car entry))
            (chunk (cdr entry)))
        (sb-thread:with-mutex ((kernel-extension-state-lock ext))
          (setf (ext-call-queued-chunks call)
                (max 0 (1- (ext-call-queued-chunks call)))
                (ext-call-queued-bytes call)
                (max 0 (- (ext-call-queued-bytes call) octet-size))))
        (emit chunk)))))

(defun extension-call (ext job-kw input)
  "Forward JOB-KW with INPUT to mounted sidecar EXT, streaming chunks and cancellation."
  (let ((call nil)
        (ext-id 0)
        (submitted nil)
        (settled nil))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (unless (kernel-extension-alive-p ext)
        (extension-error "Extension ~A is not running" (kernel-extension-name ext)))
      (setf ext-id (incf (kernel-extension-next-id ext))
            call (make-ext-call ext-id)
            (gethash ext-id (kernel-extension-pending ext)) call))
    (unwind-protect
         (progn
           (extension-enqueue-submit ext ext-id job-kw input)
           (setf submitted t)
           (loop
             (extension-drain-chunks ext call)
             (let ((term (sb-thread:with-mutex ((kernel-extension-state-lock ext))
                           (ext-call-terminal call))))
               (cond
                 (term
                  (setf settled t)
                  ;; Drain any chunks published before the terminal frame across all terminal outcomes.
                  (extension-drain-chunks ext call)
                  (ecase (first term)
                    (:ok
                     (return (second term)))
                    (:error
                     (extension-error "Extension ~A (~A): ~A"
                                      (kernel-extension-name ext)
                                      (or (second term) :error)
                                      (or (third term) "failed")))
                    (:cancelled
                     (let ((tok (current-cancel-token)))
                       (when tok (cancel! tok)))
                     (checkpoint)
                     (extension-error "Extension ~A cancelled request ~D"
                                      (kernel-extension-name ext) ext-id))))
                 (t
                  (checkpoint)
                  (sb-concurrency:wait-on-gate (ext-call-gate call) :timeout 0.05)
                  (sb-thread:with-mutex ((kernel-extension-state-lock ext))
                    (when (and (null (ext-call-terminal call))
                               (zerop (ext-call-queued-chunks call)))
                      (sb-concurrency:close-gate (ext-call-gate call)))))))))
      ;; Guaranteed cleanup on normal error OR non-local `cancelled' throw from `emit'/`checkpoint'.
      ;; Only forward `(cancel ID)' if the submit was actually admitted to the outbound queue.
      (unless settled
        (let ((removed nil))
          (sb-thread:with-mutex ((kernel-extension-state-lock ext))
            (when (gethash ext-id (kernel-extension-pending ext))
              (remhash ext-id (kernel-extension-pending ext))
              (setf removed t)))
          (when (and removed submitted)
            (extension-enqueue-cancel ext ext-id)))))))

(defun mount-extension (name program &key (args '()) (handshake-timeout *extension-handshake-timeout*))
  "Spawn sidecar PROGRAM as extension NAME, validate handshake, and register its jobs.
Rejects duplicate extension names, stalled partial/multibyte handshakes, and any
job colliding with `*jobs*' (fail-closed).  Startup is transactional."
  (unless (valid-extension-name-p name)
    (extension-error "Invalid extension name: ~S" name))
  (unless (and (stringp program) (plusp (length program)))
    (extension-error "Extension ~A requires non-empty program path" name))
  (sb-thread:with-mutex (*extensions-lock*)
    (when (gethash name *extensions*)
      (extension-error "Extension ~A is already mounted" name)))
  (let ((proc nil)
        (in-stream nil)
        (out-stream nil)
        (handshake-thread nil)
        (ext nil)
        (mounted nil))
    (unwind-protect
         (progn
           (handler-case
               (setf proc (sb-ext:run-program program args
                                              :input :stream
                                              :output :stream
                                              :error nil
                                              :wait nil
                                              :search t
                                              :external-format '(:utf-8 :newline :lf
                                                                 :replacement #\REPLACEMENT_CHARACTER)))
             (error (err)
               (extension-error "Failed to spawn extension ~A (~A): ~A" name program err)))
           (setf in-stream (sb-ext:process-input proc)
                 out-stream (sb-ext:process-output proc))
           (multiple-value-bind (hello-line h-thr)
               (read-handshake-with-timeout out-stream name handshake-timeout)
             (setf handshake-thread h-thr)
             (cond
               ((eq hello-line :timeout)
                (extension-error "Extension ~A timed out waiting for handshake" name))
               ((eq hello-line :too-long)
                (extension-error "Extension ~A handshake exceeded max length" name))
               ((eq hello-line :unterminated)
                (extension-error "Extension ~A closed stdout with unterminated handshake" name))
               ((null hello-line)
                (extension-error "Extension ~A closed stdout before handshake" name))
               (t
                (let ((new-kws (count-new-wire-keywords hello-line *extension-max-new-keywords*)))
                  (when (eq new-kws :exceeded)
                    (extension-error "Extension ~A handshake exceeded keyword budget" name))
                  (let* ((datum (handler-case (read-message hello-line)
                                  (error (err)
                                    (extension-error "Extension ~A sent unparseable handshake: ~A"
                                                     name err))))
                         (jobs (validate-extension-hello name datum)))
                    (setf ext (make-kernel-extension name program args proc in-stream out-stream jobs)
                          (kernel-extension-interned-keywords ext) new-kws)
                    (sb-thread:with-mutex (*extensions-lock*)
                      (when (gethash name *extensions*)
                        (extension-error "Extension ~A is already mounted" name))
                      (dolist (job-kw jobs)
                        (when (gethash job-kw *jobs*)
                          (extension-error "Extension ~A job ~S collides with existing kernel job"
                                           name job-kw)))
                      (setf (gethash name *extensions*) ext)
                      (dolist (job-kw jobs)
                        (let ((kw job-kw))
                          (setf (gethash kw *jobs*)
                                (make-job kw :io (lambda (input)
                                                   (extension-call ext kw input)))))))
                    (setf (kernel-extension-writer-thread ext)
                          (sb-thread:make-thread
                           (lambda () (extension-writer-loop ext))
                           :name (format nil "ext-writer-~A" name)))
                    (setf (kernel-extension-reader-thread ext)
                          (sb-thread:make-thread
                           (lambda () (extension-reader-loop ext))
                           :name (format nil "ext-reader-~A" name)))
                    (setf mounted ext)
                    ext))))))
      (unless mounted
        (if ext
            (progn
              (extension-retire ext :mount-failed
                                (format nil "Extension ~A failed to start" name))
              (dolist (thr (list (kernel-extension-writer-thread ext)
                                 (kernel-extension-reader-thread ext)))
                (when (and thr (sb-thread:thread-alive-p thr))
                  (ignore-errors (sb-thread:join-thread thr :timeout 1)))))
            (terminate-extension-process proc in-stream out-stream :grace-seconds 0.0d0))
        (when (and handshake-thread (sb-thread:thread-alive-p handshake-thread))
          (ignore-errors (sb-thread:join-thread handshake-thread :timeout 1)))))))

(defun unmount-extension (name)
  "Unmount and terminate extension NAME, removing its registered jobs from `*jobs*'."
  (let ((ext (sb-thread:with-mutex (*extensions-lock*)
               (gethash name *extensions*))))
    (when ext
      (extension-retire ext :unmounted (format nil "Extension ~A unmounted" name)
                        :send-quit t)
      (dolist (thr (list (kernel-extension-writer-thread ext)
                         (kernel-extension-reader-thread ext)))
        (when (and thr (sb-thread:thread-alive-p thr))
          (ignore-errors (sb-thread:join-thread thr :timeout 1))))
      t)))

(defun unmount-all-extensions ()
  "Unmount and terminate all mounted sidecar extensions."
  (let ((names (sb-thread:with-mutex (*extensions-lock*)
                 (loop for k being the hash-keys of *extensions* collect k))))
    (dolist (name names)
      (unmount-extension name)))
  t)

(defun list-mounted-extensions ()
  "Return deterministic sorted list of `(NAME :jobs (KW ...))' for mounted extensions."
  (sb-thread:with-mutex (*extensions-lock*)
    (sort (loop for ext being the hash-values of *extensions*
                collect (list (kernel-extension-name ext)
                              :jobs (copy-list (kernel-extension-jobs ext))))
          #'string<
          :key #'first)))

(defun snapshot-extensions-and-jobs (&key (include-experimental-plan nil))
  "Atomically snapshot mounted `:extensions' and registered `:jobs' under `*extensions-lock*'."
  (sb-thread:with-mutex (*extensions-lock*)
    (values
     (sort (loop for ext being the hash-values of *extensions*
                 collect (list (kernel-extension-name ext)
                               :jobs (copy-list (kernel-extension-jobs ext))))
           #'string<
           :key #'first)
     (sort (loop for name being the hash-keys of *jobs*
                 when (or include-experimental-plan
                          (not (member name '(:plan-compile :plan-run :plan-resume
                                              :plan-abort :plan-export)
                                       :test #'eq)))
                   collect name)
           #'string<))))

(pushnew #'unmount-all-extensions *background-stoppers*)
