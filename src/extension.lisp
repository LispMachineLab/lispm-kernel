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
;;;   - Reuses `lispm-kernel/wire' line-delimited S-exp protocol over stdio:
;;;       Extension -> Kernel: (hello :protocol 1 :extension NAME :jobs (:j1 ...))
;;;       Kernel -> Extension: (submit ID JOB INPUT) / (cancel ID) / (quit)
;;;       Extension -> Kernel: (chunk ID VAL) / (ok ID VAL) / (err ID CODE MSG) / (cancelled ID)
;;;   - Fail-closed on protocol mismatch, partial/timed-out handshake, oversized
;;;     or malformed responses, or job-name collision with built-in/extension jobs.
;;;   - Dedicated writer thread with bounded queue ensures stdin stalls never
;;;     block cancellation or kernel shutdown; bounded response frame size and
;;;     per-call byte/chunk budgets bound memory; fatal protocol errors retire
;;;     the subprocess and remove its advertised availability.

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
  "Maximum undrained response bytes buffered per in-flight extension call.")

(defparameter *extension-max-queued-writes* 512
  "Maximum outbound wire lines buffered for an extension's writer thread.")

(defstruct (ext-call (:constructor make-ext-call (id)) (:copier nil))
  "One in-flight request routed to a mounted sidecar extension."
  (id 0 :type integer :read-only t)
  (gate (sb-concurrency:make-gate :name "ext-call" :open nil) :read-only t)
  ;; Queue elements are `(BYTE-SIZE . CHUNK-DATUM)'.
  (chunks (sb-concurrency:make-queue :name "ext-call-chunks") :read-only t)
  (queued-chunks 0 :type fixnum)
  (queued-bytes 0 :type fixnum)
  ;; Atomic terminal publication: nil while pending, or
  ;; `(:ok VALUE)', `(:error CODE MESSAGE)', or `(:cancelled)'.
  (terminal nil))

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
  (write-queue (sb-concurrency:make-queue :name "kernel-extension-writes") :read-only t)
  (write-gate (sb-concurrency:make-gate :name "kernel-extension-write-gate" :open nil) :read-only t)
  (queued-writes 0 :type fixnum)
  (next-id 0 :type integer)
  (pending (make-hash-table :test 'eql) :type hash-table :read-only t)
  (alive-p t :type boolean)
  (terminated-p nil :type boolean)
  (reader-thread nil)
  (writer-thread nil))

(defvar *extensions-lock* (sb-thread:make-mutex :name "kernel-extensions")
  "Mutex protecting the global `*extensions*' registry and job collision checks.")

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

(defun read-line-with-timeout (stream timeout-seconds &optional (max-chars *extension-max-handshake-chars*))
  "Read one newline-terminated line from STREAM within TIMEOUT-SECONDS without blocking.
Reads character-by-character while `listen' is true so a stalled partial line
cannot hang past TIMEOUT-SECONDS.  Returns string, `:timeout', `:too-long', or NIL (EOF)."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-seconds internal-time-units-per-second))))
        (buf (make-array 128 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop
      (handler-case
          (cond
            ((listen stream)
             (let ((ch (read-char stream nil :eof)))
               (cond
                 ((eq ch :eof)
                  (return (if (plusp (length buf))
                              (string-right-trim '(#\Return) (copy-seq buf))
                              nil)))
                 ((char= ch #\Newline)
                  (return (string-right-trim '(#\Return) (copy-seq buf))))
                 ((>= (length buf) max-chars)
                  (return :too-long))
                 (t
                  (vector-push-extend ch buf)))))
            ((>= (get-internal-real-time) deadline)
             (return :timeout))
            (t
             (sleep 0.005)))
        (stream-error () (return nil))))))

(defun read-bounded-line (stream &optional (max-chars *extension-max-line-chars*))
  "Read one newline-terminated line from STREAM capped at MAX-CHARS.
Returns string, `:too-long', or NIL on EOF/stream-error."
  (let ((buf (make-array 128 :element-type 'character :adjustable t :fill-pointer 0)))
    (handler-case
        (loop
          (let ((ch (read-char stream nil :eof)))
            (cond
              ((eq ch :eof)
               (return (if (plusp (length buf))
                           (string-right-trim '(#\Return) (copy-seq buf))
                           nil)))
              ((char= ch #\Newline)
               (return (string-right-trim '(#\Return) (copy-seq buf))))
              ((>= (length buf) max-chars)
               (return :too-long))
              (t
               (vector-push-extend ch buf)))))
      (stream-error () nil))))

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

(defun extension-fail-all-pending (ext code reason)
  "Mark EXT dead, wake its writer thread, and atomically fail all in-flight calls."
  (let ((calls '()))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (setf (kernel-extension-alive-p ext) nil)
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

(defun extension-enqueue-line (ext form &key (allow-when-dying nil))
  "Serialize FORM and enqueue it for EXT's writer thread without blocking on I/O.
Returns T if enqueued, or signals `extension-error' if EXT is dead or backpressured."
  (let ((line (message-string form)))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (unless (or allow-when-dying (kernel-extension-alive-p ext))
        (extension-error "Extension ~A is not running" (kernel-extension-name ext)))
      (when (and (not allow-when-dying)
                 (>= (kernel-extension-queued-writes ext) *extension-max-queued-writes*))
        (extension-error "Extension ~A write queue is full" (kernel-extension-name ext)))
      (incf (kernel-extension-queued-writes ext))
      (sb-concurrency:enqueue line (kernel-extension-write-queue ext))
      (sb-concurrency:open-gate (kernel-extension-write-gate ext)))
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
    (ignore-errors (extension-enqueue-line ext '(quit) :allow-when-dying t)))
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
  "Dedicated writer thread draining outbound wire lines to EXT's stdin."
  (let ((in (kernel-extension-in-stream ext)))
    (loop
      (multiple-value-bind (line ok) (sb-concurrency:dequeue (kernel-extension-write-queue ext))
        (cond
          (ok
           (sb-thread:with-mutex ((kernel-extension-state-lock ext))
             (setf (kernel-extension-queued-writes ext)
                   (max 0 (1- (kernel-extension-queued-writes ext)))))
           (handler-case
               (progn
                 (write-string line in)
                 (write-char #\Newline in)
                 (finish-output in))
             (error (err)
               (extension-retire
                ext :extension-exited
                (format nil "Write to extension ~A failed: ~A" (kernel-extension-name ext) err))
               (return))))
          (t
           (let ((done nil))
             (sb-thread:with-mutex ((kernel-extension-state-lock ext))
               (cond
                 ((not (kernel-extension-alive-p ext))
                  (setf done t))
                 ((zerop (kernel-extension-queued-writes ext))
                  (sb-concurrency:close-gate (kernel-extension-write-gate ext)))))
             (when done (return))
             (sb-concurrency:wait-on-gate (kernel-extension-write-gate ext) :timeout 0.05))))))))

(defun extension-handle-line (ext line)
  "Dispatch one wire response LINE from EXT.
Returns T on valid message, or NIL on protocol violation (caller retires EXT)."
  (let ((datum (handler-case (read-message line)
                 (error () :parse-error)))
        (line-bytes (length line)))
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
                         (> (+ (ext-call-queued-bytes call) line-bytes)
                            *extension-max-queued-bytes*))
                     (progn
                       (remhash id (kernel-extension-pending ext))
                       (setf (ext-call-terminal call)
                             (list :error :chunk-limit-exceeded
                                   "Extension exceeded maximum buffered chunks or bytes")
                             wake-call call
                             cancel-overflow-id id))
                     (progn
                       (incf (ext-call-queued-chunks call))
                       (incf (ext-call-queued-bytes call) line-bytes)
                       (sb-concurrency:enqueue (cons line-bytes (third datum))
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
          (ignore-errors (extension-enqueue-line ext (list 'cancel cancel-overflow-id))))
        (when wake-call
          (sb-concurrency:open-gate (ext-call-gate wake-call)))
        t))))

(defun extension-reader-loop (ext)
  "Dedicated reader thread pumping bounded response lines from EXT's stdout."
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
                        ((not (extension-handle-line ext line))
                         (setf fail-code :protocol-error
                               fail-msg (format nil "Extension ~A sent malformed wire response"
                                                (kernel-extension-name ext)))
                         (return))))
           (error () nil))
      (extension-retire ext fail-code fail-msg))))

(defun extension-drain-chunks (ext call)
  "Emit all queued chunks from CALL to the current kernel request."
  (loop
    (multiple-value-bind (entry ok) (sb-concurrency:dequeue (ext-call-chunks call))
      (unless ok (return))
      (let ((byte-size (car entry))
            (chunk (cdr entry)))
        (sb-thread:with-mutex ((kernel-extension-state-lock ext))
          (setf (ext-call-queued-chunks call)
                (max 0 (1- (ext-call-queued-chunks call)))
                (ext-call-queued-bytes call)
                (max 0 (- (ext-call-queued-bytes call) byte-size))))
        (emit chunk)))))

(defun extension-call (ext job-kw input)
  "Forward JOB-KW with INPUT to mounted sidecar EXT, streaming chunks and cancellation."
  (let ((call nil)
        (ext-id 0)
        (settled nil))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (unless (kernel-extension-alive-p ext)
        (extension-error "Extension ~A is not running" (kernel-extension-name ext)))
      (setf ext-id (incf (kernel-extension-next-id ext))
            call (make-ext-call ext-id)
            (gethash ext-id (kernel-extension-pending ext)) call))
    (unwind-protect
         (progn
           (extension-enqueue-line ext (list 'submit ext-id job-kw input))
           (loop
             (extension-drain-chunks ext call)
             (let ((term (sb-thread:with-mutex ((kernel-extension-state-lock ext))
                           (ext-call-terminal call))))
               (cond
                 (term
                  (setf settled t)
                  (ecase (first term)
                    (:ok
                     (extension-drain-chunks ext call)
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
      (unless settled
        (let ((removed nil))
          (sb-thread:with-mutex ((kernel-extension-state-lock ext))
            (when (gethash ext-id (kernel-extension-pending ext))
              (remhash ext-id (kernel-extension-pending ext))
              (setf removed t)))
          (when removed
            (ignore-errors (extension-enqueue-line ext (list 'cancel ext-id)))))))))

(defun mount-extension (name program &key (args '()) (handshake-timeout *extension-handshake-timeout*))
  "Spawn sidecar PROGRAM as extension NAME, validate handshake, and register its jobs.
Rejects duplicate extension names, stalled partial handshakes, and any job
colliding with `*jobs*' (fail-closed)."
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
        (mounted nil))
    (unwind-protect
         (progn
           (handler-case
               (setf proc (sb-ext:run-program program args
                                              :input :stream
                                              :output :stream
                                              :error nil
                                              :wait nil
                                              :search t))
             (error (err)
               (extension-error "Failed to spawn extension ~A (~A): ~A" name program err)))
           (setf in-stream (sb-ext:process-input proc)
                 out-stream (sb-ext:process-output proc))
           (let ((hello-line (read-line-with-timeout out-stream handshake-timeout)))
             (cond
               ((eq hello-line :timeout)
                (extension-error "Extension ~A timed out waiting for handshake" name))
               ((eq hello-line :too-long)
                (extension-error "Extension ~A handshake exceeded max length" name))
               ((null hello-line)
                (extension-error "Extension ~A closed stdout before handshake" name))
               (t
                (let* ((datum (handler-case (read-message hello-line)
                                (error (err)
                                  (extension-error "Extension ~A sent unparseable handshake: ~A"
                                                   name err))))
                       (jobs (validate-extension-hello name datum))
                       (ext (make-kernel-extension name program args proc in-stream out-stream jobs)))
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
                  ext)))))
      (unless mounted
        (terminate-extension-process proc in-stream out-stream :grace-seconds 0.0d0)))))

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

(pushnew #'unmount-all-extensions *background-stoppers*)
