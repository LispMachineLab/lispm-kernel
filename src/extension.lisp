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
;;;   - Fail-closed on protocol mismatch, handshake timeout, or job-name collision
;;;     with built-in kernel jobs or other mounted extensions.
;;;   - Fault-isolated: extension crashes fail only in-flight extension requests.

(in-package #:lispm-kernel)

(define-condition extension-error (job-error)
  ()
  (:documentation "Structured error signalled when mounting or calling a kernel extension."))

(defun extension-error (control &rest arguments)
  "Signal `extension-error' formatted with CONTROL and ARGUMENTS."
  (signal-kernel-error 'extension-error control arguments))

(defparameter *extension-handshake-timeout* 5.0d0
  "Maximum seconds to wait for an extension's initial `(hello ...)' line.")

(defstruct (ext-call (:constructor make-ext-call (id)) (:copier nil))
  "One in-flight request routed to a mounted sidecar extension."
  (id 0 :type integer :read-only t)
  (gate (sb-concurrency:make-gate :name "ext-call" :open nil) :read-only t)
  (chunks (sb-concurrency:make-queue :name "ext-call-chunks") :read-only t)
  (status :pending :type (member :pending :ok :error :cancelled))
  (result nil)
  (error-code nil)
  (error-message nil :type (or null string)))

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
  (lock (sb-thread:make-mutex :name "kernel-extension") :read-only t)
  (next-id 0 :type integer)
  (pending (make-hash-table :test 'eql) :type hash-table :read-only t)
  (alive-p t :type boolean)
  (reader-thread nil))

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
Signals `extension-error' on invalid syntax, protocol mismatch, or empty jobs."
  (unless (and (consp datum) (eq (first datum) :hello) (evenp (length (rest datum))))
    (extension-error "Extension ~A sent invalid handshake: ~S" expected-name datum))
  (let* ((plist (rest datum))
         (proto (getf plist :protocol))
         (ext-name (getf plist :extension))
         (jobs (getf plist :jobs)))
    (unless (eql proto +protocol+)
      (extension-error "Extension ~A protocol ~S does not match kernel protocol ~D"
                       expected-name proto +protocol+))
    (when (and ext-name (not (and (stringp ext-name) (string= ext-name expected-name))))
      (extension-error "Extension ~A declared mismatched name ~S" expected-name ext-name))
    (unless (and (consp jobs) (every #'keywordp jobs))
      (extension-error "Extension ~A must declare a non-empty list of keyword :jobs, got ~S"
                       expected-name jobs))
    (let ((unique (remove-duplicates jobs :test #'eq)))
      (unless (= (length unique) (length jobs))
        (extension-error "Extension ~A declared duplicate :jobs" expected-name))
      (sort (copy-list unique) #'string<))))

(defun read-line-with-timeout (stream timeout-seconds)
  "Read one line from STREAM within TIMEOUT-SECONDS, or return `:timeout' / NIL."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-seconds internal-time-units-per-second)))))
    (loop
      (handler-case
          (if (listen stream)
              (let ((line (read-line stream nil nil)))
                (return (and line (string-right-trim '(#\Return) line))))
              (if (>= (get-internal-real-time) deadline)
                  (return :timeout)
                  (sleep 0.01)))
        (stream-error () (return nil))))))

(defun extension-fail-all-pending (ext reason)
  "Mark EXT dead and fail all in-flight calls with REASON."
  (let ((calls '()))
    (sb-thread:with-mutex ((kernel-extension-lock ext))
      (setf (kernel-extension-alive-p ext) nil)
      (maphash (lambda (id call)
                 (declare (ignore id))
                 (push call calls))
               (kernel-extension-pending ext))
      (clrhash (kernel-extension-pending ext)))
    (dolist (call calls)
      (setf (ext-call-status call) :error
            (ext-call-error-code call) :extension-exited
            (ext-call-error-message call) reason)
      (sb-concurrency:open-gate (ext-call-gate call)))))

(defun extension-handle-line (ext line)
  "Dispatch one wire response LINE from EXT to its matching pending `ext-call'."
  (let ((datum (handler-case (read-message line)
                 (error () nil))))
    (when (and (consp datum) (integerp (second datum)))
      (let* ((tag (first datum))
             (id (second datum))
             (call (sb-thread:with-mutex ((kernel-extension-lock ext))
                     (let ((c (gethash id (kernel-extension-pending ext))))
                       (when (and c (member tag '(:ok :err :cancelled) :test #'eq))
                         (remhash id (kernel-extension-pending ext)))
                       c))))
        (when call
          (case tag
            (:chunk
             (sb-concurrency:enqueue (third datum) (ext-call-chunks call))
             (sb-concurrency:open-gate (ext-call-gate call)))
            (:ok
             (setf (ext-call-status call) :ok
                   (ext-call-result call) (third datum))
             (sb-concurrency:open-gate (ext-call-gate call)))
            (:err
             (setf (ext-call-status call) :error
                   (ext-call-error-code call) (third datum)
                   (ext-call-error-message call)
                   (if (stringp (fourth datum))
                       (fourth datum)
                       (format nil "~A" (or (fourth datum) "extension error"))))
             (sb-concurrency:open-gate (ext-call-gate call)))
            (:cancelled
             (setf (ext-call-status call) :cancelled)
             (sb-concurrency:open-gate (ext-call-gate call)))))))))

(defun extension-reader-loop (ext)
  "Dedicated reader thread pumping responses from EXT's stdout."
  (let ((out (kernel-extension-out-stream ext)))
    (unwind-protect
         (handler-case
             (loop for line = (read-line out nil nil)
                   while line
                   do (extension-handle-line ext (string-right-trim '(#\Return) line)))
           (error () nil))
      (extension-fail-all-pending
       ext (format nil "Extension ~A exited unexpectedly" (kernel-extension-name ext))))))

(defun extension-send-line (ext form)
  "Serialize FORM and write one wire line to EXT's stdin under its mutex."
  (let ((line (message-string form)))
    (sb-thread:with-mutex ((kernel-extension-lock ext))
      (unless (kernel-extension-alive-p ext)
        (extension-error "Extension ~A is not running" (kernel-extension-name ext)))
      (handler-case
          (let ((in (kernel-extension-in-stream ext)))
            (write-string line in)
            (write-char #\Newline in)
            (finish-output in))
        (stream-error (err)
          (setf (kernel-extension-alive-p ext) nil)
          (extension-error "Write to extension ~A failed: ~A"
                           (kernel-extension-name ext) err))))))

(defun extension-drain-chunks (call)
  "Emit all queued chunks from CALL to the current kernel request."
  (loop
    (multiple-value-bind (chunk ok) (sb-concurrency:dequeue (ext-call-chunks call))
      (unless ok (return))
      (emit chunk))))

(defun extension-call (ext job-kw input)
  "Forward JOB-KW with INPUT to mounted sidecar EXT, streaming chunks and cancellation."
  (let ((call nil)
        (ext-id 0))
    (sb-thread:with-mutex ((kernel-extension-lock ext))
      (unless (kernel-extension-alive-p ext)
        (extension-error "Extension ~A is not running" (kernel-extension-name ext)))
      (setf ext-id (incf (kernel-extension-next-id ext))
            call (make-ext-call ext-id)
            (gethash ext-id (kernel-extension-pending ext)) call))
    (handler-case
        (extension-send-line ext (list 'submit ext-id job-kw input))
      (error (err)
        (sb-thread:with-mutex ((kernel-extension-lock ext))
          (remhash ext-id (kernel-extension-pending ext)))
        (error err)))
    (loop
      (extension-drain-chunks call)
      (let ((status (ext-call-status call)))
        (case status
          (:ok
           (extension-drain-chunks call)
           (return (ext-call-result call)))
          (:error
           (extension-error "Extension ~A (~A): ~A"
                            (kernel-extension-name ext)
                            (or (ext-call-error-code call) :error)
                            (or (ext-call-error-message call) "failed")))
          (:cancelled
           (let ((tok (current-cancel-token)))
             (when tok (cancel! tok)))
           (checkpoint)
           (extension-error "Extension ~A cancelled request ~D"
                            (kernel-extension-name ext) ext-id))
          (:pending
           (let ((tok (current-cancel-token)))
             (when (and tok (cancelled-p tok))
               (ignore-errors (extension-send-line ext (list 'cancel ext-id)))
               (sb-thread:with-mutex ((kernel-extension-lock ext))
                 (remhash ext-id (kernel-extension-pending ext)))
               (checkpoint)))
           (sb-concurrency:wait-on-gate (ext-call-gate call) :timeout 0.05)
           (when (eq (ext-call-status call) :pending)
             (sb-concurrency:close-gate (ext-call-gate call)))))))))

(defun terminate-extension-process (proc in-stream out-stream)
  "Cleanly shut down and reap sidecar process PROC and its stdio streams."
  (when in-stream
    (ignore-errors
      (write-line (message-string '(quit)) in-stream)
      (finish-output in-stream))
    (ignore-errors (close in-stream :abort t)))
  (when out-stream
    (ignore-errors (close out-stream :abort t)))
  (when proc
    (let ((deadline (+ (get-internal-real-time)
                       (round (* 0.5d0 internal-time-units-per-second)))))
      (loop while (and (sb-ext:process-alive-p proc)
                       (< (get-internal-real-time) deadline))
            do (sleep 0.01)))
    (when (sb-ext:process-alive-p proc)
      (ignore-errors (sb-ext:process-kill proc 15))
      (sleep 0.05))
    (when (sb-ext:process-alive-p proc)
      (ignore-errors (sb-ext:process-kill proc 9)))
    (ignore-errors (sb-ext:process-wait proc))
    (ignore-errors (sb-ext:process-close proc))))

(defun mount-extension (name program &key (args '()) (handshake-timeout *extension-handshake-timeout*))
  "Spawn sidecar PROGRAM as extension NAME, validate handshake, and register its jobs.
Rejects duplicate extension names and any job colliding with `*jobs*' (fail-closed)."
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
                  (setf (kernel-extension-reader-thread ext)
                        (sb-thread:make-thread
                         (lambda () (extension-reader-loop ext))
                         :name (format nil "ext-reader-~A" name)))
                  (setf mounted ext)
                  ext)))))
      (unless mounted
        (terminate-extension-process proc in-stream out-stream)))))

(defun unmount-extension (name)
  "Unmount and terminate extension NAME, removing its registered jobs from `*jobs*'."
  (let ((ext nil))
    (sb-thread:with-mutex (*extensions-lock*)
      (setf ext (gethash name *extensions*))
      (when ext
        (remhash name *extensions*)
        (dolist (job-kw (kernel-extension-jobs ext))
          (remhash job-kw *jobs*))))
    (when ext
      (extension-fail-all-pending ext (format nil "Extension ~A unmounted" name))
      (terminate-extension-process (kernel-extension-process ext)
                                   (kernel-extension-in-stream ext)
                                   (kernel-extension-out-stream ext))
      (let ((thr (kernel-extension-reader-thread ext)))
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
