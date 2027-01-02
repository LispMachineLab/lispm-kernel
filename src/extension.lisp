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
;;;   - Reuses `lispm-kernel/wire' line-delimited S-exp protocol over strict
;;;     UTF-8 stdio pipes:
;;;       Extension -> Kernel: (hello :protocol 1 :extension NAME :jobs (:j1 ...))
;;;       Kernel -> Extension: (submit ID JOB INPUT) / (cancel ID) / (quit)
;;;       Extension -> Kernel: (chunk ID VAL) / (ok ID VAL) / (err ID CODE MSG) / (cancelled ID)
;;;   - Fail-closed on protocol mismatch, partial/timed-out handshake (including
;;;     stalled partial multibyte UTF-8), invalid UTF-8, unterminated/oversized/
;;;     unserializable/malformed responses, unbounded keyword interning, or
;;;     job-name collisions.
;;;   - Bounded `:io' pool isolation via per-extension `*extension-max-in-flight*',
;;;     aggregate pool cap derived from `*io-workers*', and `*extension-call-timeout*'
;;;     checked across wait and chunk draining.
;;;   - Strict stream ownership: subprocess is killed first, worker threads are
;;;     joined before `sb-ext:process-close' closes stdio streams, and `:terminated'
;;;     / `done-gate' are published only after confirmed process + thread exit.

(in-package #:lispm-kernel)

(define-condition extension-error (job-error)
  ()
  (:documentation "Structured error signalled when mounting or calling a kernel extension."))

(defun extension-error (control &rest arguments)
  "Signal `extension-error' formatted with CONTROL and ARGUMENTS."
  (signal-kernel-error 'extension-error control arguments))

(defparameter *extension-handshake-timeout* 5.0d0
  "Maximum seconds to wait for an extension's initial `(hello ...)' line.")

(defparameter *extension-call-timeout* 60.0d0
  "Maximum seconds an individual extension call may occupy a kernel `:io' worker.")

(defparameter *extension-max-in-flight* 2
  "Maximum concurrent in-flight calls permitted per extension.")

(defparameter *extension-max-handshake-chars* 65536
  "Maximum logical characters accepted in an extension's handshake line.")

(defparameter *extension-max-line-chars* (* 1024 1024)
  "Maximum logical characters accepted in any single response line from an extension.")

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

(defvar *extension-pool-lock* (sb-thread:make-mutex :name "kernel-extension-pool")
  "Mutex protecting aggregate extension in-flight count across all mounted extensions.")

(defvar *extension-total-in-flight* 0
  "Total concurrent calls currently active across all mounted extensions.")

(defun effective-extension-pool-cap ()
  "Return maximum aggregate concurrent extension calls for the running kernel.
For `io-workers >= 2', reserves at least half of the `:io' pool for core jobs.
For a single-worker (`--io-workers 1') kernel, permits at most 1 extension call
at a time (bounded by `*extension-call-timeout*')."
  (let ((io-count (if *kernel* (max 1 (kernel-io-workers *kernel*)) 4)))
    (max 1 (min *extension-max-in-flight*
                (max 1 (floor io-count 2))))))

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
  ;; Owned `(JOB-KW . JOB-STRUCT)' pairs registered in `*jobs*' for safe ownership-checked removal.
  (job-entries '() :type list)
  ;; Lock hierarchy: `*jobs-lock*' -> `state-lock' (never reverse).
  ;; `*extension-pool-lock*' is leaf-only (never holds or acquires other locks).
  (state-lock (sb-thread:make-mutex :name "kernel-extension-state") :read-only t)
  ;; FIFO outbound queue protected by `state-lock' (head/tail cons pointers).
  (write-head nil :type list)
  (write-tail nil :type list)
  (write-gate (sb-concurrency:make-gate :name "kernel-extension-write-gate" :open nil) :read-only t)
  (queued-submits 0 :type fixnum)
  (queued-submit-bytes 0 :type fixnum)
  (in-flight 0 :type fixnum)
  (interned-keywords 0 :type fixnum)
  (next-id 0 :type integer)
  (pending (make-hash-table :test 'eql) :type hash-table :read-only t)
  ;; Lifecycle state machine: `:running' -> `:retiring' -> `:terminated'.
  ;; `:terminated' and `done-gate' are published ONLY after process AND worker threads exit.
  (state :running :type (member :running :retiring :terminated))
  (retire-owner nil :type boolean)
  (start-gate (sb-concurrency:make-gate :name "kernel-extension-start" :open nil) :read-only t)
  (done-gate (sb-concurrency:make-gate :name "kernel-extension-done" :open nil) :read-only t)
  (reader-thread nil)
  (writer-thread nil))

(defvar *extensions* (make-hash-table :test 'equal)
  "Active mounted sidecar extensions keyed by extension name string (protected by `*jobs-lock*').")

(defvar *retiring-extensions* '()
  "Sidecar extension instances currently retiring until final cleanup completes (protected by `*jobs-lock*').")

(defun valid-extension-name-p (name)
  "Return true when NAME is a non-empty safe extension identifier."
  (and (stringp name)
       (<= 1 (length name) 64)
       (every (lambda (ch)
                (or (alphanumericp ch) (char= ch #\-) (char= ch #\_)))
              name)))

(defun wire-serializable-p (datum)
  "Return true when DATUM can be losslessly serialized by `lispm-kernel/wire:message-string'."
  (handler-case
      (progn (message-string datum) t)
    (wire-error () nil)))

(defun wire-serializable-keyword-p (kw)
  "Return true when KW is a keyword that `lispm-kernel/wire:message-string' accepts."
  (and (keywordp kw) (wire-serializable-p kw)))

(defun read-extension-message (line remaining-budget)
  "Parse wire LINE using `lispm-kernel/wire:read-message' under REMAINING-BUDGET new keywords.
Returns `(values DATUM USED-KEYWORDS OK-P)', preserving USED-KEYWORDS even when parsing fails."
  (let* ((budget-box (cons (max 0 remaining-budget) 0))
         (lispm-kernel/wire:*new-keyword-budget* budget-box)
         (datum nil)
         (ok nil))
    (handler-case
        (progn
          (setf datum (read-message line)
                ok t))
      (error () (setf ok nil)))
    (values datum (cdr budget-box) ok)))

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

(defun strip-single-trailing-cr (string)
  "Remove at most one trailing `#\\Return' from STRING (normalizing CRLF without over-stripping)."
  (let ((len (length string)))
    (if (and (plusp len) (char= (char string (1- len)) #\Return))
        (subseq string 0 (1- len))
        string)))

(defun read-bounded-line (stream &optional (max-chars *extension-max-line-chars*))
  "Read one newline-terminated line from STREAM capped at MAX-CHARS logical characters.
Allows one optional `#\\Return' immediately before `#\\Newline' without charging it
against MAX-CHARS.  Returns string, `:too-long', `:unterminated', `:encoding-error',
or NIL (clean EOF)."
  (let ((buf (make-array 128 :element-type 'character :adjustable t :fill-pointer 0)))
    (handler-case
        (loop
          (let ((ch (read-char stream nil :eof)))
            (cond
              ((eq ch :eof)
               (return (if (plusp (length buf)) :unterminated nil)))
              ((char= ch #\Newline)
               (let ((line (strip-single-trailing-cr (copy-seq buf))))
                 (return (if (> (length line) max-chars) :too-long line))))
              ;; Allow up to (1+ max-chars) buffered chars so a trailing #\Return before #\Newline fits.
              ((>= (length buf) (1+ max-chars))
               (return :too-long))
              (t
               (vector-push-extend ch buf)))))
      (sb-int:stream-decoding-error () :encoding-error)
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

(defun wait-process-exit-bounded (proc timeout-seconds)
  "Poll `sb-ext:process-alive-p' for PROC up to TIMEOUT-SECONDS.
Returns T if PROC has exited, NIL if still alive at deadline."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-seconds internal-time-units-per-second)))))
    (loop
      (unless (sb-ext:process-alive-p proc)
        (return t))
      (when (>= (get-internal-real-time) deadline)
        (return nil))
      (sleep 0.01))))

(defun kill-process-bounded (proc &key (grace-seconds 0.15d0))
  "Terminate PROC with strictly bounded waiting WITHOUT closing its stdio streams.
Caller MUST NOT call `sb-ext:process-close' until all stream-owning threads have exited.
Returns T when PROC is confirmed no longer alive, NIL if still alive at deadline."
  (unless proc
    (return-from kill-process-bounded t))
  (when (plusp grace-seconds)
    (wait-process-exit-bounded proc grace-seconds))
  (when (sb-ext:process-alive-p proc)
    (ignore-errors (sb-ext:process-kill proc 15))
    (wait-process-exit-bounded proc 0.10d0))
  (when (sb-ext:process-alive-p proc)
    (ignore-errors (sb-ext:process-kill proc 9))
    (wait-process-exit-bounded proc 0.20d0))
  (not (sb-ext:process-alive-p proc)))

(defun join-other-thread-bounded (thr timeout-seconds)
  "Join THR (which MUST NOT be the current thread) up to TIMEOUT-SECONDS.
Returns T when THR is confirmed stopped (or nil), NIL if still alive."
  (cond
    ((null thr) t)
    ((eq thr sb-thread:*current-thread*) nil)
    ((not (sb-thread:thread-alive-p thr)) t)
    (t
     (ignore-errors (sb-thread:join-thread thr :timeout timeout-seconds))
     (not (sb-thread:thread-alive-p thr)))))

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

(defun extension-enqueue-submit (ext ext-id job-kw input)
  "Serialize and enqueue a `:submit' frame subject to count and UTF-8 octet caps."
  (let* ((line (message-string (list 'submit ext-id job-kw input)))
         (octets (utf8-octet-length line)))
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (unless (eq (kernel-extension-state ext) :running)
        (extension-error "Extension ~A is not running" (kernel-extension-name ext)))
      (when (or (>= (kernel-extension-queued-submits ext) *extension-max-queued-writes*)
                (> (+ (kernel-extension-queued-submit-bytes ext) octets)
                   *extension-max-queued-write-bytes*))
        (extension-error "Extension ~A outbound write queue limit exceeded"
                         (kernel-extension-name ext)))
      (%write-queue-push-locked ext (make-ext-write-item :submit ext-id octets line)))
    t))

(defun %enqueue-cancel-locked (ext ext-id)
  "Purge unsent submit for EXT-ID or enqueue `(cancel EXT-ID)' (caller holds `state-lock')."
  (when (eq (kernel-extension-state ext) :running)
    (unless (%write-queue-purge-submit-locked ext ext-id)
      (let* ((line (message-string (list 'cancel ext-id)))
             (octets (utf8-octet-length line)))
        (%write-queue-push-locked ext (make-ext-write-item :cancel ext-id octets line))))))

(defun extension-unregister (ext)
  "Remove EXT and ONLY its owned job structs from `*extensions*' and `*jobs*' under `*jobs-lock*'."
  (sb-thread:with-mutex (*jobs-lock*)
    (when (eq (gethash (kernel-extension-name ext) *extensions*) ext)
      (remhash (kernel-extension-name ext) *extensions*))
    (dolist (entry (kernel-extension-job-entries ext))
      (let ((kw (car entry))
            (owned-job (cdr entry)))
        (when (eq (gethash kw *jobs*) owned-job)
          (remhash kw *jobs*))))
    t))

(defun %mark-extension-terminated (ext)
  "Close process/streams (caller verified process and worker threads exited), mark `:terminated',
remove from `*retiring-extensions*', and open `done-gate'."
  (let ((proc (kernel-extension-process ext)))
    (when proc
      ;; Safe now: both worker threads are confirmed exited before `process-close' closes stdio.
      (ignore-errors (sb-ext:process-close proc))))
  (sb-thread:with-mutex (*jobs-lock*)
    (setf *retiring-extensions* (delete ext *retiring-extensions* :test #'eq)))
  (sb-thread:with-mutex ((kernel-extension-state-lock ext))
    (setf (kernel-extension-state ext) :terminated))
  (sb-concurrency:open-gate (kernel-extension-done-gate ext))
  t)

(defun extension-finalize (ext send-quit)
  "Execute bounded shutdown of EXT on a non-worker thread:
1. Open `start-gate' so newly spawned workers cannot stall before observing `:retiring'.
2. Kill subprocess WITHOUT closing streams (pipe EOF/EPIPE unblocks worker threads).
3. Join both worker threads with bounded timeout.
4. Only once subprocess AND both threads are confirmed exited, call `process-close',
   publish `:terminated', and open `done-gate'.
5. If bounded sync cleanup times out, delegate completion to a background finalizer
   thread (which re-verifies all termination predicates before closing) while keeping
   EXT tracked in `*retiring-extensions*'; if thread creation fails, release
   `retire-owner' so subsequent cleanup can retry."
  (sb-concurrency:open-gate (kernel-extension-start-gate ext))
  (let* ((proc (kernel-extension-process ext))
         (proc-done (kill-process-bounded proc :grace-seconds (if send-quit 0.15d0 0.0d0)))
         (writer-done (join-other-thread-bounded (kernel-extension-writer-thread ext) 1.0))
         (reader-done (join-other-thread-bounded (kernel-extension-reader-thread ext) 1.0)))
    (cond
      ((and proc-done writer-done reader-done)
       (%mark-extension-terminated ext))
      (t
       (let ((reaper
               (ignore-errors
                 (sb-thread:make-thread
                  (lambda ()
                    (when proc
                      (ignore-errors (sb-ext:process-wait proc)))
                    (let ((w (kernel-extension-writer-thread ext))
                          (r (kernel-extension-reader-thread ext)))
                      (when (and w (sb-thread:thread-alive-p w))
                        (ignore-errors (sb-thread:join-thread w)))
                      (when (and r (sb-thread:thread-alive-p r))
                        (ignore-errors (sb-thread:join-thread r)))
                      (if (and (or (null proc) (not (sb-ext:process-alive-p proc)))
                               (or (null w) (not (sb-thread:thread-alive-p w)))
                               (or (null r) (not (sb-thread:thread-alive-p r))))
                          (%mark-extension-terminated ext)
                          (sb-thread:with-mutex ((kernel-extension-state-lock ext))
                            (setf (kernel-extension-retire-owner ext) nil)))))
                  :name (format nil "ext-reaper-~A" (kernel-extension-name ext))))))
         (unless reaper
           (sb-thread:with-mutex ((kernel-extension-state-lock ext))
             (setf (kernel-extension-retire-owner ext) nil))))
       nil))))

(defun extension-retire (ext code reason &key (send-quit nil))
  "Atomically transition EXT `:running -> :retiring', unregister it, fail pending calls,
and coordinate finalization.  When invoked from a worker thread (`writer-thread' or
`reader-thread'), delegates finalization to a dedicated coordinator thread so the worker
exits cleanly before `process-close' and `done-gate'.
Returns T ONLY when process and both worker threads are confirmed `:terminated'."
  (let ((calls '())
        (is-owner nil)
        (is-worker (or (eq sb-thread:*current-thread* (kernel-extension-writer-thread ext))
                       (eq sb-thread:*current-thread* (kernel-extension-reader-thread ext))))
        (quit-line (when send-quit (message-string '(quit)))))
    ;; Single atomic critical section: stop admission, drop unsent submits, fail pending,
    ;; optionally append `(quit)', and elect exactly one retirement owner.
    (sb-thread:with-mutex ((kernel-extension-state-lock ext))
      (when (eq (kernel-extension-state ext) :running)
        (setf (kernel-extension-state ext) :retiring))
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
      (when (and quit-line (not (kernel-extension-retire-owner ext)))
        (%write-queue-push-locked
         ext (make-ext-write-item :quit nil (utf8-octet-length quit-line) quit-line)))
      (maphash (lambda (id call)
                 (declare (ignore id))
                 (unless (ext-call-terminal call)
                   (setf (ext-call-terminal call) (list :error code reason))
                   (push call calls)))
               (kernel-extension-pending ext))
      (clrhash (kernel-extension-pending ext))
      (unless (kernel-extension-retire-owner ext)
        (setf (kernel-extension-retire-owner ext) t
              is-owner t)))
    (sb-concurrency:open-gate (kernel-extension-write-gate ext))
    (dolist (call calls)
      (sb-concurrency:open-gate (ext-call-gate call)))
    ;; Track in `*retiring-extensions*' before removing from active `*extensions*'.
    (sb-thread:with-mutex (*jobs-lock*)
      (when is-owner
        (pushnew ext *retiring-extensions* :test #'eq)))
    (extension-unregister ext)
    (cond
      ((and is-owner is-worker)
       ;; Delegate finalization to a non-worker thread so this worker returns and exits cleanly.
       ;; If thread creation fails, release `retire-owner' so subsequent unmount can recover.
       (let ((coord
               (ignore-errors
                 (sb-thread:make-thread
                  (lambda () (extension-finalize ext send-quit))
                  :name (format nil "ext-finalize-~A" (kernel-extension-name ext))))))
         (unless coord
           (sb-thread:with-mutex ((kernel-extension-state-lock ext))
             (setf (kernel-extension-retire-owner ext) nil))))
       nil)
      (is-owner
       (extension-finalize ext send-quit))
      (is-worker
       ;; Another thread already owns retirement; return immediately so owner can join us.
       nil)
      (t
       (sb-concurrency:wait-on-gate (kernel-extension-done-gate ext) :timeout 2.0)
       (eq (sb-thread:with-mutex ((kernel-extension-state-lock ext))
             (kernel-extension-state ext))
           :terminated)))))

(defun extension-writer-loop (ext)
  "Dedicated writer thread draining outbound wire frames to EXT's stdin."
  (sb-concurrency:wait-on-gate (kernel-extension-start-gate ext))
  (let ((in (kernel-extension-in-stream ext)))
    (loop
      (let ((item nil)
            (done nil))
        (sb-thread:with-mutex ((kernel-extension-state-lock ext))
          (setf item (%write-queue-pop-locked ext))
          (unless item
            (if (not (eq (kernel-extension-state ext) :running))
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
Enforces `*extension-max-new-keywords*' directly inside `read-message' (preserving
accounting across parse errors) and validates wire serializability of payloads.
Returns T on valid message, or NIL on protocol violation (caller retires EXT)."
  (let* ((remaining (max 0 (- *extension-max-new-keywords*
                              (kernel-extension-interned-keywords ext))))
         (line-octets (utf8-octet-length line)))
    (multiple-value-bind (datum used-kws ok)
        (read-extension-message line remaining)
      (incf (kernel-extension-interned-keywords ext) used-kws)
      (when (or (not ok)
                (not (consp datum))
                (not (integerp (second datum))))
        (return-from extension-handle-line nil))
      (let* ((tag (first datum))
             (id (second datum))
             (len (length datum)))
        (unless (or (and (eq tag :chunk) (= len 3) (wire-serializable-p (third datum)))
                    (and (eq tag :ok) (= len 3) (wire-serializable-p (third datum)))
                    (and (eq tag :err) (= len 4)
                         (wire-serializable-keyword-p (third datum))
                         (stringp (fourth datum)))
                    (and (eq tag :cancelled) (= len 2)))
          (return-from extension-handle-line nil))
        (let ((wake-call nil))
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
                               wake-call call)
                         (%enqueue-cancel-locked ext id))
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
                         (list :error (third datum) (fourth datum))
                         wake-call call))
                  (:cancelled
                   (remhash id (kernel-extension-pending ext))
                   (setf (ext-call-terminal call) (list :cancelled)
                         wake-call call))))))
          (when wake-call
            (sb-concurrency:open-gate (ext-call-gate wake-call)))
          t)))))

(defun extension-reader-loop (ext)
  "Dedicated reader thread pumping strict UTF-8 newline-terminated frames from EXT's stdout."
  (sb-concurrency:wait-on-gate (kernel-extension-start-gate ext))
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
                        ((eq line :encoding-error)
                         (setf fail-code :protocol-error
                               fail-msg (format nil "Extension ~A sent invalid UTF-8 response"
                                                (kernel-extension-name ext)))
                         (return))
                        ((not (extension-handle-line ext line))
                         (setf fail-code :protocol-error
                               fail-msg (format nil "Extension ~A sent malformed or over-budget wire response"
                                                (kernel-extension-name ext)))
                         (return))))
           (error () nil))
      (extension-retire ext fail-code fail-msg))))

(defun extension-drain-chunks (ext call deadline job-kw)
  "Emit queued chunks from CALL to the current kernel request, enforcing DEADLINE."
  (loop
    (when (and deadline (>= (get-internal-real-time) deadline))
      (extension-error "Extension ~A timed out after ~,2Fs on ~S"
                       (kernel-extension-name ext) *extension-call-timeout* job-kw))
    (multiple-value-bind (entry ok) (sb-concurrency:dequeue (ext-call-chunks call))
      (unless ok (return))
      (let ((octet-size (car entry))
            (chunk (cdr entry)))
        (sb-thread:with-mutex ((kernel-extension-state-lock ext))
          (setf (ext-call-queued-chunks call)
                (max 0 (1- (ext-call-queued-chunks call)))
                (ext-call-queued-bytes call)
                (max 0 (- (ext-call-queued-bytes call) octet-size))))
        (multiple-value-bind (emitted status) (emit chunk :deadline deadline)
          (declare (ignore emitted))
          (when (eq status :timeout)
            (extension-error "Extension ~A timed out after ~,2Fs on ~S"
                             (kernel-extension-name ext) *extension-call-timeout* job-kw)))))))

(defun extension-call (ext job-kw input)
  "Forward JOB-KW with INPUT to mounted sidecar EXT with per-extension and aggregate pool caps."
  (let ((call nil)
        (ext-id 0)
        (pool-acquired nil)
        (ext-acquired nil)
        (submitted nil)
        (settled nil)
        (deadline (+ (get-internal-real-time)
                     (round (* *extension-call-timeout* internal-time-units-per-second))))
        (pool-cap (effective-extension-pool-cap))
        (kernel *kernel*))
    (unwind-protect
         (progn
           (if kernel
               (sb-thread:with-mutex ((kernel-ext-pool-lock kernel))
                 (when (>= (kernel-ext-in-flight kernel) pool-cap)
                   (extension-error "Extension pool busy (max ~D aggregate concurrent calls)" pool-cap))
                 (incf (kernel-ext-in-flight kernel))
                 (setf pool-acquired t))
               (sb-thread:with-mutex (*extension-pool-lock*)
                 (when (>= *extension-total-in-flight* pool-cap)
                   (extension-error "Extension pool busy (max ~D aggregate concurrent calls)" pool-cap))
                 (incf *extension-total-in-flight*)
                 (setf pool-acquired t)))
           (sb-thread:with-mutex ((kernel-extension-state-lock ext))
             (unless (eq (kernel-extension-state ext) :running)
               (extension-error "Extension ~A is not running" (kernel-extension-name ext)))
             (when (>= (kernel-extension-in-flight ext) *extension-max-in-flight*)
               (extension-error "Extension ~A busy (max ~D concurrent calls)"
                                (kernel-extension-name ext) *extension-max-in-flight*))
             (incf (kernel-extension-in-flight ext))
             (setf ext-acquired t
                   ext-id (incf (kernel-extension-next-id ext))
                   call (make-ext-call ext-id)
                   (gethash ext-id (kernel-extension-pending ext)) call))
           (extension-enqueue-submit ext ext-id job-kw input)
           (setf submitted t)
           (loop
             (extension-drain-chunks ext call deadline job-kw)
             (let ((term (sb-thread:with-mutex ((kernel-extension-state-lock ext))
                           (ext-call-terminal call))))
               (cond
                 (term
                  (setf settled t)
                  ;; Drain any chunks published before the terminal frame across all terminal outcomes.
                  (extension-drain-chunks ext call deadline job-kw)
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
                 ((>= (get-internal-real-time) deadline)
                  (extension-error "Extension ~A timed out after ~,2Fs on ~S"
                                   (kernel-extension-name ext) *extension-call-timeout* job-kw))
                 (t
                  (checkpoint)
                  (sb-concurrency:wait-on-gate (ext-call-gate call) :timeout 0.05)
                  (sb-thread:with-mutex ((kernel-extension-state-lock ext))
                    (when (and (null (ext-call-terminal call))
                               (zerop (ext-call-queued-chunks call)))
                      (sb-concurrency:close-gate (ext-call-gate call)))))))))
      (when ext-acquired
        (sb-thread:with-mutex ((kernel-extension-state-lock ext))
          (setf (kernel-extension-in-flight ext)
                (max 0 (1- (kernel-extension-in-flight ext))))
          (unless settled
            (when (gethash ext-id (kernel-extension-pending ext))
              (remhash ext-id (kernel-extension-pending ext))
              (when submitted
                (%enqueue-cancel-locked ext ext-id))))))
      (when pool-acquired
        (if kernel
            (sb-thread:with-mutex ((kernel-ext-pool-lock kernel))
              (setf (kernel-ext-in-flight kernel)
                    (max 0 (1- (kernel-ext-in-flight kernel)))))
            (sb-thread:with-mutex (*extension-pool-lock*)
              (setf *extension-total-in-flight*
                    (max 0 (1- *extension-total-in-flight*)))))))))

(defun mount-extension (name program &key (args '()) (handshake-timeout *extension-handshake-timeout*))
  "Spawn sidecar PROGRAM as extension NAME, validate handshake, and register its jobs.
Rejects duplicate extension names, stalled partial/multibyte handshakes, invalid UTF-8,
and any job colliding with `*jobs*' (fail-closed).  Startup is transactional."
  (unless (valid-extension-name-p name)
    (extension-error "Invalid extension name: ~S" name))
  (unless (and (stringp program) (plusp (length program)))
    (extension-error "Extension ~A requires non-empty program path" name))
  (sb-thread:with-mutex (*jobs-lock*)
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
                                              :external-format '(:utf-8 :newline :lf)))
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
               ((eq hello-line :encoding-error)
                (extension-error "Extension ~A sent invalid UTF-8 in handshake" name))
               ((null hello-line)
                (extension-error "Extension ~A closed stdout before handshake" name))
               (t
                (multiple-value-bind (datum new-kws ok)
                    (read-extension-message hello-line *extension-max-new-keywords*)
                  (unless ok
                    (extension-error "Extension ~A sent unparseable or over-budget handshake" name))
                  (let* ((jobs (validate-extension-hello name datum))
                         (entries '()))
                    (setf ext (make-kernel-extension name program args proc in-stream out-stream jobs)
                          (kernel-extension-interned-keywords ext) new-kws)
                    ;; Pre-construct job entries before taking locks or mutating `*jobs*'.
                    (dolist (job-kw jobs)
                      (let* ((kw job-kw)
                             (job-obj (make-job kw :io (lambda (input)
                                                         (extension-call ext kw input)))))
                        (push (cons kw job-obj) entries)))
                    (setf (kernel-extension-job-entries ext) entries)
                    ;; Start worker threads BEFORE publishing into `*extensions*' / `*jobs*'
                    ;; so concurrent callers never observe an extension whose startup fails.
                    (setf (kernel-extension-writer-thread ext)
                          (sb-thread:make-thread
                           (lambda () (extension-writer-loop ext))
                           :name (format nil "ext-writer-~A" name)))
                    (setf (kernel-extension-reader-thread ext)
                          (sb-thread:make-thread
                           (lambda () (extension-reader-loop ext))
                           :name (format nil "ext-reader-~A" name)))
                    ;; Release `start-gate' ONLY after both worker thread slots are recorded.
                    (sb-concurrency:open-gate (kernel-extension-start-gate ext))
                    (sb-thread:with-mutex (*jobs-lock*)
                      (sb-thread:with-mutex ((kernel-extension-state-lock ext))
                        (unless (eq (kernel-extension-state ext) :running)
                          (extension-error "Extension ~A exited during startup" name))
                        (when (gethash name *extensions*)
                          (extension-error "Extension ~A is already mounted" name))
                        (dolist (job-kw jobs)
                          (when (gethash job-kw *jobs*)
                            (extension-error "Extension ~A job ~S collides with existing kernel job"
                                             name job-kw)))
                        (let ((inserted '())
                              (published nil))
                          (unwind-protect
                               (progn
                                 (dolist (entry entries)
                                   (setf (gethash (car entry) *jobs*) (cdr entry))
                                   (push entry inserted))
                                 (setf (gethash name *extensions*) ext
                                       published t
                                       mounted ext))
                            (unless published
                              (dolist (entry inserted)
                                (when (eq (gethash (car entry) *jobs*) (cdr entry))
                                  (remhash (car entry) *jobs*))))))))
                    ext))))))
      (unless mounted
        (when (and (null ext) proc)
          (setf ext (make-kernel-extension name program args proc in-stream out-stream '())
                (kernel-extension-reader-thread ext) handshake-thread))
        (when ext
          (extension-retire ext :mount-failed
                            (format nil "Extension ~A failed to start" name)))))))

(defun unmount-extension-instance (ext)
  "Unmount and terminate a specific `kernel-extension' instance EXT.
Returns T if process and worker threads stopped cleanly, NIL on bounded timeout."
  (when ext
    (extension-retire ext :unmounted
                      (format nil "Extension ~A unmounted" (kernel-extension-name ext))
                      :send-quit t)))

(defun unmount-extension (name)
  "Unmount and terminate extension NAME, removing its owned jobs from `*jobs*'."
  (let ((ext (sb-thread:with-mutex (*jobs-lock*)
               (gethash name *extensions*))))
    (when ext
      (unmount-extension-instance ext))))

(defun unmount-all-extensions ()
  "Unmount and terminate all mounted and retiring sidecar extension instances.
Never short-circuits: attempts cleanup of every instance and aggregates completion."
  (let ((instances (sb-thread:with-mutex (*jobs-lock*)
                     (remove-duplicates
                      (append (loop for ext being the hash-values of *extensions* collect ext)
                              (copy-list *retiring-extensions*))
                      :test #'eq)))
        (complete-p t))
    (dolist (ext instances complete-p)
      (handler-case
          (unless (unmount-extension-instance ext)
            (setf complete-p nil))
        (serious-condition ()
          (setf complete-p nil))))))

(defun list-mounted-extensions ()
  "Return deterministic sorted list of `(NAME :jobs (KW ...))' for mounted extensions."
  (sb-thread:with-mutex (*jobs-lock*)
    (sort (loop for ext being the hash-values of *extensions*
                collect (list (kernel-extension-name ext)
                              :jobs (copy-list (kernel-extension-jobs ext))))
          #'string<
          :key #'first)))

(defun snapshot-extensions-and-jobs (&key (include-experimental-plan nil))
  "Atomically snapshot mounted `:extensions' and registered `:jobs' under `*jobs-lock*'."
  (sb-thread:with-mutex (*jobs-lock*)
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
