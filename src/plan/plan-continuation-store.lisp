;;;; plan-continuation-store.lisp --- Resident continuation registry, frame stack, and HMAC helpers

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


;;; Resident continuation store, quiescent frame-stack records, atomic
;;; affine `:one-shot' admission, and HMAC-SHA256 primitives for
;;; `lispm-kernel/plan'.

(in-package #:lispm-kernel/plan)

;;;; Constants, Budgets & HMAC-SHA256

(defparameter *plan-max-splice-depth* 4
  "Maximum recursive nesting depth for dynamic `plan-splice' sub-plans.")

(defparameter *plan-max-resident-continuations* 256
  "Maximum resident continuations retained in memory before evicting oldest entries.")

(defparameter *plan-continuation-secret* nil
  "Process-wide 32-byte HMAC key for authenticating durable continuation snapshots.")

(defparameter *plan-continuation-secret-file* nil
  "Optional path to a 0600 persistent 32-byte HMAC key file (or env `LISPM_KERNEL_CONT_KEY_FILE').")

(defvar *plan-continuation-secret-lock* (sb-thread:make-mutex :name "plan-cont-secret"))

(defun random-octets (count)
  "Return a fresh octet vector of COUNT cryptographically random bytes from `/dev/urandom'."
  (let ((buf (make-array count :element-type '(unsigned-byte 8))))
    (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
      (let ((read (read-sequence buf in)))
        (unless (= read count)
          (error 'plan-continuation-error
                 :reason "Failed to read random bytes for continuation secret"))))
    buf))

(defun load-or-create-persistent-key (path)
  "Load a 32-byte HMAC key from PATH (verifying mode 0600) or create atomically with mode 0600."
  (if (probe-file path)
      (let ((st (sb-posix:stat path)))
        (unless (zerop (logand (sb-posix:stat-mode st) #o077))
          (error 'plan-continuation-error
                 :reason (format nil "Persistent continuation key ~S has overly permissive mode ~O (expected 0600)"
                                 path (logand (sb-posix:stat-mode st) #o777))))
        (let ((buf (make-array 32 :element-type '(unsigned-byte 8))))
          (with-open-file (in path :element-type '(unsigned-byte 8))
            (unless (= (read-sequence buf in) 32)
              (error 'plan-continuation-error
                     :reason (format nil "Persistent continuation key ~S is truncated" path))))
          buf))
      (let ((key (random-octets 32)))
        (ensure-directories-exist path)
        (let ((fd (sb-posix:open path
                                 (logior sb-posix:o-creat sb-posix:o-excl sb-posix:o-wronly)
                                 #o600)))
          (unwind-protect
               (let ((stream (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8)
                                                       :auto-close nil)))
                 (write-sequence key stream)
                 (finish-output stream))
            (sb-posix:close fd)))
        key)))

(defun continuation-hmac-key ()
  "Return `(VALUES KEY-OCTETS KEY-ID)' using persistent key file when configured, else process key."
  (sb-thread:with-mutex (*plan-continuation-secret-lock*)
    (let ((key-file (or *plan-continuation-secret-file*
                        (let ((env (sb-posix:getenv "LISPM_KERNEL_CONT_KEY_FILE")))
                          (and (stringp env) (plusp (length env)) env)))))
      (unless *plan-continuation-secret*
        (setf *plan-continuation-secret*
              (if key-file
                  (load-or-create-persistent-key key-file)
                  (random-octets 32))))
      (values *plan-continuation-secret*
              (subseq (lispm-kernel/merkle:sha256-hex *plan-continuation-secret*) 0 16)))))

(defun hmac-sha256-hex (key message-octets)
  "Compute RFC 2104 HMAC-SHA256 over MESSAGE-OCTETS using KEY; return 64-char lowercase hex."
  (let* ((block-size 64)
         (k0 (if (> (length key) block-size)
                 (lispm-kernel/merkle:sha256-octets key)
                 key))
         (ipad (make-array (+ block-size (length message-octets))
                           :element-type '(unsigned-byte 8) :initial-element #x36))
         (opad (make-array (+ block-size 32)
                           :element-type '(unsigned-byte 8) :initial-element #x5c)))
    (dotimes (i (length k0))
      (let ((b (aref k0 i)))
        (setf (aref ipad i) (logxor b #x36)
              (aref opad i) (logxor b #x5c))))
    (replace ipad message-octets :start1 block-size)
    (let ((inner (lispm-kernel/merkle:sha256-octets ipad)))
      (replace opad inner :start1 block-size)
      (lispm-kernel/merkle:octets-hex (lispm-kernel/merkle:sha256-octets opad)))))

(defun constant-time-string= (a b)
  "Compare strings A and B in constant time when lengths match."
  (and (stringp a) (stringp b)
       (= (length a) (length b))
       (let ((diff 0))
         (dotimes (i (length a) (zerop diff))
           (setf diff (logior diff (logxor (char-code (char a i))
                                           (char-code (char b i)))))))))

(defun fresh-continuation-handle ()
  "Generate an unforgeable resident continuation handle string."
  (format nil "kh-~A" (lispm-kernel/merkle:octets-hex (random-octets 16))))

;;;; Frame Stack & Resident Continuation Records

(defstruct (waves-frame (:constructor make-waves-frame
                            (compiled next-index by-id ordered-ids
                             &key refs-by-target saw-world pending-calls))
                        (:copier nil))
  "Execution frame stepping through waves of a `compiled-plan' in O(1) via `compiled-plan-waves-vec'."
  (compiled nil :type compiled-plan :read-only t)
  (next-index 0 :type (integer 0) :read-only t)
  (by-id nil :type hash-table :read-only t)
  (ordered-ids '() :type list :read-only t)
  (refs-by-target nil :type hash-table :read-only t)
  (saw-world nil :type boolean :read-only t)
  (pending-calls '() :type list :read-only t))

(defstruct (branch-exit-frame (:constructor make-branch-exit-frame (branch-id return-ref parent-by-id))
                              (:copier nil))
  "Frame publishing the selected arm's explicit RETURN-REF into BRANCH-ID on exit."
  (branch-id "" :type string :read-only t)
  (return-ref nil :type plan-arg-ref :read-only t)
  (parent-by-id nil :type hash-table :read-only t))

(defstruct (splice-exit-frame (:constructor make-splice-exit-frame
                                  (splice-id return-ref parent-by-id parent-sandbox parent-ctx child-ctx
                                   &optional (out-type :any)))
                              (:copier nil))
  "Frame publishing a dynamic spliced sub-plan's explicit RETURN-REF into SPLICE-ID on exit."
  (splice-id "" :type string :read-only t)
  (return-ref nil :type plan-arg-ref :read-only t)
  (parent-by-id nil :type hash-table :read-only t)
  (parent-sandbox nil :type (or null algebraic-sandbox-policy) :read-only t)
  (parent-ctx nil :type (or null plan-exec-ctx) :read-only t)
  (child-ctx nil :type (or null plan-exec-ctx) :read-only t)
  (out-type :any :type value-type-tag :read-only t))

(defstruct (fallback-frame (:constructor make-fallback-frame
                               (backup-node backup-compiled parent-by-id parent-ctx local-ctx saw-world
                                &key (phase :primary) parent-ctx-snapshot))
                           (:copier nil))
  "Transactional recovery frame isolating primary side effects until commit."
  (phase :primary :type keyword :read-only t)
  (backup-node nil :type plan-node :read-only t)
  (backup-compiled nil :type compiled-plan :read-only t)
  (parent-by-id nil :type hash-table :read-only t)
  (parent-ctx nil :type plan-exec-ctx :read-only t)
  (local-ctx nil :type (or null plan-exec-ctx) :read-only t)
  (saw-world nil :type boolean :read-only t)
  (parent-ctx-snapshot nil :type list :read-only t))

(defstruct (resident-continuation (:constructor %make-resident-continuation) (:copier nil))
  "Immutable kernel-owned suspended continuation state plus atomic admission status."
  (handle "" :type string :read-only t)
  (workflow-id "" :type string :read-only t)
  (created-at 0 :type integer :read-only t)
  (state-cell (cons :live nil) :type cons :read-only t) ; CAS cell: :live -> :consumed | :aborted
  (frames '() :type list :read-only t)
  (root-compiled nil :type compiled-plan :read-only t)
  (source-sexp nil :type t :read-only t)
  (root "." :type string :read-only t)
  (registry nil :type hash-table :read-only t)
  (cache nil :type t :read-only t)
  (executors nil :type t :read-only t)
  (strict-par nil :type boolean :read-only t)
  (max-bytes nil :type (or null integer) :read-only t)
  (sandbox nil :type (or null algebraic-sandbox-policy) :read-only t)
  (consistency :snapshot :type keyword :read-only t)
  (splice-depth 0 :type (integer 0) :read-only t)
  (ctx-snapshot nil :type list :read-only t) ; (:staged-patches :observations :acc-bytes :counts ...)
  (pending-requests '() :type list :read-only t)
  (replay-policy '() :type list :read-only t)
  (estimated-bytes 0 :type (integer 0) :read-only t))

(defparameter *plan-max-resident-bytes* (* 64 1024 1024)
  "Aggregate byte budget for all resident continuations in `*resident-continuations*'.")

(defvar *resident-continuations-lock* (sb-thread:make-mutex :name "plan-resident-continuations"))
(defvar *resident-continuations* (make-hash-table :test #'equal))
(defvar *resident-continuations-bytes* 0)

(defvar *consumed-continuation-handles* (make-hash-table :test #'equal)
  "Bounded set of consumed one-shot handle tombstones so full execution state is freed on consumption.")

(defvar *consumed-continuation-ring* (make-array 1024 :initial-element nil)
  "O(1) circular ring buffer for evicting `*consumed-continuation-handles*'.")

(defvar *consumed-continuation-cursor* 0)

(defun clear-plan-continuations ()
  "Clear all resident continuation handles and consumed tombstones from memory."
  (sb-thread:with-mutex (*resident-continuations-lock*)
    (clrhash *resident-continuations*)
    (setf *resident-continuations-bytes* 0)
    (clrhash *consumed-continuation-handles*)
    (fill *consumed-continuation-ring* nil)
    (setf *consumed-continuation-cursor* 0))
  t)

(pushnew 'clear-plan-continuations *cache-clearers*)

(defun record-consumed-handle-locked (handle)
  "Record HANDLE as consumed under `*resident-continuations-lock*' in O(1) time."
  (unless (gethash handle *consumed-continuation-handles*)
    (let ((old (aref *consumed-continuation-ring* *consumed-continuation-cursor*)))
      (when old
        (remhash old *consumed-continuation-handles*))
      (setf (aref *consumed-continuation-ring* *consumed-continuation-cursor*) handle
            (gethash handle *consumed-continuation-handles*) t
            *consumed-continuation-cursor* (mod (1+ *consumed-continuation-cursor*)
                                                (length *consumed-continuation-ring*))))))

(defun evict-oldest-resident-locked ()
  "Evict the oldest resident continuation under `*resident-continuations-lock*'."
  (let ((oldest-key nil)
        (oldest-val nil)
        (oldest-ts nil))
    (maphash (lambda (k v)
               (when (or (null oldest-ts) (< (resident-continuation-created-at v) oldest-ts))
                 (setf oldest-key k oldest-val v oldest-ts (resident-continuation-created-at v))))
             *resident-continuations*)
    (when oldest-key
      (remhash oldest-key *resident-continuations*)
      (setf *resident-continuations-bytes*
            (max 0 (- *resident-continuations-bytes*
                      (resident-continuation-estimated-bytes oldest-val))))
      t)))

(defun store-resident-continuation (cont)
  "Register resident continuation CONT in `*resident-continuations*' with count and byte eviction."
  (let ((est (resident-continuation-estimated-bytes cont)))
    (when (> est *plan-max-resident-bytes*)
      (error 'plan-budget-error
             :reason (format nil "Continuation exceeds ~D-byte resident memory budget (~D bytes)"
                             *plan-max-resident-bytes* est)))
    (sb-thread:with-mutex (*resident-continuations-lock*)
      (loop while (and (plusp (hash-table-count *resident-continuations*))
                       (or (>= (hash-table-count *resident-continuations*) *plan-max-resident-continuations*)
                           (> (+ *resident-continuations-bytes* est) *plan-max-resident-bytes*)))
            do (unless (evict-oldest-resident-locked) (return)))
      (setf (gethash (resident-continuation-handle cont) *resident-continuations*) cont)
      (incf *resident-continuations-bytes* est)))
  (resident-continuation-handle cont))

(defun lookup-resident-continuation (handle)
  "Look up live resident continuation HANDLE without consuming its one-shot token."
  (multiple-value-bind (cont consumed-p)
      (sb-thread:with-mutex (*resident-continuations-lock*)
        (values (gethash handle *resident-continuations*)
                (gethash handle *consumed-continuation-handles*)))
    (when consumed-p
      (error 'plan-continuation-error
             :reason (format nil "One-shot continuation ~A already consumed" handle)))
    (unless cont
      (error 'plan-continuation-error
             :reason (format nil "Unknown or expired continuation handle ~A"
                             (format-diagnostic-value handle))))
    (let ((state (car (resident-continuation-state-cell cont))))
      (when (eq state :aborted)
        (error 'plan-continuation-error
               :reason (format nil "Continuation ~A was aborted" handle)))
      (when (and (eq (getf (resident-continuation-replay-policy cont) :kernel-replay :one-shot)
                     :one-shot)
                 (not (eq state :live)))
        (error 'plan-continuation-error
               :reason (format nil "One-shot continuation ~A already consumed" handle))))
    cont))

(defun commit-one-shot-admission (cont)
  "Atomically transition a `:one-shot' CONT from `:live' to `:consumed' and release its resident state."
  (let* ((cell (resident-continuation-state-cell cont))
         (policy (resident-continuation-replay-policy cont))
         (kernel-replay (getf policy :kernel-replay :one-shot))
         (handle (resident-continuation-handle cont)))
    (when (eq (car cell) :aborted)
      (error 'plan-continuation-error
             :reason (format nil "Continuation ~A was aborted" handle)))
    (when (eq kernel-replay :one-shot)
      (unless (eq :live (sb-ext:compare-and-swap (car cell) :live :consumed))
        (error 'plan-continuation-error
               :reason (format nil "One-shot continuation ~A already consumed" handle)))
      ;; Immediately evict consumed one-shot entry so its compiled plans/results/observations can be GC'd.
      (sb-thread:with-mutex (*resident-continuations-lock*)
        (when (remhash handle *resident-continuations*)
          (setf *resident-continuations-bytes*
                (max 0 (- *resident-continuations-bytes*
                          (resident-continuation-estimated-bytes cont)))))
        (record-consumed-handle-locked handle))))
  cont)

(defun abort-plan-continuation (handle)
  "Retire resident continuation HANDLE so future resume attempts fail closed."
  (check-type handle string)
  (let ((cont (sb-thread:with-mutex (*resident-continuations-lock*)
                (let ((found (gethash handle *resident-continuations*)))
                  (when found
                    (remhash handle *resident-continuations*)
                    (setf *resident-continuations-bytes*
                          (max 0 (- *resident-continuations-bytes*
                                    (resident-continuation-estimated-bytes found)))))
                  found))))
    (when cont
      (let ((cell (resident-continuation-state-cell cont)))
        (sb-ext:compare-and-swap (car cell) :live :aborted)))
    (list :ok t :aborted (not (null cont)) :handle (copy-seq handle))))

