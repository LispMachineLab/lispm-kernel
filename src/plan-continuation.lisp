;;;; plan-continuation.lisp --- Wave-boundary continuations, selective branches, splice, and resume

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

;;; Wave-boundary defunctionalized continuation engine for `lispm-kernel/plan':
;;;   - Exact pure predicate evaluation for `plan-branch'
;;;   - Monotonically attenuated dynamic `plan-splice' compilation & execution
;;;   - Quiescent frame-stack machine (`waves-frame', `branch-exit-frame',
;;;     `splice-exit-frame', transactional `fallback-frame')
;;;   - 4-dimension replay policy (`:kernel-replay', `:host-replay', `:forkable', `:durable')
;;;   - Resident continuation store with atomic affine `:one-shot' admission
;;;   - HMAC-SHA256 authenticated durable snapshots (proper-list wire format)
;;;   - Execution-time observation set verification (`:snapshot' vs `:frozen-prefix')
;;;   - Wire jobs `:plan-resume' and `:plan-abort'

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

;;;; Observation Set Verification & Context Cloning

(defun verify-observation-set (observations)
  "Verify every filesystem observation in OBSERVATIONS still matches disk; signal `plan-snapshot-stale-error'.
Deduplicates identical (path, stamp) observations while checking all conflicting stamps for a path."
  (let ((verified-disk (make-hash-table :test #'equal))
        (count 0))
    (declare (type fixnum count))
    (dolist (obs observations t)
      (when (zerop (logand count 63))
        (checkpoint))
      (incf count)
      (let* ((path (getf obs :path))
             (expected-kind (getf obs :kind))
             (cur (multiple-value-bind (cached found-p)
                      (and (stringp path) (gethash path verified-disk))
                    (if found-p
                        cached
                        (let ((fresh (file-stamp path :follow t)))
                          (when (stringp path)
                            (setf (gethash path verified-disk) fresh))
                          fresh)))))
        (cond
          ((eq expected-kind :missing)
           (when cur
             (error 'plan-snapshot-stale-error
                    :reason (format nil "Observed missing path ~S now exists" path))))
          ((null cur)
           (error 'plan-snapshot-stale-error
                  :reason (format nil "Observed path ~S no longer exists" path)))
          (t
           (unless (and (eq (stamp-kind cur) expected-kind)
                        (eql (stamp-device cur) (getf obs :dev))
                        (eql (stamp-inode cur) (getf obs :ino))
                        (eql (stamp-size cur) (getf obs :size))
                        (eql (stamp-mtime cur) (getf obs :mtime))
                        (eql (stamp-ctime cur) (getf obs :ctime)))
             (error 'plan-snapshot-stale-error
                    :reason (format nil "Observed path ~S changed during suspension" path)))))))))

(defun clone-list-with-checkpoints (items)
  "Clone ITEMS with periodic cancellation checkpoints."
  (let ((out '())
        (n 0))
    (declare (type fixnum n))
    (dolist (item items (nreverse out))
      (when (zerop (logand n 63))
        (checkpoint))
      (incf n)
      (push (clone-plan-value item) out))))

(defun snapshot-exec-ctx (ctx)
  "Capture an immutable deep snapshot plist of CTX's patches, observations, and live owner counters."
  (let ((owner (or (plan-exec-ctx-overlay-owner ctx) ctx)))
    (multiple-value-bind (patches obs acc clone exec hits merged ex-merged)
        (sb-thread:with-mutex ((plan-exec-ctx-lock ctx))
          (values (reverse (plan-exec-ctx-staged-patches ctx))
                  (reverse (plan-exec-ctx-observations ctx))
                  (plan-exec-ctx-acc-bytes ctx)
                  (plan-exec-ctx-clone-bytes ctx)
                  (plan-exec-ctx-executed-count ctx)
                  (plan-exec-ctx-cache-hit-count ctx)
                  (plan-exec-ctx-merged-count ctx)
                  (plan-exec-ctx-executed-merged-count ctx)))
      (multiple-value-bind (o-clone o-exec o-hits o-ex-merged)
          (if (eq owner ctx)
              (values clone exec hits ex-merged)
              (sb-thread:with-mutex ((plan-exec-ctx-lock owner))
                (values (plan-exec-ctx-clone-bytes owner)
                        (plan-exec-ctx-executed-count owner)
                        (plan-exec-ctx-cache-hit-count owner)
                        (plan-exec-ctx-executed-merged-count owner))))
        (list :staged-patches (clone-list-with-checkpoints patches)
              :observations (clone-list-with-checkpoints obs)
              :acc-bytes acc
              :clone-bytes clone
              :executed-count exec
              :cache-hit-count hits
              :merged-count merged
              :executed-merged-count ex-merged
              :owner-clone-bytes o-clone
              :owner-executed-count o-exec
              :owner-cache-hit-count o-hits
              :owner-executed-merged-count o-ex-merged
              :overlay-key-bytes 0)))))

(defun restore-exec-ctx (snap root max-bytes sandbox &key budget-owner overlay-owner zero-acc-bytes
                                                          (track-observations t))
  "Construct a fresh isolated `plan-exec-ctx' from SNAP for a resumed or forked branch."
  (let* ((ctx (make-plan-exec-ctx :max-bytes max-bytes :root root :sandbox sandbox
                                  :budget-owner budget-owner :overlay-owner overlay-owner
                                  :track-observations (and track-observations t)))
         (obs-list (clone-list-with-checkpoints (getf snap :observations)))
         (tbl (plan-exec-ctx-observation-table ctx))
         (obs-count 0)
         (obs-bytes 0))
    (dolist (o obs-list)
      (let ((p (getf o :path)))
        (when (stringp p)
          (let ((prev (gethash p tbl)))
            (unless (some (lambda (e) (obs-stamp-equal-p e o)) prev)
              (setf (gethash p tbl) (cons o prev))
              (incf obs-count)
              (incf obs-bytes (observation-entry-bytes p)))))))
    (setf (plan-exec-ctx-staged-patches ctx) (nreverse (clone-list-with-checkpoints (getf snap :staged-patches)))
          (plan-exec-ctx-observations ctx) (nreverse obs-list)
          (plan-exec-ctx-observation-count ctx) obs-count
          (plan-exec-ctx-observation-bytes ctx) obs-bytes
          (plan-exec-ctx-acc-bytes ctx) (if zero-acc-bytes 0 (getf snap :acc-bytes 0))
          (plan-exec-ctx-clone-bytes ctx) (getf snap :clone-bytes 0)
          (plan-exec-ctx-executed-count ctx) (getf snap :executed-count 0)
          (plan-exec-ctx-cache-hit-count ctx) (getf snap :cache-hit-count 0)
          (plan-exec-ctx-merged-count ctx) (getf snap :merged-count 0)
          (plan-exec-ctx-executed-merged-count ctx) (getf snap :executed-merged-count 0)
          ;; Fresh empty overlay-cache starts at 0 overlay-key-bytes to prevent double-charging on rebuild.
          (plan-exec-ctx-overlay-key-bytes ctx) 0)
    ctx))

(defun deep-copy-by-id (by-id)
  "Return an isolated deep copy of result hash-table BY-ID for multi-shot fork safety."
  (let ((copy (make-hash-table :test #'equal)))
    (maphash (lambda (k v) (setf (gethash (copy-seq k) copy) (clone-plan-value v))) by-id)
    copy))

;;;; Exact Branch Predicate Evaluation

(defun resolve-ref-value (ref by-id)
  "Resolve `plan-arg-ref' REF against BY-ID; signal `plan-type-error' on missing binding or field."
  (let ((tid (plan-arg-ref-target-id ref))
        (field (plan-arg-ref-field ref)))
    (multiple-value-bind (val found-p) (gethash tid by-id)
      (unless found-p
        (error 'plan-type-error
               :op :branch
               :reason (format nil "Unresolved branch reference ~A" (format-diagnostic-value tid))))
      (if field
          (progn
            (unless (valid-plist-p val)
              (error 'plan-type-error
                     :op :branch :field field
                     :reason (format nil "Cannot project :field ~S from non-plist value ~A"
                                     field (format-diagnostic-value val))))
            (let* ((missing (load-time-value (cons nil nil)))
                   (fval (getf val field missing)))
              (when (eq fval missing)
                (error 'plan-type-error
                       :op :branch :field field
                       :reason (format nil "Missing projected field ~S in ~A"
                                       field (format-diagnostic-value tid))))
              fval))
          val))))

(defun value-truthy-p (val)
  "Exact `:truthy' predicate: false only for NIL, empty string, 0, or empty vector."
  (not (or (null val)
           (and (stringp val) (zerop (length val)))
           (and (integerp val) (zerop val))
           (and (vectorp val) (zerop (length val))))))

(defun evaluate-branch-predicate (predicate by-id)
  "Evaluate closed pure PREDICATE against BY-ID; return boolean."
  (let* ((op (first predicate))
         (val (resolve-ref-value (second predicate) by-id)))
    (ecase op
      (:truthy (value-truthy-p val))
      (:not (not (value-truthy-p val)))
      (:eq (equal val (third predicate)))
      (:non-empty
       (cond
         ((stringp val) (plusp (length val)))
         ((listp val) (not (null val)))
         ((vectorp val) (plusp (length val)))
         (t (error 'plan-type-error
                   :op :branch :field :test
                   :reason (format nil ":non-empty requires string, list, or vector, got ~A"
                                   (format-diagnostic-value val)))))))))

;;;; Replay Policy Classification (4 Orthogonal Dimensions)

(defun remaining-effects-of-compiled (compiled start-index registry)
  "Return the union of unhandled effects across waves [START-INDEX .. end) of COMPILED."
  (let ((row '()))
    (dolist (w (nthcdr start-index (compiled-plan-waves compiled)) (canonical-effect-row row))
      (dolist (it (plan-wave-items w))
        (setf row (effect-row-union row (infer-effect-row it :registry registry)))))))

(defun compute-replay-policy (frames registry &optional source-sexp executors)
  "Compute 4-dimension replay policy across all remaining FRAMES."
  (let ((rem-row '()))
    (dolist (f frames)
      (typecase f
        (waves-frame
         (setf rem-row (effect-row-union
                        rem-row
                        (remaining-effects-of-compiled (waves-frame-compiled f)
                                                       (waves-frame-next-index f)
                                                       registry))))
        (fallback-frame
         (when (eq (fallback-frame-phase f) :primary)
           (setf rem-row (effect-row-union
                          rem-row
                          (remaining-effects-of-compiled (fallback-frame-backup-compiled f)
                                                         0 registry)))))))
    (let* ((has-write (some #'effect-write-p rem-row))
           (has-host (some #'effect-host-p rem-row))
           (kernel-replay (if has-write :one-shot :multi-shot))
           (host-replay (if has-host :requires-host-policy :none))
           (forkable (eq kernel-replay :multi-shot))
           ;; Only top-level frames with preserved source, no custom process-local executors,
           ;; and a verifiable registry fingerprint are durable.
           (durable (and forkable
                         (= (length frames) 1)
                         (not (null source-sexp))
                         (null executors)
                         (not (null (compute-registry-fingerprint registry))))))
      (list :kernel-replay kernel-replay
            :host-replay host-replay
            :forkable forkable
            :durable durable
            :remaining-effects rem-row))))

;;;; Dynamic Splice Compilation (Monotonic Capability Attenuation)

(defun wrap-sexp-with-handlers (sexp handlers)
  "Re-wrap surface SEXP with inherited canonical lexical HANDLERS (innermost first)."
  (let ((form sexp))
    (dolist (h handlers form)
      (destructuring-bind (eff strat cfg) h
        (setf form (list 'handle (if cfg (list eff strat cfg) (list eff strat)) form))))))

(defun parse-splice-child-plan (raw-val)
  "Extract `(VALUES BODY-SEXP RETURN-REF)' from a spliced child plan value."
  (let ((form (cond
                ((consp raw-val) raw-val)
                ((stringp raw-val)
                 (handler-case
                     (lispm-kernel/wire:read-message raw-val)
                   (error (e)
                     (error 'plan-syntax-error
                            :form raw-val
                            :reason (format nil "Failed to parse SPLICE plan string: ~A" e)))))
                (t (error 'plan-type-error
                          :op :splice :field :plan
                          :reason (format nil "SPLICE :plan value must be S-expression or string, got ~A"
                                          (format-diagnostic-value raw-val)))))))
    (unless (and (consp form) (proper-list-p form))
      (error 'plan-syntax-error :form form :reason "SPLICE child plan must be a proper list"))
    (if (form-tag-p (first form) "RETURNING")
        (let ((tail (rest form)))
          (unless (= (length tail) 2)
            (error 'plan-syntax-error :form form :reason "SPLICE (returning (ref ...) BODY) expects 2 args"))
          (let ((ret (parse-arg-value (first tail))))
            (unless (plan-arg-ref-p ret)
              (error 'plan-syntax-error :form form :reason "SPLICE returning target must be (ref ...)"))
            (values (second tail) ret)))
        (let ((ast (parse-plan form)))
          (unless (plan-call-p ast)
            (error 'plan-syntax-error
                   :form form
                   :reason "Compound SPLICE child plan must be wrapped in (returning (ref ...) BODY)"))
          (values form (make-plan-arg-ref (plan-call-id ast)))))))

(defun compile-spliced-child (splice-node raw-plan parent-by-id parent-sandbox root registry strict-par
                              allow-suspend splice-depth)
  "Compile dynamic child plan for SPLICE-NODE under monotonically attenuated sandbox.
Returns `(VALUES CHILD-COMPILED RETURN-REF CHILD-BY-ID CHILD-SANDBOX)'."
  (when (>= splice-depth *plan-max-splice-depth*)
    (error 'plan-budget-error
           :reason (format nil "SPLICE recursion depth exceeds maximum of ~D" *plan-max-splice-depth*)))
  (multiple-value-bind (body-sexp return-ref) (parse-splice-child-plan raw-plan)
    (let* ((child-sandbox (derive-child-sandbox parent-sandbox
                                                (plan-splice-allowed-effects splice-node)
                                                :root root))
           (child-by-id (make-hash-table :test #'equal))
           (import-env (make-hash-table :test #'equal)))
      (dolist (imp (plan-splice-imports splice-node))
        (let* ((name (getf imp :name))
               (ref (getf imp :ref))
               (val (resolve-ref-value ref parent-by-id)))
          (setf (gethash name child-by-id) (clone-plan-value val)
                (gethash name import-env) (cons (make-plan-ref name name name) :any))))
      (let* ((wrapped (apply-algebraic-sandbox-wrapper
                       (wrap-sexp-with-handlers body-sexp (plan-splice-handlers splice-node))
                       child-sandbox))
             (ast (parse-plan wrapped))
             ;; Verify raw requested effects stay inside SPLICE's declared :allow before staging hides them.
             (raw-requested (infer-effect-row (parse-plan body-sexp) :registry registry))
             (declared (plan-splice-allowed-effects splice-node)))
        (unless (effect-row-subset-p raw-requested declared)
          (error 'algebraic-sandbox-error
                 :reason (format nil "SPLICE child requests effects ~S outside declared :allow ~S"
                                 raw-requested declared)))
        (let* ((checked (type-check-plan ast :registry registry :initial-env import-env))
               (eff-row (infer-effect-row checked :registry registry))
               (canon (canonicalize-plan checked :root root :registry registry))
               (compiled (compile-canonical-node canon root registry strict-par eff-row)))
          (verify-wire-plan-executable compiled :allow-suspend allow-suspend)
          (verify-algebraic-sandbox compiled child-sandbox)
          (values compiled return-ref child-by-id child-sandbox))))))

;;;; Frame-Stack Transition Machine

(defun build-refs-by-target (compiled)
  "Index `compiled-plan-refs' by target-id for O(aliases) publication."
  (let ((tbl (make-hash-table :test #'equal)))
    (dolist (ref (compiled-plan-refs compiled) tbl)
      (push (plan-ref-id ref) (gethash (plan-ref-target-id ref) tbl)))))

(defun publish-triple (id val by-id refs-by-target ctx ordered-ids)
  "Store ID -> VAL in BY-ID, publish deduplicated aliases, and return updated ORDERED-IDS."
  (setf (gethash id by-id) val)
  (push id ordered-ids)
  (dolist (alias-id (gethash id refs-by-target) ordered-ids)
    (record-exec-bytes ctx val)
    (setf (gethash alias-id by-id) val)
    (push alias-id ordered-ids)))

(defun build-host-requests (calls by-id root registry ctx)
  "Resolve arguments of suspendable CALLS and return proper-list wire request descriptors."
  (mapcar (lambda (call)
            (let* ((resolved (resolve-plan-call call by-id root registry ctx))
                   (spec (find-op-spec (plan-call-op resolved) registry)))
              (list :id (copy-seq (plan-call-id resolved))
                    :effect (op-spec-effect spec)
                    :op (plan-call-op resolved)
                    :out-type (op-spec-out-type spec)
                    :args (wire-safe-args (plan-call-args resolved)))))
          calls))

(defun collect-staged-patches-for-suspend (frames ctx)
  "Return (values COMMITTED-PATCHES SPECULATIVE-PATCHES) for a suspended frame stack.
Patches staged inside an active `:primary' fallback frame are isolated as speculative
and never mixed into committed `:staged-patches'."
  (let ((committed '())
        (speculative '())
        (in-speculative nil))
    (dolist (f (reverse frames))
      (cond
        ((and (fallback-frame-p f) (eq (fallback-frame-phase f) :primary))
         (let ((parent-patches (or (getf (fallback-frame-parent-ctx-snapshot f) :staged-patches)
                                   (reverse (plan-exec-ctx-staged-patches (fallback-frame-parent-ctx f))))))
           (if in-speculative
               (dolist (p parent-patches) (push (clone-plan-value p) speculative))
               (dolist (p parent-patches) (push (clone-plan-value p) committed))))
         (setf in-speculative t))
        ((and (splice-exit-frame-p f) (splice-exit-frame-parent-ctx f))
         (let ((parent-patches (reverse (plan-exec-ctx-staged-patches (splice-exit-frame-parent-ctx f)))))
           (if in-speculative
               (dolist (p parent-patches) (push (clone-plan-value p) speculative))
               (dolist (p parent-patches) (push (clone-plan-value p) committed)))))))
    (let ((inner-patches (reverse (plan-exec-ctx-staged-patches ctx))))
      (if in-speculative
          (dolist (p inner-patches) (push (clone-plan-value p) speculative))
          (dolist (p inner-patches) (push (clone-plan-value p) committed))))
    (values (nreverse committed) (nreverse speculative))))

(defun run-frame-machine (frames ctx registry cache executors use-cache threads strict-par
                          root max-bytes sandbox allow-suspend consistency workflow-id
                          root-compiled source-sexp splice-depth)
  "Step the quiescent frame stack FRAMES until completion or host suspension."
  (loop
    (checkpoint)
    (when (null frames)
      (error 'plan-continuation-error :reason "Empty continuation frame stack"))
    (let ((top (first frames))
          (rest-frames (rest frames)))
      (handler-case
          (etypecase top
            (branch-exit-frame
             (setf frames rest-frames))
            (splice-exit-frame
             (setf frames rest-frames))
            (fallback-frame
             (when (eq (fallback-frame-phase top) :primary)
               (merge-exec-ctx (fallback-frame-parent-ctx top) (fallback-frame-local-ctx top))
               (setf ctx (fallback-frame-parent-ctx top)))
             (setf frames rest-frames))
            (waves-frame
             (let* ((compiled (waves-frame-compiled top))
                    (waves-vec (compiled-plan-waves-vec compiled))
                    (idx (waves-frame-next-index top))
                    (by-id (waves-frame-by-id top))
                    (ordered-ids (waves-frame-ordered-ids top))
                    (refs-by-target (waves-frame-refs-by-target top))
                    (saw-world (waves-frame-saw-world top)))
               (if (>= idx (length waves-vec))
                   (cond
                     ((null rest-frames)
                      (let* ((results (loop for id in (nreverse (copy-list ordered-ids))
                                            collect (list :id (copy-seq id)
                                                          :value (clone-plan-value (gethash id by-id)))))
                             (cstats (compiled-plan-stats compiled))
                             (response
                               (list :ok t
                                     :status :completed
                                     :workflow-id (copy-seq workflow-id)
                                     :effect-row (copy-list (compiled-plan-effect-row compiled))
                                     :staged-patches (mapcar #'clone-plan-value
                                                             (reverse (plan-exec-ctx-staged-patches ctx)))
                                     :results results
                                     :stats (list :original-calls (getf cstats :original-calls 0)
                                                  :executed (plan-exec-ctx-executed-count ctx)
                                                  :cache-hits (plan-exec-ctx-cache-hit-count ctx)
                                                  :deduped (getf cstats :deduped 0)
                                                  :merged (+ (getf cstats :merged 0) (plan-exec-ctx-merged-count ctx))
                                                  :executed-merged (plan-exec-ctx-executed-merged-count ctx)
                                                  :waves (getf cstats :waves 0)))))
                        (when (and max-bytes (> (estimate-datum-bytes response max-bytes) max-bytes))
                          (error 'plan-budget-error
                                 :reason (format nil "Plan response exceeds ~D-byte wire budget" max-bytes)))
                        (return response)))
                     ((branch-exit-frame-p (first rest-frames))
                      (let* ((bf (first rest-frames))
                             (val (resolve-ref-value (branch-exit-frame-return-ref bf) by-id))
                             (pf (second rest-frames)))
                        (record-exec-bytes ctx val)
                        (let ((new-ordered (publish-triple (branch-exit-frame-branch-id bf) val
                                                           (waves-frame-by-id pf)
                                                           (waves-frame-refs-by-target pf)
                                                           ctx (waves-frame-ordered-ids pf))))
                          (setf frames (cons (make-waves-frame
                                              (waves-frame-compiled pf)
                                              (waves-frame-next-index pf)
                                              (waves-frame-by-id pf)
                                              new-ordered
                                              :refs-by-target (waves-frame-refs-by-target pf)
                                              :saw-world (or (waves-frame-saw-world pf) saw-world))
                                             (cddr rest-frames))))))
                     ((splice-exit-frame-p (first rest-frames))
                      (let* ((sf (first rest-frames))
                             (val (resolve-ref-value (splice-exit-frame-return-ref sf) by-id))
                             (expected-type (splice-exit-frame-out-type sf))
                             (pf (second rest-frames)))
                        (unless (value-matches-type-p val expected-type)
                          (error 'plan-type-error
                                 :op :splice
                                 :reason (format nil "SPLICE return value ~A does not match declared :out-type ~S"
                                                 (format-diagnostic-value val) expected-type)))
                        (when (and (splice-exit-frame-parent-ctx sf) (splice-exit-frame-child-ctx sf))
                          (merge-exec-ctx (splice-exit-frame-parent-ctx sf) (splice-exit-frame-child-ctx sf))
                          (setf ctx (splice-exit-frame-parent-ctx sf)))
                        (record-exec-bytes ctx val)
                        (setf sandbox (splice-exit-frame-parent-sandbox sf)
                              splice-depth (max 0 (1- splice-depth)))
                        (let ((new-ordered (publish-triple (splice-exit-frame-splice-id sf) val
                                                           (waves-frame-by-id pf)
                                                           (waves-frame-refs-by-target pf)
                                                           ctx (waves-frame-ordered-ids pf))))
                          (setf frames (cons (make-waves-frame
                                              (waves-frame-compiled pf)
                                              (waves-frame-next-index pf)
                                              (waves-frame-by-id pf)
                                              new-ordered
                                              :refs-by-target (waves-frame-refs-by-target pf)
                                              :saw-world (or (waves-frame-saw-world pf) saw-world))
                                             (cddr rest-frames))))))
                     ((fallback-frame-p (first rest-frames))
                      (let* ((ff (first rest-frames))
                             (pf (second rest-frames)))
                        (when (eq (fallback-frame-phase ff) :primary)
                          (merge-exec-ctx (fallback-frame-parent-ctx ff) (fallback-frame-local-ctx ff))
                          (setf ctx (fallback-frame-parent-ctx ff)))
                        (let ((new-ordered (waves-frame-ordered-ids pf)))
                          (dolist (id (nreverse (copy-list ordered-ids)))
                            (setf new-ordered (publish-triple id (gethash id by-id)
                                                              (waves-frame-by-id pf)
                                                              (waves-frame-refs-by-target pf)
                                                              ctx new-ordered)))
                          (setf frames (cons (make-waves-frame
                                              (waves-frame-compiled pf)
                                              (waves-frame-next-index pf)
                                              (waves-frame-by-id pf)
                                              new-ordered
                                              :refs-by-target (waves-frame-refs-by-target pf)
                                              :saw-world (or (waves-frame-saw-world pf) saw-world))
                                             (cddr rest-frames))))))
                     (t
                      (setf frames rest-frames)))
                   (let* ((wave (svref waves-vec idx))
                          (wkind (plan-wave-kind wave))
                          (witems (plan-wave-items wave)))
                     (ecase wkind
                       (:suspend
                        (unless allow-suspend
                          (error 'plan-effect-error
                                 :reason "Plan encountered suspendable host effect without :allow-suspend t"))
                        (let* ((requests (build-host-requests witems by-id root registry ctx))
                               (suspended-frame (make-waves-frame
                                                 compiled (1+ idx) by-id ordered-ids
                                                 :refs-by-target refs-by-target
                                                 :saw-world saw-world
                                                 :pending-calls witems))
                               (new-frames (cons suspended-frame rest-frames))
                               (replay-policy (compute-replay-policy new-frames registry source-sexp executors))
                               (handle (fresh-continuation-handle))
                               (ctx-snap (snapshot-exec-ctx ctx))
                               (stat-owner (or (plan-exec-ctx-overlay-owner ctx) ctx))
                               (frame-bytes
                                 (let* ((cap *plan-max-resident-bytes*)
                                        (sum (+ 4096
                                                (plan-exec-ctx-acc-bytes ctx)
                                                (plan-exec-ctx-observation-bytes ctx)
                                                (estimate-datum-bytes requests cap)
                                                (if source-sexp (estimate-datum-bytes source-sexp cap) 0)))
                                        (seen-tables (make-hash-table :test #'eq)))
                                   (flet ((charge-table (tbl)
                                            (when (and tbl (not (gethash tbl seen-tables)))
                                              (setf (gethash tbl seen-tables) t)
                                              (maphash (lambda (k v)
                                                         (incf sum (+ (if (stringp k) (length k) 16)
                                                                      (estimate-datum-bytes v cap))))
                                                       tbl))))
                                     (charge-table by-id)
                                     (dolist (f rest-frames sum)
                                       (cond
                                         ((waves-frame-p f)
                                          (charge-table (waves-frame-by-id f)))
                                         ((and (fallback-frame-p f) (fallback-frame-parent-ctx-snapshot f))
                                          (incf sum (getf (fallback-frame-parent-ctx-snapshot f) :acc-bytes 0))
                                          (charge-table (fallback-frame-parent-by-id f)))
                                         ((and (splice-exit-frame-p f) (splice-exit-frame-parent-ctx f))
                                          (incf sum (+ (plan-exec-ctx-acc-bytes (splice-exit-frame-parent-ctx f))
                                                       (plan-exec-ctx-observation-bytes (splice-exit-frame-parent-ctx f))))
                                          (charge-table (splice-exit-frame-parent-by-id f))))))))
                               (est-bytes frame-bytes)
                               (cont (%make-resident-continuation
                                      :handle handle
                                      :workflow-id workflow-id
                                      :created-at (current-unix-seconds)
                                      :frames new-frames
                                      :root-compiled root-compiled
                                      :source-sexp source-sexp
                                      :root root
                                      :registry registry
                                      :cache cache
                                      :executors executors
                                      :strict-par strict-par
                                      :max-bytes max-bytes
                                      :sandbox sandbox
                                      :consistency consistency
                                      :splice-depth splice-depth
                                      :ctx-snapshot ctx-snap
                                      :pending-requests requests
                                      :replay-policy replay-policy
                                      :estimated-bytes est-bytes))
                               (partial (loop for id in (nreverse (copy-list ordered-ids))
                                              collect (list :id (copy-seq id)
                                                            :value (clone-plan-value (gethash id by-id))))))
                          (multiple-value-bind (committed-patches speculative-patches)
                              (collect-staged-patches-for-suspend new-frames ctx)
                            (let ((response
                                    (append
                                     (list :ok t
                                           :status :suspended
                                           :workflow-id (copy-seq workflow-id)
                                           :handle (copy-seq handle)
                                           :replay-policy (copy-list replay-policy)
                                           :requests requests
                                           :partial-results partial
                                           :staged-patches committed-patches
                                           :stats (list :executed (plan-exec-ctx-executed-count stat-owner)
                                                        :cache-hits (plan-exec-ctx-cache-hit-count stat-owner)))
                                     (when speculative-patches
                                       (list :speculative-staged-patches speculative-patches)))))
                              ;; Validate wire budget BEFORE registering the handle so undeliverable suspensions never leak.
                              (when (and max-bytes (> (estimate-datum-bytes response max-bytes) max-bytes))
                                (error 'plan-budget-error
                                       :reason (format nil "Suspended plan response exceeds ~D-byte wire budget" max-bytes)))
                              (store-resident-continuation cont)
                              (return response)))))
                       (:control
                        (let ((item (first witems))
                              (parent-next (make-waves-frame compiled (1+ idx) by-id ordered-ids
                                                             :refs-by-target refs-by-target
                                                             :saw-world saw-world)))
                          (etypecase item
                            (plan-branch
                             (let* ((take-then (evaluate-branch-predicate (plan-branch-predicate item) by-id))
                                    (arm-compiled (if take-then
                                                      (plan-branch-compiled-then item)
                                                      (plan-branch-compiled-else item)))
                                    (arm-ret (if take-then
                                                 (plan-branch-then-return item)
                                                 (plan-branch-else-return item)))
                                    (arm-by-id (copy-result-table by-id)))
                               (setf frames (list* (make-waves-frame arm-compiled 0 arm-by-id '()
                                                                     :refs-by-target (build-refs-by-target arm-compiled)
                                                                     :saw-world saw-world)
                                                   (make-branch-exit-frame (plan-branch-id item) arm-ret by-id)
                                                   parent-next
                                                   rest-frames))))
                            (plan-splice
                             (let ((raw-plan (resolve-ref-value (plan-splice-source-ref item) by-id)))
                               (multiple-value-bind (child-compiled ret-ref child-by-id child-sandbox)
                                   (compile-spliced-child item raw-plan by-id sandbox root registry strict-par
                                                          allow-suspend splice-depth)
                                 (let ((child-ctx (make-plan-exec-ctx
                                                   :max-bytes (plan-exec-ctx-max-bytes ctx)
                                                   :budget-owner (or (plan-exec-ctx-budget-owner ctx) ctx)
                                                   :overlay-owner (or (plan-exec-ctx-overlay-owner ctx) ctx)
                                                   :root root
                                                   :sandbox child-sandbox
                                                   :track-observations (plan-exec-ctx-track-observations ctx))))
                                   (setf sandbox child-sandbox
                                         splice-depth (1+ splice-depth)
                                         frames (list* (make-waves-frame child-compiled 0 child-by-id '()
                                                                         :refs-by-target (build-refs-by-target child-compiled)
                                                                         :saw-world saw-world)
                                                       (make-splice-exit-frame (plan-splice-id item) ret-ref by-id
                                                                               (plan-exec-ctx-sandbox ctx)
                                                                               ctx child-ctx
                                                                               (plan-splice-out-type item))
                                                       parent-next
                                                       rest-frames)
                                         ctx child-ctx)))))
                            (plan-retry
                             (let ((max-n (plan-retry-max-attempts item))
                                   (sub-compiled (plan-retry-compiled-body item)))
                               (loop for attempt from 1 to max-n
                                     do (checkpoint)
                                        (let ((attempt-ctx (make-plan-exec-ctx
                                                            :max-bytes (plan-exec-ctx-max-bytes ctx)
                                                            :overlay-owner (or (plan-exec-ctx-overlay-owner ctx) ctx)
                                                            :root root
                                                            :sandbox sandbox
                                                            :track-observations (plan-exec-ctx-track-observations ctx))))
                                          (handler-case
                                              (let ((sub-res (execute-plan-with-continuations
                                                              sub-compiled
                                                              :root root :registry registry :cache cache
                                                              :use-cache use-cache :executors executors
                                                              :strict-par strict-par :threads threads
                                                              :max-bytes max-bytes :sandbox sandbox
                                                              :allow-suspend nil :consistency consistency
                                                              :workflow-id workflow-id :splice-depth splice-depth
                                                              :initial-by-id by-id
                                                              :exec-ctx attempt-ctx)))
                                                (merge-exec-ctx ctx attempt-ctx)
                                                (dolist (entry (getf sub-res :results))
                                                  (setf ordered-ids (publish-triple (getf entry :id) (getf entry :value)
                                                                                    by-id refs-by-target ctx ordered-ids)))
                                                (setf frames (cons (make-waves-frame compiled (1+ idx) by-id ordered-ids
                                                                                     :refs-by-target refs-by-target
                                                                                     :saw-world saw-world)
                                                                   rest-frames))
                                                (return))
                                            ((or plan-budget-error algebraic-sandbox-error
                                                 plan-continuation-error plan-snapshot-stale-error)
                                              (e)
                                              (release-exec-bytes attempt-ctx)
                                              (error e))
                                            (error (e)
                                              (release-exec-bytes attempt-ctx)
                                              (when (= attempt max-n) (error e))))))))
                            (plan-fallback
                             (let* ((local-ctx (make-plan-exec-ctx
                                                :max-bytes (plan-exec-ctx-max-bytes ctx)
                                                :overlay-owner (or (plan-exec-ctx-overlay-owner ctx) ctx)
                                                :root root
                                                :sandbox sandbox
                                                :track-observations (plan-exec-ctx-track-observations ctx)))
                                    (prim-compiled (plan-fallback-compiled-primary item))
                                    (back-compiled (plan-fallback-compiled-backup item))
                                    (prim-by-id (copy-result-table by-id))
                                    (ff (make-fallback-frame (plan-fallback-backup item) back-compiled
                                                             by-id ctx local-ctx saw-world
                                                             :phase :primary
                                                             :parent-ctx-snapshot (snapshot-exec-ctx ctx))))
                               (setf ctx local-ctx
                                     frames (list* (make-waves-frame prim-compiled 0 prim-by-id '()
                                                                     :refs-by-target (build-refs-by-target prim-compiled)
                                                                     :saw-world saw-world)
                                                   ff parent-next rest-frames)))))))
                       (:compute
                        (let* ((single-wave-plan (make-compiled-plan
                                                  (list wave) '() '() root
                                                  (compiled-plan-effect-row compiled)
                                                  registry strict-par '()))
                               (triples (execute-scheduled-waves single-wave-plan registry cache executors
                                                                 use-cache threads by-id ctx strict-par saw-world)))
                          (dolist (it witems)
                            (when (item-has-unhandled-world-p it registry)
                              (setf saw-world t)))
                          (dolist (tr triples)
                            (setf ordered-ids (publish-triple (first tr) (second tr) by-id
                                                              refs-by-target ctx ordered-ids)))
                          (setf frames (cons (make-waves-frame compiled (1+ idx) by-id ordered-ids
                                                               :refs-by-target refs-by-target
                                                               :saw-world saw-world)
                                             rest-frames))))))))))
        ((or plan-budget-error algebraic-sandbox-error
             plan-continuation-error plan-snapshot-stale-error)
          (e)
          (error e))
        (error (e)
          ;; Centralized recovery: unwind to nearest primary `fallback-frame', releasing nested contexts.
          (let ((fb-pos (position-if (lambda (f)
                                       (and (fallback-frame-p f)
                                            (eq (fallback-frame-phase f) :primary)))
                                     rest-frames)))
            (unless fb-pos
              (error e))
            (dotimes (i fb-pos)
              (let ((skipped (nth i rest-frames)))
                (when (splice-exit-frame-p skipped)
                  (when (splice-exit-frame-child-ctx skipped)
                    (release-exec-bytes (splice-exit-frame-child-ctx skipped)))
                  (setf sandbox (splice-exit-frame-parent-sandbox skipped)
                        splice-depth (max 0 (1- splice-depth))))))
            (let* ((ff (nth fb-pos rest-frames))
                   (after-ff (nthcdr (1+ fb-pos) rest-frames))
                   (back-compiled (fallback-frame-backup-compiled ff))
                   (back-by-id (deep-copy-by-id (fallback-frame-parent-by-id ff)))
                   (backup-ff (make-fallback-frame
                               (fallback-frame-backup-node ff)
                               back-compiled
                               (fallback-frame-parent-by-id ff)
                               (fallback-frame-parent-ctx ff)
                               nil
                               (fallback-frame-saw-world ff)
                               :phase :backup)))
              (when (fallback-frame-local-ctx ff)
                (release-exec-bytes (fallback-frame-local-ctx ff)))
              (setf ctx (fallback-frame-parent-ctx ff)
                    sandbox (plan-exec-ctx-sandbox ctx)
                    frames (list* (make-waves-frame
                                   back-compiled 0 back-by-id '()
                                   :refs-by-target (build-refs-by-target back-compiled)
                                   :saw-world (fallback-frame-saw-world ff))
                                  backup-ff
                                  after-ff)))))))))

(defun execute-plan-with-continuations (compiled &key (root ".") (registry *default-op-registry*)
                                                      (cache *kernel-plan-cache*) (use-cache t)
                                                      executors (strict-par nil) (threads 4)
                                                      (max-bytes *plan-max-wire-bytes*)
                                                      sandbox (allow-suspend nil)
                                                      (consistency :snapshot) workflow-id
                                                      source-sexp (splice-depth 0) initial-by-id
                                                      exec-ctx)
  "Execute COMPILED using the wave-boundary continuation frame machine."
  (let* ((wf-id (or (and (stringp workflow-id) (plusp (length workflow-id)) workflow-id)
                    (format nil "wf-~A" (lispm-kernel/merkle:octets-hex (random-octets 8)))))
         (ctx (or exec-ctx (make-plan-exec-ctx :max-bytes max-bytes :root root :sandbox sandbox
                                               :track-observations (and allow-suspend t))))
         (by-id (if initial-by-id (copy-result-table initial-by-id) (make-hash-table :test #'equal)))
         (init-frame (make-waves-frame compiled 0 by-id '()
                                       :refs-by-target (build-refs-by-target compiled))))
    (run-frame-machine (list init-frame) ctx registry cache executors use-cache threads strict-par
                       root max-bytes sandbox allow-suspend consistency wf-id
                       compiled source-sexp splice-depth)))

;;;; Resolution Validation & `resume-plan'

(defun validate-and-apply-resolutions (requests raw-resolutions by-id refs-by-target ctx ordered-ids)
  "Validate RAW-RESOLUTIONS (`((:id ID :value VAL [:present t]) ...)') against REQUESTS and inject into BY-ID."
  (unless (proper-list-p raw-resolutions)
    (error 'plan-continuation-error :reason "Resolutions must be a proper list of (:id ID :value VAL) records"))
  (let ((by-req-id (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal)))
    (dolist (req requests)
      (setf (gethash (getf req :id) by-req-id) req))
    (dolist (entry raw-resolutions)
      (unless (and (consp entry) (valid-plist-p entry))
        (error 'plan-continuation-error
               :reason (format nil "Resolution entry must be a proper plist, got ~A"
                               (format-diagnostic-value entry))))
      (let* ((id (getf entry :id))
             (missing (load-time-value (cons nil nil)))
             (val (getf entry :value missing)))
        (unless (and (stringp id) (plusp (length id)))
          (error 'plan-continuation-error :reason "Resolution entry missing non-empty string :id"))
        (when (eq val missing)
          (error 'plan-continuation-error
                 :reason (format nil "Resolution for ~S missing explicit :value key" id)))
        (let ((req (gethash id by-req-id)))
          (unless req
            (error 'plan-continuation-error
                   :reason (format nil "Unexpected resolution for non-pending call id ~S" id)))
          (when (gethash id seen)
            (error 'plan-continuation-error
                   :reason (format nil "Duplicate resolution for call id ~S" id)))
          (let ((out-type (getf req :out-type :any)))
            (unless (value-matches-type-p val out-type)
              (error 'plan-type-error
                     :op (getf req :op)
                     :reason (format nil "Resolution value ~A does not match expected type ~S for ~S"
                                     (format-diagnostic-value val) out-type id))))
          (setf (gethash id seen) t)
          (record-exec-bytes ctx val)
          (setf ordered-ids (publish-triple id (clone-plan-value val) by-id refs-by-target ctx ordered-ids)))))
    (dolist (req requests)
      (unless (gethash (getf req :id) seen)
        (error 'plan-continuation-error
               :reason (format nil "Missing resolution for pending call id ~S" (getf req :id)))))
    ordered-ids))

(defun clone-frames-for-resume (frames innermost-snap root max-bytes eff-policy req-policy)
  "Clone mutable result tables and reconstruct nested splice/fallback contexts bottom-up.
Returns (values CLONED-FRAMES INNERMOST-CTX) so execution and every boundary frame share
exact context identity, narrowed sandboxes, and accurate budget/overlay ownership."
  (let* ((outer-to-inner (reverse frames))
         (boundaries '()))
    ;; Collect context-splitting boundaries from outermost to innermost.
    (dolist (f outer-to-inner)
      (cond
        ((and (splice-exit-frame-p f) (splice-exit-frame-parent-ctx f))
         (push (list :splice
                     (snapshot-exec-ctx (splice-exit-frame-parent-ctx f))
                     (narrow-sandbox-policy (splice-exit-frame-parent-sandbox f) req-policy))
               boundaries))
        ((and (fallback-frame-p f) (eq (fallback-frame-phase f) :primary))
         (let ((saved-sb (plan-exec-ctx-sandbox (fallback-frame-parent-ctx f))))
           (push (list :fallback-primary
                       (or (fallback-frame-parent-ctx-snapshot f)
                           (snapshot-exec-ctx (fallback-frame-parent-ctx f)))
                       (narrow-sandbox-policy saved-sb req-policy))
                 boundaries)))))
    (setf boundaries (nreverse boundaries))
    ;; Build restored contexts C_0 (outermost) .. C_k (innermost).
    (let* ((k (length boundaries))
           (level-ctxs (make-array (1+ k)))
           (level-specs (append (mapcar (lambda (b) (cons (second b) (third b))) boundaries)
                                (list (cons innermost-snap eff-policy)))))
      (setf (aref level-ctxs 0)
            (restore-exec-ctx (car (first level-specs)) root max-bytes (cdr (first level-specs))))
      ;; Preserve live root owner accounting accumulated while inside nested fallback primaries.
      (let ((root-ctx (aref level-ctxs 0)))
        (setf (plan-exec-ctx-executed-count root-ctx)
              (max (plan-exec-ctx-executed-count root-ctx)
                   (getf innermost-snap :owner-executed-count (getf innermost-snap :executed-count 0)))
              (plan-exec-ctx-cache-hit-count root-ctx)
              (max (plan-exec-ctx-cache-hit-count root-ctx)
                   (getf innermost-snap :owner-cache-hit-count (getf innermost-snap :cache-hit-count 0)))
              (plan-exec-ctx-clone-bytes root-ctx)
              (max (plan-exec-ctx-clone-bytes root-ctx)
                   (getf innermost-snap :owner-clone-bytes (getf innermost-snap :clone-bytes 0)))
              (plan-exec-ctx-executed-merged-count root-ctx)
              (max (plan-exec-ctx-executed-merged-count root-ctx)
                   (getf innermost-snap :owner-executed-merged-count
                         (getf innermost-snap :executed-merged-count 0)))))
      (loop for i from 1 to k
            for b in boundaries
            for spec in (rest level-specs)
            for pctx = (aref level-ctxs (1- i))
            do (setf (aref level-ctxs i)
                     (ecase (first b)
                       (:splice
                        (restore-exec-ctx (car spec) root max-bytes (cdr spec)
                                          :budget-owner (or (plan-exec-ctx-budget-owner pctx) pctx)
                                          :overlay-owner (or (plan-exec-ctx-overlay-owner pctx) pctx)
                                          :zero-acc-bytes t))
                       (:fallback-primary
                        (restore-exec-ctx (car spec) root max-bytes (cdr spec)
                                          :budget-owner nil
                                          :overlay-owner (or (plan-exec-ctx-overlay-owner pctx) pctx)
                                          :zero-acc-bytes nil)))))
      ;; Walk outermost-to-innermost, pushing onto CLONED so result is innermost-first.
      (let ((cloned '())
            (level 0))
        (dolist (f outer-to-inner)
          (etypecase f
            (waves-frame
             (push (make-waves-frame (waves-frame-compiled f)
                                     (waves-frame-next-index f)
                                     (copy-result-table (waves-frame-by-id f))
                                     (copy-list (waves-frame-ordered-ids f))
                                     :refs-by-target (waves-frame-refs-by-target f)
                                     :saw-world (waves-frame-saw-world f)
                                     :pending-calls (waves-frame-pending-calls f))
                   cloned))
            (branch-exit-frame
             (push f cloned))
            (splice-exit-frame
             (if (splice-exit-frame-parent-ctx f)
                 (let* ((pctx (aref level-ctxs level))
                        (cctx (aref level-ctxs (1+ level))))
                   (push (make-splice-exit-frame (splice-exit-frame-splice-id f)
                                                 (splice-exit-frame-return-ref f)
                                                 (copy-result-table (splice-exit-frame-parent-by-id f))
                                                 (plan-exec-ctx-sandbox pctx)
                                                 pctx
                                                 cctx
                                                 (splice-exit-frame-out-type f))
                         cloned)
                   (incf level))
                 (push (make-splice-exit-frame (splice-exit-frame-splice-id f)
                                               (splice-exit-frame-return-ref f)
                                               (copy-result-table (splice-exit-frame-parent-by-id f))
                                               (narrow-sandbox-policy (splice-exit-frame-parent-sandbox f) req-policy)
                                               nil
                                               (aref level-ctxs level)
                                               (splice-exit-frame-out-type f))
                       cloned)))
            (fallback-frame
             (if (eq (fallback-frame-phase f) :backup)
                 (push (make-fallback-frame (fallback-frame-backup-node f)
                                            (fallback-frame-backup-compiled f)
                                            (copy-result-table (fallback-frame-parent-by-id f))
                                            (aref level-ctxs level)
                                            nil
                                            (fallback-frame-saw-world f)
                                            :phase :backup
                                            :parent-ctx-snapshot (fallback-frame-parent-ctx-snapshot f))
                       cloned)
                 (let* ((pctx (aref level-ctxs level))
                        (cctx (aref level-ctxs (1+ level))))
                   (push (make-fallback-frame (fallback-frame-backup-node f)
                                              (fallback-frame-backup-compiled f)
                                              (copy-result-table (fallback-frame-parent-by-id f))
                                              pctx
                                              cctx
                                              (fallback-frame-saw-world f)
                                              :phase :primary
                                              :parent-ctx-snapshot (fallback-frame-parent-ctx-snapshot f))
                         cloned)
                   (incf level))))))
        (values cloned (aref level-ctxs k))))))

(defun collect-all-frame-observations (snap frames)
  "Collect observations from SNAP and every active fallback or splice parent frame in O(N).
Deduplicates only identical (path, stamp) entries so conflicting stamps across parent/child are preserved."
  (let ((acc '())
        (seen (make-hash-table :test #'equal)))
    (flet ((add-obs (obs-list)
             (dolist (o obs-list)
               (let ((p (getf o :path)))
                 (if (stringp p)
                     (let ((prev-list (gethash p seen)))
                       (unless (some (lambda (prev) (obs-stamp-equal-p prev o)) prev-list)
                         (setf (gethash p seen) (cons o prev-list))
                         (push o acc)))
                     (push o acc))))))
      (add-obs (getf snap :observations))
      (dolist (f frames)
        (cond
          ((and (fallback-frame-p f) (fallback-frame-parent-ctx-snapshot f))
           (add-obs (getf (fallback-frame-parent-ctx-snapshot f) :observations)))
          ((and (splice-exit-frame-p f) (splice-exit-frame-parent-ctx f))
           (add-obs (sb-thread:with-mutex ((plan-exec-ctx-lock (splice-exit-frame-parent-ctx f)))
                      (reverse (plan-exec-ctx-observations (splice-exit-frame-parent-ctx f)))))))))
    (nreverse acc)))

(defun verify-frame-sandboxes (frames top-sandbox)
  "Verify each `waves-frame' in FRAMES against its own scoped sandbox policy."
  (let ((cur-sb top-sandbox))
    (dolist (f frames t)
      (cond
        ((waves-frame-p f)
         (when cur-sb
           (verify-algebraic-sandbox (waves-frame-compiled f) cur-sb)))
        ((splice-exit-frame-p f)
         (setf cur-sb (splice-exit-frame-parent-sandbox f)))))))

(defun resume-plan (handle-or-snapshot resolutions &key (use-cache t) (threads 4) sandbox consistency)
  "Resume a suspended continuation HANDLE-OR-SNAPSHOT with proper-list RESOLUTIONS.
Validates policy, filesystem topology/observations, and resolutions BEFORE consuming `:one-shot'."
  (let* ((resident-p (stringp handle-or-snapshot))
         (cont (if resident-p
                   (lookup-resident-continuation handle-or-snapshot)
                   (restore-durable-continuation handle-or-snapshot :sandbox sandbox)))
         (root (resident-continuation-root cont))
         (req-policy (when sandbox (parse-algebraic-sandbox sandbox root)))
         (eff-policy (narrow-sandbox-policy (resident-continuation-sandbox cont) req-policy))
         (eff-consistency (validate-consistency-mode (or consistency (resident-continuation-consistency cont))))
         (snap (resident-continuation-ctx-snapshot cont)))
    ;; Re-verify filesystem topology for all active compiled plans (both :snapshot and :frozen-prefix).
    (dolist (f (resident-continuation-frames cont))
      (when (waves-frame-p f)
        (verify-compiled-fs-assumptions (waves-frame-compiled f))))
    (when (eq eff-consistency :snapshot)
      (verify-observation-set (collect-all-frame-observations snap (resident-continuation-frames cont))))
    (multiple-value-bind (cloned-frames ctx)
        (clone-frames-for-resume (resident-continuation-frames cont)
                                 snap root (resident-continuation-max-bytes cont) eff-policy req-policy)
      (let* ((_ (verify-frame-sandboxes cloned-frames eff-policy))
             (top (first cloned-frames))
             ;; Validate all resolutions BEFORE atomic one-shot admission!
             (new-ordered (validate-and-apply-resolutions
                           (resident-continuation-pending-requests cont)
                           resolutions
                           (waves-frame-by-id top)
                           (waves-frame-refs-by-target top)
                           ctx
                           (waves-frame-ordered-ids top)))
             (updated-top (make-waves-frame (waves-frame-compiled top)
                                            (waves-frame-next-index top)
                                            (waves-frame-by-id top)
                                            new-ordered
                                            :refs-by-target (waves-frame-refs-by-target top)
                                            :saw-world (waves-frame-saw-world top)))
             (next-frames (cons updated-top (rest cloned-frames))))
        (declare (ignore _))
        (when resident-p
          (commit-one-shot-admission cont))
        (run-frame-machine next-frames ctx
                           (resident-continuation-registry cont)
                           (resident-continuation-cache cont)
                           (resident-continuation-executors cont)
                           use-cache threads
                           (resident-continuation-strict-par cont)
                           root
                           (resident-continuation-max-bytes cont)
                           eff-policy
                           t
                           eff-consistency
                           (resident-continuation-workflow-id cont)
                           (resident-continuation-root-compiled cont)
                           (resident-continuation-source-sexp cont)
                           (resident-continuation-splice-depth cont))))))

;;;; Authenticated Durable Continuation Snapshots (HMAC-SHA256, Proper Lists)

(defun serialize-sandbox-policy-for-wire (policy)
  "Serialize `algebraic-sandbox-policy' POLICY into a wire-safe proper plist."
  (when policy
    (append (when (algebraic-sandbox-policy-allowed-roots policy)
              (list :allowed-roots (copy-list (algebraic-sandbox-policy-allowed-roots policy))))
            (when (algebraic-sandbox-policy-deny-paths policy)
              (list :deny-paths (copy-list (algebraic-sandbox-policy-deny-paths policy))))
            (when (algebraic-sandbox-policy-allow-effects-p policy)
              (list :allow-effects (copy-list (algebraic-sandbox-policy-allow-effects policy))))
            (list :stage-writes (and (algebraic-sandbox-policy-stage-writes policy) t)
                  :world-policy (algebraic-sandbox-policy-world-policy policy)))))

(defun serialize-by-id-for-wire (by-id)
  "Encode hash-table BY-ID as a deterministic proper list of `(:id ID :value VAL)'."
  (let ((keys (loop for k being the hash-keys of by-id collect k)))
    (loop for k in (sort keys #'string<)
          collect (list :id (copy-seq k) :value (wire-safe-value (gethash k by-id))))))

(defun known-resource-fn-id (fn)
  "Return a stable semantic identifier for known built-in resource-fn FN, `:none' for NIL, or NIL if unverifiable."
  (cond
    ((null fn) :none)
    ((eq fn #'path-resource) :path-resource)
    ((eq fn #'dir-resource) :dir-resource)
    ((eq fn #'buffer-resource) :buffer-resource)
    (t nil)))

(defun known-merge-key-fn-id (fn)
  "Return a stable semantic identifier for known built-in merge-key-fn FN, `:none' for NIL, or NIL if unverifiable."
  (cond
    ((null fn) :none)
    (t (gethash fn *known-merge-key-ids*))))

(defvar *cached-registry-fingerprint* nil
  "Cached `(REGISTRY . SHA256-HEX)' pair keyed by object identity of the default registry.")

(defun compute-registry-fingerprint (registry)
  "Compute a deterministic pure SHA-256 fingerprint of all operator specs in REGISTRY.
Returns NIL (fail-closed for durable export) if any operator carries an unverifiable custom callback."
  (let ((cached *cached-registry-fingerprint*))
    (when (and cached (eq registry (car cached)))
      (return-from compute-registry-fingerprint (cdr cached))))
  (let ((entries '()))
    (maphash (lambda (name spec)
               (let ((res-id (known-resource-fn-id (op-spec-resource-fn spec)))
                     (mk-id (known-merge-key-fn-id (op-spec-merge-key-fn spec))))
                 (when (or (null res-id) (null mk-id))
                   (return-from compute-registry-fingerprint nil))
                 (let ((schema (sort (mapcar (lambda (a)
                                               (list (arg-spec-key a)
                                                     (arg-spec-type a)
                                                     (and (arg-spec-required a) t)))
                                             (op-spec-in-schema spec))
                                     #'string< :key (lambda (e) (symbol-name (first e)))))
                       (alg (sort (copy-list (op-spec-algebra spec))
                                  #'string< :key #'symbol-name)))
                   (push (list name
                               (op-spec-effect spec)
                               (op-spec-out-type spec)
                               (op-spec-host spec)
                               (and (op-spec-suspendable spec) t)
                               schema
                               alg
                               res-id
                               mk-id)
                         entries))))
             registry)
    (setf entries (sort entries #'string< :key (lambda (e) (symbol-name (first e)))))
    (let ((fp (lispm-kernel/merkle:sha256-hex
               (sb-ext:string-to-octets (lispm-kernel/wire:message-string entries) :external-format :utf-8))))
      (when (eq registry *default-op-registry*)
        (setf *cached-registry-fingerprint* (cons registry fp)))
      fp)))

(defun wave-suspension-signature (wave)
  "Return a deterministic structural signature for a `:suspend' WAVE."
  (when (and wave (eq (plan-wave-kind wave) :suspend))
    (mapcar (lambda (it)
              (list :id (copy-seq (plan-call-id it))
                    :op (plan-call-op it)
                    :args (wire-safe-value (plan-call-args it))
                    :resource (wire-safe-value (plan-call-resource it))
                    :effectful (and (plan-call-effectful it) t)
                    :handlers (wire-safe-value (plan-call-handlers it))))
            (plan-wave-items wave))))

(defun export-durable-continuation (handle)
  "Export top-level durable resident continuation HANDLE as an HMAC-SHA256 authenticated snapshot."
  (let ((cont (sb-thread:with-mutex (*resident-continuations-lock*)
                (gethash handle *resident-continuations*))))
    (unless cont
      (error 'plan-continuation-error
             :reason (format nil "Cannot export unknown continuation handle ~A"
                             (format-diagnostic-value handle))))
    (unless (and (getf (resident-continuation-replay-policy cont) :durable)
                 (= (length (resident-continuation-frames cont)) 1)
                 (null (resident-continuation-executors cont)))
      (error 'plan-continuation-error
             :reason "Only top-level durable (:multi-shot, built-in executor) continuations can be exported"))
    (unless (resident-continuation-source-sexp cont)
      (error 'plan-continuation-error
             :reason "Continuation lacks source S-expression required for durable export"))
    (let ((reg-fp (compute-registry-fingerprint (resident-continuation-registry cont))))
      (unless (stringp reg-fp)
        (error 'plan-continuation-error
               :reason "Registry contains unverifiable custom callback; cannot export durable continuation"))
      (multiple-value-bind (key key-id) (continuation-hmac-key)
        (let* ((top (first (resident-continuation-frames cont)))
               (susp-idx (1- (waves-frame-next-index top)))
               (susp-wave (and (>= susp-idx 0)
                               (nth susp-idx (compiled-plan-waves (waves-frame-compiled top)))))
               (payload (list :version 1
                              :key-id key-id
                              :registry-fingerprint reg-fp
                            :suspended-wave-sig (wave-suspension-signature susp-wave)
                            :max-bytes (resident-continuation-max-bytes cont)
                            :workflow-id (copy-seq (resident-continuation-workflow-id cont))
                            :handle (copy-seq (resident-continuation-handle cont))
                            :root (copy-seq (resident-continuation-root cont))
                            :strict-par (and (resident-continuation-strict-par cont) t)
                            :consistency (resident-continuation-consistency cont)
                            :source-sexp (wire-safe-value (resident-continuation-source-sexp cont))
                            :sandbox (serialize-sandbox-policy-for-wire (resident-continuation-sandbox cont))
                            :next-wave-index (waves-frame-next-index top)
                            :env-results (serialize-by-id-for-wire (waves-frame-by-id top))
                            :ordered-ids (copy-list (waves-frame-ordered-ids top))
                            :pending-requests (clone-plan-value (resident-continuation-pending-requests cont))
                            :replay-policy (copy-list (resident-continuation-replay-policy cont))
                            :ctx-snapshot (clone-plan-value (resident-continuation-ctx-snapshot cont))))
              (canonical-text (lispm-kernel/wire:message-string payload))
              (mac (hmac-sha256-hex key
                                    (sb-ext:string-to-octets canonical-text :external-format :utf-8))))
         (list :snapshot-v1 payload :mac mac))))))

(defun restore-durable-continuation (envelope &key sandbox)
  "Verify HMAC-SHA256, registry fingerprint, and structural wave signature of ENVELOPE."
  (unless (and (consp envelope) (valid-plist-p envelope))
    (error 'plan-continuation-error :reason "Durable continuation envelope must be a proper plist"))
  (let ((payload (getf envelope :snapshot-v1))
        (mac (getf envelope :mac)))
    (unless (and (consp payload) (valid-plist-p payload) (stringp mac))
      (error 'plan-continuation-error :reason "Malformed durable continuation envelope"))
    (multiple-value-bind (key _key-id) (continuation-hmac-key)
      (declare (ignore _key-id))
      (let* ((canonical-text (lispm-kernel/wire:message-string payload))
             (expected (hmac-sha256-hex key
                                        (sb-ext:string-to-octets canonical-text :external-format :utf-8))))
        (unless (constant-time-string= mac expected)
          (error 'plan-continuation-error
                 :reason "Durable continuation MAC verification failed (tampered or wrong key)"))))
    (unless (eql (getf payload :version) 1)
      (error 'plan-continuation-error :reason "Unsupported durable continuation snapshot version"))
    (let ((saved-fp (getf payload :registry-fingerprint))
          (cur-fp (compute-registry-fingerprint *default-op-registry*)))
      (unless (and (stringp saved-fp) (string= saved-fp cur-fp))
        (error 'plan-continuation-error
               :reason "Durable continuation registry fingerprint does not match current kernel registry")))
    (let* ((root (getf payload :root))
           (strict-par (getf payload :strict-par))
           (saved-policy (parse-algebraic-sandbox (getf payload :sandbox) root))
           (req-policy (when sandbox (parse-algebraic-sandbox sandbox root)))
           (eff-policy (narrow-sandbox-policy saved-policy req-policy))
           (source (getf payload :source-sexp))
           (compiled (compile-plan (apply-algebraic-sandbox-wrapper source eff-policy)
                                   :root root :strict-par (and strict-par t)))
           (next-idx (getf payload :next-wave-index))
           (saved-sig (getf payload :suspended-wave-sig))
           (cur-wave (and (integerp next-idx) (> next-idx 0)
                          (<= next-idx (length (compiled-plan-waves compiled)))
                          (nth (1- next-idx) (compiled-plan-waves compiled))))
           (saved-max-bytes (getf payload :max-bytes))
           (eff-max-bytes (if (and (integerp saved-max-bytes) (plusp saved-max-bytes))
                              (min saved-max-bytes *plan-max-wire-bytes*)
                              *plan-max-wire-bytes*))
           (by-id (make-hash-table :test #'equal)))
      (verify-wire-plan-executable compiled :allow-suspend t)
      (when eff-policy
        (verify-algebraic-sandbox compiled eff-policy))
      (unless (and cur-wave (equal saved-sig (wave-suspension-signature cur-wave)))
        (error 'plan-continuation-error
               :reason "Restored continuation point is structurally incompatible with recompiled schedule"))
      (dolist (entry (getf payload :env-results))
        (setf (gethash (getf entry :id) by-id) (clone-plan-value (getf entry :value))))
      (let* ((frame (make-waves-frame compiled next-idx by-id (copy-list (getf payload :ordered-ids))
                                      :refs-by-target (build-refs-by-target compiled)))
             (frames (list frame))
             (replay-policy (compute-replay-policy frames *default-op-registry* source nil)))
        (%make-resident-continuation
         :handle (or (getf payload :handle) (fresh-continuation-handle))
         :workflow-id (getf payload :workflow-id)
         :created-at (current-unix-seconds)
         :frames frames
         :root-compiled compiled
         :source-sexp source
         :root root
         :registry *default-op-registry*
         :cache *kernel-plan-cache*
         :executors nil
         :strict-par (and strict-par t)
         :max-bytes eff-max-bytes
         :sandbox eff-policy
         :consistency (validate-consistency-mode (getf payload :consistency :snapshot))
         :splice-depth 0
         :ctx-snapshot (clone-plan-value (getf payload :ctx-snapshot))
         :pending-requests (clone-plan-value (getf payload :pending-requests))
         :replay-policy replay-policy)))))

;;;; Kernel Wire Jobs (:plan-resume, :plan-abort, and :plan-export)

(define-job (plan-export :class :io) (input)
  "Export a top-level durable resident continuation `:handle' as an authenticated snapshot."
  (unless *experimental-plan*
    (job-error "Experimental plan IR is disabled (pass --experimental-plan or set LISPM_KERNEL_EXPERIMENTAL_PLAN=1)"))
  (destructuring-bind (&key handle) input
    (handler-case
        (let ((payload (export-durable-continuation handle)))
          (when (> (estimate-datum-bytes payload *plan-max-wire-bytes*) *plan-max-wire-bytes*)
            (error 'plan-budget-error
                   :reason (format nil "Exported continuation snapshot exceeds ~D-byte wire budget"
                                   *plan-max-wire-bytes*)))
          payload)
      (plan-error (condition)
        (job-error "~A" condition)))))

(define-job (plan-resume :class :io) (input)
  "Resume a suspended plan continuation (`:handle' or authenticated `:snapshot') with `:resolutions'."
  (unless *experimental-plan*
    (job-error "Experimental plan IR is disabled (pass --experimental-plan or set LISPM_KERNEL_EXPERIMENTAL_PLAN=1)"))
  (destructuring-bind (&key handle snapshot resolutions (use-cache t) (threads 4) sandbox consistency) input
    (check-type threads (integer 1 32))
    (handler-case
        (let* ((target (cond ((and handle snapshot)
                              (error 'plan-continuation-error
                                     :reason "Specify either :handle or :snapshot, not both"))
                             (handle handle)
                             (snapshot snapshot)
                             (t (error 'plan-continuation-error
                                       :reason ":plan-resume requires :handle or :snapshot"))))
               (payload (resume-plan target resolutions
                                     :use-cache (and use-cache t)
                                     :threads threads
                                     :sandbox sandbox
                                     :consistency consistency)))
          (when (> (estimate-datum-bytes payload *plan-max-wire-bytes*) *plan-max-wire-bytes*)
            (error 'plan-budget-error
                   :reason (format nil "Plan resume response exceeds ~D-byte wire budget"
                                   *plan-max-wire-bytes*)))
          payload)
      (plan-error (condition)
        (job-error "~A" condition)))))

(define-job (plan-abort :class :io) (input)
  "Abort and retire a resident continuation `:handle'."
  (unless *experimental-plan*
    (job-error "Experimental plan IR is disabled (pass --experimental-plan or set LISPM_KERNEL_EXPERIMENTAL_PLAN=1)"))
  (destructuring-bind (&key handle) input
    (handler-case
        (abort-plan-continuation handle)
      (plan-error (condition)
        (job-error "~A" condition)))))
