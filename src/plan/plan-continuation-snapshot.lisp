;;;; plan-continuation-snapshot.lisp --- Observations, context cloning, replay policy, and durable snapshots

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


;;; Execution-time observation verification (`:snapshot' vs `:frozen-prefix'),
;;; context snapshotting/restoration, exact branch predicates, 4-dimension
;;; replay policy classification, and HMAC-SHA256 durable snapshots.

(in-package #:lispm-kernel/plan)

(defun build-refs-by-target (compiled)
  "Index `compiled-plan-refs' by target-id for O(aliases) publication."
  (let ((tbl (make-hash-table :test #'equal)))
    (dolist (ref (compiled-plan-refs compiled) tbl)
      (push (plan-ref-id ref) (gethash (plan-ref-target-id ref) tbl)))))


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
            (when (algebraic-sandbox-policy-allowed-ops-p policy)
              (list :allowed-ops (copy-list (algebraic-sandbox-policy-allowed-ops policy))))
            (when (algebraic-sandbox-policy-disallow-handlers policy)
              (list :disallow-handlers t))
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

