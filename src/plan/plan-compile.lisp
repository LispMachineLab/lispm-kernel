;;;; plan-compile.lisp --- Effect-row inference, static checks, canonicalization, and scheduling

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

;;; Pure compiler passes for `lispm-kernel/plan':
;;;   1. Effect-row inference & isolation checks (`pure', `allow', `handle', `call' vs `perform')
;;;   2. Static schema, cross-node assignability, ref availability, cycle detection, idempotent `retry'
;;;   3. Canonicalization (handler propagation, associativity flattening, sorted args)
;;;   4. Barrier-preserving DAG wave scheduling, CSE alias rewriting, and semigroup batch fusion

(in-package #:lispm-kernel/plan)

;;;; Effect-row inference & static isolation checking

(defun call-effective-row (call spec)
  "Return the single-element Effect Row for CALL (empty when pure or handled)."
  (let ((eff (op-spec-effect spec)))
    (if (or (eq eff :pure)
            (find eff (plan-call-handlers call) :key #'first :test #'eq))
        '()
        (list eff))))

(declaim (ftype (function (plan-node &key (:registry hash-table)) list) infer-effect-row))

(defun infer-effect-row (node &key (registry *default-op-registry*))
  "Infer the canonical Effect Row of NODE, discharging effects caught by `plan-handle'."
  (etypecase node
    (plan-call
     (let ((spec (find-op-spec (plan-call-op node) registry)))
       (unless spec
         (error 'plan-type-error
                :op (plan-call-op node)
                :reason (format nil "Unknown operator ~S" (plan-call-op node))))
       (call-effective-row node spec)))
    (plan-par
     (reduce #'effect-row-union
             (mapcar (lambda (c) (infer-effect-row c :registry registry))
                     (plan-par-children node))
             :initial-value '()))
    (plan-seq
     (reduce #'effect-row-union
             (mapcar (lambda (c) (infer-effect-row c :registry registry))
                     (plan-seq-children node))
             :initial-value '()))
    (plan-pure (infer-effect-row (plan-pure-body node) :registry registry))
    (plan-allow (infer-effect-row (plan-allow-body node) :registry registry))
    (plan-handle
     (effect-row-remove (infer-effect-row (plan-handle-body node) :registry registry)
                        (plan-handle-effect node)))
    (plan-retry (infer-effect-row (plan-retry-body node) :registry registry))
    (plan-fallback
     (effect-row-union (infer-effect-row (plan-fallback-primary node) :registry registry)
                       (infer-effect-row (plan-fallback-backup node) :registry registry)))
    (plan-branch
     (effect-row-union (infer-effect-row (plan-branch-then-branch node) :registry registry)
                       (infer-effect-row (plan-branch-else-branch node) :registry registry)))
    (plan-splice
     (let ((row (copy-list (plan-splice-allowed-effects node))))
       (dolist (frame (plan-splice-handlers node) (canonical-effect-row row))
         (setf row (effect-row-remove row (first frame))))))
    (plan-batch
     (reduce #'effect-row-union
             (mapcar (lambda (m) (infer-effect-row m :registry registry))
                     (plan-batch-members node))
             :initial-value '()))
    (plan-ref '())))

(defun all-calls-idempotent-p (node registry)
  "Return true when every invocation inside NODE is `:idempotent'."
  (etypecase node
    (plan-call
     (let ((spec (find-op-spec (plan-call-op node) registry)))
       (and spec (op-idempotent-p spec))))
    (plan-par (every (lambda (c) (all-calls-idempotent-p c registry)) (plan-par-children node)))
    (plan-seq (every (lambda (c) (all-calls-idempotent-p c registry)) (plan-seq-children node)))
    (plan-pure (all-calls-idempotent-p (plan-pure-body node) registry))
    (plan-allow (all-calls-idempotent-p (plan-allow-body node) registry))
    (plan-handle (all-calls-idempotent-p (plan-handle-body node) registry))
    (plan-retry (all-calls-idempotent-p (plan-retry-body node) registry))
    (plan-fallback (and (all-calls-idempotent-p (plan-fallback-primary node) registry)
                        (all-calls-idempotent-p (plan-fallback-backup node) registry)))
    (plan-branch (and (all-calls-idempotent-p (plan-branch-then-branch node) registry)
                      (all-calls-idempotent-p (plan-branch-else-branch node) registry)))
    (plan-splice nil)
    (plan-batch (every (lambda (m) (all-calls-idempotent-p m registry)) (plan-batch-members node)))
    (plan-ref t)))

(defun count-plan-calls (node)
  "Return the number of `plan-call' leaves inside NODE."
  (etypecase node
    (plan-call 1)
    (plan-par (loop for c in (plan-par-children node) sum (count-plan-calls c)))
    (plan-seq (loop for c in (plan-seq-children node) sum (count-plan-calls c)))
    (plan-pure (count-plan-calls (plan-pure-body node)))
    (plan-allow (count-plan-calls (plan-allow-body node)))
    (plan-handle (count-plan-calls (plan-handle-body node)))
    (plan-retry (count-plan-calls (plan-retry-body node)))
    (plan-fallback (+ (count-plan-calls (plan-fallback-primary node))
                      (count-plan-calls (plan-fallback-backup node))))
    (plan-branch (+ (count-plan-calls (plan-branch-then-branch node))
                    (count-plan-calls (plan-branch-else-branch node))))
    (plan-splice 1)
    (plan-batch (loop for m in (plan-batch-members node) sum (count-plan-calls m)))
    (plan-ref 0)))

(defun check-effect-isolation (node registry &optional handled-frames)
  "Enforce `call' vs `perform', `pure', `allow', `handle' compatibility, `retry', and `fallback' laws."
  (etypecase node
    (plan-call
     (let ((spec (find-op-spec (plan-call-op node) registry)))
       (when spec
         (cond
           ((and (not (plan-call-effectful node)) (not (op-pure-p spec)))
            (error 'plan-effect-error
                   :left node
                   :reason (format nil "Effectful operator ~S (~S) must use `perform', not `call'"
                                   (plan-call-op node) (op-spec-effect spec))))
           ((and (plan-call-effectful node) (op-pure-p spec))
            (error 'plan-effect-error
                   :left node
                   :reason (format nil "Pure operator ~S must use `call', not `perform'"
                                   (plan-call-op node)))))
         (let* ((eff (op-spec-effect spec))
                (frame (or (find eff (plan-call-handlers node) :key #'first :test #'eq)
                           (find eff handled-frames :key #'first :test #'eq))))
           (when frame
             (destructuring-bind (_h-eff strategy config) frame
               (declare (ignore _h-eff))
               (ecase strategy
                 (:mock
                  (unless (value-matches-type-p config (op-spec-out-type spec))
                    (error 'plan-type-error
                           :op (plan-call-op node)
                           :reason (format nil ":mock value ~A does not match output type ~S of ~S"
                                           (format-diagnostic-value config)
                                           (op-spec-out-type spec) (plan-call-op node)))))
                 (:stage-patch
                  (unless (value-matches-type-p t (op-spec-out-type spec))
                    (error 'plan-type-error
                           :op (plan-call-op node)
                           :reason (format nil ":stage-patch returns boolean, incompatible with ~S of ~S"
                                           (op-spec-out-type spec) (plan-call-op node)))))
                 (:overlay
                  (case (plan-call-op node)
                    (:read-file
                     (let ((builtin (find-op-spec :read-file *builtin-op-registry*)))
                       (unless (and builtin
                                    (schemas-compatible-p (op-spec-in-schema spec)
                                                          (op-spec-in-schema builtin)))
                         (error 'plan-type-error
                                :op (plan-call-op node)
                                :reason ":overlay :read-file requires built-in input schema"))
                       (unless (value-matches-type-p "" (op-spec-out-type spec))
                         (error 'plan-type-error
                                :op (plan-call-op node)
                                :reason (format nil ":overlay :read-file returns string, incompatible with ~S"
                                                (op-spec-out-type spec))))))
                    (:stat-file
                     (let ((builtin (find-op-spec :stat-file *builtin-op-registry*)))
                       (unless (and builtin
                                    (schemas-compatible-p (op-spec-in-schema spec)
                                                          (op-spec-in-schema builtin)))
                         (error 'plan-type-error
                                :op (plan-call-op node)
                                :reason ":overlay :stat-file requires built-in input schema"))
                       (unless (value-matches-type-p '(:exists t :size 0 :mtime 0) (op-spec-out-type spec))
                         (error 'plan-type-error
                                :op (plan-call-op node)
                                :reason (format nil ":overlay :stat-file returns plist, incompatible with ~S"
                                                (op-spec-out-type spec))))))
                    (otherwise
                     (error 'plan-effect-error
                            :left node
                            :reason (format nil ":overlay handler does not support ~S"
                                            (plan-call-op node)))))))))))))
    (plan-par (dolist (c (plan-par-children node)) (check-effect-isolation c registry handled-frames)))
    (plan-seq (dolist (c (plan-seq-children node)) (check-effect-isolation c registry handled-frames)))
    (plan-pure
     (check-effect-isolation (plan-pure-body node) registry handled-frames)
     (let ((row (infer-effect-row (plan-pure-body node) :registry registry)))
       (unless (effect-row-empty-p row)
         (error 'plan-effect-error
                :left node
                :reason (format nil "PURE boundary violated by unhandled effects ~S" row)))))
    (plan-allow
     (check-effect-isolation (plan-allow-body node) registry handled-frames)
     (let ((row (infer-effect-row (plan-allow-body node) :registry registry))
           (allowed (plan-allow-effects node)))
       (unless (effect-row-subset-p row allowed)
         (error 'plan-effect-error
                :left node
                :reason (format nil "ALLOW ~S violated by effects ~S" allowed row)))))
    (plan-handle
     (let ((eff (plan-handle-effect node))
           (strat (plan-handle-strategy node))
           (cfg (plan-handle-config node)))
       (when (and (eq strat :stage-patch) (not (eq eff :write-fs)))
         (error 'plan-effect-error
                :left node
                :reason (format nil ":stage-patch handler only supports :write-fs, not ~S" eff)))
       (when (and (eq strat :overlay) (not (eq eff :read-fs)))
         (error 'plan-effect-error
                :left node
                :reason (format nil ":overlay handler only supports :read-fs, not ~S" eff)))
       (check-effect-isolation (plan-handle-body node) registry
                               (cons (list eff strat cfg) handled-frames))))
    (plan-retry
     (check-effect-isolation (plan-retry-body node) registry handled-frames)
     (unless (all-calls-idempotent-p (plan-retry-body node) registry)
       (error 'plan-effect-error
              :left node
              :reason "RETRY requires all contained operations to be :idempotent"))
     (let* ((body (plan-retry-body node))
            (raw-row (infer-effect-row body :registry registry))
            (body-row (remove-if (lambda (e) (find e handled-frames :key #'first :test #'eq)) raw-row)))
       (when (and (some #'effect-write-p body-row)
                  (> (count-plan-calls body) 1))
         (error 'plan-effect-error
                :left node
                :reason (format nil "RETRY body composes multiple calls with unhandled write effects ~S (wrap in `handle' first)"
                                body-row)))))
    (plan-fallback
     (check-effect-isolation (plan-fallback-primary node) registry handled-frames)
     (check-effect-isolation (plan-fallback-backup node) registry handled-frames)
     (let* ((raw-row (infer-effect-row (plan-fallback-primary node) :registry registry))
            (primary-row (remove-if (lambda (e) (find e handled-frames :key #'first :test #'eq)) raw-row)))
       (when (some #'effect-write-p primary-row)
         (error 'plan-effect-error
                :left node
                :reason (format nil "FALLBACK primary has unhandled write effects ~S (wrap in `handle' first)"
                                primary-row)))))
    (plan-branch
     (check-effect-isolation (plan-branch-then-branch node) registry handled-frames)
     (check-effect-isolation (plan-branch-else-branch node) registry handled-frames))
    (plan-splice
     (dolist (eff (plan-splice-allowed-effects node))
       (unless (typep eff 'effect-kind)
         (error 'plan-effect-error
                :left node
                :reason (format nil "SPLICE declares unknown effect ~S" eff)))))
    (plan-batch (dolist (m (plan-batch-members node)) (check-effect-isolation m registry handled-frames)))
    (plan-ref nil)))

;;;; Static type, dataflow, and availability checking

(defun value-matches-type-p (value type-tag)
  "Return true when VALUE satisfies static schema TYPE-TAG."
  (ecase type-tag
    (:any t)
    (:string (stringp value))
    (:integer (integerp value))
    (:pos-int (and (integerp value) (plusp value)))
    (:boolean (or (eq value t) (null value)))
    (:list (listp value))
    (:plist (valid-plist-p value))))

(defun type-assignable-p (source-type target-type)
  "Return true when an operator returning SOURCE-TYPE can feed an argument of TARGET-TYPE."
  (or (eq source-type target-type)
      (eq target-type :any)
      (eq source-type :any)
      (and (eq source-type :pos-int) (eq target-type :integer))
      (and (eq source-type :plist) (eq target-type :list))))

(defun join-value-types (type-a type-b)
  "Return the least upper bound of static value types TYPE-A and TYPE-B."
  (cond
    ((eq type-a type-b) type-a)
    ((or (and (eq type-a :pos-int) (eq type-b :integer))
         (and (eq type-a :integer) (eq type-b :pos-int)))
     :integer)
    ((or (and (eq type-a :plist) (eq type-b :list))
         (and (eq type-a :list) (eq type-b :plist)))
     :list)
    (t :any)))

(defun branch-predicate-ref (predicate)
  "Return the `plan-arg-ref' tested by branch PREDICATE."
  (second predicate))

(defun item-leaf-calls (node)
  "Return all leaf `plan-call' structs nested inside NODE (including both arms of `plan-branch')."
  (etypecase node
    (plan-call (list node))
    (plan-par (mapcan #'item-leaf-calls (plan-par-children node)))
    (plan-seq (mapcan #'item-leaf-calls (plan-seq-children node)))
    (plan-pure (item-leaf-calls (plan-pure-body node)))
    (plan-allow (item-leaf-calls (plan-allow-body node)))
    (plan-handle (item-leaf-calls (plan-handle-body node)))
    (plan-retry (item-leaf-calls (plan-retry-body node)))
    (plan-fallback (append (item-leaf-calls (plan-fallback-primary node))
                           (item-leaf-calls (plan-fallback-backup node))))
    (plan-branch (append (item-leaf-calls (plan-branch-then-branch node))
                         (item-leaf-calls (plan-branch-else-branch node))))
    (plan-splice '())
    (plan-batch (copy-list (plan-batch-members node)))
    (plan-ref '())))

(defun item-produced-ids (node)
  "Return externally visible exported IDs produced by NODE (branch arm-local IDs stay private)."
  (etypecase node
    (plan-call (list (plan-call-id node)))
    (plan-branch (list (plan-branch-id node)))
    (plan-splice (list (plan-splice-id node)))
    (plan-par (mapcan #'item-produced-ids (plan-par-children node)))
    (plan-seq (mapcan #'item-produced-ids (plan-seq-children node)))
    (plan-pure (item-produced-ids (plan-pure-body node)))
    (plan-allow (item-produced-ids (plan-allow-body node)))
    (plan-handle (item-produced-ids (plan-handle-body node)))
    (plan-retry (item-produced-ids (plan-retry-body node)))
    (plan-fallback (append (item-produced-ids (plan-fallback-primary node))
                           (item-produced-ids (plan-fallback-backup node))))
    (plan-batch (mapcar #'plan-call-id (plan-batch-members node)))
    (plan-ref '())))

(defun item-external-dep-ids (node)
  "Return unique dataflow target IDs referenced by NODE that are produced outside NODE."
  (let ((local (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (deps '()))
    (dolist (id (item-produced-ids node))
      (setf (gethash id local) t))
    (labels ((add-dep (id)
               (unless (or (gethash id local) (gethash id seen))
                 (setf (gethash id seen) t)
                 (push id deps)))
             (walk (n)
               (checkpoint)
               (etypecase n
                 (plan-call
                  (dolist (d (plan-call-dep-ids n)) (add-dep d)))
                 (plan-branch
                  (add-dep (plan-arg-ref-target-id (branch-predicate-ref (plan-branch-predicate n))))
                  (let ((then-locals (make-hash-table :test #'equal))
                        (else-locals (make-hash-table :test #'equal)))
                    (dolist (id (item-produced-ids (plan-branch-then-branch n)))
                      (setf (gethash id then-locals) t))
                    (dolist (id (item-produced-ids (plan-branch-else-branch n)))
                      (setf (gethash id else-locals) t))
                    (dolist (d (item-external-dep-ids (plan-branch-then-branch n)))
                      (unless (gethash d then-locals) (add-dep d)))
                    (let ((tr (plan-arg-ref-target-id (plan-branch-then-return n))))
                      (unless (gethash tr then-locals) (add-dep tr)))
                    (dolist (d (item-external-dep-ids (plan-branch-else-branch n)))
                      (unless (gethash d else-locals) (add-dep d)))
                    (let ((er (plan-arg-ref-target-id (plan-branch-else-return n))))
                      (unless (gethash er else-locals) (add-dep er)))))
                 (plan-splice
                  (add-dep (plan-arg-ref-target-id (plan-splice-source-ref n)))
                  (dolist (imp (plan-splice-imports n))
                    (add-dep (plan-arg-ref-target-id (getf imp :ref)))))
                 (plan-par (dolist (c (plan-par-children n)) (walk c)))
                 (plan-seq (dolist (c (plan-seq-children n)) (walk c)))
                 (plan-pure (walk (plan-pure-body n)))
                 (plan-allow (walk (plan-allow-body n)))
                 (plan-handle (walk (plan-handle-body n)))
                 (plan-retry (walk (plan-retry-body n)))
                 (plan-fallback
                  (walk (plan-fallback-primary n))
                  (walk (plan-fallback-backup n)))
                 (plan-batch (dolist (m (plan-batch-members n)) (walk m)))
                 (plan-ref nil))))
      (walk node))
    (nreverse deps)))

(defun producer-out-type (entry)
  "Return static `value-type-tag' for producer ENTRY `(NODE . SPEC-OR-TYPE)'."
  (let ((rhs (cdr entry)))
    (if (op-spec-p rhs) (op-spec-out-type rhs) rhs)))

(defun producer-dep-ids (entry)
  "Return dataflow dependency IDs for producer ENTRY `(NODE . SPEC-OR-TYPE)'."
  (let ((node (car entry)))
    (if (plan-call-p node)
        (plan-call-dep-ids node)
        (item-external-dep-ids node))))

(defun collect-call-specs (node registry table)
  "Populate TABLE mapping exported producer ID -> (NODE . SPEC-OR-TYPE), rejecting unknown ops and duplicate IDs."
  (labels ((register-id (id node rhs op)
             (when (gethash id table)
               (error 'plan-type-error
                      :op op
                      :reason (format nil "Duplicate call id ~A" (format-diagnostic-value id))))
             (setf (gethash id table) (cons node rhs)))
           (walk (n)
             (etypecase n
               (plan-call
                (let ((spec (find-op-spec (plan-call-op n) registry)))
                  (unless spec
                    (error 'plan-type-error
                           :op (plan-call-op n)
                           :reason (format nil "Unknown operator ~S" (plan-call-op n))))
                  (register-id (plan-call-id n) n spec (plan-call-op n))))
               (plan-branch
                (register-id (plan-branch-id n) n (plan-branch-out-type n) :branch))
               (plan-splice
                (register-id (plan-splice-id n) n (plan-splice-out-type n) :splice))
               (plan-par (dolist (c (plan-par-children n)) (walk c)))
               (plan-seq (dolist (c (plan-seq-children n)) (walk c)))
               (plan-pure (walk (plan-pure-body n)))
               (plan-allow (walk (plan-allow-body n)))
               (plan-handle (walk (plan-handle-body n)))
               (plan-retry (walk (plan-retry-body n)))
               (plan-fallback
                (walk (plan-fallback-primary n))
                (walk (plan-fallback-backup n)))
               (plan-batch (dolist (m (plan-batch-members n)) (walk m)))
               (plan-ref nil))))
    (walk node)))

(defun check-dataflow-cycles (table)
  "Verify the dataflow reference graph in TABLE is acyclic."
  (let ((state (make-hash-table :test #'equal)))
    (labels ((visit (id)
               (case (gethash id state)
                 (:visiting
                  (error 'plan-type-error
                         :reason (format nil "Cyclic dataflow dependency involving ~A"
                                         (format-diagnostic-value id))))
                 (:visited nil)
                 (otherwise
                  (setf (gethash id state) :visiting)
                  (let ((entry (gethash id table)))
                    (when entry
                      (dolist (dep (producer-dep-ids entry))
                        (visit dep))))
                  (setf (gethash id state) :visited)))))
      (maphash (lambda (id _entry)
                 (declare (ignore _entry))
                 (visit id))
               table))))

(defun collect-conditional-ids (node)
  "Return all call IDs produced inside any `plan-fallback' nested in NODE."
  (etypecase node
    ((or plan-call plan-branch plan-splice plan-batch plan-ref) '())
    (plan-par (mapcan #'collect-conditional-ids (plan-par-children node)))
    (plan-seq (mapcan #'collect-conditional-ids (plan-seq-children node)))
    (plan-pure (collect-conditional-ids (plan-pure-body node)))
    (plan-allow (collect-conditional-ids (plan-allow-body node)))
    (plan-handle (collect-conditional-ids (plan-handle-body node)))
    (plan-retry (collect-conditional-ids (plan-retry-body node)))
    (plan-fallback (item-produced-ids node))))

(defun ast-has-any-ref-p (node)
  "Return true when any node inside NODE references another producer via `plan-arg-ref'."
  (checkpoint)
  (etypecase node
    (plan-call (not (null (plan-call-dep-ids node))))
    ((or plan-branch plan-splice) t)
    (plan-seq (some #'ast-has-any-ref-p (plan-seq-children node)))
    (plan-par (some #'ast-has-any-ref-p (plan-par-children node)))
    (plan-pure (ast-has-any-ref-p (plan-pure-body node)))
    (plan-allow (ast-has-any-ref-p (plan-allow-body node)))
    (plan-handle (ast-has-any-ref-p (plan-handle-body node)))
    (plan-retry (ast-has-any-ref-p (plan-retry-body node)))
    (plan-fallback (or (ast-has-any-ref-p (plan-fallback-primary node))
                       (ast-has-any-ref-p (plan-fallback-backup node))))
    (plan-batch (some #'ast-has-any-ref-p (plan-batch-members node)))
    (plan-ref nil)))

(defun check-ref-availability-set (node forbidden)
  "O(N) check rejecting backward `seq' refs and external refs to `fallback' branches."
  (checkpoint)
  (etypecase node
    (plan-call
     (dolist (dep (plan-call-dep-ids node))
       (when (plusp (gethash dep forbidden 0))
         (error 'plan-type-error
                :op (plan-call-op node)
                :reason (format nil "Reference ~A is not guaranteed available at ~A"
                                (format-diagnostic-value dep)
                                (format-diagnostic-value (plan-call-id node)))))))
    (plan-branch
     (dolist (dep (item-external-dep-ids node))
       (when (plusp (gethash dep forbidden 0))
         (error 'plan-type-error
                :op :branch
                :reason (format nil "Reference ~A is not guaranteed available at branch ~A"
                                (format-diagnostic-value dep)
                                (format-diagnostic-value (plan-branch-id node))))))
     (check-ref-availability-set (plan-branch-then-branch node) forbidden)
     (check-ref-availability-set (plan-branch-else-branch node) forbidden))
    (plan-splice
     (dolist (dep (item-external-dep-ids node))
       (when (plusp (gethash dep forbidden 0))
         (error 'plan-type-error
                :op :splice
                :reason (format nil "Reference ~A is not guaranteed available at splice ~A"
                                (format-diagnostic-value dep)
                                (format-diagnostic-value (plan-splice-id node)))))))
    (plan-seq
     (let* ((children (plan-seq-children node))
            (child-ids (mapcar #'item-produced-ids children))
            (child-conds (mapcar #'collect-conditional-ids children)))
       ;; Pre-mark all IDs produced in this seq as later-forbidden, then release each child in order.
       (dolist (ids child-ids)
         (dolist (id ids) (incf (gethash id forbidden 0))))
       (unwind-protect
            (loop for child in children
                  for ids in child-ids
                  for conds in child-conds
                  do (dolist (id ids) (decf (gethash id forbidden 0)))
                     (check-ref-availability-set child forbidden)
                     (dolist (cid conds) (incf (gethash cid forbidden 0))))
         ;; Restore hash-table counts cleanly.
         (dolist (conds child-conds)
           (dolist (cid conds) (decf (gethash cid forbidden 0)))))))
    (plan-par
     (let* ((children (plan-par-children node))
            (child-conds (mapcar #'collect-conditional-ids children)))
       (dolist (conds child-conds)
         (dolist (cid conds) (incf (gethash cid forbidden 0))))
       (unwind-protect
            (loop for child in children
                  for conds in child-conds
                  do (dolist (cid conds) (decf (gethash cid forbidden 0)))
                     (unwind-protect (check-ref-availability-set child forbidden)
                       (dolist (cid conds) (incf (gethash cid forbidden 0)))))
         (dolist (conds child-conds)
           (dolist (cid conds) (decf (gethash cid forbidden 0)))))))
    (plan-pure (check-ref-availability-set (plan-pure-body node) forbidden))
    (plan-allow (check-ref-availability-set (plan-allow-body node) forbidden))
    (plan-handle (check-ref-availability-set (plan-handle-body node) forbidden))
    (plan-retry (check-ref-availability-set (plan-retry-body node) forbidden))
    (plan-fallback
     (let ((p-ids (item-produced-ids (plan-fallback-primary node)))
           (b-ids (item-produced-ids (plan-fallback-backup node))))
       (dolist (id b-ids) (incf (gethash id forbidden 0)))
       (unwind-protect (check-ref-availability-set (plan-fallback-primary node) forbidden)
         (dolist (id b-ids) (decf (gethash id forbidden 0))))
       (dolist (id p-ids) (incf (gethash id forbidden 0)))
       (unwind-protect (check-ref-availability-set (plan-fallback-backup node) forbidden)
         (dolist (id p-ids) (decf (gethash id forbidden 0))))))
    (plan-batch (dolist (m (plan-batch-members node)) (check-ref-availability-set m forbidden)))
    (plan-ref nil)))

(defun check-ref-availability (node &optional forbidden-ids)
  "Reject impossible references: backward refs in `seq' and external refs to `fallback' branches."
  (when (ast-has-any-ref-p node)
    (let ((forbidden (make-hash-table :test #'equal)))
      (dolist (id forbidden-ids)
        (incf (gethash id forbidden 0)))
      (check-ref-availability-set node forbidden))))

(defun check-call-schema (call spec &optional env)
  "Validate CALL's keyword arguments and dataflow refs against SPEC's input schema."
  (let ((args (plan-call-args call))
        (schema (op-spec-in-schema spec))
        (op (op-spec-name spec)))
    (dolist (field schema)
      (let* ((key (arg-spec-key field))
             (present-p (loop for k in args by #'cddr thereis (eq k key)))
             (val (getf args key)))
        (when (and (arg-spec-required field) (not present-p))
          (error 'plan-type-error
                 :op op :field key
                 :reason (format nil "Missing required argument ~S" key)))
        (when present-p
          (if (plan-arg-ref-p val)
              (let* ((tid (plan-arg-ref-target-id val))
                     (tfield (plan-arg-ref-field val))
                     (target (and env (gethash tid env))))
                (unless target
                  (error 'plan-type-error
                         :op op :field key
                         :reason (format nil "Unbound dataflow reference ~A"
                                         (format-diagnostic-value tid))))
                (let ((src-type (producer-out-type target)))
                  (if tfield
                      (unless (member src-type '(:plist :any) :test #'eq)
                        (error 'plan-type-error
                               :op op :field key
                               :reason (format nil "Cannot project :field ~S from non-plist output ~S of ~A"
                                               tfield src-type (format-diagnostic-value tid))))
                      (unless (type-assignable-p src-type (arg-spec-type field))
                        (error 'plan-type-error
                               :op op :field key
                               :reason (format nil "Output type ~S of ~A is not assignable to ~S (~S)"
                                               src-type (format-diagnostic-value tid)
                                               key (arg-spec-type field)))))))
              (progn
                (unless (value-matches-type-p val (arg-spec-type field))
                  (error 'plan-type-error
                         :op op :field key
                         :reason (format nil "Expected ~S for ~S, got ~A"
                                         (arg-spec-type field) key (format-diagnostic-value val))))
                (when (and (eq op :read-file) (eq key :limit)
                           (integerp val)
                           (let ((builtin (find-op-spec :read-file *default-op-registry*)))
                             (and builtin
                                  (eq (op-spec-host spec) (op-spec-host builtin))
                                  (eq (op-spec-effect spec) (op-spec-effect builtin))
                                  (eq (op-spec-out-type spec) (op-spec-out-type builtin))
                                  (schemas-compatible-p (op-spec-in-schema spec)
                                                        (op-spec-in-schema builtin))))
                           (> val 2000))
                  (error 'plan-type-error
                         :op op :field key
                         :reason (format nil ":limit ~A exceeds maximum supported limit 2000"
                                         (format-diagnostic-value val)))))))))
    (loop for (k nil) on args by #'cddr
          unless (find k schema :key #'arg-spec-key :test #'eq)
            do (error 'plan-type-error
                      :op op :field k
                      :reason (format nil "Unknown argument ~S for operator ~S" k op)))))

(declaim (ftype (function (plan-node &key (:registry hash-table) (:initial-env t)) plan-node) type-check-plan))

(defun max-retry-product (node)
  "Return the worst-case nested retry multiplier across NODE."
  (etypecase node
    ((or plan-call plan-splice plan-batch plan-ref) 1)
    (plan-par (loop for c in (plan-par-children node) maximize (max-retry-product c)))
    (plan-seq (loop for c in (plan-seq-children node) maximize (max-retry-product c)))
    (plan-pure (max-retry-product (plan-pure-body node)))
    (plan-allow (max-retry-product (plan-allow-body node)))
    (plan-handle (max-retry-product (plan-handle-body node)))
    (plan-retry (* (plan-retry-max-attempts node)
                   (max-retry-product (plan-retry-body node))))
    (plan-fallback (max (max-retry-product (plan-fallback-primary node))
                        (max-retry-product (plan-fallback-backup node))))
    (plan-branch (max (max-retry-product (plan-branch-then-branch node))
                      (max-retry-product (plan-branch-else-branch node))))))

(defun check-arg-ref-in-env (ref env op field &optional expected-type)
  "Verify REF resolves in ENV and satisfies optional EXPECTED-TYPE; return resolved type."
  (let* ((tid (plan-arg-ref-target-id ref))
         (tfield (plan-arg-ref-field ref))
         (target (and env (gethash tid env))))
    (unless target
      (error 'plan-type-error
             :op op :field field
             :reason (format nil "Unbound dataflow reference ~A"
                             (format-diagnostic-value tid))))
    (let ((src-type (producer-out-type target)))
      (if tfield
          (progn
            (unless (member src-type '(:plist :any) :test #'eq)
              (error 'plan-type-error
                     :op op :field field
                     :reason (format nil "Cannot project :field ~S from non-plist output ~S of ~A"
                                     tfield src-type (format-diagnostic-value tid))))
            :any)
          (progn
            (when (and expected-type (not (type-assignable-p src-type expected-type)))
              (error 'plan-type-error
                     :op op :field field
                     :reason (format nil "Output type ~S of ~A is not assignable to ~S"
                                     src-type (format-diagnostic-value tid) expected-type)))
            src-type)))))

(defun copy-env-table (env &optional exclude-id)
  "Return a shallow copy of producer environment hash table ENV, optionally omitting EXCLUDE-ID."
  (let ((copy (make-hash-table :test #'equal)))
    (maphash (lambda (k v)
               (unless (and exclude-id (equal k exclude-id))
                 (setf (gethash k copy) v)))
             env)
    copy))

(defun type-check-composite-node (node env registry)
  "Type-check `plan-branch' or `plan-splice' NODE against outer ENV and REGISTRY."
  (etypecase node
    (plan-branch
     (let* ((bid (plan-branch-id node))
            (outer-without-self (copy-env-table env bid))
            (pred (plan-branch-predicate node)))
       (check-arg-ref-in-env (branch-predicate-ref pred) outer-without-self :branch :test)
       (labels ((check-arm (arm-body arm-ret)
                  (let ((arm-env (copy-env-table outer-without-self)))
                    (collect-call-specs arm-body registry arm-env)
                    (check-dataflow-cycles arm-env)
                    (check-ref-availability arm-body)
                    (check-combined-dag-cycles arm-body)
                    (maphash (lambda (id entry)
                               (unless (gethash id outer-without-self)
                                 (if (plan-call-p (car entry))
                                     (check-call-schema (car entry) (cdr entry) arm-env)
                                     (type-check-composite-node (car entry) arm-env registry))))
                             arm-env)
                    (let ((cond-ids (collect-conditional-ids arm-body)))
                      (when (member (plan-arg-ref-target-id arm-ret) cond-ids :test #'equal)
                        (error 'plan-type-error
                               :op :branch :field :returning
                               :reason (format nil "Branch return reference ~A is conditional (inside fallback)"
                                               (format-diagnostic-value (plan-arg-ref-target-id arm-ret))))))
                    (check-arg-ref-in-env arm-ret arm-env :branch :returning))))
         (let* ((t-type (check-arm (plan-branch-then-branch node) (plan-branch-then-return node)))
                (e-type (check-arm (plan-branch-else-branch node) (plan-branch-else-return node)))
                (joined (join-value-types t-type e-type)))
           (setf (plan-branch-out-type node) joined
                 (gethash bid env) (cons node joined))
           joined))))
    (plan-splice
     (let* ((sid (plan-splice-id node))
            (outer-without-self (copy-env-table env sid))
            (src-type (check-arg-ref-in-env (plan-splice-source-ref node) outer-without-self :splice :plan)))
       (unless (member src-type '(:list :string :any) :test #'eq)
         (error 'plan-type-error
                :op :splice :field :plan
                :reason (format nil "SPLICE :plan ref must yield :list, :string, or :any, got ~S"
                                src-type)))
       (dolist (imp (plan-splice-imports node))
         (check-arg-ref-in-env (getf imp :ref) outer-without-self :splice :imports))
       (plan-splice-out-type node)))))

(defun type-check-plan (node &key (registry *default-op-registry*) initial-env)
  "Verify every call, effect isolation boundary, retry budget, dataflow availability, and DAG acyclicity."
  (when (> (max-retry-product node) 64)
    (error 'plan-effect-error
           :reason "Nested retry attempts exceed maximum budget of 64"))
  (let ((env (if initial-env (copy-env-table initial-env) (make-hash-table :test #'equal))))
    (collect-call-specs node registry env)
    (check-effect-isolation node registry)
    (check-dataflow-cycles env)
    (check-ref-availability node)
    (check-combined-dag-cycles node)
    ;; Type-check composite producers first so their joined output types are published in ENV.
    (maphash (lambda (id entry)
               (unless (and initial-env (gethash id initial-env))
                 (when (or (plan-branch-p (car entry)) (plan-splice-p (car entry)))
                   (type-check-composite-node (car entry) env registry))))
             env)
    (maphash (lambda (id entry)
               (unless (and initial-env (gethash id initial-env))
                 (when (plan-call-p (car entry))
                   (check-call-schema (car entry) (cdr entry) env))))
             env)
    node))

;;;; Canonicalization (handler propagation, associativity, sorted args)

(defun canonicalize-call-args (args root &key (normalize-paths t))
  "Return a deterministically sorted plist for ARGS with mutable values snapshotted."
  (let ((pairs (loop for (k v) on args by #'cddr
                     collect (cons k (if (and normalize-paths (eq k :path) (stringp v))
                                         (clone-plan-value
                                          (normalize-plan-path root v :collapse-dotdot nil :expand-home t))
                                         (clone-plan-value v))))))
    (loop for (k . v) in (sort (copy-list pairs) #'string< :key (lambda (p) (symbol-name (car p))))
          append (list k v))))

(defun canonical-key-value (val)
  "Convert VAL into an unambiguous `equal'-comparable structural key (distinguishing lists/vectors)."
  (cond
    ((plan-arg-ref-p val) (list :ref-tag (plan-arg-ref-sexp val)))
    ((stringp val) val)
    ((vectorp val)
     (cons :vec-tag (loop for el across val collect (canonical-key-value el))))
    ((consp val)
     (let* ((head (cons (canonical-key-value (car val)) nil))
            (tail head)
            (cur (cdr val)))
       (loop while (consp cur)
             do (let ((cell (cons (canonical-key-value (car cur)) nil)))
                  (setf (cdr tail) cell
                        tail cell
                        cur (cdr cur))))
       (if cur
           (list :improper-list-tag head (canonical-key-value cur))
           (cons :list-tag head))))
    (t val)))

(defun canonical-key-args (args)
  "Convert ARGS into a structural key plist with refs, lists, and vectors unambiguously encoded."
  (loop for (k v) on args by #'cddr
        append (list k (canonical-key-value v))))

(defun wire-safe-value (val &optional charge-fn)
  "Deep-copy VAL for serialization, rendering `plan-arg-ref' and charging bytes incrementally."
  (cond
    ((plan-arg-ref-p val)
     (wire-safe-value (plan-arg-ref-sexp val) charge-fn))
    ((stringp val)
     (when charge-fn (funcall charge-fn (wire-string-byte-length val)))
     (copy-seq val))
    ((vectorp val)
     (when charge-fn (funcall charge-fn (+ 2 (length val))))
     (map 'vector (lambda (x) (wire-safe-value x charge-fn)) val))
    ((consp val)
     (when charge-fn (funcall charge-fn 2))
     (let* ((head (cons (wire-safe-value (car val) charge-fn) nil))
            (tail head)
            (cur (cdr val)))
       (loop while (consp cur)
             do (when charge-fn (funcall charge-fn 1))
                (let ((cell (cons (wire-safe-value (car cur) charge-fn) nil)))
                  (setf (cdr tail) cell
                        tail cell
                        cur (cdr cur))))
       (when cur
         (error 'plan-validation-error
                :reason "Wire-serialized plan values must be proper lists (dotted pairs are not allowed)"))
       head))
    ((symbolp val)
     (when charge-fn (funcall charge-fn (+ 2 (length (symbol-name val)))))
     val)
    ((integerp val)
     (when charge-fn
       (funcall charge-fn (+ 2 (ceiling (max 1 (integer-length val)) 3))))
     val)
    (t
     (when charge-fn (funcall charge-fn 24))
     val)))

(defun wire-safe-args (args &optional charge-fn)
  "Convert ARGS into a wire-printable plist, deep-copying mutable values and charging CHARGE-FN."
  (loop for (k v) on args by #'cddr
        do (when charge-fn (funcall charge-fn (+ 4 (length (symbol-name k)))))
        append (list k (wire-safe-value v charge-fn))))

(defun flatten-par-children (children)
  "Apply associativity law: (par (par a b) c) -> (par a b c)."
  (mapcan (lambda (child)
            (if (plan-par-p child)
                (copy-list (plan-par-children child))
                (list child)))
          children))

(defun flatten-seq-children (children)
  "Apply associativity law: (seq (seq a b) c) -> (seq a b c)."
  (mapcan (lambda (child)
            (if (plan-seq-p child)
                (copy-list (plan-seq-children child))
                (list child)))
          children))

(defun contains-plan-arg-ref-p (val)
  "Return T when VAL is or contains a `plan-arg-ref' node."
  (cond
    ((plan-arg-ref-p val) t)
    ((consp val)
     (or (contains-plan-arg-ref-p (car val))
         (contains-plan-arg-ref-p (cdr val))))
    (t nil)))

(defvar *compile-overlay-key-bytes* nil
  "Dynamic single-element cons cell `(BYTES)' tracking aggregate overlay key bytes during compilation.")

(defun canonicalize-with-handlers (node root registry handlers)
  "Normalize NODE, pushing lexical effect HANDLERS onto leaf `plan-call' nodes."
  (etypecase node
    (plan-call
     (let* ((op (plan-call-op node))
            (spec (find-op-spec op registry))
            (fs-domain-p (and spec (eq (effect-domain (op-spec-effect spec)) :fs)))
            (canon-args (canonicalize-call-args (plan-call-args node) root
                                                :normalize-paths fs-domain-p))
            (all-handlers (append (plan-call-handlers node) handlers))
            (has-dynamic-arg (contains-plan-arg-ref-p canon-args))
            (res-fn (and spec (op-spec-resource-fn spec)))
            (builtin-res-fn-p (or (eq res-fn #'path-resource)
                                  (eq res-fn #'dir-resource)
                                  (eq res-fn #'buffer-resource)))
            ;; Built-in extractors read `:path' (already normalized against ROOT), so pass "." to
            ;; avoid double-rooting. Custom extractors may resolve non-`:path' fields against ROOT.
            (extracted-res (if (and res-fn (or builtin-res-fn-p (not has-dynamic-arg)))
                               (funcall res-fn
                                        (if builtin-res-fn-p canon-args (clone-plan-value canon-args))
                                        (if builtin-res-fn-p "." (clone-plan-value root)))
                               :all))
            (raw-resource (if (and fs-domain-p
                                   (not (eq extracted-res :all))
                                   (not (stringp extracted-res))
                                   (not (and (consp extracted-res)
                                             (eq (car extracted-res) :prefix)
                                             (stringp (cadr extracted-res)))))
                              :all
                              extracted-res))
            (handled-p (and spec (find (op-spec-effect spec) all-handlers :key #'first :test #'eq)))
            (eff-handlers (when handled-p (list handled-p)))
            (resource (if (and (not handled-p)
                               spec
                               (eq (effect-domain (op-spec-effect spec)) :fs))
                          (resolve-disk-resource raw-resource)
                          raw-resource))
            (key (list* op (canonical-key-args canon-args)
                        (when eff-handlers (list :handlers eff-handlers)))))
       (make-plan-call (clone-plan-value (plan-call-id node)) op canon-args
                       :canonical-key key
                       :resource resource
                       :lexical-resource raw-resource
                       :effectful (plan-call-effectful node)
                       :handlers eff-handlers)))
    (plan-par
     (let* ((mapped (mapcar (lambda (c) (canonicalize-with-handlers c root registry handlers))
                            (plan-par-children node)))
            (flat (flatten-par-children mapped)))
       (if (= (length flat) 1) (first flat) (make-plan-par flat))))
    (plan-seq
     (let* ((mapped (mapcar (lambda (c) (canonicalize-with-handlers c root registry handlers))
                            (plan-seq-children node)))
            (flat (flatten-seq-children mapped)))
       (if (= (length flat) 1) (first flat) (make-plan-seq flat))))
    (plan-pure (canonicalize-with-handlers (plan-pure-body node) root registry handlers))
    (plan-allow (canonicalize-with-handlers (plan-allow-body node) root registry handlers))
    (plan-handle
     (let* ((strat (plan-handle-strategy node))
            (raw-cfg (plan-handle-config node))
            (snap-cfg
              (if (and (eq strat :overlay) (listp raw-cfg))
                  (let ((count 0)
                        (acc '()))
                    (dolist (entry raw-cfg)
                      (when (zerop (logand count 255))
                        (checkpoint))
                      (incf count)
                      (when (> count *plan-max-overlay-entries*)
                        (error 'plan-budget-error
                               :reason (format nil "Overlay handler exceeds ~D-entry limit"
                                               *plan-max-overlay-entries*)))
                      (if (and (consp entry) (stringp (car entry)))
                          (let ((k (normalize-plan-path root (car entry) :expand-home t))
                                (v (if (consp (cdr entry)) (cadr entry) (cdr entry))))
                            (when *compile-overlay-key-bytes*
                              (incf (car *compile-overlay-key-bytes*)
                                    (utf8-byte-length k *plan-max-overlay-key-bytes*))
                              (when (> (car *compile-overlay-key-bytes*) *plan-max-overlay-key-bytes*)
                                (error 'plan-budget-error
                                       :reason (format nil "Aggregate overlay normalized keys exceed ~D-byte limit"
                                                       *plan-max-overlay-key-bytes*))))
                            (push (cons k (clone-plan-value v)) acc))
                          (push (clone-plan-value entry) acc)))
                    (nreverse acc))
                  (clone-plan-value raw-cfg)))
            (frame (list (plan-handle-effect node) strat snap-cfg)))
       (canonicalize-with-handlers (plan-handle-body node) root registry (cons frame handlers))))
    (plan-retry
     (make-plan-retry (plan-retry-max-attempts node)
                      (canonicalize-with-handlers (plan-retry-body node) root registry handlers)))
    (plan-fallback
     (make-plan-fallback (canonicalize-with-handlers (plan-fallback-primary node) root registry handlers)
                         (canonicalize-with-handlers (plan-fallback-backup node) root registry handlers)))
    (plan-branch
     (make-plan-branch (clone-plan-value (plan-branch-id node))
                       (clone-plan-value (plan-branch-predicate node))
                       (canonicalize-with-handlers (plan-branch-then-branch node) root registry handlers)
                       (canonicalize-with-handlers (plan-branch-else-branch node) root registry handlers)
                       (clone-plan-value (plan-branch-then-return node))
                       (clone-plan-value (plan-branch-else-return node))
                       nil nil
                       (plan-branch-out-type node)))
    (plan-splice
     (make-plan-splice (clone-plan-value (plan-splice-id node))
                       (clone-plan-value (plan-splice-source-ref node))
                       (copy-list (plan-splice-allowed-effects node))
                       (clone-plan-value (plan-splice-imports node))
                       :out-type (plan-splice-out-type node)
                       :handlers (append (plan-splice-handlers node) handlers)))
    (plan-batch node)
    (plan-ref node)))

(declaim (ftype (function (plan-node &key (:root string) (:registry hash-table)) plan-node)
                canonicalize-plan))

(defun canonicalize-plan (node &key (root ".") (registry *default-op-registry*))
  "Normalize NODE by propagating handlers, flattening combinators, and computing keys."
  (canonicalize-with-handlers node root registry '()))

;;;; Barrier-preserving wave scheduling, CSE alias rewriting, and batch fusion

(defun invalidate-seen-for-call (seen call spec)
  "Remove entries from SEEN table invalidated by mutating CALL using `calls-conflict-p'."
  (let ((eff (op-spec-effect spec)))
    (unless (find eff (plan-call-handlers call) :key #'first :test #'eq)
      (when (or (effect-barrier-p eff) (effect-write-p eff))
        (maphash (lambda (k entry)
                   (let ((prev-call (car entry))
                         (prev-spec (cdr entry)))
                     (when (and (not (op-pure-p prev-spec))
                                (calls-conflict-p call spec prev-call prev-spec))
                       (remhash k seen))))
                 seen)))))

(defun items-conflict-p (item-a item-b registry)
  "Return true when any leaf call in ITEM-A conflicts with any leaf call in ITEM-B."
  (when (and (plan-call-p item-a) (plan-call-p item-b))
    (return-from items-conflict-p
      (calls-conflict-p item-a (find-op-spec (plan-call-op item-a) registry)
                        item-b (find-op-spec (plan-call-op item-b) registry))))
  (let ((calls-a (item-leaf-calls item-a))
        (calls-b (item-leaf-calls item-b))
        (checks 0))
    (some (lambda (ca)
            (let ((sa (find-op-spec (plan-call-op ca) registry)))
              (some (lambda (cb)
                      (when (zerop (logand (incf checks) 255))
                        (checkpoint))
                      (calls-conflict-p ca sa cb (find-op-spec (plan-call-op cb) registry)))
                    calls-b)))
          calls-a)))

(defun item-conflicts-with-wave-p (item wave-items registry)
  "Return true when ITEM conflicts with any item already placed in WAVE-ITEMS."
  (some (lambda (other) (items-conflict-p item other registry)) wave-items))

(defparameter *plan-max-items* 2048
  "Maximum number of top-level scheduled items admitted by `compile-plan'.")

(defun collect-seq-items-and-edges (node edges-table &optional (count-box (list 0)))
  "Flatten NODE into top-level executable items while recording `seq' barrier EDGES-TABLE.
EDGES-TABLE maps each item object to the list of item objects that must precede it."
  (etypecase node
    ((or plan-call plan-retry plan-fallback plan-branch plan-splice)
     (when (> (incf (car count-box)) *plan-max-items*)
       (error 'plan-budget-error
              :reason (format nil "Plan exceeds maximum of ~D scheduled items"
                              *plan-max-items*)))
     (list node))
    (plan-batch
     (let ((members (plan-batch-members node)))
       (when (> (incf (car count-box) (length members)) *plan-max-items*)
         (error 'plan-budget-error
                :reason (format nil "Plan exceeds maximum of ~D scheduled items"
                                *plan-max-items*)))
       (copy-list members)))
    (plan-ref '())
    (plan-pure (collect-seq-items-and-edges (plan-pure-body node) edges-table count-box))
    (plan-allow (collect-seq-items-and-edges (plan-allow-body node) edges-table count-box))
    (plan-handle (collect-seq-items-and-edges (plan-handle-body node) edges-table count-box))
    (plan-par
     (let ((all-rev '()))
       (dolist (c (plan-par-children node))
         (dolist (it (collect-seq-items-and-edges c edges-table count-box))
           (push it all-rev)))
       (nreverse all-rev)))
    (plan-seq
     (let ((prev-group '())
           (all-rev '()))
       (dolist (child (plan-seq-children node))
         (let ((cur-group (collect-seq-items-and-edges child edges-table count-box)))
           (when (and prev-group cur-group)
             (dolist (cur cur-group)
               (setf (gethash cur edges-table)
                     (union (gethash cur edges-table) prev-group :test #'eq))))
           (when cur-group
             (setf prev-group cur-group)
             (dolist (it cur-group)
               (push it all-rev)))))
       (nreverse all-rev)))))

(defun topo-sort-items (items seq-edges)
  "Topologically sort ITEMS by both dataflow references and `seq' barrier edges.
Signals `plan-type-error' if the combined graph contains a cycle."
  (let ((id->item (make-hash-table :test #'equal))
        (state (make-hash-table :test #'eq))
        (ordered '()))
    (dolist (it items)
      (dolist (id (item-produced-ids it))
        (setf (gethash id id->item) it)))
    (labels ((emit (it)
               (case (gethash it state)
                 (:visiting
                  (error 'plan-type-error
                         :reason (format nil "Cyclic dependency combining seq barrier and dataflow involving ~A"
                                         (format-diagnostic-value (item-produced-ids it)))))
                 (:visited nil)
                 (otherwise
                  (setf (gethash it state) :visiting)
                  (dolist (pred (gethash it seq-edges))
                    (emit pred))
                  (dolist (dep-id (item-external-dep-ids it))
                    (let ((pred (gethash dep-id id->item)))
                      (when (and pred (not (eq pred it)))
                        (emit pred))))
                  (setf (gethash it state) :visited)
                  (push it ordered)))))
      (dolist (it items) (emit it)))
    (nreverse ordered)))

(defun check-combined-dag-cycles (node)
  "Verify that combined `seq' barriers and dataflow references in NODE form an acyclic DAG."
  (let* ((seq-edges (make-hash-table :test #'eq))
         (items (collect-seq-items-and-edges node seq-edges)))
    (topo-sort-items items seq-edges)
    (dolist (it items)
      (typecase it
        (plan-retry (check-combined-dag-cycles (plan-retry-body it)))
        (plan-fallback
         (check-combined-dag-cycles (plan-fallback-primary it))
         (check-combined-dag-cycles (plan-fallback-backup it)))
        (plan-branch
         (check-combined-dag-cycles (plan-branch-then-branch it))
         (check-combined-dag-cycles (plan-branch-else-branch it))))))
  nil)

(defun node-may-suspend-p (node registry)
  "Return true when executing NODE may yield an unhandled suspendable host effect."
  (etypecase node
    (plan-call
     (let* ((spec (find-op-spec (plan-call-op node) registry))
            (eff (and spec (op-spec-effect spec))))
       (and spec
            (op-suspendable-p spec)
            (not (find eff (plan-call-handlers node) :key #'first :test #'eq)))))
    (plan-branch
     (or (node-may-suspend-p (plan-branch-then-branch node) registry)
         (node-may-suspend-p (plan-branch-else-branch node) registry)))
    (plan-splice
     (some (lambda (eff)
             (and (effect-host-p eff)
                  (not (find eff (plan-splice-handlers node) :key #'first :test #'eq))))
           (plan-splice-allowed-effects node)))
    (plan-fallback
     (or (node-may-suspend-p (plan-fallback-primary node) registry)
         (node-may-suspend-p (plan-fallback-backup node) registry)))
    (plan-retry (node-may-suspend-p (plan-retry-body node) registry))
    (plan-par (some (lambda (c) (node-may-suspend-p c registry)) (plan-par-children node)))
    (plan-seq (some (lambda (c) (node-may-suspend-p c registry)) (plan-seq-children node)))
    (plan-pure (node-may-suspend-p (plan-pure-body node) registry))
    (plan-allow (node-may-suspend-p (plan-allow-body node) registry))
    (plan-handle (node-may-suspend-p (plan-handle-body node) registry))
    (plan-batch (some (lambda (m) (node-may-suspend-p m registry)) (plan-batch-members node)))
    (plan-ref nil)))

(defun node-needs-frame-machine-p (node registry)
  "Return true when NODE contains any `plan-branch', `plan-splice', or unhandled suspendable call."
  (etypecase node
    ((or plan-branch plan-splice) t)
    (plan-call (node-may-suspend-p node registry))
    (plan-fallback
     (or (node-needs-frame-machine-p (plan-fallback-primary node) registry)
         (node-needs-frame-machine-p (plan-fallback-backup node) registry)))
    (plan-retry (node-needs-frame-machine-p (plan-retry-body node) registry))
    (plan-par (some (lambda (c) (node-needs-frame-machine-p c registry)) (plan-par-children node)))
    (plan-seq (some (lambda (c) (node-needs-frame-machine-p c registry)) (plan-seq-children node)))
    (plan-pure (node-needs-frame-machine-p (plan-pure-body node) registry))
    (plan-allow (node-needs-frame-machine-p (plan-allow-body node) registry))
    (plan-handle (node-needs-frame-machine-p (plan-handle-body node) registry))
    (plan-batch (some (lambda (m) (node-needs-frame-machine-p m registry)) (plan-batch-members node)))
    (plan-ref nil)))

(defun item-wave-kind (item registry)
  "Return the scheduling `wave-kind' (`:compute', `:suspend', or `:control') for ITEM."
  (cond
    ((or (plan-branch-p item) (plan-splice-p item)) :control)
    ((and (plan-call-p item) (node-may-suspend-p item registry)) :suspend)
    ((and (or (plan-fallback-p item) (plan-retry-p item))
          (node-needs-frame-machine-p item registry))
     :control)
    (t :compute)))

(defun call-fs-topology-barrier-p (call spec)
  "Return true when CALL is an unhandled `:world' or `:write-fs' barrier."
  (when spec
    (let ((eff (op-spec-effect spec)))
      (and (or (effect-barrier-p eff)
               (eq eff :write-fs))
           (not (find eff (plan-call-handlers call) :key #'first :test #'eq))))))

(defun item-has-unhandled-world-p (item registry)
  "Return true when ITEM contains an unhandled `:world' or `:write-fs' barrier leaf call."
  (some (lambda (leaf)
          (call-fs-topology-barrier-p leaf (find-op-spec (plan-call-op leaf) registry)))
        (item-leaf-calls item)))

(defun item-fs-access-flags (item registry)
  "Return (values READS-FS-P WRITES-FS-P) for unhandled filesystem leaf calls in ITEM."
  (let ((reads nil)
        (writes nil))
    (dolist (leaf (item-leaf-calls item))
      (let* ((spec (find-op-spec (plan-call-op leaf) registry))
             (eff (and spec (op-spec-effect spec))))
        (when (and eff (not (find eff (plan-call-handlers leaf) :key #'first :test #'eq)))
          (when (eq eff :read-fs) (setf reads t))
          (when (eq eff :write-fs) (setf writes t)))))
    (values reads writes)))

(defun items-conflict-with-barrier-p (item-a item-b registry pred-after-world
                                      &optional barrier-before-pair-p)
  "Return true when ITEM-A and ITEM-B conflict, conservatively after a `:world' or compound topology barrier."
  (or (items-conflict-p item-a item-b registry)
      (when (or barrier-before-pair-p
                (and pred-after-world
                     (gethash item-a pred-after-world)
                     (gethash item-b pred-after-world))
                (and (not (plan-call-p item-a)) (item-has-unhandled-world-p item-a registry))
                (and (not (plan-call-p item-b)) (item-has-unhandled-world-p item-b registry)))
        (multiple-value-bind (ra wa) (item-fs-access-flags item-a registry)
          (multiple-value-bind (rb wb) (item-fs-access-flags item-b registry)
            (or (and wa (or rb wb))
                (and wb (or ra wa))))))))

(defun item-conflicts-with-wave-barrier-p (item wave-items registry pred-after-world
                                           &optional barrier-before-wave-p)
  "Return true when ITEM conflicts with any item in WAVE-ITEMS."
  (some (lambda (other)
          (items-conflict-with-barrier-p item other registry pred-after-world barrier-before-wave-p))
        wave-items))

(defun snapshot-op-registry (registry)
  "Return a shallow immutable snapshot of operator REGISTRY."
  (let ((copy (make-hash-table :test #'eq)))
    (maphash (lambda (k v) (setf (gethash k copy) v)) registry)
    copy))

(defun schedule-items-pass (sorted seq-edges registry strict-par initial-world barrier-info)
  "Run one topological wave-scheduling pass over SORTED using BARRIER-INFO.
BARRIER-INFO is NIL or `(EARLIEST-WAVE EARLIEST-OWNER SECOND-WAVE)'.
Returns (values WAVES NEW-BARRIER-INFO)."
  (let* ((n (length sorted))
         (id->item (make-hash-table :test #'equal))
         (item->idx (when strict-par (make-hash-table :test #'eq)))
         (anc-bits (when strict-par (make-array n)))
         (after-world (make-hash-table :test #'eq))
         (earliest-wave (when initial-world -1))
         (earliest-owner (when initial-world :multiple))
         (second-wave nil)
         (prev-earliest (first barrier-info))
         (prev-owner (second barrier-info))
         (prev-second (third barrier-info))
         (waves (make-array 0 :adjustable t :fill-pointer 0))
         (wave-kinds (make-array 0 :adjustable t :fill-pointer 0))
         (wave-has-writer (make-array 0 :adjustable t :fill-pointer 0))
         (wave-of-item (make-hash-table :test #'eq))
         (wave-of-id (make-hash-table :test #'equal)))
    (loop for it in sorted
          for i from 0
          do (when strict-par
               (setf (gethash it item->idx) i
                     (aref anc-bits i) (make-array n :element-type 'bit :initial-element 0)))
             (dolist (id (item-produced-ids it))
               (setf (gethash id id->item) it)))
    (labels ((effective-barrier-floor (item)
               (if (and prev-owner (not (eq prev-owner :multiple)) (eq item prev-owner))
                   prev-second
                   prev-earliest))
             (record-barrier (item widx)
               (cond
                 ((or (null earliest-wave) (< widx earliest-wave))
                  (setf second-wave earliest-wave
                        earliest-wave widx
                        earliest-owner item))
                 ((= widx earliest-wave)
                  (unless (eq earliest-owner item)
                    (setf earliest-owner :multiple)))
                 ((or (null second-wave) (< widx second-wave))
                  (setf second-wave widx))))
             (item-pure-call-p (item)
               (and (plan-call-p item)
                    (let ((s (find-op-spec (plan-call-op item) registry)))
                      (and s (op-pure-p s)))))
             (item-read-only-call-p (item)
               (and (plan-call-p item)
                    (let ((s (find-op-spec (plan-call-op item) registry)))
                      (and s (or (op-pure-p s)
                                 (member (op-spec-effect s) '(:read-fs :read-editor) :test #'eq))))))
             (check-strict-conflicts (item idx min-wave)
               (when (and strict-par (not (item-pure-call-p item)))
                 (let ((my-anc (aref anc-bits idx))
                       (ro-p (item-read-only-call-p item))
                       (eff-floor (effective-barrier-floor item)))
                   (loop for widx from 0 below (length waves)
                         for barrier-before-p = (or initial-world
                                                    (and eff-floor (< eff-floor (min min-wave widx))))
                         when (or (not ro-p) (aref wave-has-writer widx))
                           do (dolist (other (aref waves widx))
                                (let ((oi (gethash other item->idx)))
                                  (when (and (or (null oi) (zerop (sbit my-anc oi)))
                                             (items-conflict-with-barrier-p
                                              item other registry after-world barrier-before-p))
                                    (error 'plan-effect-error
                                           :left item :right other
                                           :reason "Conflicting operations inside strict par"))))))))
             (find-target-wave (item min-wave wkind)
               (when (eq wkind :control)
                 (return-from find-target-wave (max min-wave (length waves))))
               (let ((ro-p (item-read-only-call-p item))
                     (pure-p (item-pure-call-p item))
                     (eff-floor (effective-barrier-floor item))
                     (candidate min-wave))
                 (loop
                   (when (>= candidate (length waves))
                     (return candidate))
                   (let ((last-conflict
                           (if pure-p
                               nil
                               (loop for widx from (1- (length waves)) downto candidate
                                     for barrier-before-p = (or initial-world
                                                                (and eff-floor (< eff-floor (min candidate widx))))
                                     when (or (not ro-p) (aref wave-has-writer widx))
                                       when (item-conflicts-with-wave-barrier-p
                                             item (aref waves widx) registry after-world barrier-before-p)
                                         return widx))))
                     (cond
                       (last-conflict
                        (setf candidate (1+ last-conflict)))
                       ((not (eq (aref wave-kinds candidate) wkind))
                        (incf candidate))
                       (t (return candidate))))))))
      (loop for item in sorted
            for idx from 0
            do (checkpoint)
               (let* ((wkind (item-wave-kind item registry))
                      (deps (item-external-dep-ids item))
                      (seq-preds (gethash item seq-edges))
                      (min-from-data (loop for d in deps
                                           for dw = (gethash d wave-of-id)
                                           maximize (if dw (1+ dw) 0)))
                      (min-from-seq (loop for p in seq-preds
                                          for pw = (gethash p wave-of-item)
                                          maximize (if pw (1+ pw) 0)))
                      (min-wave (max min-from-data min-from-seq))
                      (pred-has-world initial-world))
                 (flet ((visit-pred (p)
                          (when (or (gethash p after-world)
                                    (item-has-unhandled-world-p p registry))
                            (setf pred-has-world t))
                          (when strict-par
                            (let ((pred-idx (gethash p item->idx)))
                              (when pred-idx
                                (setf (sbit (aref anc-bits idx) pred-idx) 1)
                                (bit-ior (aref anc-bits idx) (aref anc-bits pred-idx) t))))))
                   (dolist (p seq-preds) (visit-pred p))
                   (dolist (d deps)
                     (let ((prod (gethash d id->item)))
                       (when (and prod (not (eq prod item)))
                         (visit-pred prod)))))
                 (when pred-has-world
                   (setf (gethash item after-world) t))
                 (let ((target-wave (find-target-wave item min-wave wkind)))
                   (unless (item-pure-call-p item)
                     (check-strict-conflicts item idx target-wave))
                   (when (item-has-unhandled-world-p item registry)
                     (record-barrier item target-wave))
                   (let ((is-writer (or (not (eq wkind :compute))
                                        (not (item-read-only-call-p item)))))
                     (if (< target-wave (length waves))
                         (progn
                           (push item (aref waves target-wave))
                           (when is-writer
                             (setf (aref wave-has-writer target-wave) t)))
                         (progn
                           (setf target-wave (length waves))
                           (vector-push-extend (list item) waves)
                           (vector-push-extend wkind wave-kinds)
                           (vector-push-extend is-writer wave-has-writer))))
                   (setf (gethash item wave-of-item) target-wave)
                   (dolist (id (item-produced-ids item))
                     (setf (gethash id wave-of-id) target-wave))))))
    (values (loop for i from 0 below (length waves)
                  collect (cons (aref wave-kinds i) (nreverse (aref waves i))))
            (when earliest-wave (list earliest-wave earliest-owner second-wave)))))

(defun merge-barrier-info (old new)
  "Monotonically combine barrier summaries OLD and NEW `(EARLIEST OWNER SECOND)'."
  (cond
    ((null old) new)
    ((null new) old)
    (t
     (destructuring-bind (e1 o1 s1) old
       (destructuring-bind (e2 o2 s2) new
         (let ((e nil) (o nil) (s nil))
           (flet ((add (w owner)
                    (when w
                      (cond
                        ((or (null e) (< w e))
                         (setf s e e w o owner))
                        ((= w e)
                         (unless (and o owner (not (eq o :multiple)) (eq o owner))
                           (setf o :multiple)))
                        ((or (null s) (< w s))
                         (setf s w))))))
             (add e1 o1)
             (add s1 :multiple)
             (add e2 o2)
             (add s2 :multiple))
           (when e (list e o s))))))))

(defun schedule-items (items seq-edges registry strict-par &optional initial-world)
  "Partition ITEMS into ordered waves honoring `seq' barriers, dataflow deps, and conflicts."
  (when (> (length items) *plan-max-items*)
    (error 'plan-budget-error
           :reason (format nil "Plan exceeds maximum of ~D scheduled items" *plan-max-items*)))
  (let ((sorted (topo-sort-items items seq-edges))
        (barrier-info (when initial-world (list -1 :multiple nil))))
    (loop for pass from 0 below 8
          do (multiple-value-bind (waves next-info)
                 (schedule-items-pass sorted seq-edges registry strict-par initial-world barrier-info)
               (let ((merged (merge-barrier-info barrier-info next-info)))
                 (if (equal merged barrier-info)
                     (return waves)
                     (setf barrier-info merged))))
          finally (return (values (schedule-items-pass sorted seq-edges registry strict-par
                                                       initial-world (list 0 :multiple nil)))))))

(defun rewrite-item-aliases (item alias-map)
  "Rewrite any `plan-arg-ref' inside ITEM whose target was deduplicated via ALIAS-MAP."
  (if (zerop (hash-table-count alias-map))
      item
      (etypecase item
        (plan-call
         (let* ((args (plan-call-args item))
                (changed nil)
                (new-args
                  (loop for (k v) on args by #'cddr
                        append (if (plan-arg-ref-p v)
                                   (let ((mapped (gethash (plan-arg-ref-target-id v) alias-map)))
                                     (if mapped
                                         (progn
                                           (setf changed t)
                                           (list k (make-plan-arg-ref mapped (plan-arg-ref-field v))))
                                         (list k v)))
                                   (list k v)))))
           (if (not changed)
               item
               (let ((handlers (plan-call-handlers item)))
                 (make-plan-call (plan-call-id item) (plan-call-op item) new-args
                                 :canonical-key (list* (plan-call-op item) (canonical-key-args new-args)
                                                       (when handlers (list :handlers handlers)))
                                 :resource (plan-call-resource item)
                                 :lexical-resource (plan-call-lexical-resource item)
                                 :effectful (plan-call-effectful item)
                                 :handlers handlers)))))
        (plan-retry
         (make-plan-retry (plan-retry-max-attempts item)
                          (rewrite-item-aliases (plan-retry-body item) alias-map)))
        (plan-fallback
         (make-plan-fallback (rewrite-item-aliases (plan-fallback-primary item) alias-map)
                             (rewrite-item-aliases (plan-fallback-backup item) alias-map)))
        (plan-branch
         (flet ((rw-ref (r)
                  (let ((mapped (gethash (plan-arg-ref-target-id r) alias-map)))
                    (if mapped (make-plan-arg-ref mapped (plan-arg-ref-field r)) r))))
           (let* ((pred (plan-branch-predicate item))
                  (new-pred (if (eq (first pred) :eq)
                                (list :eq (rw-ref (second pred)) (third pred))
                                (list (first pred) (rw-ref (second pred))))))
             (make-plan-branch (plan-branch-id item)
                               new-pred
                               (rewrite-item-aliases (plan-branch-then-branch item) alias-map)
                               (rewrite-item-aliases (plan-branch-else-branch item) alias-map)
                               (rw-ref (plan-branch-then-return item))
                               (rw-ref (plan-branch-else-return item))
                               (plan-branch-compiled-then item)
                               (plan-branch-compiled-else item)
                               (plan-branch-out-type item)
                               (plan-branch-may-suspend item)))))
        (plan-splice
         (flet ((rw-ref (r)
                  (let ((mapped (gethash (plan-arg-ref-target-id r) alias-map)))
                    (if mapped (make-plan-arg-ref mapped (plan-arg-ref-field r)) r))))
           (make-plan-splice (plan-splice-id item)
                             (rw-ref (plan-splice-source-ref item))
                             (plan-splice-allowed-effects item)
                             (mapcar (lambda (imp)
                                       (list :name (getf imp :name)
                                             :ref (rw-ref (getf imp :ref))))
                                     (plan-splice-imports item))
                             :out-type (plan-splice-out-type item)
                             :handlers (plan-splice-handlers item))))
        (plan-par (make-plan-par (mapcar (lambda (c) (rewrite-item-aliases c alias-map))
                                         (plan-par-children item))))
        (plan-seq (make-plan-seq (mapcar (lambda (c) (rewrite-item-aliases c alias-map))
                                         (plan-seq-children item))))
        (plan-batch item)
        (plan-ref item))))

(defun coalesce-wave-calls (items registry)
  "Fuse `:batchable' calls in ITEMS sharing a merge-group into `plan-batch' nodes."
  (let ((groups (make-hash-table :test #'equal))
        (order '())
        (merged 0))
    (dolist (item items)
      (if (not (plan-call-p item))
          (push (cons :single item) order)
          (let* ((spec (find-op-spec (plan-call-op item) registry))
                 (has-dynamic-arg (loop for (_k v) on (plan-call-args item) by #'cddr
                                        thereis (plan-arg-ref-p v)))
                 (mkey (and (op-batchable-p spec)
                            (null (plan-call-handlers item))
                            (not has-dynamic-arg)
                            (funcall (op-spec-merge-key-fn spec)
                                     (plan-call-op item)
                                     (clone-plan-value (plan-call-args item))))))
            (if mkey
                (let ((bucket-key (cons (plan-call-op item) mkey)))
                  (unless (gethash bucket-key groups)
                    (push (cons :group bucket-key) order))
                  (push item (gethash bucket-key groups)))
                (push (cons :single item) order)))))
    (let ((out (loop for entry in (nreverse order)
                     collect (if (eq (car entry) :single)
                                 (cdr entry)
                                 (let* ((bkey (cdr entry))
                                        (members (nreverse (gethash bkey groups))))
                                   (if (> (length members) 1)
                                       (progn
                                         (incf merged (1- (length members)))
                                         (make-plan-batch (car bkey) (cdr bkey) members))
                                       (first members)))))))
      (values out merged))))

(defparameter *plan-max-recovery-depth* 8
  "Maximum nesting depth of `retry' / `fallback' recovery combinators.")

(defvar *plan-recovery-depth* 0
  "Current dynamic nesting depth of recovery combinators during compilation.")

(defun validate-recovery-item (item root registry strict-par saw-world)
  "Recursively compile-check `plan-retry' or `plan-fallback' ITEM and retain its schedule."
  (typecase item
    (plan-retry
     (let ((*plan-recovery-depth* (1+ *plan-recovery-depth*)))
       (when (> *plan-recovery-depth* *plan-max-recovery-depth*)
         (error 'plan-validation-error
                :reason (format nil "Recovery nesting depth exceeds maximum of ~D"
                                *plan-max-recovery-depth*)))
       (let* ((body (plan-retry-body item))
              (eff (infer-effect-row body :registry registry))
              (sub (compile-canonical-node body root registry strict-par eff saw-world)))
         (make-plan-retry (plan-retry-max-attempts item) body sub))))
    (plan-fallback
     (let ((*plan-recovery-depth* (1+ *plan-recovery-depth*)))
       (when (> *plan-recovery-depth* *plan-max-recovery-depth*)
         (error 'plan-validation-error
                :reason (format nil "Recovery nesting depth exceeds maximum of ~D"
                                *plan-max-recovery-depth*)))
       (let* ((prim (plan-fallback-primary item))
              (back (plan-fallback-backup item))
              (eff-p (infer-effect-row prim :registry registry))
              (eff-b (infer-effect-row back :registry registry))
              (sub-p (compile-canonical-node prim root registry strict-par eff-p saw-world))
              (sub-b (compile-canonical-node back root registry strict-par eff-b saw-world)))
         (make-plan-fallback prim back sub-p sub-b))))
    (plan-branch
     (let ((*plan-recovery-depth* (1+ *plan-recovery-depth*)))
       (when (> *plan-recovery-depth* *plan-max-recovery-depth*)
         (error 'plan-validation-error
                :reason (format nil "Control nesting depth exceeds maximum of ~D"
                                *plan-max-recovery-depth*)))
       (let* ((tb (plan-branch-then-branch item))
              (eb (plan-branch-else-branch item))
              (eff-t (infer-effect-row tb :registry registry))
              (eff-e (infer-effect-row eb :registry registry))
              (sub-t (compile-canonical-node tb root registry strict-par eff-t saw-world))
              (sub-e (compile-canonical-node eb root registry strict-par eff-e saw-world)))
         (make-plan-branch (plan-branch-id item)
                           (plan-branch-predicate item)
                           tb eb
                           (plan-branch-then-return item)
                           (plan-branch-else-return item)
                           sub-t sub-e
                           (plan-branch-out-type item)
                           (node-may-suspend-p item registry)))))
    (t item)))

(defun normalize-fs-digest-path (str root-prefix norm-root)
  "Relativize filesystem path STR against NORM-ROOT for root-independent digesting."
  (cond
    ((not (stringp str)) str)
    ((and norm-root (string= str norm-root)) ".")
    ((and root-prefix
          (> (length str) (length root-prefix))
          (string= str root-prefix :end1 (length root-prefix)))
     (subseq str (length root-prefix)))
    (t str)))

(defun canonical-call-args-for-digest (op args root-prefix norm-root registry)
  "Serialize ARGS of OP for canonical AST hashing, relativizing only FS path keys."
  (let* ((spec (find-op-spec op registry))
         (eff (and spec (op-spec-effect spec)))
         (fs-p (and eff (eq (effect-domain eff) :fs))))
    (loop for (k v) on args by #'cddr
          nconc (list k (cond
                          ((plan-arg-ref-p v) (plan-arg-ref-sexp v))
                          ((and fs-p (member k '(:path :dir) :test #'eq) (stringp v))
                           (normalize-fs-digest-path v root-prefix norm-root))
                          (t (wire-safe-value v nil)))))))

(defun canonical-handler-for-digest (h root-prefix norm-root)
  "Normalize handler frame H `(EFFECT STRATEGY CONFIG)' for AST digesting."
  (let ((eff (first h))
        (strat (second h))
        (cfg (third h)))
    (list eff strat
          (cond
            ((and (eq strat :overlay) (listp cfg))
             (sort (mapcar (lambda (entry)
                             (if (consp entry)
                                 (list (normalize-fs-digest-path (car entry) root-prefix norm-root)
                                       (if (consp (cdr entry)) (cadr entry) (cdr entry)))
                                 entry))
                           cfg)
                   #'string<
                   :key (lambda (e) (if (and (consp e) (stringp (car e))) (car e) ""))))
            (t cfg)))))

(defun canonical-node-to-digest-sexp (node root-prefix norm-root registry)
  "Serialize pre-scheduling canonical AST NODE into a deterministic S-expression."
  (etypecase node
    (plan-call
     (list :call (plan-call-op node)
           :effectful (and (plan-call-effectful node) t)
           :id (plan-call-id node)
           :args (canonical-call-args-for-digest
                  (plan-call-op node) (plan-call-args node)
                  root-prefix norm-root registry)
           :handlers (mapcar (lambda (h)
                               (canonical-handler-for-digest h root-prefix norm-root))
                             (plan-call-handlers node))))
    (plan-par
     (list :par (mapcar (lambda (c) (canonical-node-to-digest-sexp c root-prefix norm-root registry))
                        (plan-par-children node))))
    (plan-seq
     (list :seq (mapcar (lambda (c) (canonical-node-to-digest-sexp c root-prefix norm-root registry))
                        (plan-seq-children node))))
    (plan-retry
     (list :retry (plan-retry-max-attempts node)
           (canonical-node-to-digest-sexp (plan-retry-body node) root-prefix norm-root registry)))
    (plan-fallback
     (list :fallback
           (canonical-node-to-digest-sexp (plan-fallback-primary node) root-prefix norm-root registry)
           (canonical-node-to-digest-sexp (plan-fallback-backup node) root-prefix norm-root registry)))
    (plan-branch
     (list :branch (plan-branch-id node)
           :test (wire-safe-value (plan-branch-predicate node) nil)
           :then-return (plan-arg-ref-sexp (plan-branch-then-return node))
           :else-return (plan-arg-ref-sexp (plan-branch-else-return node))
           :out-type (plan-branch-out-type node)
           :then (canonical-node-to-digest-sexp (plan-branch-then-branch node) root-prefix norm-root registry)
           :else (canonical-node-to-digest-sexp (plan-branch-else-branch node) root-prefix norm-root registry)))
    (plan-splice
     (list :splice (plan-splice-id node)
           :plan (plan-arg-ref-sexp (plan-splice-source-ref node))
           :allow (copy-list (plan-splice-allowed-effects node))
           :imports (mapcar (lambda (imp)
                              (list :name (getf imp :name)
                                    :ref (plan-arg-ref-sexp (getf imp :ref))))
                            (plan-splice-imports node))
           :out-type (plan-splice-out-type node)))))

(defun compute-canonical-ast-digest (canon-node effect-row snap-root registry)
  "Compute root-independent SHA-256 hex digest directly from canonical AST CANON-NODE."
  (let* ((norm-root (and (stringp snap-root)
                         (plusp (length snap-root))
                         (string-right-trim "/" snap-root)))
         (root-prefix (and norm-root (plusp (length norm-root))
                           (concatenate 'string norm-root "/")))
         (basis (list :effect-row effect-row
                      :ast (canonical-node-to-digest-sexp canon-node root-prefix norm-root registry)))
         (text (let ((*print-case* :downcase)
                     (*print-pretty* nil)
                     (*print-readably* nil)
                     (*print-length* nil)
                     (*print-level* nil)
                     (*print-circle* nil)
                     (*package* (find-package :keyword)))
                 (prin1-to-string basis)))
         (octets (sb-ext:string-to-octets text :external-format :utf-8)))
    (lispm-kernel/merkle:sha256-tagged "plan-ast-v1" octets)))

(defun compile-canonical-node (canon root registry strict-par effect-row &optional initial-world canonical-digest)
  "Schedule canonicalized CANON into waves, apply CSE alias rewriting and batch fusion."
  (let* ((*plan-fs-id-cache* (or *plan-fs-id-cache* (make-hash-table :test #'equal)))
         (seq-edges (make-hash-table :test #'eq))
         (flat-items (collect-seq-items-and-edges canon seq-edges))
         (raw-waves (schedule-items flat-items seq-edges registry strict-par initial-world))
         (seen (make-hash-table :test #'equal))
         (alias-map (make-hash-table :test #'equal))
         (refs '())
         (final-waves '())
         (original-calls 0)
         (deduped 0)
         (merged 0)
         (wave-idx 0)
         (saw-world initial-world))
    (dolist (raw-wave raw-waves)
      (let ((wkind (car raw-wave))
            (wave-items (cdr raw-wave))
            (kept '())
            (wave-has-world nil))
        (dolist (raw-item wave-items)
          (let ((item (rewrite-item-aliases raw-item alias-map)))
            (if (not (plan-call-p item))
                (let* ((compiled-item (validate-recovery-item item root registry strict-par saw-world))
                       (leaves (item-leaf-calls compiled-item)))
                  (incf original-calls (max 1 (length leaves)))
                  ;; Conservatively invalidate CSE bindings for any mutating leaf inside wrapper.
                  (dolist (leaf leaves)
                    (let ((lspec (find-op-spec (plan-call-op leaf) registry)))
                      (when (call-fs-topology-barrier-p leaf lspec)
                        (setf wave-has-world t))
                      (invalidate-seen-for-call seen leaf lspec)))
                  (push compiled-item kept))
                (progn
                  (incf original-calls)
                  (let* ((spec (find-op-spec (plan-call-op item) registry))
                         (eff (op-spec-effect spec))
                         (ckey (plan-call-canonical-key item))
                         (fs-after-world (and saw-world (eq (effect-domain eff) :fs)))
                         (volatile-read
                           (and (eq eff :read-fs)
                                (not (find :read-fs (plan-call-handlers item) :key #'first :test #'eq))
                                (let ((res-path (resource-path-string (plan-call-resource item))))
                                  (or (null res-path)
                                      (volatile-pseudo-path-p res-path)
                                      (volatile-pseudo-path-p (getf (plan-call-args item) :path))))))
                         (staged-write
                           (find :stage-patch (plan-call-handlers item) :key #'second :test #'eq))
                         (can-cse (and (op-idempotent-p spec)
                                       (not fs-after-world)
                                       (not volatile-read)
                                       (not staged-write)))
                         (prior (and can-cse (gethash ckey seen))))
                    (if prior
                        (progn
                          (incf deduped)
                          (setf (gethash (plan-call-id item) alias-map) (plan-call-id (car prior)))
                          (push (make-plan-ref (plan-call-id item)
                                               (plan-call-id (car prior))
                                               ckey)
                                refs))
                        (progn
                          (when (call-fs-topology-barrier-p item spec)
                            (setf wave-has-world t))
                          (invalidate-seen-for-call seen item spec)
                          (when can-cse
                            (setf (gethash ckey seen) (cons item spec)))
                          (push item kept))))))))
        (when wave-has-world
          (setf saw-world t))
        (setf kept (nreverse kept))
        (when kept
          (multiple-value-bind (items wave-merged)
              (if (eq wkind :compute)
                  (coalesce-wave-calls kept registry)
                  (values kept 0))
            (incf merged wave-merged)
            (push (make-plan-wave wave-idx items wkind) final-waves)
            (incf wave-idx)))))
    (let ((waves (nreverse final-waves))
          (all-refs (nreverse refs))
          (fs-assumptions '()))
      (dolist (it flat-items)
        (dolist (leaf (item-leaf-calls it))
          (let* ((spec (find-op-spec (plan-call-op leaf) registry))
                 (eff (and spec (op-spec-effect spec)))
                 (res-fn (and spec (op-spec-resource-fn spec)))
                 (raw-res (or (plan-call-lexical-resource leaf)
                              (and res-fn
                                   (funcall res-fn
                                            (clone-plan-value (plan-call-args leaf))
                                            (clone-plan-value ".")))))
                 (raw-path (resource-path-string raw-res)))
            (when (and eff
                       (eq (effect-domain eff) :fs)
                       (stringp raw-path)
                       (not (find eff (plan-call-handlers leaf) :key #'first :test #'eq)))
              (let* ((cached-id (cached-file-dev-inode raw-path))
                     (dev-ino (and (consp cached-id) cached-id))
                     (parent-res (resolve-parent-lexical-resource raw-res))
                     (sdeps (collect-symlink-traversal-deps raw-path))
                     (anc-id (nearest-existing-ancestor-identity raw-path))
                     (anc-set (existing-ancestor-dev-inodes raw-path))
                     (resolved-res (plan-call-resource leaf))
                     (resolved-path (resource-path-string resolved-res))
                     (res-anc-id (and (stringp resolved-path)
                                      (nearest-existing-ancestor-identity resolved-path)))
                     (res-anc-set (and (stringp resolved-path)
                                       (existing-ancestor-dev-inodes resolved-path))))
                (push (list raw-path raw-res resolved-res dev-ino parent-res sdeps
                            anc-id anc-set res-anc-id res-anc-set)
                      fs-assumptions))))))
      (make-compiled-plan
       waves
       all-refs
       (list :original-calls original-calls
             :deduped deduped
             :merged merged
             :waves (length waves))
       root
       effect-row
       (snapshot-op-registry registry)
       (and strict-par t)
       (nreverse fs-assumptions)
       canonical-digest))))

(declaim (ftype (function (t &key (:root string) (:registry hash-table) (:strict-par boolean))
                          compiled-plan)
                compile-plan))

(defun compile-plan (sexp &key (root ".") (registry *default-op-registry*) (strict-par nil))
  "Compile surface SEXP into a typed, effect-checked, deduplicated, wave-scheduled `compiled-plan'."
  (unless (and (stringp root) (plusp (length root)))
    (error 'plan-validation-error
           :reason (format nil "Plan :root must be a non-empty string, got ~A"
                           (format-diagnostic-value root))))
  (when (> (length root) 4096)
    (error 'plan-validation-error
           :reason (format nil "Plan :root exceeds 4096 characters (got ~D)" (length root))))
  (let* ((*plan-fs-id-cache* (or *plan-fs-id-cache* (make-hash-table :test #'equal)))
         (*compile-overlay-key-bytes* (list 0))
         (*plan-clone-budget-nodes* (or *plan-clone-budget-nodes* (list *plan-max-clone-nodes*)))
         (*plan-clone-budget-bytes* (or *plan-clone-budget-bytes* (list *plan-max-clone-bytes*)))
         (snap-root (copy-seq (expand-home-plan-path root)))
         (ast (parse-plan sexp))
         (checked (type-check-plan ast :registry registry))
         (effect-row (infer-effect-row checked :registry registry))
         (canon (canonicalize-plan checked :root snap-root :registry registry))
         (canon-digest (compute-canonical-ast-digest canon effect-row snap-root registry)))
    (compile-canonical-node canon snap-root registry strict-par effect-row nil canon-digest)))

;;;; S-expression serialization (wire-safe for Emacs)

(declaim (ftype (function (compiled-plan t) list) compiled-plan-to-sexp-with-charge))

(defun plan-item-to-sexp (item &optional charge-fn)
  "Serialize executable wave ITEM to a wire-safe plist with isolated copies of mutable data."
  (etypecase item
    (plan-call
     (let ((id (plan-call-id item))
           (op (plan-call-op item))
           (handlers (plan-call-handlers item)))
       (when charge-fn
         (funcall charge-fn (+ 48
                               (length (symbol-name op))
                               (wire-string-byte-length id)
                               (* 24 (length handlers)))))
       (append
        (list :kind (if (plan-call-effectful item) :perform :call)
              :id (copy-seq id)
              :op op
              :args (wire-safe-args (plan-call-args item) charge-fn)
              :resource (wire-safe-value (plan-call-resource item) charge-fn))
        (when handlers
          (list :handlers (mapcar (lambda (h) (list (first h) (second h))) handlers))))))
    (plan-batch
     (when charge-fn (funcall charge-fn 32))
     (list :kind :batch
           :op (plan-batch-op item)
           :merge-group (wire-safe-value (plan-batch-merge-group item) charge-fn)
           :members (mapcar (lambda (m) (plan-item-to-sexp m charge-fn))
                            (plan-batch-members item))))
    (plan-retry
     (when charge-fn (funcall charge-fn 24))
     (list :kind :retry
           :max (plan-retry-max-attempts item)
           :body (if (plan-retry-compiled-body item)
                     (compiled-plan-to-sexp-with-charge (plan-retry-compiled-body item) charge-fn)
                     (plan-item-to-sexp (plan-retry-body item) charge-fn))))
    (plan-fallback
     (when charge-fn (funcall charge-fn 24))
     (list :kind :fallback
           :primary (if (plan-fallback-compiled-primary item)
                        (compiled-plan-to-sexp-with-charge (plan-fallback-compiled-primary item) charge-fn)
                        (plan-item-to-sexp (plan-fallback-primary item) charge-fn))
           :backup (if (plan-fallback-compiled-backup item)
                       (compiled-plan-to-sexp-with-charge (plan-fallback-compiled-backup item) charge-fn)
                       (plan-item-to-sexp (plan-fallback-backup item) charge-fn))))
    (plan-branch
     (when charge-fn (funcall charge-fn 48))
     (list :kind :branch
           :id (copy-seq (plan-branch-id item))
           :test (wire-safe-value (plan-branch-predicate item) charge-fn)
           :then-return (plan-arg-ref-sexp (plan-branch-then-return item))
           :else-return (plan-arg-ref-sexp (plan-branch-else-return item))
           :out-type (plan-branch-out-type item)
           :then (if (plan-branch-compiled-then item)
                     (compiled-plan-to-sexp-with-charge (plan-branch-compiled-then item) charge-fn)
                     (plan-item-to-sexp (plan-branch-then-branch item) charge-fn))
           :else (if (plan-branch-compiled-else item)
                     (compiled-plan-to-sexp-with-charge (plan-branch-compiled-else item) charge-fn)
                     (plan-item-to-sexp (plan-branch-else-branch item) charge-fn))))
    (plan-splice
     (when charge-fn (funcall charge-fn 48))
     (list :kind :splice
           :id (copy-seq (plan-splice-id item))
           :plan (plan-arg-ref-sexp (plan-splice-source-ref item))
           :allow (copy-list (plan-splice-allowed-effects item))
           :imports (mapcar (lambda (imp)
                              (list :name (copy-seq (getf imp :name))
                                    :ref (plan-arg-ref-sexp (getf imp :ref))))
                            (plan-splice-imports item))
           :out-type (plan-splice-out-type item)))
    (plan-par
     (when charge-fn (funcall charge-fn 16))
     (list :kind :par
           :children (mapcar (lambda (c) (plan-item-to-sexp c charge-fn))
                             (plan-par-children item))))
    (plan-seq
     (when charge-fn (funcall charge-fn 16))
     (list :kind :seq
           :children (mapcar (lambda (c) (plan-item-to-sexp c charge-fn))
                             (plan-seq-children item))))))

(defun compiled-plan-to-sexp-with-charge (plan charge)
  "Serialize COMPILED-PLAN using optional incremental byte accumulator CHARGE."
  (when charge
    (funcall charge (+ 64
                       (wire-string-byte-length (compiled-plan-root plan))
                       (* 16 (length (compiled-plan-effect-row plan)))
                       (* 16 (length (compiled-plan-stats plan))))))
  (list :root (copy-seq (compiled-plan-root plan))
        :effect-row (copy-list (compiled-plan-effect-row plan))
        :stats (copy-list (compiled-plan-stats plan))
        :refs (mapcar (lambda (r)
                        (let ((id (plan-ref-id r))
                              (tid (plan-ref-target-id r)))
                          (when charge
                            (funcall charge (+ 24
                                               (wire-string-byte-length id)
                                               (wire-string-byte-length tid))))
                          (list :id (copy-seq id)
                                :target-id (copy-seq tid))))
                      (compiled-plan-refs plan))
        :waves (mapcar (lambda (w)
                         (when charge (funcall charge 24))
                         (list :index (plan-wave-index w)
                               :kind (plan-wave-kind w)
                               :items (mapcar (lambda (it) (plan-item-to-sexp it charge))
                                              (plan-wave-items w))))
                       (compiled-plan-waves plan))))

(defun compiled-plan-to-sexp (plan &key max-bytes)
  "Serialize COMPILED-PLAN to an isolated plain plist readable by Emacs, enforcing MAX-BYTES incrementally."
  (let* ((acc 0)
         (charge (when max-bytes
                   (lambda (n)
                     (incf acc n)
                     (when (> acc max-bytes)
                       (error 'plan-budget-error
                              :reason (format nil "Compiled plan response exceeds ~D-byte wire budget"
                                              max-bytes)))))))
    (let* ((base (compiled-plan-to-sexp-with-charge plan charge))
           (digest (compiled-plan-canonical-digest plan))
           (payload (if digest
                        (list* :canonical-digest (copy-seq digest) base)
                        base)))
      (when (and charge digest) (funcall charge (+ 24 (length digest))))
      (when (and max-bytes (> (estimate-datum-bytes payload max-bytes) max-bytes))
        (error 'plan-budget-error
               :reason (format nil "Compiled plan response exceeds ~D-byte wire budget" max-bytes)))
      payload)))
