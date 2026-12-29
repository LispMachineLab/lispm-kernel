;;;; indexing.lisp --- Predicate indexing, Tarjan SCCs, and solver state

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

;;; Multi-argument clause indexing, Tarjan strongly connected component
;;; analysis for stratified SLG tabling, and mutable solver budget/trace state.

(in-package #:lispm-kernel/prolog)

;;;; Compiled program with multi-argument indexing

(defstruct (pred-index (:constructor make-pred-index ()) (:copier nil))
  "Multi-argument indexed clauses for one predicate FUNCTOR/ARITY."
  (all-clauses nil :type list)
  (arg-indexes nil :type (or null simple-vector)))

(defstruct (pprogram (:constructor %make-pprogram (predicates tabled scc-ids)) (:copier nil))
  "Compiled Prolog program ready for resolution."
  (predicates (make-hash-table :test #'equal) :type hash-table :read-only t)
  (tabled (make-hash-table :test #'equal) :type hash-table :read-only t)
  (scc-ids (make-hash-table :test #'equal) :type hash-table :read-only t))

(declaim (ftype (function (list &key (:tabled list) (:auto-table t)) pprogram) compile-program))

(defun term-index-key (term)
  "Return hash index key for dereferenced TERM, or NIL when variable."
  (let ((d (deref term)))
    (cond
      ((stringp d) (cons :atom d))
      ((integerp d) (cons :int d))
      ((pnil-p d) :pnil)
      ((pcompound-p d) (cons :functor (cons (pcompound-functor d) (pcompound-arity d))))
      (t nil))))

(defun merge-numbered-clauses (a b)
  "Merge two ascending `(INDEX . CLAUSE)' lists into a list of `pclause's in source order."
  (cond
    ((null a) (mapcar #'cdr b))
    ((null b) (mapcar #'cdr a))
    (t
     (let ((out '())
           (pa a)
           (pb b))
       (loop while (and pa pb) do
         (if (< (caar pa) (caar pb))
             (progn (push (cdar pa) out) (setf pa (cdr pa)))
             (progn (push (cdar pb) out) (setf pb (cdr pb)))))
       (loop while pa do (push (cdar pa) out) (setf pa (cdr pa)))
       (loop while pb do (push (cdar pb) out) (setf pb (cdr pb)))
       (nreverse out)))))

(defun build-arg-position-index (numbered arg-pos)
  "Build `(BUCKETS . (VAR-LEN . VAR-PAIRS))' hash index for argument position ARG-POS.
Concrete buckets and variable-headed clauses are stored separately (O(N) space)
and merged in source order at lookup time."
  (let ((var-pairs '())
        (key-map (make-hash-table :test #'equal))
        (buckets (make-hash-table :test #'equal)))
    (dolist (pair numbered)
      (let* ((head (pclause-head (cdr pair)))
             (k (when (and (pcompound-p head) (< arg-pos (pcompound-arity head)))
                  (term-index-key (svref (pcompound-args head) arg-pos)))))
        (if k
            (push pair (gethash k key-map))
            (push pair var-pairs))))
    (let ((rev-vars (nreverse var-pairs)))
      (maphash (lambda (k pairs)
                 (let ((ordered (nreverse pairs)))
                   (setf (gethash k buckets) (cons (length ordered) ordered))))
               key-map)
      (cons buckets (cons (length rev-vars) rev-vars)))))

(defun goal-has-dynamic-call-p (goal)
  "Return true when GOAL contains a variable meta-call inside control constructs."
  (let ((d (deref goal)))
    (cond
      ((pvar-p d) t)
      ((pcompound-p d)
       (let ((f (pcompound-functor d))
             (n (pcompound-arity d))
             (args (pcompound-args d)))
         (cond
           ((and (= n 2) (or (string= f ",") (string= f ";") (string= f "->")))
            (or (goal-has-dynamic-call-p (svref args 0))
                (goal-has-dynamic-call-p (svref args 1))))
           ((and (= n 1) (string= f "\\+"))
            (goal-has-dynamic-call-p (svref args 0)))
           ((and (= n 3) (string= f "findall"))
            (goal-has-dynamic-call-p (svref args 1)))
           (t nil))))
      (t nil))))

(defun goal-has-cut-p (goal)
  "Return true when GOAL contains a top-level cut `!' (DAG-safe and cancellation-aware)."
  (let ((stack (list goal))
        (visited (make-hash-table :test #'eq))
        (steps 0))
    (loop while stack do
      (when (zerop (logand (incf steps) 255))
        (checkpoint))
      (let ((d (deref (pop stack))))
        (cond
          ((and (stringp d) (string= d "!"))
           (return-from goal-has-cut-p t))
          ((and (pcompound-p d) (not (gethash d visited)))
           (setf (gethash d visited) t)
           (let ((f (pcompound-functor d))
                 (n (pcompound-arity d))
                 (args (pcompound-args d)))
             (when (and (= n 2)
                        (or (string= f ",") (string= f ";") (string= f "->")))
               (push (svref args 1) stack)
               (push (svref args 0) stack)))))))
    nil))

(defun clause-has-cut-p (clause)
  "Return true when CLAUSE body contains a clause-level cut `!' (cached on CLAUSE)."
  (let ((cached (pclause-has-cut-p clause)))
    (if (eq cached :unknown)
        (setf (pclause-has-cut-p clause)
              (and (some #'goal-has-cut-p (pclause-body clause)) t))
        cached)))

(defun build-predicate-call-graph (clauses)
  "Build `(VALUES NODES EDGES)' call graph for CLAUSES.
Predicates with dynamic variable meta-calls conservatively connect to all predicates."
  (let ((edges (make-hash-table :test #'equal))
        (nodes (make-hash-table :test #'equal))
        (dynamic-callers '())
        (steps 0))
    (dolist (cl clauses)
      (when (zerop (logand (incf steps) 255))
        (checkpoint))
      (let ((hk (term-pred-key (pclause-head cl))))
        (when hk
          (setf (gethash hk nodes) t)
          (dolist (g (pclause-body cl))
            (when (goal-has-dynamic-call-p g)
              (pushnew hk dynamic-callers :test #'equal))
            (dolist (ck (collect-goal-calls g nil))
              (setf (gethash ck nodes) t)
              (pushnew ck (gethash hk edges) :test #'equal))))))
    (when dynamic-callers
      (let ((all-nodes '()))
        (maphash (lambda (k _) (declare (ignore _)) (push k all-nodes)) nodes)
        (dolist (dc dynamic-callers)
          (setf (gethash dc edges) all-nodes))))
    (values nodes edges)))

(defun compute-predicate-sccs (clauses)
  "Compute Tarjan SCC IDs and recursive predicates for all predicates in CLAUSES.
Return `(VALUES SCC-IDS RECURSIVE-PREDS)'."
  (multiple-value-bind (nodes edges) (build-predicate-call-graph clauses)
    (let ((index 0)
          (scc-counter 0)
          (indices (make-hash-table :test #'equal))
          (lowlink (make-hash-table :test #'equal))
          (on-stack (make-hash-table :test #'equal))
          (stack '())
          (scc-ids (make-hash-table :test #'equal))
          (recursive '())
          (call-stack '())
          (steps 0))
      (maphash (lambda (start _)
                 (declare (ignore _))
                 (unless (gethash start indices)
                   (setf (gethash start indices) index
                         (gethash start lowlink) index)
                   (incf index)
                   (push start stack)
                   (setf (gethash start on-stack) t)
                   (push (cons start (gethash start edges)) call-stack)
                   (loop while call-stack do
                     (when (zerop (logand (incf steps) 255))
                       (checkpoint))
                     (let* ((frame (first call-stack))
                            (v (car frame))
                            (rem (cdr frame)))
                       (if rem
                           (let ((w (car rem)))
                             (setf (cdr frame) (cdr rem))
                             (cond
                               ((null (gethash w indices))
                                (setf (gethash w indices) index
                                      (gethash w lowlink) index)
                                (incf index)
                                (push w stack)
                                (setf (gethash w on-stack) t)
                                (push (cons w (gethash w edges)) call-stack))
                               ((gethash w on-stack)
                                (setf (gethash v lowlink)
                                      (min (gethash v lowlink) (gethash w indices))))))
                           (progn
                             (pop call-stack)
                             (when (= (gethash v lowlink) (gethash v indices))
                               (let ((id (incf scc-counter))
                                     (members '()))
                                 (loop
                                   (let ((w (pop stack)))
                                     (setf (gethash w on-stack) nil
                                           (gethash w scc-ids) id)
                                     (push w members)
                                     (when (equal w v) (return))))
                                 (cond
                                   ((cdr members)
                                    (dolist (m members) (push m recursive)))
                                   ((member v (gethash v edges) :test #'equal)
                                    (push v recursive)))))
                             (when call-stack
                               (let ((parent (car (first call-stack))))
                                 (setf (gethash parent lowlink)
                                       (min (gethash parent lowlink)
                                            (gethash v lowlink)))))))))))
               nodes)
      (values scc-ids recursive))))

(defun detect-recursive-predicates (clauses)
  "Return list of predicate keys that participate in a call cycle in CLAUSES.
Derived in linear time from `compute-predicate-sccs'."
  (nth-value 1 (compute-predicate-sccs clauses)))

(defun finalize-pred-index (idx arity)
  "Build multi-argument hash buckets (args 0..min(ARITY,3)-1) for IDX preserving clause order."
  (let ((clauses (nreverse (pred-index-all-clauses idx))))
    (setf (pred-index-all-clauses idx) clauses)
    (when (and (>= (length clauses) 4) (plusp arity))
      (let* ((n-idx (min arity 3))
             (numbered (loop for cl in clauses for i from 0 collect (cons i cl)))
             (vec (make-array n-idx)))
        (dotimes (pos n-idx)
          (setf (svref vec pos) (build-arg-position-index numbered pos)))
        (setf (pred-index-arg-indexes idx) vec))))
  idx)

(defun compile-program (clauses &key tabled auto-table)
  "Compile CLAUSES into an indexed `pprogram'.
TABLED is a list of `(FUNCTOR ARITY)' or `(FUNCTOR . ARITY)' specs.
When AUTO-TABLE is non-nil, automatically table all recursive predicates."
  (let ((preds (make-hash-table :test #'equal))
        (tset (make-hash-table :test #'equal)))
    (dolist (cl clauses)
      (let ((k (term-pred-key (pclause-head cl))))
        (when k
          (let ((idx (or (gethash k preds)
                         (setf (gethash k preds) (make-pred-index)))))
            (push cl (pred-index-all-clauses idx))))))
    (maphash (lambda (k idx)
               (finalize-pred-index idx (cdr k)))
             preds)
    (dolist (spec tabled)
      (cond
        ((and (consp spec) (stringp (car spec)) (integerp (cdr spec)))
         (setf (gethash spec tset) t))
        ((and (consp spec) (stringp (first spec)) (integerp (second spec)))
         (setf (gethash (cons (first spec) (second spec)) tset) t))))
    (multiple-value-bind (sccs recursive) (compute-predicate-sccs clauses)
      (when auto-table
        (dolist (k recursive)
          (setf (gethash k tset) t)))
      (%make-pprogram preds tset sccs))))

(defun lookup-clauses (program goal &optional pred-key)
  "Return most selective candidate clause list in PROGRAM for dereferenced GOAL."
  (let* ((k (or pred-key (term-pred-key goal)))
         (idx (and k (gethash k (pprogram-predicates program)))))
    (unless idx (return-from lookup-clauses nil))
    (let ((arg-indexes (pred-index-arg-indexes idx)))
      (unless (and arg-indexes (pcompound-p goal))
        (return-from lookup-clauses (pred-index-all-clauses idx)))
      (let ((args (pcompound-args goal))
            (best-len most-positive-fixnum)
            (best-concrete nil)
            (best-vars nil)
            (found-any nil))
        (dotimes (pos (length arg-indexes))
          (let ((arg-key (term-index-key (svref args pos))))
            (when arg-key
              (let* ((pos-idx (svref arg-indexes pos))
                     (concrete (gethash arg-key (car pos-idx)))
                     (vars (cdr pos-idx))
                     (len (+ (if concrete (car concrete) 0) (car vars))))
                (when (zerop len)
                  (return-from lookup-clauses nil))
                (when (< len best-len)
                  (setf best-len len
                        best-concrete (and concrete (cdr concrete))
                        best-vars (cdr vars)
                        found-any t))))))
        (if found-any
            (merge-numbered-clauses best-concrete best-vars)
            (pred-index-all-clauses idx))))))

;;;; Solver state, choice points, tabling structures, and proof traces

(defparameter *default-max-steps* 100000)
(defparameter *default-max-depth* 256)
(defparameter *default-max-solutions* 1000)
(defparameter *max-findall-items* 4096)
(defparameter *max-findall-nodes* 32768)
(defparameter *max-native-recursion-depth* 128)
(defparameter *checkpoint-interval* 128)
(defparameter *max-failure-frontier* 16)
(defparameter *max-trace-tree-depth* 20)

(defstruct (gitem (:constructor make-gitem (term depth cut-bar trace-parent)) (:copier nil))
  "One goal on the active resolution queue."
  (term nil :read-only t)
  (depth 0 :type fixnum :read-only t)
  (cut-bar 0 :type fixnum :read-only t)
  (trace-parent 0 :type fixnum :read-only t))

(defstruct (cp (:constructor make-cp (goals trail-mark proof-log kind payload &optional (branch-depth 0))) (:copier nil))
  "Explicit heap-allocated choice point."
  (goals nil :type list :read-only t)
  (trail-mark 0 :type fixnum :read-only t)
  (proof-log nil :type list :read-only t)
  (kind :clauses :type keyword :read-only t)
  (payload nil :read-only t)
  (branch-depth 0 :type fixnum :read-only t))

(defstruct (table-entry (:constructor make-table-entry (vkey goal-template clauses depth)) (:copier nil))
  "Memoized answer set for one tabled call variant."
  (vkey nil :read-only t)
  (goal-template nil :read-only t)
  (clauses nil :type list :read-only t)
  (depth 0 :type fixnum)
  (max-rel-depth 0 :type fixnum)
  (answers-map (make-hash-table :test #'equal) :type hash-table)
  (answer-list nil :type list)
  (in-progress-p t :type boolean)
  (depth-limited-p nil :type boolean)
  (cut-committed-p nil :type boolean)
  (complete-p nil :type boolean))

(defun max-term-var-id (term &optional seen)
  "Return the largest `pvar-id' occurring in TERM, or -1 if none (DAG-aware, stack-safe)."
  (let ((stack (list term))
        (m -1)
        (steps 0))
    (loop while stack do
      (incf steps)
      (when (zerop (logand steps 255))
        (checkpoint))
      (when (> steps *max-structural-steps*)
        (signal-prolog-error "Variable-ID scan exceeded structural step budget (~D)"
                             *max-structural-steps*))
      (let ((d (deref (pop stack))))
        (cond
          ((pvar-p d)
           (when (> (pvar-id d) m) (setf m (pvar-id d))))
          ((pcompound-p d)
           (when (and (> steps 32) (null seen))
             (setf seen (make-hash-table :test #'eq)))
           (unless (and seen (gethash d seen))
             (when seen (setf (gethash d seen) t))
             (let ((args (pcompound-args d)))
               (loop for i from (1- (pcompound-arity d)) downto 0 do
                 (push (svref args i) stack))))))))
    m))

(defun max-goals-var-id (goals)
  "Return the largest `pvar-id' occurring across GOALS, or -1 (DAG-aware)."
  (let ((m -1)
        (seen (when (cdr goals) (make-hash-table :test #'eq))))
    (dolist (g goals m)
      (let ((v (max-term-var-id g seen)))
        (when (> v m) (setf m v))))))

(defstruct (solver (:constructor %make-solver (program max-steps max-depth max-solutions trace-p &optional (init-var-id 0))) (:copier nil))
  "Shared mutable budget, trail, tabling context, and trace accumulator for one query."
  (program nil :type pprogram :read-only t)
  (trail (make-ptrail) :type ptrail :read-only t)
  (counter (make-array 1 :element-type 'fixnum :initial-element init-var-id) :read-only t)
  (steps 0 :type fixnum)
  (checkpoint-interval (max 1 *checkpoint-interval*) :type fixnum :read-only t)
  (next-checkpoint (max 1 *checkpoint-interval*) :type fixnum)
  (copy-scratch (make-hash-table :test #'eq) :type hash-table :read-only t)
  (max-steps *default-max-steps* :type fixnum :read-only t)
  (max-depth *default-max-depth* :type fixnum :read-only t)
  (max-depth-seen 0 :type fixnum)
  (current-branch-depth 0 :type fixnum)
  (depth-limit-hit nil :type boolean)
  (max-solutions *default-max-solutions* :type fixnum :read-only t)
  (solutions-found 0 :type fixnum)
  (budget-exceeded nil :type (or null keyword))
  (trace-p nil :type boolean :read-only t)
  (trace-id 0 :type fixnum)
  (call-table (make-hash-table :test #'equal) :type hash-table :read-only t)
  (active-scc-id nil)
  (active-scc-entries nil :type list)
  (in-progress-table-used nil :type boolean)
  (table-depth-lowered nil :type boolean)
  (scc-cut-clause-seen nil :type boolean)
  (native-depth 0 :type fixnum)
  (max-fail-depth -1 :type fixnum)
  (failed-goals nil :type list))

(defun record-failure (st term depth reason)
  "Track deepest failure frontier goals for `prolog-explain'."
  (when (solver-trace-p st)
    (cond
      ((> depth (solver-max-fail-depth st))
       (setf (solver-max-fail-depth st) depth
             (solver-failed-goals st)
             (list (list :goal (term-to-string term) :depth depth :reason reason))))
      ((and (= depth (solver-max-fail-depth st))
            (< (length (solver-failed-goals st)) *max-failure-frontier*))
       (let ((gstr (term-to-string term)))
         (unless (find gstr (solver-failed-goals st) :key (lambda (x) (getf x :goal)) :test #'string=)
           (push (list :goal gstr :depth depth :reason reason) (solver-failed-goals st))))))))

(defun charge-steps! (st count)
  "Charge COUNT solver steps, checking cancellation when `solver-next-checkpoint' is crossed.
Return true if within `:max-steps', nil if exceeded."
  (declare (type fixnum count))
  (let ((new (+ (solver-steps st) count)))
    (declare (type fixnum new))
    (setf (solver-steps st) new)
    (when (>= new (solver-next-checkpoint st))
      (let ((iv (solver-checkpoint-interval st)))
        (declare (type fixnum iv))
        (setf (solver-next-checkpoint st)
              (+ new (- iv (rem new iv)))))
      (checkpoint))
    (if (> new (solver-max-steps st))
        (progn
          (setf (solver-budget-exceeded st) :max-steps)
          nil)
        t)))

(defun step-budget! (st)
  "Increment step count, check cooperative cancellation, and enforce `:max-steps'."
  (charge-steps! st 1))

(defun build-derivation-tree (proof-log)
  "Reconstruct a wire-safe nested derivation tree from persistent PROOF-LOG."
  (let ((entries (reverse proof-log))
        (children-map (make-hash-table :test #'eql))
        (roots '()))
    (dolist (entry entries)
      (destructuring-bind (id parent goal-str clause-str) entry
        (let ((node (list :id id :goal goal-str :clause clause-str)))
          (if (zerop parent)
              (push node roots)
              (push node (gethash parent children-map))))))
    (labels ((materialize (node depth)
               (if (>= depth *max-trace-tree-depth*)
                   (list :goal (getf node :goal) :clause (getf node :clause) :truncated t)
                   (let* ((kids (nreverse (copy-list (gethash (getf node :id) children-map))))
                          (rendered (mapcar (lambda (k) (materialize k (1+ depth))) kids)))
                     (if rendered
                         (list :goal (getf node :goal)
                               :clause (getf node :clause)
                               :children rendered)
                         (list :goal (getf node :goal)
                               :clause (getf node :clause)))))))
      (let ((trees (mapcar (lambda (r) (materialize r 0)) (nreverse roots))))
        (if (= (length trees) 1)
            (first trees)
            (list :goal "query" :children trees))))))
