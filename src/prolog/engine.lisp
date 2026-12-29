;;;; engine.lisp --- Bounded SLD resolution engine with tabling and proof traces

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

;;; Explicit-stack SLD resolution engine with first-argument indexing,
;;; lightweight variant-based SLG fixpoint tabling, hard step/depth/solution
;;; budgets, cooperative `checkpoint' cancellation, and derivation / failure
;;; frontier tracing.

(in-package #:lispm-kernel/prolog)

;;;; Compiled program with first-argument indexing

(defstruct (pred-index (:constructor make-pred-index ()) (:copier nil))
  "Multi-argument indexed clauses for one predicate FUNCTOR/ARITY."
  (all-clauses nil :type list)
  (arg-indexes nil :type (or null simple-vector)))

(defstruct (pprogram (:constructor %make-pprogram (predicates tabled scc-ids)) (:copier nil))
  "Compiled Prolog program ready for resolution."
  (predicates (make-hash-table :test #'equal) :type hash-table :read-only t)
  (tabled (make-hash-table :test #'equal) :type hash-table :read-only t)
  (scc-ids (make-hash-table :test #'equal) :type hash-table :read-only t))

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
  "Return true when CLAUSE body contains a clause-level cut `!'."
  (some #'goal-has-cut-p (pclause-body clause)))

(defun compute-predicate-sccs (clauses)
  "Compute Tarjan SCC IDs and recursive predicates for all predicates in CLAUSES.
Predicates with dynamic variable meta-calls conservatively connect to all defined predicates.
Return `(VALUES SCC-IDS RECURSIVE-PREDS)' where SCC-IDS maps `(FUNCTOR . ARITY)' -> integer
and RECURSIVE-PREDS is a list of predicate keys participating in a call cycle."
  (let ((edges (make-hash-table :test #'equal))
        (nodes (make-hash-table :test #'equal))
        (dynamic-callers '())
        (index 0)
        (scc-counter 0)
        (indices (make-hash-table :test #'equal))
        (lowlink (make-hash-table :test #'equal))
        (on-stack (make-hash-table :test #'equal))
        (stack '())
        (scc-ids (make-hash-table :test #'equal))
        (recursive '())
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
    ;; Sound over-approximation for variable meta-calls: connect caller to all predicates.
    (when dynamic-callers
      (let ((all-nodes '()))
        (maphash (lambda (k _) (declare (ignore _)) (push k all-nodes)) nodes)
        (dolist (dc dynamic-callers)
          (setf (gethash dc edges) all-nodes))))
    (let ((call-stack '()))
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
                                    (dolist (m members)
                                      (push m recursive)))
                                   ((member v (gethash v edges) :test #'equal)
                                    (push v recursive)))))
                             (when call-stack
                               (let ((parent (car (first call-stack))))
                                 (setf (gethash parent lowlink)
                                       (min (gethash parent lowlink) (gethash v lowlink)))))))))))
               nodes))
    (values scc-ids recursive)))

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

(defun lookup-clauses (program goal)
  "Return most selective candidate clause list in PROGRAM for dereferenced GOAL."
  (let* ((k (term-pred-key goal))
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

;;;; Solver state, choice points, tabling, and proof traces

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

(defun max-term-var-id (term)
  "Return the largest `pvar-id' occurring in TERM, or -1 if none (iterative, stack-safe)."
  (let ((stack (list term))
        (m -1))
    (loop while stack do
      (let ((d (deref (pop stack))))
        (cond
          ((pvar-p d)
           (when (> (pvar-id d) m) (setf m (pvar-id d))))
          ((pcompound-p d)
           (let ((args (pcompound-args d)))
             (loop for i from (1- (pcompound-arity d)) downto 0 do
               (push (svref args i) stack)))))))
    m))

(defun max-goals-var-id (goals)
  "Return the largest `pvar-id' occurring across GOALS, or -1."
  (let ((m -1))
    (dolist (g goals m)
      (let ((v (max-term-var-id g)))
        (when (> v m) (setf m v))))))

(defstruct (solver (:constructor %make-solver (program max-steps max-depth max-solutions trace-p &optional (init-var-id 0))) (:copier nil))
  "Shared mutable budget, trail, tabling context, and trace accumulator for one query."
  (program nil :type pprogram :read-only t)
  (trail (make-ptrail) :type ptrail :read-only t)
  (counter (make-array 1 :element-type 'fixnum :initial-element init-var-id) :read-only t)
  (steps 0 :type fixnum)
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

(defun step-budget! (st)
  "Increment step count, check cooperative cancellation, and enforce `:max-steps'."
  (let ((n (incf (solver-steps st))))
    (when (zerop (logand n (1- *checkpoint-interval*)))
      (checkpoint))
    (when (> n (solver-max-steps st))
      (setf (solver-budget-exceeded st) :max-steps)
      (return-from step-budget! nil)))
  t)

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

;;;; Arithmetic & string built-ins

(defparameter *max-arith-nodes* 4096
  "Maximum expression nodes evaluated per `eval-arith' call.")
(defparameter *max-arith-bits* 4096
  "Maximum integer bit length allowed during `eval-arith' to prevent bignum DoS.")

(defun eval-arith (term)
  "Evaluate integer arithmetic expression TERM under node/bit budgets (DAG-memoized).
Return (VALUES INT OK-P)."
  (let ((memo (make-hash-table :test #'eq))
        (nodes 0))
    (labels ((check-int (v)
               (if (> (integer-length v) *max-arith-bits*)
                   (signal-prolog-error "Arithmetic integer exceeds ~D-bit limit" *max-arith-bits*)
                   (values v t nil)))
             (ev (x depth)
               (when (> depth 256)
                 (signal-prolog-error "Arithmetic expression nesting exceeds limit"))
               (incf nodes)
               (when (zerop (logand nodes 255))
                 (checkpoint))
               (when (> nodes *max-arith-nodes*)
                 (signal-prolog-error "Arithmetic evaluation exceeds node budget (~D)" *max-arith-nodes*))
               (let ((d (deref x)))
                 (cond
                   ((integerp d) (check-int d))
                   ((pvar-p d) (values 0 nil :instantiation-error))
                   ((pcompound-p d)
                    (multiple-value-bind (cached found) (gethash d memo)
                      (when found
                        (return-from ev (values (first cached) (second cached) (third cached)))))
                    (let ((f (pcompound-functor d))
                          (n (pcompound-arity d))
                          (args (pcompound-args d)))
                      (multiple-value-bind (val ok err)
                          (cond
                            ((= n 1)
                             (multiple-value-bind (v ok1 err1) (ev (svref args 0) (1+ depth))
                               (if (not ok1)
                                   (values 0 nil err1)
                                   (cond
                                     ((string= f "-") (check-int (- v)))
                                     ((string= f "abs") (check-int (abs v)))
                                     (t (values 0 nil :arithmetic-error))))))
                            ((= n 2)
                             (multiple-value-bind (a ok1 err1) (ev (svref args 0) (1+ depth))
                               (if (not ok1)
                                   (values 0 nil err1)
                                   (multiple-value-bind (b ok2 err2) (ev (svref args 1) (1+ depth))
                                     (if (not ok2)
                                         (values 0 nil err2)
                                         (cond
                                           ((string= f "+") (check-int (+ a b)))
                                           ((string= f "-") (check-int (- a b)))
                                           ((string= f "*") (check-int (* a b)))
                                           ((and (string= f "//") (not (zerop b)))
                                            (check-int (truncate a b)))
                                           ((and (string= f "/") (not (zerop b)))
                                            (multiple-value-bind (q r) (truncate a b)
                                              (if (zerop r)
                                                  (check-int q)
                                                  (values 0 nil :arithmetic-error))))
                                           ((and (string= f "mod") (not (zerop b)))
                                            (check-int (mod a b)))
                                           ((and (string= f "rem") (not (zerop b)))
                                            (check-int (rem a b)))
                                           ((string= f "min") (check-int (min a b)))
                                           ((string= f "max") (check-int (max a b)))
                                           (t (values 0 nil :arithmetic-error))))))))
                            (t (values 0 nil :arithmetic-error)))
                        (setf (gethash d memo) (list val ok err))
                        (values val ok err))))
                   (t (values 0 nil :arithmetic-error))))))
      (ev term 0))))

(defun split-token-string (s)
  "Split string S on whitespace and commas into a list of non-empty tokens."
  (let ((out '())
        (len (length s))
        (pos 0))
    (flet ((sep-p (ch) (member ch '(#\Space #\Tab #\Newline #\Return #\,))))
      (loop while (< pos len) do
        (loop while (and (< pos len) (sep-p (char s pos))) do (incf pos))
        (let ((start pos))
          (loop while (and (< pos len) (not (sep-p (char s pos)))) do (incf pos))
          (when (> pos start)
            (push (subseq s start pos) out)))))
    (nreverse out)))

(defun list-elements-if-proper (term &optional (max-len 4096))
  "If dereferenced TERM is a proper Prolog list up to MAX-LEN elements,
return `(VALUES LISP-LIST T NIL)'. Returns `(VALUES NIL NIL T)' if MAX-LEN is exceeded."
  (let ((items '())
        (cur (deref term)))
    (loop for count from 0
          do (when (and (plusp count) (zerop (logand count 255)))
               (checkpoint))
             (cond
               ((pnil-p cur) (return (values (nreverse items) t nil)))
               ((pcons-p cur)
                (when (>= count max-len)
                  (return (values nil nil t)))
                (push (svref (pcompound-args cur) 0) items)
                (setf cur (deref (svref (pcompound-args cur) 1))))
               (t (return (values nil nil nil)))))))

(defun open-list-p (term &optional (max-len 4096))
  "Return true when TERM is an open list (unbound var or cons chain ending in unbound var)."
  (let ((cur (deref term)))
    (loop for count from 0
          do (when (and (plusp count) (zerop (logand count 255)))
               (checkpoint))
             (cond
               ((pvar-p cur) (return t))
               ((pnil-p cur) (return nil))
               ((pcons-p cur)
                (when (>= count max-len) (return t))
                (setf cur (deref (svref (pcompound-args cur) 1))))
               (t (return nil))))))

(defun list-spine-and-tail (term &optional (max-len 4096))
  "Walk cons spine of TERM up to MAX-LEN elements.
Return `(VALUES ELEMENTS FINAL-TAIL TRUNCATED-P)'."
  (let ((cur (deref term))
        (items '()))
    (loop for count from 0
          do (when (and (plusp count) (zerop (logand count 255)))
               (checkpoint))
             (cond
               ((pcons-p cur)
                (when (>= count max-len)
                  (return (values (nreverse items) cur t)))
                (push (svref (pcompound-args cur) 0) items)
                (setf cur (deref (svref (pcompound-args cur) 1))))
               (t (return (values (nreverse items) cur nil)))))))

;;;; Built-in execution

(defun try-builtin (st goal rest-goals depth cut-bar trace-parent proof-log cps)
  "Try executing GOAL as a built-in.
Return (VALUES HANDLED-P SUCCEEDED-P NEW-GOALS NEW-PROOF-LOG)."
  (let* ((d (deref goal))
         (key (term-pred-key d))
         (f (car key))
         (n (cdr key))
         (args (when (pcompound-p d) (pcompound-args d)))
         (trail (solver-trail st)))
    (flet ((ok (&optional (extra nil))
             (values t t (nconc extra rest-goals) proof-log))
           (fail ()
             (values t nil nil proof-log)))
      (cond
        ((null key)
         (setf (solver-budget-exceeded st)
               (if (pvar-p d) :instantiation-error :type-error))
         (fail))
        ((and (= n 0) (string= f "true")) (ok))
        ((and (= n 0) (or (string= f "fail") (string= f "false"))) (fail))
        ((and (= n 0) (string= f "!"))
         (setf (fill-pointer cps)
               (if (< cut-bar 0) 0 (min (fill-pointer cps) cut-bar)))
         (ok))
        ((and (= n 2) (string= f ","))
         (ok (list (make-gitem (svref args 0) depth cut-bar trace-parent)
                   (make-gitem (svref args 1) depth cut-bar trace-parent))))
        ((and (= n 2) (string= f ";"))
         (let* ((raw-lhs (svref args 0))
                (rhs (svref args 1)))
           ;; Handle syntactic (Cond -> Then ; Else); keep variable meta-calls opaque.
           (if (and (pcompound-p raw-lhs) (= (pcompound-arity raw-lhs) 2)
                    (string= (pcompound-functor raw-lhs) "->"))
               (let ((cond-g (svref (pcompound-args raw-lhs) 0))
                     (then-g (svref (pcompound-args raw-lhs) 1))
                     (saved-fail-depth (solver-max-fail-depth st))
                     (saved-failed-goals (solver-failed-goals st)))
                 (multiple-value-bind (cond-ok incomplete-p)
                     (sub-query-succeeds-p st cond-g (1+ depth))
                   (cond
                     (cond-ok
                      (setf (solver-max-fail-depth st) saved-fail-depth
                            (solver-failed-goals st) saved-failed-goals)
                      (ok (list (make-gitem then-g depth cut-bar trace-parent))))
                     (incomplete-p (fail))
                     (t
                      (setf (solver-max-fail-depth st) saved-fail-depth
                            (solver-failed-goals st) saved-failed-goals)
                      (ok (list (make-gitem rhs depth cut-bar trace-parent)))))))
               (progn
                 (vector-push-extend
                  (make-cp (cons (make-gitem rhs depth cut-bar trace-parent) rest-goals)
                           (trail-mark trail) proof-log :disjunction nil
                           (solver-current-branch-depth st))
                  cps)
                 (ok (list (make-gitem raw-lhs depth cut-bar trace-parent)))))))
        ((and (= n 2) (string= f "->"))
         (multiple-value-bind (cond-ok incomplete-p)
             (sub-query-succeeds-p st (svref args 0) (1+ depth))
           (declare (ignore incomplete-p))
           (if cond-ok
               (ok (list (make-gitem (svref args 1) depth cut-bar trace-parent)))
               (fail))))
        ((and (= n 1) (string= f "\\+"))
         (let ((mark (trail-mark trail))
               (saved-fail-depth (solver-max-fail-depth st))
               (saved-failed-goals (solver-failed-goals st)))
           (multiple-value-bind (found incomplete-p)
               (sub-query-succeeds-p st (svref args 0) (1+ depth))
             (trail-undo trail mark)
             (if (or incomplete-p found)
                 (fail)
                 (progn
                   ;; Negation succeeded: discard speculative failures from inside operand.
                   (setf (solver-max-fail-depth st) saved-fail-depth
                         (solver-failed-goals st) saved-failed-goals)
                   (ok))))))
        ((and (= n 2) (string= f "="))
         (if (unify (svref args 0) (svref args 1) trail) (ok) (fail)))
        ((and (= n 2) (string= f "\\="))
         (let* ((mark (trail-mark trail))
                (unified (unify (svref args 0) (svref args 1) trail)))
           (trail-undo trail mark)
           (if unified (fail) (ok))))
        ((and (= n 2) (string= f "=="))
         (if (term-identical-p (svref args 0) (svref args 1)) (ok) (fail)))
        ((and (= n 2) (string= f "\\=="))
         (if (not (term-identical-p (svref args 0) (svref args 1))) (ok) (fail)))
        ((and (= n 2) (member f '("@<" "@=<" "@>" "@>=") :test #'string=))
         (let ((cmp (term-compare (svref args 0) (svref args 1))))
           (if (cond ((string= f "@<") (< cmp 0))
                     ((string= f "@=<") (<= cmp 0))
                     ((string= f "@>") (> cmp 0))
                     (t (>= cmp 0)))
               (ok) (fail))))
        ((and (= n 2) (string= f "is"))
         (multiple-value-bind (val valid err) (eval-arith (svref args 1))
           (cond
             ((not valid)
              (setf (solver-budget-exceeded st) (or err :arithmetic-error))
              (fail))
             ((unify (svref args 0) val trail) (ok))
             (t (fail)))))
        ((and (= n 2) (member f '("=:=" "=\\=" "<" "=<" ">" ">=") :test #'string=))
         (multiple-value-bind (a ok1 err1) (eval-arith (svref args 0))
           (if (not ok1)
               (progn
                 (setf (solver-budget-exceeded st) (or err1 :arithmetic-error))
                 (fail))
               (multiple-value-bind (b ok2 err2) (eval-arith (svref args 1))
                 (cond
                   ((not ok2)
                    (setf (solver-budget-exceeded st) (or err2 :arithmetic-error))
                    (fail))
                   ((cond ((string= f "=:=") (= a b))
                          ((string= f "=\\=") (/= a b))
                          ((string= f "<") (< a b))
                          ((string= f "=<") (<= a b))
                          ((string= f ">") (> a b))
                          (t (>= a b)))
                    (ok))
                   (t (fail)))))))
        ((and (= n 1) (string= f "var")) (if (pvar-p (deref (svref args 0))) (ok) (fail)))
        ((and (= n 1) (string= f "nonvar")) (if (not (pvar-p (deref (svref args 0)))) (ok) (fail)))
        ((and (= n 1) (string= f "atom")) (if (or (stringp (deref (svref args 0))) (pnil-p (deref (svref args 0)))) (ok) (fail)))
        ((and (= n 1) (string= f "integer")) (if (integerp (deref (svref args 0))) (ok) (fail)))
        ((and (= n 1) (string= f "string")) (if (stringp (deref (svref args 0))) (ok) (fail)))
        ((and (= n 1) (string= f "compound")) (if (pcompound-p (deref (svref args 0))) (ok) (fail)))
        ((and (= n 2) (string= f "split_tokens"))
         (let ((s (deref (svref args 0))))
           (cond
             ((pvar-p s)
              (setf (solver-budget-exceeded st) :unsupported-mode)
              (fail))
             ((and (stringp s)
                   (unify (svref args 1) (plist-from-lisp (split-token-string s)) trail))
              (ok))
             (t (fail)))))
        ((and (= n 2) (string= f "string_prefix"))
         (let ((pref (deref (svref args 0)))
               (str (deref (svref args 1))))
           (cond
             ((or (pvar-p pref) (pvar-p str))
              (setf (solver-budget-exceeded st) :unsupported-mode)
              (fail))
             ((and (stringp pref) (stringp str)
                   (<= (length pref) (length str))
                   (string= pref str :end2 (length pref)))
              (ok))
             (t (fail)))))
        ((and (= n 2) (string= f "sub_string"))
         (let ((sub (deref (svref args 0)))
               (str (deref (svref args 1))))
           (cond
             ((or (pvar-p sub) (pvar-p str))
              (setf (solver-budget-exceeded st) :unsupported-mode)
              (fail))
             ((and (stringp sub) (stringp str) (search sub str))
              (ok))
             (t (fail)))))
        ((and (= n 2) (string= f "length"))
         (multiple-value-bind (items proper-p trunc-p) (list-elements-if-proper (svref args 0))
           (cond
             (trunc-p
              (setf (solver-budget-exceeded st) :max-steps)
              (fail))
             (proper-p
              (if (unify (svref args 1) (length items) trail) (ok) (fail)))
             ((integerp (deref (svref args 1)))
              (let ((k (deref (svref args 1))))
                (cond
                  ((minusp k) (fail))
                  ((> k 4096)
                   (setf (solver-budget-exceeded st) :max-steps)
                   (fail))
                  (t
                   (let ((fresh (plist-from-lisp
                                 (loop repeat k collect (make-pvar (solver-counter st) "_L")))))
                     (if (unify (svref args 0) fresh trail) (ok) (fail)))))))
             ((and (open-list-p (svref args 0)) (pvar-p (deref (svref args 1))))
              (setf (solver-budget-exceeded st) :unsupported-mode)
              (fail))
             (t (fail)))))
        ((and (= n 3) (string= f "append"))
         (multiple-value-bind (a-items a-ok a-trunc) (list-elements-if-proper (svref args 0))
           (cond
             (a-trunc
              (setf (solver-budget-exceeded st) :max-steps)
              (fail))
             (a-ok
              (let ((alen (length a-items)))
                (incf (solver-steps st) alen)
                (if (> (solver-steps st) (solver-max-steps st))
                    (progn
                      (setf (solver-budget-exceeded st) :max-steps)
                      (fail))
                    (if (unify (svref args 2) (plist-from-lisp a-items (svref args 1)) trail)
                        (ok) (fail)))))
             (t
              (multiple-value-bind (c-items c-tail c-trunc) (list-spine-and-tail (svref args 2))
                (cond
                  ((or c-trunc (and (open-list-p (svref args 0)) (pvar-p c-tail)))
                   (setf (solver-budget-exceeded st) :unsupported-mode)
                   (fail))
                  ((not (pvar-p c-tail))
                   (let* ((arg0 (svref args 0))
                          (arg1 (svref args 1))
                          (len (length c-items))
                          (mark (trail-mark trail)))
                     (when (> len 0)
                       (vector-push-extend
                        (make-cp rest-goals mark proof-log
                                 :append (list arg0 arg1 c-items c-tail 1 len)
                                 (solver-current-branch-depth st))
                        cps))
                     (if (and (unify arg0 (plist-from-lisp nil) trail)
                              (unify arg1 (plist-from-lisp c-items c-tail) trail))
                         (ok)
                         (progn (trail-undo trail mark) (fail)))))
                  (t (fail))))))))
        ((and (= n 2) (string= f "member"))
         (let ((elem (svref args 0))
               (lst (deref (svref args 1))))
           (cond
             ((pcons-p lst)
              (let ((head (svref (pcompound-args lst) 0))
                    (tail (svref (pcompound-args lst) 1)))
                (unless (pnil-p (deref tail))
                  (vector-push-extend
                   (make-cp rest-goals (trail-mark trail) proof-log
                            :member (list elem tail)
                            (solver-current-branch-depth st))
                   cps))
                (if (unify elem head trail) (ok) (fail))))
             ((pvar-p lst)
              (setf (solver-budget-exceeded st) :unsupported-mode)
              (fail))
             (t (fail)))))
        ((and (= n 3) (string= f "findall"))
         (let* ((template (svref args 0))
                (sub-goal (svref args 1))
                (bag (svref args 2))
                (collected '())
                (mark (trail-mark trail))
                (prev-depth-hit (solver-depth-limit-hit st))
                (prev-inprog (solver-in-progress-table-used st))
                (saved-fail-depth (solver-max-fail-depth st))
                (saved-failed-goals (solver-failed-goals st)))
           (setf (solver-depth-limit-hit st) nil
                 (solver-in-progress-table-used st) nil)
           (let* ((sub-max-prev (solver-max-depth-seen st))
                  (sub-depth-hit nil)
                  (sub-inprog nil)
                  (used-depth depth)
                  (bag-count 0)
                  (node-budget (make-array 1 :element-type 'fixnum
                                             :initial-element *max-findall-nodes*)))
             (setf (solver-max-depth-seen st) depth)
             (unwind-protect
                  (solve-goals st (list (make-gitem sub-goal (1+ depth) 0 0))
                               (lambda (plog)
                                 (declare (ignore plog))
                                 (incf bag-count)
                                 (if (> bag-count *max-findall-items*)
                                     (setf (solver-budget-exceeded st) :max-solutions)
                                     (handler-case
                                         (push (copy-term template (solver-counter st)
                                                          (make-hash-table :test #'eq) 0 node-budget)
                                               collected)
                                       (prolog-error ()
                                         (setf (solver-budget-exceeded st) :max-steps)))))
                               :max-solutions (1+ *max-findall-items*))
               (setf used-depth (solver-max-depth-seen st)
                     (solver-max-depth-seen st) (max sub-max-prev used-depth))
               (trail-undo trail mark))
             (setf sub-depth-hit (solver-depth-limit-hit st)
                   sub-inprog (solver-in-progress-table-used st))
             (setf (solver-depth-limit-hit st) (or prev-depth-hit sub-depth-hit)
                   (solver-in-progress-table-used st) (or prev-inprog sub-inprog))
             (when (> used-depth (solver-current-branch-depth st))
               (setf (solver-current-branch-depth st) used-depth))
             (when sub-inprog
               (setf (solver-budget-exceeded st) :non-stratified))
             (if (or (solver-budget-exceeded st) sub-depth-hit sub-inprog)
                 (fail)
                 (progn
                   (setf (solver-max-fail-depth st) saved-fail-depth
                         (solver-failed-goals st) saved-failed-goals)
                   (if (unify bag (plist-from-lisp (nreverse collected)) trail)
                       (ok) (fail)))))))
        (t (values nil nil nil proof-log))))))

;;;; Sub-query and SLG tabling

(defun sub-query-succeeds-p (st goal depth)
  "Run bounded sub-query for GOAL sharing ST's step budget.
Return (VALUES FOUND-P INCOMPLETE-P). Restores trail bindings when not found
or when depth exhaustion / non-stratified unfinished table dependency occurred."
  (let* ((trail (solver-trail st))
         (mark (trail-mark trail))
         (prev-depth-hit (solver-depth-limit-hit st))
         (prev-inprog (solver-in-progress-table-used st))
         (prev-max-depth (solver-max-depth-seen st))
         (used-depth depth)
         (found nil))
    (setf (solver-depth-limit-hit st) nil
          (solver-in-progress-table-used st) nil
          (solver-max-depth-seen st) depth)
    (unwind-protect
         (solve-goals st (list (make-gitem goal depth 0 0))
                      (lambda (plog) (declare (ignore plog)) (setf found t))
                      :max-solutions 1)
      (setf used-depth (solver-max-depth-seen st)
            (solver-max-depth-seen st) (max prev-max-depth used-depth))
      (when (or (not found)
                (solver-in-progress-table-used st)
                (solver-depth-limit-hit st))
        (trail-undo trail mark)))
    (let ((sub-depth-hit (solver-depth-limit-hit st))
          (sub-inprog (solver-in-progress-table-used st)))
      (setf (solver-depth-limit-hit st) (or prev-depth-hit sub-depth-hit)
            (solver-in-progress-table-used st) (or prev-inprog sub-inprog))
      (when (> used-depth (solver-current-branch-depth st))
        (setf (solver-current-branch-depth st) used-depth))
      (when sub-inprog
        (setf (solver-budget-exceeded st) :non-stratified
              found nil))
      (when sub-depth-hit
        (setf found nil))
      (values found (or (not (null (solver-budget-exceeded st)))
                        sub-depth-hit)))))

(defun filter-table-answers-for-depth (st answer-pairs depth)
  "Filter `(TERM . REL-DEPTH)' pairs for call at DEPTH against ST's `:max-depth'.
Updates `solver-depth-limit-hit' if any answer exceeds remaining depth and
returns accepted `(TERM . REL-DEPTH)' pairs."
  (let ((limit (solver-max-depth st))
        (accepted '()))
    (dolist (pair answer-pairs)
      (let ((needed (+ depth (cdr pair))))
        (if (> needed limit)
            (setf (solver-depth-limit-hit st) t)
            (progn
              (when (> needed (solver-max-depth-seen st))
                (setf (solver-max-depth-seen st) needed))
              (push pair accepted)))))
    (nreverse accepted)))

(defun evaluate-table-entry-once (st entry pass-num)
  "Run one expansion pass over ENTRY's clauses and return count of new answers added."
  (let ((trail (solver-trail st))
        (counter (solver-counter st))
        (added 0)
        (goal (table-entry-goal-template entry))
        (depth (table-entry-depth entry)))
    (dolist (cl (table-entry-clauses entry))
      (unless (step-budget! st) (return))
      (let ((mark (trail-mark trail))
            (fresh-goal (copy-term-preserving-var-order goal counter))
            (has-cut (clause-has-cut-p cl))
            (prev-inprog (solver-in-progress-table-used st))
            (prev-max-depth (solver-max-depth-seen st))
            (matched nil)
            (cut-hit nil))
        (setf (solver-max-depth-seen st) depth)
        (unwind-protect
             (multiple-value-bind (chead cbody) (instantiate-clause cl counter)
               (when (unify fresh-goal chead trail)
                 (setf matched t)
                 (when has-cut
                   (setf (solver-scc-cut-clause-seen st) t
                         (solver-in-progress-table-used st) nil))
                 (let ((sub-items (mapcar (lambda (b) (make-gitem b (1+ depth) -1 0)) cbody)))
                   (multiple-value-bind (cnt cut-p)
                       (solve-goals st sub-items
                                    (lambda (plog)
                                      (declare (ignore plog))
                                      (let* ((ans-key (canonical-variant-key fresh-goal))
                                             (rel-d (max 0 (- (solver-current-branch-depth st) depth)))
                                             (existing-pair (gethash ans-key (table-entry-answers-map entry))))
                                        (cond
                                          ((null existing-pair)
                                           (let ((pair (cons (copy-term-preserving-var-order fresh-goal counter) rel-d)))
                                             (setf (gethash ans-key (table-entry-answers-map entry)) pair)
                                             (push pair (table-entry-answer-list entry))
                                             (incf added)))
                                          ((< rel-d (cdr existing-pair))
                                           (setf (cdr existing-pair) rel-d)
                                           (incf added)))))
                                    :max-solutions most-positive-fixnum)
                     (declare (ignore cnt))
                     (setf cut-hit cut-p)))))
          (setf (solver-max-depth-seen st) (max prev-max-depth (solver-max-depth-seen st)))
          (trail-undo trail mark))
        (when (and matched has-cut)
          (let ((cl-inprog (solver-in-progress-table-used st)))
            (setf (solver-in-progress-table-used st) (or prev-inprog cl-inprog))
            ;; Reject cuts that depend on unfinished recursive tables or fire on a later pass
            ;; after provisional answers may already have been recorded.
            (when (or cl-inprog
                      (and cut-hit (> pass-num 1) (not (table-entry-cut-committed-p entry))))
              (setf (solver-budget-exceeded st) :non-stratified)
              (return))
            (when (and cut-hit (= pass-num 1))
              (setf (table-entry-cut-committed-p entry) t))))
        (when cut-hit
          (return))))
    added))

(defun table-goal-answers (st goal depth)
  "Compute or retrieve memoized answer templates for tabled GOAL via stratified SCC fixpoint."
  (let* ((vkey (canonical-variant-key goal))
         (ctable (solver-call-table st))
         (existing (gethash vkey ctable))
         (skip-cache-store nil))
    (when existing
      (when (table-entry-in-progress-p existing)
        (setf (solver-in-progress-table-used st) t)
        (when (< depth (table-entry-depth existing))
          (setf (table-entry-depth existing) depth
                (solver-table-depth-lowered st) t))
        (return-from table-goal-answers
          (filter-table-answers-for-depth st (table-entry-answer-list existing) depth)))
      (cond
        ((and (table-entry-depth-limited-p existing)
              (< depth (table-entry-depth existing)))
         ;; More depth budget is available than when this incomplete table was built; re-evaluate.
         (remhash vkey ctable))
        ((> (+ depth (table-entry-max-rel-depth existing)) (solver-max-depth st))
         ;; Cached derivation exceeded remaining depth at this deeper call site; evaluate uncached at DEPTH.
         (setf skip-cache-store t))
        (t
         (when (table-entry-depth-limited-p existing)
           (setf (solver-depth-limit-hit st) t))
         (let ((cached-end-depth (+ depth (table-entry-max-rel-depth existing))))
           (when (> cached-end-depth (solver-max-depth-seen st))
             (setf (solver-max-depth-seen st) cached-end-depth)))
         (return-from table-goal-answers
           (filter-table-answers-for-depth st (table-entry-answer-list existing) depth)))))
    (let* ((program (solver-program st))
           (pred-key (term-pred-key goal))
           (scc-id (or (and pred-key (gethash pred-key (pprogram-scc-ids program)))
                       pred-key))
           (counter (solver-counter st))
           (entry (make-table-entry vkey
                                    (copy-term-preserving-var-order goal counter)
                                    (lookup-clauses program goal)
                                    depth)))
      (unless skip-cache-store
        (setf (gethash vkey ctable) entry))
      ;; Same SCC as active fixpoint: enqueue for iterative evaluation in the outer
      ;; fixpoint loop (zero additional native stack frames).
      (when (and (not skip-cache-store)
                 (solver-active-scc-id st)
                 (equal scc-id (solver-active-scc-id st)))
        (push entry (solver-active-scc-entries st))
        (setf (solver-in-progress-table-used st) t)
        (return-from table-goal-answers nil))
      ;; Independent (lower-stratum) SCC or tighter-depth uncached evaluation:
      ;; run a complete nested fixpoint to convergence before returning.
      (when (>= (solver-native-depth st) *max-native-recursion-depth*)
        (unless skip-cache-store (remhash vkey ctable))
        (setf (solver-budget-exceeded st) :max-depth)
        (return-from table-goal-answers nil))
      (incf (solver-native-depth st))
      (let ((saved-scc-id (solver-active-scc-id st))
            (saved-entries (solver-active-scc-entries st))
            (saved-depth-hit (solver-depth-limit-hit st))
            (saved-inprog (solver-in-progress-table-used st))
            (saved-depth-lowered (solver-table-depth-lowered st))
            (saved-cut-seen (solver-scc-cut-clause-seen st))
            (saved-max-depth-seen (solver-max-depth-seen st))
            (scc-depth-hit nil)
            (scc-rel-depth 0)
            (pass-num 0))
        (setf (solver-active-scc-id st) (if skip-cache-store (gensym "UNCACHED-SCC-") scc-id)
              (solver-active-scc-entries st) (list entry)
              (solver-depth-limit-hit st) nil
              (solver-in-progress-table-used st) nil
              (solver-table-depth-lowered st) nil
              (solver-scc-cut-clause-seen st) nil
              (solver-max-depth-seen st) depth)
        (unwind-protect
             (loop
               (when (solver-budget-exceeded st) (return))
               (incf pass-num)
               (setf (solver-table-depth-lowered st) nil)
               (let* ((snapshot (reverse (solver-active-scc-entries st)))
                      (before-count (length (solver-active-scc-entries st)))
                      (added 0))
                 (dolist (e snapshot)
                   (when (solver-budget-exceeded st) (return))
                   (incf added (evaluate-table-entry-once st e pass-num)))
                 (when (and (solver-scc-cut-clause-seen st)
                            (solver-in-progress-table-used st))
                   (setf (solver-budget-exceeded st) :non-stratified)
                   (return))
                 (when (and (zerop added)
                            (not (solver-table-depth-lowered st))
                            (= before-count (length (solver-active-scc-entries st))))
                   (return))))
          (decf (solver-native-depth st))
          (setf scc-depth-hit (solver-depth-limit-hit st)
                scc-rel-depth (max 0 (- (solver-max-depth-seen st) depth)))
          (let ((entries (solver-active-scc-entries st)))
            (setf (solver-active-scc-id st) saved-scc-id
                  (solver-active-scc-entries st) saved-entries
                  (solver-depth-limit-hit st) (or saved-depth-hit scc-depth-hit)
                  (solver-in-progress-table-used st) saved-inprog
                  (solver-table-depth-lowered st) saved-depth-lowered
                  (solver-scc-cut-clause-seen st) saved-cut-seen
                  (solver-max-depth-seen st) (max saved-max-depth-seen (solver-max-depth-seen st)))
            (if (or (solver-budget-exceeded st) skip-cache-store)
                (unless skip-cache-store
                  (dolist (e entries)
                    (remhash (table-entry-vkey e) ctable)))
                (dolist (e entries)
                  (setf (table-entry-in-progress-p e) nil
                        (table-entry-max-rel-depth e) scc-rel-depth
                        (table-entry-depth-limited-p e) scc-depth-hit
                        (table-entry-complete-p e) (not scc-depth-hit)
                        (table-entry-answer-list e) (nreverse (table-entry-answer-list e)))))))
        (if skip-cache-store
            (nreverse (table-entry-answer-list entry))
            (table-entry-answer-list entry))))))

;;;; Core iterative explicit-stack SLD loop

(defun solve-goals (st initial-goals on-solution &key (max-solutions (solver-max-solutions st)))
  "Iterative explicit-stack SLD solver calling ON-SOLUTION with proof-log on each solution.
Return (VALUES SOLUTIONS-COUNT TOP-LEVEL-CUT-P)."
  (when (>= (solver-native-depth st) *max-native-recursion-depth*)
    (setf (solver-budget-exceeded st) :max-depth)
    (return-from solve-goals (values 0 nil)))
  (incf (solver-native-depth st))
  (unwind-protect
       (let ((cps (make-array 64 :adjustable t :fill-pointer 0))
        (goals initial-goals)
        (proof-log nil)
        (found 0)
        (top-cut-p nil)
        (branch-depth (if initial-goals (gitem-depth (first initial-goals)) 0))
        (prev-branch-depth (solver-current-branch-depth st))
        (trail (solver-trail st))
        (counter (solver-counter st))
        (program (solver-program st)))
         (setf (solver-current-branch-depth st) branch-depth)
         (unwind-protect
    (labels ((backtrack ()
               (loop
                 (when (or (zerop (fill-pointer cps))
                           (solver-budget-exceeded st))
                   (return nil))
                 (unless (step-budget! st)
                   (return nil))
                 (let ((c (vector-pop cps)))
                   (trail-undo trail (cp-trail-mark c))
                   (setf proof-log (cp-proof-log c)
                         branch-depth (cp-branch-depth c)
                         (solver-current-branch-depth st) branch-depth)
                   (ecase (cp-kind c)
                     (:disjunction
                      (setf goals (cp-goals c))
                      (return t))
                     (:member
                      (destructuring-bind (target rem-list) (cp-payload c)
                        (let ((cur (deref rem-list)))
                          (cond
                            ((pcons-p cur)
                             (let ((head (svref (pcompound-args cur) 0))
                                   (tail (svref (pcompound-args cur) 1)))
                               (unless (pnil-p (deref tail))
                                 (vector-push-extend
                                  (make-cp (cp-goals c) (cp-trail-mark c) proof-log
                                           :member (list target tail)
                                           branch-depth)
                                  cps))
                               (when (unify target head trail)
                                 (setf goals (cp-goals c))
                                 (return t))))
                            ((pvar-p cur)
                             (setf (solver-budget-exceeded st) :unsupported-mode)
                             (return nil))))))
                     (:append
                      (destructuring-bind (arg0 arg1 c-items c-tail idx len) (cp-payload c)
                        (when (< idx len)
                          (vector-push-extend
                           (make-cp (cp-goals c) (cp-trail-mark c) proof-log
                                    :append (list arg0 arg1 c-items c-tail (1+ idx) len)
                                    branch-depth)
                           cps))
                        (let ((prefix (plist-from-lisp (subseq c-items 0 idx)))
                              (suffix (plist-from-lisp (nthcdr idx c-items) c-tail)))
                          (when (and (unify arg0 prefix trail)
                                     (unify arg1 suffix trail))
                            (setf goals (cp-goals c))
                            (return t)))))
                     (:answers
                      (destructuring-bind (target rem-answers tparent call-depth) (cp-payload c)
                        (when (rest rem-answers)
                          (vector-push-extend
                           (make-cp (cp-goals c) (cp-trail-mark c) proof-log
                                    :answers (list target (rest rem-answers) tparent call-depth)
                                    branch-depth)
                           cps))
                        (let* ((pair (first rem-answers))
                               (ans (copy-term-preserving-var-order (car pair) counter))
                               (needed (+ call-depth (cdr pair))))
                          (when (unify target ans trail)
                            (when (> needed branch-depth)
                              (setf branch-depth needed
                                    (solver-current-branch-depth st) branch-depth))
                            (when (solver-trace-p st)
                              (let ((tid (incf (solver-trace-id st))))
                                (push (list tid tparent (term-to-string target) "tabled")
                                      proof-log)))
                            (setf goals (cp-goals c))
                            (return t)))))
                     (:clauses
                      (destructuring-bind (gitem rem-clauses entry-cp-len) (cp-payload c)
                        (when (rest rem-clauses)
                          (vector-push-extend
                           (make-cp (cp-goals c) (cp-trail-mark c) proof-log
                                    :clauses (list gitem (rest rem-clauses) entry-cp-len)
                                    branch-depth)
                           cps))
                        (let ((cl (first rem-clauses)))
                          (multiple-value-bind (chead cbody) (instantiate-clause cl counter)
                            (if (unify (gitem-term gitem) chead trail)
                                (let* ((d (1+ (gitem-depth gitem)))
                                       (tid (if (solver-trace-p st) (incf (solver-trace-id st)) 0))
                                       (new-log (if (solver-trace-p st)
                                                    (cons (list tid (gitem-trace-parent gitem)
                                                                (term-to-string (gitem-term gitem))
                                                                (term-to-string (pclause-head cl)))
                                                          proof-log)
                                                    proof-log))
                                       (sub (mapcar (lambda (b) (make-gitem b d entry-cp-len tid))
                                                    cbody)))
                                  (when (and (solver-active-scc-id st)
                                             (clause-has-cut-p cl)
                                             (let ((hk (term-pred-key (pclause-head cl))))
                                               (and hk
                                                    (equal (gethash hk (pprogram-scc-ids program))
                                                           (solver-active-scc-id st)))))
                                    (setf (solver-scc-cut-clause-seen st) t))
                                  (setf proof-log new-log
                                        goals (nconc sub (cp-goals c)))
                                  (return t))
                                (progn
                                  (trail-undo trail (cp-trail-mark c))
                                  (when (null (rest rem-clauses))
                                    (record-failure st (gitem-term gitem) (gitem-depth gitem)
                                                    :no-matching-clause)))))))))))))
      (loop
        (when (or (solver-budget-exceeded st) (>= found max-solutions))
          (return (values found top-cut-p)))
        (cond
          ((null goals)
           (incf found)
           (setf (solver-current-branch-depth st) branch-depth)
           (funcall on-solution proof-log)
           (when (>= found max-solutions) (return (values found top-cut-p)))
           (unless (backtrack) (return (values found top-cut-p))))
          (t
           (unless (step-budget! st) (return (values found top-cut-p)))
           (let* ((gitem (first goals))
                  (rest-goals (rest goals))
                  (raw-term (gitem-term gitem))
                  (meta-call-p (pvar-p raw-term))
                  (term (deref raw-term))
                  (depth (gitem-depth gitem))
                  ;; Cuts inside variable meta-calls (`G = !, G') stay local to the meta-call.
                  (cut-bar (if meta-call-p (fill-pointer cps) (gitem-cut-bar gitem)))
                  (tparent (gitem-trace-parent gitem)))
             (when (> depth branch-depth)
               (setf branch-depth depth
                     (solver-current-branch-depth st) branch-depth))
             (when (> depth (solver-max-depth-seen st))
               (setf (solver-max-depth-seen st) depth))
             (cond
               ((> depth (solver-max-depth st))
                (setf (solver-depth-limit-hit st) t)
                (record-failure st term depth :max-depth)
                ;; If a pending cut (including the current goal) remains, backtracking
                ;; past it could emit a false proof from later clauses.
                (when (some (lambda (gi) (goal-has-cut-p (gitem-term gi))) goals)
                  (setf (solver-budget-exceeded st) :max-depth)
                  (return (values found top-cut-p)))
                (unless (backtrack) (return (values found top-cut-p))))
               (t
                (when (and (stringp term) (string= term "!") (< cut-bar 0))
                  (setf top-cut-p t))
                (let ((prev-dh (solver-depth-limit-hit st))
                      (builtin-mark (trail-mark trail)))
                  (setf (solver-depth-limit-hit st) nil)
                  (multiple-value-bind (handled ok new-goals new-log)
                      (try-builtin st term rest-goals depth cut-bar tparent proof-log cps)
                    (let ((op-dh (solver-depth-limit-hit st)))
                      (setf (solver-depth-limit-hit st) (or prev-dh op-dh))
                      (cond
                        (handled
                         (if ok
                             (progn
                               (when (> (solver-current-branch-depth st) branch-depth)
                                 (setf branch-depth (solver-current-branch-depth st)))
                               (setf goals new-goals proof-log new-log))
                             (progn
                               (trail-undo trail builtin-mark)
                               (record-failure st term depth :builtin-failed)
                               (when (and op-dh
                                          (some (lambda (gi) (goal-has-cut-p (gitem-term gi))) goals))
                                 (setf (solver-budget-exceeded st) :max-depth)
                                 (return (values found top-cut-p)))
                               (unless (backtrack) (return (values found top-cut-p))))))
                        ((let ((k (term-pred-key term)))
                           (and k (gethash k (pprogram-tabled program))))
                         (let ((prev-tdh (solver-depth-limit-hit st)))
                           (setf (solver-depth-limit-hit st) nil)
                           (let* ((answers (table-goal-answers st term depth))
                                  (tab-dh (solver-depth-limit-hit st)))
                             (setf (solver-depth-limit-hit st) (or prev-tdh tab-dh))
                             (when (and tab-dh
                                        (some (lambda (gi) (goal-has-cut-p (gitem-term gi))) goals))
                               (setf (solver-budget-exceeded st) :max-depth)
                               (return (values found top-cut-p)))
                             (if (null answers)
                                 (progn
                                   (record-failure st term depth :no-tabled-answers)
                                   (unless (backtrack) (return (values found top-cut-p))))
                                 (let ((mark (trail-mark trail)))
                                   (when (rest answers)
                                     (vector-push-extend
                                      (make-cp rest-goals mark proof-log
                                               :answers (list term (rest answers) tparent depth)
                                               branch-depth)
                                      cps))
                                   (let* ((pair (first answers))
                                          (ans (copy-term-preserving-var-order (car pair) counter))
                                          (needed (+ depth (cdr pair))))
                                     (if (unify term ans trail)
                                         (let ((tid (if (solver-trace-p st) (incf (solver-trace-id st)) 0)))
                                           (when (> needed branch-depth)
                                             (setf branch-depth needed
                                                   (solver-current-branch-depth st) branch-depth))
                                           (when (solver-trace-p st)
                                             (push (list tid tparent (term-to-string term) "tabled")
                                                   proof-log))
                                           (setf goals rest-goals))
                                         (unless (backtrack) (return (values found top-cut-p))))))))))
                        (t
                         (let ((clauses (lookup-clauses program term)))
                           (if (null clauses)
                               (progn
                                 (record-failure st term depth :no-matching-clause)
                                 (unless (backtrack) (return (values found top-cut-p))))
                               (let ((entry-cp-len (fill-pointer cps))
                                     (mark (trail-mark trail)))
                                 (vector-push-extend
                                  (make-cp rest-goals mark proof-log
                                           :clauses (list gitem clauses entry-cp-len)
                                           branch-depth)
                                  cps)
                                 (unless (backtrack) (return (values found top-cut-p))))))))))))))))))
           (setf (solver-current-branch-depth st) prev-branch-depth)))
    (decf (solver-native-depth st))))

;;;; Public query & explain entrypoints

(defun extract-wire-bindings (named-vars)
  "Encode NAMED-VARS alist into wire-safe `((\"Var\" VALUE) ...)' proper list."
  (loop for (name . var) in named-vars
        collect (list name (term-to-wire var))))

(defun run-query (program goals named-vars
                  &key (max-steps *default-max-steps*)
                       (max-depth *default-max-depth*)
                       (max-solutions *default-max-solutions*)
                       trace
                       on-solution)
  "Execute GOALS against compiled PROGRAM under hard budgets.
When ON-SOLUTION is given, invoke it with each solution plist as it is found.
Return summary plist `(:status ... :count ... :steps ... :max-depth-seen ... :solutions ...)'."
  (let* ((st (%make-solver program max-steps max-depth max-solutions (and trace t)
                           (1+ (max-goals-var-id goals))))
         (collected '())
         (init-mark (trail-mark (solver-trail st)))
         (init-items (mapcar (lambda (g) (make-gitem g 0 0 0)) goals)))
    (unwind-protect
         (solve-goals st init-items
                      (lambda (plog)
                        (incf (solver-solutions-found st))
                        (let* ((bindings (extract-wire-bindings named-vars))
                               (sol (if trace
                                        (list :bindings bindings
                                              :trace (build-derivation-tree plog))
                                        (list :bindings bindings))))
                          (if on-solution
                              (funcall on-solution sol)
                              (push sol collected))))
                      :max-solutions max-solutions)
      (trail-undo (solver-trail st) init-mark))
    (let ((status (cond
                    ((solver-budget-exceeded st) :budget-exceeded)
                    ((>= (solver-solutions-found st) max-solutions) :limit-reached)
                    (t :ok))))
      (list :status status
            :reason (or (solver-budget-exceeded st)
                        (when (solver-depth-limit-hit st) :max-depth))
            :count (solver-solutions-found st)
            :steps (solver-steps st)
            :max-depth-seen (solver-max-depth-seen st)
            :truncated (or (not (null (solver-budget-exceeded st)))
                           (solver-depth-limit-hit st)
                           (>= (solver-solutions-found st) max-solutions))
            :solutions (unless on-solution (nreverse collected))))))

(defun explain-query (program goals named-vars
                      &key (max-steps *default-max-steps*)
                           (max-depth *default-max-depth*))
  "Run GOALS with proof tracing enabled and return structured derivation or failure frontier."
  (let* ((st (%make-solver program max-steps max-depth 1 t
                           (1+ (max-goals-var-id goals))))
         (first-sol nil)
         (init-mark (trail-mark (solver-trail st)))
         (init-items (mapcar (lambda (g) (make-gitem g 0 0 0)) goals)))
    (unwind-protect
         (solve-goals st init-items
                      (lambda (plog)
                        (setf first-sol (list :bindings (extract-wire-bindings named-vars)
                                              :derivation (build-derivation-tree plog))))
                      :max-solutions 1)
      (trail-undo (solver-trail st) init-mark))
    (cond
      (first-sol
       (list :status :proved
             :bindings (getf first-sol :bindings)
             :derivation (getf first-sol :derivation)
             :steps (solver-steps st)))
      ((or (solver-budget-exceeded st) (solver-depth-limit-hit st))
       (list :status :budget-exceeded
             :reason (or (solver-budget-exceeded st) :max-depth)
             :failed-goals (nreverse (solver-failed-goals st))
             :steps (solver-steps st)))
      (t
       (list :status :failed
             :failed-goals (nreverse (solver-failed-goals st))
             :steps (solver-steps st))))))
