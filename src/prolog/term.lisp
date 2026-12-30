;;;; term.lisp --- Prolog term model, trail unification, and wire/S-expr codecs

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

;;; Pure term representation, destructive trail-based unification with O(1)
;;; backtrack undo, canonical variant keys for SLG tabling, and bidirectional
;;; S-expression / wire-safe codecs.

(in-package #:lispm-kernel/prolog)

;;;; Structured conditions

(define-condition prolog-error (error)
  ((message :initarg :message :reader prolog-error-message :type string))
  (:report (lambda (c s) (write-string (prolog-error-message c) s)))
  (:documentation "Base condition for embedded Prolog engine errors."))

(define-condition prolog-syntax-error (prolog-error)
  ((line :initarg :line :initform 0 :reader prolog-syntax-error-line :type fixnum)
   (column :initarg :column :initform 0 :reader prolog-syntax-error-column :type fixnum))
  (:report (lambda (c s)
             (format s "Prolog syntax error at ~D:~D: ~A"
                     (prolog-syntax-error-line c)
                     (prolog-syntax-error-column c)
                     (prolog-error-message c))))
  (:documentation "Structured syntax error raised by the ISO Prolog or S-expr parser."))

(define-condition prolog-budget-error (prolog-error)
  ((reason :initarg :reason :reader prolog-budget-error-reason :type keyword))
  (:documentation "Structured condition raised when a query exceeds a hard execution budget."))

(defun signal-prolog-error (control &rest args)
  (error 'prolog-error :message (apply #'format nil control args)))

(defun signal-syntax-error (line column control &rest args)
  (error 'prolog-syntax-error
         :line line
         :column column
         :message (apply #'format nil control args)))

;;;; Term representation

(defvar *unbound* (list :unbound)
  "Unique sentinel marking an unbound logic variable.")

(defstruct (pnil (:constructor %make-pnil ()) (:copier nil))
  "Canonical empty Prolog list `[]', distinct from any string atom.")

(defvar *nil-term* (%make-pnil)
  "Singleton empty Prolog list term.")

(defstruct (pvar (:constructor %make-pvar (id name)) (:copier nil))
  "A Prolog logic variable with unique ID, display NAME, and mutable BINDING."
  (id 0 :type fixnum :read-only t)
  (name "" :type simple-string :read-only t)
  (binding *unbound*))

(defstruct (pcompound (:constructor %make-pcompound (functor arity args)) (:copier nil))
  "A Prolog compound term FUNCTOR/ARITY with positional ARGS vector."
  (functor "" :type simple-string :read-only t)
  (arity 0 :type fixnum :read-only t)
  (args #() :type simple-vector :read-only t))

(defun term-ground-p (term)
  "Return true when TERM contains no logic variables (iterative, stack-safe)."
  (let ((stack (list term)))
    (loop while stack do
      (let ((d (deref (pop stack))))
        (cond
          ((pvar-p d) (return-from term-ground-p nil))
          ((pcompound-p d)
           (let ((args (pcompound-args d)))
             (loop for i from (1- (pcompound-arity d)) downto 0 do
               (push (svref args i) stack)))))))
    t))

(defstruct (pclause (:constructor %make-pclause (head body source-line ground-p)) (:copier nil))
  "A Prolog Horn clause HEAD :- BODY (BODY is NIL for ground or unit facts)."
  (head nil :read-only t)
  (body nil :type list :read-only t)
  (source-line 0 :type fixnum :read-only t)
  (ground-p nil :type boolean :read-only t)
  (has-cut-p :unknown))

(defun make-pclause (head body &key (source-line 0) (ground-p :auto))
  "Construct a `pclause', computing `ground-p' when GROUND-P is `:auto'."
  (let ((gp (if (eq ground-p :auto)
                (and (null body) (term-ground-p head))
                (and ground-p t))))
    (%make-pclause head body source-line gp)))

(defun make-pvar (counter name)
  "Allocate a fresh `pvar' incrementing single-element fixnum vector COUNTER."
  (let ((id (incf (aref counter 0))))
    (%make-pvar id (coerce name 'simple-string))))

(defun make-pcompound (functor &rest args)
  "Construct a `pcompound' with FUNCTOR string and ARGS."
  (let* ((f (coerce functor 'simple-string))
         (n (length args)))
    (if (zerop n)
        f
        (%make-pcompound f n (coerce args 'simple-vector)))))

(defun make-pcompound-vec (functor vec)
  "Construct a `pcompound' from FUNCTOR string and simple-vector VEC."
  (let ((f (coerce functor 'simple-string)))
    (if (zerop (length vec))
        f
        (%make-pcompound f (length vec) vec))))

(defun pcons (head tail)
  "Construct a Prolog list cell `[HEAD|TAIL]'."
  (%make-pcompound "." 2 (vector head tail)))

(defun pcons-p (term)
  "Return true when TERM is a Prolog list cell `./2'."
  (and (pcompound-p term)
       (= (pcompound-arity term) 2)
       (string= (pcompound-functor term) ".")))

(defun plist-from-lisp (items &optional (tail *nil-term*))
  "Build a Prolog list from Lisp list ITEMS ending in TAIL."
  (reduce #'pcons items :from-end t :initial-value tail))

(defun pred-key (functor arity)
  "Return canonical predicate lookup key `(FUNCTOR . ARITY)'."
  (cons (coerce functor 'simple-string) arity))

(defun term-pred-key (term)
  "Return predicate key `(FUNCTOR . ARITY)' for callable TERM, or NIL."
  (let ((d (deref term)))
    (cond
      ((pcompound-p d) (cons (pcompound-functor d) (pcompound-arity d)))
      ((stringp d) (cons d 0))
      (t nil))))

;;;; Dereferencing and trail-based unification

(defun deref (term)
  "Follow bound `pvar' links on TERM to its current value."
  (loop while (and (pvar-p term) (not (eq (pvar-binding term) *unbound*)))
        do (setf term (pvar-binding term)))
  term)

(defstruct (ptrail (:constructor make-ptrail ()) (:copier nil))
  "Backtrackable binding trail storing bound `pvar' instances."
  (entries (make-array 256 :adjustable t :fill-pointer 0)))

(defun trail-mark (trail)
  "Return current TRAIL height for later backtracking."
  (fill-pointer (ptrail-entries trail)))

(defun trail-bind (var value trail)
  "Bind unbound VAR to VALUE and record VAR on TRAIL."
  (setf (pvar-binding var) value)
  (vector-push-extend var (ptrail-entries trail))
  t)

(defun trail-undo (trail mark)
  "Unbind all variables pushed onto TRAIL after MARK."
  (let ((entries (ptrail-entries trail)))
    (loop while (> (fill-pointer entries) mark) do
      (let ((var (vector-pop entries)))
        (setf (pvar-binding var) *unbound*)))))

(defun occurs-p (var term)
  "Return true when logic variable VAR occurs anywhere in TERM (DAG-aware, stack-safe)."
  (let ((d0 (deref term)))
    (cond
      ((eq var d0) t)
      ((not (pcompound-p d0)) nil)
      (t
       (let ((stack (list d0))
             (visited (make-hash-table :test #'eq))
             (steps 0))
         (loop while stack do
           (incf steps)
           (when (zerop (logand steps 255))
             (checkpoint))
           (let ((d (deref (pop stack))))
             (cond
               ((eq var d) (return-from occurs-p t))
               ((and (pcompound-p d) (not (gethash d visited)))
                (setf (gethash d visited) t)
                (let ((args (pcompound-args d)))
                  (loop for i from (1- (pcompound-arity d)) downto 0 do
                    (push (svref args i) stack)))))))
         nil)))))

(defparameter *max-structural-steps* 65536
  "Maximum compound-pair steps in one `unify', `term-identical-p', or `term-compare' call.")

(defun unify (a b trail &key (occurs-check t))
  "Unify terms A and B recording bindings on TRAIL (iterative, DAG-aware, stack-safe).
Occurs check is enabled by default to guarantee finite terms. Return T or NIL."
  (let ((pairs (list (cons a b)))
        (seen nil)
        (steps 0))
    (loop while pairs do
      (incf steps)
      (when (zerop (logand steps 255))
        (checkpoint))
      (when (> steps *max-structural-steps*)
        (signal-prolog-error "Unification exceeded structural step budget (~D)" *max-structural-steps*))
      (let* ((pair (pop pairs))
             (da (deref (car pair)))
             (db (deref (cdr pair))))
        (cond
          ((eq da db))
          ((and (pvar-p da) (pvar-p db))
           ;; Preserve standard variable age order by binding newer var to older var.
           (if (<= (pvar-id da) (pvar-id db))
               (trail-bind db da trail)
               (trail-bind da db trail)))
          ((pvar-p da)
           (when (and occurs-check (occurs-p da db))
             (return-from unify nil))
           (trail-bind da db trail))
          ((pvar-p db)
           (when (and occurs-check (occurs-p db da))
             (return-from unify nil))
           (trail-bind db da trail))
          ((and (integerp da) (integerp db))
           (unless (= da db) (return-from unify nil)))
          ((and (stringp da) (stringp db))
           (unless (string= da db) (return-from unify nil)))
          ((and (pnil-p da) (pnil-p db)))
          ((and (pcompound-p da) (pcompound-p db)
                (= (pcompound-arity da) (pcompound-arity db))
                (string= (pcompound-functor da) (pcompound-functor db)))
           (when (and (> steps 32) (null seen))
             (setf seen (make-hash-table :test #'equal)))
           (let ((pkey (when seen (cons da db))))
             (unless (and seen (gethash pkey seen))
               (when seen (setf (gethash pkey seen) t))
               (let ((args-a (pcompound-args da))
                     (args-b (pcompound-args db)))
                 (loop for i from (1- (pcompound-arity da)) downto 0 do
                   (push (cons (svref args-a i) (svref args-b i)) pairs))))))
          (t (return-from unify nil)))))
    t))

(defun term-identical-p (a b)
  "Return true when dereferenced terms A and B are structurally identical (`==').
Iterative, DAG-aware, and stack-safe."
  (let ((pairs (list (cons a b)))
        (seen nil)
        (steps 0))
    (loop while pairs do
      (incf steps)
      (when (zerop (logand steps 255))
        (checkpoint))
      (when (> steps *max-structural-steps*)
        (signal-prolog-error "Term identity check exceeded structural step budget (~D)" *max-structural-steps*))
      (let* ((pair (pop pairs))
             (da (deref (car pair)))
             (db (deref (cdr pair))))
        (cond
          ((eq da db))
          ((and (integerp da) (integerp db))
           (unless (= da db) (return-from term-identical-p nil)))
          ((and (stringp da) (stringp db))
           (unless (string= da db) (return-from term-identical-p nil)))
          ((and (pnil-p da) (pnil-p db)))
          ((and (pcompound-p da) (pcompound-p db)
                (= (pcompound-arity da) (pcompound-arity db))
                (string= (pcompound-functor da) (pcompound-functor db)))
           (when (and (> steps 32) (null seen))
             (setf seen (make-hash-table :test #'equal)))
           (let ((pkey (when seen (cons da db))))
             (unless (and seen (gethash pkey seen))
               (when seen (setf (gethash pkey seen) t))
               (let ((args-a (pcompound-args da))
                     (args-b (pcompound-args db)))
                 (loop for i from (1- (pcompound-arity da)) downto 0 do
                   (push (cons (svref args-a i) (svref args-b i)) pairs))))))
          (t (return-from term-identical-p nil)))))
    t))

(defun term-order-rank (d)
  "Standard Prolog term order class rank: var < int < atom/nil < compound."
  (cond
    ((pvar-p d) 0)
    ((integerp d) 1)
    ((or (pnil-p d) (stringp d)) 2)
    ((pcompound-p d) 3)
    (t 4)))

(defun term-compare (a b)
  "Compare dereferenced terms A and B in standard Prolog order: -1, 0, or 1.
Iterative, DAG-aware, and stack-safe."
  (let ((pairs (list (cons a b)))
        (seen nil)
        (steps 0))
    (loop while pairs do
      (incf steps)
      (when (zerop (logand steps 255))
        (checkpoint))
      (when (> steps *max-structural-steps*)
        (signal-prolog-error "Term comparison exceeded structural step budget (~D)" *max-structural-steps*))
      (let* ((pair (pop pairs))
             (da (deref (car pair)))
             (db (deref (cdr pair))))
        (unless (eq da db)
          (let ((ra (term-order-rank da))
                (rb (term-order-rank db)))
            (cond
              ((< ra rb) (return-from term-compare -1))
              ((> ra rb) (return-from term-compare 1))
              ((= ra 0)
               (cond ((< (pvar-id da) (pvar-id db)) (return-from term-compare -1))
                     ((> (pvar-id da) (pvar-id db)) (return-from term-compare 1))))
              ((= ra 1)
               (cond ((< da db) (return-from term-compare -1))
                     ((> da db) (return-from term-compare 1))))
              ((= ra 2)
               (let ((sa (if (pnil-p da) "[]" da))
                     (sb (if (pnil-p db) "[]" db)))
                 (cond ((string< sa sb) (return-from term-compare -1))
                       ((string> sa sb) (return-from term-compare 1))
                       ((and (pnil-p da) (not (pnil-p db))) (return-from term-compare -1))
                       ((and (not (pnil-p da)) (pnil-p db)) (return-from term-compare 1)))))
              ((= ra 3)
               (cond
                 ((< (pcompound-arity da) (pcompound-arity db)) (return-from term-compare -1))
                 ((> (pcompound-arity da) (pcompound-arity db)) (return-from term-compare 1))
                 ((string< (pcompound-functor da) (pcompound-functor db)) (return-from term-compare -1))
                 ((string> (pcompound-functor da) (pcompound-functor db)) (return-from term-compare 1))
                 (t
                  (when (and (> steps 32) (null seen))
                    (setf seen (make-hash-table :test #'equal)))
                  (let ((pkey (when seen (cons da db))))
                    (unless (and seen (gethash pkey seen))
                      (when seen (setf (gethash pkey seen) t))
                      (let ((args-a (pcompound-args da))
                            (args-b (pcompound-args db)))
                        (loop for i from (1- (pcompound-arity da)) downto 0 do
                          (push (cons (svref args-a i) (svref args-b i)) pairs)))))))))))))
    0))

;;;; Renaming, copying, and canonical variant keys

(defun copy-term (term counter &optional (var-map (make-hash-table :test #'eq)) (depth 0) node-budget)
  "Deep-copy dereferenced TERM with fresh `pvar' instances allocated from COUNTER.
Preserves compound DAG sharing via VAR-MAP, iterates list spines without stack growth,
bounds non-list nesting, and optionally decrements NODE-BUDGET."
  (when (> depth 256)
    (signal-prolog-error "Term nesting depth exceeded during copy"))
  (when node-budget
    (let ((rem (decf (aref node-budget 0))))
      (when (minusp rem)
        (signal-prolog-error "Term copy exceeded node budget"))
      (when (zerop (logand rem 255))
        (checkpoint))))
  (let ((d (deref term)))
    (cond
      ((pvar-p d)
       (or (gethash d var-map)
           (setf (gethash d var-map) (make-pvar counter (pvar-name d)))))
      ((pcons-p d)
       (or (gethash d var-map)
           ;; Iterative list spine copy preserving shared tails.
           (let ((cells '())
                 (cur d))
             (loop while (and (pcons-p cur) (null (gethash cur var-map))) do
               (when node-budget
                 (let ((rem (decf (aref node-budget 0))))
                   (when (minusp rem)
                     (signal-prolog-error "Term copy exceeded node budget"))
                   (when (zerop (logand rem 255))
                     (checkpoint))))
               (push (cons cur (copy-term (svref (pcompound-args cur) 0) counter var-map (1+ depth) node-budget))
                     cells)
               (setf cur (deref (svref (pcompound-args cur) 1))))
             (let ((tail (or (and (pcons-p cur) (gethash cur var-map))
                             (copy-term cur counter var-map (1+ depth) node-budget))))
               (dolist (cell cells tail)
                 (setf tail (pcons (cdr cell) tail))
                 (setf (gethash (car cell) var-map) tail))))))
      ((pcompound-p d)
       (or (gethash d var-map)
           (let* ((n (pcompound-arity d))
                  (src (pcompound-args d))
                  (dst (make-array n)))
             (dotimes (i n)
               (setf (svref dst i) (copy-term (svref src i) counter var-map (1+ depth) node-budget)))
             (setf (gethash d var-map) (%make-pcompound (pcompound-functor d) n dst)))))
      (t d))))

(defun instantiate-clause (clause counter &optional scratch)
  "Return (VALUES FRESH-HEAD FRESH-BODY) with fresh variables for CLAUSE.
Ground unit facts take a zero-allocation fast path."
  (if (pclause-ground-p clause)
      (values (pclause-head clause) nil)
      (let ((vmap (if scratch (clrhash scratch) (make-hash-table :test #'eq))))
        (values (copy-term (pclause-head clause) counter vmap)
                (mapcar (lambda (g) (copy-term g counter vmap))
                        (pclause-body clause))))))

(defun instantiate-clause-head (clause counter scratch)
  "Copy only CLAUSE's head into reusable SCRATCH map, returning FRESH-HEAD.
Call `instantiate-clause-body' with the same SCRATCH only if the head unifies."
  (if (pclause-ground-p clause)
      (pclause-head clause)
      (progn
        (clrhash scratch)
        (copy-term (pclause-head clause) counter scratch))))

(defun instantiate-clause-body (clause counter scratch)
  "Copy CLAUSE's body using variable mappings already populated in SCRATCH."
  (let ((body (pclause-body clause)))
    (when body
      (mapcar (lambda (g) (copy-term g counter scratch)) body))))

(defparameter *max-variant-key-nodes* 8192
  "Maximum nodes expanded while constructing one `canonical-variant-key'.")

(defun collect-distinct-vars (term)
  "Return distinct unbound `pvar's in TERM sorted by ascending `pvar-id' (DAG-aware)."
  (let ((stack (list term))
        (seen-comp (make-hash-table :test #'eq))
        (seen-var (make-hash-table :test #'eq))
        (vars '()))
    (loop while stack do
      (let ((d (deref (pop stack))))
        (cond
          ((pvar-p d)
           (unless (gethash d seen-var)
             (setf (gethash d seen-var) t)
             (push d vars)))
          ((and (pcompound-p d) (not (gethash d seen-comp)))
           (setf (gethash d seen-comp) t)
           (let ((args (pcompound-args d)))
             (loop for i from (1- (pcompound-arity d)) downto 0 do
               (push (svref args i) stack)))))))
    (sort vars #'< :key #'pvar-id)))

(defun copy-term-preserving-var-order (term counter)
  "Copy TERM allocating fresh variables in ascending original `pvar-id' order."
  (let ((vmap (make-hash-table :test #'eq)))
    (dolist (v (collect-distinct-vars term))
      (setf (gethash v vmap) (make-pvar counter (pvar-name v))))
    (copy-term term counter vmap)))

(defun canonical-variant-key (term)
  "Return an `equal'-comparable canonical variant representation of TERM.
Unbound variables are numbered 0, 1, ... in left-to-right preorder, and when
multiple unbound variables occur, their relative `pvar-id' age order is included.
Traverses list spines iteratively and bounds non-list nesting and total nodes."
  (let ((vmap (make-hash-table :test #'eq))
        (vars-in-preorder '())
        (next 0)
        (nodes 0))
    (labels ((walk (x depth)
               (when (> depth 256)
                 (signal-prolog-error "Term nesting depth exceeded in variant key"))
               (incf nodes)
               (when (zerop (logand nodes 255))
                 (checkpoint))
               (when (> nodes *max-variant-key-nodes*)
                 (signal-prolog-error "Tabled term size exceeds variant key budget (~D nodes)"
                                      *max-variant-key-nodes*))
               (let ((d (deref x)))
                 (cond
                   ((pvar-p d)
                    (or (gethash d vmap)
                        (let ((idx (prog1 next (incf next))))
                          (push (cons d idx) vars-in-preorder)
                          (setf (gethash d vmap) (list :var idx)))))
                   ((pnil-p d) :pnil)
                   ((pcons-p d)
                    (let ((elems '())
                          (cur d))
                      (loop while (pcons-p cur) do
                        (push (walk (svref (pcompound-args cur) 0) (1+ depth)) elems)
                        (setf cur (deref (svref (pcompound-args cur) 1))))
                      (list :plist (nreverse elems) (walk cur (1+ depth)))))
                   ((pcompound-p d)
                    (cons (cons (pcompound-functor d) (pcompound-arity d))
                          (loop for arg across (pcompound-args d)
                                collect (walk arg (1+ depth)))))
                   (t d)))))
      (let ((key (walk term 0)))
        (if (> next 1)
            (let ((age-order (mapcar #'cdr
                                     (sort (copy-list vars-in-preorder) #'<
                                           :key (lambda (p) (pvar-id (car p)))))))
              (list :ordered key age-order))
            key)))))

;;;; Formatting and wire-safe serialization

(defparameter *max-wire-term-depth* 24
  "Maximum nesting depth when serializing Prolog terms over the kernel wire.")

(defun simple-atom-p (s)
  "Return true when string S can be printed as an unquoted Prolog atom."
  (and (plusp (length s))
       (char<= #\a (char s 0) #\z)
       (loop for ch across s
             always (or (char<= #\a ch #\z)
                        (char<= #\A ch #\Z)
                        (digit-char-p ch)
                        (char= ch #\_)))))

(defun write-quoted-atom (s stream)
  (write-char #\' stream)
  (loop for ch across s do
    (case ch
      (#\' (write-string "''" stream))
      (#\\ (write-string "\\\\" stream))
      (#\Newline (write-string "\\n" stream))
      (#\Tab (write-string "\\t" stream))
      (t (write-char ch stream))))
  (write-char #\' stream))

(defparameter *max-write-term-nodes* 512
  "Maximum total term nodes rendered per `write-term' call to bound DAG expansion.")

(defun write-term (term stream &optional (depth 0)
                                         (budget (make-array 1 :element-type 'fixnum
                                                               :initial-element *max-write-term-nodes*)))
  "Write human-readable ISO Prolog representation of TERM to STREAM (depth- and node-capped)."
  (when (> depth *max-wire-term-depth*)
    (write-string "..." stream)
    (return-from write-term nil))
  (let ((rem (decf (aref budget 0))))
    (when (minusp rem)
      (write-string "..." stream)
      (return-from write-term nil))
    (when (zerop (logand rem 255))
      (checkpoint)))
  (let ((d (deref term)))
    (cond
      ((pvar-p d)
       (format stream "~A_~D" (pvar-name d) (pvar-id d)))
      ((integerp d)
       (princ d stream))
      ((pnil-p d)
       (write-string "[]" stream))
      ((stringp d)
       (if (simple-atom-p d)
           (write-string d stream)
           (write-quoted-atom d stream)))
      ((pcons-p d)
       (write-char #\[ stream)
       (loop with cur = d
             with first = t
             for count from 0
             do (unless first (write-string ", " stream))
                (setf first nil)
                (when (or (>= count 64) (<= (aref budget 0) 0))
                  (write-string "..." stream)
                  (return))
                (write-term (svref (pcompound-args cur) 0) stream (1+ depth) budget)
                (let ((tail (deref (svref (pcompound-args cur) 1))))
                  (cond
                    ((pnil-p tail) (return))
                    ((pcons-p tail) (setf cur tail))
                    (t (write-string " | " stream)
                       (write-term tail stream (1+ depth) budget)
                       (return)))))
       (write-char #\] stream))
      ((pcompound-p d)
       (let ((f (pcompound-functor d)))
         (if (simple-atom-p f)
             (write-string f stream)
             (write-quoted-atom f stream)))
       (write-char #\( stream)
       (dotimes (i (pcompound-arity d))
         (when (plusp i) (write-string ", " stream))
         (when (<= (aref budget 0) 0)
           (write-string "..." stream)
           (return))
         (write-term (svref (pcompound-args d) i) stream (1+ depth) budget))
       (write-char #\) stream))
      (t (princ d stream)))))

(defun term-to-string (term)
  "Format dereferenced TERM as an ISO Prolog string."
  (with-output-to-string (out)
    (write-term term out)))

(defparameter *max-wire-term-nodes* 4096
  "Maximum total term nodes serialized per `term-to-wire' call to bound DAG expansion.")

(defun term-to-wire (term &optional (depth 0)
                                    (budget (make-array 1 :element-type 'fixnum
                                                          :initial-element *max-wire-term-nodes*)))
  "Convert dereferenced TERM into a wire-safe Lisp datum (no dotted pairs, depth- and node-capped)."
  (let ((rem (decf (aref budget 0))))
    (when (minusp rem)
      (return-from term-to-wire (list :truncated t)))
    (when (zerop (logand rem 255))
      (checkpoint)))
  (when (> depth *max-wire-term-depth*)
    (return-from term-to-wire (list :truncated t)))
  (let ((d (deref term)))
    (cond
      ((pvar-p d)
       (list :var (format nil "~A_~D" (pvar-name d) (pvar-id d))))
      ((integerp d) d)
      ((stringp d) d)
      ((pnil-p d) nil)
      ((pcons-p d)
       (let ((items '())
             (cur d)
             (tail-extra nil))
         (loop for count from 0
               do (when (or (>= count 1000) (<= (aref budget 0) 0))
                    (setf tail-extra (list :truncated t))
                    (return))
                  (push (term-to-wire (svref (pcompound-args cur) 0) (1+ depth) budget) items)
                  (let ((next (deref (svref (pcompound-args cur) 1))))
                    (cond
                      ((pnil-p next) (return))
                      ((pcons-p next) (setf cur next))
                      (t (setf tail-extra (term-to-wire next (1+ depth) budget))
                         (return)))))
         (if tail-extra
             (list :improper (nreverse items) tail-extra)
             (nreverse items))))
      ((pcompound-p d)
       (let ((out '()))
         (loop for arg across (pcompound-args d)
               do (when (<= (aref budget 0) 0)
                    (push (list :truncated t) out)
                    (return))
                  (push (term-to-wire arg (1+ depth) budget) out))
         (list :term (pcompound-functor d) (nreverse out))))
      (t (princ-to-string d)))))

;;;; Native S-expression Prolog codec

(defun sexp-var-name-p (sym)
  "Return variable name string when SYM denotes an S-expr logic variable (`?x' or `_')."
  (when (symbolp sym)
    (let ((name (symbol-name sym)))
      (cond
        ((or (string= name "_") (string= name "?")) "_")
        ((and (> (length name) 1) (char= (char name 0) #\?))
         (subseq name 1))
        (t nil)))))

(defun sexp-symbol-functor (sym)
  "Convert S-expr symbol SYM to a Prolog functor string."
  (cond
    ((stringp sym) sym)
    ((symbolp sym) (string-downcase (symbol-name sym)))
    (t (signal-syntax-error 0 0 "Expected functor symbol or string, got ~S" sym))))

(defun sexp-to-term (form var-table counter)
  "Convert S-expression FORM into a Prolog term, sharing variables via VAR-TABLE."
  (cond
    ((null form) *nil-term*)
    ((eq form t) "true")
    ((integerp form) form)
    ((stringp form) form)
    ((vectorp form)
     (plist-from-lisp (loop for item across form
                            collect (sexp-to-term item var-table counter))))
    ((symbolp form)
     (let ((vname (sexp-var-name-p form)))
       (if vname
           (if (string= vname "_")
               (make-pvar counter "_")
               (or (gethash vname var-table)
                   (setf (gethash vname var-table) (make-pvar counter vname))))
           (string-downcase (symbol-name form)))))
    ((consp form)
     (let ((head (first form)))
       (cond
         ((and (keywordp head) (string-equal (symbol-name head) "PROLOG-VAR")
               (= (length form) 2) (stringp (second form)))
          (let ((vname (second form)))
            (if (string= vname "_")
                (make-pvar counter "_")
                (or (gethash vname var-table)
                    (setf (gethash vname var-table) (make-pvar counter vname))))))
         ((and (symbolp head) (string-equal (symbol-name head) "LIST"))
          (plist-from-lisp (mapcar (lambda (x) (sexp-to-term x var-table counter))
                                   (rest form))))
         ((and (symbolp head) (string-equal (symbol-name head) "CONS") (= (length form) 3))
          (pcons (sexp-to-term (second form) var-table counter)
                 (sexp-to-term (third form) var-table counter)))
         ((and (symbolp head) (string-equal (symbol-name head) "NOT") (= (length form) 2))
          (make-pcompound "\\+" (sexp-to-term (second form) var-table counter)))
         ((and (symbolp head) (string-equal (symbol-name head) "CALL") (>= (length form) 2))
          (let ((f (sexp-symbol-functor (second form)))
                (args (mapcar (lambda (x) (sexp-to-term x var-table counter)) (cddr form))))
            (make-pcompound-vec f (coerce args 'simple-vector))))
         (t
          (let ((f (sexp-symbol-functor head))
                (args (mapcar (lambda (x) (sexp-to-term x var-table counter)) (rest form))))
            (make-pcompound-vec f (coerce args 'simple-vector)))))))
    (t (signal-syntax-error 0 0 "Unsupported S-expression Prolog datum: ~S" form))))

(defun sexp-to-clauses (forms &optional (counter (make-array 1 :element-type 'fixnum :initial-element 0)))
  "Convert S-expression rule/fact/directive FORMS into (VALUES CLAUSES DIRECTIVES)."
  (let ((clauses '())
        (directives '()))
    (dolist (form forms)
      (unless (consp form)
        (signal-syntax-error 0 0 "Clause S-expression must be a list, got ~S" form))
      (let* ((head (first form))
             (hname (if (symbolp head) (string-upcase (symbol-name head)) "")))
        (cond
          ((string= hname "TABLE")
           (unless (= (length form) 3)
             (signal-syntax-error 0 0 "(:table FUNCTOR ARITY) expects 2 arguments"))
           (let ((arity (third form)))
             (unless (and (integerp arity) (>= arity 0))
               (signal-syntax-error 0 0 "(:table FUNCTOR ARITY) requires nonnegative integer arity, got ~S" arity))
             (push (list :table (sexp-symbol-functor (second form)) arity) directives)))
          ((or (string= hname "RULE") (string= hname ":-"))
           (unless (>= (length form) 2)
             (signal-syntax-error 0 0 "Rule S-expression requires at least a head"))
           (let* ((vmap (make-hash-table :test #'equal))
                  (chead (sexp-to-term (second form) vmap counter))
                  (cbody (mapcar (lambda (g) (sexp-to-term g vmap counter)) (cddr form))))
             (unless (term-pred-key chead)
               (signal-syntax-error 0 0 "Rule head must be a callable atom or compound: ~S" (second form)))
             (push (make-pclause chead cbody) clauses)))
          ((string= hname "FACT")
           (unless (= (length form) 2)
             (signal-syntax-error 0 0 "(:fact HEAD) expects 1 argument"))
           (let* ((vmap (make-hash-table :test #'equal))
                  (chead (sexp-to-term (second form) vmap counter)))
             (unless (term-pred-key chead)
               (signal-syntax-error 0 0 "Fact head must be a callable atom or compound: ~S" (second form)))
             (push (make-pclause chead nil) clauses)))
          (t
           ;; Bare compound form treated as a unit fact.
           (let* ((vmap (make-hash-table :test #'equal))
                  (chead (sexp-to-term form vmap counter)))
             (unless (term-pred-key chead)
               (signal-syntax-error 0 0 "Clause head must be a callable atom or compound: ~S" form))
             (push (make-pclause chead nil) clauses))))))
    (values (nreverse clauses) (nreverse directives))))

(defun sexp-to-query (form &optional (counter (make-array 1 :element-type 'fixnum :initial-element 0)))
  "Convert S-expression query FORM into (VALUES GOALS NAMED-VAR-ALIST).
FORM may be a single goal `(pred ?x)' or `(:and G1 G2 ...)'."
  (let* ((vmap (make-hash-table :test #'equal))
         (goals
           (cond
             ((and (consp form) (symbolp (first form))
                   (string-equal (symbol-name (first form)) "AND"))
              (mapcar (lambda (g) (sexp-to-term g vmap counter)) (rest form)))
             (t
              (list (sexp-to-term form vmap counter)))))
         (vars '()))
    (maphash (lambda (name var)
               (unless (string= name "_")
                 (push (cons name var) vars)))
             vmap)
    (values goals (sort vars #'string< :key #'car))))
