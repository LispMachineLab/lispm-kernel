;;;; plan.lisp --- Typed algebraic Plan IR, pure rewrite passes, and parallel execution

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

;;; Formal model:
;;;   Surface S-expr -> Typed Plan AST -> Canonical AST -> Dedup/Coalesced Waves
;;;
;;; Every operator carries a typed input schema, output type, host, effect
;;; domain, and algebraic properties (:pure, :idempotent, :commutative,
;;; :cacheable, :batchable).  Pure compiler passes validate types and effects,
;;; apply associativity/identity/idempotence/fusion rewrites, and partition
;;; operations into conflict-free parallel waves executed across lispm-kernel
;;; worker pools with file-stamp and epoch cache validation.

(in-package #:lispm-kernel/plan)

;;;; Structured conditions

(define-condition plan-error (error)
  ((reason :initarg :reason :reader plan-error-reason :type string))
  (:report (lambda (c stream)
             (format stream "Plan error: ~A" (plan-error-reason c))))
  (:documentation "Base condition for all algebraic plan compilation and execution errors."))

(define-condition plan-syntax-error (plan-error)
  ((form :initarg :form :initform nil :reader plan-syntax-error-form))
  (:report (lambda (c stream)
             (format stream "Plan syntax error: ~A (form: ~S)"
                     (plan-error-reason c) (plan-syntax-error-form c))))
  (:documentation "Signaled when a surface S-expression is not a valid Plan IR form."))

(define-condition plan-type-error (plan-error)
  ((op :initarg :op :initform nil :reader plan-type-error-op)
   (field :initarg :field :initform nil :reader plan-type-error-field))
  (:report (lambda (c stream)
             (format stream "Plan type error~@[ in ~S~]~@[ (~S)~]: ~A"
                     (plan-type-error-op c)
                     (plan-type-error-field c)
                     (plan-error-reason c))))
  (:documentation "Signaled when a plan call violates its operator's type schema."))

(define-condition plan-effect-error (plan-error)
  ((left :initarg :left :initform nil :reader plan-effect-error-left)
   (right :initarg :right :initform nil :reader plan-effect-error-right))
  (:report (lambda (c stream)
             (format stream "Plan effect error: ~A" (plan-error-reason c))))
  (:documentation "Signaled when an algebraic or effect constraint is violated."))

;;;; Types & operator specifications

(deftype value-type-tag ()
  "Supported static schema types for operator arguments and return values."
  '(member :string :integer :pos-int :boolean :list :plist :any))

(deftype host-kind ()
  "Execution host for an operator."
  '(member :kernel :editor))

(deftype effect-kind ()
  "Effect classification controlling caching, barriers, and commutativity."
  '(member :pure :read-fs :write-fs :read-editor :write-editor :world))

(deftype algebra-prop ()
  "Algebraic laws an operator satisfies."
  '(member :pure :idempotent :commutative :cacheable :batchable))

(defstruct (arg-spec (:constructor make-arg-spec (key type &optional required))
                     (:copier nil))
  "Typed schema descriptor for one keyword argument of an operator."
  (key :value :type keyword :read-only t)
  (type :any :type value-type-tag :read-only t)
  (required nil :type boolean :read-only t))

(defstruct (op-spec (:constructor %make-op-spec) (:copier nil))
  "Immutable type and algebraic specification of a plan operator."
  (name :echo :type keyword :read-only t)
  (in-schema '() :type list :read-only t)
  (out-type :any :type value-type-tag :read-only t)
  (host :kernel :type host-kind :read-only t)
  (effect :pure :type effect-kind :read-only t)
  (algebra '() :type list :read-only t)
  (resource-fn nil :type (or null function) :read-only t)
  (merge-key-fn nil :type (or null function) :read-only t))

(defun make-op-spec (&key name in-schema (out-type :any) (host :kernel)
                          (effect :pure) algebra resource-fn merge-key-fn)
  "Construct a validated immutable `op-spec' proving its algebraic invariants."
  (check-type name keyword)
  (check-type out-type value-type-tag)
  (check-type host host-kind)
  (check-type effect effect-kind)
  (dolist (field in-schema)
    (check-type field arg-spec))
  (dolist (prop algebra)
    (check-type prop algebra-prop))
  (%make-op-spec :name name
                 :in-schema (copy-list in-schema)
                 :out-type out-type
                 :host host
                 :effect effect
                 :algebra (copy-list algebra)
                 :resource-fn resource-fn
                 :merge-key-fn merge-key-fn))

;;;; Semantic algebraic predicates

(declaim (ftype (function (op-spec) boolean)
                op-pure-p op-idempotent-p op-commutative-p op-cacheable-p op-batchable-p)
         (ftype (function (effect-kind) keyword) effect-domain)
         (ftype (function (effect-kind) boolean) effect-write-p effect-barrier-p))

(defun op-pure-p (spec)
  "Return true when operator SPEC is mathematically pure."
  (and (or (eq (op-spec-effect spec) :pure)
           (member :pure (op-spec-algebra spec) :test #'eq))
       t))

(defun op-idempotent-p (spec)
  "Return true when repeated identical invocations of SPEC can be deduplicated."
  (and (or (op-pure-p spec)
           (member :idempotent (op-spec-algebra spec) :test #'eq))
       t))

(defun op-commutative-p (spec)
  "Return true when SPEC commutes with non-conflicting peers."
  (and (or (op-pure-p spec)
           (member :commutative (op-spec-algebra spec) :test #'eq))
       t))

(defun op-cacheable-p (spec)
  "Return true when results of SPEC may be cached under stamp or epoch."
  (and (or (op-pure-p spec)
           (member :cacheable (op-spec-algebra spec) :test #'eq))
       t))

(defun op-batchable-p (spec)
  "Return true when compatible invocations of SPEC may be fused into a batch."
  (and (member :batchable (op-spec-algebra spec) :test #'eq)
       (not (null (op-spec-merge-key-fn spec)))))

(defun effect-domain (effect)
  "Return the state domain keyword impacted by EFFECT."
  (ecase effect
    (:pure :none)
    ((:read-fs :write-fs) :fs)
    ((:read-editor :write-editor) :editor)
    (:world :world)))

(defun effect-write-p (effect)
  "Return true when EFFECT mutates state."
  (and (member effect '(:write-fs :write-editor :world) :test #'eq) t))

(defun effect-barrier-p (effect)
  "Return true when EFFECT is an opaque global barrier."
  (eq effect :world))

(defun resources-overlap-p (res-a res-b)
  "Return true when resource keys RES-A and RES-B may alias."
  (or (null res-a)
      (null res-b)
      (eq res-a :all)
      (eq res-b :all)
      (equal res-a res-b)))

;;;; Typed Plan AST (closed ADT via defstruct :include)

(defstruct (plan-node (:constructor nil) (:copier nil))
  "Abstract root type of all Plan IR AST nodes.")

(defstruct (plan-call (:include plan-node)
                      (:constructor make-plan-call
                          (id op args &key canonical-key resource))
                      (:copier nil))
  "A single typed operator invocation."
  (id "" :type string :read-only t)
  (op :echo :type keyword :read-only t)
  (args '() :type list :read-only t)
  (canonical-key nil :type t :read-only t)
  (resource nil :type t :read-only t))

(defstruct (plan-par (:include plan-node)
                     (:constructor make-plan-par (children))
                     (:copier nil))
  "Applicative parallel composition of independent child plan nodes."
  (children '() :type list :read-only t))

(defstruct (plan-seq (:include plan-node)
                     (:constructor make-plan-seq (children))
                     (:copier nil))
  "Sequential (barrier-ordered) composition of child plan nodes."
  (children '() :type list :read-only t))

(defstruct (plan-batch (:include plan-node)
                       (:constructor make-plan-batch (op merge-group members))
                       (:copier nil))
  "Fused semigroup batch of compatible `plan-call' nodes."
  (op :read-file :type keyword :read-only t)
  (merge-group :default :type keyword :read-only t)
  (members '() :type list :read-only t))

(defstruct (plan-ref (:include plan-node)
                     (:constructor make-plan-ref (id target-id canonical-key))
                     (:copier nil))
  "Deduplicated reference resolving to the result of TARGET-ID."
  (id "" :type string :read-only t)
  (target-id "" :type string :read-only t)
  (canonical-key nil :type t :read-only t))

(defstruct (plan-arg-ref (:constructor make-plan-arg-ref (target-id &optional field))
                         (:copier nil))
  "Typed dataflow reference inside a call argument pointing to TARGET-ID's output."
  (target-id "" :type string :read-only t)
  (field nil :type (or null keyword) :read-only t))

(defun plan-arg-ref-sexp (ref)
  "Serialize `plan-arg-ref' REF to a wire-safe list key."
  (if (plan-arg-ref-field ref)
      (list :ref (plan-arg-ref-target-id ref) :field (plan-arg-ref-field ref))
      (list :ref (plan-arg-ref-target-id ref))))

(defun plan-call-dep-ids (call)
  "Return the list of unique target call IDs referenced by CALL's arguments."
  (let ((ids '()))
    (loop for (_k v) on (plan-call-args call) by #'cddr
          when (plan-arg-ref-p v)
            do (pushnew (plan-arg-ref-target-id v) ids :test #'string=))
    (nreverse ids)))

(defstruct (plan-wave (:constructor make-plan-wave (index items)) (:copier nil))
  "One conflict-free parallel execution wave."
  (index 0 :type (integer 0) :read-only t)
  (items '() :type list :read-only t))

(defstruct (compiled-plan (:constructor make-compiled-plan
                              (waves refs stats root))
                          (:copier nil))
  "Result of compiling a surface plan into scheduled parallel waves."
  (waves '() :type list :read-only t)
  (refs '() :type list :read-only t)
  (stats '() :type list :read-only t)
  (root "." :type string :read-only t))

;;;; Commutativity & conflict relations

(declaim (ftype (function (plan-call op-spec plan-call op-spec) boolean)
                calls-conflict-p calls-commute-p))

(defun calls-conflict-p (call-a spec-a call-b spec-b)
  "Return true when CALL-A and CALL-B cannot safely execute in parallel."
  (let ((eff-a (op-spec-effect spec-a))
        (eff-b (op-spec-effect spec-b)))
    (cond
      ((or (op-pure-p spec-a) (op-pure-p spec-b)) nil)
      ((or (effect-barrier-p eff-a) (effect-barrier-p eff-b)) t)
      ((not (eq (effect-domain eff-a) (effect-domain eff-b))) nil)
      ((and (not (effect-write-p eff-a)) (not (effect-write-p eff-b))) nil)
      (t (resources-overlap-p (plan-call-resource call-a)
                              (plan-call-resource call-b))))))

(defun calls-commute-p (call-a spec-a call-b spec-b)
  "Return true when CALL-A and CALL-B commute and may run concurrently."
  (not (calls-conflict-p call-a spec-a call-b spec-b)))

;;;; Path canonicalization & default operator registry

(defun normalize-plan-path (root raw)
  "Resolve RAW path against ROOT lexically without filesystem side effects."
  (let* ((base (if (and (stringp root) (plusp (length root))) root "."))
         (joined (if (and (plusp (length raw)) (char= (char raw 0) #\/))
                     raw
                     (if (string= base "/")
                         (concatenate 'string "/" raw)
                         (concatenate 'string (string-right-trim "/" base) "/" raw))))
         (abs-p (and (plusp (length joined)) (char= (char joined 0) #\/)))
         (stack '()))
    (loop for start = 0 then (and sep (1+ sep))
          for sep = (and start (position #\/ joined :start start))
          while start
          for seg = (subseq joined start sep)
          when (plusp (length seg))
            do (cond ((string= seg ".") nil)
                     ((string= seg "..")
                      (if (and stack (not (string= (first stack) "..")))
                          (pop stack)
                          (unless abs-p (push seg stack))))
                     (t (push seg stack))))
    (let ((out (format nil "~{~A~^/~}" (nreverse stack))))
      (cond ((and abs-p (string= out "")) "/")
            (abs-p (concatenate 'string "/" out))
            ((string= out "") ".")
            (t out)))))

(defun path-resource (args root)
  "Extract normalized `:path' resource from ARGS relative to ROOT."
  (let ((raw (getf args :path)))
    (if (stringp raw)
        (normalize-plan-path root raw)
        :all)))

(defun buffer-resource (args root)
  "Extract `:buffer' resource key from ARGS."
  (declare (ignore root))
  (or (getf args :buffer) :all))

(defun constant-merge-key (key)
  "Return a merge-key closure always returning KEY."
  (lambda (op args)
    (declare (ignore op args))
    key))

(defun build-default-op-registry ()
  "Construct the immutable default operator registry table keyed by keyword."
  (let ((table (make-hash-table :test #'eq)))
    (dolist (spec
             (list
              (make-op-spec
               :name :echo
               :in-schema (list (make-arg-spec :value :any t))
               :out-type :any
               :host :kernel
               :effect :pure
               :algebra '(:pure :idempotent :commutative :cacheable))
              (make-op-spec
               :name :read-file
               :in-schema (list (make-arg-spec :path :string t)
                                (make-arg-spec :offset :pos-int nil)
                                (make-arg-spec :limit :pos-int nil))
               :out-type :string
               :host :kernel
               :effect :read-fs
               :algebra '(:idempotent :commutative :cacheable :batchable)
               :resource-fn #'path-resource
               :merge-key-fn (constant-merge-key :kernel-read-file-batch))
              (make-op-spec
               :name :stat-file
               :in-schema (list (make-arg-spec :path :string t))
               :out-type :plist
               :host :kernel
               :effect :read-fs
               :algebra '(:idempotent :commutative :cacheable :batchable)
               :resource-fn #'path-resource
               :merge-key-fn (constant-merge-key :kernel-stat-batch))
              (make-op-spec
               :name :list-dir
               :in-schema (list (make-arg-spec :path :string t))
               :out-type :list
               :host :kernel
               :effect :read-fs
               :algebra '(:idempotent :commutative :cacheable)
               :resource-fn #'path-resource)
              (make-op-spec
               :name :search-files
               :in-schema (list (make-arg-spec :path :string nil)
                                (make-arg-spec :pattern :string t)
                                (make-arg-spec :glob :string nil)
                                (make-arg-spec :case-fold :boolean nil))
               :out-type :list
               :host :kernel
               :effect :read-fs
               :algebra '(:idempotent :commutative :cacheable)
               :resource-fn #'path-resource)
              (make-op-spec
               :name :read-buffer
               :in-schema (list (make-arg-spec :buffer :string t))
               :out-type :string
               :host :editor
               :effect :read-editor
               :algebra '(:idempotent :commutative :batchable)
               :resource-fn #'buffer-resource
               :merge-key-fn (constant-merge-key :editor-read-batch))
              (make-op-spec
               :name :list-buffers
               :in-schema '()
               :out-type :list
               :host :editor
               :effect :read-editor
               :algebra '(:idempotent :commutative :batchable)
               :merge-key-fn (constant-merge-key :editor-read-batch))
              (make-op-spec
               :name :edit-file
               :in-schema (list (make-arg-spec :path :string t)
                                (make-arg-spec :old :string t)
                                (make-arg-spec :new :string t))
               :out-type :boolean
               :host :editor
               :effect :write-fs
               :resource-fn #'path-resource)
              (make-op-spec
               :name :write-file
               :in-schema (list (make-arg-spec :path :string t)
                                (make-arg-spec :content :string t))
               :out-type :boolean
               :host :editor
               :effect :write-fs
               :resource-fn #'path-resource)
              (make-op-spec
               :name :edit-buffer
               :in-schema (list (make-arg-spec :buffer :string t)
                                (make-arg-spec :content :string t))
               :out-type :boolean
               :host :editor
               :effect :write-editor
               :resource-fn #'buffer-resource)
              (make-op-spec
               :name :run-shell
               :in-schema (list (make-arg-spec :command :string t)
                                (make-arg-spec :cwd :string nil))
               :out-type :plist
               :host :kernel
               :effect :world)
              (make-op-spec
               :name :eval-elisp
               :in-schema (list (make-arg-spec :code :string t))
               :out-type :any
               :host :editor
               :effect :world)))
      (setf (gethash (op-spec-name spec) table) spec))
    table))

(defvar *default-op-registry* (build-default-op-registry)
  "Default immutable operator registry for algebraic plans.")

(defun default-op-registry ()
  "Return the default operator registry hash-table."
  *default-op-registry*)

(defun find-op-spec (op &optional (registry *default-op-registry*))
  "Look up `op-spec' for keyword OP in REGISTRY, or NIL if absent."
  (and (keywordp op) (gethash op registry)))

;;;; Pass 1: Surface S-expression parser

(defun form-tag-p (sym expected-name)
  "Return true when SYM is a symbol whose name matches EXPECTED-NAME."
  (and (symbolp sym) (string-equal (symbol-name sym) expected-name)))

(defun normalize-keyword (sym)
  "Convert symbol SYM to a keyword in the KEYWORD package."
  (cond ((keywordp sym) sym)
        ((symbolp sym) (intern (string-upcase (symbol-name sym)) :keyword))
        (t (error 'plan-syntax-error
                  :form sym
                  :reason (format nil "Expected symbol or keyword, got ~S" sym)))))

(defun valid-plist-p (list)
  "Return true when LIST is a proper even-length list with keyword keys."
  (and (listp list)
       (loop for tail on list by #'cddr
             always (and (consp (cdr tail))
                         (symbolp (car tail))))))

(defun parse-arg-value (val)
  "Parse an argument value, recognizing `(ref TARGET-ID [:field KEY])' forms."
  (if (and (consp val) (form-tag-p (first val) "REF"))
      (let ((rest (rest val)))
        (unless (and (consp rest) (stringp (first rest)) (plusp (length (first rest))))
          (error 'plan-syntax-error
                 :form val
                 :reason "REF requires a non-empty string target ID"))
        (let ((target (first rest))
              (tail (rest rest)))
          (cond
            ((null tail) (make-plan-arg-ref target))
            ((and (= (length tail) 2) (form-tag-p (first tail) "FIELD"))
             (make-plan-arg-ref target (normalize-keyword (second tail))))
            (t
             (error 'plan-syntax-error
                    :form val
                    :reason "REF accepts only optional `:field KEY'")))))
      val))

(defun normalize-arg-plist (raw-args)
  "Convert RAW-ARGS plist to a fresh plist with keyword keys and parsed refs."
  (unless (valid-plist-p raw-args)
    (error 'plan-syntax-error
           :form raw-args
           :reason "Call arguments must be a proper key-value plist"))
  (loop for (k v) on raw-args by #'cddr
        append (list (normalize-keyword k) (parse-arg-value v))))

(defun parse-plan-node (sexp next-id-fn)
  "Parse surface SEXP into a typed `plan-node' using NEXT-ID-FN for call IDs."
  (unless (consp sexp)
    (error 'plan-syntax-error
           :form sexp
           :reason "Plan node must be a non-empty list"))
  (let ((head (first sexp))
        (tail (rest sexp)))
    (cond
      ((form-tag-p head "PAR")
       (make-plan-par (mapcar (lambda (child) (parse-plan-node child next-id-fn)) tail)))
      ((form-tag-p head "SEQ")
       (make-plan-seq (mapcar (lambda (child) (parse-plan-node child next-id-fn)) tail)))
      ((form-tag-p head "CALL")
       (unless (consp tail)
         (error 'plan-syntax-error :form sexp :reason "CALL requires an operator name"))
       (let* ((op (normalize-keyword (first tail)))
              (plist (normalize-arg-plist (rest tail)))
              (explicit-id (getf plist :id))
              (clean-args (loop for (k v) on plist by #'cddr
                                unless (eq k :id)
                                  append (list k v)))
              (id (cond ((and (stringp explicit-id) (plusp (length explicit-id)))
                         explicit-id)
                        ((null explicit-id) (funcall next-id-fn))
                        (t (error 'plan-syntax-error
                                  :form sexp
                                  :reason ":id must be a non-empty string")))))
         (make-plan-call id op clean-args)))
      (t
       (error 'plan-syntax-error
              :form sexp
              :reason (format nil "Unknown plan combinator ~S (expected par, seq, or call)" head))))))

(declaim (ftype (function (t) plan-node) parse-plan))

(defun parse-plan (sexp)
  "Parse surface S-expression SEXP into a typed `plan-node' AST."
  (let ((counter 0))
    (parse-plan-node sexp (lambda () (format nil "n~D" (incf counter))))))

;;;; Pass 2: Static type & schema checking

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
      (and (eq source-type :pos-int) (eq target-type :integer))))

(defun collect-call-specs (node registry table)
  "Populate TABLE mapping call ID -> (CALL . SPEC), rejecting unknown ops and duplicate IDs."
  (etypecase node
    (plan-call
     (let ((spec (find-op-spec (plan-call-op node) registry))
           (id (plan-call-id node)))
       (unless spec
         (error 'plan-type-error
                :op (plan-call-op node)
                :reason (format nil "Unknown operator ~S" (plan-call-op node))))
       (when (gethash id table)
         (error 'plan-type-error
                :op (plan-call-op node)
                :reason (format nil "Duplicate call id ~S" id)))
       (setf (gethash id table) (cons node spec))))
    (plan-par
     (dolist (child (plan-par-children node))
       (collect-call-specs child registry table)))
    (plan-seq
     (dolist (child (plan-seq-children node))
       (collect-call-specs child registry table)))
    (plan-batch
     (dolist (member (plan-batch-members node))
       (collect-call-specs member registry table)))
    (plan-ref nil)))

(defun check-dataflow-cycles (table)
  "Verify the dataflow reference graph in TABLE is acyclic."
  (let ((state (make-hash-table :test #'equal)))
    (labels ((visit (id)
               (case (gethash id state)
                 (:visiting
                  (error 'plan-type-error
                         :reason (format nil "Cyclic dataflow dependency involving ~S" id)))
                 (:visited nil)
                 (otherwise
                  (setf (gethash id state) :visiting)
                  (let ((entry (gethash id table)))
                    (when entry
                      (dolist (dep (plan-call-dep-ids (car entry)))
                        (visit dep))))
                  (setf (gethash id state) :visited)))))
      (maphash (lambda (id _entry)
                 (declare (ignore _entry))
                 (visit id))
               table))))

(defun check-call-schema (call spec &optional env)
  "Validate CALL's keyword arguments and dataflow refs against SPEC's input schema."
  (let ((args (plan-call-args call))
        (schema (op-spec-in-schema spec))
        (op (op-spec-name spec)))
    ;; Check required fields and declared field types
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
                         :reason (format nil "Unbound dataflow reference ~S" tid)))
                (let ((src-type (op-spec-out-type (cdr target))))
                  (if tfield
                      (unless (member src-type '(:plist :any) :test #'eq)
                        (error 'plan-type-error
                               :op op :field key
                               :reason (format nil "Cannot project :field ~S from non-plist output ~S of ~S"
                                               tfield src-type tid)))
                      (unless (type-assignable-p src-type (arg-spec-type field))
                        (error 'plan-type-error
                               :op op :field key
                               :reason (format nil "Output type ~S of ~S is not assignable to ~S (~S)"
                                               src-type tid key (arg-spec-type field)))))))
              (unless (value-matches-type-p val (arg-spec-type field))
                (error 'plan-type-error
                       :op op :field key
                       :reason (format nil "Expected ~S for ~S, got ~S"
                                       (arg-spec-type field) key val)))))))
    ;; Reject unknown fields
    (loop for (k nil) on args by #'cddr
          unless (find k schema :key #'arg-spec-key :test #'eq)
            do (error 'plan-type-error
                      :op op :field k
                      :reason (format nil "Unknown argument ~S for operator ~S" k op)))))

(declaim (ftype (function (plan-node &key (:registry hash-table)) plan-node) type-check-plan))

(defun type-check-plan (node &key (registry *default-op-registry*))
  "Verify every call, dataflow ref, and DAG acyclicity in NODE against REGISTRY."
  (let ((env (make-hash-table :test #'equal)))
    (collect-call-specs node registry env)
    (check-dataflow-cycles env)
    (maphash (lambda (_id entry)
               (declare (ignore _id))
               (check-call-schema (car entry) (cdr entry) env))
             env)
    node))

;;;; Pass 3: Canonicalization (associativity, identity, sorted args, normalized paths)

(defun canonicalize-call-args (args root)
  "Return a deterministically sorted plist for ARGS with normalized `:path' when present."
  (let ((pairs (loop for (k v) on args by #'cddr
                     collect (cons k (if (and (eq k :path) (stringp v))
                                         (normalize-plan-path root v)
                                         v)))))
    (loop for (k . v) in (sort (copy-list pairs) #'string< :key (lambda (p) (symbol-name (car p))))
          append (list k v))))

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

(declaim (ftype (function (plan-node &key (:root string) (:registry hash-table)) plan-node)
                canonicalize-plan))

(defun canonical-key-args (args)
  "Convert ARGS into a structural key plist with `plan-arg-ref' rendered as lists."
  (loop for (k v) on args by #'cddr
        append (list k (if (plan-arg-ref-p v) (plan-arg-ref-sexp v) v))))

(defun canonicalize-plan (node &key (root ".") (registry *default-op-registry*))
  "Normalize NODE by flattening associative combinators, sorting args, and computing keys."
  (etypecase node
    (plan-call
     (let* ((op (plan-call-op node))
            (spec (find-op-spec op registry))
            (canon-args (canonicalize-call-args (plan-call-args node) root))
            (res-fn (and spec (op-spec-resource-fn spec)))
            (resource (if res-fn (funcall res-fn canon-args root) :all))
            (key (cons op (canonical-key-args canon-args))))
       (make-plan-call (plan-call-id node) op canon-args
                       :canonical-key key
                       :resource resource)))
    (plan-par
     (let* ((mapped (mapcar (lambda (c) (canonicalize-plan c :root root :registry registry))
                            (plan-par-children node)))
            (flat (flatten-par-children mapped)))
       (if (= (length flat) 1)
           (first flat)
           (make-plan-par flat))))
    (plan-seq
     (let* ((mapped (mapcar (lambda (c) (canonicalize-plan c :root root :registry registry))
                            (plan-seq-children node)))
            (flat (flatten-seq-children mapped)))
       (if (= (length flat) 1)
           (first flat)
           (make-plan-seq flat))))
    (plan-batch node)
    (plan-ref node)))

;;;; Pass 4 & 5: Wave scheduling, CSE deduplication, and semigroup batch fusion

(defun invalidate-seen-for-call (seen call spec)
  "Remove entries from SEEN table invalidated by mutating CALL."
  (let ((eff (op-spec-effect spec)))
    (cond
      ((effect-barrier-p eff)
       ;; Global barrier invalidates all non-pure cached CSE bindings.
       (maphash (lambda (k entry)
                  (unless (op-pure-p (cdr entry))
                    (remhash k seen)))
                seen))
      ((effect-write-p eff)
       (let ((dom (effect-domain eff))
             (res (plan-call-resource call)))
         (maphash (lambda (k entry)
                    (let* ((prev-call (car entry))
                           (prev-spec (cdr entry)))
                      (when (and (not (op-pure-p prev-spec))
                                 (eq (effect-domain (op-spec-effect prev-spec)) dom)
                                 (resources-overlap-p res (plan-call-resource prev-call)))
                        (remhash k seen))))
                  seen))))))

(defun call-conflicts-with-wave-p (call spec wave-calls registry)
  "Return true when CALL conflicts with any call already placed in WAVE-CALLS."
  (some (lambda (other)
          (calls-conflict-p call spec other (find-op-spec (plan-call-op other) registry)))
        wave-calls))

(defun topo-sort-calls (calls)
  "Topologically sort CALLS so every dataflow producer precedes its consumers."
  (let ((by-id (make-hash-table :test #'equal))
        (visited (make-hash-table :test #'equal))
        (ordered '()))
    (dolist (c calls)
      (setf (gethash (plan-call-id c) by-id) c))
    (labels ((emit (c)
               (let ((id (plan-call-id c)))
                 (unless (gethash id visited)
                   (setf (gethash id visited) t)
                   (dolist (dep-id (plan-call-dep-ids c))
                     (let ((dep (gethash dep-id by-id)))
                       (when dep (emit dep))))
                   (push c ordered)))))
      (dolist (c calls)
        (emit c)))
    (nreverse ordered)))

(defun schedule-par-calls (calls registry strict-par)
  "Partition parallel CALLS into ordered conflict-free and dependency-respecting waves."
  (let ((sorted (topo-sort-calls calls))
        (waves '())
        (wave-of-id (make-hash-table :test #'equal)))
    (dolist (call sorted)
      (let* ((spec (find-op-spec (plan-call-op call) registry))
             (deps (plan-call-dep-ids call))
             (min-wave (loop for dep in deps
                             for dw = (gethash dep wave-of-id)
                             maximize (if dw (1+ dw) 0)))
             (placed nil))
        ;; In strict-par mode, any non-dependency effect conflict inside PAR signals plan-effect-error.
        (when strict-par
          (dolist (w waves)
            (dolist (other w)
              (when (and (not (member (plan-call-id other) deps :test #'string=))
                         (calls-conflict-p call spec other (find-op-spec (plan-call-op other) registry)))
                (error 'plan-effect-error
                       :left call :right other
                       :reason (format nil "Conflicting operations ~S and ~S inside strict par"
                                       (plan-call-op other) (plan-call-op call)))))))
        ;; Place into earliest wave >= min-wave where CALL conflicts with no member
        ;; and no later wave conflicts with CALL.
        (loop for tail on waves
              for idx from 0
              for wave-calls = (first tail)
              for later-conflict = (some (lambda (later-w)
                                           (call-conflicts-with-wave-p call spec later-w registry))
                                         (rest tail))
              when (and (>= idx min-wave)
                        (not later-conflict)
                        (not (call-conflicts-with-wave-p call spec wave-calls registry)))
                do (setf (first tail) (append wave-calls (list call))
                         (gethash (plan-call-id call) wave-of-id) idx
                         placed t)
                   (return))
        (unless placed
          (let ((new-idx (length waves)))
            (setf waves (append waves (list (list call)))
                  (gethash (plan-call-id call) wave-of-id) new-idx)))))
    waves))

(defun linearize-to-raw-waves (node registry strict-par)
  "Lower canonical NODE into a list of conflict-free call lists."
  (etypecase node
    (plan-call (list (list node)))
    (plan-seq
     (mapcan (lambda (child) (linearize-to-raw-waves child registry strict-par))
             (plan-seq-children node)))
    (plan-par
     (let ((children (plan-par-children node)))
       (if (every #'plan-call-p children)
           (schedule-par-calls children registry strict-par)
           ;; Mixed par containing nested seqs: linearize each branch and merge wave-by-wave.
           (let ((all-calls (mapcan (lambda (c)
                                      (apply #'append (linearize-to-raw-waves c registry strict-par)))
                                    children)))
             (schedule-par-calls all-calls registry strict-par)))))
    (plan-batch (list (copy-list (plan-batch-members node))))
    (plan-ref '())))

(defun coalesce-wave-calls (calls registry)
  "Fuse `:batchable' calls in CALLS sharing a merge-group into `plan-batch' nodes.
Returns (values ITEMS MERGED-COUNT)."
  (let ((groups (make-hash-table :test #'equal))
        (order '())
        (merged 0))
    (dolist (call calls)
      (let* ((spec (find-op-spec (plan-call-op call) registry))
             (mkey (and (op-batchable-p spec)
                        (funcall (op-spec-merge-key-fn spec)
                                 (plan-call-op call)
                                 (plan-call-args call)))))
        (if mkey
            (let ((bucket-key (cons (plan-call-op call) mkey)))
              (unless (gethash bucket-key groups)
                (push (cons :group bucket-key) order))
              (push call (gethash bucket-key groups)))
            (push (cons :single call) order))))
    (let ((items
            (loop for entry in (nreverse order)
                  collect (if (eq (car entry) :single)
                              (cdr entry)
                              (let* ((bkey (cdr entry))
                                     (members (nreverse (gethash bkey groups))))
                                (if (> (length members) 1)
                                    (progn
                                      (incf merged (1- (length members)))
                                      (make-plan-batch (car bkey) (cdr bkey) members))
                                    (first members)))))))
      (values items merged))))

(declaim (ftype (function (t &key (:root string) (:registry hash-table) (:strict-par boolean))
                          compiled-plan)
                compile-plan))

(defun compile-plan (sexp &key (root ".") (registry *default-op-registry*) (strict-par nil))
  "Compile surface SEXP into a typed, deduplicated, batched, wave-scheduled `compiled-plan'."
  (let* ((ast (parse-plan sexp))
         (checked (type-check-plan ast :registry registry))
         (canon (canonicalize-plan checked :root root :registry registry))
         (raw-waves (linearize-to-raw-waves canon registry strict-par))
         (seen (make-hash-table :test #'equal))
         (refs '())
         (final-waves '())
         (original-calls 0)
         (deduped 0)
         (merged 0)
         (wave-idx 0))
    (dolist (wave-calls raw-waves)
      (let ((kept '()))
        (dolist (call wave-calls)
          (incf original-calls)
          (let* ((spec (find-op-spec (plan-call-op call) registry))
                 (ckey (plan-call-canonical-key call))
                 (prior (and (op-idempotent-p spec) (gethash ckey seen))))
            (if prior
                (progn
                  (incf deduped)
                  (push (make-plan-ref (plan-call-id call)
                                       (plan-call-id (car prior))
                                       ckey)
                        refs))
                (progn
                  (invalidate-seen-for-call seen call spec)
                  (when (op-idempotent-p spec)
                    (setf (gethash ckey seen) (cons call spec)))
                  (push call kept)))))
        (setf kept (nreverse kept))
        (when kept
          (multiple-value-bind (items wave-merged)
              (coalesce-wave-calls kept registry)
            (incf merged wave-merged)
            (push (make-plan-wave wave-idx items) final-waves)
            (incf wave-idx)))))
    (let ((waves (nreverse final-waves))
          (all-refs (nreverse refs)))
      (make-compiled-plan
       waves
       all-refs
       (list :original-calls original-calls
             :deduped deduped
             :merged merged
             :waves (length waves))
       root))))

;;;; S-expression serialization (wire-safe for Emacs)

(defun plan-item-to-sexp (item)
  "Serialize executable wave ITEM (`plan-call' or `plan-batch') to a wire-safe plist."
  (etypecase item
    (plan-call
     (list :kind :call
           :id (plan-call-id item)
           :op (plan-call-op item)
           :args (canonical-key-args (plan-call-args item))
           :resource (plan-call-resource item)))
    (plan-batch
     (list :kind :batch
           :op (plan-batch-op item)
           :merge-group (plan-batch-merge-group item)
           :members (mapcar #'plan-item-to-sexp (plan-batch-members item))))))

(defun compiled-plan-to-sexp (plan)
  "Serialize COMPILED-PLAN to a plain plist readable by Emacs."
  (list :root (compiled-plan-root plan)
        :stats (compiled-plan-stats plan)
        :refs (mapcar (lambda (r)
                        (list :id (plan-ref-id r)
                              :target-id (plan-ref-target-id r)))
                      (compiled-plan-refs plan))
        :waves (mapcar (lambda (w)
                         (list :index (plan-wave-index w)
                               :items (mapcar #'plan-item-to-sexp (plan-wave-items w))))
                       (compiled-plan-waves plan))))
