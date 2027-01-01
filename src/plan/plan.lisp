;;;; plan.lisp --- Typed algebraic Plan IR, effect rows, and surface parser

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
;;;   Pure computation (`call') is syntactically distinct from effectful
;;;   operations (`perform').  Every node carries a statically inferred
;;;   Effect Row (a sorted set of `effect-kind' keywords).  Isolation
;;;   primitives (`pure', `allow') enforce static capability bounds, and
;;;   effect handlers (`handle') discharge effects from the outer row.

(in-package #:lispm-kernel/plan)

(defun format-diagnostic-value (val &optional (max-chars 200))
  "Format VAL into a bounded single-line string without allocating unbounded nested text."
  (labels ((bound-val (x depth)
             (cond
               ((integerp x)
                (if (> (integer-length x) 128)
                    (format nil "#<integer ~D bits>" (integer-length x))
                    x))
               ((stringp x)
                (let ((cap (if (zerop depth) max-chars 48)))
                  (if (> (length x) cap)
                      (format nil "~A... (~D chars)" (subseq x 0 cap) (length x))
                      x)))
               ((>= depth 4) '|...|)
               ((consp x)
                (loop for cell = x then (cdr cell)
                      for n from 0
                      while (consp cell)
                      if (>= n 8)
                        collect '|...| into acc and do (return acc)
                      else
                        collect (bound-val (car cell) (1+ depth)) into acc
                      finally (return (if cell
                                          (nconc acc (bound-val cell (1+ depth)))
                                          acc))))
               ((and (vectorp x) (not (stringp x)))
                (let* ((len (length x))
                       (take (min len 8))
                       (out (make-array (if (> len 8) 9 take))))
                  (dotimes (i take)
                    (setf (aref out i) (bound-val (aref x i) (1+ depth))))
                  (when (> len 8)
                    (setf (aref out 8) '|...|))
                  out))
               (t x))))
    (let* ((*print-length* 8)
           (*print-level* 4)
           (*print-pretty* nil)
           (*print-lines* 1)
           (s (format nil "~S" (bound-val val 0))))
      (if (> (length s) (+ max-chars 32))
          (concatenate 'string (subseq s 0 (+ max-chars 29)) "...")
          s))))

;;;; Structured conditions

(define-condition plan-error (error)
  ((reason :initarg :reason :reader plan-error-reason :type string))
  (:report (lambda (c stream)
             (format stream "Plan error: ~A" (plan-error-reason c))))
  (:documentation "Base condition for all algebraic plan compilation and execution errors."))

(define-condition plan-syntax-error (plan-error)
  ((form :initarg :form :initform nil :reader plan-syntax-error-form))
  (:report (lambda (c stream)
             (format stream "Plan syntax error: ~A (form: ~A)"
                     (plan-error-reason c)
                     (format-diagnostic-value (plan-syntax-error-form c)))))
  (:documentation "Signaled when a surface S-expression is not a valid Plan IR form."))

(define-condition plan-type-error (plan-error)
  ((op :initarg :op :initform nil :reader plan-type-error-op)
   (field :initarg :field :initform nil :reader plan-type-error-field))
  (:report (lambda (c stream)
             (format stream "Plan type error~@[ in ~S~]~@[ (~S)~]: ~A"
                     (plan-type-error-op c)
                     (plan-type-error-field c)
                     (plan-error-reason c))))
  (:documentation "Signaled when a plan violates its static type or dataflow schema."))

(define-condition plan-effect-error (plan-error)
  ((left :initarg :left :initform nil :reader plan-effect-error-left)
   (right :initarg :right :initform nil :reader plan-effect-error-right))
  (:report (lambda (c stream)
             (format stream "Plan effect error: ~A" (plan-error-reason c))))
  (:documentation "Signaled when an algebraic or effect-isolation constraint is violated."))

(define-condition plan-budget-error (plan-effect-error)
  ()
  (:report (lambda (c stream)
             (format stream "Plan budget error: ~A" (plan-error-reason c))))
  (:documentation "Signaled when a plan exceeds its wire-byte budget (not caught by recovery)."))

(define-condition plan-continuation-error (plan-effect-error)
  ()
  (:report (lambda (c stream)
             (format stream "Plan continuation error: ~A" (plan-error-reason c))))
  (:documentation "Signaled when continuation provenance, linearity, or resolution validation fails."))

(define-condition plan-snapshot-stale-error (plan-effect-error)
  ()
  (:report (lambda (c stream)
             (format stream "Plan snapshot stale error: ~A" (plan-error-reason c))))
  (:documentation "Signaled when filesystem observations drift across a suspended continuation."))

(define-condition plan-validation-error (plan-error)
  ()
  (:report (lambda (c stream)
             (format stream "Plan validation error: ~A" (plan-error-reason c))))
  (:documentation "Signaled when an operator spec or plan argument fails validation."))

;;;; Types & operator specifications

(deftype value-type-tag ()
  "Supported static schema types for operator arguments and return values."
  '(member :string :integer :pos-int :boolean :list :plist :any))

(deftype host-kind ()
  "Execution host for an operator."
  '(member :kernel :editor))

(deftype effect-kind ()
  "Effect classification controlling isolation, caching, barriers, and commutativity."
  '(member :pure :read-fs :write-fs :read-editor :write-editor :world :llm :human))

(deftype wave-kind ()
  "Execution category of a scheduled wave."
  '(member :compute :suspend :control))

(deftype handler-strategy ()
  "Built-in algebraic effect handler strategies."
  '(member :stage-patch :overlay :mock))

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
  (merge-key-fn nil :type (or null function) :read-only t)
  (suspendable nil :type boolean :read-only t))

(defun make-op-spec (&key name in-schema (out-type :any) (host :kernel)
                          (effect :pure) algebra resource-fn merge-key-fn suspendable)
  "Construct a validated immutable `op-spec' proving its algebraic invariants."
  (check-type name keyword)
  (check-type out-type value-type-tag)
  (check-type host host-kind)
  (check-type effect effect-kind)
  (let ((seen-keys '()))
    (dolist (field in-schema)
      (check-type field arg-spec)
      (let ((k (arg-spec-key field)))
        (when (eq k :id)
          (error 'plan-validation-error
                 :reason (format nil "Operator ~S cannot declare reserved input schema key :id" name)))
        (when (member k seen-keys :test #'eq)
          (error 'plan-validation-error
                 :reason (format nil "Operator ~S declares duplicate input schema key ~S" name k)))
        (push k seen-keys))))
  (dolist (prop algebra)
    (check-type prop algebra-prop))
  (when (and (member :pure algebra :test #'eq)
             (not (eq effect :pure)))
    (error 'plan-validation-error
           :reason (format nil "Operator ~S declares :pure algebra with non-pure effect ~S"
                           name effect)))
  (when suspendable
    (when (eq effect :pure)
      (error 'plan-validation-error
             :reason (format nil "Suspendable operator ~S cannot have :pure effect" name)))
    (dolist (bad '(:pure :idempotent :cacheable :batchable))
      (when (member bad algebra :test #'eq)
        (error 'plan-validation-error
               :reason (format nil "Suspendable operator ~S cannot declare ~S algebra" name bad)))))
  (%make-op-spec :name name
                 :in-schema (copy-list in-schema)
                 :out-type out-type
                 :host host
                 :effect effect
                 :algebra (copy-list algebra)
                 :resource-fn resource-fn
                 :merge-key-fn merge-key-fn
                 :suspendable (and suspendable t)))

(defun schemas-compatible-p (schema-a schema-b)
  "Return true when input schemas SCHEMA-A and SCHEMA-B declare the same unique keys, types, and required flags."
  (and (= (length schema-a) (length schema-b))
       (every (lambda (a)
                (let ((b (find (arg-spec-key a) schema-b :key #'arg-spec-key :test #'eq)))
                  (and b
                       (eq (arg-spec-type a) (arg-spec-type b))
                       (eq (arg-spec-required a) (arg-spec-required b)))))
              schema-a)))

;;;; Semantic algebraic predicates & Effect Row set algebra

(declaim (ftype (function (op-spec) boolean)
                op-pure-p op-idempotent-p op-commutative-p op-cacheable-p
                op-batchable-p op-suspendable-p)
         (ftype (function (effect-kind) keyword) effect-domain)
         (ftype (function (effect-kind) boolean) effect-write-p effect-barrier-p effect-host-p)
         (ftype (function (list) boolean) effect-row-empty-p)
         (ftype (function (list list) boolean) effect-row-subset-p)
         (ftype (function (list list) list) effect-row-union)
         (ftype (function (list effect-kind) list) effect-row-remove))

(defun op-pure-p (spec)
  "Return true when operator SPEC is mathematically pure."
  (and (or (eq (op-spec-effect spec) :pure)
           (member :pure (op-spec-algebra spec) :test #'eq))
       t))

(defun op-idempotent-p (spec)
  "Return true when repeated identical invocations of SPEC can be deduplicated or retried."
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

(defun op-suspendable-p (spec)
  "Return true when operator SPEC yields to an outer host effect handler."
  (and (op-spec-suspendable spec) t))

(defun effect-domain (effect)
  "Return the state domain keyword impacted by EFFECT."
  (ecase effect
    (:pure :none)
    ((:read-fs :write-fs) :fs)
    ((:read-editor :write-editor) :editor)
    (:world :world)
    (:llm :host-llm)
    (:human :host-human)))

(defun effect-write-p (effect)
  "Return true when EFFECT mutates state."
  (and (member effect '(:write-fs :write-editor :world) :test #'eq) t))

(defun effect-barrier-p (effect)
  "Return true when EFFECT is an opaque global barrier."
  (eq effect :world))

(defun effect-host-p (effect)
  "Return true when EFFECT delegates to an interactive host handler (`:llm' or `:human')."
  (and (member effect '(:llm :human) :test #'eq) t))

(defun path-prefix-p (dir path)
  "Return true when PATH equals DIR or is a strict descendant of DIR."
  (and (stringp dir) (stringp path)
       (or (and (string= dir "/") (plusp (length path)) (char= (char path 0) #\/))
           (and (string= dir ".") (plusp (length path)) (char/= (char path 0) #\/))
           (string= dir path)
           (let ((dlen (length dir)))
             (and (> (length path) dlen)
                  (string= dir path :end2 dlen)
                  (char= (char path dlen) #\/))))))

(defun path-absolute-p (path)
  "Return true when PATH is an absolute filesystem path string."
  (and (stringp path) (plusp (length path)) (char= (char path 0) #\/)))

(defun resource-path-string (res)
  "Extract the underlying path string from filesystem resource RES, or nil."
  (cond ((stringp res) res)
        ((and (consp res) (eq (car res) :prefix) (stringp (cadr res))) (cadr res))
        (t nil)))

(defvar *plan-fs-id-cache* nil
  "Optional per-compile hash table mapping path strings to `(DEV . INODE)' or `:missing'.")

(defmacro with-plan-fs-id-cache ((&key fresh) &body body)
  "Execute BODY with `*plan-fs-id-cache*' bound to a per-pass hash table.
When FRESH evaluates to non-nil, always bind a new hash table instead of
reusing any enclosing cache."
  `(let ((*plan-fs-id-cache* (if ,fresh
                                 (make-hash-table :test #'equal)
                                 (or *plan-fs-id-cache*
                                     (make-hash-table :test #'equal)))))
     ,@body))

(defparameter *plan-max-path-bytes* 4096
  "Maximum permitted byte length of a single normalized plan path argument.")

(defparameter *plan-max-overlay-entries* 1024
  "Maximum number of entries permitted in one `:overlay' handler config.")

(defparameter *plan-max-overlay-key-bytes* (* 1 1024 1024)
  "Maximum aggregate UTF-8 byte length of normalized keys across overlay indices in one plan.")

(defun resolve-disk-path-with-ancestor (path)
  "Resolve existing symlink aliases in PATH using native namestrings, walking up ancestors.
Returns `:dangling' when PATH or an ancestor is a dangling symlink or exceeds 32 hops."
  (checkpoint)
  (if (not (stringp path))
      path
      (let ((cache-key (and *plan-fs-id-cache* (cons :res path))))
        (when cache-key
          (multiple-value-bind (hit found-p) (gethash cache-key *plan-fs-id-cache*)
            (when found-p
              (return-from resolve-disk-path-with-ancestor hit))))
        (let ((result
                (let* ((trimmed (string-right-trim "/" path))
                       (cur (if (or (zerop (length trimmed)) (char= (char trimmed 0) #\/))
                                (if (zerop (length trimmed)) "/" trimmed)
                                (let ((cwd (ignore-errors (sb-posix:getcwd))))
                                  (if (and (stringp cwd) (plusp (length cwd)))
                                      (cond ((string= trimmed ".") (string-right-trim "/" cwd))
                                            ((string= cwd "/") (concatenate 'string "/" trimmed))
                                            (t (concatenate 'string (string-right-trim "/" cwd) "/" trimmed)))
                                      trimmed))))
                       (suffix '())
                       (hops 0))
                  (when (string= cur "") (setf cur "/"))
                  (loop
                    (checkpoint)
                    (incf hops)
                    (when (> hops 32)
                      (return :dangling))
                    (when (and (lispm-kernel/files:symlink-path-p cur)
                               (null (lispm-kernel/files:file-stamp cur :follow t)))
                      (return :dangling))
                    (let* ((pn (ignore-errors (sb-ext:parse-native-namestring cur)))
                           (real (and pn (ignore-errors (probe-file pn)))))
                      (when real
                        (let ((base (string-right-trim "/" (sb-ext:native-namestring real))))
                          (return
                            (if suffix
                                (if (string= base "")
                                    (format nil "/~{~A~^/~}" suffix)
                                    (format nil "~A/~{~A~^/~}" base suffix))
                                (if (string= base "") "/" base))))))
                    (let ((slash (position #\/ cur :from-end t)))
                      (unless slash
                        ;; Resolve implicit current-directory ancestor for missing relative paths.
                        (let* ((cwd-pn (ignore-errors (probe-file #p".")))
                               (base (and cwd-pn
                                          (string-right-trim "/" (sb-ext:native-namestring cwd-pn))))
                               (tail (if (and (plusp (length cur)) (string/= cur "."))
                                         (cons cur suffix)
                                         suffix)))
                          (return
                            (if base
                                (if tail
                                    (if (string= base "")
                                        (format nil "/~{~A~^/~}" tail)
                                        (format nil "~A/~{~A~^/~}" base tail))
                                    (if (string= base "") "/" base))
                                path))))
                      (let ((part (subseq cur (1+ slash)))
                            (parent (if (zerop slash) "/" (subseq cur 0 slash))))
                        (when (string= parent cur)
                          (return path))
                        (when (plusp (length part))
                          (push part suffix))
                        (setf cur parent)))))))
          (when cache-key
            (setf (gethash cache-key *plan-fs-id-cache*) result))
          result))))

(defun resolve-disk-resource (res)
  "Resolve existing filesystem symlink aliases in RES, including ancestors of new paths."
  (cond ((stringp res)
         (let ((resolved (resolve-disk-path-with-ancestor res)))
           (if (eq resolved :dangling) :all resolved)))
        ((and (consp res) (eq (car res) :prefix) (stringp (cadr res)))
         (let ((resolved (resolve-disk-path-with-ancestor (cadr res))))
           (if (eq resolved :dangling) :all (list :prefix resolved))))
        (t res)))

(declaim (ftype (function (t t &key (:collapse-dotdot t) (:expand-home t)) string) normalize-plan-path)
         (ftype (function (t) t) strip-trailing-slash))

(defun anchor-path-to-cwd (path)
  "Convert relative PATH to an absolute path anchored at resolved process cwd, or nil."
  (when (stringp path)
    (let ((trimmed (strip-trailing-slash path)))
      (if (path-absolute-p trimmed)
          trimmed
          (let* ((raw-cwd (ignore-errors (sb-posix:getcwd)))
                 (cwd (and (stringp raw-cwd) (resolve-disk-path-with-ancestor raw-cwd))))
            (when (and (stringp cwd) (path-absolute-p cwd))
              (cond ((string= trimmed ".") cwd)
                    ((string= cwd "/") (concatenate 'string "/" trimmed))
                    (t (concatenate 'string (string-right-trim "/" cwd) "/" trimmed)))))))))

(defun cached-lstat-entry (path)
  "Return cached lstat classification for PATH: `:missing', `:other', `(:link . TARGET)', or `:link-err'."
  (let ((cache-key (and *plan-fs-id-cache* (cons :lstat path))))
    (when cache-key
      (multiple-value-bind (hit found-p) (gethash cache-key *plan-fs-id-cache*)
        (when found-p
          (return-from cached-lstat-entry hit))))
    (let* ((st (lispm-kernel/files:file-stamp path :follow nil))
           (entry (cond
                    ((null st) :missing)
                    ((eq (lispm-kernel/files:stamp-kind st) :symlink)
                     (let ((target (lispm-kernel/files:readlink-path path)))
                       (if (stringp target)
                           (cons :link target)
                           :link-err)))
                    (t :other))))
      (when cache-key
        (setf (gethash cache-key *plan-fs-id-cache*) entry))
      entry)))

(defun collect-symlink-traversal-deps (path)
  "Return absolute intermediate symlink and target paths traversed while resolving PATH, or `:all' on loop."
  (when (stringp path)
    (let ((cache-key (and *plan-fs-id-cache* (cons :sym-deps path))))
      (when cache-key
        (multiple-value-bind (hit found-p) (gethash cache-key *plan-fs-id-cache*)
          (when found-p
            (return-from collect-symlink-traversal-deps hit))))
      (let* ((cur-path (anchor-path-to-cwd path))
             (deps (if cur-path '() :all))
             (hops 0))
        (when cur-path
          (block walk
            (loop
              (checkpoint)
              (let ((segs (remove-if (lambda (s) (zerop (length s)))
                                     (loop for start = 0 then (and sep (1+ sep))
                                           for sep = (and start (position #\/ cur-path :start start))
                                           while start
                                           collect (subseq cur-path start sep))))
                    (path-stack '("/"))
                    (expanded nil)
                    (step-count 0))
                (loop for tail on segs
                      for seg = (car tail)
                      do (when (zerop (logand (incf step-count) 63))
                           (checkpoint))
                         (cond
                           ((string= seg ".") nil)
                           ((string= seg "..")
                            (when (cdr path-stack)
                              ;; Record the traversed directory discarded by `..' so removing/renaming it conflicts.
                              (pushnew (car path-stack) deps :test #'string=)
                              (pop path-stack)))
                           (t
                            (let* ((parent (car path-stack))
                                   (cur (if (string= parent "/")
                                            (concatenate 'string "/" seg)
                                            (concatenate 'string parent "/" seg)))
                                   (entry (cached-lstat-entry cur)))
                              (push cur path-stack)
                              (cond
                                ((eq entry :missing)
                                 ;; If subsequent segments include `..`, creating CUR (e.g. via mkdir -p)
                                 ;; changes whether traversal succeeds; record CUR as a missing-dir dependency.
                                 (when (member ".." (cdr tail) :test #'string=)
                                   (pushnew (cons :missing-dir cur) deps :test #'equal))
                                 ;; Ancestor does not exist; stop probing deeper components.
                                 (return-from walk))
                                ((eq entry :link-err)
                                 (setf deps :all)
                                 (return-from walk))
                                ((and (consp entry) (eq (car entry) :link))
                                 (incf hops)
                                 (when (> hops 32)
                                   (setf deps :all)
                                   (return-from walk))
                                 (pushnew cur deps :test #'string=)
                                 ;; Do NOT collapse `..' before inspecting intermediate symlinks in TARGET.
                                 (let* ((target (cdr entry))
                                        (raw-target
                                          (if (path-absolute-p target)
                                              target
                                              (if (string= parent "/")
                                                  (concatenate 'string "/" target)
                                                  (concatenate 'string parent "/" target))))
                                        (rest-segs (cdr tail)))
                                   (unless (or (search "/../" raw-target)
                                               (and (>= (length raw-target) 3)
                                                    (string= raw-target "/.."
                                                             :start1 (- (length raw-target) 3))))
                                     (pushnew (strip-trailing-slash
                                               (normalize-plan-path "/" raw-target))
                                              deps :test #'string=))
                                   (setf cur-path
                                         (if rest-segs
                                             (format nil "~A/~{~A~^/~}"
                                                     (string-right-trim "/" raw-target)
                                                     rest-segs)
                                             raw-target)
                                         expanded t))
                                 (return)))))))
                (unless expanded
                  (return-from walk))))))
        (let ((result (if (eq deps :all) :all (nreverse deps))))
          (when cache-key
            (setf (gethash cache-key *plan-fs-id-cache*) result))
          result)))))

(defun symlink-deps-overlap-resource-p (deps res)
  "Return true when mutating RES may invalidate DEPS (ancestors or missing-dir subtrees)."
  (cond
    ((null deps) nil)
    ((eq deps :all) t)
    ((or (null res) (eq res :all)) t)
    (t
     (let ((rp (anchor-path-to-cwd (resource-path-string res))))
       (if (not (stringp rp))
           t
           (some (lambda (dep)
                   (if (and (consp dep) (eq (car dep) :missing-dir))
                       (let ((dir (cdr dep)))
                         (or (path-prefix-p rp dir)
                             (path-prefix-ci-p rp dir)
                             (path-prefix-p dir rp)
                             (path-prefix-ci-p dir rp)))
                       (or (path-prefix-p rp dep)
                           (path-prefix-ci-p rp dep))))
                 deps))))))

(defun resolve-parent-lexical-path (path)
  "Resolve PATH's parent directory on disk while preserving its original final component."
  (let ((cache-key (and *plan-fs-id-cache* (cons :parent-lex path))))
    (when cache-key
      (multiple-value-bind (hit found-p) (gethash cache-key *plan-fs-id-cache*)
        (when found-p
          (return-from resolve-parent-lexical-path hit))))
    (let* ((trimmed (string-right-trim "/" path))
           (slash (position #\/ trimmed :from-end t))
           (result
             (if (null slash)
                 (let ((resolved-cwd (resolve-disk-path-with-ancestor ".")))
                   (cond ((not (stringp resolved-cwd)) :all)
                         ((or (zerop (length trimmed)) (string= trimmed ".")) resolved-cwd)
                         ((string= resolved-cwd "/") (concatenate 'string "/" trimmed))
                         (t (concatenate 'string (string-right-trim "/" resolved-cwd) "/" trimmed))))
                 (let* ((parent (if (zerop slash) "/" (subseq trimmed 0 slash)))
                        (base (subseq trimmed (1+ slash)))
                        (resolved-parent (resolve-disk-path-with-ancestor parent)))
                   (if (not (stringp resolved-parent))
                       :all
                       (if (string= resolved-parent "/")
                           (concatenate 'string "/" base)
                           (concatenate 'string (string-right-trim "/" resolved-parent) "/" base)))))))
      (when cache-key
        (setf (gethash cache-key *plan-fs-id-cache*) result))
      result)))

(defun resolve-parent-lexical-resource (res)
  "Resolve parent directories in filesystem resource RES while keeping the final entry name."
  (cond ((stringp res) (resolve-parent-lexical-path res))
        ((and (consp res) (eq (car res) :prefix) (stringp (cadr res)))
         (let ((rp (resolve-parent-lexical-path (cadr res))))
           (if (eq rp :all) :all (list :prefix rp))))
        (t res)))

(defun cached-file-dev-inode (path)
  "Return `(DEV . INODE)' for existing PATH or `:missing', using `*plan-fs-id-cache*' when bound."
  (if *plan-fs-id-cache*
      (multiple-value-bind (val found-p) (gethash path *plan-fs-id-cache*)
        (if found-p
            val
            (let* ((st (file-stamp path :follow t))
                   (id (if st (cons (stamp-device st) (stamp-inode st)) :missing)))
              (setf (gethash path *plan-fs-id-cache*) id))))
      (let ((st (file-stamp path :follow t)))
        (if st (cons (stamp-device st) (stamp-inode st)) :missing))))

(defun same-existing-file-p (path-a path-b)
  "Return true when PATH-A and PATH-B both exist and share device and inode (hard links)."
  (when (and (stringp path-a) (stringp path-b))
    (let ((ia (cached-file-dev-inode path-a))
          (ib (cached-file-dev-inode path-b)))
      (and (consp ia) (consp ib) (equal ia ib)))))

(defun probe-file-dev-inode (path)
  "Return `(DEV . INO)' or `:missing' for PATH, caching up to 256 KiB of probed prefixes."
  (if *plan-fs-id-cache*
      (multiple-value-bind (val found-p) (gethash path *plan-fs-id-cache*)
        (if found-p
            val
            (let* ((st (file-stamp path :follow t))
                   (id (if st (cons (stamp-device st) (stamp-inode st)) :missing))
                   (used (gethash :probe-prefix-bytes *plan-fs-id-cache* 0))
                   (cost (+ 64 (string-storage-bytes path))))
              (when (<= (+ used cost) 262144)
                (setf (gethash :probe-prefix-bytes *plan-fs-id-cache*) (+ used cost)
                      (gethash path *plan-fs-id-cache*) id))
              id)))
      (let ((st (file-stamp path :follow t)))
        (if st (cons (stamp-device st) (stamp-inode st)) :missing))))

(defun nearest-existing-ancestor-identity (path)
  "Return `((DEV . INO) . SUFFIX-SEGMENTS)' for the nearest existing ancestor of PATH, `:overflow' if
traversal exceeds 128 components, or nil."
  (when (stringp path)
    (let ((cache-key (and *plan-fs-id-cache* (cons :ancestor-id path))))
      (when cache-key
        (multiple-value-bind (hit found-p) (gethash cache-key *plan-fs-id-cache*)
          (when found-p
            (return-from nearest-existing-ancestor-identity hit))))
      (let* ((anchored (anchor-path-to-cwd path))
             (cur (if (and (stringp anchored) (plusp (length anchored)))
                      (let ((trimmed (string-right-trim "/" anchored)))
                        (if (zerop (length trimmed)) "/" trimmed))
                      nil))
             (suffix '())
             (steps 0)
             (result nil))
        (when cur
          (loop
            (when (zerop (logand steps 31))
              (checkpoint))
            (when (>= steps 128)
              (setf result :overflow)
              (return))
            (incf steps)
            (let ((id (probe-file-dev-inode cur)))
              (when (consp id)
                (setf result (cons id suffix))
                (return)))
            (when (string= cur "/")
              (return))
            (let ((slash (position #\/ cur :from-end t)))
              (unless slash
                (return))
              (push (subseq cur (1+ slash)) suffix)
              (setf cur (if (zerop slash) "/" (subseq cur 0 slash))))))
        (when cache-key
          (setf (gethash cache-key *plan-fs-id-cache*) result))
        result))))

(defun existing-ancestor-dev-inodes (path)
  "Return a list of `(DEV . INO)' pairs for all existing ancestors of PATH (inclusive),
or `:overflow' if traversal exceeds 128 components."
  (when (stringp path)
    (let ((cache-key (and *plan-fs-id-cache* (cons :ancestor-set path))))
      (when cache-key
        (multiple-value-bind (hit found-p) (gethash cache-key *plan-fs-id-cache*)
          (when found-p
            (return-from existing-ancestor-dev-inodes hit))))
      (let* ((anchored (anchor-path-to-cwd path))
             (cur (if (and (stringp anchored) (plusp (length anchored)))
                      (let ((trimmed (string-right-trim "/" anchored)))
                        (if (zerop (length trimmed)) "/" trimmed))
                      nil))
             (ids '())
             (steps 0)
             (overflow nil))
        (when cur
          (loop
            (when (zerop (logand steps 31))
              (checkpoint))
            (when (>= steps 128)
              (setf overflow t)
              (return))
            (incf steps)
            (let ((id (probe-file-dev-inode cur)))
              (when (consp id)
                (pushnew id ids :test #'equal)))
            (when (string= cur "/")
              (return))
            (let ((slash (position #\/ cur :from-end t)))
              (unless slash
                (return))
              (setf cur (if (zerop slash) "/" (subseq cur 0 slash))))))
        (let ((result (if overflow :overflow ids)))
          (when cache-key
            (setf (gethash cache-key *plan-fs-id-cache*) result))
          result)))))

(defun suffix-prefix-ci-p (prefix suffix)
  "Return true when path segment list PREFIX is a case/Unicode-folded prefix of SUFFIX."
  (and (<= (length prefix) (length suffix))
       (every (lambda (p s) (string= (path-fold-key p) (path-fold-key s)))
              prefix suffix)))

(defun same-disk-target-or-prefix-p (path-a path-b)
  "Return boolean true when PATH-A and PATH-B alias on disk via hard links, bind mounts,
or aliased existing parent directories (including nonexistent leaf targets)."
  (and (stringp path-a) (stringp path-b)
       (let ((anc-a (nearest-existing-ancestor-identity path-a))
             (anc-b (nearest-existing-ancestor-identity path-b)))
         (cond
           ((or (eq anc-a :overflow) (eq anc-b :overflow)) t)
           ((and (consp anc-a) (consp anc-b))
            (let ((id-a (car anc-a))
                  (suf-a (cdr anc-a))
                  (id-b (car anc-b))
                  (suf-b (cdr anc-b)))
              (and (or (and (equal id-a id-b)
                            (or (member ".." suf-a :test #'string=)
                                (member ".." suf-b :test #'string=)
                                (suffix-prefix-ci-p suf-a suf-b)
                                (suffix-prefix-ci-p suf-b suf-a)))
                       (and (null suf-a)
                            (let ((ancs-b (existing-ancestor-dev-inodes path-b)))
                              (or (eq ancs-b :overflow)
                                  (member id-a ancs-b :test #'equal))))
                       (and (null suf-b)
                            (let ((ancs-a (existing-ancestor-dev-inodes path-a)))
                              (or (eq ancs-a :overflow)
                                  (member id-b ancs-a :test #'equal)))))
                   t)))
           (t nil)))))

(defun volatile-pseudo-path-p (path)
  "Return true when PATH or its resolved target lies under `/proc', `/sys', or `/dev'."
  (labels ((pseudo-p (p)
             (and (stringp p)
                  (or (path-prefix-p "/proc" p)
                      (path-prefix-p "/sys" p)
                      (path-prefix-p "/dev" p)))))
    (and (stringp path)
         (or (pseudo-p path)
             (let ((resolved (resolve-disk-path-with-ancestor path)))
               (and (stringp resolved) (pseudo-p resolved)))))))

(defun path-fold-key (s)
  "Return full Unicode case-folded and NFD-normalized key for filesystem path string S."
  (let ((cache-key (and *plan-fs-id-cache* (cons :fold s))))
    (when cache-key
      (multiple-value-bind (hit found-p) (gethash cache-key *plan-fs-id-cache*)
        (when found-p
          (return-from path-fold-key hit))))
    (let ((folded
            (if (every (lambda (ch) (< (char-code ch) 128)) s)
                (string-downcase s)
                (sb-unicode:normalize-string
                 (sb-unicode:casefold (sb-unicode:normalize-string s :nfd))
                 :nfd))))
      (when cache-key
        (setf (gethash cache-key *plan-fs-id-cache*) folded))
      folded)))

(defun path-prefix-ci-p (prefix path)
  "Case- and Unicode-normalization-insensitive counterpart of `path-prefix-p'."
  (and (stringp prefix) (stringp path)
       (let ((p (path-fold-key (string-right-trim "/" prefix)))
             (q (path-fold-key (string-right-trim "/" path))))
         (or (string= p q)
             (and (plusp (length p))
                  (> (length q) (length p))
                  (string= p q :end2 (length p))
                  (char= (char q (length p)) #\/))))))

(defun resources-overlap-p (res-a res-b &key check-disk (fs-p check-disk))
  "Return true when resource keys RES-A and RES-B may alias.
When FS-P is non-nil, applies filesystem absolute-vs-relative and pure lexical
case/Unicode-folding alias rules (without probing disk).
When CHECK-DISK is non-nil, also checks device/inode hard links on disk."
  (let ((pa (resource-path-string res-a))
        (pb (resource-path-string res-b)))
    (cond
      ((or (null res-a) (null res-b) (eq res-a :all) (eq res-b :all)) t)
      ;; Conservatively treat relative vs absolute filesystem paths as potentially aliasing.
      ((and fs-p pa pb (not (eq (path-absolute-p pa) (path-absolute-p pb)))) t)
      ((and (consp res-a) (eq (car res-a) :prefix)
            (consp res-b) (eq (car res-b) :prefix))
       (or (path-prefix-p (cadr res-a) (cadr res-b))
           (path-prefix-p (cadr res-b) (cadr res-a))
           (and fs-p
                (or (path-prefix-ci-p (cadr res-a) (cadr res-b))
                    (path-prefix-ci-p (cadr res-b) (cadr res-a))))
           (and check-disk
                (same-disk-target-or-prefix-p (cadr res-a) (cadr res-b)))))
      ((and (consp res-a) (eq (car res-a) :prefix))
       (or (path-prefix-p (cadr res-a) res-b)
           (and fs-p (stringp res-b)
                (or (path-prefix-p res-b (cadr res-a))
                    (path-prefix-ci-p (cadr res-a) res-b)
                    (path-prefix-ci-p res-b (cadr res-a))))
           (and check-disk (same-disk-target-or-prefix-p (cadr res-a) res-b))))
      ((and (consp res-b) (eq (car res-b) :prefix))
       (or (path-prefix-p (cadr res-b) res-a)
           (and fs-p (stringp res-a)
                (or (path-prefix-p res-a (cadr res-b))
                    (path-prefix-ci-p (cadr res-b) res-a)
                    (path-prefix-ci-p res-a (cadr res-b))))
           (and check-disk (same-disk-target-or-prefix-p (cadr res-b) res-a))))
      (t (or (equal res-a res-b)
             (and fs-p (stringp res-a) (stringp res-b)
                  (or (path-prefix-p res-a res-b)
                      (path-prefix-p res-b res-a)
                      (path-prefix-ci-p res-a res-b)
                      (path-prefix-ci-p res-b res-a)))
             (and check-disk (same-disk-target-or-prefix-p res-a res-b)))))))

(defun canonical-effect-row (effects)
  "Return a fresh sorted deduplicated Effect Row excluding `:pure'."
  (let ((unique '()))
    (dolist (e effects)
      (unless (eq e :pure)
        (pushnew e unique :test #'eq)))
    (sort unique #'string< :key #'symbol-name)))

(defun effect-row-empty-p (row)
  "Return true when Effect Row ROW contains no effects."
  (null row))

(defun effect-row-subset-p (sub super)
  "Return true when every effect in SUB is permitted by SUPER."
  (every (lambda (e) (member e super :test #'eq)) sub))

(defun effect-row-union (row-a row-b)
  "Return the canonical union of Effect Rows ROW-A and ROW-B."
  (canonical-effect-row (append row-a row-b)))

(defun effect-row-remove (row effect)
  "Return ROW with EFFECT discharged."
  (remove effect row :test #'eq))

;;;; Typed Plan AST (closed ADT via defstruct :include)

(defstruct (plan-node (:constructor nil) (:copier nil))
  "Abstract root type of all Plan IR AST nodes.")

(defstruct (plan-call (:include plan-node)
                      (:constructor make-plan-call
                          (id op args &key canonical-key resource lexical-resource effectful handlers))
                      (:copier nil))
  "A single typed operator invocation (`call' when pure, `perform' when effectful)."
  (id "" :type string :read-only t)
  (op :echo :type keyword :read-only t)
  (args '() :type list :read-only t)
  (canonical-key nil :type t :read-only t)
  (resource nil :type t :read-only t)
  (lexical-resource nil :type t :read-only t)
  (effectful nil :type boolean :read-only t)
  (handlers '() :type list :read-only t))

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

(defstruct (plan-pure (:include plan-node)
                      (:constructor make-plan-pure (body))
                      (:copier nil))
  "Static purity assertion: requires eff(BODY) = empty."
  (body nil :type plan-node :read-only t))

(defstruct (plan-allow (:include plan-node)
                       (:constructor make-plan-allow (effects body))
                       (:copier nil))
  "Static capability sandbox: requires eff(BODY) subset of EFFECTS."
  (effects '() :type list :read-only t)
  (body nil :type plan-node :read-only t))

(defstruct (plan-handle (:include plan-node)
                        (:constructor make-plan-handle (effect strategy config body))
                        (:copier nil))
  "Algebraic effect handler discharging EFFECT from BODY's outer effect row."
  (effect :write-fs :type effect-kind :read-only t)
  (strategy :stage-patch :type handler-strategy :read-only t)
  (config nil :type t :read-only t)
  (body nil :type plan-node :read-only t))

(defstruct (plan-retry (:include plan-node)
                       (:constructor make-plan-retry (max-attempts body &optional compiled-body))
                       (:copier nil))
  "Idempotent retry combinator statically requiring idempotent descendants."
  (max-attempts 2 :type (integer 1 16) :read-only t)
  (body nil :type plan-node :read-only t)
  (compiled-body nil :type t :read-only t))

(defstruct (plan-fallback (:include plan-node)
                          (:constructor make-plan-fallback
                              (primary backup &optional compiled-primary compiled-backup))
                          (:copier nil))
  "Recovery combinator running BACKUP if PRIMARY fails; requires rollback-safe PRIMARY."
  (primary nil :type plan-node :read-only t)
  (backup nil :type plan-node :read-only t)
  (compiled-primary nil :type t :read-only t)
  (compiled-backup nil :type t :read-only t))

(defstruct (plan-branch (:include plan-node)
                        (:constructor make-plan-branch
                            (id predicate then-branch else-branch then-return else-return
                             &optional compiled-then compiled-else (out-type :any) may-suspend))
                        (:copier nil))
  "Selective Applicative conditional with explicit arm return bindings and static over-approximation."
  (id "" :type string :read-only t)
  (predicate nil :type list :read-only t)
  (then-branch nil :type plan-node :read-only t)
  (else-branch nil :type plan-node :read-only t)
  (then-return nil :type plan-arg-ref :read-only t)
  (else-return nil :type plan-arg-ref :read-only t)
  (compiled-then nil :type t :read-only t)
  (compiled-else nil :type t :read-only t)
  (out-type :any :type value-type-tag)
  (may-suspend nil :type boolean :read-only t))

(defstruct (plan-splice (:include plan-node)
                        (:constructor make-plan-splice
                            (id source-ref allowed-effects imports
                             &key (out-type :any) handlers))
                        (:copier nil))
  "Monotonically attenuated dynamic sub-plan spliced from a resumed value."
  (id "" :type string :read-only t)
  (source-ref nil :type plan-arg-ref :read-only t)
  (allowed-effects '() :type list :read-only t)
  (imports '() :type list :read-only t)
  (out-type :any :type value-type-tag :read-only t)
  (handlers '() :type list :read-only t))

(defstruct (plan-batch (:include plan-node)
                       (:constructor make-plan-batch (op merge-group members))
                       (:copier nil))
  "Fused semigroup batch of compatible `plan-call' nodes."
  (op :read-file :type keyword :read-only t)
  (merge-group :default :type t :read-only t)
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

(defstruct (plan-wave (:constructor make-plan-wave (index items &optional (kind :compute))) (:copier nil))
  "One conflict-free parallel execution wave."
  (index 0 :type (integer 0) :read-only t)
  (items '() :type list :read-only t)
  (kind :compute :type wave-kind :read-only t))

(defstruct (compiled-plan (:constructor make-compiled-plan
                              (waves refs stats root &optional effect-row registry strict-par fs-assumptions canonical-digest))
                          (:copier nil))
  "Result of compiling a surface plan into scheduled parallel waves."
  (waves '() :type list :read-only t)
  (waves-vec (coerce waves 'simple-vector) :type simple-vector :read-only t)
  (refs '() :type list :read-only t)
  (stats '() :type list :read-only t)
  (root "." :type string :read-only t)
  (effect-row '() :type list :read-only t)
  (registry nil :type (or null hash-table) :read-only t)
  (strict-par nil :type boolean :read-only t)
  (fs-assumptions '() :type list :read-only t)
  (canonical-digest nil :type (or null string) :read-only t))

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

;;;; Commutativity & conflict relations

(declaim (ftype (function (plan-call op-spec plan-call op-spec) boolean)
                calls-conflict-p calls-commute-p))

(defun effective-call-effect (call spec)
  "Return the effective effect of CALL after lexical `:mock' handler discharge."
  (let* ((eff (op-spec-effect spec))
         (handler (find eff (plan-call-handlers call) :key #'first :test #'eq)))
    (if (and handler (eq (second handler) :mock))
        :pure
        eff)))

(defun calls-conflict-p (call-a spec-a call-b spec-b)
  "Return true when CALL-A and CALL-B cannot safely execute in parallel."
  (let* ((eff-a (effective-call-effect call-a spec-a))
         (eff-b (effective-call-effect call-b spec-b))
         (handled-a (find eff-a (plan-call-handlers call-a) :key #'first :test #'eq))
         (handled-b (find eff-b (plan-call-handlers call-b) :key #'first :test #'eq))
         (editor-fs-write-a
           (and (eq eff-a :write-fs) (eq (op-spec-host spec-a) :editor) (not handled-a)))
         (editor-fs-write-b
           (and (eq eff-b :write-fs) (eq (op-spec-host spec-b) :editor) (not handled-b))))
    (cond
      ((or (eq eff-a :pure) (eq eff-b :pure)
           (op-pure-p spec-a) (op-pure-p spec-b))
       nil)
      ((or (effect-barrier-p eff-a) (effect-barrier-p eff-b)) t)
      ;; Unhandled editor-hosted file writes can mutate visiting buffers in the :editor domain.
      ((or (and editor-fs-write-a (eq (effect-domain eff-b) :editor))
           (and editor-fs-write-b (eq (effect-domain eff-a) :editor)))
       t)
      ((not (eq (effect-domain eff-a) (effect-domain eff-b))) nil)
      ((and (not (effect-write-p eff-a)) (not (effect-write-p eff-b))) nil)
      ;; Emacs indirect buffers can alias distinct buffer names; editor writes conflict with any editor access.
      ((eq (effect-domain eff-a) :editor) t)
      (t (let* ((is-fs (eq (effect-domain eff-a) :fs))
                (disk-p (and is-fs (not handled-a) (not handled-b)))
                (lex-a (or (plan-call-lexical-resource call-a) (plan-call-resource call-a)))
                (lex-b (or (plan-call-lexical-resource call-b) (plan-call-resource call-b))))
           (if disk-p
               (let ((res-a (plan-call-resource call-a))
                     (res-b (plan-call-resource call-b))
                     (par-a (resolve-parent-lexical-resource lex-a))
                     (par-b (resolve-parent-lexical-resource lex-b))
                     (sdeps-a (collect-symlink-traversal-deps (resource-path-string lex-a)))
                     (sdeps-b (collect-symlink-traversal-deps (resource-path-string lex-b))))
                 (or (resources-overlap-p res-a res-b :check-disk t :fs-p is-fs)
                     (resources-overlap-p lex-a lex-b :check-disk nil :fs-p is-fs)
                     (resources-overlap-p par-a par-b :check-disk nil :fs-p is-fs)
                     (resources-overlap-p par-a res-b :check-disk nil :fs-p is-fs)
                     (resources-overlap-p res-a par-b :check-disk nil :fs-p is-fs)
                     (symlink-deps-overlap-resource-p sdeps-a res-b)
                     (symlink-deps-overlap-resource-p sdeps-a lex-b)
                     (symlink-deps-overlap-resource-p sdeps-a par-b)
                     (symlink-deps-overlap-resource-p sdeps-b res-a)
                     (symlink-deps-overlap-resource-p sdeps-b lex-a)
                     (symlink-deps-overlap-resource-p sdeps-b par-a)))
               (flet ((collapse-lex-res (res)
                        (if (not is-fs)
                            res
                            (let ((ck (and *plan-fs-id-cache* (cons :collapse-lex res))))
                              (when ck
                                (multiple-value-bind (hit found-p) (gethash ck *plan-fs-id-cache*)
                                  (when found-p
                                    (return-from collapse-lex-res hit))))
                              (let ((collapsed
                                      (cond
                                        ((stringp res)
                                         (strip-trailing-slash
                                          (normalize-plan-path "." res :collapse-dotdot t)))
                                        ((and (consp res) (eq (car res) :prefix) (stringp (cadr res)))
                                         (list :prefix
                                               (strip-trailing-slash
                                                (normalize-plan-path "." (cadr res) :collapse-dotdot t))))
                                        (t res))))
                                (when ck
                                  (setf (gethash ck *plan-fs-id-cache*) collapsed))
                                collapsed)))))
                 (resources-overlap-p (collapse-lex-res lex-a)
                                      (collapse-lex-res lex-b)
                                      :check-disk nil
                                      :fs-p is-fs))))))))

(defun calls-commute-p (call-a spec-a call-b spec-b)
  "Return true when CALL-A and CALL-B commute and may run concurrently."
  (not (calls-conflict-p call-a spec-a call-b spec-b)))

;;;; Path canonicalization & default operator registry

(defparameter *plan-max-clone-nodes* 131072
  "Maximum cons cells and vector elements copied in a single `clone-plan-value' call.")

(defparameter *plan-max-clone-bytes* (* 16 1024 1024)
  "Maximum approximate bytes copied in a single `clone-plan-value' call.")

(defparameter *plan-max-clone-depth* 64
  "Maximum nesting depth allowed in `clone-plan-value' (aligned with wire depth limit).")

(defvar *plan-clone-budget-nodes* nil
  "Optional 1-element cons `(REMAINING)' bounding aggregate `clone-plan-value' nodes.")

(defvar *plan-clone-budget-bytes* nil
  "Optional 1-element cons `(REMAINING)' bounding aggregate `clone-plan-value' bytes.")

(defun string-storage-bytes (s)
  "Return approximate heap byte size of string S (1 byte/char for base-string, 4 for general string)."
  (* (length s) (if (typep s 'base-string) 1 4)))

(defun clone-plan-value (datum &key (max-nodes *plan-max-clone-nodes*)
                                    (max-bytes *plan-max-clone-bytes*)
                                    (max-depth *plan-max-clone-depth*))
  "Return a deep copy of mutable list, string, and vector structure in DATUM.
Signals `plan-syntax-error' on circular lists or vectors, and `plan-budget-error'
when expanding shared structure exceeds MAX-NODES, MAX-BYTES, or MAX-DEPTH.
Traverses list tails iteratively so flat lists do not consume stack proportional to length."
  (flet ((charge-shared (dn db)
           (when (and *plan-clone-budget-nodes*
                      (< (- (car *plan-clone-budget-nodes*) dn) 0))
             (error 'plan-budget-error
                    :reason "Aggregate plan value cloning exceeds maximum node budget"))
           (when (and *plan-clone-budget-bytes*
                      (< (- (car *plan-clone-budget-bytes*) db) 0))
             (error 'plan-budget-error
                    :reason "Aggregate plan value cloning exceeds maximum byte budget"))
           (when *plan-clone-budget-nodes*
             (decf (car *plan-clone-budget-nodes*) dn))
           (when *plan-clone-budget-bytes*
             (decf (car *plan-clone-budget-bytes*) db))))
    (cond
      ((stringp datum)
       (let ((sb (string-storage-bytes datum)))
         (when (and max-bytes (> sb max-bytes))
           (error 'plan-budget-error
                  :reason (format nil "Plan value string exceeds ~D-byte clone budget" max-bytes)))
         (charge-shared 1 (+ 16 sb)))
       (copy-seq datum))
      ((plan-arg-ref-p datum)
       (make-plan-arg-ref
        (clone-plan-value (plan-arg-ref-target-id datum)
                          :max-nodes max-nodes :max-bytes max-bytes :max-depth max-depth)
        (plan-arg-ref-field datum)))
      ((not (or (consp datum) (vectorp datum))) datum)
      (t
       (let ((active (make-hash-table :test #'eq))
             (nodes 0)
             (bytes 0))
         (labels ((refund-shared (dn db)
                    (when *plan-clone-budget-nodes*
                      (incf (car *plan-clone-budget-nodes*) dn))
                    (when *plan-clone-budget-bytes*
                      (incf (car *plan-clone-budget-bytes*) db)))
                  (charge (dn db)
                    (incf nodes dn)
                    (incf bytes db)
                    (when (or (and max-nodes (> nodes max-nodes))
                              (and max-bytes (> bytes max-bytes)))
                      (decf nodes dn)
                      (decf bytes db)
                      (error 'plan-budget-error
                             :reason "Plan value expansion exceeds maximum clone budget"))
                    (charge-shared dn db))
                  (refund (dn db)
                    (decf nodes dn)
                    (decf bytes db)
                    (refund-shared dn db))
                  (clone-rec (x depth)
                  (when (and max-depth (> depth max-depth))
                    (error 'plan-budget-error
                           :reason (format nil "Plan value nesting exceeds maximum depth ~D" max-depth)))
                  (cond
                    ((plan-arg-ref-p x)
                     (let ((committed nil))
                       (charge 1 32)
                       (unwind-protect
                            (let ((tid (clone-rec (plan-arg-ref-target-id x) (1+ depth))))
                              (setf committed t)
                              (make-plan-arg-ref tid (plan-arg-ref-field x)))
                         (unless committed
                           (refund 1 32)))))
                    ((stringp x)
                     (charge 1 (+ 16 (string-storage-bytes x)))
                     (copy-seq x))
                    ((vectorp x)
                     (when (gethash x active)
                       (error 'plan-syntax-error
                              :form nil
                              :reason "Circular vector payload is not permitted in Plan IR"))
                     (let ((n (length x)))
                       (charge (1+ n) (+ 16 (* 8 n)))
                       (setf (gethash x active) t)
                       (unwind-protect
                            (let ((out (make-array n)))
                              (dotimes (i n out)
                                (setf (aref out i) (clone-rec (aref x i) (1+ depth)))))
                         (remhash x active))))
                    ((consp x)
                     (let ((visited-cells '()))
                       (unwind-protect
                            (progn
                              (when (gethash x active)
                                (error 'plan-syntax-error
                                       :form nil
                                       :reason "Circular list payload is not permitted in Plan IR"))
                              (setf (gethash x active) t)
                              (push x visited-cells)
                              (let* ((head
                                       (let ((committed nil))
                                         (charge 1 16)
                                         (unwind-protect
                                              (let ((head-val (clone-rec (car x) (1+ depth))))
                                                (setf committed t)
                                                (cons head-val nil))
                                           (unless committed
                                             (refund 1 16)))))
                                     (tail head)
                                     (cur (cdr x)))
                                (loop while (consp cur)
                                      do (when (gethash cur active)
                                           (error 'plan-syntax-error
                                                  :form nil
                                                  :reason "Circular list payload is not permitted in Plan IR"))
                                         (setf (gethash cur active) t)
                                         (push cur visited-cells)
                                         (let ((cell
                                                 (let ((committed nil))
                                                   (charge 1 16)
                                                   (unwind-protect
                                                        (let ((el-val (clone-rec (car cur) (1+ depth))))
                                                          (setf committed t)
                                                          (cons el-val nil))
                                                     (unless committed
                                                       (refund 1 16))))))
                                           (setf (cdr tail) cell
                                                 tail cell
                                                 cur (cdr cur))))
                                (when cur
                                  (setf (cdr tail) (clone-rec cur (1+ depth))))
                                head))
                         (dolist (c visited-cells)
                           (remhash c active)))))
                    (t x))))
         (clone-rec datum 0)))))))

(defun estimate-datum-storage-bytes (datum &optional (limit most-positive-fixnum))
  "Estimate heap storage bytes retained by DATUM, stopping early once exceeding LIMIT."
  (let ((total 0))
    (labels ((walk (x depth)
               (when (> total limit)
                 (return-from estimate-datum-storage-bytes total))
               (when (> depth 64)
                 (incf total (1+ limit))
                 (return-from estimate-datum-storage-bytes total))
               (cond
                 ((stringp x)
                  (incf total (+ 16 (string-storage-bytes x))))
                 ((symbolp x)
                  (incf total 16))
                 ((integerp x)
                  (incf total (if (typep x 'fixnum) 8 (+ 16 (ceiling (integer-length x) 8)))))
                 ((vectorp x)
                  (incf total (+ 16 (* 8 (length x))))
                  (loop for item across x
                        do (walk item (1+ depth))
                           (when (> total limit)
                             (return-from estimate-datum-storage-bytes total))))
                 ((consp x)
                  (loop for cur = x then (cdr cur)
                        while (consp cur)
                        do (incf total 16)
                           (walk (car cur) (1+ depth))
                           (when (> total limit)
                             (return-from estimate-datum-storage-bytes total))
                        finally (when cur
                                  (walk cur (1+ depth)))))
                 (t (incf total 16)))))
      (walk datum 0)
      total)))

(defun utf8-byte-length (str &optional limit)
  "Return UTF-8 encoded byte length of STR, stopping early once exceeding LIMIT."
  (let ((bytes 0))
    (loop for ch across str
          for code = (char-code ch)
          do (incf bytes (cond ((< code #x80) 1)
                               ((< code #x800) 2)
                               ((< code #x10000) 3)
                               (t 4)))
             (when (and limit (> bytes limit))
               (return-from utf8-byte-length bytes)))
    bytes))

(defun wire-string-byte-length (str &optional limit)
  "Return encoded wire UTF-8 byte length of STR matching `write-string-datum', stopping once > LIMIT."
  (let ((bytes 2))
    (loop for ch across str
          for code = (char-code ch)
          do (incf bytes (cond ((or (char= ch #\") (char= ch #\\)
                                    (char= ch #\Newline) (char= ch #\Return)
                                    (char= ch #\Page))
                                2)
                               ((char= ch #\Tab) 1)
                               ((< code 32) 4)
                               ((< code #x80) 1)
                               ((< code #x800) 2)
                               ((< code #x10000) 3)
                               (t 4)))
             (when (and limit (> bytes limit))
               (return-from wire-string-byte-length bytes)))
    bytes))

(defun estimate-string-wire-bytes (str limit)
  "Return encoded UTF-8 wire byte length of STR matching `write-string-datum', stopping once > LIMIT."
  (wire-string-byte-length str limit))

(defun estimate-datum-bytes (datum limit)
  "Return approximate serialized wire byte size of DATUM, stopping once > LIMIT.
Traverses proper list tails iteratively at the same nesting depth."
  (let ((total 0))
    (labels ((walk (x depth)
               (when (> total limit)
                 (return-from estimate-datum-bytes total))
               (when (> depth 64)
                 (incf total (1+ limit))
                 (return-from estimate-datum-bytes total))
               (cond
                 ((stringp x)
                  (incf total (wire-string-byte-length x (- limit total))))
                 ((symbolp x)
                  (incf total (+ 2 (wire-string-byte-length (symbol-name x) (- limit total)))))
                 ((integerp x)
                  (incf total (+ 2 (ceiling (max 1 (integer-length x)) 3))))
                 ((numberp x) (incf total 24))
                 ((consp x)
                  (incf total 2)
                  (loop for cell = x then (cdr cell)
                        while (consp cell)
                        do (walk (car cell) (1+ depth))
                           (incf total 1)
                           (when (> total limit)
                             (return-from estimate-datum-bytes total))
                        finally (when cell
                                  (incf total 3)
                                  (walk cell (1+ depth)))))
                 ((vectorp x)
                  (incf total 4)
                  (loop for elem across x
                        do (walk elem (1+ depth))
                           (incf total 1)
                           (when (> total limit)
                             (return-from estimate-datum-bytes total))))
                 (t (incf total 64)))))
      (walk datum 0)
      total)))

(defun tramp-qualified-path-p (path)
  "Return true when PATH looks like an unresolved Emacs TRAMP path (`/method:host:local')."
  (and (stringp path)
       (>= (length path) 5)
       (char= (char path 0) #\/)
       (let* ((colon1 (position #\: path :start 1))
              (slash2 (position #\/ path :start 1)))
         (and colon1
              (> colon1 1)
              (or (null slash2) (< colon1 slash2))
              (every (lambda (ch) (or (alpha-char-p ch) (digit-char-p ch) (char= ch #\-)))
                     (subseq path 1 colon1))
              (position #\: path :start (1+ colon1) :end slash2)))))

(defun expand-home-plan-path (path)
  "Expand leading `~' or `~user' in PATH on the local host, preserving `..' segments."
  (if (not (and (stringp path) (plusp (length path)) (char= (char path 0) #\~)))
      path
      (let* ((slash (position #\/ path :start 1))
             (user (subseq path 1 slash))
             (tail (if slash (subseq path slash) ""))
             (home (lispm-kernel/files:home-directory-path user)))
        (unless (and (stringp home) (plusp (length home)))
          (error 'plan-validation-error
                 :reason (format nil "Cannot expand home-relative path ~S" path)))
        (let ((trimmed (string-right-trim "/" home)))
          (if (zerop (length trimmed))
              (if (plusp (length tail)) tail "/")
              (concatenate 'string trimmed tail))))))

(defun normalize-plan-path (root raw &key (collapse-dotdot t) (expand-home nil))
  "Resolve RAW path against ROOT lexically without filesystem side effects.
When COLLAPSE-DOTDOT is nil, preserve `..' segments so OS symlink traversal is not altered.
When EXPAND-HOME is non-nil, expand leading `~' or `~user' on the local host once."
  (when (tramp-qualified-path-p raw)
    (error 'plan-validation-error
           :reason (format nil "Unresolved TRAMP-qualified path ~A is not a local path"
                           (format-diagnostic-value raw))))
  (when (and (stringp raw) (> (utf8-byte-length raw *plan-max-path-bytes*) *plan-max-path-bytes*))
    (error 'plan-validation-error
           :reason (format nil "Path exceeds ~D-byte limit" *plan-max-path-bytes*)))
  (let* ((raw (lispm-kernel/files:normalize-path-separators
               (if expand-home (expand-home-plan-path raw) raw)))
         (raw-len (length raw))
         (dir-req-p (and (plusp raw-len)
                         (or (char= (char raw (1- raw-len)) #\/)
                             (and (>= raw-len 2)
                                  (string= raw "/." :start1 (- raw-len 2))))))
         (base-raw (if (and (stringp root) (plusp (length root))) root "."))
         (base (lispm-kernel/files:normalize-path-separators
                (if expand-home (expand-home-plan-path base-raw) base-raw)))
         (joined (if (lispm-kernel/files:absolute-path-p raw)
                     raw
                     (lispm-kernel/files:join-path base raw))))
    (multiple-value-bind (root-prefix scan-joined abs-p)
        (lispm-kernel/files:split-path-root joined)
      (let ((stack '()))
        (when (> (utf8-byte-length joined (* 2 *plan-max-path-bytes*)) (* 2 *plan-max-path-bytes*))
          (error 'plan-validation-error
                 :reason (format nil "Resolved path exceeds ~D-byte limit"
                                 (* 2 *plan-max-path-bytes*))))
        (loop for start = 0 then (and sep (1+ sep))
              for sep = (and start (position #\/ scan-joined :start start))
              while start
              for seg = (subseq scan-joined start sep)
              when (plusp (length seg))
                do (cond ((string= seg ".") nil)
                         ((string= seg "..")
                          (if (and collapse-dotdot stack (not (string= (first stack) "..")))
                              (pop stack)
                              (when (or (not collapse-dotdot) (not abs-p))
                                (push seg stack))))
                         (t (push seg stack))))
        (let* ((out (format nil "~{~A~^/~}" (nreverse stack)))
               (norm (cond ((and abs-p (string= out "")) root-prefix)
                           ((and abs-p (char= (char root-prefix (1- (length root-prefix))) #\/))
                            (concatenate 'string root-prefix out))
                           (abs-p (concatenate 'string root-prefix "/" out))
                       ((string= out "") ".")
                       (t out))))
          (if (and dir-req-p
                   (not (string= norm "/"))
                   (not (string= norm "."))
                   (not (char= (char norm (1- (length norm))) #\/)))
              (concatenate 'string norm "/")
              norm))))))

(defun strip-trailing-slash (path)
  "Strip trailing `/' from PATH unless PATH is `/'."
  (if (and (stringp path) (> (length path) 1))
      (let ((trimmed (string-right-trim "/" path)))
        (if (zerop (length trimmed)) "/" trimmed))
      path))

(defun path-resource (args root)
  "Extract normalized `:path' resource from ARGS relative to ROOT."
  (let ((raw (getf args :path)))
    (if (stringp raw)
        (strip-trailing-slash (normalize-plan-path root raw :collapse-dotdot nil))
        :all)))

(defun dir-resource (args root)
  "Extract directory prefix resource `(:prefix DIR)' from ARGS relative to ROOT."
  (let ((raw (getf args :path)))
    (if (stringp raw)
        (list :prefix (strip-trailing-slash (normalize-plan-path root raw :collapse-dotdot nil)))
        :all)))

(defun buffer-resource (args root)
  "Extract literal string `:buffer' resource key from ARGS, or `:all' if dynamic."
  (declare (ignore root))
  (let ((buf (getf args :buffer)))
    (if (stringp buf) buf :all)))

(defvar *known-merge-key-ids* (make-hash-table :test #'eq)
  "Registry mapping known built-in merge-key closures to stable semantic identifiers.")

(defun constant-merge-key (key)
  "Return a merge-key closure always returning KEY, registered with a stable semantic ID."
  (let ((fn (lambda (op args)
              (declare (ignore op args))
              key)))
    (setf (gethash fn *known-merge-key-ids*) (list :constant-merge-key key))
    fn))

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
               :resource-fn #'dir-resource
               :merge-key-fn (constant-merge-key :kernel-stat-batch))
              (make-op-spec
               :name :list-dir
               :in-schema (list (make-arg-spec :path :string t))
               :out-type :list
               :host :kernel
               :effect :read-fs
               :algebra '(:idempotent :commutative)
               :resource-fn #'dir-resource)
              (make-op-spec
               :name :search-files
               :in-schema (list (make-arg-spec :path :string nil)
                                (make-arg-spec :pattern :string t)
                                (make-arg-spec :glob :string nil)
                                (make-arg-spec :case-fold :boolean nil))
               :out-type :list
               :host :kernel
               :effect :read-fs
               :algebra '(:idempotent :commutative))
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
               :effect :world)
              (make-op-spec
               :name :llm-complete
               :in-schema (list (make-arg-spec :prompt :string t)
                                (make-arg-spec :system :string nil)
                                (make-arg-spec :model :string nil)
                                (make-arg-spec :format :string nil))
               :out-type :any
               :host :editor
               :effect :llm
               :suspendable t)
              (make-op-spec
               :name :human-approve
               :in-schema (list (make-arg-spec :prompt :string t)
                                (make-arg-spec :title :string nil))
               :out-type :boolean
               :host :editor
               :effect :human
               :suspendable t)
              (make-op-spec
               :name :human-input
               :in-schema (list (make-arg-spec :prompt :string t)
                                (make-arg-spec :default :string nil))
               :out-type :string
               :host :editor
               :effect :human
               :suspendable t)))
      (setf (gethash (op-spec-name spec) table) spec))
    table))

(defvar *builtin-op-registry* (build-default-op-registry)
  "Private authoritative built-in operator registry for executor effect validation.")

(defvar *default-op-registry* (build-default-op-registry)
  "Default operator registry for algebraic plans.")

(defun default-op-registry ()
  "Return a fresh independent copy of the default operator registry hash-table."
  (build-default-op-registry))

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
                  :reason (format nil "Expected symbol or keyword, got ~A"
                                  (format-diagnostic-value sym))))))

(defun valid-plist-p (list)
  "Return true when LIST is a finite proper even-length list with symbol keys."
  (loop for slow = list then (cddr slow)
        for fast = (and (consp list) (consp (cdr list)) (cddr list))
          then (and (consp fast) (consp (cdr fast))
                    (let ((mid (cddr fast)))
                      (and (consp mid) (consp (cdr mid)) (cddr mid))))
        while (consp slow)
        when (eq slow fast) do (return nil)
        unless (and (consp (cdr slow)) (symbolp (car slow)))
          do (return nil)
        finally (return (null slow))))

(defun parse-arg-value (val)
  "Parse an argument value, recognizing `(ref TARGET-ID [:field KEY])' forms."
  (if (and (consp val) (form-tag-p (first val) "REF"))
      (let ((rest (rest val)))
        (unless (and (consp rest) (stringp (first rest)) (plusp (length (first rest))))
          (error 'plan-syntax-error
                 :form val
                 :reason "REF requires a non-empty string target ID"))
        (let ((target (clone-plan-value (first rest)))
              (tail (rest rest)))
          (cond
            ((null tail) (make-plan-arg-ref target))
            ((and (consp tail) (consp (cdr tail)) (null (cddr tail))
                  (form-tag-p (first tail) "FIELD"))
             (make-plan-arg-ref target (normalize-keyword (second tail))))
            (t
             (error 'plan-syntax-error
                    :form val
                    :reason "REF accepts only optional `:field KEY'")))))
      val))

(defparameter *plan-max-call-args* 64
  "Maximum number of keyword arguments permitted in a single Plan IR call or option plist.")

(defun normalize-arg-plist (raw-args)
  "Convert RAW-ARGS plist to a fresh plist with unique keyword keys and parsed refs."
  (unless (valid-plist-p raw-args)
    (error 'plan-syntax-error
           :form raw-args
           :reason "Call arguments must be a proper key-value plist"))
  (let ((seen (make-hash-table :test #'eq))
        (count 0))
    (loop for (k v) on raw-args by #'cddr
          for kw = (normalize-keyword k)
          do (incf count)
             (when (> count *plan-max-call-args*)
               (error 'plan-syntax-error
                      :form raw-args
                      :reason (format nil "Argument count exceeds limit (~D)" *plan-max-call-args*)))
             (when (gethash kw seen)
               (error 'plan-syntax-error
                      :form raw-args
                      :reason (format nil "Duplicate argument key ~S" kw)))
             (setf (gethash kw seen) t)
          append (list kw (parse-arg-value v)))))

(defun parse-invocation-node (sexp tail effectful next-id-fn)
  "Parse a `call' (pure) or `perform' (effectful) node."
  (unless (consp tail)
    (error 'plan-syntax-error :form sexp :reason "Invocation requires an operator name"))
  (let* ((op (normalize-keyword (first tail)))
         (plist (normalize-arg-plist (rest tail)))
         (id-missing (load-time-value (cons nil nil)))
         (explicit-id (getf plist :id id-missing))
         (clean-args (loop for (k v) on plist by #'cddr
                           unless (eq k :id)
                             append (list k v)))
         (id (cond ((eq explicit-id id-missing) (funcall next-id-fn))
                   ((and (stringp explicit-id) (plusp (length explicit-id)))
                    explicit-id)
                   (t (error 'plan-syntax-error
                             :form sexp
                             :reason ":id must be a non-empty string")))))
    (make-plan-call id op clean-args :effectful effectful)))

(defun parse-effect-keyword (sym form)
  "Validate SYM as an `effect-kind' keyword."
  (let ((kw (normalize-keyword sym)))
    (unless (typep kw 'effect-kind)
      (error 'plan-syntax-error
             :form form
             :reason (format nil "Unknown effect kind ~S" kw)))
    kw))

(defun proper-list-p (x)
  "Return true when X is a finite proper list (nil or acyclic cons chain ending in nil)."
  (loop for slow = x then (cdr slow)
        for fast = (and (consp x) (cdr x))
          then (and (consp fast) (consp (cdr fast)) (cddr fast))
        while (consp slow)
        when (eq slow fast) do (return nil)
        finally (return (null slow))))

(defun parse-handle-node (sexp tail next-id-fn)
  "Parse `(handle (EFFECT STRATEGY [CONFIG]) BODY)'."
  (unless (= (length tail) 2)
    (error 'plan-syntax-error :form sexp :reason "HANDLE expects (SPEC BODY)"))
  (let ((spec (first tail))
        (body (second tail)))
    (unless (and (consp spec) (proper-list-p spec) (<= 2 (length spec) 3))
      (error 'plan-syntax-error
             :form sexp
             :reason "HANDLE spec must be (EFFECT STRATEGY [CONFIG])"))
    (let ((eff (parse-effect-keyword (first spec) sexp))
          (strat (normalize-keyword (second spec)))
          (cfg (third spec)))
      (unless (typep strat 'handler-strategy)
        (error 'plan-syntax-error
               :form sexp
               :reason (format nil "Unknown handler strategy ~S" strat)))
      (when (eq strat :overlay)
        (unless (listp cfg)
          (error 'plan-syntax-error
                 :form sexp
                 :reason ":overlay config must be a proper list of (PATH . TEXT) entries"))
        (let ((count 0)
              (tail cfg))
          (loop while (consp tail)
                for entry = (car tail)
                do (incf count)
                   (when (> count 1024)
                     (error 'plan-budget-error
                            :reason "Overlay handler exceeds 1024-entry limit"))
                   (unless (and (consp entry)
                                (stringp (car entry))
                                (let ((v (if (consp (cdr entry))
                                             (and (null (cddr entry)) (cadr entry))
                                             (cdr entry))))
                                  (stringp v)))
                     (error 'plan-syntax-error
                            :form entry
                            :reason ":overlay entry must be (STRING . STRING) or (STRING STRING)"))
                   (setf tail (cdr tail)))
          (when tail
            (error 'plan-syntax-error
                   :form sexp
                   :reason ":overlay config must be a proper list"))))
      (make-plan-handle eff strat cfg (parse-plan-node body next-id-fn)))))

(defun parse-retry-node (sexp tail next-id-fn)
  "Parse `(retry (:max N) BODY)'."
  (unless (= (length tail) 2)
    (error 'plan-syntax-error :form sexp :reason "RETRY expects ((:max N) BODY)"))
  (let ((opts (normalize-arg-plist (first tail)))
        (has-max nil)
        (max-n 2))
    (loop for (k v) on opts by #'cddr
          do (cond ((eq k :max)
                    (setf has-max t max-n v))
                   (t
                    (error 'plan-syntax-error
                           :form sexp
                           :reason (format nil "Unknown RETRY option ~S" k)))))
    (when (and has-max (not (and (integerp max-n) (<= 1 max-n 16))))
      (error 'plan-syntax-error
             :form sexp
             :reason "RETRY :max must be an integer in [1, 16]"))
    (unless (and (integerp max-n) (<= 1 max-n 16))
      (error 'plan-syntax-error
             :form sexp
             :reason "RETRY :max must be an integer in [1, 16]"))
    (make-plan-retry max-n (parse-plan-node (second tail) next-id-fn))))

(defparameter *plan-max-nodes* 4096
  "Maximum AST nodes admitted by `parse-plan' before running static validation passes.")

(defvar *parse-remaining-nodes* nil
  "Dynamic countdown of remaining AST nodes during `parse-plan'.")

(defun check-parse-node-budget ()
  "Decrement `*parse-remaining-nodes*' and signal `plan-budget-error' when exhausted."
  (when *parse-remaining-nodes*
    (when (<= *parse-remaining-nodes* 0)
      (error 'plan-budget-error
             :reason (format nil "Plan exceeds maximum of ~D AST nodes" *plan-max-nodes*)))
    (decf *parse-remaining-nodes*)))

(defun parse-branch-predicate (pred form)
  "Parse a closed pure predicate form for `branch'."
  (unless (and (consp pred) (proper-list-p pred))
    (error 'plan-syntax-error :form form :reason "BRANCH :test must be a proper predicate form"))
  (let ((op (normalize-keyword (first pred)))
        (args (rest pred)))
    (case op
      ((:truthy :not :non-empty)
       (unless (= (length args) 1)
         (error 'plan-syntax-error
                :form pred
                :reason (format nil "Predicate ~S expects exactly one (ref ...) argument" op)))
       (let ((ref (parse-arg-value (first args))))
         (unless (plan-arg-ref-p ref)
           (error 'plan-syntax-error
                  :form pred
                  :reason (format nil "Predicate ~S argument must be a (ref ...) form" op)))
         (list op ref)))
      (:eq
       (unless (= (length args) 2)
         (error 'plan-syntax-error :form pred :reason "Predicate :eq expects ((ref ...) LITERAL)"))
       (let ((ref (parse-arg-value (first args)))
             (lit (parse-arg-value (second args))))
         (unless (plan-arg-ref-p ref)
           (error 'plan-syntax-error :form pred :reason "Predicate :eq first argument must be a (ref ...) form"))
         (when (plan-arg-ref-p lit)
           (error 'plan-syntax-error :form pred :reason "Predicate :eq second argument must be a scalar literal"))
         (unless (or (stringp lit) (integerp lit) (eq lit t) (null lit) (keywordp lit))
           (error 'plan-syntax-error :form pred :reason "Predicate :eq literal must be string, integer, boolean, or keyword"))
         (list :eq ref lit)))
      (otherwise
       (error 'plan-syntax-error
              :form pred
              :reason (format nil "Unknown BRANCH predicate ~S (expected :truthy, :not, :eq, or :non-empty)" op))))))

(defun parse-branch-arm (arm-sexp next-id-fn)
  "Parse a branch arm into (VALUES BODY-NODE RETURN-REF).
Accepts `(returning (ref ID [:field KEY]) BODY)' or a single `call'/`perform' leaf."
  (check-parse-node-budget)
  (unless (and (consp arm-sexp) (proper-list-p arm-sexp))
    (error 'plan-syntax-error :form arm-sexp :reason "BRANCH arm must be a proper list"))
  (if (form-tag-p (first arm-sexp) "RETURNING")
      (let ((tail (rest arm-sexp)))
        (unless (= (length tail) 2)
          (error 'plan-syntax-error :form arm-sexp :reason "RETURNING expects ((ref ID [:field KEY]) BODY)"))
        (let ((ret (parse-arg-value (first tail)))
              (body (parse-plan-node (second tail) next-id-fn)))
          (unless (plan-arg-ref-p ret)
            (error 'plan-syntax-error :form arm-sexp :reason "RETURNING first argument must be a (ref ...) form"))
          (values body ret)))
      (let ((node (parse-plan-node arm-sexp next-id-fn)))
        (unless (plan-call-p node)
          (error 'plan-syntax-error
                 :form arm-sexp
                 :reason "Compound BRANCH arm must be wrapped in (returning (ref ...) BODY)"))
        (values node (make-plan-arg-ref (plan-call-id node))))))

(defun parse-branch-node (sexp tail next-id-fn)
  "Parse `(branch (:test PRED [:id ID]) THEN-ARM ELSE-ARM)'."
  (unless (= (length tail) 3)
    (error 'plan-syntax-error :form sexp :reason "BRANCH expects ((:test PRED [:id ID]) THEN ELSE)"))
  (let ((opts (normalize-arg-plist (first tail)))
        (id-missing (load-time-value (cons nil nil)))
        (explicit-id nil)
        (has-id nil)
        (pred-raw nil)
        (has-test nil))
    (setf explicit-id id-missing)
    (loop for (k v) on opts by #'cddr
          do (cond ((eq k :id) (setf explicit-id v has-id t))
                   ((eq k :test) (setf pred-raw v has-test t))
                   (t (error 'plan-syntax-error
                             :form sexp
                             :reason (format nil "Unknown BRANCH option ~S" k)))))
    (unless has-test
      (error 'plan-syntax-error :form sexp :reason "BRANCH requires :test predicate"))
    (let ((id (cond ((not has-id) (funcall next-id-fn))
                    ((and (stringp explicit-id) (plusp (length explicit-id))) explicit-id)
                    (t (error 'plan-syntax-error :form sexp :reason "BRANCH :id must be a non-empty string"))))
          (pred (parse-branch-predicate pred-raw sexp)))
      (multiple-value-bind (then-body then-ret) (parse-branch-arm (second tail) next-id-fn)
        (multiple-value-bind (else-body else-ret) (parse-branch-arm (third tail) next-id-fn)
          (make-plan-branch id pred then-body else-body then-ret else-ret))))))

(defun parse-splice-imports (raw-imports form)
  "Parse `:imports ((:name STRING :ref (ref ...)) ...)' into validated import plists."
  (unless (proper-list-p raw-imports)
    (error 'plan-syntax-error :form form :reason "SPLICE :imports must be a proper list"))
  (let ((seen (make-hash-table :test #'equal))
        (out '()))
    (dolist (entry raw-imports (nreverse out))
      (unless (and (consp entry) (proper-list-p entry))
        (error 'plan-syntax-error :form entry :reason "SPLICE import entry must be a proper plist"))
      (let ((opts (normalize-arg-plist entry))
            (name nil)
            (ref nil))
        (loop for (k v) on opts by #'cddr
              do (cond ((eq k :name) (setf name v))
                       ((eq k :ref) (setf ref v))
                       (t (error 'plan-syntax-error
                                 :form entry
                                 :reason (format nil "Unknown SPLICE import key ~S" k)))))
        (unless (and (stringp name) (plusp (length name)))
          (error 'plan-syntax-error :form entry :reason "SPLICE import :name must be a non-empty string"))
        (unless (plan-arg-ref-p ref)
          (error 'plan-syntax-error :form entry :reason "SPLICE import :ref must be a (ref ...) form"))
        (when (gethash name seen)
          (error 'plan-syntax-error :form entry :reason (format nil "Duplicate SPLICE import :name ~S" name)))
        (setf (gethash name seen) t)
        (push (list :name (copy-seq name) :ref ref) out)))))

(defun parse-splice-node (sexp tail next-id-fn)
  "Parse `(splice :plan (ref ID) :allow (EFFS...) [:id ID] [:imports (...)] [:out-type TYPE])'."
  (let ((opts (normalize-arg-plist tail))
        (has-id nil)
        (explicit-id nil)
        (has-plan nil)
        (source-ref nil)
        (has-allow nil)
        (raw-allow nil)
        (raw-imports '())
        (out-type :any))
    (loop for (k v) on opts by #'cddr
          do (cond ((eq k :id) (setf explicit-id v has-id t))
                   ((eq k :plan) (setf source-ref v has-plan t))
                   ((eq k :allow) (setf raw-allow v has-allow t))
                   ((eq k :imports) (setf raw-imports v))
                   ((eq k :out-type)
                    (let ((tag (normalize-keyword v)))
                      (unless (typep tag 'value-type-tag)
                        (error 'plan-syntax-error :form sexp :reason (format nil "Unknown SPLICE :out-type ~S" tag)))
                      (setf out-type tag)))
                   (t (error 'plan-syntax-error :form sexp :reason (format nil "Unknown SPLICE option ~S" k)))))
    (unless (and has-plan (plan-arg-ref-p source-ref))
      (error 'plan-syntax-error :form sexp :reason "SPLICE requires :plan (ref ...)"))
    (unless (and has-allow (proper-list-p raw-allow))
      (error 'plan-syntax-error :form sexp :reason "SPLICE requires explicit :allow (EFFECTS...) list"))
    (let ((id (cond ((not has-id) (funcall next-id-fn))
                    ((and (stringp explicit-id) (plusp (length explicit-id))) explicit-id)
                    (t (error 'plan-syntax-error :form sexp :reason "SPLICE :id must be a non-empty string"))))
          (allowed (canonical-effect-row (mapcar (lambda (e) (parse-effect-keyword e sexp)) raw-allow)))
          (imports (parse-splice-imports raw-imports sexp)))
      (make-plan-splice id source-ref allowed imports :out-type out-type))))

(defun parse-plan-node (sexp next-id-fn)
  "Parse surface SEXP into a typed `plan-node' using NEXT-ID-FN for call IDs."
  (check-parse-node-budget)
  (unless (and (consp sexp) (proper-list-p sexp))
    (error 'plan-syntax-error :form sexp :reason "Plan node must be a non-empty proper list"))
  (let ((head (first sexp))
        (tail (rest sexp)))
    (cond
      ((form-tag-p head "PAR")
       (make-plan-par (mapcar (lambda (c) (parse-plan-node c next-id-fn)) tail)))
      ((form-tag-p head "SEQ")
       (make-plan-seq (mapcar (lambda (c) (parse-plan-node c next-id-fn)) tail)))
      ((form-tag-p head "CALL")
       (parse-invocation-node sexp tail nil next-id-fn))
      ((form-tag-p head "PERFORM")
       (parse-invocation-node sexp tail t next-id-fn))
      ((form-tag-p head "PURE")
       (unless (= (length tail) 1)
         (error 'plan-syntax-error :form sexp :reason "PURE expects exactly one body form"))
       (make-plan-pure (parse-plan-node (first tail) next-id-fn)))
      ((form-tag-p head "ALLOW")
       (unless (and (= (length tail) 2) (proper-list-p (first tail)))
         (error 'plan-syntax-error :form sexp :reason "ALLOW expects ((EFFECTS...) BODY)"))
       (let ((effs (canonical-effect-row
                    (mapcar (lambda (e) (parse-effect-keyword e sexp)) (first tail)))))
         (make-plan-allow effs (parse-plan-node (second tail) next-id-fn))))
      ((form-tag-p head "HANDLE")
       (parse-handle-node sexp tail next-id-fn))
      ((form-tag-p head "RETRY")
       (parse-retry-node sexp tail next-id-fn))
      ((form-tag-p head "FALLBACK")
       (unless (= (length tail) 2)
         (error 'plan-syntax-error :form sexp :reason "FALLBACK expects (PRIMARY BACKUP)"))
       (make-plan-fallback (parse-plan-node (first tail) next-id-fn)
                           (parse-plan-node (second tail) next-id-fn)))
      ((form-tag-p head "BRANCH")
       (parse-branch-node sexp tail next-id-fn))
      ((form-tag-p head "SPLICE")
       (parse-splice-node sexp tail next-id-fn))
      (t
       (error 'plan-syntax-error
              :form sexp
              :reason (format nil "Unknown plan combinator ~A"
                              (format-diagnostic-value head)))))))

(declaim (ftype (function (t) plan-node) parse-plan))

(defun collect-explicit-ids (sexp table)
  "Record all explicit `:id' strings present in child-plan positions of SEXP."
  (check-parse-node-budget)
  (when (consp sexp)
    (unless (proper-list-p sexp)
      (error 'plan-syntax-error :form sexp :reason "Plan node must be a non-empty proper list"))
    (let ((head (first sexp))
          (tail (rest sexp)))
      (cond
        ((or (form-tag-p head "CALL") (form-tag-p head "PERFORM"))
         (when (and (consp tail) (valid-plist-p (rest tail)))
           (loop for (k v) on (rest tail) by #'cddr
                 when (and (form-tag-p k "ID") (stringp v))
                   do (setf (gethash v table) t))))
        ((form-tag-p head "SPLICE")
         (when (valid-plist-p tail)
           (loop for (k v) on tail by #'cddr
                 when (and (form-tag-p k "ID") (stringp v))
                   do (setf (gethash v table) t))))
        ((form-tag-p head "BRANCH")
         (when (and (consp tail) (valid-plist-p (first tail)))
           (loop for (k v) on (first tail) by #'cddr
                 when (and (form-tag-p k "ID") (stringp v))
                   do (setf (gethash v table) t)))
         (when (consp (rest tail))
           (collect-explicit-ids (second tail) table))
         (when (consp (cddr tail))
           (collect-explicit-ids (third tail) table)))
        ((form-tag-p head "RETURNING")
         (when (consp (rest tail))
           (collect-explicit-ids (second tail) table)))
        ((or (form-tag-p head "PAR") (form-tag-p head "SEQ"))
         (dolist (sub tail) (collect-explicit-ids sub table)))
        ((form-tag-p head "PURE")
         (when (consp tail) (collect-explicit-ids (first tail) table)))
        ((or (form-tag-p head "ALLOW") (form-tag-p head "HANDLE") (form-tag-p head "RETRY"))
         (when (consp (rest tail)) (collect-explicit-ids (second tail) table)))
        ((form-tag-p head "FALLBACK")
         (when (consp tail) (collect-explicit-ids (first tail) table))
         (when (consp (rest tail)) (collect-explicit-ids (second tail) table)))))))

(defun parse-plan (sexp)
  "Parse surface S-expression SEXP into a typed `plan-node' AST."
  (let ((reserved (make-hash-table :test #'equal))
        (counter 0))
    (let ((*parse-remaining-nodes* *plan-max-nodes*))
      (collect-explicit-ids sexp reserved))
    (let ((*parse-remaining-nodes* *plan-max-nodes*))
      (parse-plan-node
       sexp
       (lambda ()
         (loop for cand = (format nil "n~D" (incf counter))
               unless (gethash cand reserved)
                 do (setf (gethash cand reserved) t)
                    (return cand)))))))
