;;;; check.lisp --- Static analyzer for embedded Prolog rules and queries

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

;;; Pure static checker powering `prolog-check': syntax verification,
;;; singleton variable detection, and undefined predicate / arity diagnostics.

(in-package #:lispm-kernel/prolog)

(defparameter *base-fact-predicates*
  '(("heading" . 5)
    ("parent" . 2)
    ("tag" . 2)
    ("prop" . 3)
    ("link" . 3)
    ("timestamp" . 3)
    ("org_todo_state" . 3)
    ("file_changed" . 1))
  "Fixed base fact predicate schema projected from Org workspaces and Merkle diff.")

(defparameter *builtin-predicates*
  '(("true" . 0) ("fail" . 0) ("false" . 0) ("!" . 0)
    ("," . 2) (";" . 2) ("->" . 2) ("\\+" . 1)
    ("=" . 2) ("\\=" . 2) ("==" . 2) ("\\==" . 2)
    ("@<" . 2) ("@=<" . 2) ("@>" . 2) ("@>=" . 2)
    ("is" . 2) ("=:=" . 2) ("=\\=" . 2)
    ("<" . 2) ("=<" . 2) (">" . 2) (">=" . 2)
    ("member" . 2) ("append" . 3) ("length" . 2) ("findall" . 3)
    ("var" . 1) ("nonvar" . 1) ("atom" . 1) ("integer" . 1)
    ("string" . 1) ("compound" . 1)
    ("split_tokens" . 2) ("string_prefix" . 2) ("sub_string" . 2))
  "Built-in predicates supported by the embedded Prolog engine.")

(defun anonymous-var-name-p (name)
  "Return true when variable NAME begins with `_' (intentionally unused)."
  (and (stringp name) (plusp (length name)) (char= (char name 0) #\_)))

(defun collect-var-counts (term counts)
  "Increment occurrence counts for every `pvar' in TERM into hash-table COUNTS (iterative)."
  (let ((stack (list term)))
    (loop while stack do
      (let ((d (deref (pop stack))))
        (cond
          ((pvar-p d)
           (incf (gethash d counts 0)))
          ((pcompound-p d)
           (let ((args (pcompound-args d)))
             (loop for i from (1- (pcompound-arity d)) downto 0 do
               (push (svref args i) stack))))))))
  counts)

(defun check-clause-singletons (clause clause-index)
  "Return singleton-variable warning plists for CLAUSE at 1-based CLAUSE-INDEX."
  (let ((counts (make-hash-table :test #'eq))
        (warnings '()))
    (collect-var-counts (pclause-head clause) counts)
    (dolist (g (pclause-body clause))
      (collect-var-counts g counts))
    (maphash (lambda (var n)
               (when (and (= n 1) (not (anonymous-var-name-p (pvar-name var))))
                 (push (list :kind :singleton-var
                             :clause clause-index
                             :line (pclause-source-line clause)
                             :var (pvar-name var)
                             :message (format nil "Singleton variable ~A in clause ~D"
                                              (pvar-name var) clause-index))
                       warnings)))
             counts)
    (sort warnings #'string< :key (lambda (w) (getf w :var)))))

(defun collect-goal-calls (goal acc)
  "Collect predicate keys invoked by GOAL (recursing into control constructs)."
  (let ((d (deref goal)))
    (cond
      ((pvar-p d) acc)
      ((stringp d) (cons (cons d 0) acc))
      ((pcompound-p d)
       (let ((f (pcompound-functor d))
             (n (pcompound-arity d))
             (args (pcompound-args d)))
         (cond
           ((and (= n 2) (or (string= f ",") (string= f ";") (string= f "->")))
            (collect-goal-calls (svref args 1)
                                (collect-goal-calls (svref args 0) acc)))
           ((and (= n 1) (string= f "\\+"))
            (collect-goal-calls (svref args 0) acc))
           ((and (= n 3) (string= f "findall"))
            (collect-goal-calls (svref args 1) (cons (cons f n) acc)))
           (t
            (cons (cons f n) acc)))))
      (t acc))))

(defun build-known-predicate-set (clauses known-predicates)
  "Return (VALUES KNOWN-SET FUNCTOR-ARITIES) for CLAUSES, base facts, and built-ins."
  (let ((known (make-hash-table :test #'equal))
        (arities (make-hash-table :test #'equal)))
    (flet ((register (f n)
             (setf (gethash (cons f n) known) t)
             (pushnew n (gethash f arities))))
      (dolist (p *base-fact-predicates*) (register (car p) (cdr p)))
      (dolist (p *builtin-predicates*) (register (car p) (cdr p)))
      (dolist (p known-predicates)
        (when (and (consp p) (stringp (first p)) (integerp (second p)))
          (register (first p) (second p))))
      (dolist (cl clauses)
        (let ((k (term-pred-key (pclause-head cl))))
          (when k (register (car k) (cdr k))))))
    (values known arities)))

(defun check-undefined-calls (goals clause-index line known arities)
  "Return undefined-predicate warning plists for GOALS."
  (let ((warnings '())
        (seen (make-hash-table :test #'equal)))
    (dolist (g goals)
      (dolist (key (nreverse (collect-goal-calls g nil)))
        (unless (or (gethash key known) (gethash key seen))
          (setf (gethash key seen) t)
          (let* ((f (car key))
                 (n (cdr key))
                 (other (gethash f arities))
                 (hint (when other
                         (format nil "did you mean ~{~A/~D~^, ~}?"
                                 (loop for a in (sort (copy-list other) #'<)
                                       collect f collect a)))))
            (push (list :kind :undefined-predicate
                        :clause clause-index
                        :line line
                        :predicate (format nil "~A/~D" f n)
                        :arity-hint hint
                        :message (format nil "Undefined predicate ~A/~D~@[ (~A)~]"
                                         f n hint))
                  warnings)))))
    (nreverse warnings)))

(defun check-prolog (&key rules rules-sexp query query-sexp known-predicates)
  "Run syntax and static checks on RULES / RULES-SEXP and optional QUERY / QUERY-SEXP.
Return `(:ok BOOL :errors (...) :warnings (...))'."
  (let ((errors '())
        (warnings '())
        (clauses '())
        (query-goals '())
        (counter (make-array 1 :element-type 'fixnum :initial-element 0)))
    (when (and (stringp rules) (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) rules))))
      (handler-case
          (multiple-value-bind (cls dirs) (parse-prolog-program rules counter)
            (declare (ignore dirs))
            (setf clauses (nconc clauses cls)))
        (prolog-syntax-error (e)
          (push (list :kind :syntax-error
                      :source :rules
                      :line (prolog-syntax-error-line e)
                      :column (prolog-syntax-error-column e)
                      :message (prolog-error-message e))
                errors))))
    (when rules-sexp
      (handler-case
          (multiple-value-bind (cls dirs) (sexp-to-clauses rules-sexp counter)
            (declare (ignore dirs))
            (setf clauses (nconc clauses cls)))
        (prolog-syntax-error (e)
          (push (list :kind :syntax-error
                      :source :rules-sexp
                      :line (prolog-syntax-error-line e)
                      :column (prolog-syntax-error-column e)
                      :message (prolog-error-message e))
                errors))))
    (when (and (stringp query) (plusp (length (string-trim '(#\Space #\Tab #\Newline #\Return) query))))
      (handler-case
          (multiple-value-bind (goals vars) (parse-prolog-query query counter)
            (declare (ignore vars))
            (setf query-goals (nconc query-goals goals)))
        (prolog-syntax-error (e)
          (push (list :kind :syntax-error
                      :source :query
                      :line (prolog-syntax-error-line e)
                      :column (prolog-syntax-error-column e)
                      :message (prolog-error-message e))
                errors))))
    (when query-sexp
      (handler-case
          (multiple-value-bind (goals vars) (sexp-to-query query-sexp counter)
            (declare (ignore vars))
            (setf query-goals (nconc query-goals goals)))
        (prolog-syntax-error (e)
          (push (list :kind :syntax-error
                      :source :query-sexp
                      :line (prolog-syntax-error-line e)
                      :column (prolog-syntax-error-column e)
                      :message (prolog-error-message e))
                errors))))
    (when (null errors)
      (multiple-value-bind (known arities) (build-known-predicate-set clauses known-predicates)
        (loop for cl in clauses
              for idx from 1 do
                (when (zerop (logand idx 255))
                  (checkpoint))
                (dolist (w (check-clause-singletons cl idx))
                  (push w warnings))
                (dolist (w (check-undefined-calls (pclause-body cl) idx
                                                  (pclause-source-line cl)
                                                  known arities))
                  (push w warnings)))
        (when query-goals
          (dolist (w (check-undefined-calls query-goals 0 0 known arities))
            (push w warnings)))))
    (list :ok (null errors)
          :errors (nreverse errors)
          :warnings (nreverse warnings))))
