;;;; builtins.lisp --- Arithmetic, control, string, list, and findall built-ins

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

;;; Domain-grouped built-in predicate handlers for the embedded Prolog engine.

(in-package #:lispm-kernel/prolog)

(declaim (ftype (function (solver t fixnum) (values boolean boolean)) sub-query-succeeds-p))
(declaim (ftype (function (solver list function &key (:max-solutions fixnum)) (values fixnum boolean))
                solve-goals))

;;;; Arithmetic & list helpers

(defparameter *max-arith-nodes* 4096
  "Maximum expression nodes evaluated per `eval-arith' call.")
(defparameter *max-arith-bits* 4096
  "Maximum integer bit length allowed during `eval-arith' to prevent bignum DoS.")

(defun eval-arith (term)
  "Evaluate integer arithmetic expression TERM with lazy DAG memoization and bit/node caps.
Return `(VALUES INTEGER VALID-P ERROR-REASON)'."
  (let ((memo nil)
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
                    (when memo
                      (multiple-value-bind (cached found) (gethash d memo)
                        (when found
                          (return-from ev (values (first cached) (second cached) (third cached))))))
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
                        (unless memo
                          (setf memo (make-hash-table :test #'eq)))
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

;;;; Domain-grouped built-in handlers

(defun try-control-builtin (st f n args rest-goals depth cut-bar trace-parent proof-log cps)
  "Handle control built-ins (`true', `fail', `!', `,', `;', `->', `\\+')."
  (let ((trail (solver-trail st)))
    (flet ((ok (&optional (extra nil)) (values t t (nconc extra rest-goals) proof-log))
           (fail () (values t nil nil proof-log)))
      (cond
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
         (let ((raw-lhs (svref args 0))
               (rhs (svref args 1)))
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
                   (setf (solver-max-fail-depth st) saved-fail-depth
                         (solver-failed-goals st) saved-failed-goals)
                   (ok))))))
        (t (values nil nil nil proof-log))))))

(defun try-term-and-type-builtin (st f n args rest-goals proof-log)
  "Handle unification, term-order, and type-test built-ins."
  (let ((trail (solver-trail st)))
    (flet ((ok () (values t t rest-goals proof-log))
           (fail () (values t nil nil proof-log)))
      (cond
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
        ((and (= n 1) (string= f "var")) (if (pvar-p (deref (svref args 0))) (ok) (fail)))
        ((and (= n 1) (string= f "nonvar")) (if (not (pvar-p (deref (svref args 0)))) (ok) (fail)))
        ((and (= n 1) (string= f "atom")) (if (or (stringp (deref (svref args 0))) (pnil-p (deref (svref args 0)))) (ok) (fail)))
        ((and (= n 1) (string= f "integer")) (if (integerp (deref (svref args 0))) (ok) (fail)))
        ((and (= n 1) (string= f "string")) (if (stringp (deref (svref args 0))) (ok) (fail)))
        ((and (= n 1) (string= f "compound")) (if (pcompound-p (deref (svref args 0))) (ok) (fail)))
        (t (values nil nil nil proof-log))))))

(defun try-arith-and-string-builtin (st f n args rest-goals proof-log)
  "Handle arithmetic evaluation/comparison and string built-ins."
  (let ((trail (solver-trail st)))
    (flet ((ok () (values t t rest-goals proof-log))
           (fail () (values t nil nil proof-log)))
      (cond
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
               (progn (setf (solver-budget-exceeded st) (or err1 :arithmetic-error)) (fail))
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
        ((and (= n 2) (string= f "split_tokens"))
         (let ((s (deref (svref args 0))))
           (cond
             ((pvar-p s) (setf (solver-budget-exceeded st) :unsupported-mode) (fail))
             ((and (stringp s) (unify (svref args 1) (plist-from-lisp (split-token-string s)) trail)) (ok))
             (t (fail)))))
        ((and (= n 2) (string= f "string_prefix"))
         (let ((pref (deref (svref args 0))) (str (deref (svref args 1))))
           (cond
             ((or (pvar-p pref) (pvar-p str)) (setf (solver-budget-exceeded st) :unsupported-mode) (fail))
             ((and (stringp pref) (stringp str)
                   (<= (length pref) (length str))
                   (string= pref str :end2 (length pref))) (ok))
             (t (fail)))))
        ((and (= n 2) (string= f "sub_string"))
         (let ((sub (deref (svref args 0))) (str (deref (svref args 1))))
           (cond
             ((or (pvar-p sub) (pvar-p str)) (setf (solver-budget-exceeded st) :unsupported-mode) (fail))
             ((and (stringp sub) (stringp str) (search sub str)) (ok))
             (t (fail)))))
        (t (values nil nil nil proof-log))))))

(defun try-list-builtin (st f n args rest-goals proof-log cps)
  "Handle `length/2', `append/3', and `member/2' built-ins."
  (let ((trail (solver-trail st)))
    (flet ((ok () (values t t rest-goals proof-log))
           (fail () (values t nil nil proof-log)))
      (cond
        ((and (= n 2) (string= f "length"))
         (multiple-value-bind (items proper-p trunc-p) (list-elements-if-proper (svref args 0))
           (cond
             (trunc-p (setf (solver-budget-exceeded st) :max-steps) (fail))
             (proper-p (if (unify (svref args 1) (length items) trail) (ok) (fail)))
             ((integerp (deref (svref args 1)))
              (let ((k (deref (svref args 1))))
                (cond
                  ((minusp k) (fail))
                  ((> k 4096) (setf (solver-budget-exceeded st) :max-steps) (fail))
                  ((not (charge-steps! st k)) (fail))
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
             (a-trunc (setf (solver-budget-exceeded st) :max-steps) (fail))
             (a-ok
              (if (and (charge-steps! st (length a-items))
                       (unify (svref args 2) (plist-from-lisp a-items (svref args 1)) trail))
                  (ok) (fail)))
             (t
              (multiple-value-bind (c-items c-tail c-trunc) (list-spine-and-tail (svref args 2))
                (cond
                  ((or c-trunc (and (open-list-p (svref args 0)) (pvar-p c-tail)))
                   (setf (solver-budget-exceeded st) :unsupported-mode) (fail))
                  ((not (pvar-p c-tail))
                   (let* ((arg0 (svref args 0)) (arg1 (svref args 1))
                          (len (length c-items)) (mark (trail-mark trail)))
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
         (let ((elem (svref args 0)) (lst (deref (svref args 1))))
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
             ((pvar-p lst) (setf (solver-budget-exceeded st) :unsupported-mode) (fail))
             (t (fail)))))
        (t (values nil nil nil proof-log))))))

(defun try-findall-builtin (st args rest-goals depth proof-log)
  "Handle bounded `findall/3' with item, copied-node, and failure-frontier isolation."
  (let* ((trail (solver-trail st))
         (template (svref args 0))
         (sub-goal (svref args 1))
         (bag (svref args 2))
         (collected '())
         (mark (trail-mark trail))
         (prev-depth-hit (solver-depth-limit-hit st))
         (prev-inprog (solver-in-progress-table-used st))
         (saved-fail-depth (solver-max-fail-depth st))
         (saved-failed-goals (solver-failed-goals st))
         (sub-max-prev (solver-max-depth-seen st))
         (used-depth depth)
         (bag-count 0)
         (node-budget (make-array 1 :element-type 'fixnum :initial-element *max-findall-nodes*)))
    (setf (solver-depth-limit-hit st) nil
          (solver-in-progress-table-used st) nil
          (solver-max-depth-seen st) depth)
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
    (let ((sub-depth-hit (solver-depth-limit-hit st))
          (sub-inprog (solver-in-progress-table-used st)))
      (setf (solver-depth-limit-hit st) (or prev-depth-hit sub-depth-hit)
            (solver-in-progress-table-used st) (or prev-inprog sub-inprog))
      (when (> used-depth (solver-current-branch-depth st))
        (setf (solver-current-branch-depth st) used-depth))
      (when sub-inprog
        (setf (solver-budget-exceeded st) :non-stratified))
      (if (or (solver-budget-exceeded st) sub-depth-hit sub-inprog)
          (values t nil nil proof-log)
          (progn
            (setf (solver-max-fail-depth st) saved-fail-depth
                  (solver-failed-goals st) saved-failed-goals)
            (if (unify bag (plist-from-lisp (nreverse collected)) trail)
                (values t t rest-goals proof-log)
                (values t nil nil proof-log)))))))

(defparameter *builtin-dispatch-table*
  (let ((tbl (make-hash-table :test #'equal)))
    (dolist (k '(("true" . 0) ("fail" . 0) ("false" . 0) ("!" . 0)
                 ("," . 2) (";" . 2) ("->" . 2) ("\\+" . 1)))
      (setf (gethash k tbl) :control))
    (dolist (k '(("=" . 2) ("\\=" . 2) ("==" . 2) ("\\==" . 2)
                 ("@<" . 2) ("@=<" . 2) ("@>" . 2) ("@>=" . 2)
                 ("var" . 1) ("nonvar" . 1) ("atom" . 1)
                 ("integer" . 1) ("string" . 1) ("compound" . 1)))
      (setf (gethash k tbl) :term))
    (dolist (k '(("is" . 2) ("=:=" . 2) ("=\\=" . 2)
                 ("<" . 2) ("=<" . 2) (">" . 2) (">=" . 2)
                 ("split_tokens" . 2) ("string_prefix" . 2) ("sub_string" . 2)))
      (setf (gethash k tbl) :arith))
    (dolist (k '(("length" . 2) ("append" . 3) ("member" . 2)))
      (setf (gethash k tbl) :list))
    (setf (gethash '("findall" . 3) tbl) :findall)
    tbl)
  "O(1) dispatch table mapping built-in predicate keys to handler families.")

(defun try-builtin (st goal rest-goals depth cut-bar trace-parent proof-log cps &optional precomputed-key)
  "Try executing GOAL as a built-in.
Return `(VALUES HANDLED-P SUCCEEDED-P NEW-GOALS NEW-PROOF-LOG)'."
  (let* ((d (deref goal))
         (key (or precomputed-key (term-pred-key d))))
    (when (null key)
      (setf (solver-budget-exceeded st)
            (if (pvar-p d) :instantiation-error :type-error))
      (return-from try-builtin (values t nil nil proof-log)))
    (let ((family (gethash key *builtin-dispatch-table*)))
      (unless family
        (return-from try-builtin (values nil nil nil proof-log)))
      (let ((f (car key))
            (n (cdr key))
            (args (when (pcompound-p d) (pcompound-args d))))
        (ecase family
          (:findall (try-findall-builtin st args rest-goals depth proof-log))
          (:control (try-control-builtin st f n args rest-goals depth cut-bar trace-parent proof-log cps))
          (:term (try-term-and-type-builtin st f n args rest-goals proof-log))
          (:arith (try-arith-and-string-builtin st f n args rest-goals proof-log))
          (:list (try-list-builtin st f n args rest-goals proof-log cps)))))))
