;;;; engine.lisp --- Bounded SLD resolution loop and public query entrypoints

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

;;; Explicit-stack SLD resolution loop, choice-point backtracking, and
;;; public `run-query' / `explain-query' entrypoints.

(in-package #:lispm-kernel/prolog)

(declaim (ftype (function (pprogram list list &key (:max-steps fixnum) (:max-depth fixnum)
                                    (:max-solutions fixnum) (:trace t)
                                    (:on-solution (or null function)))
                          list)
                run-query))
(declaim (ftype (function (pprogram list list &key (:max-steps fixnum) (:max-depth fixnum))
                          list)
                explain-query))

;;;; Choice-point backtracking helpers

(defun resume-clause-cp (st c cps)
  "Try the next clause in choice point C. Return `(VALUES OK-P NEW-GOALS NEW-LOG)'."
  (let ((trail (solver-trail st))
        (counter (solver-counter st))
        (program (solver-program st))
        (proof-log (cp-proof-log c))
        (branch-depth (cp-branch-depth c)))
    (destructuring-bind (gitem rem-clauses entry-cp-len) (cp-payload c)
      (when (rest rem-clauses)
        (vector-push-extend
         (make-cp (cp-goals c) (cp-trail-mark c) proof-log
                  :clauses (list gitem (rest rem-clauses) entry-cp-len)
                  branch-depth)
         cps))
      (let* ((cl (first rem-clauses))
             (scratch (solver-copy-scratch st))
             (chead (instantiate-clause-head cl counter scratch)))
        (if (unify (gitem-term gitem) chead trail)
            (let* ((cbody (instantiate-clause-body cl counter scratch))
                   (d (1+ (gitem-depth gitem)))
                   (tid (if (solver-trace-p st) (incf (solver-trace-id st)) 0))
                   (new-log (if (solver-trace-p st)
                                (cons (list tid (gitem-trace-parent gitem)
                                            (term-to-string (gitem-term gitem))
                                            (term-to-string (pclause-head cl)))
                                      proof-log)
                                proof-log))
                   (sub (mapcar (lambda (b) (make-gitem b d entry-cp-len tid)) cbody)))
              (when (and (solver-active-scc-id st)
                         (clause-has-cut-p cl)
                         (let ((hk (term-pred-key (pclause-head cl))))
                           (and hk
                                (equal (gethash hk (pprogram-scc-ids program))
                                       (solver-active-scc-id st)))))
                (setf (solver-scc-cut-clause-seen st) t))
              (values t (nconc sub (cp-goals c)) new-log))
            (progn
              (trail-undo trail (cp-trail-mark c))
              (when (null (rest rem-clauses))
                (record-failure st (gitem-term gitem) (gitem-depth gitem)
                                :no-matching-clause))
              (values nil nil proof-log)))))))

(defun backtrack-choice-points (st cps)
  "Pop choice points from CPS until one succeeds or CPS is exhausted.
Return `(VALUES OK-P GOALS PROOF-LOG BRANCH-DEPTH)'."
  (let ((trail (solver-trail st))
        (counter (solver-counter st)))
    (loop
      (when (or (zerop (fill-pointer cps)) (solver-budget-exceeded st))
        (return (values nil nil nil 0)))
      (unless (step-budget! st)
        (return (values nil nil nil 0)))
      (let* ((c (vector-pop cps))
             (proof-log (cp-proof-log c))
             (branch-depth (cp-branch-depth c)))
        (trail-undo trail (cp-trail-mark c))
        (setf (solver-current-branch-depth st) branch-depth)
        (ecase (cp-kind c)
          (:disjunction
           (return (values t (cp-goals c) proof-log branch-depth)))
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
                                :member (list target tail) branch-depth)
                       cps))
                    (when (unify target head trail)
                      (return (values t (cp-goals c) proof-log branch-depth)))))
                 ((pvar-p cur)
                  (setf (solver-budget-exceeded st) :unsupported-mode)
                  (return (values nil nil nil 0)))))))
          (:append
           (destructuring-bind (arg0 arg1 c-items c-tail idx len) (cp-payload c)
             (unless (charge-steps! st len)
               (return (values nil nil nil 0)))
             (when (< idx len)
               (vector-push-extend
                (make-cp (cp-goals c) (cp-trail-mark c) proof-log
                         :append (list arg0 arg1 c-items c-tail (1+ idx) len) branch-depth)
                cps))
             (when (and (unify arg0 (plist-from-lisp (subseq c-items 0 idx)) trail)
                        (unify arg1 (plist-from-lisp (nthcdr idx c-items) c-tail) trail))
               (return (values t (cp-goals c) proof-log branch-depth)))))
          (:answers
           (destructuring-bind (target rem-answers tparent call-depth) (cp-payload c)
             (when (rest rem-answers)
               (vector-push-extend
                (make-cp (cp-goals c) (cp-trail-mark c) proof-log
                         :answers (list target (rest rem-answers) tparent call-depth) branch-depth)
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
                     (push (list tid tparent (term-to-string target) "tabled") proof-log)))
                 (return (values t (cp-goals c) proof-log branch-depth))))))
          (:clauses
           (multiple-value-bind (ok new-goals new-log) (resume-clause-cp st c cps)
             (when ok
               (return (values t new-goals new-log branch-depth))))))))))

(defun step-tabled-goal (st term rest-goals goals depth tparent proof-log branch-depth cps)
  "Resolve tabled goal TERM against its memoized table.
Return `(VALUES STATUS NEW-GOALS NEW-LOG NEW-DEPTH)' where STATUS is `:ok', `:fail', or `:abort'."
  (let ((prev-tdh (solver-depth-limit-hit st))
        (trail (solver-trail st))
        (counter (solver-counter st)))
    (setf (solver-depth-limit-hit st) nil)
    (let* ((answers (table-goal-answers st term depth))
           (tab-dh (solver-depth-limit-hit st)))
      (setf (solver-depth-limit-hit st) (or prev-tdh tab-dh))
      (when (and tab-dh (some (lambda (gi) (goal-has-cut-p (gitem-term gi))) goals))
        (setf (solver-budget-exceeded st) :max-depth)
        (return-from step-tabled-goal (values :abort nil proof-log branch-depth)))
      (when (null answers)
        (record-failure st term depth :no-tabled-answers)
        (return-from step-tabled-goal (values :fail nil proof-log branch-depth)))
      (let ((mark (trail-mark trail)))
        (when (rest answers)
          (vector-push-extend
           (make-cp rest-goals mark proof-log
                    :answers (list term (rest answers) tparent depth) branch-depth)
           cps))
        (let* ((pair (first answers))
               (ans (copy-term-preserving-var-order (car pair) counter))
               (needed (+ depth (cdr pair))))
          (if (unify term ans trail)
              (let ((new-depth (max branch-depth needed))
                    (new-log proof-log))
                (setf (solver-current-branch-depth st) new-depth)
                (when (solver-trace-p st)
                  (let ((tid (incf (solver-trace-id st))))
                    (push (list tid tparent (term-to-string term) "tabled") new-log)))
                (values :ok rest-goals new-log new-depth))
              (values :fail nil proof-log branch-depth)))))))

(defun step-single-goal (st gitem rest-goals goals proof-log branch-depth cps)
  "Advance one non-empty goal GITEM on the resolution queue.
Return `(VALUES STATUS NEW-GOALS NEW-LOG NEW-DEPTH TOP-CUT-P)' where STATUS is
`:ok', `:fail', or `:abort'."
  (let* ((trail (solver-trail st))
         (program (solver-program st))
         (raw-term (gitem-term gitem))
         (term (deref raw-term))
         (depth (gitem-depth gitem))
         (cut-bar (if (pvar-p raw-term) (fill-pointer cps) (gitem-cut-bar gitem)))
         (tparent (gitem-trace-parent gitem))
         (top-cut-p nil))
    (when (> depth branch-depth)
      (setf branch-depth depth
            (solver-current-branch-depth st) branch-depth))
    (when (> depth (solver-max-depth-seen st))
      (setf (solver-max-depth-seen st) depth))
    (when (> depth (solver-max-depth st))
      (setf (solver-depth-limit-hit st) t)
      (record-failure st term depth :max-depth)
      (when (some (lambda (gi) (goal-has-cut-p (gitem-term gi))) goals)
        (setf (solver-budget-exceeded st) :max-depth)
        (return-from step-single-goal (values :abort nil proof-log branch-depth nil)))
      (return-from step-single-goal (values :fail nil proof-log branch-depth nil)))
    (when (and (stringp term) (string= term "!") (< cut-bar 0))
      (setf top-cut-p t))
    (let ((prev-dh (solver-depth-limit-hit st))
          (builtin-mark (trail-mark trail))
          (pred-key (term-pred-key term)))
      (setf (solver-depth-limit-hit st) nil)
      (multiple-value-bind (handled ok new-goals new-log)
          (try-builtin st term rest-goals depth cut-bar tparent proof-log cps pred-key)
        (let ((op-dh (solver-depth-limit-hit st)))
          (setf (solver-depth-limit-hit st) (or prev-dh op-dh))
          (cond
            (handled
             (if ok
                 (values :ok new-goals new-log
                         (max branch-depth (solver-current-branch-depth st)) top-cut-p)
                 (progn
                   (trail-undo trail builtin-mark)
                   (record-failure st term depth :builtin-failed)
                   (if (and op-dh (some (lambda (gi) (goal-has-cut-p (gitem-term gi))) goals))
                       (progn (setf (solver-budget-exceeded st) :max-depth)
                              (values :abort nil proof-log branch-depth top-cut-p))
                       (values :fail nil proof-log branch-depth top-cut-p)))))
            ((and pred-key (gethash pred-key (pprogram-tabled program)))
             (multiple-value-bind (status ng nl nd)
                 (step-tabled-goal st term rest-goals goals depth tparent proof-log branch-depth cps)
               (values status ng nl nd top-cut-p)))
            (t
             (let ((clauses (lookup-clauses program term pred-key)))
               (if (null clauses)
                   (progn (record-failure st term depth :no-matching-clause)
                          (values :fail nil proof-log branch-depth top-cut-p))
                   (progn
                     (vector-push-extend
                      (make-cp rest-goals (trail-mark trail) proof-log
                               :clauses (list gitem clauses (fill-pointer cps))
                               branch-depth)
                      cps)
                     (values :fail nil proof-log branch-depth top-cut-p)))))))))))

;;;; Core iterative explicit-stack SLD loop

(defun solve-goals (st initial-goals on-solution &key (max-solutions (solver-max-solutions st)))
  "Iterative explicit-stack SLD solver calling ON-SOLUTION with proof-log on each solution.
Return `(VALUES SOLUTIONS-COUNT TOP-LEVEL-CUT-P)'."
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
             (prev-branch-depth (solver-current-branch-depth st)))
         (setf (solver-current-branch-depth st) branch-depth)
         (unwind-protect
              (flet ((do-backtrack ()
                       (multiple-value-bind (ok ng nl nd) (backtrack-choice-points st cps)
                         (when ok (setf goals ng proof-log nl branch-depth nd))
                         ok)))
                (loop
                  (when (or (solver-budget-exceeded st) (>= found max-solutions))
                    (return (values found top-cut-p)))
                  (cond
                    ((null goals)
                     (incf found)
                     (setf (solver-current-branch-depth st) branch-depth)
                     (funcall on-solution proof-log)
                     (when (>= found max-solutions) (return (values found top-cut-p)))
                     (unless (do-backtrack) (return (values found top-cut-p))))
                    (t
                     (unless (step-budget! st) (return (values found top-cut-p)))
                     (multiple-value-bind (status ng nl nd cut-hit)
                         (step-single-goal st (first goals) (rest goals) goals
                                           proof-log branch-depth cps)
                       (when cut-hit (setf top-cut-p t))
                       (ecase status
                         (:ok (setf goals ng proof-log nl branch-depth nd))
                         (:abort (return (values found top-cut-p)))
                         (:fail (unless (do-backtrack) (return (values found top-cut-p))))))))))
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
