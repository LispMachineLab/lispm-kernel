;;;; tabling.lisp --- Stratified SCC fixpoint SLG tabling and bounded sub-queries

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

;;; Variant-based SLG fixpoint tabling with stratified SCC evaluation,
;;; per-answer relative depth tracking, and bounded negation/conditional sub-queries.

(in-package #:lispm-kernel/prolog)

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
Updates `solver-depth-limit-hit' if any answer exceeds remaining depth."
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
             (let* ((scratch (solver-copy-scratch st))
                    (chead (instantiate-clause-head cl counter scratch)))
               (when (unify fresh-goal chead trail)
                 (let ((cbody (instantiate-clause-body cl counter scratch)))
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
                       (setf cut-hit cut-p))))))
          (setf (solver-max-depth-seen st) (max prev-max-depth (solver-max-depth-seen st)))
          (trail-undo trail mark))
        (when (and matched has-cut)
          (let ((cl-inprog (solver-in-progress-table-used st)))
            (setf (solver-in-progress-table-used st) (or prev-inprog cl-inprog))
            (when (or cl-inprog
                      (and cut-hit (> pass-num 1) (not (table-entry-cut-committed-p entry))))
              (setf (solver-budget-exceeded st) :non-stratified)
              (return))
            (when (and cut-hit (= pass-num 1))
              (setf (table-entry-cut-committed-p entry) t))))
        (when cut-hit (return))))
    added))

(defun run-scc-fixpoint (st entry scc-id depth skip-cache-store &optional prev-cached)
  "Run a stratified SCC fixpoint starting at ENTRY to convergence."
  (let ((ctable (solver-call-table st))
        (saved-scc-id (solver-active-scc-id st))
        (saved-entries (solver-active-scc-entries st))
        (saved-depth-hit (solver-depth-limit-hit st))
        (saved-inprog (solver-in-progress-table-used st))
        (saved-depth-lowered (solver-table-depth-lowered st))
        (saved-cut-seen (solver-scc-cut-clause-seen st))
        (saved-max-depth-seen (solver-max-depth-seen st))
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
      (let ((scc-depth-hit (solver-depth-limit-hit st))
            (scc-rel-depth (max 0 (- (solver-max-depth-seen st) depth)))
            (entries (solver-active-scc-entries st)))
        (setf (solver-active-scc-id st) saved-scc-id
              (solver-active-scc-entries st) saved-entries
              (solver-depth-limit-hit st) (or saved-depth-hit scc-depth-hit)
              (solver-in-progress-table-used st) saved-inprog
              (solver-table-depth-lowered st) saved-depth-lowered
              (solver-scc-cut-clause-seen st) saved-cut-seen
              (solver-max-depth-seen st) (max saved-max-depth-seen (solver-max-depth-seen st)))
        (cond
          (skip-cache-store
           (if prev-cached
               (setf (gethash (table-entry-vkey entry) ctable) prev-cached)
               (remhash (table-entry-vkey entry) ctable)))
          ((solver-budget-exceeded st)
           (dolist (e entries)
             (remhash (table-entry-vkey e) ctable)))
          (t
           (dolist (e entries)
             (setf (table-entry-in-progress-p e) nil
                   (table-entry-max-rel-depth e) scc-rel-depth
                   (table-entry-depth-limited-p e) scc-depth-hit
                   (table-entry-complete-p e) (not scc-depth-hit)
                   (table-entry-answer-list e) (nreverse (table-entry-answer-list e))))))))
    (if skip-cache-store
        (nreverse (table-entry-answer-list entry))
        (table-entry-answer-list entry))))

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
         (remhash vkey ctable))
        ((> (+ depth (table-entry-max-rel-depth existing)) (solver-max-depth st))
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
           (scc-id (or (and pred-key (gethash pred-key (pprogram-scc-ids program))) pred-key))
           (entry (make-table-entry vkey
                                    (copy-term-preserving-var-order goal (solver-counter st))
                                    (lookup-clauses program goal)
                                    depth)))
      ;; Always register entry in ctable while active so recursive calls hit
      ;; the in-progress table; when skip-cache-store is set, prev-cached is restored on exit.
      (let ((prev-cached (when skip-cache-store existing)))
        (setf (gethash vkey ctable) entry)
        (when (and (not skip-cache-store)
                   (solver-active-scc-id st)
                   (equal scc-id (solver-active-scc-id st)))
          (push entry (solver-active-scc-entries st))
          (setf (solver-in-progress-table-used st) t)
          (return-from table-goal-answers nil))
        (when (>= (solver-native-depth st) *max-native-recursion-depth*)
          (if prev-cached
              (setf (gethash vkey ctable) prev-cached)
              (remhash vkey ctable))
          (setf (solver-budget-exceeded st) :max-depth)
          (return-from table-goal-answers nil))
        (incf (solver-native-depth st))
        (run-scc-fixpoint st entry scc-id depth skip-cache-store prev-cached)))))
