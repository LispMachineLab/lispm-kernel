;;;; plan-continuation-resume.lisp --- Dynamic splice, frame-stack machine, resume, and wire jobs

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


;;; Monotonically attenuated dynamic `plan-splice' compilation, quiescent
;;; frame-stack execution/suspension machine, `resume-plan', and wire jobs
;;; (`:plan-export', `:plan-resume', `:plan-abort').

(in-package #:lispm-kernel/plan)

;;;; Dynamic Splice Compilation (Monotonic Capability Attenuation)

(defun wrap-sexp-with-handlers (sexp handlers)
  "Re-wrap surface SEXP with inherited canonical lexical HANDLERS (innermost first)."
  (let ((form sexp))
    (dolist (h handlers form)
      (destructuring-bind (eff strat cfg) h
        (setf form (list 'handle (if cfg (list eff strat cfg) (list eff strat)) form))))))

(defun parse-splice-child-plan (raw-val)
  "Extract `(VALUES BODY-SEXP RETURN-REF)' from a spliced child plan value."
  (let ((form (cond
                ((consp raw-val) raw-val)
                ((stringp raw-val)
                 (handler-case
                     (lispm-kernel/wire:read-message raw-val)
                   (error (e)
                     (error 'plan-syntax-error
                            :form raw-val
                            :reason (format nil "Failed to parse SPLICE plan string: ~A" e)))))
                (t (error 'plan-type-error
                          :op :splice :field :plan
                          :reason (format nil "SPLICE :plan value must be S-expression or string, got ~A"
                                          (format-diagnostic-value raw-val)))))))
    (unless (and (consp form) (proper-list-p form))
      (error 'plan-syntax-error :form form :reason "SPLICE child plan must be a proper list"))
    (if (form-tag-p (first form) "RETURNING")
        (let ((tail (rest form)))
          (unless (= (length tail) 2)
            (error 'plan-syntax-error :form form :reason "SPLICE (returning (ref ...) BODY) expects 2 args"))
          (let ((ret (parse-arg-value (first tail))))
            (unless (plan-arg-ref-p ret)
              (error 'plan-syntax-error :form form :reason "SPLICE returning target must be (ref ...)"))
            (values (second tail) ret)))
        (let ((ast (parse-plan form)))
          (unless (plan-call-p ast)
            (error 'plan-syntax-error
                   :form form
                   :reason "Compound SPLICE child plan must be wrapped in (returning (ref ...) BODY)"))
          (values form (make-plan-arg-ref (plan-call-id ast)))))))

(defun compile-spliced-child (splice-node raw-plan parent-by-id parent-sandbox root registry strict-par
                              allow-suspend splice-depth)
  "Compile dynamic child plan for SPLICE-NODE under monotonically attenuated sandbox.
Returns `(VALUES CHILD-COMPILED RETURN-REF CHILD-BY-ID CHILD-SANDBOX)'."
  (when (>= splice-depth *plan-max-splice-depth*)
    (error 'plan-budget-error
           :reason (format nil "SPLICE recursion depth exceeds maximum of ~D" *plan-max-splice-depth*)))
  (multiple-value-bind (body-sexp return-ref) (parse-splice-child-plan raw-plan)
    (let* ((child-sandbox (derive-child-sandbox parent-sandbox
                                                (plan-splice-allowed-effects splice-node)
                                                :root root))
           (child-by-id (make-hash-table :test #'equal))
           (import-env (make-hash-table :test #'equal)))
      (dolist (imp (plan-splice-imports splice-node))
        (let* ((name (getf imp :name))
               (ref (getf imp :ref))
               (val (resolve-ref-value ref parent-by-id)))
          (setf (gethash name child-by-id) (clone-plan-value val)
                (gethash name import-env) (cons (make-plan-ref name name name) :any))))
      (let* ((wrapped (apply-algebraic-sandbox-wrapper
                       (wrap-sexp-with-handlers body-sexp (plan-splice-handlers splice-node))
                       child-sandbox))
             (ast (parse-plan wrapped))
             ;; Verify raw requested effects stay inside SPLICE's declared :allow before staging hides them.
             (raw-requested (infer-effect-row (parse-plan body-sexp) :registry registry))
             (declared (plan-splice-allowed-effects splice-node)))
        (unless (effect-row-subset-p raw-requested declared)
          (error 'algebraic-sandbox-error
                 :reason (format nil "SPLICE child requests effects ~S outside declared :allow ~S"
                                 raw-requested declared)))
        (let* ((checked (type-check-plan ast :registry registry :initial-env import-env))
               (eff-row (infer-effect-row checked :registry registry))
               (canon (canonicalize-plan checked :root root :registry registry))
               (compiled (compile-canonical-node canon root registry strict-par eff-row)))
          (verify-wire-plan-executable compiled :allow-suspend allow-suspend)
          (verify-algebraic-sandbox compiled child-sandbox)
          (values compiled return-ref child-by-id child-sandbox))))))

;;;; Frame-Stack Transition Machine


(defun publish-triple (id val by-id refs-by-target ctx ordered-ids)
  "Store ID -> VAL in BY-ID, publish deduplicated aliases, and return updated ORDERED-IDS."
  (setf (gethash id by-id) val)
  (push id ordered-ids)
  (dolist (alias-id (gethash id refs-by-target) ordered-ids)
    (record-exec-bytes ctx val)
    (setf (gethash alias-id by-id) val)
    (push alias-id ordered-ids)))

(defun build-host-requests (calls by-id root registry ctx)
  "Resolve arguments of suspendable CALLS and return proper-list wire request descriptors."
  (mapcar (lambda (call)
            (let* ((resolved (resolve-plan-call call by-id root registry ctx))
                   (spec (find-op-spec (plan-call-op resolved) registry)))
              (list :id (copy-seq (plan-call-id resolved))
                    :effect (op-spec-effect spec)
                    :op (plan-call-op resolved)
                    :out-type (op-spec-out-type spec)
                    :args (wire-safe-args (plan-call-args resolved)))))
          calls))

(defun collect-staged-patches-for-suspend (frames ctx)
  "Return (values COMMITTED-PATCHES SPECULATIVE-PATCHES) for a suspended frame stack.
Patches staged inside an active `:primary' fallback frame are isolated as speculative
and never mixed into committed `:staged-patches'."
  (let ((committed '())
        (speculative '())
        (in-speculative nil))
    (dolist (f (reverse frames))
      (cond
        ((and (fallback-frame-p f) (eq (fallback-frame-phase f) :primary))
         (let ((parent-patches (or (getf (fallback-frame-parent-ctx-snapshot f) :staged-patches)
                                   (reverse (plan-exec-ctx-staged-patches (fallback-frame-parent-ctx f))))))
           (if in-speculative
               (dolist (p parent-patches) (push (clone-plan-value p) speculative))
               (dolist (p parent-patches) (push (clone-plan-value p) committed))))
         (setf in-speculative t))
        ((and (splice-exit-frame-p f) (splice-exit-frame-parent-ctx f))
         (let ((parent-patches (reverse (plan-exec-ctx-staged-patches (splice-exit-frame-parent-ctx f)))))
           (if in-speculative
               (dolist (p parent-patches) (push (clone-plan-value p) speculative))
               (dolist (p parent-patches) (push (clone-plan-value p) committed)))))))
    (let ((inner-patches (reverse (plan-exec-ctx-staged-patches ctx))))
      (if in-speculative
          (dolist (p inner-patches) (push (clone-plan-value p) speculative))
          (dolist (p inner-patches) (push (clone-plan-value p) committed))))
    (values (nreverse committed) (nreverse speculative))))

(defun run-frame-machine (frames ctx registry cache executors use-cache threads strict-par
                          root max-bytes sandbox allow-suspend consistency workflow-id
                          root-compiled source-sexp splice-depth)
  "Step the quiescent frame stack FRAMES until completion or host suspension."
  (loop
    (checkpoint)
    (when (null frames)
      (error 'plan-continuation-error :reason "Empty continuation frame stack"))
    (let ((top (first frames))
          (rest-frames (rest frames)))
      (handler-case
          (etypecase top
            (branch-exit-frame
             (setf frames rest-frames))
            (splice-exit-frame
             (setf frames rest-frames))
            (fallback-frame
             (when (eq (fallback-frame-phase top) :primary)
               (merge-exec-ctx (fallback-frame-parent-ctx top) (fallback-frame-local-ctx top))
               (setf ctx (fallback-frame-parent-ctx top)))
             (setf frames rest-frames))
            (waves-frame
             (let* ((compiled (waves-frame-compiled top))
                    (waves-vec (compiled-plan-waves-vec compiled))
                    (idx (waves-frame-next-index top))
                    (by-id (waves-frame-by-id top))
                    (ordered-ids (waves-frame-ordered-ids top))
                    (refs-by-target (waves-frame-refs-by-target top))
                    (saw-world (waves-frame-saw-world top)))
               (if (>= idx (length waves-vec))
                   (cond
                     ((null rest-frames)
                      (let* ((results (loop for id in (nreverse (copy-list ordered-ids))
                                            collect (list :id (copy-seq id)
                                                          :value (clone-plan-value (gethash id by-id)))))
                             (cstats (compiled-plan-stats compiled))
                             (response
                               (list :ok t
                                     :status :completed
                                     :workflow-id (copy-seq workflow-id)
                                     :effect-row (copy-list (compiled-plan-effect-row compiled))
                                     :staged-patches (mapcar #'clone-plan-value
                                                             (reverse (plan-exec-ctx-staged-patches ctx)))
                                     :results results
                                     :stats (list :original-calls (getf cstats :original-calls 0)
                                                  :executed (plan-exec-ctx-executed-count ctx)
                                                  :cache-hits (plan-exec-ctx-cache-hit-count ctx)
                                                  :deduped (getf cstats :deduped 0)
                                                  :merged (+ (getf cstats :merged 0) (plan-exec-ctx-merged-count ctx))
                                                  :executed-merged (plan-exec-ctx-executed-merged-count ctx)
                                                  :waves (getf cstats :waves 0)))))
                        (when (and max-bytes (> (estimate-datum-bytes response max-bytes) max-bytes))
                          (error 'plan-budget-error
                                 :reason (format nil "Plan response exceeds ~D-byte wire budget" max-bytes)))
                        (return response)))
                     ((branch-exit-frame-p (first rest-frames))
                      (let* ((bf (first rest-frames))
                             (val (resolve-ref-value (branch-exit-frame-return-ref bf) by-id))
                             (pf (second rest-frames)))
                        (record-exec-bytes ctx val)
                        (let ((new-ordered (publish-triple (branch-exit-frame-branch-id bf) val
                                                           (waves-frame-by-id pf)
                                                           (waves-frame-refs-by-target pf)
                                                           ctx (waves-frame-ordered-ids pf))))
                          (setf frames (cons (make-waves-frame
                                              (waves-frame-compiled pf)
                                              (waves-frame-next-index pf)
                                              (waves-frame-by-id pf)
                                              new-ordered
                                              :refs-by-target (waves-frame-refs-by-target pf)
                                              :saw-world (or (waves-frame-saw-world pf) saw-world))
                                             (cddr rest-frames))))))
                     ((splice-exit-frame-p (first rest-frames))
                      (let* ((sf (first rest-frames))
                             (val (resolve-ref-value (splice-exit-frame-return-ref sf) by-id))
                             (expected-type (splice-exit-frame-out-type sf))
                             (pf (second rest-frames)))
                        (unless (value-matches-type-p val expected-type)
                          (error 'plan-type-error
                                 :op :splice
                                 :reason (format nil "SPLICE return value ~A does not match declared :out-type ~S"
                                                 (format-diagnostic-value val) expected-type)))
                        (when (and (splice-exit-frame-parent-ctx sf) (splice-exit-frame-child-ctx sf))
                          (merge-exec-ctx (splice-exit-frame-parent-ctx sf) (splice-exit-frame-child-ctx sf))
                          (setf ctx (splice-exit-frame-parent-ctx sf)))
                        (record-exec-bytes ctx val)
                        (setf sandbox (splice-exit-frame-parent-sandbox sf)
                              splice-depth (max 0 (1- splice-depth)))
                        (let ((new-ordered (publish-triple (splice-exit-frame-splice-id sf) val
                                                           (waves-frame-by-id pf)
                                                           (waves-frame-refs-by-target pf)
                                                           ctx (waves-frame-ordered-ids pf))))
                          (setf frames (cons (make-waves-frame
                                              (waves-frame-compiled pf)
                                              (waves-frame-next-index pf)
                                              (waves-frame-by-id pf)
                                              new-ordered
                                              :refs-by-target (waves-frame-refs-by-target pf)
                                              :saw-world (or (waves-frame-saw-world pf) saw-world))
                                             (cddr rest-frames))))))
                     ((fallback-frame-p (first rest-frames))
                      (let* ((ff (first rest-frames))
                             (pf (second rest-frames)))
                        (when (eq (fallback-frame-phase ff) :primary)
                          (merge-exec-ctx (fallback-frame-parent-ctx ff) (fallback-frame-local-ctx ff))
                          (setf ctx (fallback-frame-parent-ctx ff)))
                        (let ((new-ordered (waves-frame-ordered-ids pf)))
                          (dolist (id (nreverse (copy-list ordered-ids)))
                            (setf new-ordered (publish-triple id (gethash id by-id)
                                                              (waves-frame-by-id pf)
                                                              (waves-frame-refs-by-target pf)
                                                              ctx new-ordered)))
                          (setf frames (cons (make-waves-frame
                                              (waves-frame-compiled pf)
                                              (waves-frame-next-index pf)
                                              (waves-frame-by-id pf)
                                              new-ordered
                                              :refs-by-target (waves-frame-refs-by-target pf)
                                              :saw-world (or (waves-frame-saw-world pf) saw-world))
                                             (cddr rest-frames))))))
                     (t
                      (setf frames rest-frames)))
                   (let* ((wave (svref waves-vec idx))
                          (wkind (plan-wave-kind wave))
                          (witems (plan-wave-items wave)))
                     (ecase wkind
                       (:suspend
                        (unless allow-suspend
                          (error 'plan-effect-error
                                 :reason "Plan encountered suspendable host effect without :allow-suspend t"))
                        (let* ((requests (build-host-requests witems by-id root registry ctx))
                               (suspended-frame (make-waves-frame
                                                 compiled (1+ idx) by-id ordered-ids
                                                 :refs-by-target refs-by-target
                                                 :saw-world saw-world
                                                 :pending-calls witems))
                               (new-frames (cons suspended-frame rest-frames))
                               (replay-policy (compute-replay-policy new-frames registry source-sexp executors))
                               (handle (fresh-continuation-handle))
                               (ctx-snap (snapshot-exec-ctx ctx))
                               (stat-owner (or (plan-exec-ctx-overlay-owner ctx) ctx))
                               (frame-bytes
                                 (let* ((cap *plan-max-resident-bytes*)
                                        (sum (+ 4096
                                                (plan-exec-ctx-acc-bytes ctx)
                                                (plan-exec-ctx-observation-bytes ctx)
                                                (estimate-datum-bytes requests cap)
                                                (if source-sexp (estimate-datum-bytes source-sexp cap) 0)))
                                        (seen-tables (make-hash-table :test #'eq)))
                                   (flet ((charge-table (tbl)
                                            (when (and tbl (not (gethash tbl seen-tables)))
                                              (setf (gethash tbl seen-tables) t)
                                              (maphash (lambda (k v)
                                                         (incf sum (+ (if (stringp k) (length k) 16)
                                                                      (estimate-datum-bytes v cap))))
                                                       tbl))))
                                     (charge-table by-id)
                                     (dolist (f rest-frames sum)
                                       (cond
                                         ((waves-frame-p f)
                                          (charge-table (waves-frame-by-id f)))
                                         ((and (fallback-frame-p f) (fallback-frame-parent-ctx-snapshot f))
                                          (incf sum (getf (fallback-frame-parent-ctx-snapshot f) :acc-bytes 0))
                                          (charge-table (fallback-frame-parent-by-id f)))
                                         ((and (splice-exit-frame-p f) (splice-exit-frame-parent-ctx f))
                                          (incf sum (+ (plan-exec-ctx-acc-bytes (splice-exit-frame-parent-ctx f))
                                                       (plan-exec-ctx-observation-bytes (splice-exit-frame-parent-ctx f))))
                                          (charge-table (splice-exit-frame-parent-by-id f))))))))
                               (est-bytes frame-bytes)
                               (cont (%make-resident-continuation
                                      :handle handle
                                      :workflow-id workflow-id
                                      :created-at (current-unix-seconds)
                                      :frames new-frames
                                      :root-compiled root-compiled
                                      :source-sexp source-sexp
                                      :root root
                                      :registry registry
                                      :cache cache
                                      :executors executors
                                      :strict-par strict-par
                                      :max-bytes max-bytes
                                      :sandbox sandbox
                                      :consistency consistency
                                      :splice-depth splice-depth
                                      :ctx-snapshot ctx-snap
                                      :pending-requests requests
                                      :replay-policy replay-policy
                                      :estimated-bytes est-bytes))
                               (partial (loop for id in (nreverse (copy-list ordered-ids))
                                              collect (list :id (copy-seq id)
                                                            :value (clone-plan-value (gethash id by-id))))))
                          (multiple-value-bind (committed-patches speculative-patches)
                              (collect-staged-patches-for-suspend new-frames ctx)
                            (let ((response
                                    (append
                                     (list :ok t
                                           :status :suspended
                                           :workflow-id (copy-seq workflow-id)
                                           :handle (copy-seq handle)
                                           :replay-policy (copy-list replay-policy)
                                           :requests requests
                                           :partial-results partial
                                           :staged-patches committed-patches
                                           :stats (list :executed (plan-exec-ctx-executed-count stat-owner)
                                                        :cache-hits (plan-exec-ctx-cache-hit-count stat-owner)))
                                     (when speculative-patches
                                       (list :speculative-staged-patches speculative-patches)))))
                              ;; Validate wire budget BEFORE registering the handle so undeliverable suspensions never leak.
                              (when (and max-bytes (> (estimate-datum-bytes response max-bytes) max-bytes))
                                (error 'plan-budget-error
                                       :reason (format nil "Suspended plan response exceeds ~D-byte wire budget" max-bytes)))
                              (store-resident-continuation cont)
                              (return response)))))
                       (:control
                        (let ((item (first witems))
                              (parent-next (make-waves-frame compiled (1+ idx) by-id ordered-ids
                                                             :refs-by-target refs-by-target
                                                             :saw-world saw-world)))
                          (etypecase item
                            (plan-branch
                             (let* ((take-then (evaluate-branch-predicate (plan-branch-predicate item) by-id))
                                    (arm-compiled (if take-then
                                                      (plan-branch-compiled-then item)
                                                      (plan-branch-compiled-else item)))
                                    (arm-ret (if take-then
                                                 (plan-branch-then-return item)
                                                 (plan-branch-else-return item)))
                                    (arm-by-id (copy-result-table by-id)))
                               (setf frames (list* (make-waves-frame arm-compiled 0 arm-by-id '()
                                                                     :refs-by-target (build-refs-by-target arm-compiled)
                                                                     :saw-world saw-world)
                                                   (make-branch-exit-frame (plan-branch-id item) arm-ret by-id)
                                                   parent-next
                                                   rest-frames))))
                            (plan-splice
                             (let ((raw-plan (resolve-ref-value (plan-splice-source-ref item) by-id)))
                               (multiple-value-bind (child-compiled ret-ref child-by-id child-sandbox)
                                   (compile-spliced-child item raw-plan by-id sandbox root registry strict-par
                                                          allow-suspend splice-depth)
                                 (let ((child-ctx (make-plan-exec-ctx
                                                   :max-bytes (plan-exec-ctx-max-bytes ctx)
                                                   :budget-owner (or (plan-exec-ctx-budget-owner ctx) ctx)
                                                   :overlay-owner (or (plan-exec-ctx-overlay-owner ctx) ctx)
                                                   :root root
                                                   :sandbox child-sandbox
                                                   :track-observations (plan-exec-ctx-track-observations ctx))))
                                   (setf sandbox child-sandbox
                                         splice-depth (1+ splice-depth)
                                         frames (list* (make-waves-frame child-compiled 0 child-by-id '()
                                                                         :refs-by-target (build-refs-by-target child-compiled)
                                                                         :saw-world saw-world)
                                                       (make-splice-exit-frame (plan-splice-id item) ret-ref by-id
                                                                               (plan-exec-ctx-sandbox ctx)
                                                                               ctx child-ctx
                                                                               (plan-splice-out-type item))
                                                       parent-next
                                                       rest-frames)
                                         ctx child-ctx)))))
                            (plan-retry
                             (let ((max-n (plan-retry-max-attempts item))
                                   (sub-compiled (plan-retry-compiled-body item)))
                               (loop for attempt from 1 to max-n
                                     do (checkpoint)
                                        (let ((attempt-ctx (make-plan-exec-ctx
                                                            :max-bytes (plan-exec-ctx-max-bytes ctx)
                                                            :overlay-owner (or (plan-exec-ctx-overlay-owner ctx) ctx)
                                                            :root root
                                                            :sandbox sandbox
                                                            :track-observations (plan-exec-ctx-track-observations ctx))))
                                          (handler-case
                                              (let ((sub-res (execute-plan-with-continuations
                                                              sub-compiled
                                                              :root root :registry registry :cache cache
                                                              :use-cache use-cache :executors executors
                                                              :strict-par strict-par :threads threads
                                                              :max-bytes max-bytes :sandbox sandbox
                                                              :allow-suspend nil :consistency consistency
                                                              :workflow-id workflow-id :splice-depth splice-depth
                                                              :initial-by-id by-id
                                                              :exec-ctx attempt-ctx)))
                                                (merge-exec-ctx ctx attempt-ctx)
                                                (dolist (entry (getf sub-res :results))
                                                  (setf ordered-ids (publish-triple (getf entry :id) (getf entry :value)
                                                                                    by-id refs-by-target ctx ordered-ids)))
                                                (setf frames (cons (make-waves-frame compiled (1+ idx) by-id ordered-ids
                                                                                     :refs-by-target refs-by-target
                                                                                     :saw-world saw-world)
                                                                   rest-frames))
                                                (return))
                                            ((or plan-budget-error algebraic-sandbox-error
                                                 plan-continuation-error plan-snapshot-stale-error)
                                              (e)
                                              (release-exec-bytes attempt-ctx)
                                              (error e))
                                            (error (e)
                                              (release-exec-bytes attempt-ctx)
                                              (when (= attempt max-n) (error e))))))))
                            (plan-fallback
                             (let* ((local-ctx (make-plan-exec-ctx
                                                :max-bytes (plan-exec-ctx-max-bytes ctx)
                                                :overlay-owner (or (plan-exec-ctx-overlay-owner ctx) ctx)
                                                :root root
                                                :sandbox sandbox
                                                :track-observations (plan-exec-ctx-track-observations ctx)))
                                    (prim-compiled (plan-fallback-compiled-primary item))
                                    (back-compiled (plan-fallback-compiled-backup item))
                                    (prim-by-id (copy-result-table by-id))
                                    (ff (make-fallback-frame (plan-fallback-backup item) back-compiled
                                                             by-id ctx local-ctx saw-world
                                                             :phase :primary
                                                             :parent-ctx-snapshot (snapshot-exec-ctx ctx))))
                               (setf ctx local-ctx
                                     frames (list* (make-waves-frame prim-compiled 0 prim-by-id '()
                                                                     :refs-by-target (build-refs-by-target prim-compiled)
                                                                     :saw-world saw-world)
                                                   ff parent-next rest-frames)))))))
                       (:compute
                        (let* ((single-wave-plan (make-compiled-plan
                                                  (list wave) '() '() root
                                                  (compiled-plan-effect-row compiled)
                                                  registry strict-par '()))
                               (triples (execute-scheduled-waves single-wave-plan registry cache executors
                                                                 use-cache threads by-id ctx strict-par saw-world)))
                          (dolist (it witems)
                            (when (item-has-unhandled-world-p it registry)
                              (setf saw-world t)))
                          (dolist (tr triples)
                            (setf ordered-ids (publish-triple (first tr) (second tr) by-id
                                                              refs-by-target ctx ordered-ids)))
                          (setf frames (cons (make-waves-frame compiled (1+ idx) by-id ordered-ids
                                                               :refs-by-target refs-by-target
                                                               :saw-world saw-world)
                                             rest-frames))))))))))
        ((or plan-budget-error algebraic-sandbox-error
             plan-continuation-error plan-snapshot-stale-error)
          (e)
          (error e))
        (error (e)
          ;; Centralized recovery: unwind to nearest primary `fallback-frame', releasing nested contexts.
          (let ((fb-pos (position-if (lambda (f)
                                       (and (fallback-frame-p f)
                                            (eq (fallback-frame-phase f) :primary)))
                                     rest-frames)))
            (unless fb-pos
              (error e))
            (dotimes (i fb-pos)
              (let ((skipped (nth i rest-frames)))
                (when (splice-exit-frame-p skipped)
                  (when (splice-exit-frame-child-ctx skipped)
                    (release-exec-bytes (splice-exit-frame-child-ctx skipped)))
                  (setf sandbox (splice-exit-frame-parent-sandbox skipped)
                        splice-depth (max 0 (1- splice-depth))))))
            (let* ((ff (nth fb-pos rest-frames))
                   (after-ff (nthcdr (1+ fb-pos) rest-frames))
                   (back-compiled (fallback-frame-backup-compiled ff))
                   (back-by-id (deep-copy-by-id (fallback-frame-parent-by-id ff)))
                   (backup-ff (make-fallback-frame
                               (fallback-frame-backup-node ff)
                               back-compiled
                               (fallback-frame-parent-by-id ff)
                               (fallback-frame-parent-ctx ff)
                               nil
                               (fallback-frame-saw-world ff)
                               :phase :backup)))
              (when (fallback-frame-local-ctx ff)
                (release-exec-bytes (fallback-frame-local-ctx ff)))
              (setf ctx (fallback-frame-parent-ctx ff)
                    sandbox (plan-exec-ctx-sandbox ctx)
                    frames (list* (make-waves-frame
                                   back-compiled 0 back-by-id '()
                                   :refs-by-target (build-refs-by-target back-compiled)
                                   :saw-world (fallback-frame-saw-world ff))
                                  backup-ff
                                  after-ff)))))))))

(defun execute-plan-with-continuations (compiled &key (root ".") (registry *default-op-registry*)
                                                      (cache *kernel-plan-cache*) (use-cache t)
                                                      executors (strict-par nil) (threads 4)
                                                      (max-bytes *plan-max-wire-bytes*)
                                                      sandbox (allow-suspend nil)
                                                      (consistency :snapshot) workflow-id
                                                      source-sexp (splice-depth 0) initial-by-id
                                                      exec-ctx)
  "Execute COMPILED using the wave-boundary continuation frame machine."
  (let* ((wf-id (or (and (stringp workflow-id) (plusp (length workflow-id)) workflow-id)
                    (format nil "wf-~A" (lispm-kernel/merkle:octets-hex (random-octets 8)))))
         (ctx (or exec-ctx (make-plan-exec-ctx :max-bytes max-bytes :root root :sandbox sandbox
                                               :track-observations (and allow-suspend t))))
         (by-id (if initial-by-id (copy-result-table initial-by-id) (make-hash-table :test #'equal)))
         (init-frame (make-waves-frame compiled 0 by-id '()
                                       :refs-by-target (build-refs-by-target compiled))))
    (run-frame-machine (list init-frame) ctx registry cache executors use-cache threads strict-par
                       root max-bytes sandbox allow-suspend consistency wf-id
                       compiled source-sexp splice-depth)))

;;;; Resolution Validation & `resume-plan'

(defun validate-and-apply-resolutions (requests raw-resolutions by-id refs-by-target ctx ordered-ids)
  "Validate RAW-RESOLUTIONS (`((:id ID :value VAL [:present t]) ...)') against REQUESTS and inject into BY-ID."
  (unless (proper-list-p raw-resolutions)
    (error 'plan-continuation-error :reason "Resolutions must be a proper list of (:id ID :value VAL) records"))
  (let ((by-req-id (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal)))
    (dolist (req requests)
      (setf (gethash (getf req :id) by-req-id) req))
    (dolist (entry raw-resolutions)
      (unless (and (consp entry) (valid-plist-p entry))
        (error 'plan-continuation-error
               :reason (format nil "Resolution entry must be a proper plist, got ~A"
                               (format-diagnostic-value entry))))
      (let* ((id (getf entry :id))
             (missing (load-time-value (cons nil nil)))
             (val (getf entry :value missing)))
        (unless (and (stringp id) (plusp (length id)))
          (error 'plan-continuation-error :reason "Resolution entry missing non-empty string :id"))
        (when (eq val missing)
          (error 'plan-continuation-error
                 :reason (format nil "Resolution for ~S missing explicit :value key" id)))
        (let ((req (gethash id by-req-id)))
          (unless req
            (error 'plan-continuation-error
                   :reason (format nil "Unexpected resolution for non-pending call id ~S" id)))
          (when (gethash id seen)
            (error 'plan-continuation-error
                   :reason (format nil "Duplicate resolution for call id ~S" id)))
          (let ((out-type (getf req :out-type :any)))
            (unless (value-matches-type-p val out-type)
              (error 'plan-type-error
                     :op (getf req :op)
                     :reason (format nil "Resolution value ~A does not match expected type ~S for ~S"
                                     (format-diagnostic-value val) out-type id))))
          (setf (gethash id seen) t)
          (record-exec-bytes ctx val)
          (setf ordered-ids (publish-triple id (clone-plan-value val) by-id refs-by-target ctx ordered-ids)))))
    (dolist (req requests)
      (unless (gethash (getf req :id) seen)
        (error 'plan-continuation-error
               :reason (format nil "Missing resolution for pending call id ~S" (getf req :id)))))
    ordered-ids))

(defun clone-frames-for-resume (frames innermost-snap root max-bytes eff-policy req-policy)
  "Clone mutable result tables and reconstruct nested splice/fallback contexts bottom-up.
Returns (values CLONED-FRAMES INNERMOST-CTX) so execution and every boundary frame share
exact context identity, narrowed sandboxes, and accurate budget/overlay ownership."
  (let* ((outer-to-inner (reverse frames))
         (boundaries '()))
    ;; Collect context-splitting boundaries from outermost to innermost.
    (dolist (f outer-to-inner)
      (cond
        ((and (splice-exit-frame-p f) (splice-exit-frame-parent-ctx f))
         (push (list :splice
                     (snapshot-exec-ctx (splice-exit-frame-parent-ctx f))
                     (narrow-sandbox-policy (splice-exit-frame-parent-sandbox f) req-policy))
               boundaries))
        ((and (fallback-frame-p f) (eq (fallback-frame-phase f) :primary))
         (let ((saved-sb (plan-exec-ctx-sandbox (fallback-frame-parent-ctx f))))
           (push (list :fallback-primary
                       (or (fallback-frame-parent-ctx-snapshot f)
                           (snapshot-exec-ctx (fallback-frame-parent-ctx f)))
                       (narrow-sandbox-policy saved-sb req-policy))
                 boundaries)))))
    (setf boundaries (nreverse boundaries))
    ;; Build restored contexts C_0 (outermost) .. C_k (innermost).
    (let* ((k (length boundaries))
           (level-ctxs (make-array (1+ k)))
           (level-specs (append (mapcar (lambda (b) (cons (second b) (third b))) boundaries)
                                (list (cons innermost-snap eff-policy)))))
      (setf (aref level-ctxs 0)
            (restore-exec-ctx (car (first level-specs)) root max-bytes (cdr (first level-specs))))
      ;; Preserve live root owner accounting accumulated while inside nested fallback primaries.
      (let ((root-ctx (aref level-ctxs 0)))
        (setf (plan-exec-ctx-executed-count root-ctx)
              (max (plan-exec-ctx-executed-count root-ctx)
                   (getf innermost-snap :owner-executed-count (getf innermost-snap :executed-count 0)))
              (plan-exec-ctx-cache-hit-count root-ctx)
              (max (plan-exec-ctx-cache-hit-count root-ctx)
                   (getf innermost-snap :owner-cache-hit-count (getf innermost-snap :cache-hit-count 0)))
              (plan-exec-ctx-clone-bytes root-ctx)
              (max (plan-exec-ctx-clone-bytes root-ctx)
                   (getf innermost-snap :owner-clone-bytes (getf innermost-snap :clone-bytes 0)))
              (plan-exec-ctx-executed-merged-count root-ctx)
              (max (plan-exec-ctx-executed-merged-count root-ctx)
                   (getf innermost-snap :owner-executed-merged-count
                         (getf innermost-snap :executed-merged-count 0)))))
      (loop for i from 1 to k
            for b in boundaries
            for spec in (rest level-specs)
            for pctx = (aref level-ctxs (1- i))
            do (setf (aref level-ctxs i)
                     (ecase (first b)
                       (:splice
                        (restore-exec-ctx (car spec) root max-bytes (cdr spec)
                                          :budget-owner (or (plan-exec-ctx-budget-owner pctx) pctx)
                                          :overlay-owner (or (plan-exec-ctx-overlay-owner pctx) pctx)
                                          :zero-acc-bytes t))
                       (:fallback-primary
                        (restore-exec-ctx (car spec) root max-bytes (cdr spec)
                                          :budget-owner nil
                                          :overlay-owner (or (plan-exec-ctx-overlay-owner pctx) pctx)
                                          :zero-acc-bytes nil)))))
      ;; Walk outermost-to-innermost, pushing onto CLONED so result is innermost-first.
      (let ((cloned '())
            (level 0))
        (dolist (f outer-to-inner)
          (etypecase f
            (waves-frame
             (push (make-waves-frame (waves-frame-compiled f)
                                     (waves-frame-next-index f)
                                     (copy-result-table (waves-frame-by-id f))
                                     (copy-list (waves-frame-ordered-ids f))
                                     :refs-by-target (waves-frame-refs-by-target f)
                                     :saw-world (waves-frame-saw-world f)
                                     :pending-calls (waves-frame-pending-calls f))
                   cloned))
            (branch-exit-frame
             (push f cloned))
            (splice-exit-frame
             (if (splice-exit-frame-parent-ctx f)
                 (let* ((pctx (aref level-ctxs level))
                        (cctx (aref level-ctxs (1+ level))))
                   (push (make-splice-exit-frame (splice-exit-frame-splice-id f)
                                                 (splice-exit-frame-return-ref f)
                                                 (copy-result-table (splice-exit-frame-parent-by-id f))
                                                 (plan-exec-ctx-sandbox pctx)
                                                 pctx
                                                 cctx
                                                 (splice-exit-frame-out-type f))
                         cloned)
                   (incf level))
                 (push (make-splice-exit-frame (splice-exit-frame-splice-id f)
                                               (splice-exit-frame-return-ref f)
                                               (copy-result-table (splice-exit-frame-parent-by-id f))
                                               (narrow-sandbox-policy (splice-exit-frame-parent-sandbox f) req-policy)
                                               nil
                                               (aref level-ctxs level)
                                               (splice-exit-frame-out-type f))
                       cloned)))
            (fallback-frame
             (if (eq (fallback-frame-phase f) :backup)
                 (push (make-fallback-frame (fallback-frame-backup-node f)
                                            (fallback-frame-backup-compiled f)
                                            (copy-result-table (fallback-frame-parent-by-id f))
                                            (aref level-ctxs level)
                                            nil
                                            (fallback-frame-saw-world f)
                                            :phase :backup
                                            :parent-ctx-snapshot (fallback-frame-parent-ctx-snapshot f))
                       cloned)
                 (let* ((pctx (aref level-ctxs level))
                        (cctx (aref level-ctxs (1+ level))))
                   (push (make-fallback-frame (fallback-frame-backup-node f)
                                              (fallback-frame-backup-compiled f)
                                              (copy-result-table (fallback-frame-parent-by-id f))
                                              pctx
                                              cctx
                                              (fallback-frame-saw-world f)
                                              :phase :primary
                                              :parent-ctx-snapshot (fallback-frame-parent-ctx-snapshot f))
                         cloned)
                   (incf level))))))
        (values cloned (aref level-ctxs k))))))

(defun collect-all-frame-observations (snap frames)
  "Collect observations from SNAP and every active fallback or splice parent frame in O(N).
Deduplicates only identical (path, stamp) entries so conflicting stamps across parent/child are preserved."
  (let ((acc '())
        (seen (make-hash-table :test #'equal)))
    (flet ((add-obs (obs-list)
             (dolist (o obs-list)
               (let ((p (getf o :path)))
                 (if (stringp p)
                     (let ((prev-list (gethash p seen)))
                       (unless (some (lambda (prev) (obs-stamp-equal-p prev o)) prev-list)
                         (setf (gethash p seen) (cons o prev-list))
                         (push o acc)))
                     (push o acc))))))
      (add-obs (getf snap :observations))
      (dolist (f frames)
        (cond
          ((and (fallback-frame-p f) (fallback-frame-parent-ctx-snapshot f))
           (add-obs (getf (fallback-frame-parent-ctx-snapshot f) :observations)))
          ((and (splice-exit-frame-p f) (splice-exit-frame-parent-ctx f))
           (add-obs (sb-thread:with-mutex ((plan-exec-ctx-lock (splice-exit-frame-parent-ctx f)))
                      (reverse (plan-exec-ctx-observations (splice-exit-frame-parent-ctx f)))))))))
    (nreverse acc)))

(defun verify-frame-sandboxes (frames top-sandbox)
  "Verify each `waves-frame' in FRAMES against its own scoped sandbox policy."
  (let ((cur-sb top-sandbox))
    (dolist (f frames t)
      (cond
        ((waves-frame-p f)
         (when cur-sb
           (verify-algebraic-sandbox (waves-frame-compiled f) cur-sb)))
        ((splice-exit-frame-p f)
         (setf cur-sb (splice-exit-frame-parent-sandbox f)))))))

(defun resume-plan (handle-or-snapshot resolutions &key (use-cache t) (threads 4) sandbox consistency)
  "Resume a suspended continuation HANDLE-OR-SNAPSHOT with proper-list RESOLUTIONS.
Validates policy, filesystem topology/observations, and resolutions BEFORE consuming `:one-shot'."
  (let* ((resident-p (stringp handle-or-snapshot))
         (cont (if resident-p
                   (lookup-resident-continuation handle-or-snapshot)
                   (restore-durable-continuation handle-or-snapshot :sandbox sandbox)))
         (root (resident-continuation-root cont))
         (req-policy (when sandbox (parse-algebraic-sandbox sandbox root)))
         (eff-policy (narrow-sandbox-policy (resident-continuation-sandbox cont) req-policy))
         (eff-consistency (validate-consistency-mode (or consistency (resident-continuation-consistency cont))))
         (snap (resident-continuation-ctx-snapshot cont)))
    ;; Re-verify filesystem topology for all active compiled plans (both :snapshot and :frozen-prefix).
    (dolist (f (resident-continuation-frames cont))
      (when (waves-frame-p f)
        (verify-compiled-fs-assumptions (waves-frame-compiled f))))
    (when (eq eff-consistency :snapshot)
      (verify-observation-set (collect-all-frame-observations snap (resident-continuation-frames cont))))
    (multiple-value-bind (cloned-frames ctx)
        (clone-frames-for-resume (resident-continuation-frames cont)
                                 snap root (resident-continuation-max-bytes cont) eff-policy req-policy)
      (let* ((_ (verify-frame-sandboxes cloned-frames eff-policy))
             (top (first cloned-frames))
             ;; Validate all resolutions BEFORE atomic one-shot admission!
             (new-ordered (validate-and-apply-resolutions
                           (resident-continuation-pending-requests cont)
                           resolutions
                           (waves-frame-by-id top)
                           (waves-frame-refs-by-target top)
                           ctx
                           (waves-frame-ordered-ids top)))
             (updated-top (make-waves-frame (waves-frame-compiled top)
                                            (waves-frame-next-index top)
                                            (waves-frame-by-id top)
                                            new-ordered
                                            :refs-by-target (waves-frame-refs-by-target top)
                                            :saw-world (waves-frame-saw-world top)))
             (next-frames (cons updated-top (rest cloned-frames))))
        (declare (ignore _))
        (when resident-p
          (commit-one-shot-admission cont))
        (run-frame-machine next-frames ctx
                           (resident-continuation-registry cont)
                           (resident-continuation-cache cont)
                           (resident-continuation-executors cont)
                           use-cache threads
                           (resident-continuation-strict-par cont)
                           root
                           (resident-continuation-max-bytes cont)
                           eff-policy
                           t
                           eff-consistency
                           (resident-continuation-workflow-id cont)
                           (resident-continuation-root-compiled cont)
                           (resident-continuation-source-sexp cont)
                           (resident-continuation-splice-depth cont))))))

;;;; Kernel Wire Jobs (:plan-resume, :plan-abort, and :plan-export)

(define-job (plan-export :class :io) (input)
  "Export a top-level durable resident continuation `:handle' as an authenticated snapshot."
  (unless *experimental-plan*
    (job-error "Experimental plan IR is disabled (pass --experimental-plan or set LISPM_KERNEL_EXPERIMENTAL_PLAN=1)"))
  (destructuring-bind (&key handle) input
    (handler-case
        (let ((payload (export-durable-continuation handle)))
          (when (> (estimate-datum-bytes payload *plan-max-wire-bytes*) *plan-max-wire-bytes*)
            (error 'plan-budget-error
                   :reason (format nil "Exported continuation snapshot exceeds ~D-byte wire budget"
                                   *plan-max-wire-bytes*)))
          payload)
      (plan-error (condition)
        (job-error "~A" condition)))))

(define-job (plan-resume :class :io) (input)
  "Resume a suspended plan continuation (`:handle' or authenticated `:snapshot') with `:resolutions'."
  (unless *experimental-plan*
    (job-error "Experimental plan IR is disabled (pass --experimental-plan or set LISPM_KERNEL_EXPERIMENTAL_PLAN=1)"))
  (destructuring-bind (&key handle snapshot resolutions (use-cache t) (threads 4) sandbox consistency) input
    (check-type threads (integer 1 32))
    (handler-case
        (let* ((target (cond ((and handle snapshot)
                              (error 'plan-continuation-error
                                     :reason "Specify either :handle or :snapshot, not both"))
                             (handle handle)
                             (snapshot snapshot)
                             (t (error 'plan-continuation-error
                                       :reason ":plan-resume requires :handle or :snapshot"))))
               (payload (resume-plan target resolutions
                                     :use-cache (and use-cache t)
                                     :threads threads
                                     :sandbox sandbox
                                     :consistency consistency)))
          (when (> (estimate-datum-bytes payload *plan-max-wire-bytes*) *plan-max-wire-bytes*)
            (error 'plan-budget-error
                   :reason (format nil "Plan resume response exceeds ~D-byte wire budget"
                                   *plan-max-wire-bytes*)))
          payload)
      (plan-error (condition)
        (job-error "~A" condition)))))

(define-job (plan-abort :class :io) (input)
  "Abort and retire a resident continuation `:handle'."
  (unless *experimental-plan*
    (job-error "Experimental plan IR is disabled (pass --experimental-plan or set LISPM_KERNEL_EXPERIMENTAL_PLAN=1)"))
  (destructuring-bind (&key handle) input
    (handler-case
        (abort-plan-continuation handle)
      (plan-error (condition)
        (job-error "~A" condition)))))
