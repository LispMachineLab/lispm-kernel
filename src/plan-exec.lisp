;;;; plan-exec.lisp --- Bounded stamp cache, fail-closed handlers, recovery, and parallel executor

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

;;; Stateful side-effect boundary for `lispm-kernel/plan':
;;;   - Bounded, lock-minimal file-stamp / epoch cache (`plan-cache')
;;;   - Fail-closed algebraic effect handlers (`:stage-patch', `:overlay', `:mock')
;;;   - Forward blank-preserving file reader returning exact read stamp
;;;   - Branch-isolated `retry' / `fallback' execution and `parallel-map' waves
;;;   - Kernel wire jobs (`:plan-compile', `:plan-run')

(in-package #:lispm-kernel/plan)

;;;; Bounded lock-minimal stamp & epoch cache

(defparameter *plan-cache-max-entries* 1024
  "Maximum entries retained in a `plan-cache' before eviction.")

(defstruct (cache-entry (:constructor make-cache-entry (value stamp epoch)) (:copier nil))
  "One cached result validated by file STAMP or global EPOCH."
  (value nil :type t :read-only t)
  (stamp nil :type (or null stamp) :read-only t)
  (epoch 0 :type (integer 0) :read-only t))

(defstruct (plan-cache (:constructor make-plan-cache ()) (:copier nil))
  "Thread-safe bounded stamp/epoch cache for pure and read-fs plan calls."
  (lock (sb-thread:make-mutex :name "plan-cache") :read-only t)
  (entries (make-hash-table :test #'equal) :type hash-table :read-only t)
  (epoch 0 :type (integer 0)))

(defun plan-cache-clear (cache)
  "Remove all entries from CACHE and advance its epoch."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (clrhash (plan-cache-entries cache))
    (incf (plan-cache-epoch cache)))
  t)

(defun plan-cache-bump-epoch (cache)
  "Increment CACHE's filesystem epoch."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (incf (plan-cache-epoch cache))))

(defun cache-key-matches-path-p (key path)
  "Return true when cache KEY references filesystem PATH (exact or parent directory)."
  (and (consp key)
       (or (and (stringp (second key)) (path-prefix-p (second key) path))
           (and (valid-plist-p (cdr key))
                (let ((kp (getf (cdr key) :path)))
                  (and (stringp kp) (path-prefix-p kp path))))
           (and (consp (second key))
                (valid-plist-p (second key))
                (let ((kp (getf (second key) :path)))
                  (and (stringp kp) (path-prefix-p kp path)))))))

(defun plan-cache-invalidate-path (cache path)
  "Remove cached entries referencing PATH from CACHE and bump epoch."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (maphash (lambda (k v)
               (declare (ignore v))
               (when (cache-key-matches-path-p k path)
                 (remhash k (plan-cache-entries cache))))
             (plan-cache-entries cache))
    (incf (plan-cache-epoch cache)))
  t)

(defun plan-cache-store-entry (cache key entry)
  "Insert ENTRY under KEY into CACHE while enforcing `*plan-cache-max-entries*'."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (let ((tbl (plan-cache-entries cache)))
      (when (and (>= (hash-table-count tbl) *plan-cache-max-entries*)
                 (not (nth-value 1 (gethash key tbl))))
        (clrhash tbl))
      (setf (gethash key tbl) entry))))

(defun plan-cache-evict-if-same (cache key entry)
  "Remove KEY from CACHE only if it still maps to ENTRY."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (when (eq (gethash key (plan-cache-entries cache)) entry)
      (remhash key (plan-cache-entries cache)))))

(defun plan-cache-lookup (cache call spec)
  "Look up CALL in CACHE without holding the mutex across `stat' syscalls.
Returns (values VALUE HIT-P)."
  (when (op-cacheable-p spec)
    (let ((ckey (plan-call-canonical-key call))
          (entry nil)
          (cur-epoch 0))
      (sb-thread:with-mutex ((plan-cache-lock cache))
        (setf entry (gethash ckey (plan-cache-entries cache))
              cur-epoch (plan-cache-epoch cache)))
      (when entry
        (cond
          ((op-pure-p spec)
           (values (cache-entry-value entry) t))
          ((and (eq (op-spec-effect spec) :read-fs)
                (cache-entry-stamp entry)
                (stringp (plan-call-resource call)))
           ;; Perform stat outside the mutex.
           (let ((cur (file-stamp (plan-call-resource call) :follow t)))
             (if (and cur (stamp= cur (cache-entry-stamp entry)))
                 (values (cache-entry-value entry) t)
                 (progn
                   (plan-cache-evict-if-same cache ckey entry)
                   (values nil nil)))))
          ((and (eq (op-spec-effect spec) :read-fs)
                (null (cache-entry-stamp entry))
                (stringp (plan-call-resource call)))
           ;; Never trust unstamped negative file-stat results across external creates.
           (plan-cache-evict-if-same cache ckey entry)
           (values nil nil))
          ((eql (cache-entry-epoch entry) cur-epoch)
           (values (cache-entry-value entry) t))
          (t
           (plan-cache-evict-if-same cache ckey entry)
           (values nil nil)))))))

(defun plan-cache-store (cache call spec value &optional observed-stamp)
  "Store VALUE for CALL in CACHE with OBSERVED-STAMP (or epoch for directory/pure ops)."
  (when (op-cacheable-p spec)
    (let* ((ckey (plan-call-canonical-key call))
           (eff (op-spec-effect spec))
           (res (plan-call-resource call))
           (st (or observed-stamp
                   (when (and (eq eff :read-fs) (stringp res))
                     (file-stamp res :follow t)))))
      ;; Do not cache negative file-stat results (no valid stamp).
      (unless (and (eq eff :read-fs) (stringp res) (not (stamp-p st)))
        (let ((ep (sb-thread:with-mutex ((plan-cache-lock cache))
                    (plan-cache-epoch cache))))
          (plan-cache-store-entry cache ckey (make-cache-entry value st ep))))))
  value)

(defvar *kernel-plan-cache* (make-plan-cache)
  "Kernel-wide stamp/epoch cache cleared on `(clear-caches)'.")

(defun plan-cache-get-file (key path &optional (cache *kernel-plan-cache*))
  "Look up KEY in CACHE validated against PATH's current `file-stamp' outside lock.
Returns (values VALUE HIT-P)."
  (let ((entry (sb-thread:with-mutex ((plan-cache-lock cache))
                 (gethash key (plan-cache-entries cache)))))
    (when (and entry (cache-entry-stamp entry))
      (let ((cur (file-stamp path :follow t)))
        (if (and cur (stamp= cur (cache-entry-stamp entry)))
            (values (cache-entry-value entry) t)
            (progn
              (plan-cache-evict-if-same cache key entry)
              (values nil nil)))))))

(defun plan-cache-put-file (key path stamp value &optional (cache *kernel-plan-cache*))
  "Store VALUE for KEY in CACHE validated by file STAMP of PATH."
  (declare (ignore path))
  (when (stamp-p stamp)
    (let ((ep (sb-thread:with-mutex ((plan-cache-lock cache))
                (plan-cache-epoch cache))))
      (plan-cache-store-entry cache key (make-cache-entry value stamp ep))))
  value)

(defun plan-cache-invalidate-kernel-path (path)
  "Invalidate PATH in `*kernel-plan-cache*'."
  (plan-cache-invalidate-path *kernel-plan-cache* path))

(defun plan-cache-bump-kernel-epoch ()
  "Advance `*kernel-plan-cache*' epoch after an opaque mutation."
  (plan-cache-bump-epoch *kernel-plan-cache*))

(defun clear-plan-caches ()
  "Clear `*kernel-plan-cache*'."
  (plan-cache-clear *kernel-plan-cache*))

(pushnew 'clear-plan-caches *cache-clearers*)

;;;; Execution context & fail-closed algebraic effect handlers

(defstruct (plan-exec-ctx (:constructor make-plan-exec-ctx ()) (:copier nil))
  "Thread-safe execution context collecting staged patches for `:stage-patch' handlers."
  (lock (sb-thread:make-mutex :name "plan-exec-ctx") :read-only t)
  (staged-patches '() :type list))

(defun record-staged-patch (ctx patch)
  "Append PATCH to CTX's staged patches safely."
  (when ctx
    (sb-thread:with-mutex ((plan-exec-ctx-lock ctx))
      (push patch (plan-exec-ctx-staged-patches ctx)))))

(defun merge-exec-ctx (parent child)
  "Commit all staged patches from CHILD into PARENT preserving order."
  (when (and parent child)
    (let ((patches (sb-thread:with-mutex ((plan-exec-ctx-lock child))
                     (reverse (plan-exec-ctx-staged-patches child)))))
      (dolist (p patches)
        (record-staged-patch parent p)))))

(defun overlay-lookup (config path root)
  "Look up PATH in an `:overlay' handler CONFIG list of `(KEY . TEXT)' or `(KEY TEXT)'."
  (let ((norm-target (and (stringp path) (normalize-plan-path root path))))
    (dolist (entry config (values nil nil))
      (when (consp entry)
        (let* ((k (car entry))
               (v (if (consp (cdr entry)) (cadr entry) (cdr entry)))
               (norm-k (and (stringp k) (normalize-plan-path root k))))
          (when (and norm-target (or (equal k path) (equal norm-k norm-target)))
            (return (values v t))))))))

(defun try-apply-effect-handler (call spec ctx root)
  "Attempt to handle CALL via its lexical handler stack (fail-closed when discharged).
Returns (values VALUE HANDLED-P)."
  (let ((eff (op-spec-effect spec))
        (op (plan-call-op call)))
    (dolist (frame (plan-call-handlers call) (values nil nil))
      (destructuring-bind (h-eff strategy config) frame
        (when (eq h-eff eff)
          (ecase strategy
            (:mock
             (return (values config t)))
            (:stage-patch
             (let ((patch (list :id (plan-call-id call)
                                :op op
                                :path (plan-call-resource call)
                                :args (plan-call-args call))))
               (record-staged-patch ctx patch)
               ;; Preserve declared `:boolean' out-type of `:write-file' / `:edit-file'.
               (return (values t t))))
            (:overlay
             (let ((path (getf (plan-call-args call) :path)))
               (multiple-value-bind (val found-p)
                   (overlay-lookup config path root)
                 (case op
                   (:read-file
                    (if (and found-p (stringp val))
                        (return (values val t))
                        ;; Fail closed: never escape to real filesystem when :read-fs is discharged.
                        (error 'plan-effect-error
                               :reason (format nil "Overlay miss for ~A (isolated from disk)" path))))
                   (:stat-file
                    (if (and found-p (stringp val))
                        (return (values (list :exists t :kind :regular
                                              :size (length val) :mtime 0 :ctime 0 :inode 0)
                                        t))
                        (return (values (list :exists nil) t))))
                   (otherwise
                    (error 'plan-effect-error
                           :reason (format nil ":overlay handler does not support ~S" op)))))))))))))

;;;; Built-in kernel executors (forward blank-preserving reader + exact read stamp)

(defun read-forward-lines (stream offset limit max-bytes)
  "Read lines from STREAM starting at 1-based OFFSET, preserving empty lines."
  (let ((buf (make-array 8192 :element-type '(unsigned-byte 8)))
        (pending (make-array 0 :element-type '(unsigned-byte 8)))
        (line-no 0)
        (kept '())
        (kept-bytes 0)
        (stop-early nil))
    (flet ((consume-line (raw)
             (incf line-no)
             (let* ((len (length raw))
                    (trim-len (if (and (plusp len) (= (aref raw (1- len)) 13))
                                  (1- len)
                                  len)))
               (cond
                 ((< line-no offset) nil)
                 ((< (length kept) limit)
                  (if (>= kept-bytes max-bytes)
                      (setf stop-early t)
                      (let ((take (min trim-len (- max-bytes kept-bytes))))
                        (push (octets-text raw 0 take) kept)
                        (incf kept-bytes (1+ take)))))
                 (t (setf stop-early t))))))
      (loop until stop-early
            for count = (read-sequence buf stream)
            while (plusp count)
            do (checkpoint)
               (let* ((combined (if (plusp (length pending))
                                    (concatenate '(vector (unsigned-byte 8))
                                                 pending (subseq buf 0 count))
                                    (subseq buf 0 count)))
                      (end (length combined))
                      (pos 0))
                 (loop for nl = (position 10 combined :start pos :end end)
                       while (and nl (not stop-early))
                       do (consume-line (subseq combined pos nl))
                          (setf pos (1+ nl)))
                 (setf pending (if stop-early #() (subseq combined pos end)))))
      (when (and (not stop-early) (plusp (length pending)))
        (consume-line pending))
      (format nil "~{~A~^~%~}" (nreverse kept)))))

(defun exec-read-file-op (args)
  "Read bounded lines forward from `:path' preserving blank lines; return (values TEXT STAMP)."
  (let* ((path (getf args :path))
         (offset (max 1 (or (getf args :offset) 1)))
         (limit (min 2000 (max 1 (or (getf args :limit) 2000))))
         (handled nil)
         (text "")
         (read-stamp nil))
    (with-regular-file (stream stamp path)
      (when (stamp-p stamp)
        (setf handled t
              read-stamp stamp
              text (read-forward-lines stream offset limit (* 2 1024 1024)))))
    (unless handled
      (error 'plan-effect-error :reason (format nil "Cannot read file: ~A" path)))
    (values text read-stamp)))

(defun exec-stat-file-op (args)
  "Return (values PLIST STAMP) describing the nanosecond file stamp of `:path'."
  (let* ((path (getf args :path))
         (st (file-stamp path :follow t)))
    (if st
        (values (list :exists t
                      :kind (stamp-kind st)
                      :size (stamp-size st)
                      :mtime (stamp-mtime st)
                      :ctime (stamp-ctime st)
                      :inode (stamp-inode st))
                st)
        (values (list :exists nil) nil))))

(defun exec-list-dir-op (args)
  "Return sorted entry names in directory `:path' (empty list for empty dir, error if absent)."
  (let* ((path (getf args :path))
         (st (file-stamp path :follow t)))
    (unless (and st (eq (stamp-kind st) :directory))
      (error 'plan-effect-error :reason (format nil "Cannot list directory: ~A" path)))
    (values (sort (copy-list (directory-names path)) #'string<) nil)))

(defun run-builtin-op (op args)
  "Execute built-in kernel OP on ARGS; return (values VALUE OBSERVED-STAMP)."
  (case op
    (:echo (values (getf args :value) nil))
    (:read-file (exec-read-file-op args))
    (:stat-file (exec-stat-file-op args))
    (:list-dir (exec-list-dir-op args))
    (otherwise
     (error 'plan-effect-error
            :reason (format nil "No kernel executor registered for operator ~S" op)))))

;;;; Dataflow resolution, branch-isolated recovery, and wave execution

(defun resolve-plan-call (call by-id root registry)
  "Resolve `plan-arg-ref' values in CALL from BY-ID, validate types, and normalize new paths."
  (let* ((args (plan-call-args call))
         (has-ref (loop for (_k v) on args by #'cddr thereis (plan-arg-ref-p v))))
    (if (not has-ref)
        call
        (let* ((spec (find-op-spec (plan-call-op call) registry))
               (resolved-raw
                 (loop for (k v) on args by #'cddr
                       append (list k
                                    (if (plan-arg-ref-p v)
                                        (let* ((tid (plan-arg-ref-target-id v))
                                               (fld (plan-arg-ref-field v)))
                                          (multiple-value-bind (val found-p) (gethash tid by-id)
                                            (unless found-p
                                              (error 'plan-type-error
                                                     :op (plan-call-op call) :field k
                                                     :reason (format nil "Unresolved dataflow target ~S" tid)))
                                            (let ((extracted
                                                    (if fld
                                                        (if (valid-plist-p val)
                                                            (getf val fld)
                                                            (error 'plan-type-error
                                                                   :op (plan-call-op call) :field k
                                                                   :reason (format nil "Expected plist from ~S for :field ~S, got ~S"
                                                                                   tid fld val)))
                                                        val)))
                                              ;; Normalize newly substituted :path values once against root.
                                              (if (and (eq k :path) (stringp extracted))
                                                  (normalize-plan-path root extracted)
                                                  extracted))))
                                        v))))
               ;; Already-literal paths were normalized during canonicalization; do not re-prepend root.
               (canon-args (canonicalize-call-args resolved-raw root :normalize-paths nil))
               (res-fn (and spec (op-spec-resource-fn spec)))
               (resource (if res-fn (funcall res-fn canon-args root) :all))
               (handlers (plan-call-handlers call))
               (resolved (make-plan-call (plan-call-id call) (plan-call-op call) canon-args
                                         :canonical-key (list* (plan-call-op call) canon-args
                                                               (when handlers (list :handlers handlers)))
                                         :resource resource
                                         :effectful (plan-call-effectful call)
                                         :handlers handlers)))
          (check-call-schema resolved spec)
          resolved))))

(defun copy-result-table (src)
  "Return a shallow copy of hash-table SRC."
  (let ((dst (make-hash-table :test #'equal)))
    (when src
      (maphash (lambda (k v) (setf (gethash k dst) v)) src))
    dst))

(defun execute-single-call (call registry cache executors use-cache &optional by-id (root ".") ctx)
  "Execute CALL through handlers, cache, or executor; return (values ID VALUE CACHED-P)."
  (let* ((effective (if by-id (resolve-plan-call call by-id root registry) call))
         (spec (find-op-spec (plan-call-op effective) registry))
         (custom (and executors (gethash (plan-call-op effective) executors)))
         ;; Isolate custom executors from the shared cache.
         (cache-active (and use-cache cache (null custom))))
    (multiple-value-bind (hval handled-p)
        (try-apply-effect-handler effective spec ctx root)
      (when handled-p
        (return-from execute-single-call (values (plan-call-id effective) hval nil))))
    (when cache-active
      (multiple-value-bind (cached hit-p) (plan-cache-lookup cache effective spec)
        (when hit-p
          (return-from execute-single-call (values (plan-call-id effective) cached t)))))
    (multiple-value-bind (value observed-stamp)
        (if custom
            (values (funcall custom (plan-call-args effective)) nil)
            (run-builtin-op (plan-call-op effective) (plan-call-args effective)))
      (when cache-active
        (if (effect-write-p (op-spec-effect spec))
            (if (stringp (plan-call-resource effective))
                (plan-cache-invalidate-path cache (plan-call-resource effective))
                (plan-cache-bump-epoch cache))
            (plan-cache-store cache effective spec value observed-stamp)))
      (values (plan-call-id effective) value nil))))

(defun execute-scheduled-waves (compiled registry cache executors use-cache threads by-id ctx)
  "Execute all waves of COMPILED into BY-ID and CTX; return list of (ID VALUE CACHED-P)."
  (let ((triples '())
        (plan-root (compiled-plan-root compiled))
        (refs (compiled-plan-refs compiled)))
    (dolist (wave (compiled-plan-waves compiled))
      (checkpoint)
      (let* ((items (plan-wave-items wave))
             (multi (> (length items) 1))
             ;; Avoid nested parallel-map oversubscription when outer wave is already parallel.
             (inner-threads (if multi 1 threads))
             (item-results
               (if multi
                   (parallel-map
                    (lambda (item)
                      (execute-wave-item item registry cache executors
                                         use-cache inner-threads by-id plan-root ctx))
                    items
                    :threads threads)
                   (mapcar (lambda (item)
                             (execute-wave-item item registry cache executors
                                                use-cache threads by-id plan-root ctx))
                           items))))
        (dolist (group item-results)
          (dolist (triple group)
            (destructuring-bind (id val cached-p) triple
              (setf (gethash id by-id) val)
              (push (list id val cached-p) triples)
              ;; Publish any deduplicated alias IDs immediately as their producer settles.
              (dolist (ref refs)
                (when (string= (plan-ref-target-id ref) id)
                  (setf (gethash (plan-ref-id ref) by-id) val))))))))
    (nreverse triples)))

(defun execute-subplan (node registry cache executors use-cache threads parent-by-id root parent-ctx)
  "Compile and execute canonical recovery body NODE with isolated local results and staged patches."
  (let* ((sub-compiled (compile-canonical-node node root registry nil '()))
         (local-by-id (copy-result-table parent-by-id))
         (local-ctx (make-plan-exec-ctx))
         (triples (execute-scheduled-waves sub-compiled registry cache executors
                                           use-cache threads local-by-id local-ctx)))
    ;; Commit staged patches and results only after the subplan succeeds.
    (merge-exec-ctx parent-ctx local-ctx)
    (dolist (ref (compiled-plan-refs sub-compiled))
      (let ((id (plan-ref-id ref))
            (target (plan-ref-target-id ref)))
        (push (list id (gethash target local-by-id) t) triples)))
    triples))

(defun execute-wave-item (item registry cache executors use-cache threads by-id root ctx)
  "Execute one wave ITEM; return list of (ID VALUE CACHED-P) triples."
  (etypecase item
    (plan-call
     (multiple-value-bind (id val cached-p)
         (execute-single-call item registry cache executors use-cache by-id root ctx)
       (list (list id val cached-p))))
    (plan-batch
     (let* ((op (plan-batch-op item))
            (members (mapcar (lambda (c) (resolve-plan-call c by-id root registry))
                             (plan-batch-members item)))
            (batch-key (cons :batch op))
            (batch-fn (and executors (gethash batch-key executors))))
       (if batch-fn
           (let ((vals (funcall batch-fn (mapcar #'plan-call-args members))))
             (mapcar (lambda (call val) (list (plan-call-id call) val nil)) members vals))
           (if (> threads 1)
               (parallel-map
                (lambda (call)
                  (multiple-value-bind (id val cached-p)
                      (execute-single-call call registry cache executors use-cache nil root ctx)
                    (list id val cached-p)))
                members
                :threads threads)
               (mapcar (lambda (call)
                         (multiple-value-bind (id val cached-p)
                             (execute-single-call call registry cache executors use-cache nil root ctx)
                           (list id val cached-p)))
                       members)))))
    (plan-retry
     (let ((max-n (plan-retry-max-attempts item))
           (body (plan-retry-body item)))
       (loop for attempt from 1 to max-n
             do (checkpoint)
                (handler-case
                    (return (execute-subplan body registry cache executors
                                             use-cache threads by-id root ctx))
                  (error (e)
                    (when (= attempt max-n)
                      (error e)))))))
    (plan-fallback
     (checkpoint)
     (handler-case
         (execute-subplan (plan-fallback-primary item) registry cache executors
                          use-cache threads by-id root ctx)
       (error ()
         (checkpoint)
         (execute-subplan (plan-fallback-backup item) registry cache executors
                          use-cache threads by-id root ctx))))
    ((or plan-par plan-seq)
     (execute-subplan item registry cache executors use-cache threads by-id root ctx))))

(defun execute-plan (plan-or-sexp &key (root ".") (registry *default-op-registry*)
                                       (cache *kernel-plan-cache*) (use-cache t)
                                       executors (strict-par nil) (threads 4))
  "Compile (if needed) and execute PLAN-OR-SEXP across `lispm-kernel' parallel waves.
Returns a plist (:ok t :effect-row ROW :staged-patches PATCHES :results ... :stats ...)."
  (let* ((compiled (if (compiled-plan-p plan-or-sexp)
                       plan-or-sexp
                       (compile-plan plan-or-sexp :root root :registry registry
                                     :strict-par strict-par)))
         (ctx (make-plan-exec-ctx))
         (by-id (make-hash-table :test #'equal))
         (triples (execute-scheduled-waves compiled registry cache executors
                                           use-cache threads by-id ctx))
         (ordered-ids '())
         (executed 0)
         (cache-hits 0))
    (dolist (triple triples)
      (destructuring-bind (id _val cached-p) triple
        (declare (ignore _val))
        (push id ordered-ids)
        (if cached-p (incf cache-hits) (incf executed))))
    (dolist (ref (compiled-plan-refs compiled))
      (let ((id (plan-ref-id ref))
            (target (plan-ref-target-id ref)))
        (setf (gethash id by-id) (gethash target by-id))
        (push id ordered-ids)))
    (let ((results (loop for id in (nreverse ordered-ids)
                         collect (list :id id :value (gethash id by-id))))
          (cstats (compiled-plan-stats compiled)))
      (list :ok t
            :effect-row (compiled-plan-effect-row compiled)
            :staged-patches (nreverse (copy-list (plan-exec-ctx-staged-patches ctx)))
            :results results
            :stats (list :original-calls (getf cstats :original-calls 0)
                         :executed executed
                         :cache-hits cache-hits
                         :deduped (getf cstats :deduped 0)
                         :merged (getf cstats :merged 0)
                         :waves (getf cstats :waves 0))))))

;;;; Kernel wire jobs (:plan-compile and :plan-run)

(define-job (plan-compile :class :cpu) (input)
  "Type-check, effect-check, canonicalize, deduplicate, fuse, and wave-schedule `:plan'."
  (destructuring-bind (&key plan (root ".") strict-par) input
    (handler-case
        (compiled-plan-to-sexp
         (compile-plan plan :root (if (stringp root) root ".")
                       :strict-par (and strict-par t)))
      (plan-error (condition)
        (job-error "~A" condition)))))

(define-job (plan-run :class :io) (input)
  "Compile and execute `:plan' in parallel on kernel worker pools with effect handlers."
  (destructuring-bind (&key plan (root ".") (use-cache t) strict-par (threads 4)) input
    (check-type threads (integer 1 32))
    (handler-case
        (execute-plan plan
                      :root (if (stringp root) root ".")
                      :use-cache (and use-cache t)
                      :strict-par (and strict-par t)
                      :threads threads)
      (plan-error (condition)
        (job-error "~A" condition)))))
