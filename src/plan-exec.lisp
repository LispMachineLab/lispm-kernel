;;;; plan-exec.lisp --- Stamp/epoch cache, effect handlers, parallel wave executor, and wire jobs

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
;;;   - Thread-safe file-stamp / filesystem-epoch cache (`plan-cache')
;;;   - Algebraic effect handlers (`:stage-patch', `:overlay', `:mock')
;;;   - Built-in kernel I/O executors (`:echo', `:read-file', `:stat-file', `:list-dir')
;;;   - Recovery combinators (`retry', `fallback') and `parallel-map' wave execution
;;;   - Kernel wire jobs (`:plan-compile', `:plan-run')

(in-package #:lispm-kernel/plan)

;;;; Stamp & epoch cache

(defstruct (cache-entry (:constructor make-cache-entry (value stamp epoch)) (:copier nil))
  "One cached result validated by file STAMP or global EPOCH."
  (value nil :type t :read-only t)
  (stamp nil :type (or null stamp) :read-only t)
  (epoch 0 :type (integer 0) :read-only t))

(defstruct (plan-cache (:constructor make-plan-cache ()) (:copier nil))
  "Thread-safe stamp/epoch cache for pure and read-fs plan calls."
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
  "Return true when cache KEY references filesystem PATH."
  (and (consp key)
       (or (equal (second key) path)
           (and (valid-plist-p (cdr key))
                (equal (getf (cdr key) :path) path))
           (and (consp (second key))
                (valid-plist-p (second key))
                (equal (getf (second key) :path) path)))))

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

(defun plan-cache-lookup (cache call spec)
  "Look up CALL in CACHE; return (values VALUE HIT-P) when stamp/epoch still valid."
  (when (op-cacheable-p spec)
    (let ((ckey (plan-call-canonical-key call)))
      (sb-thread:with-mutex ((plan-cache-lock cache))
        (let ((entry (gethash ckey (plan-cache-entries cache))))
          (when entry
            (cond
              ((op-pure-p spec)
               (values (cache-entry-value entry) t))
              ((and (eq (op-spec-effect spec) :read-fs)
                    (cache-entry-stamp entry)
                    (stringp (plan-call-resource call)))
               (let ((cur (file-stamp (plan-call-resource call) :follow t)))
                 (if (and cur (stamp= cur (cache-entry-stamp entry)))
                     (values (cache-entry-value entry) t)
                     (progn
                       (remhash ckey (plan-cache-entries cache))
                       (values nil nil)))))
              ((eql (cache-entry-epoch entry) (plan-cache-epoch cache))
               (values (cache-entry-value entry) t))
              (t
               (remhash ckey (plan-cache-entries cache))
               (values nil nil)))))))))

(defun plan-cache-store (cache call spec value)
  "Store VALUE for CALL in CACHE with current file stamp or epoch."
  (when (op-cacheable-p spec)
    (let* ((ckey (plan-call-canonical-key call))
           (res (plan-call-resource call))
           (st (when (and (eq (op-spec-effect spec) :read-fs) (stringp res))
                 (file-stamp res :follow t))))
      (sb-thread:with-mutex ((plan-cache-lock cache))
        (setf (gethash ckey (plan-cache-entries cache))
              (make-cache-entry value st (plan-cache-epoch cache))))))
  value)

(defvar *kernel-plan-cache* (make-plan-cache)
  "Kernel-wide stamp/epoch cache cleared on `(clear-caches)'.")

(defun plan-cache-get-file (key path &optional (cache *kernel-plan-cache*))
  "Look up KEY in CACHE validated against PATH's current `file-stamp'.
Returns (values VALUE HIT-P)."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (let ((entry (gethash key (plan-cache-entries cache))))
      (when (and entry (cache-entry-stamp entry))
        (let ((cur (file-stamp path :follow t)))
          (if (and cur (stamp= cur (cache-entry-stamp entry)))
              (values (cache-entry-value entry) t)
              (progn
                (remhash key (plan-cache-entries cache))
                (values nil nil))))))))

(defun plan-cache-put-file (key path stamp value &optional (cache *kernel-plan-cache*))
  "Store VALUE for KEY in CACHE validated by file STAMP of PATH."
  (declare (ignore path))
  (when (stamp-p stamp)
    (sb-thread:with-mutex ((plan-cache-lock cache))
      (setf (gethash key (plan-cache-entries cache))
            (make-cache-entry value stamp (plan-cache-epoch cache)))))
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

;;;; Execution context & algebraic effect handlers

(defstruct (plan-exec-ctx (:constructor make-plan-exec-ctx ()) (:copier nil))
  "Thread-safe execution context collecting staged patches for `:stage-patch' handlers."
  (lock (sb-thread:make-mutex :name "plan-exec-ctx") :read-only t)
  (staged-patches '() :type list))

(defun record-staged-patch (ctx patch)
  "Append PATCH to CTX's staged patches safely."
  (when ctx
    (sb-thread:with-mutex ((plan-exec-ctx-lock ctx))
      (push patch (plan-exec-ctx-staged-patches ctx)))))

(defun overlay-lookup (config path root)
  "Look up PATH in an `:overlay' handler CONFIG alist of `(KEY . TEXT)' or `(KEY TEXT)'."
  (let ((norm-target (and (stringp path) (normalize-plan-path root path))))
    (dolist (entry config (values nil nil))
      (when (consp entry)
        (let* ((k (car entry))
               (v (if (consp (cdr entry)) (cadr entry) (cdr entry)))
               (norm-k (and (stringp k) (normalize-plan-path root k))))
          (when (and norm-target (or (equal k path) (equal norm-k norm-target)))
            (return (values v t))))))))

(defun try-apply-effect-handler (call spec ctx root)
  "Attempt to handle CALL via its lexical handler stack.
Returns (values VALUE HANDLED-P)."
  (let ((eff (op-spec-effect spec)))
    (dolist (frame (plan-call-handlers call) (values nil nil))
      (destructuring-bind (h-eff strategy config) frame
        (when (eq h-eff eff)
          (ecase strategy
            (:mock
             (return (values config t)))
            (:stage-patch
             (let ((patch (list :id (plan-call-id call)
                                :op (plan-call-op call)
                                :path (plan-call-resource call)
                                :args (plan-call-args call))))
               (record-staged-patch ctx patch)
               (return (values (list :staged t :path (plan-call-resource call)) t))))
            (:overlay
             (multiple-value-bind (val found-p)
                 (overlay-lookup config (getf (plan-call-args call) :path) root)
               (when found-p
                 (return (values val t)))))))))))

;;;; Built-in kernel executors & parallel wave execution

(defun exec-read-file-op (args)
  "Read bounded text lines from `:path' using `lispm-kernel/files'."
  (let* ((path (getf args :path))
         (offset (max 1 (or (getf args :offset) 1)))
         (limit (min 2000 (max 1 (or (getf args :limit) 2000))))
         (octets (read-file-octets path (* 2 1024 1024))))
    (unless octets
      (error 'plan-effect-error :reason (format nil "Cannot read file: ~A" path)))
    (let* ((all-lines (octet-lines octets))
           (total (length all-lines))
           (start (min total (1- offset)))
           (end (min total (+ start limit)))
           (slice (subseq all-lines start end)))
      (format nil "~{~A~^~%~}" slice))))

(defun exec-stat-file-op (args)
  "Return a plist describing the nanosecond file stamp of `:path'."
  (let* ((path (getf args :path))
         (st (file-stamp path :follow t)))
    (if st
        (list :exists t
              :kind (stamp-kind st)
              :size (stamp-size st)
              :mtime (stamp-mtime st)
              :ctime (stamp-ctime st)
              :inode (stamp-inode st))
        (list :exists nil))))

(defun exec-list-dir-op (args)
  "Return sorted entry names in directory `:path'."
  (let* ((path (getf args :path))
         (names (directory-names path)))
    (unless names
      (error 'plan-effect-error :reason (format nil "Cannot list directory: ~A" path)))
    (sort (copy-list names) #'string<)))

(defun run-builtin-op (op args)
  "Execute built-in kernel OP on ARGS."
  (case op
    (:echo (getf args :value))
    (:read-file (exec-read-file-op args))
    (:stat-file (exec-stat-file-op args))
    (:list-dir (exec-list-dir-op args))
    (otherwise
     (error 'plan-effect-error
            :reason (format nil "No kernel executor registered for operator ~S" op)))))

(defun resolve-plan-call (call by-id root registry)
  "Resolve any `plan-arg-ref' values in CALL from BY-ID, validate types, and re-canonicalize."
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
                                            (if fld
                                                (if (valid-plist-p val)
                                                    (getf val fld)
                                                    (error 'plan-type-error
                                                           :op (plan-call-op call) :field k
                                                           :reason (format nil "Expected plist from ~S for :field ~S, got ~S"
                                                                           tid fld val)))
                                                val)))
                                        v))))
               (canon-args (canonicalize-call-args resolved-raw root))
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

(defun execute-single-call (call registry cache executors use-cache &optional by-id (root ".") ctx)
  "Execute CALL through handlers, cache, or executor; return (values ID VALUE CACHED-P)."
  (let* ((effective (if by-id (resolve-plan-call call by-id root registry) call))
         (spec (find-op-spec (plan-call-op effective) registry))
         (custom (and executors (gethash (plan-call-op effective) executors))))
    ;; 1) Check lexical algebraic effect handlers first.
    (multiple-value-bind (hval handled-p)
        (try-apply-effect-handler effective spec ctx root)
      (when handled-p
        (return-from execute-single-call (values (plan-call-id effective) hval nil))))
    ;; 2) Check stamp/epoch cache for unhandled cacheable ops.
    (when (and use-cache cache)
      (multiple-value-bind (cached hit-p) (plan-cache-lookup cache effective spec)
        (when hit-p
          (return-from execute-single-call (values (plan-call-id effective) cached t)))))
    ;; 3) Execute real op.
    (let ((value (if custom
                     (funcall custom (plan-call-args effective))
                     (run-builtin-op (plan-call-op effective) (plan-call-args effective)))))
      (when (and use-cache cache)
        (if (effect-write-p (op-spec-effect spec))
            (if (stringp (plan-call-resource effective))
                (plan-cache-invalidate-path cache (plan-call-resource effective))
                (plan-cache-bump-epoch cache))
            (plan-cache-store cache effective spec value)))
      (values (plan-call-id effective) value nil))))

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
             (mapcar (lambda (call val)
                       (when (and use-cache cache)
                         (plan-cache-store cache call (find-op-spec op registry) val))
                       (list (plan-call-id call) val nil))
                     members vals))
           (parallel-map
            (lambda (call)
              (multiple-value-bind (id val cached-p)
                  (execute-single-call call registry cache executors use-cache nil root ctx)
                (list id val cached-p)))
            members
            :threads threads))))
    (plan-retry
     (let ((max-n (plan-retry-max-attempts item))
           (body (plan-retry-body item)))
       (loop for attempt from 1 to max-n
             do (handler-case
                    (return (execute-wave-item body registry cache executors
                                               use-cache threads by-id root ctx))
                  (error (e)
                    (when (= attempt max-n)
                      (error e)))))))
    (plan-fallback
     (handler-case
         (execute-wave-item (plan-fallback-primary item) registry cache executors
                            use-cache threads by-id root ctx)
       (error ()
         (execute-wave-item (plan-fallback-backup item) registry cache executors
                            use-cache threads by-id root ctx))))
    (plan-par
     (apply #'append
            (parallel-map
             (lambda (c)
               (execute-wave-item c registry cache executors use-cache threads by-id root ctx))
             (plan-par-children item)
             :threads threads)))
    (plan-seq
     (loop for child in (plan-seq-children item)
           append (execute-wave-item child registry cache executors
                                     use-cache threads by-id root ctx)))))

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
         (ordered-ids '())
         (executed 0)
         (cache-hits 0))
    (dolist (wave (compiled-plan-waves compiled))
      (checkpoint)
      (let* ((items (plan-wave-items wave))
             (plan-root (compiled-plan-root compiled))
             (item-results
               (if (> (length items) 1)
                   (parallel-map
                    (lambda (item)
                      (execute-wave-item item registry cache executors use-cache threads by-id plan-root ctx))
                    items
                    :threads threads)
                   (mapcar (lambda (item)
                             (execute-wave-item item registry cache executors use-cache threads by-id plan-root ctx))
                           items))))
        (dolist (group item-results)
          (dolist (triple group)
            (destructuring-bind (id val cached-p) triple
              (setf (gethash id by-id) val)
              (push id ordered-ids)
              (if cached-p
                  (incf cache-hits)
                  (incf executed)))))))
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
