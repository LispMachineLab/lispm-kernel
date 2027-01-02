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

(defparameter *plan-cache-max-bytes* (* 16 1024 1024)
  "Maximum approximate bytes retained in a `plan-cache' before eviction.")

(defparameter *plan-cache-max-item-bytes* (* 1 1024 1024)
  "Single cache entries (key + value) larger than this byte cap are not retained.")

(defparameter *plan-max-wire-bytes* (* 3 1024 1024)
  "Aggregate byte budget for `:plan-run' wire payloads before scheduler serialization.")

(defstruct (cache-entry (:constructor make-cache-entry (value stamp epoch &optional (bytes 64)))
                        (:copier nil))
  "One cached result validated by file STAMP or global EPOCH."
  (value nil :type t :read-only t)
  (stamp nil :type (or null stamp) :read-only t)
  (epoch 0 :type (integer 0) :read-only t)
  (bytes 64 :type (integer 0) :read-only t)
  (last-access 0 :type (integer 0)))

(defstruct (plan-cache (:constructor make-plan-cache ()) (:copier nil))
  "Thread-safe bounded stamp/epoch cache for pure and read-fs plan calls."
  (lock (sb-thread:make-mutex :name "plan-cache") :read-only t)
  (entries (make-hash-table :test #'equal) :type hash-table :read-only t)
  (bytes 0 :type (integer 0))
  (epoch 0 :type (integer 0))
  (access-clock 0 :type (integer 0)))

(defun plan-cache-clear (cache)
  "Remove all entries from CACHE and advance its epoch."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (clrhash (plan-cache-entries cache))
    (setf (plan-cache-bytes cache) 0)
    (incf (plan-cache-epoch cache)))
  t)

(defun plan-cache-bump-epoch (cache)
  "Increment CACHE's filesystem epoch."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (incf (plan-cache-epoch cache))))

(defun unwrap-canonical-list-key (x)
  "Unwrap a single `:list-tag' wrapper from canonicalized list key X."
  (if (and (consp x) (eq (car x) :list-tag)) (cdr x) x))

(defun cache-key-matches-path-p (key path)
  "Return true when cache KEY references filesystem PATH (exact or parent directory)."
  (cond
    ((and (consp key) (eq (car key) :improper-list-tag)
          (consp (cdr key)) (consp (cddr key)))
     (let ((head (second key))
           (tail (third key)))
       (or (and (stringp tail) (path-prefix-p tail path))
           (and (consp head) (consp (cdr head))
                (stringp (second head)) (path-prefix-p (second head) path))
           (and (valid-plist-p head)
                (let ((kp (getf head :path)))
                  (and (stringp kp) (path-prefix-p kp path))))
           (and (consp head) (consp (cdr head))
                (valid-plist-p (cdr head))
                (let ((kp (getf (cdr head) :path)))
                  (and (stringp kp) (path-prefix-p kp path)))))))
    (t
     (let ((k (unwrap-canonical-list-key key)))
       (and (consp k)
            (or (and (stringp (cdr k)) (path-prefix-p (cdr k) path))
                (and (consp (cdr k))
                     (let ((second-item (unwrap-canonical-list-key (cadr k))))
                       (or (and (stringp second-item) (path-prefix-p second-item path))
                           (and (valid-plist-p (cdr k))
                                (let ((kp (getf (cdr k) :path)))
                                  (and (stringp kp) (path-prefix-p kp path))))
                           (and (consp second-item)
                                (valid-plist-p second-item)
                                (let ((kp (getf second-item :path)))
                                  (and (stringp kp) (path-prefix-p kp path)))))))))))))

(defun plan-cache-invalidate-path (cache path)
  "Remove cached entries referencing PATH from CACHE, updating retained bytes and epoch."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (maphash (lambda (k v)
               (when (cache-key-matches-path-p k path)
                 (remhash k (plan-cache-entries cache))
                 (setf (plan-cache-bytes cache)
                       (max 0 (- (plan-cache-bytes cache) (cache-entry-bytes v))))))
             (plan-cache-entries cache))
    (incf (plan-cache-epoch cache)))
  t)

(defun plan-cache-evict-lru-locked (cache)
  "Evict the least-recently-accessed entry from CACHE (caller holds mutex).
Returns T when an entry was evicted, NIL when CACHE is empty."
  (let ((tbl (plan-cache-entries cache))
        (victim-key nil)
        (victim-entry nil)
        (min-access nil))
    (maphash (lambda (k v)
               (let ((acc (cache-entry-last-access v)))
                 (when (or (null min-access) (< acc min-access))
                   (setf min-access acc
                         victim-key k
                         victim-entry v))))
             tbl)
    (when victim-entry
      (remhash victim-key tbl)
      (setf (plan-cache-bytes cache)
            (max 0 (- (plan-cache-bytes cache) (cache-entry-bytes victim-entry))))
      t)))

(defun plan-cache-store-entry (cache key entry &optional expected-epoch)
  "Insert ENTRY under an independent snapshot of KEY into CACHE with count/byte budgets.
Evicts least-recently-used entries until entry-count and byte budgets fit.
When EXPECTED-EPOCH is non-nil, skip insertion if CACHE's epoch advanced during the read."
  (let ((ebytes (cache-entry-bytes entry)))
    (when (and (<= ebytes *plan-cache-max-item-bytes*)
               (<= ebytes *plan-cache-max-bytes*)
               (> *plan-cache-max-entries* 0))
      (let ((stored-key (handler-case (clone-cache-value key)
                          (plan-budget-error () nil))))
        (when (or stored-key (null key))
          (sb-thread:with-mutex ((plan-cache-lock cache))
            (when (or (null expected-epoch)
                      (eql (plan-cache-epoch cache) expected-epoch))
              (let* ((tbl (plan-cache-entries cache))
                     (old (gethash stored-key tbl)))
                (when old
                  (remhash stored-key tbl)
                  (setf (plan-cache-bytes cache)
                        (max 0 (- (plan-cache-bytes cache) (cache-entry-bytes old)))))
                (loop while (and (> (hash-table-count tbl) 0)
                                 (or (>= (hash-table-count tbl) *plan-cache-max-entries*)
                                     (> (+ (plan-cache-bytes cache) ebytes) *plan-cache-max-bytes*)))
                      do (unless (plan-cache-evict-lru-locked cache)
                           (return)))
                (setf (cache-entry-last-access entry)
                      (incf (plan-cache-access-clock cache)))
                (setf (gethash stored-key tbl) entry)
                (incf (plan-cache-bytes cache) ebytes)))))))))

(defun plan-cache-evict-if-same (cache key entry)
  "Remove KEY from CACHE only if it still maps to ENTRY."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (when (eq (gethash key (plan-cache-entries cache)) entry)
      (remhash key (plan-cache-entries cache))
      (setf (plan-cache-bytes cache)
            (max 0 (- (plan-cache-bytes cache) (cache-entry-bytes entry)))))))

(defun cache-stamp-path (resource)
  "Extract filesystem path to `stat' from RESOURCE (file string or `(:prefix DIR)')."
  (cond ((stringp resource) resource)
        ((and (consp resource) (eq (car resource) :prefix) (stringp (cadr resource)))
         (cadr resource))
        (t nil)))

(defparameter *plan-cache-freshness-seconds* 2
  "Minimum age in seconds for both mtime and ctime before trusting a file stamp for reuse.")

(defun current-unix-seconds ()
  "Return the current Unix timestamp in whole seconds."
  (- (get-universal-time) 2208988800))

(defun stamp-safe-for-reuse-p (st &optional path value now-unix)
  "Return true when ST is safe to trust for stamp-validated caching.
When NOW-UNIX is provided, evaluate freshness against that timestamp (e.g., read start)."
  (and (stamp-p st)
       (not (volatile-pseudo-path-p path))
       ;; Exclude pseudo-files whose stat reports size 0 yet reads produce non-empty content.
       (not (and (zerop (stamp-size st))
                 (or (and (stringp value) (plusp (length value)))
                     (and (valid-plist-p value)
                          (stringp (getf value :content))
                          (plusp (length (getf value :content)))))))
       (let ((guard *plan-cache-freshness-seconds*))
         (or (<= guard 0)
             (let ((ref-now (or now-unix (current-unix-seconds)))
                   (mtime-sec (floor (stamp-mtime st) 1000000000))
                   (ctime-sec (floor (stamp-ctime st) 1000000000)))
               (and (< (+ mtime-sec guard) ref-now)
                    (< (+ ctime-sec guard) ref-now)))))))

(defun call-stamp-path (call)
  "Return the current requested filesystem `:path' of CALL for stamp validation."
  (let ((p (getf (plan-call-args call) :path)))
    (if (stringp p)
        p
        (cache-stamp-path (plan-call-resource call)))))

(defun clone-cache-value (datum)
  "Return a deep copy of mutable list, string, and vector structure in DATUM."
  (clone-plan-value datum))

(defun plan-call-effective-cache-key (call)
  "Return CALL's canonical cache key, computing it lazily when CALL was resolved at runtime."
  (or (plan-call-canonical-key call)
      (let ((handlers (plan-call-handlers call)))
        (list* (plan-call-op call)
               (canonical-key-args (plan-call-args call))
               (when handlers (list :handlers handlers))))))

(defun plan-cache-lookup (cache call spec)
  "Look up CALL in CACHE without holding the mutex across `stat' syscalls.
Returns (values VALUE HIT-P VALIDATED-STAMP)."
  (when (op-cacheable-p spec)
    (let ((ckey (plan-call-effective-cache-key call))
          (entry nil)
          (cur-epoch 0))
      (sb-thread:with-mutex ((plan-cache-lock cache))
        (setf entry (gethash ckey (plan-cache-entries cache))
              cur-epoch (plan-cache-epoch cache))
        (when entry
          (setf (cache-entry-last-access entry)
                (incf (plan-cache-access-clock cache)))))
      (when entry
        (let ((spath (call-stamp-path call)))
          (cond
            ((op-pure-p spec)
             (values (clone-cache-value (cache-entry-value entry)) t nil))
            ((and (eq (op-spec-effect spec) :read-fs)
                  (cache-entry-stamp entry)
                  (eql (cache-entry-epoch entry) cur-epoch)
                  spath)
             (let ((cur (file-stamp spath :follow t)))
               (if (and cur
                        (stamp= cur (cache-entry-stamp entry))
                        (stamp-safe-for-reuse-p cur spath (cache-entry-value entry)))
                   (values (clone-cache-value (cache-entry-value entry)) t cur)
                   (progn
                     (plan-cache-evict-if-same cache ckey entry)
                     (values nil nil nil)))))
            ((eq (op-spec-effect spec) :read-fs)
             ;; Never trust unstamped or stale-epoch filesystem results.
             (plan-cache-evict-if-same cache ckey entry)
             (values nil nil nil))
            ((eql (cache-entry-epoch entry) cur-epoch)
             (values (clone-cache-value (cache-entry-value entry)) t nil))
            (t
             (plan-cache-evict-if-same cache ckey entry)
             (values nil nil nil))))))))

(defun plan-cache-store (cache call spec value &optional (observed-stamp nil stamp-supplied-p)
                               (read-epoch nil) (read-time nil))
  "Store VALUE for CALL in CACHE with OBSERVED-STAMP (never re-statting negative or coarse results).
When READ-EPOCH is non-nil, skip storing if CACHE's epoch advanced since the read started.
When READ-TIME is non-nil, evaluate stamp freshness against READ-TIME (read start)."
  (when (op-cacheable-p spec)
    (let* ((ckey (plan-call-effective-cache-key call))
           (eff (op-spec-effect spec))
           (spath (call-stamp-path call))
           (st (if stamp-supplied-p
                   observed-stamp
                   (when (and (eq eff :read-fs) spath)
                     (file-stamp spath :follow t)))))
      (unless (and (eq eff :read-fs) (not (stamp-safe-for-reuse-p st spath value read-time)))
        (let ((ebytes (+ (estimate-datum-storage-bytes ckey *plan-cache-max-item-bytes*)
                         (estimate-datum-storage-bytes value *plan-cache-max-item-bytes*))))
          (unless (> ebytes *plan-cache-max-item-bytes*)
            (handler-case
                (let ((ep (or read-epoch
                              (sb-thread:with-mutex ((plan-cache-lock cache))
                                (plan-cache-epoch cache))))
                      (stored (clone-cache-value value)))
                  (plan-cache-store-entry
                   cache ckey
                   (make-cache-entry stored st ep ebytes)
                   read-epoch))
              (plan-budget-error () nil)))))))
  value)

(defvar *kernel-plan-cache* (make-plan-cache)
  "Kernel-wide stamp/epoch cache cleared on `(clear-caches)'.")

(defun plan-cache-current-epoch (&optional (cache *kernel-plan-cache*))
  "Return the current invalidation epoch of CACHE."
  (sb-thread:with-mutex ((plan-cache-lock cache))
    (plan-cache-epoch cache)))

(defun bounded-file-cache-key (key)
  "Clone and canonicalize KEY under the cache item budget; return (values CKEY OK-P)."
  (handler-case
      (values (canonical-key-value
               (clone-plan-value key :max-bytes *plan-cache-max-item-bytes*))
              t)
    ((or plan-budget-error plan-syntax-error) ()
      (values nil nil))))

(defun plan-cache-get-file (key path &optional (cache *kernel-plan-cache*))
  "Look up KEY in CACHE validated against PATH's current `file-stamp' and epoch outside lock.
Returns (values VALUE HIT-P)."
  (multiple-value-bind (ckey ok-p) (bounded-file-cache-key key)
    (unless ok-p
      (return-from plan-cache-get-file (values nil nil)))
    (let ((entry nil)
          (cur-epoch 0))
      (sb-thread:with-mutex ((plan-cache-lock cache))
        (setf entry (gethash ckey (plan-cache-entries cache))
              cur-epoch (plan-cache-epoch cache))
        (when entry
          (setf (cache-entry-last-access entry)
                (incf (plan-cache-access-clock cache)))))
      (when (and entry (cache-entry-stamp entry))
        (let ((cur (and (eql (cache-entry-epoch entry) cur-epoch)
                        (file-stamp path :follow t))))
          (if (and cur
                   (stamp= cur (cache-entry-stamp entry))
                   (stamp-safe-for-reuse-p cur path (cache-entry-value entry)))
              (values (clone-cache-value (cache-entry-value entry)) t)
              (progn
                (plan-cache-evict-if-same cache ckey entry)
                (values nil nil))))))))

(defun plan-cache-put-file (key path stamp value &optional cache (read-epoch nil) (read-time nil))
  "Store VALUE for KEY in CACHE validated by file STAMP of PATH.
When READ-EPOCH is non-nil, skip storing if CACHE's epoch advanced since the read started.
When READ-TIME is non-nil, evaluate stamp freshness against READ-TIME (read start)."
  (let ((cache (or cache *kernel-plan-cache*)))
    (when (stamp-safe-for-reuse-p stamp path value read-time)
      (multiple-value-bind (ckey ok-p) (bounded-file-cache-key key)
        (when ok-p
          (let ((ebytes (+ (estimate-datum-storage-bytes ckey *plan-cache-max-item-bytes*)
                           (estimate-datum-storage-bytes value *plan-cache-max-item-bytes*))))
            (unless (> ebytes *plan-cache-max-item-bytes*)
              (handler-case
                  (let ((ep (or read-epoch
                                (sb-thread:with-mutex ((plan-cache-lock cache))
                                  (plan-cache-epoch cache))))
                        (stored (clone-cache-value value)))
                    (plan-cache-store-entry
                     cache ckey
                     (make-cache-entry stored stamp ep ebytes)
                     read-epoch))
                (plan-budget-error () nil))))))))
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

(defstruct (plan-exec-ctx (:constructor make-plan-exec-ctx (&key max-bytes budget-owner overlay-owner
                                                                 (root ".") sandbox track-observations))
                          (:copier nil))
  "Thread-safe execution context collecting staged patches, wire budgets, and overlay indexes."
  (lock (sb-thread:make-mutex :name "plan-exec-ctx") :read-only t)
  (root "." :type string :read-only t)
  (sandbox nil :type (or null algebraic-sandbox-policy) :read-only t)
  (staged-patches '() :type list)
  (track-observations nil :type boolean :read-only t)
  (observations '() :type list)
  (observation-table (make-hash-table :test #'equal) :type hash-table :read-only t)
  (observation-count 0 :type (integer 0))
  (observation-bytes 0 :type (integer 0))
  (max-bytes nil :type (or null (integer 1)) :read-only t)
  (max-clone-bytes *plan-max-clone-bytes* :type (integer 0) :read-only t)
  (budget-owner nil :type (or null plan-exec-ctx) :read-only t)
  (overlay-owner nil :type (or null plan-exec-ctx) :read-only t)
  (plist-indexes (make-hash-table :test #'eq) :type hash-table :read-only t)
  (acc-bytes 0 :type (integer 0))
  (clone-bytes 0 :type (integer 0))
  (executed-count 0 :type (integer 0))
  (cache-hit-count 0 :type (integer 0))
  (merged-count 0 :type (integer 0))
  (executed-merged-count 0 :type (integer 0))
  (overlay-key-bytes 0 :type (integer 0))
  (overlay-cache (make-hash-table :test #'eq) :read-only t))

(defun record-exec-attempt (ctx &optional (n 1))
  "Increment total execution attempts N on CTX's root owner."
  (let ((owner (and ctx (or (plan-exec-ctx-overlay-owner ctx) ctx))))
    (when owner
      (sb-thread:with-mutex ((plan-exec-ctx-lock owner))
        (incf (plan-exec-ctx-executed-count owner) n)))))

(defun record-cache-hit (ctx &optional (n 1))
  "Increment total cache hits N on CTX's root owner."
  (let ((owner (and ctx (or (plan-exec-ctx-overlay-owner ctx) ctx))))
    (when owner
      (sb-thread:with-mutex ((plan-exec-ctx-lock owner))
        (incf (plan-exec-ctx-cache-hit-count owner) n)))))

(defun record-merged-count (ctx n)
  "Increment total merged batch calls N on branch CTX (committed via `merge-exec-ctx')."
  (when (and ctx (plusp n))
    (sb-thread:with-mutex ((plan-exec-ctx-lock ctx))
      (incf (plan-exec-ctx-merged-count ctx) n))))

(defun record-executed-merged-count (ctx n)
  "Increment actually batch-dispatched merged calls N on CTX's root owner."
  (let ((owner (and ctx (or (plan-exec-ctx-overlay-owner ctx) ctx))))
    (when (and owner (plusp n))
      (sb-thread:with-mutex ((plan-exec-ctx-lock owner))
        (incf (plan-exec-ctx-executed-merged-count owner) n)))))

(defun record-exec-bytes (ctx datum)
  "Account for DATUM's encoded wire size in CTX; signal `plan-budget-error' once over budget."
  (let ((target (and ctx (or (plan-exec-ctx-budget-owner ctx) ctx))))
    (when (and target (plan-exec-ctx-max-bytes target))
      (let* ((cap (plan-exec-ctx-max-bytes target))
             (sz (estimate-datum-bytes datum cap)))
        (sb-thread:with-mutex ((plan-exec-ctx-lock target))
          (when (> (+ (plan-exec-ctx-acc-bytes target) sz) cap)
            (error 'plan-budget-error
                   :reason (format nil "Plan response exceeds ~D-byte wire budget" cap)))
          (incf (plan-exec-ctx-acc-bytes target) sz))
        (unless (eq target ctx)
          (sb-thread:with-mutex ((plan-exec-ctx-lock ctx))
            (incf (plan-exec-ctx-acc-bytes ctx) sz)))))))

(defun release-exec-bytes (ctx)
  "Release bytes reserved by rolled-back child CTX from its shared budget owner."
  (let ((owner (and ctx (plan-exec-ctx-budget-owner ctx))))
    (when (and owner (not (eq owner ctx)))
      (let ((reserved (sb-thread:with-mutex ((plan-exec-ctx-lock ctx))
                        (prog1 (plan-exec-ctx-acc-bytes ctx)
                          (setf (plan-exec-ctx-acc-bytes ctx) 0)))))
        (when (plusp reserved)
          (sb-thread:with-mutex ((plan-exec-ctx-lock owner))
            (setf (plan-exec-ctx-acc-bytes owner)
                  (max 0 (- (plan-exec-ctx-acc-bytes owner) reserved)))))))))

(defun record-staged-patch (ctx patch)
  "Append PATCH to CTX's staged patches safely."
  (when ctx
    (sb-thread:with-mutex ((plan-exec-ctx-lock ctx))
      (push patch (plan-exec-ctx-staged-patches ctx)))))

(defun make-fs-observation (path op &optional stamp)
  "Construct a wire-safe proper-plist filesystem observation for PATH and OP."
  (let ((st (or stamp (and (stringp path) (file-stamp path :follow t)))))
    (if (stamp-p st)
        (list :path (copy-seq path)
              :op op
              :kind (stamp-kind st)
              :dev (stamp-device st)
              :ino (stamp-inode st)
              :size (stamp-size st)
              :mtime (stamp-mtime st)
              :ctime (stamp-ctime st))
        (list :path (copy-seq path)
              :op op
              :kind :missing))))

(defparameter *plan-max-observations* 4096
  "Maximum number of unique filesystem paths tracked in one plan execution's Observation Set.")

(defparameter *plan-max-observation-bytes* (* 512 1024)
  "Maximum aggregate estimated bytes tracked in one plan execution's Observation Set.")

(defun observation-entry-bytes (path)
  "Estimate retained bytes for one Observation Set entry on PATH."
  (+ 96 (utf8-byte-length path *plan-max-observation-bytes*)))

(defun obs-stamp-equal-p (a b)
  "Return true when observations A and B recorded identical filesystem stamps."
  (and (eq (getf a :kind) (getf b :kind))
       (eql (getf a :dev) (getf b :dev))
       (eql (getf a :ino) (getf b :ino))
       (eql (getf a :size) (getf b :size))
       (eql (getf a :mtime) (getf b :mtime))
       (eql (getf a :ctime) (getf b :ctime))))

(defun insert-observation-locked (ctx obs)
  "Insert OBS into CTX under CTX's lock in O(1).
Deduplicates identical (path, stamp) pairs while preserving conflicting stamps."
  (let* ((opath (getf obs :path))
         (tbl (plan-exec-ctx-observation-table ctx)))
    (when (stringp opath)
      (let ((prev-list (gethash opath tbl)))
        (unless (some (lambda (existing) (obs-stamp-equal-p existing obs)) prev-list)
          (let ((sz (observation-entry-bytes opath)))
            (when (>= (plan-exec-ctx-observation-count ctx) *plan-max-observations*)
              (error 'plan-budget-error
                     :reason (format nil "Filesystem observation set exceeds ~D-path limit"
                                     *plan-max-observations*)))
            (when (> (+ (plan-exec-ctx-observation-bytes ctx) sz) *plan-max-observation-bytes*)
              (error 'plan-budget-error
                     :reason (format nil "Filesystem observation set exceeds ~D-byte limit"
                                     *plan-max-observation-bytes*)))
            (setf (gethash opath tbl) (cons obs prev-list))
            (incf (plan-exec-ctx-observation-count ctx))
            (incf (plan-exec-ctx-observation-bytes ctx) sz)
            (push obs (plan-exec-ctx-observations ctx))))))))

(defun record-fs-observation (ctx path op &optional stamp)
  "Record a filesystem observation for PATH and OP on CTX when observation tracking is enabled.
Deduplicates identical stamps while preserving conflicting stamps so snapshot verification catches drift."
  (when (and ctx (plan-exec-ctx-track-observations ctx)
             (stringp path) (plusp (length path)))
    (let ((obs (make-fs-observation path op stamp)))
      (sb-thread:with-mutex ((plan-exec-ctx-lock ctx))
        (insert-observation-locked ctx obs)))))

(defun merge-exec-ctx (parent child)
  "Charge CHILD's accumulated wire and overlay-key bytes against PARENT's root owners and commit patches."
  (when (and parent child)
    (let ((budget-target (or (plan-exec-ctx-budget-owner parent) parent))
          (overlay-target (or (plan-exec-ctx-overlay-owner parent) parent))
          (child-bytes (sb-thread:with-mutex ((plan-exec-ctx-lock child))
                         (prog1 (plan-exec-ctx-acc-bytes child)
                           (setf (plan-exec-ctx-acc-bytes child) 0))))
          (child-ov-bytes (sb-thread:with-mutex ((plan-exec-ctx-lock child))
                            (plan-exec-ctx-overlay-key-bytes child))))
      (when (and (plusp child-ov-bytes)
                 (not (eq (plan-exec-ctx-overlay-owner child) overlay-target)))
        (sb-thread:with-mutex ((plan-exec-ctx-lock overlay-target))
          (when (> (+ (plan-exec-ctx-overlay-key-bytes overlay-target) child-ov-bytes)
                   *plan-max-overlay-key-bytes*)
            (error 'plan-budget-error
                   :reason (format nil "Aggregate overlay normalized keys exceed ~D-byte limit"
                                   *plan-max-overlay-key-bytes*)))
          (incf (plan-exec-ctx-overlay-key-bytes overlay-target) child-ov-bytes)))
      (when (and (plan-exec-ctx-max-bytes budget-target)
                 (plusp child-bytes))
        (if (eq (plan-exec-ctx-budget-owner child) budget-target)
            ;; Transfer child's reserved bytes to parent so outer rollback releases them too.
            (unless (eq parent budget-target)
              (sb-thread:with-mutex ((plan-exec-ctx-lock parent))
                (incf (plan-exec-ctx-acc-bytes parent) child-bytes)))
            (let ((cap (plan-exec-ctx-max-bytes budget-target)))
              (sb-thread:with-mutex ((plan-exec-ctx-lock budget-target))
                (when (> (+ (plan-exec-ctx-acc-bytes budget-target) child-bytes) cap)
                  (error 'plan-budget-error
                         :reason (format nil "Plan response exceeds ~D-byte wire budget" cap)))
                (incf (plan-exec-ctx-acc-bytes budget-target) child-bytes))))))
    (let ((patches (sb-thread:with-mutex ((plan-exec-ctx-lock child))
                     (reverse (plan-exec-ctx-staged-patches child))))
          (obs (sb-thread:with-mutex ((plan-exec-ctx-lock child))
                 (reverse (plan-exec-ctx-observations child))))
          (merged (sb-thread:with-mutex ((plan-exec-ctx-lock child))
                    (prog1 (plan-exec-ctx-merged-count child)
                      (setf (plan-exec-ctx-merged-count child) 0))))
          (child-exec (if (not (eq (or (plan-exec-ctx-overlay-owner child) child)
                                   (or (plan-exec-ctx-overlay-owner parent) parent)))
                          (sb-thread:with-mutex ((plan-exec-ctx-lock child))
                            (prog1 (plan-exec-ctx-executed-count child)
                              (setf (plan-exec-ctx-executed-count child) 0)))
                          0))
          (child-hits (if (not (eq (or (plan-exec-ctx-overlay-owner child) child)
                                   (or (plan-exec-ctx-overlay-owner parent) parent)))
                          (sb-thread:with-mutex ((plan-exec-ctx-lock child))
                            (prog1 (plan-exec-ctx-cache-hit-count child)
                              (setf (plan-exec-ctx-cache-hit-count child) 0)))
                          0)))
      (when (plusp merged)
        (record-merged-count parent merged))
      (when (plusp child-exec)
        (record-exec-attempt parent child-exec))
      (when (plusp child-hits)
        (record-cache-hit parent child-hits))
      (dolist (p patches)
        (record-staged-patch parent p))
      (when (and obs (plan-exec-ctx-track-observations parent))
        (sb-thread:with-mutex ((plan-exec-ctx-lock parent))
          (dolist (o obs)
            (insert-observation-locked parent o)))))))

(defun build-overlay-index (config root &optional ctx)
  "Build a bounded normalized hash-table index for `:overlay' CONFIG (first-match wins)."
  (declare (ignore root))
  (let ((tbl (make-hash-table :test #'equal))
        (count 0)
        (key-bytes (if ctx (plan-exec-ctx-overlay-key-bytes ctx) 0)))
    (dolist (entry config)
      (when (zerop (logand count 255))
        (checkpoint))
      (incf count)
      (when (> count *plan-max-overlay-entries*)
        (error 'plan-budget-error
               :reason (format nil "Overlay handler exceeds ~D-entry limit"
                               *plan-max-overlay-entries*)))
      (when (consp entry)
        (let* ((k (car entry))
               (v (if (consp (cdr entry)) (cadr entry) (cdr entry)))
               (norm-k (and (stringp k) (normalize-plan-path "." k))))
          (when (and norm-k (not (nth-value 1 (gethash norm-k tbl))))
            (incf key-bytes (utf8-byte-length norm-k *plan-max-overlay-key-bytes*))
            (when (> key-bytes *plan-max-overlay-key-bytes*)
              (error 'plan-budget-error
                     :reason (format nil "Aggregate overlay normalized keys exceed ~D-byte limit"
                                     *plan-max-overlay-key-bytes*)))
            (setf (gethash norm-k tbl)
                  (vector v nil (cons (make-array 16 :adjustable t :fill-pointer 0) 0)
                          (sb-thread:make-mutex :name "overlay-cell")))))))
    (when ctx
      (setf (plan-exec-ctx-overlay-key-bytes ctx) key-bytes))
    tbl))

(defun overlay-lookup (config path root &optional ctx)
  "Look up already-normalized PATH in `:overlay' CONFIG, caching the normalized index in CTX.
Returns (values VALUE FOUND-P CELL) where CELL is `[VAL UTF8-BYTES (STARTS . NEXT-POS) LOCK]'."
  (let ((norm-target (and (stringp path) (normalize-plan-path "." path)))
        (ov-ctx (and ctx (or (plan-exec-ctx-overlay-owner ctx) ctx))))
    (if (not norm-target)
        (values nil nil nil)
        (let ((idx (if ov-ctx
                       (sb-thread:with-mutex ((plan-exec-ctx-lock ov-ctx))
                         (or (gethash config (plan-exec-ctx-overlay-cache ov-ctx))
                             (setf (gethash config (plan-exec-ctx-overlay-cache ov-ctx))
                                   (build-overlay-index config root ov-ctx))))
                       (build-overlay-index config root))))
          (multiple-value-bind (cell found-p) (gethash norm-target idx)
            (if found-p
                (values (svref cell 0) t cell)
                (values nil nil nil)))))))

(defun overlay-slice-line-starts (text start-idx limit &optional cell)
  "Incrementally extend cached line-start indices in CELL up to START-IDX+LIMIT+1 under mutex.
Returns an isolated simple-vector of line start offsets for the requested window (plus end sentinel)."
  (let ((len (length text))
        (needed (+ start-idx limit 1)))
    (flet ((extend-and-copy (state)
             (let ((starts (car state))
                   (pos (cdr state))
                   (count 0))
               (loop while (and (< pos len) (< (fill-pointer starts) needed))
                     do (when (zerop (logand (incf count) 1023))
                          (checkpoint))
                        (vector-push-extend pos starts)
                        (let ((nl (position #\Newline text :start pos)))
                          (if nl
                              (setf pos (1+ nl))
                              (setf pos len))))
               (setf (cdr state) pos)
               (let ((avail (fill-pointer starts)))
                 (if (< start-idx avail)
                     (let* ((end-idx (min avail needed))
                            (n (- end-idx start-idx))
                            (snap (make-array n)))
                       (dotimes (i n)
                         (setf (svref snap i) (aref starts (+ start-idx i))))
                       snap)
                     #())))))
      (if cell
          (sb-thread:with-mutex ((svref cell 3))
            (extend-and-copy (svref cell 2)))
          (extend-and-copy (cons (make-array 16 :adjustable t :fill-pointer 0) 0))))))

(defun slice-string-lines (text offset limit max-bytes &optional cell)
  "Slice TEXT by 1-based OFFSET, LIMIT, and exact UTF-8 MAX-BYTES matching `read-forward-lines'."
  (let* ((len (length text))
         (start-idx (1- offset))
         (window (overlay-slice-line-starts text start-idx limit cell))
         (wlen (length window))
         (take (min limit wlen))
         (kept '())
         (kept-bytes 0))
    (loop for i from 0 below take
          for pos = (svref window i)
          for next-pos = (if (< (1+ i) wlen)
                             (svref window (1+ i))
                             (let ((nl (position #\Newline text :start pos)))
                               (if nl (1+ nl) len)))
          for end = (if (and (> next-pos pos) (char= (char text (1- next-pos)) #\Newline))
                        (1- next-pos)
                        next-pos)
          for trim-end = (if (and (> end pos) (char= (char text (1- end)) #\Return))
                             (1- end)
                             end)
          do (when (zerop (logand i 255))
               (checkpoint))
             (let* ((sep-bytes (if kept 1 0))
                    (rem (- max-bytes kept-bytes sep-bytes))
                    (seg-bytes 0))
               (when (< rem 0)
                 (error 'plan-budget-error
                        :reason (format nil "Overlay read exceeds ~D-byte line/read budget" max-bytes)))
               (loop for idx from pos below trim-end
                     for code = (char-code (char text idx))
                     do (incf seg-bytes (cond ((< code #x80) 1)
                                              ((< code #x800) 2)
                                              ((< code #x10000) 3)
                                              (t 4)))
                        (when (> seg-bytes rem)
                          (error 'plan-budget-error
                                 :reason (format nil "Overlay read exceeds ~D-byte line/read budget" max-bytes))))
               (push (subseq text pos trim-end) kept)
               (incf kept-bytes (+ seg-bytes sep-bytes))))
    (format nil "~{~A~^~%~}" (nreverse kept))))

(defun try-apply-effect-handler (call spec ctx root)
  "Attempt to handle CALL via its lexical handler stack (fail-closed when discharged).
Returns (values VALUE HANDLED-P)."
  (let ((eff (op-spec-effect spec))
        (op (plan-call-op call)))
    (dolist (frame (plan-call-handlers call) (values nil nil))
      (destructuring-bind (h-eff strategy config) frame
        (when (eq h-eff eff)
          (record-exec-attempt ctx)
          (ecase strategy
            (:mock
             (unless (value-matches-type-p config (op-spec-out-type spec))
               (error 'plan-type-error
                      :op op
                      :reason (format nil ":mock value ~A does not match output type ~S of ~S"
                                      (format-diagnostic-value config) (op-spec-out-type spec) op)))
             (return (values config t)))
            (:stage-patch
             (let* ((args (plan-call-args call))
                    (patch-path (or (and (stringp (getf args :path)) (getf args :path))
                                    (plan-call-resource call)))
                    (patch (list :id (plan-call-id call)
                                 :op op
                                 :path (clone-plan-value patch-path)
                                 :args (clone-plan-value args))))
               (record-exec-bytes ctx patch)
               (record-staged-patch ctx patch)
               (return (values t t))))
            (:overlay
             (let* ((args (plan-call-args call))
                    (path (getf args :path)))
               (multiple-value-bind (val found-p cell)
                   (overlay-lookup config path root ctx)
                 (case op
                   (:read-file
                    (if (and found-p (stringp val))
                        (let ((off (max 1 (or (getf args :offset) 1)))
                              (raw-lim (getf args :limit)))
                          (when (and raw-lim (> raw-lim 2000))
                            (error 'plan-validation-error
                                   :reason (format nil "read-file :limit ~D exceeds maximum supported limit (2000)"
                                                   raw-lim)))
                          (let ((lim (max 1 (or raw-lim 2000))))
                            (return (values (slice-string-lines val off lim (* 2 1024 1024) cell) t))))
                        (error 'plan-effect-error
                               :reason (format nil "Overlay miss for ~A (isolated from disk)" path))))
                   (:stat-file
                    (if (and found-p (stringp val))
                        (let ((byte-len (or (and cell (svref cell 1))
                                            (let ((n (utf8-byte-length val)))
                                              (when cell (setf (svref cell 1) n))
                                              n))))
                          (return (values (list :exists t :kind :regular
                                                :size byte-len :mtime 0 :ctime 0 :inode 0)
                                          t)))
                        (return (values (list :exists nil) t))))
                   (otherwise
                    (error 'plan-effect-error
                           :reason (format nil ":overlay handler does not support ~S" op)))))))))))))

;;;; Built-in kernel executors (bounded forward reader + exact read stamp)

(defun trim-incomplete-utf8-tail (octets len)
  "Return length <= LEN excluding any incomplete trailing UTF-8 multibyte sequence."
  (if (zerop len)
      0
      (let ((start (1- len)))
        ;; Walk back past up to 3 continuation bytes (#x80..#xBF).
        (loop while (and (> start 0)
                         (< (- len start) 4)
                         (= (logand (aref octets start) #xC0) #x80))
              do (decf start))
        (let* ((lead (aref octets start))
               (avail (- len start))
               (need (cond ((< lead #x80) 1)
                           ((= (logand lead #xE0) #xC0) 2)
                           ((= (logand lead #xF0) #xE0) 3)
                           ((= (logand lead #xF8) #xF0) 4)
                           (t 1))))
          (if (< avail need) start len)))))

(defun read-forward-lines (stream offset limit max-bytes)
  "Read lines forward from STREAM starting at 1-based OFFSET with exact byte-budget checks."
  (let ((buf (make-array 8192 :element-type '(unsigned-byte 8)))
        (line-buf (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (line-no 1)
        (kept '())
        (kept-count 0)
        (kept-bytes 0)
        (stop-early nil)
        (saw-any nil))
    (flet ((flush-line ()
             (when (>= line-no offset)
               (let* ((len (length line-buf))
                      (trim-len (if (and (plusp len) (= (aref line-buf (1- len)) 13))
                                    (1- len)
                                    len))
                      (text (octets-text line-buf 0 trim-len))
                      (text-bytes (utf8-byte-length text max-bytes))
                      (added (+ text-bytes (if kept 1 0))))
                 (when (> (+ kept-bytes added) max-bytes)
                   (error 'plan-budget-error
                          :reason (format nil "File read exceeds ~D-byte line/read budget" max-bytes)))
                 (push text kept)
                 (incf kept-count)
                 (incf kept-bytes added)
                 (when (>= kept-count limit)
                   (setf stop-early t))))
             (setf (fill-pointer line-buf) 0)
             (incf line-no)))
      (loop until stop-early
            for count = (read-sequence buf stream)
            while (plusp count)
            do (checkpoint)
               (setf saw-any t)
               (loop for i below count
                     until stop-early
                     for byte = (aref buf i)
                     do (if (= byte 10)
                            (flush-line)
                            (when (>= line-no offset)
                              ;; Allow an exact-fit line (plus optional CR) before rejecting.
                              (let ((avail (- max-bytes kept-bytes (if kept 1 0))))
                                (if (<= (length line-buf) avail)
                                    (vector-push-extend byte line-buf)
                                    (error 'plan-budget-error
                                           :reason (format nil "File read exceeds ~D-byte line/read budget"
                                                           max-bytes))))))))
      (when (and (not stop-early) saw-any (plusp (length line-buf)))
        (flush-line))
      (format nil "~{~A~^~%~}" (nreverse kept)))))

(defun exec-read-file-op (args)
  "Read bounded lines forward from `:path' preserving blank lines; return (values TEXT STAMP)."
  (let* ((path (getf args :path))
         (offset (max 1 (or (getf args :offset) 1)))
         (raw-lim (getf args :limit)))
    (when (and raw-lim (> raw-lim 2000))
      (error 'plan-validation-error
             :reason (format nil "read-file :limit ~D exceeds maximum supported limit (2000)"
                             raw-lim)))
    (let ((limit (max 1 (or raw-lim 2000)))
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
      (values text read-stamp))))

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
        (handler-case
            (progn
              (sb-posix:stat path)
              (let ((retry-st (file-stamp path :follow t)))
                (if retry-st
                    (values (list :exists t
                                  :kind (stamp-kind retry-st)
                                  :size (stamp-size retry-st)
                                  :mtime (stamp-mtime retry-st)
                                  :ctime (stamp-ctime retry-st)
                                  :inode (stamp-inode retry-st))
                            retry-st)
                    (error 'plan-effect-error
                           :reason (format nil "Failed to stat ~A" path)))))
          (sb-posix:syscall-error (err)
            (let ((errno (sb-posix:syscall-errno err)))
              (if (or (= errno sb-posix:enoent) (= errno sb-posix:enotdir))
                  (values (list :exists nil) nil)
                  (error 'plan-effect-error
                         :reason (format nil "Failed to stat ~A: ~A" path err)))))
          ((or file-error sb-int:character-encoding-error) (err)
            (error 'plan-effect-error
                   :reason (format nil "Failed to stat ~A: ~A" path err)))))))

(defun exec-list-dir-op (args &optional ctx)
  "Return (values NAMES STAMP) for directory `:path', respecting wire budget and checkpoints."
  (let* ((path (getf args :path))
         (st (file-stamp path :follow t)))
    (unless (and st (eq (stamp-kind st) :directory))
      (error 'plan-effect-error :reason (format nil "Cannot list directory: ~A" path)))
    (let* ((budget-target (and ctx (or (plan-exec-ctx-budget-owner ctx) ctx)))
           (shared-cap (and budget-target (plan-exec-ctx-max-bytes budget-target)))
           (cap (if shared-cap
                    (max 0 (- shared-cap
                              (sb-thread:with-mutex ((plan-exec-ctx-lock budget-target))
                                (plan-exec-ctx-acc-bytes budget-target))))
                    *plan-max-wire-bytes*))
           (reserved 0))
      (unwind-protect
           (let ((names '())
                 (count 0)
                 (est-bytes 2))
             (declare (type fixnum count))
             (flet ((reserve-delta (delta)
                      (when (and shared-cap (plusp delta))
                        (sb-thread:with-mutex ((plan-exec-ctx-lock budget-target))
                          (when (> (+ (plan-exec-ctx-acc-bytes budget-target) delta) shared-cap)
                            (error 'plan-budget-error
                                   :reason (format nil "Directory listing exceeds ~D-byte wire budget" shared-cap)))
                          (incf (plan-exec-ctx-acc-bytes budget-target) delta)
                          (incf reserved delta)))))
               (unless (lispm-kernel/files:map-directory-names
                        path
                        (lambda (name)
                          (when (zerop (logand count 255))
                            (checkpoint))
                          (incf count)
                          (incf est-bytes (+ 1 (estimate-string-wire-bytes name (or shared-cap cap))))
                          (when (> est-bytes cap)
                            (error 'plan-budget-error
                                   :reason (format nil "Directory listing exceeds ~D-byte wire budget"
                                                   (or shared-cap cap))))
                          (when (>= (- est-bytes reserved) 4096)
                            (reserve-delta (- est-bytes reserved)))
                          (push name names))
                        :on-error (lambda (err)
                                    (error 'plan-effect-error
                                           :reason (format nil "Failed reading directory ~A: ~A" path err)))
                        :on-undecodable (lambda (err)
                                          (error 'plan-effect-error
                                                 :reason (format nil "Undecodable entry in directory ~A: ~A"
                                                                 path err))))
                 (error 'plan-effect-error :reason (format nil "Cannot open directory: ~A" path)))
               (when (> est-bytes reserved)
                 (reserve-delta (- est-bytes reserved)))
               (values (sort names #'string<) st)))
        (when (and budget-target (plusp reserved))
          (sb-thread:with-mutex ((plan-exec-ctx-lock budget-target))
            (setf (plan-exec-ctx-acc-bytes budget-target)
                  (max 0 (- (plan-exec-ctx-acc-bytes budget-target) reserved)))))))))

(defun exec-search-files-op (args &optional ctx)
  "Search `:path' (defaulting to plan root) for `:pattern'; return (values ITEMS NIL)."
  (let* ((raw-path (getf args :path))
         (plan-root (or (and ctx (plan-exec-ctx-root ctx)) "."))
         (sandbox (and ctx (plan-exec-ctx-sandbox ctx)))
         (path (if (and (stringp raw-path) (plusp (length raw-path)))
                   raw-path
                   plan-root))
         (_ (when sandbox
              (check-algebraic-sandbox-path path sandbox nil :search-files)))
         (pattern (getf args :pattern))
         (glob (getf args :glob))
         (case-fold (and (getf args :case-fold) t))
         (matcher (handler-case (compile-matcher pattern case-fold)
                    (error (err)
                      (error 'plan-validation-error
                             :reason (format nil "Invalid :search-files pattern ~S: ~A"
                                             pattern err)))))
         (is-dir (searchable-directory-p path))
         (search-entry (if (and is-dir (plusp (length path))
                                (not (char= (char path (1- (length path))) #\/)))
                           (concatenate 'string path "/")
                           path))
         (glob-pred (make-glob-predicate
                     glob (if is-dir path nil)))
         (track-obs (and ctx (plan-exec-ctx-track-observations ctx)))
         (sb-dir-pred (when (algebraic-sandbox-path-constrained-p sandbox)
                        (lambda (d) (algebraic-sandbox-path-allowed-p d sandbox nil))))
         (dir-pred (cond
                     ((and track-obs sb-dir-pred)
                      (lambda (d)
                        (when (funcall sb-dir-pred d)
                          (record-fs-observation ctx d :search-files)
                          t)))
                     (track-obs
                      (lambda (d)
                        (record-fs-observation ctx d :search-files)
                        t))
                     (t sb-dir-pred)))
         (file-observer (when track-obs
                          (lambda (file)
                            (when (or (not (algebraic-sandbox-path-constrained-p sandbox))
                                      (algebraic-sandbox-path-allowed-p file sandbox nil))
                              (record-fs-observation ctx file :search-files)))))
         (all-files (expand-search-entries (list search-entry) glob-pred dir-pred file-observer))
         (items '())
         (count 0))
    (declare (ignore _) (type fixnum count))
    (dolist (file all-files)
      (when (zerop (logand count 15))
        (checkpoint))
      (incf count)
      (when (or (not (algebraic-sandbox-path-constrained-p sandbox))
                (algebraic-sandbox-path-allowed-p file sandbox nil))
        (let ((entry (scan-one-file file matcher (* 1024 1024) 200)))
          (when (consp entry)
            (push entry items)))))
    (values (nreverse items) nil)))

(defun run-builtin-op (op args &optional ctx)
  "Execute built-in kernel OP on ARGS; return (values VALUE OBSERVED-STAMP)."
  (let ((sandbox (and ctx (plan-exec-ctx-sandbox ctx))))
    (when (and sandbox (member op '(:read-file :stat-file :list-dir) :test #'eq))
      (let ((p (getf args :path)))
        (when (stringp p)
          (check-algebraic-sandbox-path p sandbox nil op))))
    (case op
      (:echo (values (clone-plan-value (getf args :value)) nil))
      (:read-file (exec-read-file-op args))
      (:stat-file (exec-stat-file-op args))
      (:list-dir (exec-list-dir-op args ctx))
      (:search-files (exec-search-files-op args ctx))
      (otherwise
       (error 'plan-effect-error
              :reason (format nil "No kernel executor registered for operator ~S" op))))))

;;;; Dataflow resolution, branch-isolated recovery, and wave execution

(defun build-plist-field-index (val)
  "Validate VAL as a finite proper plist and return an `eq' hash table of first-occurrence fields, or `:invalid'."
  (if (not (valid-plist-p val))
      :invalid
      (let ((tbl (make-hash-table :test #'eq)))
        (loop for (k v) on val by #'cddr
              do (multiple-value-bind (_ existing-p) (gethash k tbl)
                   (declare (ignore _))
                   (unless existing-p
                     (setf (gethash k tbl) v))))
        tbl)))

(defun lookup-plist-field (ctx val fld)
  "Return (values VALUE FOUND-P VALID-PLIST-P) for FLD in VAL, caching per-branch index on CTX's budget owner."
  (let* ((owner (and ctx (or (plan-exec-ctx-budget-owner ctx) ctx)))
         (idx (if owner
                  (sb-thread:with-mutex ((plan-exec-ctx-lock owner))
                    (multiple-value-bind (hit found-p)
                        (gethash val (plan-exec-ctx-plist-indexes owner))
                      (if found-p
                          hit
                          (setf (gethash val (plan-exec-ctx-plist-indexes owner))
                                (build-plist-field-index val)))))
                  (build-plist-field-index val))))
    (if (eq idx :invalid)
        (values nil nil nil)
        (multiple-value-bind (v found-p) (gethash fld idx)
          (values v found-p t)))))

(defun clone-plan-value-for-ctx (ctx datum)
  "Clone DATUM while atomically charging copied bytes against CTX's execution-wide clone budget."
  (if (null ctx)
      (clone-plan-value datum)
      (let* ((target (or (plan-exec-ctx-overlay-owner ctx) ctx))
             (cap (plan-exec-ctx-max-clone-bytes target)))
        (sb-thread:with-mutex ((plan-exec-ctx-lock target))
          (let* ((remaining (max 0 (- cap (plan-exec-ctx-clone-bytes target))))
                 (*plan-clone-budget-bytes* (list remaining)))
            (unwind-protect
                 (clone-plan-value datum :max-bytes remaining)
              (let ((used (max 0 (- remaining (car *plan-clone-budget-bytes*)))))
                (when (plusp used)
                  (incf (plan-exec-ctx-clone-bytes target) used)))))))))

(defun resolve-plan-call (call by-id root registry &optional ctx)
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
                                                     :reason (format nil "Unresolved dataflow target ~A"
                                                                     (format-diagnostic-value tid))))
                                            (let ((extracted
                                                    (if fld
                                                        (multiple-value-bind (found field-p valid-p)
                                                            (lookup-plist-field ctx val fld)
                                                          (unless valid-p
                                                            (error 'plan-type-error
                                                                   :op (plan-call-op call) :field k
                                                                   :reason (format nil "Expected plist from ~A for :field ~S, got ~A"
                                                                                   (format-diagnostic-value tid) fld
                                                                                   (format-diagnostic-value val))))
                                                          (unless field-p
                                                            (error 'plan-type-error
                                                                   :op (plan-call-op call) :field k
                                                                   :reason (format nil "Missing :field ~S in plist output of ~A"
                                                                                   fld (format-diagnostic-value tid))))
                                                          found)
                                                        val)))
                                              ;; Normalize newly substituted :path values once for fs-domain ops.
                                              (if (and (eq k :path) (stringp extracted)
                                                       spec (eq (effect-domain (op-spec-effect spec)) :fs))
                                                  (normalize-plan-path root extracted :collapse-dotdot nil :expand-home t)
                                                  extracted))))
                                        v))))
               ;; Already-sorted plist; share immutable values until exposed to mutable boundaries.
               (canon-args resolved-raw)
               (handlers (plan-call-handlers call))
               (pre-call (make-plan-call (plan-call-id call) (plan-call-op call) canon-args
                                         :resource :all
                                         :effectful (plan-call-effectful call)
                                         :handlers handlers)))
          (check-call-schema pre-call spec)
          (let* ((res-fn (and spec (op-spec-resource-fn spec)))
                 (builtin-res-fn-p (or (eq res-fn #'path-resource)
                                       (eq res-fn #'dir-resource)
                                       (eq res-fn #'buffer-resource)))
                 (resource (if res-fn
                               (if builtin-res-fn-p
                                   (funcall res-fn canon-args ".")
                                   (funcall res-fn
                                            (clone-plan-value-for-ctx ctx canon-args)
                                            (clone-plan-value-for-ctx ctx root)))
                               :all)))
            (make-plan-call (plan-call-id call) (plan-call-op call) canon-args
                            :canonical-key nil
                            :resource resource
                            :effectful (plan-call-effectful call)
                            :handlers handlers))))))

(defun copy-result-table (src)
  "Return a shallow copy of hash-table SRC."
  (let ((dst (make-hash-table :test #'equal)))
    (when src
      (maphash (lambda (k v) (setf (gethash k dst) v)) src))
    dst))

(defun execute-single-call (call registry cache executors use-cache &optional by-id (root ".") ctx)
  "Execute CALL through handlers, cache, or executor; return (values ID VALUE CACHED-P)."
  (let* ((effective (if by-id (resolve-plan-call call by-id root registry ctx) call))
         (op (plan-call-op effective))
         (spec (find-op-spec op registry))
         (scalar-custom (and executors (gethash op executors)))
         (batch-custom (and (null scalar-custom) executors (gethash (cons :batch op) executors)))
         (custom (or scalar-custom
                     (when batch-custom
                       (lambda (args)
                         (let ((vals (funcall batch-custom (list args))))
                           (unless (and (proper-list-p vals) (= (length vals) 1))
                             (error 'plan-effect-error
                                    :reason (format nil "Batch executor for ~S returned ~A results for 1 member"
                                                    op (if (proper-list-p vals) (length vals) "invalid"))))
                           (first vals))))))
         ;; Isolate custom executors and non-default registries from read caching.
         (builtin-spec (find-op-spec op *builtin-op-registry*))
         (matches-builtin (and builtin-spec
                               (eq (op-spec-effect spec) (op-spec-effect builtin-spec))
                               (eq (op-spec-host spec) (op-spec-host builtin-spec))
                               (eq (op-spec-out-type spec) (op-spec-out-type builtin-spec))
                               (schemas-compatible-p (op-spec-in-schema spec)
                                                     (op-spec-in-schema builtin-spec))))
         (cache-read-active (and use-cache cache (null custom) matches-builtin)))
    (let* ((sandbox (and ctx (plan-exec-ctx-sandbox ctx)))
           (eff (op-spec-effect spec)))
      ;; Enforce filesystem path/resource bounds BEFORE applying non-mock handlers
      ;; (e.g. :stage-patch / :overlay) so dynamic `:ref' paths cannot bypass policy.
      (check-algebraic-sandbox-call-paths effective spec sandbox root t)
      (multiple-value-bind (hval handled-p)
          (try-apply-effect-handler effective spec ctx root)
        (when handled-p
          (unless (value-matches-type-p hval (op-spec-out-type spec))
            (error 'plan-type-error
                   :op op
                   :reason (format nil "Handler result ~A does not match output type ~S of ~S"
                                   (format-diagnostic-value hval) (op-spec-out-type spec) op)))
          (record-exec-bytes ctx hval)
          (return-from execute-single-call (values (plan-call-id effective) hval nil))))
      (when (and sandbox (eq eff :world))
        (ecase (algebraic-sandbox-policy-world-policy sandbox)
          (:deny
           (error 'algebraic-sandbox-error
                  :reason (format nil "World operator ~S is denied by sandbox :world-policy :deny" op)))
          (:route
           (let ((router (algebraic-sandbox-policy-world-router sandbox)))
             (unless router
               (error 'algebraic-sandbox-error
                      :reason (format nil "World operator ~S requires a sandbox :world-router (fail-closed)" op)))
             (record-exec-attempt ctx)
             (unwind-protect
                  (let ((val (funcall router op (clone-plan-value-for-ctx ctx (plan-call-args effective)) sandbox)))
                    (unless (value-matches-type-p val (op-spec-out-type spec))
                      (error 'plan-type-error
                             :op op
                             :reason (format nil "World router result ~A does not match output type ~S of ~S"
                                             (format-diagnostic-value val) (op-spec-out-type spec) op)))
                    (record-exec-bytes ctx val)
                    (return-from execute-single-call
                      (values (plan-call-id effective) (clone-plan-value-for-ctx ctx val) nil)))
               (when cache
                 (plan-cache-bump-epoch cache)))))
          (:allow nil))))
    (unless custom
      (unless matches-builtin
        (error 'plan-effect-error
               :reason (format nil "Custom spec for ~S (~S / ~S) requires an explicit executor"
                               op (op-spec-host spec) (op-spec-effect spec)))))
    (when (and cache-read-active (null (plan-call-canonical-key effective)) (op-cacheable-p spec))
      (setf effective
            (make-plan-call (plan-call-id effective) (plan-call-op effective)
                            (plan-call-args effective)
                            :canonical-key (plan-call-effective-cache-key effective)
                            :resource (plan-call-resource effective)
                            :effectful (plan-call-effectful effective)
                            :handlers (plan-call-handlers effective))))
    (when cache-read-active
      (multiple-value-bind (cached hit-p cached-stamp) (plan-cache-lookup cache effective spec)
        (when hit-p
          (when (eq (op-spec-effect spec) :read-fs)
            (let ((obs-path (or (getf (plan-call-args effective) :path)
                                (resource-path-string (plan-call-resource effective)))))
              (when (stringp obs-path)
                (record-fs-observation ctx obs-path op cached-stamp))))
          (record-cache-hit ctx)
          (record-exec-bytes ctx cached)
          (return-from execute-single-call (values (plan-call-id effective) cached t)))))
    (let ((write-op-p (effect-write-p (op-spec-effect spec)))
          (read-epoch (when (and use-cache cache cache-read-active
                                 (not (effect-write-p (op-spec-effect spec))))
                        (plan-cache-current-epoch cache)))
          (read-time (when (and use-cache cache cache-read-active
                                (not (effect-write-p (op-spec-effect spec))))
                       (current-unix-seconds))))
      (record-exec-attempt ctx)
      (unwind-protect
           (multiple-value-bind (value observed-stamp)
               (if custom
                   (values (funcall custom (clone-plan-value-for-ctx ctx (plan-call-args effective))) nil)
                   (run-builtin-op op (plan-call-args effective) ctx))
             (unless (value-matches-type-p value (op-spec-out-type spec))
               (error 'plan-type-error
                      :op op
                      :reason (format nil "Executor result ~A does not match output type ~S of ~S"
                                      (format-diagnostic-value value) (op-spec-out-type spec) op)))
             (when (eq (op-spec-effect spec) :read-fs)
               (let ((obs-path (or (getf (plan-call-args effective) :path)
                                   (resource-path-string (plan-call-resource effective)))))
                 (when (stringp obs-path)
                   (record-fs-observation ctx obs-path op observed-stamp))))
             (record-exec-bytes ctx value)
             (let ((snap (if custom (clone-plan-value-for-ctx ctx value) value)))
               (when (and use-cache cache cache-read-active (not write-op-p))
                 (plan-cache-store cache effective spec snap observed-stamp read-epoch read-time))
               (values (plan-call-id effective) snap nil)))
        (when (and cache write-op-p)
          (if (stringp (plan-call-resource effective))
              (plan-cache-invalidate-path cache (plan-call-resource effective))
              (plan-cache-bump-epoch cache)))))))

(defun execute-scheduled-waves (compiled registry cache executors use-cache threads by-id ctx
                                &optional (strict-par nil) (initial-world nil) (speculative-p nil))
  "Execute all waves of COMPILED into BY-ID and CTX; return list of (ID VALUE CACHED-P)."
  (let ((triples '())
        (plan-root (compiled-plan-root compiled))
        (refs-by-target (make-hash-table :test #'equal))
        (saw-world initial-world))
    (dolist (ref (compiled-plan-refs compiled))
      (push (plan-ref-id ref) (gethash (plan-ref-target-id ref) refs-by-target)))
    (dolist (wave (compiled-plan-waves compiled))
      (checkpoint)
      (let* ((items (loop for it in (plan-wave-items wave)
                          if (and (plan-batch-p it)
                                  (not (and executors
                                            (gethash (cons :batch (plan-batch-op it)) executors))))
                            append (plan-batch-members it)
                          else
                            collect it))
             (multi (> (length items) 1))
             ;; Avoid nested parallel-map oversubscription when outer wave is already parallel.
             (inner-threads (if multi 1 threads))
             (item-results
               (if multi
                   (let* ((budget-box (cons nil nil))
                          (err-box (cons nil nil))
                          (root-budget (and ctx (or (plan-exec-ctx-budget-owner ctx) ctx)))
                          (root-overlay (and ctx (or (plan-exec-ctx-overlay-owner ctx) ctx)))
                          (item-ctxs (loop repeat (length items)
                                           collect (when ctx
                                                     (make-plan-exec-ctx
                                                      :max-bytes (plan-exec-ctx-max-bytes ctx)
                                                      :budget-owner root-budget
                                                      :overlay-owner root-overlay
                                                      :root (plan-exec-ctx-root ctx)
                                                      :sandbox (plan-exec-ctx-sandbox ctx)
                                                      :track-observations (plan-exec-ctx-track-observations ctx)))))
                          (entries (loop for it in items
                                         for ictx in item-ctxs
                                         for idx from 0
                                         collect (list it ictx idx))))
                      (unwind-protect
                           (let ((groups
                                   (handler-case
                                       (parallel-map
                                        (lambda (entry)
                                          (destructuring-bind (it ictx idx) entry
                                            (handler-bind
                                                (((or plan-budget-error algebraic-sandbox-error
                                                      plan-continuation-error plan-snapshot-stale-error)
                                                   (lambda (e)
                                                     (sb-ext:compare-and-swap (car budget-box) nil e))))
                                              (if speculative-p
                                                  (handler-case
                                                      (execute-wave-item it registry cache executors
                                                                         use-cache inner-threads by-id plan-root
                                                                         ictx strict-par saw-world)
                                                    ((or plan-budget-error algebraic-sandbox-error
                                                         plan-continuation-error plan-snapshot-stale-error)
                                                      (e) (error e))
                                                    (error (e)
                                                      (loop for cur = (car err-box)
                                                            while (or (null cur) (< idx (car cur)))
                                                            until (eq cur (sb-ext:compare-and-swap
                                                                           (car err-box) cur (cons idx e))))
                                                      nil))
                                                  (execute-wave-item it registry cache executors
                                                                     use-cache inner-threads by-id plan-root
                                                                     ictx strict-par saw-world)))))
                                        entries
                                        :threads threads)
                                     (error (e)
                                       (error (or (car budget-box) e))))))
                             (when speculative-p
                               (when (car budget-box)
                                 (error (car budget-box)))
                               (when (car err-box)
                                 (error (cdr (car err-box)))))
                             ;; Merge per-item patches and budgets in deterministic item order.
                             (dolist (ictx item-ctxs)
                               (when ictx
                                 (merge-exec-ctx ctx ictx)))
                             groups)
                        ;; Release any unmerged sibling byte reservations if the wave failed.
                        (dolist (ictx item-ctxs)
                          (when ictx
                            (release-exec-bytes ictx)))))
                   (mapcar (lambda (item)
                             (execute-wave-item item registry cache executors
                                                use-cache threads by-id plan-root ctx strict-par saw-world))
                           items))))
        (dolist (item items)
          (when (item-has-unhandled-world-p item registry)
            (setf saw-world t)))
        (dolist (group item-results)
          (dolist (triple group)
            (destructuring-bind (id val cached-p) triple
              (setf (gethash id by-id) val)
              (push (list id val cached-p) triples)
              ;; Publish and charge deduplicated alias IDs immediately in O(aliases) as their producer settles.
              (dolist (alias-id (gethash id refs-by-target))
                (record-exec-bytes ctx val)
                (setf (gethash alias-id by-id) val)))))))
    (nreverse triples)))

(defun execute-subplan (node registry cache executors use-cache threads parent-by-id root parent-ctx
                        &optional (strict-par nil) (saw-world nil) compiled-subplan)
  "Execute canonical recovery body NODE with isolated local results, reusing COMPILED-SUBPLAN when given."
  (let* ((sub-compiled (if (compiled-plan-p compiled-subplan)
                           compiled-subplan
                           (compile-canonical-node node root registry strict-par '() saw-world)))
         (local-by-id (let ((tbl (make-hash-table :test #'equal)))
                        (when parent-by-id
                          (dolist (dep (item-external-dep-ids node))
                            (multiple-value-bind (v found-p) (gethash dep parent-by-id)
                              (when found-p
                                (setf (gethash dep tbl) v)))))
                        tbl))
         (local-ctx (make-plan-exec-ctx
                     :max-bytes (and parent-ctx (plan-exec-ctx-max-bytes parent-ctx))
                     :budget-owner nil
                     :overlay-owner (and parent-ctx (or (plan-exec-ctx-overlay-owner parent-ctx) parent-ctx))
                     :root (if parent-ctx
                               (plan-exec-ctx-root parent-ctx)
                               (compiled-plan-root sub-compiled))
                     :sandbox (and parent-ctx (plan-exec-ctx-sandbox parent-ctx))
                     :track-observations (and parent-ctx (plan-exec-ctx-track-observations parent-ctx))))
         (committed nil))
    (unwind-protect
         (let ((triples (execute-scheduled-waves sub-compiled registry cache executors
                                                 use-cache threads local-by-id local-ctx strict-par saw-world t)))
           (dolist (ref (compiled-plan-refs sub-compiled))
             (let* ((id (plan-ref-id ref))
                    (target (plan-ref-target-id ref))
                    (val (gethash target local-by-id)))
               (push (list id val :deduped) triples)))
           ;; Commit staged patches, merge counts, and results only after the subplan succeeds.
           (record-merged-count local-ctx (getf (compiled-plan-stats sub-compiled) :merged 0))
           (merge-exec-ctx parent-ctx local-ctx)
           (setf committed t)
           triples)
      (unless committed
        (release-exec-bytes local-ctx)))))

(defun execute-wave-item (item registry cache executors use-cache threads by-id root ctx
                          &optional (strict-par nil) (saw-world nil))
  "Execute one wave ITEM; return list of (ID VALUE CACHED-P) triples."
  (etypecase item
    (plan-call
     (multiple-value-bind (id val cached-p)
         (execute-single-call item registry cache executors use-cache by-id root ctx)
       (list (list id val cached-p))))
    (plan-batch
     (let* ((op (plan-batch-op item))
            (raw-members (plan-batch-members item))
            (batch-key (cons :batch op))
            (batch-fn (and executors (gethash batch-key executors))))
       (if batch-fn
           (let* ((members (mapcar (lambda (c) (resolve-plan-call c by-id root registry ctx))
                                   raw-members))
                  (spec (find-op-spec op registry))
                  (sandbox (and ctx (plan-exec-ctx-sandbox ctx)))
                  (write-op-p (and spec (effect-write-p (op-spec-effect spec)))))
             (when sandbox
               (dolist (m members)
                 (check-algebraic-sandbox-call-paths m spec sandbox root t)))
             (record-exec-attempt ctx (length members))
             (record-executed-merged-count ctx (max 0 (1- (length members))))
             (unwind-protect
                  (let ((vals (funcall batch-fn
                                       (mapcar (lambda (m) (clone-plan-value-for-ctx ctx (plan-call-args m)))
                                               members))))
                    (unless (and (proper-list-p vals) (= (length vals) (length members)))
                      (error 'plan-effect-error
                             :reason (format nil "Batch executor for ~S returned ~A results for ~D members"
                                             op (if (proper-list-p vals) (length vals) "invalid") (length members))))
                    (dolist (val vals)
                      (when spec
                        (unless (value-matches-type-p val (op-spec-out-type spec))
                          (error 'plan-type-error
                                 :op op
                                 :reason (format nil "Batch executor result ~A does not match output type ~S of ~S"
                                                 (format-diagnostic-value val) (op-spec-out-type spec) op))))
                      (record-exec-bytes ctx val))
                    (mapcar (lambda (call val)
                              (list (plan-call-id call) (clone-plan-value-for-ctx ctx val) nil))
                            members vals))
               (when (and cache write-op-p)
                 (if (eq (op-spec-effect spec) :write-fs)
                     (dolist (member members)
                       (let ((res (plan-call-resource member)))
                         (if (stringp res)
                             (plan-cache-invalidate-path cache res)
                             (plan-cache-bump-epoch cache))))
                     (plan-cache-bump-epoch cache)))))
           (if (> threads 1)
               (let ((budget-box (cons nil nil)))
                 (handler-case
                     (parallel-map
                      (lambda (call)
                        (handler-bind
                            (((or plan-budget-error algebraic-sandbox-error)
                               (lambda (e)
                                 (sb-ext:compare-and-swap (car budget-box) nil e))))
                          (multiple-value-bind (id val cached-p)
                              (execute-single-call call registry cache executors use-cache by-id root ctx)
                            (list id val cached-p))))
                      raw-members
                      :threads threads)
                   (error (e)
                     (error (or (car budget-box) e)))))
               (mapcar (lambda (call)
                         (multiple-value-bind (id val cached-p)
                             (execute-single-call call registry cache executors use-cache by-id root ctx)
                           (list id val cached-p)))
                       raw-members)))))
    (plan-retry
     (let ((max-n (plan-retry-max-attempts item))
           (body (plan-retry-body item))
           (compiled-body (plan-retry-compiled-body item)))
       (loop for attempt from 1 to max-n
             do (checkpoint)
                (handler-case
                    (return (execute-subplan body registry cache executors
                                             use-cache threads by-id root ctx strict-par saw-world
                                             compiled-body))
                  ((or plan-budget-error algebraic-sandbox-error
                       plan-continuation-error plan-snapshot-stale-error)
                    (e)
                    (error e))
                  (error (e)
                    (when (= attempt max-n)
                      (error e)))))))
    (plan-fallback
     (checkpoint)
     (handler-case
         (execute-subplan (plan-fallback-primary item) registry cache executors
                          use-cache threads by-id root ctx strict-par saw-world
                          (plan-fallback-compiled-primary item))
       ((or plan-budget-error algebraic-sandbox-error
            plan-continuation-error plan-snapshot-stale-error)
         (e)
         (error e))
       (error ()
         (checkpoint)
         (execute-subplan (plan-fallback-backup item) registry cache executors
                          use-cache threads by-id root ctx strict-par saw-world
                          (plan-fallback-compiled-backup item)))))
    ((or plan-par plan-seq)
     (execute-subplan item registry cache executors use-cache threads by-id root ctx strict-par saw-world))))

(defun verify-registry-matches-snapshot (compiled registry snapshot)
  "Verify every operator referenced in COMPILED keeps its exact immutable `op-spec' in REGISTRY."
  (dolist (wave (compiled-plan-waves compiled))
    (dolist (item (plan-wave-items wave))
      (dolist (leaf (item-leaf-calls item))
        (let* ((op (plan-call-op leaf))
               (cur (find-op-spec op registry))
               (snap (find-op-spec op snapshot)))
          (unless (and cur snap (eq cur snap))
            (error 'plan-effect-error
                   :reason (format nil "Execution registry spec for ~S differs from compiled snapshot"
                                   op))))))))

(defun normalize-executors-table (executors)
  "Return an `equal'-tested hash table view of EXECUTORS so `(:batch . op)' keys always match."
  (when executors
    (if (eq (hash-table-test executors) 'equal)
        executors
        (let ((copy (make-hash-table :test #'equal)))
          (maphash (lambda (k v) (setf (gethash k copy) v)) executors)
          copy))))

(defun compiled-plan-needs-frame-machine-p (compiled)
  "Return true when COMPILED contains any `:suspend' or `:control' wave."
  (some (lambda (w) (not (eq (plan-wave-kind w) :compute)))
        (compiled-plan-waves compiled)))

(declaim (ftype (function (t &key (:root string) (:registry hash-table) (:cache t) (:use-cache t)
                             (:executors t) (:strict-par t) (:threads t) (:max-bytes t)
                             (:sandbox t) (:allow-suspend t) (:consistency keyword)
                             (:workflow-id t) (:source-sexp t) (:splice-depth integer)
                             (:initial-by-id t) (:exec-ctx t))
                          list)
                execute-plan-with-continuations))

(defun validate-consistency-mode (consistency)
  "Validate CONSISTENCY is `:snapshot' or `:frozen-prefix'; signal `plan-validation-error' otherwise."
  (unless (member consistency '(:snapshot :frozen-prefix) :test #'eq)
    (error 'plan-validation-error
           :reason (format nil "Invalid :consistency ~A (expected :snapshot or :frozen-prefix)"
                           (format-diagnostic-value consistency))))
  consistency)

(defun verify-compiled-fs-assumptions (compiled)
  "Re-verify filesystem topology/inode/symlink assumptions recorded in COMPILED."
  (let ((*plan-fs-id-cache* (make-hash-table :test #'equal))
        (checked (make-hash-table :test #'equal))
        (res-memo (make-hash-table :test #'equal))
        (par-memo (make-hash-table :test #'equal))
        (sdeps-memo (make-hash-table :test #'equal))
        (stamp-memo (make-hash-table :test #'equal))
        (anc-memo (make-hash-table :test #'equal))
        (anc-set-memo (make-hash-table :test #'equal)))
    (dolist (assumption (compiled-plan-fs-assumptions compiled) t)
      (unless (gethash assumption checked)
        (setf (gethash assumption checked) t)
        (destructuring-bind (raw-path raw-res expected-res expected-dev-ino
                             expected-par expected-sdeps expected-anc expected-anc-set
                             expected-res-anc expected-res-anc-set)
            assumption
          (let* ((cur-res
                   (multiple-value-bind (hit found-p) (gethash raw-res res-memo)
                     (if found-p hit (setf (gethash raw-res res-memo) (resolve-disk-resource raw-res)))))
                 (cur-par
                   (multiple-value-bind (hit found-p) (gethash raw-res par-memo)
                     (if found-p hit (setf (gethash raw-res par-memo) (resolve-parent-lexical-resource raw-res)))))
                 (cur-sdeps
                   (multiple-value-bind (hit found-p) (gethash raw-path sdeps-memo)
                     (if found-p hit (setf (gethash raw-path sdeps-memo) (collect-symlink-traversal-deps raw-path)))))
                 (cur-dev-ino
                   (multiple-value-bind (hit found-p) (gethash raw-path stamp-memo)
                     (if found-p
                         hit
                         (let ((st (file-stamp raw-path :follow t)))
                           (setf (gethash raw-path stamp-memo)
                                 (and st (cons (stamp-device st) (stamp-inode st))))))))
                 (cur-anc
                   (multiple-value-bind (hit found-p) (gethash raw-path anc-memo)
                     (if found-p hit (setf (gethash raw-path anc-memo) (nearest-existing-ancestor-identity raw-path)))))
                 (cur-anc-set
                   (multiple-value-bind (hit found-p) (gethash raw-path anc-set-memo)
                     (if found-p hit (setf (gethash raw-path anc-set-memo) (existing-ancestor-dev-inodes raw-path)))))
                 (cur-res-path (resource-path-string cur-res))
                 (cur-res-anc
                   (and (stringp cur-res-path)
                        (multiple-value-bind (hit found-p) (gethash cur-res-path anc-memo)
                          (if found-p hit (setf (gethash cur-res-path anc-memo)
                                                (nearest-existing-ancestor-identity cur-res-path))))))
                 (cur-res-anc-set
                   (and (stringp cur-res-path)
                        (multiple-value-bind (hit found-p) (gethash cur-res-path anc-set-memo)
                          (if found-p hit (setf (gethash cur-res-path anc-set-memo)
                                                (existing-ancestor-dev-inodes cur-res-path)))))))
            (unless (and (equal cur-res expected-res)
                         (equal cur-par expected-par)
                         (equal cur-sdeps expected-sdeps)
                         (equal cur-dev-ino expected-dev-ino)
                         (equal cur-anc expected-anc)
                         (equal cur-anc-set expected-anc-set)
                         (equal cur-res-anc expected-res-anc)
                         (equal cur-res-anc-set expected-res-anc-set))
              (error 'plan-snapshot-stale-error
                     :reason (format nil "Compiled plan filesystem alias/inode changed for ~S; recompile plan"
                                     raw-path)))))))))

(defun execute-plan (plan-or-sexp &key (root "." root-supplied-p)
                                       (registry *default-op-registry* registry-supplied-p)
                                       (cache *kernel-plan-cache*) (use-cache t)
                                       executors (strict-par nil) (threads 4)
                                       (max-bytes *plan-max-wire-bytes*)
                                       sandbox
                                       (allow-suspend nil)
                                       (consistency :snapshot)
                                       workflow-id
                                       source-sexp)
  "Compile (if needed) and execute PLAN-OR-SEXP across `lispm-kernel' parallel waves.
Optional SANDBOX is a `algebraic-sandbox-policy' or wire plist enforcing effect and path bounds.
When ALLOW-SUSPEND is non-nil, unhandled suspendable host effects (`:llm' / `:human') yield a
`(:ok t :status :suspended :handle ... :requests ...)' response resumable via `resume-plan'."
  (let* ((executors (normalize-executors-table executors))
         (eff-source-sexp (or source-sexp (unless (compiled-plan-p plan-or-sexp) plan-or-sexp)))
         (policy (parse-algebraic-sandbox sandbox (if (compiled-plan-p plan-or-sexp)
                                                   (compiled-plan-root plan-or-sexp)
                                                   root)))
         (compiled (if (compiled-plan-p plan-or-sexp)
                       plan-or-sexp
                       (compile-plan (apply-algebraic-sandbox-wrapper plan-or-sexp policy)
                                     :root root :registry registry
                                     :strict-par strict-par)))
         (eff-registry
           (if (compiled-plan-p plan-or-sexp)
               (let ((bound (compiled-plan-registry compiled)))
                 (when root-supplied-p
                   (unless (and (stringp root) (plusp (length root))
                                (equal (expand-home-plan-path root) (compiled-plan-root compiled)))
                     (error 'plan-effect-error
                            :reason (format nil "Compiled plan root ~S does not match requested :root ~S"
                                            (compiled-plan-root compiled) root))))
                 (when (and registry-supplied-p bound)
                   (verify-registry-matches-snapshot compiled registry bound))
                 (when (and strict-par (not (compiled-plan-strict-par compiled)))
                   (error 'plan-effect-error
                          :reason "Compiled plan was not validated with :strict-par t"))
                 (let ((*plan-fs-id-cache* (make-hash-table :test #'equal))
                       (checked (make-hash-table :test #'equal))
                       (res-memo (make-hash-table :test #'equal))
                       (par-memo (make-hash-table :test #'equal))
                       (sdeps-memo (make-hash-table :test #'equal))
                       (stamp-memo (make-hash-table :test #'equal))
                       (anc-memo (make-hash-table :test #'equal))
                       (anc-set-memo (make-hash-table :test #'equal)))
                   (dolist (assumption (compiled-plan-fs-assumptions compiled))
                     (unless (gethash assumption checked)
                       (setf (gethash assumption checked) t)
                       (destructuring-bind (raw-path raw-res expected-res expected-dev-ino
                                            expected-par expected-sdeps expected-anc expected-anc-set
                                            expected-res-anc expected-res-anc-set)
                           assumption
                         (let* ((cur-res
                                  (multiple-value-bind (hit found-p) (gethash raw-res res-memo)
                                    (if found-p
                                        hit
                                        (setf (gethash raw-res res-memo)
                                              (resolve-disk-resource raw-res)))))
                                (cur-par
                                  (multiple-value-bind (hit found-p) (gethash raw-res par-memo)
                                    (if found-p
                                        hit
                                        (setf (gethash raw-res par-memo)
                                              (resolve-parent-lexical-resource raw-res)))))
                                (cur-sdeps
                                  (multiple-value-bind (hit found-p) (gethash raw-path sdeps-memo)
                                    (if found-p
                                        hit
                                        (setf (gethash raw-path sdeps-memo)
                                              (collect-symlink-traversal-deps raw-path)))))
                                (cur-dev-ino
                                  (multiple-value-bind (hit found-p) (gethash raw-path stamp-memo)
                                    (if found-p
                                        hit
                                        (let ((st (file-stamp raw-path :follow t)))
                                          (setf (gethash raw-path stamp-memo)
                                                (and st (cons (stamp-device st) (stamp-inode st))))))))
                                (cur-anc
                                  (multiple-value-bind (hit found-p) (gethash raw-path anc-memo)
                                    (if found-p
                                        hit
                                        (setf (gethash raw-path anc-memo)
                                              (nearest-existing-ancestor-identity raw-path)))))
                                (cur-anc-set
                                  (multiple-value-bind (hit found-p) (gethash raw-path anc-set-memo)
                                    (if found-p
                                        hit
                                        (setf (gethash raw-path anc-set-memo)
                                              (existing-ancestor-dev-inodes raw-path)))))
                                (cur-res-path (resource-path-string cur-res))
                                (cur-res-anc
                                  (and (stringp cur-res-path)
                                       (multiple-value-bind (hit found-p) (gethash cur-res-path anc-memo)
                                         (if found-p
                                             hit
                                             (setf (gethash cur-res-path anc-memo)
                                                   (nearest-existing-ancestor-identity cur-res-path))))))
                                (cur-res-anc-set
                                  (and (stringp cur-res-path)
                                       (multiple-value-bind (hit found-p) (gethash cur-res-path anc-set-memo)
                                         (if found-p
                                             hit
                                             (setf (gethash cur-res-path anc-set-memo)
                                                   (existing-ancestor-dev-inodes cur-res-path)))))))
                           (unless (and (equal cur-res expected-res)
                                        (equal cur-par expected-par)
                                        (equal cur-sdeps expected-sdeps)
                                        (equal cur-dev-ino expected-dev-ino)
                                        (equal cur-anc expected-anc)
                                        (equal cur-anc-set expected-anc-set)
                                        (equal cur-res-anc expected-res-anc)
                                        (equal cur-res-anc-set expected-res-anc-set))
                             (error 'plan-effect-error
                                    :reason (format nil "Compiled plan filesystem alias/inode changed for ~S; recompile plan"
                                                    raw-path))))))))
                 (or bound registry))
               (or (compiled-plan-registry compiled) registry)))
         (eff-strict-par (or strict-par (compiled-plan-strict-par compiled)))
         (_ (when policy (verify-algebraic-sandbox compiled policy))))
    (declare (ignore _))
    (validate-consistency-mode consistency)
    (when (or allow-suspend (compiled-plan-needs-frame-machine-p compiled))
      (return-from execute-plan
        (execute-plan-with-continuations compiled
                                         :root (compiled-plan-root compiled)
                                         :registry eff-registry
                                         :cache cache
                                         :use-cache use-cache
                                         :executors executors
                                         :strict-par eff-strict-par
                                         :threads threads
                                         :max-bytes max-bytes
                                         :sandbox policy
                                         :allow-suspend allow-suspend
                                         :consistency consistency
                                         :workflow-id workflow-id
                                         :source-sexp eff-source-sexp)))
    (let* ((ctx (make-plan-exec-ctx :max-bytes max-bytes
                                    :root (compiled-plan-root compiled)
                                    :sandbox policy))
           (by-id (make-hash-table :test #'equal))
           (triples (execute-scheduled-waves compiled eff-registry cache executors
                                             use-cache threads by-id ctx eff-strict-par))
           (ordered-ids '())
           (sub-deduped 0))
      (dolist (triple triples)
        (destructuring-bind (id _val status) triple
          (declare (ignore _val))
          (push id ordered-ids)
          (when (eq status :deduped)
            (incf sub-deduped))))
      (dolist (ref (compiled-plan-refs compiled))
        (let* ((id (plan-ref-id ref))
               (target (plan-ref-target-id ref))
               (val (gethash target by-id)))
          (setf (gethash id by-id) val)
          (push id ordered-ids)))
      (let* ((results (loop for id in (nreverse ordered-ids)
                            collect (list :id (copy-seq id)
                                          :value (clone-plan-value (gethash id by-id)))))
             (cstats (compiled-plan-stats compiled))
             (executed (plan-exec-ctx-executed-count ctx))
             (cache-hits (plan-exec-ctx-cache-hit-count ctx))
             (response
               (list :ok t
                     :status :completed
                     :effect-row (copy-list (compiled-plan-effect-row compiled))
                     :staged-patches (mapcar #'clone-plan-value
                                             (nreverse (copy-list (plan-exec-ctx-staged-patches ctx))))
                     :results results
                     :stats (list :original-calls (getf cstats :original-calls 0)
                                  :executed executed
                                  :cache-hits cache-hits
                                  :deduped (+ (getf cstats :deduped 0) sub-deduped)
                                  :merged (+ (getf cstats :merged 0) (plan-exec-ctx-merged-count ctx))
                                  :executed-merged (plan-exec-ctx-executed-merged-count ctx)
                                  :waves (getf cstats :waves 0)))))
        (when (and max-bytes (> (estimate-datum-bytes response max-bytes) max-bytes))
          (error 'plan-budget-error
                 :reason (format nil "Plan response exceeds ~D-byte wire budget" max-bytes)))
        response))))

;;;; Kernel wire jobs (:plan-compile and :plan-run)

(defparameter *wire-builtin-ops* '(:echo :read-file :stat-file :list-dir :search-files)
  "Operators with built-in kernel executors available to wire `:plan-compile'/`:plan-run' jobs.")

(defun verify-wire-plan-executable (compiled &key allow-suspend)
  "Reject unhandled operators or incompatible effect handlers in COMPILED."
  (let ((reg (or (compiled-plan-registry compiled) *builtin-op-registry*)))
    (labels ((check-compiled (cp)
               (dolist (wave (compiled-plan-waves cp))
                 (dolist (item (plan-wave-items wave))
                   (cond
                     ((plan-branch-p item)
                      (when (plan-branch-compiled-then item)
                        (check-compiled (plan-branch-compiled-then item)))
                      (when (plan-branch-compiled-else item)
                        (check-compiled (plan-branch-compiled-else item))))
                     ((plan-fallback-p item)
                      (when (plan-fallback-compiled-primary item)
                        (check-compiled (plan-fallback-compiled-primary item)))
                      (when (plan-fallback-compiled-backup item)
                        (check-compiled (plan-fallback-compiled-backup item))))
                     ((plan-retry-p item)
                      (when (plan-retry-compiled-body item)
                        (check-compiled (plan-retry-compiled-body item))))
                     ((plan-splice-p item)
                      (when (and (not allow-suspend)
                                 (node-may-suspend-p item reg))
                        (error 'plan-effect-error
                               :reason "SPLICE allowing :llm/:human requires :allow-suspend t")))
                     (t
                      (dolist (leaf (item-leaf-calls item))
                        (let* ((op (plan-call-op leaf))
                               (spec (find-op-spec op reg))
                               (eff (and spec (op-spec-effect spec)))
                               (frame (and eff (find eff (plan-call-handlers leaf) :key #'first :test #'eq))))
                          (if frame
                              (destructuring-bind (_h-eff strategy config) frame
                                (declare (ignore _h-eff))
                                (ecase strategy
                                  (:mock
                                   (unless (value-matches-type-p config (op-spec-out-type spec))
                                     (error 'plan-type-error
                                            :op op
                                            :reason (format nil ":mock value ~A does not match output type ~S of ~S"
                                                            (format-diagnostic-value config) (op-spec-out-type spec) op))))
                                  (:stage-patch
                                   (unless (value-matches-type-p t (op-spec-out-type spec))
                                     (error 'plan-type-error
                                            :op op
                                            :reason (format nil ":stage-patch returns boolean, incompatible with ~S of ~S"
                                                            (op-spec-out-type spec) op))))
                                  (:overlay
                                   (unless (member op '(:read-file :stat-file) :test #'eq)
                                     (error 'plan-effect-error
                                            :reason (format nil ":overlay handler does not support ~S" op))))))
                              (cond
                                ((member op *wire-builtin-ops* :test #'eq) nil)
                                ((and spec (op-suspendable-p spec) allow-suspend) nil)
                                ((and spec (op-suspendable-p spec))
                                 (error 'plan-effect-error
                                        :reason (format nil "Suspendable operator ~S requires :allow-suspend t (negotiated via :plan-continuations-v1)"
                                                        op)))
                                (t
                                 (error 'plan-effect-error
                                        :reason (format nil "Operator ~S is not executable by wire plan jobs without a handler"
                                                        op)))))))))))))
      (check-compiled compiled))))

(defun validate-wire-root (root supplied-p)
  "Validate optional wire `:root'; return normalized root string or signal `plan-validation-error'."
  (if (not supplied-p)
      "."
      (if (and (stringp root) (plusp (length root)))
          root
          (error 'plan-validation-error
                 :reason (format nil "Invalid :root ~A; expected non-empty string"
                                 (format-diagnostic-value root))))))

(define-job (plan-compile :class :io) (input)
  "Type-check, effect-check, canonicalize, deduplicate, fuse, and wave-schedule `:plan'.
Requires `*experimental-plan*' (`--experimental-plan' or `LISPM_KERNEL_EXPERIMENTAL_PLAN=1')."
  (unless *experimental-plan*
    (job-error "Experimental plan IR is disabled (pass --experimental-plan or set LISPM_KERNEL_EXPERIMENTAL_PLAN=1)"))
  (destructuring-bind (&key plan (root "." root-supplied-p) strict-par sandbox allow-suspend) input
    (handler-case
        (let* ((eff-root (validate-wire-root root root-supplied-p))
               (policy (parse-algebraic-sandbox sandbox eff-root))
               (compiled (compile-plan (apply-algebraic-sandbox-wrapper plan policy)
                                       :root eff-root
                                       :strict-par (and strict-par t)))
               (_ (verify-wire-plan-executable compiled :allow-suspend (and allow-suspend t)))
               (_sb (when policy (verify-algebraic-sandbox compiled policy)))
               (payload (compiled-plan-to-sexp compiled :max-bytes *plan-max-wire-bytes*)))
          (declare (ignore _ _sb))
          (when (> (estimate-datum-bytes payload *plan-max-wire-bytes*) *plan-max-wire-bytes*)
            (error 'plan-budget-error
                   :reason (format nil "Compiled plan response exceeds ~D-byte wire budget"
                                   *plan-max-wire-bytes*)))
          payload)
      (plan-error (condition)
        (job-error "~A" condition)))))

(define-job (plan-run :class :io) (input)
  "Compile and execute `:plan' in parallel on kernel worker pools with effect handlers.
Requires `*experimental-plan*' (`--experimental-plan' or `LISPM_KERNEL_EXPERIMENTAL_PLAN=1')."
  (unless *experimental-plan*
    (job-error "Experimental plan IR is disabled (pass --experimental-plan or set LISPM_KERNEL_EXPERIMENTAL_PLAN=1)"))
  (destructuring-bind (&key plan (root "." root-supplied-p) (use-cache t) strict-par (threads 4)
                            sandbox allow-suspend (consistency :snapshot) workflow-id)
      input
    (check-type threads (integer 1 32))
    (handler-case
        (let* ((eff-root (validate-wire-root root root-supplied-p))
               (policy (parse-algebraic-sandbox sandbox eff-root))
               (compiled (compile-plan (apply-algebraic-sandbox-wrapper plan policy)
                                       :root eff-root
                                       :strict-par (and strict-par t)))
               (_ (verify-wire-plan-executable compiled :allow-suspend (and allow-suspend t)))
               (payload (execute-plan compiled
                                      :root eff-root
                                      :use-cache (and use-cache t)
                                      :strict-par (and strict-par t)
                                      :threads threads
                                      :max-bytes *plan-max-wire-bytes*
                                      :sandbox policy
                                      :allow-suspend (and allow-suspend t)
                                      :consistency consistency
                                      :workflow-id workflow-id
                                      :source-sexp plan)))
          (declare (ignore _))
          (when (> (estimate-datum-bytes payload *plan-max-wire-bytes*) *plan-max-wire-bytes*)
            (error 'plan-budget-error
                   :reason (format nil "Plan response exceeds ~D-byte wire budget"
                                   *plan-max-wire-bytes*)))
          payload)
      (plan-error (condition)
        (job-error "~A" condition)))))
