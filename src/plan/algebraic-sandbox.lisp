;;;; algebraic-sandbox.lisp --- Algebraic Sandbox: capability & path isolation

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

;;; Commentary:
;;;
;;; First-class Algebraic Sandbox policy for `lispm-kernel/plan':
;;;   - `:allow-effects'  static capability ceiling against the compiled effect row
;;;   - `:allowed-roots'  symlink-aware directory containment for all FS ops
;;;   - `:deny-paths'     symlink-aware denylist checked at compile & runtime
;;;   - `:stage-writes'   auto-wraps `:write-fs' in `:stage-patch' (zero disk writes)
;;;   - `:world-policy'   `:route' (default), `:deny', or `:allow' for `:world' ops
;;;
;;; Violations signal `algebraic-sandbox-error' (a non-recoverable subclass of
;;; `plan-effect-error') before execution and again at runtime for TOCTOU
;;; and dynamic-argument safety.

(in-package #:lispm-kernel/plan)

;;;; Condition & Policy Struct

(define-condition algebraic-sandbox-error (plan-effect-error)
  ()
  (:report (lambda (c stream)
             (format stream "Algebraic sandbox error: ~A" (plan-error-reason c))))
  (:documentation "Signaled when an execution violates its algebraic sandbox policy."))

(defstruct (algebraic-sandbox-policy
            (:constructor %make-algebraic-sandbox-policy
                          (&key allowed-roots deny-paths allow-effects allow-effects-p
                                allowed-ops allowed-ops-p disallow-handlers
                                stage-writes (world-policy :route) world-router))
            (:copier nil))
  "Immutable normalized Algebraic Sandbox policy for compilation and execution."
  (allowed-roots nil :type list :read-only t)
  (deny-paths nil :type list :read-only t)
  (allow-effects nil :type list :read-only t)
  (allow-effects-p nil :type boolean :read-only t)
  (allowed-ops nil :type list :read-only t)
  (allowed-ops-p nil :type boolean :read-only t)
  (disallow-handlers nil :type boolean :read-only t)
  (stage-writes nil :type boolean :read-only t)
  (world-policy :route :type keyword :read-only t)
  (world-router nil :type (or null function) :read-only t))

(defun sandbox-proper-list-p (obj)
  "Return T when OBJ is a finite proper list (non-circular, NIL-terminated)."
  (loop for slow = obj then (cdr slow)
        for fast = obj then (cddr fast)
        do (cond
             ((null fast) (return t))
             ((not (consp fast)) (return nil))
             ((null (cdr fast)) (return t))
             ((not (consp (cdr fast))) (return nil))
             ((eq slow (cddr fast)) (return nil)))))

;;;; Symlink-aware POSIX Component-Order Path Resolution

(defun strip-trailing-slashes (path)
  "Remove redundant trailing slashes from PATH while preserving \"/\"."
  (let ((end (length path)))
    (loop while (and (> end 1) (char= (char path (1- end)) #\/))
          do (decf end))
    (if (= end (length path)) path (subseq path 0 end))))

(defun split-slash-segments (path)
  "Split PATH on `/' into a list of non-empty segment strings."
  (let ((segments '())
        (len (length path))
        (start 0))
    (loop while (< start len)
          do (let ((pos (position #\/ path :start start)))
               (cond
                 ((null pos)
                  (when (< start len)
                    (push (subseq path start) segments))
                  (setf start len))
                 (t
                  (when (< start pos)
                    (push (subseq path start pos) segments))
                  (setf start (1+ pos))))))
    (nreverse segments)))

(defun try-native-realpath (path)
  "Return symlink-resolved native namestring for existing PATH, `:dangling' for
a dangling symlink, or NIL when PATH does not exist."
  (when (and (lispm-kernel/files:symlink-path-p path)
             (null (lispm-kernel/files:file-stamp path :follow t)))
    (return-from try-native-realpath :dangling))
  (handler-case
      (let* ((pn (sb-ext:parse-native-namestring path))
             (real (and pn (probe-file pn))))
        (when real
          (strip-trailing-slashes (sb-ext:native-namestring real))))
    ((or file-error sb-posix:syscall-error sb-int:character-encoding-error) () nil)))

(defun parent-segment-path (cur)
  "Return parent directory of normalized absolute path CUR."
  (lispm-kernel/files:parent-directory-path cur))

(defun resolve-sandbox-path (path &optional root (expand-home t))
  "Resolve PATH in POSIX traversal order (symlinks before `..') using native namestrings.
When PATH is relative, anchor against ROOT if non-nil, else against current working directory.
When EXPAND-HOME is non-nil, expand leading `~' before anchoring.
Signals `algebraic-sandbox-error' on dangling symlinks."
  (checkpoint)
  (let* ((expanded (if expand-home
                       (normalize-plan-path nil path :collapse-dotdot nil :expand-home t)
                       path))
         (anchored
           (if (lispm-kernel/files:absolute-path-p expanded)
               (lispm-kernel/files:normalize-path-separators expanded)
               (let ((base (if (and (stringp root) (plusp (length root)))
                               (resolve-sandbox-path root nil expand-home)
                               (or (ignore-errors (lispm-kernel/files:normalize-path-separators
                                                   (sb-posix:getcwd)))
                                   "/"))))
                 (lispm-kernel/files:join-path base expanded)))))
    (multiple-value-bind (root-prefix tail)
        (lispm-kernel/files:split-path-root anchored)
      (let ((cur (if (plusp (length root-prefix)) root-prefix "/"))
            (existing-prefix-p t))
        (dolist (seg (split-slash-segments tail))
      (checkpoint)
      (cond
        ((string= seg "."))
        ((string= seg "..")
         (setf cur (parent-segment-path cur))
         (let ((real (try-native-realpath cur)))
           (cond
             ((eq real :dangling)
              (error 'algebraic-sandbox-error
                     :reason (format nil "Path ~S traverses a dangling symlink at ~S" path cur)))
             (real
              (setf cur real existing-prefix-p t))
             (t
              (setf existing-prefix-p nil)))))
        (t
         (let ((cand (lispm-kernel/files:join-path cur seg)))
           (if existing-prefix-p
               (let ((real (try-native-realpath cand)))
                 (cond
                   ((eq real :dangling)
                    (error 'algebraic-sandbox-error
                           :reason (format nil "Path ~S traverses a dangling symlink at ~S" path cand)))
                   (real
                    (setf cur real))
                   (t
                    (setf cur cand existing-prefix-p nil))))
               (setf cur cand))))))
        (lispm-kernel/files:trim-trailing-separator cur)))))

(defun path-within-prefix-p (path prefix)
  "Return T when canonical PATH equals PREFIX or lies strictly under directory PREFIX."
  (let ((plen (length prefix))
        (len (length path)))
    (cond
      ((string= prefix "/") (and (> len 0) (char= (char path 0) #\/)))
      ((= len plen) (string= path prefix))
      ((> len plen)
       (and (string= path prefix :end1 plen)
            (char= (char path plen) #\/)))
      (t nil))))

;;;; Policy Parsing & Surface Wrapping

(defun validate-sandbox-path-list (field value base-root)
  "Validate FIELD as a proper list of non-empty path strings and resolve each against BASE-ROOT."
  (unless (and (listp value) (sandbox-proper-list-p value))
    (error 'plan-validation-error
           :reason (format nil "Sandbox ~S must be a proper list of path strings, got ~A"
                           field (format-diagnostic-value value))))
  (mapcar (lambda (entry)
            (checkpoint)
            (unless (and (stringp entry) (plusp (length entry)))
              (error 'plan-validation-error
                     :reason (format nil "Sandbox ~S entry must be a non-empty string, got ~A"
                                     field (format-diagnostic-value entry))))
            (resolve-sandbox-path entry base-root t))
          value))

(defun validate-sandbox-effects (value)
  "Validate `:allow-effects' as a proper list of `effect-kind' keywords."
  (unless (and (listp value) (sandbox-proper-list-p value))
    (error 'plan-validation-error
           :reason (format nil "Sandbox :allow-effects must be a proper list of effect keywords, got ~A"
                           (format-diagnostic-value value))))
  (dolist (eff value)
    (unless (typep eff 'effect-kind)
      (error 'plan-validation-error
             :reason (format nil "Unknown sandbox effect keyword ~A"
                             (format-diagnostic-value eff)))))
  (copy-list value))

(defun validate-world-policy (value)
  "Validate `:world-policy' as one of `:route', `:deny', or `:allow'."
  (unless (member value '(:route :deny :allow) :test #'eq)
    (error 'plan-validation-error
           :reason (format nil "Sandbox :world-policy must be :route, :deny, or :allow, got ~A"
                           (format-diagnostic-value value))))
  value)

(defun validate-sandbox-ops (ops)
  "Validate and canonicalize sandbox `:allowed-ops' keyword list."
  (unless (sandbox-proper-list-p ops)
    (error 'plan-validation-error
           :reason (format nil "Sandbox :allowed-ops must be a proper list of keywords, got ~A"
                           (format-diagnostic-value ops))))
  (let ((unique '()))
    (dolist (op ops)
      (unless (keywordp op)
        (error 'plan-validation-error
               :reason (format nil "Sandbox :allowed-ops entry must be a keyword, got ~A"
                               (format-diagnostic-value op))))
      (pushnew op unique :test #'eq))
    (sort unique #'string< :key #'symbol-name)))

(defun make-algebraic-sandbox (&key (root ".") preset
                                    (allowed-roots nil allowed-roots-p)
                                    deny-paths
                                    (allow-effects nil allow-effects-p)
                                    (allowed-ops nil allowed-ops-p)
                                    (disallow-handlers nil disallow-handlers-p)
                                    (stage-writes nil stage-writes-p)
                                    (world-policy :route world-policy-p)
                                    world-router)
  "Construct an immutable normalized `algebraic-sandbox-policy' relative to ROOT.
Optional PRESET is one of `:read-only', `:staged', or `:workspace':
  `:read-only'  - `:allow-effects' (:read-fs), `:allowed-roots' (ROOT), `:world-policy' :deny
  `:staged'     - `:allow-effects' (:read-fs), `:stage-writes' T, `:allowed-roots' (ROOT), `:world-policy' :deny
  `:workspace'  - `:allow-effects' (:read-fs :write-fs :world), `:allowed-roots' (ROOT), `:world-policy' :route
Explicit keyword arguments override preset defaults.  When `:world-policy' is
`:route' (the default), `:world' calls are routed through WORLD-ROUTER (e.g.
an OS sandbox such as `lispm-sandbox'), failing closed with `algebraic-sandbox-error'
if no router is registered."
  (declare (ignore disallow-handlers-p))
  (when (and allowed-roots-p (null allowed-roots))
    (error 'plan-validation-error
           :reason "Sandbox :allowed-roots must not be empty when specified"))
  (let* ((base-root (resolve-sandbox-path (or root ".") nil))
         (eff-roots allowed-roots)
         (eff-denies deny-paths)
         (eff-effects allow-effects)
         (eff-effects-p allow-effects-p)
         (eff-stage stage-writes)
         (eff-world (if world-policy-p (validate-world-policy world-policy) :route)))
    (when preset
      (case preset
        (:read-only
         (unless allowed-roots-p (setf eff-roots (list base-root)))
         (unless eff-effects-p (setf eff-effects '(:read-fs) eff-effects-p t))
         (unless world-policy-p (setf eff-world :deny)))
        (:staged
         (unless allowed-roots-p (setf eff-roots (list base-root)))
         (unless eff-effects-p (setf eff-effects '(:read-fs) eff-effects-p t))
         (unless stage-writes-p (setf eff-stage t))
         (unless world-policy-p (setf eff-world :deny)))
        (:workspace
         (unless allowed-roots-p (setf eff-roots (list base-root)))
         (unless eff-effects-p (setf eff-effects '(:read-fs :write-fs :world) eff-effects-p t))
         (unless world-policy-p (setf eff-world :route)))
        (:interactive
         (unless allowed-roots-p (setf eff-roots (list base-root)))
         (unless eff-effects-p (setf eff-effects '(:read-fs :llm :human) eff-effects-p t))
         (unless stage-writes-p (setf eff-stage t))
         (unless world-policy-p (setf eff-world :deny)))
        (otherwise
         (error 'plan-validation-error
                :reason (format nil "Unknown sandbox :preset ~A (expected :read-only, :staged, :workspace, or :interactive)"
                                (format-diagnostic-value preset))))))
    (when (and world-router (not (functionp world-router)))
      (error 'plan-validation-error
             :reason "Sandbox :world-router must be a function or NIL"))
    (when (and eff-stage disallow-handlers)
      (error 'plan-validation-error
             :reason "Sandbox :stage-writes t cannot be combined with :disallow-handlers t"))
    (let ((roots (when eff-roots
                   (validate-sandbox-path-list :allowed-roots eff-roots base-root)))
          (denies (when eff-denies
                    (validate-sandbox-path-list :deny-paths eff-denies base-root)))
          (effs (when eff-effects-p
                  (validate-sandbox-effects eff-effects)))
          (ops (when allowed-ops-p
                 (validate-sandbox-ops allowed-ops))))
      (%make-algebraic-sandbox-policy :allowed-roots roots
                                      :deny-paths denies
                                      :allow-effects effs
                                      :allow-effects-p (and eff-effects-p t)
                                      :allowed-ops ops
                                      :allowed-ops-p (and allowed-ops-p t)
                                      :disallow-handlers (and disallow-handlers t)
                                      :stage-writes (and eff-stage t)
                                      :world-policy eff-world
                                      :world-router world-router))))

(defun parse-algebraic-sandbox (spec &optional (root "."))
  "Parse wire plist SPEC, preset keyword, or existing `algebraic-sandbox-policy', or NIL."
  (cond
    ((null spec) nil)
    ((algebraic-sandbox-policy-p spec) spec)
    ((keywordp spec)
     (make-algebraic-sandbox :root root :preset spec))
    (t
     (unless (valid-plist-p spec)
       (error 'plan-validation-error
              :reason (format nil "Invalid :sandbox specification: ~A"
                              (format-diagnostic-value spec))))
     (let ((preset nil)
           (allowed-roots nil)
           (allowed-roots-p nil)
           (deny-paths nil)
           (allow-effects nil)
           (allow-effects-p nil)
           (allowed-ops nil)
           (allowed-ops-p nil)
           (disallow-handlers nil)
           (disallow-handlers-p nil)
           (stage-writes nil)
           (stage-writes-p nil)
           (world-policy :route)
           (world-policy-p nil)
           (seen '()))
       (loop for (k v) on spec by #'cddr do
         (when (member k seen :test #'eq)
           (error 'plan-validation-error
                  :reason (format nil "Duplicate :sandbox option ~S" k)))
         (push k seen)
         (case k
           (:preset (setf preset v))
           (:allowed-roots (setf allowed-roots v allowed-roots-p t))
           (:deny-paths (setf deny-paths v))
           (:allow-effects (setf allow-effects v allow-effects-p t))
           (:allowed-ops (setf allowed-ops v allowed-ops-p t))
           (:disallow-handlers (setf disallow-handlers (and v t) disallow-handlers-p t))
           (:stage-writes (setf stage-writes (and v t) stage-writes-p t))
           (:world-policy (setf world-policy v world-policy-p t))
           (otherwise
            (error 'plan-validation-error
                   :reason (format nil "Unknown :sandbox option ~S" k)))))
       (when (and allowed-roots-p (null allowed-roots))
         (error 'plan-validation-error
                :reason "Sandbox :allowed-roots must not be empty when specified"))
       (apply #'make-algebraic-sandbox
              :root root
              (append (when preset (list :preset preset))
                      (when allowed-roots-p (list :allowed-roots allowed-roots))
                      (when deny-paths (list :deny-paths deny-paths))
                      (when allow-effects-p (list :allow-effects allow-effects))
                      (when allowed-ops-p (list :allowed-ops allowed-ops))
                      (when disallow-handlers-p (list :disallow-handlers disallow-handlers))
                      (when stage-writes-p (list :stage-writes stage-writes))
                      (when world-policy-p (list :world-policy world-policy))))))))

(defun apply-algebraic-sandbox-wrapper (plan policy)
  "When POLICY sets `:stage-writes', wrap surface PLAN in `(handle (:write-fs :stage-patch) PLAN)'."
  (if (and policy (algebraic-sandbox-policy-stage-writes policy))
      (list 'handle '(:write-fs :stage-patch) plan)
      plan))

;;;; Path Checking & Compile-time Verification

(defun algebraic-sandbox-path-constrained-p (policy)
  "Return T when POLICY enforces any `:allowed-roots' or `:deny-paths' constraint."
  (and policy
       (or (algebraic-sandbox-policy-allowed-roots policy)
           (algebraic-sandbox-policy-deny-paths policy))
       t))

(defun algebraic-sandbox-path-allowed-p (path policy &optional root (expand-home nil))
  "Return T when PATH satisfies POLICY's `:allowed-roots' and `:deny-paths'."
  (if (not (algebraic-sandbox-path-constrained-p policy))
      t
      (handler-case
          (let* ((resolved (resolve-sandbox-path path root expand-home))
                 (roots (algebraic-sandbox-policy-allowed-roots policy))
                 (denies (algebraic-sandbox-policy-deny-paths policy)))
            (and (or (null roots)
                     (some (lambda (r) (path-within-prefix-p resolved r)) roots))
                 (not (some (lambda (d) (path-within-prefix-p resolved d)) denies))))
        (algebraic-sandbox-error () nil))))

(defun check-algebraic-sandbox-path (path policy &optional root op (expand-home nil))
  "Validate PATH against POLICY, signaling `algebraic-sandbox-error' on denial.
Returns the symlink-resolved canonical path string."
  (if (not (algebraic-sandbox-path-constrained-p policy))
      path
      (let* ((resolved (resolve-sandbox-path path root expand-home))
             (roots (algebraic-sandbox-policy-allowed-roots policy))
             (denies (algebraic-sandbox-policy-deny-paths policy)))
        (when (and roots (not (some (lambda (r) (path-within-prefix-p resolved r)) roots)))
          (error 'algebraic-sandbox-error
                 :reason (format nil "Path ~S~@[ in ~S~] escapes sandbox :allowed-roots ~S"
                                 resolved op roots)))
        (when (some (lambda (d) (path-within-prefix-p resolved d)) denies)
          (error 'algebraic-sandbox-error
                 :reason (format nil "Path ~S~@[ in ~S~] is denied by sandbox :deny-paths"
                                 resolved op)))
        resolved)))

(defun args-contain-ref-p (value)
  "Return T when VALUE recursively contains any `plan-arg-ref'."
  (cond
    ((plan-arg-ref-p value) t)
    ((consp value)
     (or (args-contain-ref-p (car value))
         (args-contain-ref-p (cdr value))))
    (t nil)))

(defun check-algebraic-sandbox-call-paths (call spec policy &optional plan-root runtime-p)
  "Validate all filesystem paths/resources declared on CALL against POLICY.
Checks both `:path' and `plan-call-resource' (for custom `resource-fn' operators),
and fails closed under path-restricted policies when no resource can be determined."
  (when (and (algebraic-sandbox-path-constrained-p policy) spec)
    (let* ((op (plan-call-op call))
           (eff (op-spec-effect spec))
           (frame (find eff (plan-call-handlers call) :key #'first :test #'eq))
           (mocked-p (and frame (eq (second frame) :mock))))
      (when (and (member eff '(:read-fs :write-fs) :test #'eq)
                 (not mocked-p))
        (let* ((args (plan-call-args call))
               (raw-path (getf args :path))
               (res-path (resource-path-string (plan-call-resource call)))
               (paths '()))
          (cond
            ((stringp raw-path) (push raw-path paths))
            ((and (null raw-path) (eq op :search-files) (stringp plan-root))
             (push plan-root paths)))
          (when (and (stringp res-path) (not (member res-path paths :test #'string=)))
            (push res-path paths))
          (dolist (p paths)
            (check-algebraic-sandbox-path p policy nil op nil))
          (when (and (null paths)
                     (or runtime-p
                         (not (or (plan-arg-ref-p raw-path)
                                  (and (op-spec-resource-fn spec)
                                       (args-contain-ref-p args))))))
            (error 'algebraic-sandbox-error
                   :reason (format nil "Filesystem operator ~S has no verifiable path or resource under path-restricted sandbox"
                                   op))))))))

(defun derive-child-sandbox (parent-policy splice-allowed-effects &key root)
  "Derive a monotonically attenuated child `algebraic-sandbox-policy' for `plan-splice'.
Enforces Requested(child) <= Declared(splice) and AuthorizedBehavior(child) <= AuthorizedBehavior(parent)."
  (declare (ignore root))
  (let* ((declared (canonical-effect-row (validate-sandbox-effects splice-allowed-effects)))
         (parent-eff-p (and parent-policy (algebraic-sandbox-policy-allow-effects-p parent-policy)))
         (parent-effs (and parent-policy (algebraic-sandbox-policy-allow-effects parent-policy)))
         (parent-stage (and parent-policy (algebraic-sandbox-policy-stage-writes parent-policy)))
         (parent-world (if parent-policy (algebraic-sandbox-policy-world-policy parent-policy) :deny))
         (parent-router (and parent-policy (algebraic-sandbox-policy-world-router parent-policy)))
         ;; If parent mandates :stage-writes, :write-fs is discharged by staging, so keep :write-fs
         ;; only as a staged request (child inherits :stage-writes t, never direct disk writes).
         (effective-effs
           (if parent-eff-p
               (remove-if-not (lambda (e)
                                (or (member e parent-effs :test #'eq)
                                    (and parent-stage (eq e :write-fs))))
                              declared)
               declared))
         (final-allow (if parent-stage
                          (remove :write-fs effective-effs :test #'eq)
                          effective-effs))
         (world-allowed-p (and (member :world declared :test #'eq)
                               (not (eq parent-world :deny))))
         (child-world (if world-allowed-p parent-world :deny)))
    (%make-algebraic-sandbox-policy
     :allowed-roots (and parent-policy (copy-list (algebraic-sandbox-policy-allowed-roots parent-policy)))
     :deny-paths (and parent-policy (copy-list (algebraic-sandbox-policy-deny-paths parent-policy)))
     :allow-effects (canonical-effect-row final-allow)
     :allow-effects-p t
     :allowed-ops (and parent-policy (copy-list (algebraic-sandbox-policy-allowed-ops parent-policy)))
     :allowed-ops-p (and parent-policy (algebraic-sandbox-policy-allowed-ops-p parent-policy) t)
     :disallow-handlers (and parent-policy (algebraic-sandbox-policy-disallow-handlers parent-policy) t)
     :stage-writes (and parent-stage t)
     :world-policy child-world
     :world-router (when (eq child-world :route) parent-router))))

(defun narrow-sandbox-policy (saved-policy requested-policy)
  "Monotonically compose SAVED-POLICY and REQUESTED-POLICY; never widens authority."
  (cond
    ((null requested-policy) saved-policy)
    ((null saved-policy) requested-policy)
    (t
     (let* ((s-roots (algebraic-sandbox-policy-allowed-roots saved-policy))
            (r-roots (algebraic-sandbox-policy-allowed-roots requested-policy))
            (eff-roots
              (cond
                ((null s-roots) (copy-list r-roots))
                ((null r-roots) (copy-list s-roots))
                (t
                 (let ((narrowed (remove-if-not
                                  (lambda (rr)
                                    (some (lambda (sr) (path-within-prefix-p rr sr)) s-roots))
                                  r-roots)))
                   (unless narrowed
                     (error 'algebraic-sandbox-error
                            :reason "Requested resume sandbox :allowed-roots does not lie within saved sandbox roots"))
                   narrowed))))
            (eff-denies (union (copy-list (algebraic-sandbox-policy-deny-paths saved-policy))
                               (copy-list (algebraic-sandbox-policy-deny-paths requested-policy))
                               :test #'string=))
            (s-eff-p (algebraic-sandbox-policy-allow-effects-p saved-policy))
            (r-eff-p (algebraic-sandbox-policy-allow-effects-p requested-policy))
            (s-effs (algebraic-sandbox-policy-allow-effects saved-policy))
            (r-effs (algebraic-sandbox-policy-allow-effects requested-policy))
            (eff-allow-p (or s-eff-p r-eff-p))
            (eff-allow (cond
                         ((and s-eff-p r-eff-p)
                          (canonical-effect-row (intersection s-effs r-effs :test #'eq)))
                         (s-eff-p (copy-list s-effs))
                         (r-eff-p (copy-list r-effs))
                         (t nil)))
            (s-ops-p (algebraic-sandbox-policy-allowed-ops-p saved-policy))
            (r-ops-p (algebraic-sandbox-policy-allowed-ops-p requested-policy))
            (s-ops (algebraic-sandbox-policy-allowed-ops saved-policy))
            (r-ops (algebraic-sandbox-policy-allowed-ops requested-policy))
            (eff-ops-p (or s-ops-p r-ops-p))
            (eff-ops (cond
                       ((and s-ops-p r-ops-p)
                        (validate-sandbox-ops (intersection s-ops r-ops :test #'eq)))
                       (s-ops-p (copy-list s-ops))
                       (r-ops-p (copy-list r-ops))
                       (t nil)))
            (eff-disallow-handlers (or (algebraic-sandbox-policy-disallow-handlers saved-policy)
                                       (algebraic-sandbox-policy-disallow-handlers requested-policy)))
            (eff-stage (or (algebraic-sandbox-policy-stage-writes saved-policy)
                           (algebraic-sandbox-policy-stage-writes requested-policy)))
            (_chk (when (and eff-stage eff-disallow-handlers)
                    (error 'algebraic-sandbox-error
                           :reason "Narrowed sandbox cannot combine :stage-writes t with :disallow-handlers t")))
            (sw (algebraic-sandbox-policy-world-policy saved-policy))
            (rw (algebraic-sandbox-policy-world-policy requested-policy))
            (eff-world (cond
                         ((or (eq sw :deny) (eq rw :deny)) :deny)
                         ((or (eq sw :route) (eq rw :route)) :route)
                         (t :allow)))
            (eff-router (when (eq eff-world :route)
                          (or (algebraic-sandbox-policy-world-router saved-policy)
                              (algebraic-sandbox-policy-world-router requested-policy)))))
       (declare (ignore _chk))
       (%make-algebraic-sandbox-policy
        :allowed-roots eff-roots
        :deny-paths eff-denies
        :allow-effects (if eff-stage (remove :write-fs eff-allow :test #'eq) eff-allow)
        :allow-effects-p eff-allow-p
        :allowed-ops eff-ops
        :allowed-ops-p eff-ops-p
        :disallow-handlers (and eff-disallow-handlers t)
        :stage-writes (and eff-stage t)
        :world-policy eff-world
        :world-router eff-router)))))

(defun verify-algebraic-sandbox (compiled policy)
  "Statically verify COMPILED plan against POLICY's effect ceiling, staging, and filesystem bounds."
  (when policy
    (let ((reg (or (compiled-plan-registry compiled) *builtin-op-registry*))
          (plan-root (compiled-plan-root compiled)))
      (when (algebraic-sandbox-policy-allow-effects-p policy)
        (let* ((row (compiled-plan-effect-row compiled))
               (allowed (algebraic-sandbox-policy-allow-effects policy))
               (excess (remove-if (lambda (e) (member e allowed :test #'eq)) row)))
          (when excess
            (error 'algebraic-sandbox-error
                   :reason (format nil "Plan effects ~S exceed sandbox :allow-effects ~S"
                                   excess allowed)))))
      (when (and (algebraic-sandbox-policy-stage-writes policy)
                 (member :write-fs (compiled-plan-effect-row compiled) :test #'eq))
        (error 'algebraic-sandbox-error
               :reason "Precompiled plan contains unhandled :write-fs under sandbox :stage-writes t; recompile with sandbox or wrap in :stage-patch"))
      (when (member :world (compiled-plan-effect-row compiled) :test #'eq)
        (case (algebraic-sandbox-policy-world-policy policy)
          (:deny
           (error 'algebraic-sandbox-error
                  :reason "Plan uses :world effect which is denied by sandbox :world-policy :deny"))
          (:route
           (unless (algebraic-sandbox-policy-world-router policy)
             (error 'algebraic-sandbox-error
                    :reason "Plan uses :world effect under :world-policy :route without a registered :world-router (fail-closed)")))))
      (labels ((check-compiled (cp)
                 (dolist (wave (compiled-plan-waves cp))
                   (dolist (item (plan-wave-items wave))
                     (cond
                       ((plan-retry-p item)
                        (when (plan-retry-compiled-body item)
                          (check-compiled (plan-retry-compiled-body item))))
                       ((plan-fallback-p item)
                        (when (plan-fallback-compiled-primary item)
                          (check-compiled (plan-fallback-compiled-primary item)))
                        (when (plan-fallback-compiled-backup item)
                          (check-compiled (plan-fallback-compiled-backup item))))
                       ((plan-branch-p item)
                        (when (plan-branch-compiled-then item)
                          (check-compiled (plan-branch-compiled-then item)))
                        (when (plan-branch-compiled-else item)
                          (check-compiled (plan-branch-compiled-else item))))
                       ((plan-splice-p item)
                        (when (algebraic-sandbox-policy-disallow-handlers policy)
                          (error 'algebraic-sandbox-error
                                 :reason "SPLICE is prohibited under sandbox :disallow-handlers t"))
                        (let* ((eff-row (infer-effect-row item :registry reg))
                               (allowed (algebraic-sandbox-policy-allow-effects policy)))
                          (when (algebraic-sandbox-policy-allow-effects-p policy)
                            (let ((excess (remove-if (lambda (e) (member e allowed :test #'eq)) eff-row)))
                              (when excess
                                (error 'algebraic-sandbox-error
                                       :reason (format nil "SPLICE effects ~S exceed sandbox :allow-effects ~S"
                                                       excess allowed)))))
                          (when (and (algebraic-sandbox-policy-stage-writes policy)
                                     (member :write-fs eff-row :test #'eq))
                            (error 'algebraic-sandbox-error
                                   :reason "SPLICE declares unhandled :write-fs under sandbox :stage-writes t"))
                          (when (and (member :world eff-row :test #'eq)
                                     (eq (algebraic-sandbox-policy-world-policy policy) :deny))
                            (error 'algebraic-sandbox-error
                                   :reason "SPLICE declares :world under sandbox :world-policy :deny"))))
                       (t
                        (dolist (leaf (item-leaf-calls item))
                          (checkpoint)
                          (let* ((op (plan-call-op leaf))
                                 (spec (find-op-spec op reg))
                                 (eff (and spec (op-spec-effect spec)))
                                 (handlers (plan-call-handlers leaf))
                                 (frame (and eff (find eff handlers
                                                       :key #'first :test #'eq))))
                            (when (and (algebraic-sandbox-policy-disallow-handlers policy)
                                       handlers)
                              (error 'algebraic-sandbox-error
                                     :reason (format nil "Effect handlers on ~S are prohibited under sandbox :disallow-handlers t"
                                                     op)))
                            (when (and (algebraic-sandbox-policy-allowed-ops-p policy)
                                       (not (member op (algebraic-sandbox-policy-allowed-ops policy) :test #'eq)))
                              (error 'algebraic-sandbox-error
                                     :reason (format nil "Operator ~S is not in sandbox :allowed-ops ~S"
                                                     op (algebraic-sandbox-policy-allowed-ops policy))))
                            (when (and (algebraic-sandbox-policy-stage-writes policy)
                                       (eq eff :write-fs)
                                       (not (and frame (member (second frame) '(:stage-patch :mock) :test #'eq))))
                              (error 'algebraic-sandbox-error
                                     :reason (format nil "Write operator ~S is not staged under sandbox :stage-writes t" op)))
                            (check-algebraic-sandbox-call-paths leaf spec policy plan-root nil)))))))))
        (check-compiled compiled))))
  compiled)
