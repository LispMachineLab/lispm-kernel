;;;; plan-continuation-test.lisp --- Tests for Selective branching, suspend/resume, linearity, and splice

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:lispm-kernel/test)

(deftest plan-selective-branch-static-and-runtime ()
  (with-directory (dir)
    (let ((existing (path dir "hello.txt"))
          (outside "/etc/passwd"))
      (with-open-file (out existing :direction :output :if-exists :supersede)
        (write-string "world" out))
      ;; 1. Static effect-row over-approximation: pure then + write-fs else -> :write-fs
      (let ((compiled (lispm-kernel/plan:compile-plan
                       `(:seq
                         (:call :echo :id "flag" :value t)
                         (:branch (:id "b1" :test (:truthy (:ref "flag")))
                                  (:returning (:ref "t1") (:call :echo :id "t1" :value "ok"))
                                  (:returning (:ref "e1") (:perform :write-file :id "e1"
                                                                    :path ,existing
                                                                    :content "nope"))))
                       :root dir)))
        (is (member :write-fs (lispm-kernel/plan:compiled-plan-effect-row compiled) :test #'eq)))
      ;; 2. Sandbox rejects unreachable arm escaping :allowed-roots
      (signals lispm-kernel/plan:algebraic-sandbox-error
        (lispm-kernel/plan:execute-plan
         `(:seq
           (:call :echo :id "flag" :value t)
           (:branch (:id "b1" :test (:truthy (:ref "flag")))
                    (:returning (:ref "t1") (:call :echo :id "t1" :value "safe"))
                    (:returning (:ref "e1") (:perform :read-file :id "e1" :path ,outside))))
         :root dir
         :sandbox :read-only))
      ;; 3. Arm-local ID leakage rejected at compile time
      (signals lispm-kernel/plan:plan-type-error
        (lispm-kernel/plan:compile-plan
         '(:seq
           (:call :echo :id "flag" :value t)
           (:branch (:id "b1" :test (:truthy (:ref "flag")))
                    (:returning (:ref "inner-t") (:call :echo :id "inner-t" :value 1))
                    (:returning (:ref "inner-e") (:call :echo :id "inner-e" :value 2)))
           (:call :echo :id "leak" :value (:ref "inner-t")))))
      ;; 4. Runtime executes only chosen arm and exports branch ID
      (let* ((res (lispm-kernel/plan:execute-plan
                   `(:seq
                     (:perform :stat-file :id "st" :path ,existing)
                     (:branch (:id "picked" :test (:truthy (:ref "st" :field :exists)))
                              (:returning (:ref "r1")
                                (:perform :read-file :id "r1" :path ,existing))
                              (:returning (:ref "w1")
                                (:perform :write-file :id "w1" :path ,existing :content "bad")))
                     (:call :echo :id "final" :value (:ref "picked")))
                   :root dir
                   :sandbox :staged)))
        (is (eq (getf res :status) :completed))
        (is (string= (plan-test-result-by-id res "picked") "world"))
        (is (string= (plan-test-result-by-id res "final") "world"))
        (is (null (getf res :staged-patches))))
      ;; 5. Missing projected field in predicate signals plan-type-error
      (signals lispm-kernel/plan:plan-type-error
        (lispm-kernel/plan:execute-plan
         '(:seq
           (:call :echo :id "obj" :value (:a 1))
           (:branch (:id "b1" :test (:truthy (:ref "obj" :field :missing)))
                    (:call :echo :id "t1" :value 1)
                    (:call :echo :id "e1" :value 2))))))))

(deftest plan-suspend-batch-and-multi-shot-fork ()
  (lispm-kernel/plan:clear-plan-continuations)
  (with-directory (dir)
    (let ((target (path dir "out.txt")))
      ;; Mocked :llm produces zero host requests and completes directly
      (let ((mocked (lispm-kernel/plan:execute-plan
                     '(:handle (:llm :mock "mocked-answer")
                       (:perform :llm-complete :id "a" :prompt "hi"))
                     :root dir)))
        (is (eq (getf mocked :status) :completed))
        (is (string= (plan-test-result-by-id mocked "a") "mocked-answer")))
      ;; Legacy caller without :allow-suspend t fails closed
      (signals lispm-kernel/plan:plan-effect-error
        (lispm-kernel/plan:execute-plan
         '(:perform :llm-complete :id "a" :prompt "hi")
         :root dir
         :allow-suspend nil))
      ;; Batched parallel :llm + :human suspends in one wave; staged writes are :multi-shot forkable
      (let* ((plan `(:seq
                     (:par
                      (:perform :llm-complete :id "draft" :prompt "write greeting")
                      (:perform :human-approve :id "ok" :prompt "proceed?"))
                     (:branch (:id "act" :test (:truthy (:ref "ok")))
                              (:returning (:ref "w1")
                                (:perform :write-file :id "w1" :path ,target :content (:ref "draft")))
                              (:returning (:ref "skip")
                                (:call :echo :id "skip" :value "skipped")))))
             (susp (lispm-kernel/plan:execute-plan
                    plan
                    :root dir
                    :sandbox :interactive
                    :allow-suspend t))
             (handle (getf susp :handle))
             (rpolicy (getf susp :replay-policy)))
        (is (eq (getf susp :status) :suspended))
        (is (= (length (getf susp :requests)) 2))
        (is (eq (getf rpolicy :kernel-replay) :multi-shot))
        (is (getf rpolicy :forkable))
        ;; Fork 1: approve with "hello-A"
        (let ((r1 (lispm-kernel/plan:resume-plan
                   handle
                   '((:id "draft" :value "hello-A")
                     (:id "ok" :value t)))))
          (is (eq (getf r1 :status) :completed))
          (is (= (length (getf r1 :staged-patches)) 1))
          (is (string= (getf (getf (first (getf r1 :staged-patches)) :args) :content) "hello-A")))
        ;; Fork 2: explicit NIL boolean skips write (proving fork isolation & explicit nil handling)
        (let ((r2 (lispm-kernel/plan:resume-plan
                   handle
                   '((:id "draft" :value "hello-B")
                     (:id "ok" :value nil)))))
          (is (eq (getf r2 :status) :completed))
          (is (null (getf r2 :staged-patches)))
          (is (string= (plan-test-result-by-id r2 "act") "skipped")))))))

(deftest plan-one-shot-linearity-and-abort ()
  (lispm-kernel/plan:clear-plan-continuations)
  (with-directory (dir)
    (let* ((calls 0)
           (executors (let ((tbl (make-hash-table :test #'equal)))
                        (setf (gethash :write-file tbl)
                              (lambda (args)
                                (declare (ignore args))
                                (incf calls)
                                t))
                        tbl))
           (plan `(:seq
                   (:perform :human-approve :id "go" :prompt "confirm write")
                   (:perform :write-file :id "w1"
                             :path ,(path dir "real.txt")
                             :content "data")))
           (susp (lispm-kernel/plan:execute-plan
                  plan
                  :root dir
                  :executors executors
                  :allow-suspend t))
           (handle (getf susp :handle)))
      (is (eq (getf susp :status) :suspended))
      (is (eq (getf (getf susp :replay-policy) :kernel-replay) :one-shot))
      (let ((done (lispm-kernel/plan:resume-plan handle '((:id "go" :value t)))))
        (is (eq (getf done :status) :completed))
        (is (= calls 1)))
      ;; Second admission on same one-shot handle fails closed
      (signals lispm-kernel/plan:plan-continuation-error
        (lispm-kernel/plan:resume-plan handle '((:id "go" :value t))))
      ;; Explicit abort retires handle
      (let* ((s2 (lispm-kernel/plan:execute-plan plan :root dir :executors executors :allow-suspend t))
             (h2 (getf s2 :handle))
             (ab (lispm-kernel/plan:abort-plan-continuation h2)))
        (is (getf ab :aborted))
        (signals lispm-kernel/plan:plan-continuation-error
          (lispm-kernel/plan:resume-plan h2 '((:id "go" :value t))))))))

(deftest plan-observation-set-catches-same-inode-mutation ()
  (lispm-kernel/plan:clear-plan-continuations)
  (with-directory (dir)
    (let ((file (path dir "watched.txt")))
      (with-open-file (out file :direction :output :if-exists :supersede)
        (write-string "v1" out))
      (let* ((plan `(:seq
                     (:perform :read-file :id "r1" :path ,file)
                     (:perform :llm-complete :id "ask" :prompt (:ref "r1"))
                     (:call :echo :id "done" :value (:ref "ask"))))
             (susp (lispm-kernel/plan:execute-plan
                    plan
                    :root dir
                    :sandbox :interactive
                    :allow-suspend t
                    :consistency :snapshot))
             (handle (getf susp :handle)))
        (is (eq (getf susp :status) :suspended))
        ;; In-place same-inode modification during suspension
        (with-open-file (out file :direction :output :if-exists :overwrite)
          (write-string "v2-longer-content" out))
        ;; Snapshot consistency fails closed
        (signals lispm-kernel/plan:plan-snapshot-stale-error
          (lispm-kernel/plan:resume-plan handle '((:id "ask" :value "ok")) :consistency :snapshot))
        ;; Frozen-prefix consistency allows resuming historical observation
        (let ((ok (lispm-kernel/plan:resume-plan handle '((:id "ask" :value "ok")) :consistency :frozen-prefix)))
          (is (eq (getf ok :status) :completed))
          (is (string= (plan-test-result-by-id ok "done") "ok")))))))

(deftest plan-splice-monotonic-attenuation-and-durable-mac ()
  (lispm-kernel/plan:clear-plan-continuations)
  (with-directory (dir)
    (let* ((good-file (path dir "good.txt"))
           (plan `(:seq
                   (:perform :llm-complete :id "dyn" :prompt "emit subplan")
                   (:splice :id "sp" :plan (:ref "dyn") :allow (:read-fs)
                            :imports ((:name "p" :ref (:ref "path-in"))))
                   (:call :echo :id "out" :value (:ref "sp"))))
           (full-plan `(:seq
                        (:call :echo :id "path-in" :value ,good-file)
                        ,plan)))
      (with-open-file (out good-file :direction :output :if-exists :supersede)
        (write-string "spliced-ok" out))
      ;; Omitting :allow is a syntax error
      (signals lispm-kernel/plan:plan-syntax-error
        (lispm-kernel/plan:compile-plan
         '(:seq (:call :echo :id "d" :value nil) (:splice :id "s" :plan (:ref "d")))))
      ;; Export durable continuation, verify MAC tampering fails closed, valid restore succeeds
      (let* ((susp (lispm-kernel/plan:execute-plan
                    full-plan
                    :root dir
                    :sandbox :interactive
                    :allow-suspend t))
             (handle (getf susp :handle))
             (durable (lispm-kernel/plan:export-durable-continuation handle))
             (tampered (list :snapshot-v1 (getf durable :snapshot-v1)
                             :mac (make-string 64 :initial-element #\0))))
        (signals lispm-kernel/plan:plan-continuation-error
          (lispm-kernel/plan:resume-plan tampered '((:id "dyn" :value (:call :echo :id "x" :value 1)))))
        ;; Child attempting undeclared :write-fs fails closed
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:resume-plan
           durable
           `((:id "dyn" :value (:perform :write-file :id "w" :path ,good-file :content "evil")))))
        ;; Child attempting path escape fails closed
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:resume-plan
           durable
           '((:id "dyn" :value (:perform :read-file :id "r" :path "/etc/passwd")))))
        ;; Valid spliced child using explicit :imports succeeds
        (let ((res (lispm-kernel/plan:resume-plan
                    durable
                    '((:id "dyn" :value (:perform :read-file :id "r" :path (:ref "p")))))))
          (is (eq (getf res :status) :completed))
          (is (string= (plan-test-result-by-id res "out") "spliced-ok")))))))

(deftest plan-fallback-transactional-across-suspension ()
  (lispm-kernel/plan:clear-plan-continuations)
  (with-directory (dir)
    (let* ((f1 (path dir "p.txt"))
           (missing (path dir "does-not-exist.txt"))
           (plan `(:fallback
                   (:seq
                    (:perform :write-file :id "w-spec" :path ,f1 :content "speculative")
                    (:perform :llm-complete :id "gate" :prompt "continue?")
                    (:perform :read-file :id "boom" :path ,missing))
                   (:call :echo :id "recovered" :value "safe-backup")))
           (susp (lispm-kernel/plan:execute-plan
                  plan
                  :root dir
                  :sandbox :interactive
                  :allow-suspend t))
           (handle (getf susp :handle)))
      (is (eq (getf susp :status) :suspended))
      (let ((res (lispm-kernel/plan:resume-plan handle '((:id "gate" :value "go")))))
        (is (eq (getf res :status) :completed))
        ;; Primary failed after resume: its speculative staged patch MUST be discarded!
        (is (null (getf res :staged-patches)))
        (is (string= (plan-test-result-by-id res "recovered") "safe-backup"))))))

(deftest plan-continuation-review-regressions ()
  (lispm-kernel/plan:clear-plan-continuations)
  (with-directory (dir)
    ;; #12: Branch self-reference rejected at compile time
    (signals lispm-kernel/plan:plan-type-error
      (lispm-kernel/plan:compile-plan
       '(:branch (:id "self-b" :test (:truthy (:ref "self-b")))
                 (:call :echo :id "t1" :value 1)
                 (:call :echo :id "e1" :value 2))))
    ;; #8: Pure branch inside fallback runs via frame machine cleanly
    (let ((fb-res (lispm-kernel/plan:execute-plan
                   '(:seq
                     (:call :echo :id "flag" :value t)
                     (:fallback
                      (:branch (:id "b1" :test (:truthy (:ref "flag")))
                               (:call :echo :id "t1" :value "from-branch")
                               (:call :echo :id "e1" :value "other"))
                      (:call :echo :id "bk" :value "backup")))
                   :root dir)))
      (is (eq (getf fb-res :status) :completed))
      (is (string= (plan-test-result-by-id fb-res "b1") "from-branch")))
    ;; #7: Fallback catches recoverable branch predicate failure
    (let ((pred-fb (lispm-kernel/plan:execute-plan
                    '(:seq
                      (:call :echo :id "obj" :value (:a 1))
                      (:fallback
                       (:branch (:id "b1" :test (:truthy (:ref "obj" :field :missing)))
                                (:call :echo :id "t1" :value 1)
                                (:call :echo :id "e1" :value 2))
                       (:call :echo :id "bk" :value "caught-pred-err")))
                    :root dir)))
      (is (eq (getf pred-fb :status) :completed))
      (is (string= (plan-test-result-by-id pred-fb "bk") "caught-pred-err")))
    ;; #13: Invalid resolution does NOT burn a :one-shot handle
    (let* ((calls 0)
           (executors (let ((tbl (make-hash-table :test #'equal)))
                        (setf (gethash :write-file tbl)
                              (lambda (args) (declare (ignore args)) (incf calls) t))
                        tbl))
           (plan `(:seq
                   (:perform :human-approve :id "go" :prompt "ok?")
                   (:perform :write-file :id "w1" :path ,(path dir "once.txt") :content "x")))
           (susp (lispm-kernel/plan:execute-plan plan :root dir :executors executors :allow-suspend t))
           (handle (getf susp :handle)))
      ;; Wrong type ("yes" instead of boolean) fails validation WITHOUT consuming handle
      (signals lispm-kernel/plan:plan-type-error
        (lispm-kernel/plan:resume-plan handle '((:id "go" :value "not-a-bool"))))
      ;; Valid resolution still succeeds once
      (let ((done (lispm-kernel/plan:resume-plan handle '((:id "go" :value t)))))
        (is (eq (getf done :status) :completed))
        (is (= calls 1)))
      ;; Now consumed
      (signals lispm-kernel/plan:plan-continuation-error
        (lispm-kernel/plan:resume-plan handle '((:id "go" :value t)))))
    ;; #1: Nested suspension inside branch is marked :durable nil and export fails closed
    (let* ((nested (lispm-kernel/plan:execute-plan
                    '(:seq
                      (:call :echo :id "f" :value t)
                      (:branch (:id "b" :test (:truthy (:ref "f")))
                               (:returning (:ref "l1")
                                 (:perform :llm-complete :id "l1" :prompt "nested"))
                               (:call :echo :id "e1" :value "none")))
                    :root dir :sandbox :interactive :allow-suspend t)))
      (is (eq (getf nested :status) :suspended))
      (is (null (getf (getf nested :replay-policy) :durable)))
      (signals lispm-kernel/plan:plan-continuation-error
        (lispm-kernel/plan:export-durable-continuation (getf nested :handle))))
    ;; M1: Post-resume staged patch inside a suspended splice is preserved on splice exit
    (let* ((target (path dir "spliced-out.txt"))
           (plan `(:seq
                   (:call :echo :id "child"
                          :value (:returning (:ref "w")
                                   (:seq
                                    (:perform :human-approve :id "ok" :prompt "apply?")
                                    (:perform :write-file :id "w" :path ,target :content "from-splice"))))
                   (:splice :id "sp" :plan (:ref "child") :allow (:write-fs :human) :out-type :any)))
           (susp (lispm-kernel/plan:execute-plan plan :root dir
                                                 :sandbox (list :preset :interactive
                                                                :allow-effects '(:read-fs :write-fs :llm :human)
                                                                :stage-writes t)
                                                 :allow-suspend t)))
      (is (eq (getf susp :status) :suspended))
      (let ((done (lispm-kernel/plan:resume-plan (getf susp :handle) '((:id "ok" :value t)))))
        (is (eq (getf done :status) :completed))
        (is (= (length (getf done :staged-patches)) 1))))
    ;; H3: :search-files records scanned-file observations so modifying a scanned file invalidates :snapshot
    (let* ((sdir (path dir "sdir"))
           (sfile (path sdir "hit.txt")))
      (ensure-directories-exist (concatenate 'string sdir "/"))
      (with-open-file (out sfile :direction :output :if-exists :supersede)
        (write-string "needle-v1" out))
      (let* ((plan `(:seq
                     (:perform :search-files :id "sf" :path ,sdir :pattern "needle")
                     (:perform :llm-complete :id "l" :prompt "summarize")
                     (:call :echo :id "end" :value (:ref "l"))))
             (susp (lispm-kernel/plan:execute-plan plan :root dir :sandbox :interactive
                                                   :allow-suspend t :consistency :snapshot)))
        (is (eq (getf susp :status) :suspended))
        (with-open-file (out sfile :direction :output :if-exists :overwrite)
          (write-string "needle-v2-modified-length" out))
        (signals lispm-kernel/plan:plan-snapshot-stale-error
          (lispm-kernel/plan:resume-plan (getf susp :handle) '((:id "l" :value "ok"))))))
    ;; M2: Exceeding *plan-max-items* signals plan-budget-error (not recoverable by fallback)
    (let ((lispm-kernel/plan::*plan-max-items* 2))
      (signals lispm-kernel/plan:plan-budget-error
        (lispm-kernel/plan:execute-plan
         '(:fallback
           (:seq (:call :echo :id "a" :value 1)
                 (:call :echo :id "b" :value 2)
                 (:call :echo :id "c" :value 3))
           (:call :echo :id "bk" :value "should-not-recover"))
         :root dir)))
    ;; H4: Registry fingerprint distinguishes constant-merge-key, in-schema, algebra,
    ;; and fails closed (NIL) for unverifiable argument-dependent custom closures
    (let* ((r1 (make-hash-table :test #'eq))
           (r2 (make-hash-table :test #'eq))
           (r3 (make-hash-table :test #'eq))
           (r4 (make-hash-table :test #'eq))
           (r5 (make-hash-table :test #'eq))
           (r6 (make-hash-table :test #'eq)))
      (setf (gethash :custom-op r1)
            (lispm-kernel/plan:make-op-spec
             :name :custom-op :effect :pure :out-type :string
             :in-schema (list (lispm-kernel/plan:make-arg-spec :x :string t))
             :algebra '(:pure :batchable)
             :merge-key-fn (lispm-kernel/plan::constant-merge-key :batch-a)))
      (setf (gethash :custom-op r2)
            (lispm-kernel/plan:make-op-spec
             :name :custom-op :effect :pure :out-type :string
             :in-schema (list (lispm-kernel/plan:make-arg-spec :x :string t))
             :algebra '(:pure :batchable)
             :merge-key-fn (lispm-kernel/plan::constant-merge-key :batch-b)))
      (setf (gethash :custom-op r3)
            (lispm-kernel/plan:make-op-spec
             :name :custom-op :effect :pure :out-type :string
             :in-schema (list (lispm-kernel/plan:make-arg-spec :x :integer t))
             :algebra '(:pure :batchable)
             :merge-key-fn (lispm-kernel/plan::constant-merge-key :batch-a)))
      (setf (gethash :custom-op r4)
            (lispm-kernel/plan:make-op-spec
             :name :custom-op :effect :pure :out-type :string
             :in-schema (list (lispm-kernel/plan:make-arg-spec :x :string t))
             :algebra '(:pure :cacheable :batchable)
             :merge-key-fn (lispm-kernel/plan::constant-merge-key :batch-a)))
      ;; Unverifiable argument-dependent merge-key-fn closure -> NIL (fail-closed)
      (setf (gethash :custom-op r5)
            (lispm-kernel/plan:make-op-spec
             :name :custom-op :effect :pure :out-type :string
             :in-schema (list (lispm-kernel/plan:make-arg-spec :x :string t))
             :algebra '(:pure :batchable)
             :merge-key-fn (lambda (op args) (declare (ignore op)) (getf args :x))))
      ;; Unverifiable custom resource-fn closure -> NIL (fail-closed)
      (setf (gethash :custom-op r6)
            (lispm-kernel/plan:make-op-spec
             :name :custom-op :effect :read-fs :out-type :string
             :in-schema (list (lispm-kernel/plan:make-arg-spec :x :string t))
             :resource-fn (lambda (args root) (declare (ignore root)) (getf args :x))))
      (let ((fp1 (lispm-kernel/plan::compute-registry-fingerprint r1))
            (fp2 (lispm-kernel/plan::compute-registry-fingerprint r2))
            (fp3 (lispm-kernel/plan::compute-registry-fingerprint r3))
            (fp4 (lispm-kernel/plan::compute-registry-fingerprint r4)))
        (is (stringp fp1))
        (is (not (string= fp1 fp2)))
        (is (not (string= fp1 fp3)))
        (is (not (string= fp1 fp4)))
        (is (null (lispm-kernel/plan::compute-registry-fingerprint r5)))
        (is (null (lispm-kernel/plan::compute-registry-fingerprint r6)))))
    ;; H2/K2: Non-suspending plan is NOT bounded by observation limit, while suspending plan enforces it
    (let ((lispm-kernel/plan::*plan-max-observations* 2)
          (f1 (path dir "o1.txt"))
          (f2 (path dir "o2.txt"))
          (f3 (path dir "o3.txt")))
      (dolist (f (list f1 f2 f3))
        (with-open-file (out f :direction :output :if-exists :supersede)
          (write-string "x" out)))
      ;; Ordinary non-suspending plan succeeds
      (let ((ok (lispm-kernel/plan:execute-plan
                 `(:seq (:perform :read-file :id "r1" :path ,f1)
                        (:perform :read-file :id "r2" :path ,f2)
                        (:perform :read-file :id "r3" :path ,f3))
                 :root dir :allow-suspend nil)))
        (is (eq (getf ok :status) :completed)))
      ;; Suspending plan enforces *plan-max-observations* fail-closed
      (signals lispm-kernel/plan:plan-budget-error
        (lispm-kernel/plan:execute-plan
         `(:seq (:perform :read-file :id "r1" :path ,f1)
                (:perform :read-file :id "r2" :path ,f2)
                (:perform :read-file :id "r3" :path ,f3)
                (:perform :llm-complete :id "l" :prompt "ok"))
         :root dir :sandbox :interactive :allow-suspend t)))
    ;; K1: Parent reads V1, external edit -> V2, fallback primary reads V2 & suspends -> resume MUST reject
    (let* ((cfile (path dir "conflict-obs.txt"))
           (executors (let ((tbl (make-hash-table :test #'equal)))
                        (setf (gethash :echo tbl)
                              (lambda (args)
                                (when (equal (getf args :value) :mutate)
                                  (with-open-file (out cfile :direction :output :if-exists :overwrite)
                                    (write-string "v2-conflicting-length" out)))
                                (getf args :value)))
                        tbl)))
      (with-open-file (out cfile :direction :output :if-exists :supersede)
        (write-string "v1" out))
      (let* ((plan `(:seq
                     (:perform :read-file :id "p1" :path ,cfile)
                     (:call :echo :id "mut" :value :mutate)
                     (:fallback
                      (:seq
                       (:perform :read-file :id "c1" :path ,cfile)
                       (:perform :llm-complete :id "ask" :prompt "conflict?"))
                      (:call :echo :id "bk" :value "backup"))))
             (susp (lispm-kernel/plan:execute-plan plan :root dir :executors executors
                                                   :use-cache nil :allow-suspend t
                                                   :consistency :snapshot)))
        (is (eq (getf susp :status) :suspended))
        (signals lispm-kernel/plan:plan-snapshot-stale-error
          (lispm-kernel/plan:resume-plan (getf susp :handle) '((:id "ask" :value "ok"))))))
    ;; H3: :search-files records traversed subdirectories so new file in subdir invalidates :snapshot
    (let* ((sub (path dir "proj/src"))
           (existing (path sub "a.txt"))
           (created (path sub "new.txt")))
      (ensure-directories-exist (concatenate 'string sub "/"))
      (with-open-file (out existing :direction :output :if-exists :supersede)
        (write-string "clean" out))
      (let* ((plan `(:seq
                     (:perform :search-files :id "sf" :path ,(path dir "proj") :pattern "TODO")
                     (:perform :llm-complete :id "l" :prompt "check")
                     (:call :echo :id "end" :value (:ref "l"))))
             (susp (lispm-kernel/plan:execute-plan plan :root dir :sandbox :interactive
                                                   :allow-suspend t :consistency :snapshot)))
        (is (eq (getf susp :status) :suspended))
        ;; Wait past Linux coarse filesystem timestamp granularity (~4ms) so
        ;; creating a sibling file advances the directory's mtime/ctime.
        (sleep 0.05)
        (with-open-file (out created :direction :output :if-exists :supersede)
          (write-string "TODO: added during suspend" out))
        (signals lispm-kernel/plan:plan-snapshot-stale-error
          (lispm-kernel/plan:resume-plan (getf susp :handle) '((:id "l" :value "ok"))))))
    ;; H4: retry containing a branch preserves filesystem observations into parent ctx
    (let ((rfile (path dir "retry-watched.txt")))
      (with-open-file (out rfile :direction :output :if-exists :supersede)
        (write-string "v1" out))
      (let* ((plan `(:seq
                     (:call :echo :id "flag" :value t)
                     (:retry (:max 2)
                      (:branch (:id "rb" :test (:truthy (:ref "flag")))
                               (:returning (:ref "rd")
                                 (:perform :read-file :id "rd" :path ,rfile))
                               (:call :echo :id "el" :value "none")))
                     (:perform :llm-complete :id "ask" :prompt "ok?")
                     (:call :echo :id "done" :value (:ref "ask"))))
             (susp (lispm-kernel/plan:execute-plan plan :root dir :sandbox :interactive
                                                   :allow-suspend t :consistency :snapshot)))
        (is (eq (getf susp :status) :suspended))
        (with-open-file (out rfile :direction :output :if-exists :overwrite)
          (write-string "v2-longer-mutation" out))
        (signals lispm-kernel/plan:plan-snapshot-stale-error
          (lispm-kernel/plan:resume-plan (getf susp :handle) '((:id "ask" :value "ok"))))))
    ;; M1: Suspending inside fallback :primary does NOT expose speculative patches in :staged-patches
    (let* ((p-committed (path dir "committed.txt"))
           (p-spec (path dir "speculative.txt"))
           (plan `(:seq
                   (:perform :write-file :id "w0" :path ,p-committed :content "parent")
                   (:fallback
                    (:seq
                     (:perform :write-file :id "w1" :path ,p-spec :content "spec")
                     (:perform :human-approve :id "ok" :prompt "commit?"))
                    (:call :echo :id "bk" :value "rolled-back"))))
           (susp (lispm-kernel/plan:execute-plan
                  plan :root dir
                  :sandbox (list :preset :interactive
                                 :allow-effects '(:read-fs :write-fs :llm :human)
                                 :stage-writes t)
                  :allow-suspend t)))
      (is (eq (getf susp :status) :suspended))
      (is (= (length (getf susp :staged-patches)) 1))
      (is (= (length (getf susp :speculative-staged-patches)) 1)))
    ;; M4: Consumed :one-shot continuation is immediately evicted from *resident-continuations*
    (let* ((executors (let ((tbl (make-hash-table :test #'equal)))
                        (setf (gethash :write-file tbl) (lambda (args) (declare (ignore args)) t))
                        tbl))
           (plan `(:seq
                   (:perform :human-approve :id "go" :prompt "ok?")
                   (:perform :write-file :id "w1" :path ,(path dir "evict.txt") :content "x")))
           (susp (lispm-kernel/plan:execute-plan plan :root dir :executors executors :allow-suspend t))
           (h (getf susp :handle)))
      (is (not (null (gethash h lispm-kernel/plan::*resident-continuations*))))
      (let ((done (lispm-kernel/plan:resume-plan h '((:id "go" :value t)))))
        (is (eq (getf done :status) :completed))
        (is (null (gethash h lispm-kernel/plan::*resident-continuations*)))
        (signals lispm-kernel/plan:plan-continuation-error
          (lispm-kernel/plan:resume-plan h '((:id "go" :value t))))))
    ;; K7: Parallel wave (read-file + stat-file) propagates track-observations so in-place edit is caught
    (let ((pa (path dir "par-a.txt"))
          (pb (path dir "par-b.txt")))
      (with-open-file (out pa :direction :output :if-exists :supersede)
        (write-string "par-v1" out))
      (with-open-file (out pb :direction :output :if-exists :supersede)
        (write-string "b-v1" out))
      (let* ((plan `(:seq
                     (:par (:perform :read-file :id "ra" :path ,pa)
                           (:perform :stat-file :id "sb" :path ,pb))
                     (:perform :llm-complete :id "ask" :prompt "parallel?")
                     (:call :echo :id "done" :value (:ref "ask"))))
             (susp (lispm-kernel/plan:execute-plan plan :root dir :sandbox :interactive
                                                   :allow-suspend t :consistency :snapshot)))
        (is (eq (getf susp :status) :suspended))
        (with-open-file (out pa :direction :output :if-exists :overwrite)
          (write-string "par-v2-modified-in-place" out))
        (signals lispm-kernel/plan:plan-snapshot-stale-error
          (lispm-kernel/plan:resume-plan (getf susp :handle) '((:id "ask" :value "ok"))))))
    ;; K5: Single resident exceeding *plan-max-resident-bytes* (including source literal / :max-bytes nil) rejected
    (let ((lispm-kernel/plan::*plan-max-resident-bytes* 8192)
          (big-str (make-string 16384 :initial-element #\A)))
      (signals lispm-kernel/plan:plan-budget-error
        (lispm-kernel/plan:execute-plan
         `(:seq (:call :echo :id "p" :value ,big-str)
                (:perform :llm-complete :id "ask" :prompt "exceed resident cap"))
         :root dir :max-bytes nil :sandbox :interactive :allow-suspend t)))))

(deftest plan-continuation-sandbox-wire-roundtrip-ops-and-handlers ()
  "Durable snapshot wire serialization preserves `:allowed-ops' and `:disallow-handlers'."
  (let* ((p1 (lispm-kernel/plan:make-algebraic-sandbox
              :root "/tmp" :preset :read-only
              :allowed-ops '(:read-file :stat-file)
              :disallow-handlers t))
         (w1 (lispm-kernel/plan::serialize-sandbox-policy-for-wire p1))
         (r1 (lispm-kernel/plan:parse-algebraic-sandbox w1 "/tmp"))
         (p2 (lispm-kernel/plan:make-algebraic-sandbox
              :root "/tmp" :preset :read-only
              :allowed-ops '()))
         (w2 (lispm-kernel/plan::serialize-sandbox-policy-for-wire p2))
         (r2 (lispm-kernel/plan:parse-algebraic-sandbox w2 "/tmp")))
    (is (eq t (lispm-kernel/plan::algebraic-sandbox-policy-allowed-ops-p r1)))
    (is (equal '(:read-file :stat-file)
               (lispm-kernel/plan::algebraic-sandbox-policy-allowed-ops r1)))
    (is (eq t (lispm-kernel/plan::algebraic-sandbox-policy-disallow-handlers r1)))
    (is (eq t (lispm-kernel/plan::algebraic-sandbox-policy-allowed-ops-p r2)))
    (is (null (lispm-kernel/plan::algebraic-sandbox-policy-allowed-ops r2)))
    (is (null (lispm-kernel/plan::algebraic-sandbox-policy-disallow-handlers r2)))))
