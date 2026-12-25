;;;; plan-test.lisp --- Tests for lispm-kernel/plan algebraic IR, compiler, cache, and parallel runner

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

(in-package #:lispm-kernel/test)

(defun plan-test-result-by-id (run-plist id)
  "Return `:value' for call ID from `execute-plan' RUN-PLIST."
  (let ((entry (find id (getf run-plist :results)
                     :key (lambda (r) (getf r :id))
                     :test #'equal)))
    (and entry (getf entry :value))))

(deftest plan-type-checking-rejects-invalid-schemas ()
  ;; Unknown operator
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan '(:call :nonexistent-op :x 1)))
  ;; Missing required :path
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan '(:call :read-file :offset 1)))
  ;; Wrong type for :offset (must be :pos-int)
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan '(:call :read-file :path "a.el" :offset 0)))
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan '(:call :read-file :path 42)))
  ;; Unknown argument rejected
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan '(:call :read-file :path "a.el" :bogus t)))
  ;; Syntax error on unknown combinator
  (signals lispm-kernel/plan:plan-syntax-error
    (lispm-kernel/plan:compile-plan '(:unknown-comb (:call :echo :value 1)))))

(deftest plan-associativity-and-identity-laws ()
  ;; Law: (par (par a b) (par c)) flattens into one parallel wave.
  (let* ((compiled (lispm-kernel/plan:compile-plan
                    '(:par
                      (:par (:call :echo :id "a" :value 1)
                            (:call :echo :id "b" :value 2))
                      (:par (:call :echo :id "c" :value 3)))))
         (stats (lispm-kernel/plan:compiled-plan-stats compiled)))
    (is (= 1 (getf stats :waves)))
    (is (= 3 (getf stats :original-calls)))
    (is (= 0 (getf stats :deduped)))))

(deftest plan-idempotent-dedup-and-batch-fusion ()
  ;; Two identical :read-file calls deduplicate via plan-ref; two distinct
  ;; :read-file calls in the same wave fuse into one plan-batch.
  (let* ((compiled (lispm-kernel/plan:compile-plan
                    '(:par
                      (:call :read-file :id "r1" :path "./a.el" :limit 10)
                      (:call :read-file :id "r2" :limit 10 :path "a.el")
                      (:call :read-file :id "r3" :path "b.el"))
                    :root "/tmp/ws"))
         (stats (lispm-kernel/plan:compiled-plan-stats compiled))
         (waves (lispm-kernel/plan:compiled-plan-waves compiled))
         (refs (lispm-kernel/plan:compiled-plan-refs compiled)))
    (is (= 3 (getf stats :original-calls)))
    (is (= 1 (getf stats :deduped)))
    (is (= 1 (getf stats :merged)))
    (is (= 1 (getf stats :waves)))
    (is (= 1 (length refs)))
    (is (string= "r2" (lispm-kernel/plan:plan-ref-id (first refs))))
    (is (string= "r1" (lispm-kernel/plan:plan-ref-target-id (first refs))))
    ;; The single wave holds one plan-batch with 2 members (r1 and r3).
    (let ((items (lispm-kernel/plan:plan-wave-items (first waves))))
      (is (= 1 (length items)))
      (is (lispm-kernel/plan:plan-batch-p (first items)))
      (is (eq :kernel-read-file-batch (lispm-kernel/plan:plan-batch-merge-group (first items))))
      (is (= 2 (length (lispm-kernel/plan:plan-batch-members (first items))))))))

(deftest plan-editor-read-batch-coalescing ()
  ;; Multiple :read-buffer calls coalesce into a single :editor-read-batch.
  (let* ((compiled (lispm-kernel/plan:compile-plan
                    '(:par
                      (:call :read-buffer :id "b1" :buffer "*scratch*")
                      (:call :read-buffer :id "b2" :buffer "init.el")
                      (:call :read-buffer :id "b3" :buffer "*scratch*"))))
         (stats (lispm-kernel/plan:compiled-plan-stats compiled))
         (items (lispm-kernel/plan:plan-wave-items
                 (first (lispm-kernel/plan:compiled-plan-waves compiled)))))
    (is (= 1 (getf stats :deduped)))
    (is (= 1 (getf stats :merged)))
    (is (= 1 (length items)))
    (is (lispm-kernel/plan:plan-batch-p (first items)))
    (is (eq :editor-read-batch (lispm-kernel/plan:plan-batch-merge-group (first items))))))

(deftest plan-commutativity-barriers-and-strict-par ()
  ;; Disjoint resources (:read-file a.el and :edit-file b.el) commute -> 1 wave.
  (let* ((disjoint (lispm-kernel/plan:compile-plan
                    '(:par
                      (:call :read-file :id "r" :path "a.el")
                      (:call :edit-file :id "w" :path "b.el" :old "x" :new "y"))
                    :root "/tmp/ws"
                    :strict-par t)))
    (is (= 1 (getf (lispm-kernel/plan:compiled-plan-stats disjoint) :waves))))
  ;; Conflicting resources (:read-file a.el and :edit-file a.el):
  ;; strict-par signals plan-effect-error; non-strict splits into 2 waves.
  (signals lispm-kernel/plan:plan-effect-error
    (lispm-kernel/plan:compile-plan
     '(:par
       (:call :read-file :id "r" :path "a.el")
       (:call :edit-file :id "w" :path "a.el" :old "x" :new "y"))
     :root "/tmp/ws"
     :strict-par t))
  (let* ((ordered (lispm-kernel/plan:compile-plan
                   '(:seq
                     (:call :read-file :id "r1" :path "a.el")
                     (:call :edit-file :id "w1" :path "a.el" :old "x" :new "y")
                     (:call :read-file :id "r2" :path "a.el"))
                   :root "/tmp/ws"))
         (stats (lispm-kernel/plan:compiled-plan-stats ordered)))
    ;; Write invalidates prior read in CSE: r2 must NOT be deduplicated against r1.
    (is (= 0 (getf stats :deduped)))
    (is (= 3 (getf stats :waves)))))

(deftest plan-execute-parallel-dedup-and-stamp-cache ()
  (with-directory (dir)
    (let* ((file-a (concatenate 'string dir "/a.txt"))
           (file-b (concatenate 'string dir "/b.txt"))
           (cache (lispm-kernel/plan:make-plan-cache)))
      (with-open-file (s file-a :direction :output :if-exists :supersede)
        (write-string (format nil "alpha-1~%alpha-2") s))
      (with-open-file (s file-b :direction :output :if-exists :supersede)
        (write-string (format nil "beta-1~%beta-2") s))
      ;; First run: 3 calls -> 1 deduped, 2 executed in parallel batch.
      (let* ((plan '(:par
                     (:call :read-file :id "a1" :path "a.txt")
                     (:call :read-file :id "a2" :path "./a.txt")
                     (:call :read-file :id "b1" :path "b.txt")))
             (res1 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
             (st1 (getf res1 :stats)))
        (is (eq t (getf res1 :ok)))
        (is (= 3 (getf st1 :original-calls)))
        (is (= 1 (getf st1 :deduped)))
        (is (= 2 (getf st1 :executed)))
        (is (= 0 (getf st1 :cache-hits)))
        (is (string= (format nil "alpha-1~%alpha-2") (plan-test-result-by-id res1 "a1")))
        (is (string= (format nil "alpha-1~%alpha-2") (plan-test-result-by-id res1 "a2")))
        (is (string= (format nil "beta-1~%beta-2") (plan-test-result-by-id res1 "b1")))
        ;; Second run with same unchanged files -> 2 cache hits, 0 executed!
        (let* ((res2 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
               (st2 (getf res2 :stats)))
          (is (= 0 (getf st2 :executed)))
          (is (= 2 (getf st2 :cache-hits)))
          (is (string= (format nil "beta-1~%beta-2") (plan-test-result-by-id res2 "b1"))))
        ;; Modify file-a -> stamp changes -> file-a re-executes, file-b still hits cache!
        (with-open-file (s file-a :direction :output :if-exists :supersede)
          (write-string "alpha-updated-content" s))
        (let* ((res3 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
               (st3 (getf res3 :stats)))
          (is (= 1 (getf st3 :executed)))
          (is (= 1 (getf st3 :cache-hits)))
          (is (string= "alpha-updated-content" (plan-test-result-by-id res3 "a1")))
          (is (string= "alpha-updated-content" (plan-test-result-by-id res3 "a2"))))))))

(deftest plan-wire-jobs-compile-and-run ()
  (lispm-kernel/plan:clear-plan-caches)
  (with-directory (dir)
    (let ((out '())
          (lock (sb-thread:make-mutex))
          (condvar (sb-thread:make-waitqueue)))
      (with-open-file (s (concatenate 'string dir "/hello.txt")
                         :direction :output :if-exists :supersede)
        (write-string "hello-kernel-plan" s))
      (let ((kernel (lispm-kernel:start-kernel
                     (lambda (lines)
                       (sb-thread:with-mutex (lock)
                         (dolist (line lines)
                           (push (read-message line) out))
                         (sb-thread:condition-broadcast condvar))))))
        (unwind-protect
             (flet ((await-done (req-id)
                      (let ((deadline (+ (get-internal-real-time)
                                         (* 5 internal-time-units-per-second))))
                        (sb-thread:with-mutex (lock)
                          (loop for msg = (find-if (lambda (m)
                                                     (and (consp m)
                                                          (eq (first m) :done)
                                                          (eql (second m) req-id)))
                                                   out)
                                when msg do (return msg)
                                when (>= (get-internal-real-time) deadline)
                                  do (return nil)
                                do (sb-thread:condition-wait condvar lock :timeout 0.1))))))
               (lispm-kernel:handle-message
                kernel
                `(:submit 1 :plan-compile
                          (:plan (:par (:call :read-file :id "f1" :path "hello.txt")
                                       (:call :read-file :id "f2" :path "./hello.txt"))
                           :root ,dir)))
               (let ((msg1 (await-done 1)))
                 (is (eq :success (third msg1)))
                 (is (= 1 (getf (getf (fourth msg1) :stats) :deduped))))
               (lispm-kernel:handle-message
                kernel
                `(:submit 2 :plan-run
                          (:plan (:par (:call :read-file :id "f1" :path "hello.txt")
                                       (:call :read-file :id "f2" :path "./hello.txt")
                                       (:call :echo :id "e1" :value 99))
                           :root ,dir)))
               (let ((msg2 (await-done 2)))
                 (is (eq :success (third msg2)))
                 (let ((payload (fourth msg2)))
                   (is (string= "hello-kernel-plan"
                                (plan-test-result-by-id payload "f1")))
                   (is (string= "hello-kernel-plan"
                                (plan-test-result-by-id payload "f2")))
                   (is (eql 99 (plan-test-result-by-id payload "e1"))))))
          (lispm-kernel:stop-kernel kernel))))))

(deftest plan-dataflow-static-type-checks-and-cycles ()
  ;; Unbound reference fails at compile time.
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan
     '(:call :read-file :id "r" :path (:ref "missing"))))
  ;; Incompatible concrete output type (:list from :list-dir -> :string for :read-file :path).
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan
     '(:par
       (:call :list-dir :id "d" :path ".")
       (:call :read-file :id "r" :path (:ref "d")))))
  ;; :field projection on non-plist output (:string from :read-file) rejected statically.
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan
     '(:par
       (:call :read-file :id "r" :path "a.txt")
       (:call :echo :id "e" :value (:ref "r" :field :size)))))
  ;; Cyclic dataflow graph (a -> b -> a) rejected statically.
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan
     '(:par
       (:call :echo :id "a" :value (:ref "b"))
       (:call :echo :id "b" :value (:ref "a")))))
  ;; Duplicate call IDs rejected statically.
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan
     '(:par
       (:call :echo :id "dup" :value 1)
       (:call :echo :id "dup" :value 2)))))

(deftest plan-dataflow-dag-execution-and-field-projection ()
  (with-directory (dir)
    (let ((target (path dir "data.txt"))
          (cache (lispm-kernel/plan:make-plan-cache)))
      (write-file target "dag-line-1")
      ;; Consumer appears BEFORE producer inside :par; topo-sort + DAG wave
      ;; scheduling places producer in wave 0, read+stat in wave 1, projection in wave 2.
      (let* ((plan '(:par
                     (:call :echo :id "sz" :value (:ref "st" :field :size))
                     (:call :read-file :id "r" :path (:ref "p"))
                     (:call :stat-file :id "st" :path (:ref "p"))
                     (:call :echo :id "p" :value "data.txt")))
             (compiled (lispm-kernel/plan:compile-plan plan :root dir))
             (cstats (lispm-kernel/plan:compiled-plan-stats compiled)))
        (is (= 3 (getf cstats :waves)))
        (let* ((res1 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
               (st1 (getf res1 :stats)))
          (is (eq t (getf res1 :ok)))
          (is (string= "dag-line-1" (plan-test-result-by-id res1 "r")))
          (is (plusp (plan-test-result-by-id res1 "sz")))
          (is (= 4 (getf st1 :executed)))
          ;; Second run hits cache for all 4 pure/read-fs nodes!
          (let* ((res2 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
                 (st2 (getf res2 :stats)))
            (is (= 0 (getf st2 :executed)))
            (is (= 4 (getf st2 :cache-hits)))
            (is (string= "dag-line-1" (plan-test-result-by-id res2 "r")))))))))
