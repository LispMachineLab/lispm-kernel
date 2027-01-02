;;;; plan-test.lisp --- Tests for lispm-kernel/plan algebraic effects, isolation, cache, and runner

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
    (lispm-kernel/plan:compile-plan '(:perform :read-file :offset 1)))
  ;; Wrong type for :offset (must be :pos-int)
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan '(:perform :read-file :path "a.el" :offset 0)))
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan '(:perform :read-file :path 42)))
  ;; Unknown argument rejected
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan '(:perform :read-file :path "a.el" :bogus t)))
  ;; Syntax error on unknown combinator
  (signals lispm-kernel/plan:plan-syntax-error
    (lispm-kernel/plan:compile-plan '(:unknown-comb (:call :echo :value 1)))))

(deftest plan-effect-marking-and-isolation-laws ()
  ;; Effectful op hidden inside `call' is rejected statically.
  (signals lispm-kernel/plan:plan-effect-error
    (lispm-kernel/plan:compile-plan '(:call :read-file :path "a.el")))
  ;; Pure op placed inside `perform' is rejected statically.
  (signals lispm-kernel/plan:plan-effect-error
    (lispm-kernel/plan:compile-plan '(:perform :echo :value 1)))
  ;; PURE boundary rejects any unhandled effect.
  (signals lispm-kernel/plan:plan-effect-error
    (lispm-kernel/plan:compile-plan '(:pure (:perform :read-file :path "a.el"))))
  ;; PURE boundary accepts pure computation.
  (let ((compiled (lispm-kernel/plan:compile-plan '(:pure (:call :echo :id "ok" :value 7)))))
    (is (null (lispm-kernel/plan:compiled-plan-effect-row compiled))))
  ;; ALLOW capability sandbox rejects unauthorized effects.
  (signals lispm-kernel/plan:plan-effect-error
    (lispm-kernel/plan:compile-plan
     '(:allow (:read-fs)
       (:perform :write-file :path "a.el" :content "x"))))
  ;; HANDLE discharges :write-fs so the outer ALLOW (:read-fs) succeeds!
  (let ((compiled (lispm-kernel/plan:compile-plan
                   '(:allow (:read-fs)
                     (:handle (:write-fs :stage-patch)
                      (:par
                       (:perform :read-file :id "r" :path "a.el")
                       (:perform :write-file :id "w" :path "a.el" :content "new")))))))
    (is (equal '(:read-fs) (lispm-kernel/plan:compiled-plan-effect-row compiled))))
  ;; RETRY rejects non-idempotent write op statically.
  (signals lispm-kernel/plan:plan-effect-error
    (lispm-kernel/plan:compile-plan
     '(:retry (:max 3) (:perform :write-file :path "a.el" :content "x"))))
  ;; FALLBACK rejects unhandled write primary statically.
  (signals lispm-kernel/plan:plan-effect-error
    (lispm-kernel/plan:compile-plan
     '(:fallback (:perform :write-file :path "a.el" :content "x")
                 (:call :echo :value "backup")))))

(deftest plan-associativity-and-identity-laws ()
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
  (let* ((compiled (lispm-kernel/plan:compile-plan
                    '(:par
                      (:perform :read-file :id "r1" :path "./a.el" :limit 10)
                      (:perform :read-file :id "r2" :limit 10 :path "a.el")
                      (:perform :read-file :id "r3" :path "b.el"))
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
    (let ((items (lispm-kernel/plan:plan-wave-items (first waves))))
      (is (= 1 (length items)))
      (is (lispm-kernel/plan:plan-batch-p (first items)))
      (is (eq :kernel-read-file-batch (lispm-kernel/plan:plan-batch-merge-group (first items))))
      (is (= 2 (length (lispm-kernel/plan:plan-batch-members (first items))))))))

(deftest plan-editor-read-batch-coalescing ()
  (let* ((compiled (lispm-kernel/plan:compile-plan
                    '(:par
                      (:perform :read-buffer :id "b1" :buffer "*scratch*")
                      (:perform :read-buffer :id "b2" :buffer "init.el")
                      (:perform :read-buffer :id "b3" :buffer "*scratch*"))))
         (stats (lispm-kernel/plan:compiled-plan-stats compiled))
         (items (lispm-kernel/plan:plan-wave-items
                 (first (lispm-kernel/plan:compiled-plan-waves compiled)))))
    (is (= 1 (getf stats :deduped)))
    (is (= 1 (getf stats :merged)))
    (is (= 1 (length items)))
    (is (lispm-kernel/plan:plan-batch-p (first items)))
    (is (eq :editor-read-batch (lispm-kernel/plan:plan-batch-merge-group (first items))))))

(deftest plan-commutativity-barriers-and-strict-par ()
  (let* ((disjoint (lispm-kernel/plan:compile-plan
                    '(:par
                      (:perform :read-file :id "r" :path "a.el")
                      (:perform :edit-file :id "w" :path "b.el" :old "x" :new "y"))
                    :root "/tmp/ws"
                    :strict-par t)))
    (is (= 1 (getf (lispm-kernel/plan:compiled-plan-stats disjoint) :waves))))
  (signals lispm-kernel/plan:plan-effect-error
    (lispm-kernel/plan:compile-plan
     '(:par
       (:perform :read-file :id "r" :path "a.el")
       (:perform :edit-file :id "w" :path "a.el" :old "x" :new "y"))
     :root "/tmp/ws"
     :strict-par t))
  (let* ((ordered (lispm-kernel/plan:compile-plan
                   '(:seq
                     (:perform :read-file :id "r1" :path "a.el")
                     (:perform :edit-file :id "w1" :path "a.el" :old "x" :new "y")
                     (:perform :read-file :id "r2" :path "a.el"))
                   :root "/tmp/ws"))
         (stats (lispm-kernel/plan:compiled-plan-stats ordered)))
    (is (= 0 (getf stats :deduped)))
    (is (= 3 (getf stats :waves)))))

(deftest plan-effect-handlers-retry-and-fallback-runtime ()
  (with-directory (dir)
    (let ((target (path dir "disk.txt")))
      (write-file target "on-disk-text")
      ;; 1) :stage-patch captures writes without touching disk; :overlay serves in-memory read.
      (let* ((plan `(:pure
                     (:handle (:read-fs :overlay (("disk.txt" . "in-memory-overlay")))
                      (:handle (:write-fs :stage-patch)
                       (:par
                        (:perform :read-file :id "r1" :path "disk.txt")
                        (:perform :write-file :id "w1" :path "disk.txt" :content "staged-content"))))))
             (res (lispm-kernel/plan:execute-plan plan :root dir)))
        (is (eq t (getf res :ok)))
        (is (null (getf res :effect-row)))
        (is (string= "in-memory-overlay" (plan-test-result-by-id res "r1")))
        (is (eq t (plan-test-result-by-id res "w1")))
        (is (= 1 (length (getf res :staged-patches))))
        ;; Disk file was NOT mutated!
        (is (string= "on-disk-text"
                     (first (lispm-kernel/files:octet-lines
                             (lispm-kernel/files:read-file-octets target 1024))))))
      ;; 2) :mock handler discharges :world and returns mock plist.
      (let* ((res (lispm-kernel/plan:execute-plan
                   '(:pure
                     (:handle (:world :mock (:exit 0 :stdout "mocked"))
                      (:perform :run-shell :id "sh" :command "echo hi")))
                   :root dir)))
        (is (equal '(:exit 0 :stdout "mocked") (plan-test-result-by-id res "sh"))))
      ;; 3) RETRY retries a transient failure up to :max attempts.
      (let ((attempts 0)
            (execs (make-hash-table :test #'eq)))
        (setf (gethash :read-file execs)
              (lambda (_args)
                (declare (ignore _args))
                (incf attempts)
                (if (< attempts 3)
                    (error 'lispm-kernel/plan:plan-effect-error :reason "transient")
                    "recovered-on-3")))
        (let ((res (lispm-kernel/plan:execute-plan
                    '(:retry (:max 3) (:perform :read-file :id "r" :path "disk.txt"))
                    :root dir :use-cache nil :executors execs)))
          (is (= 3 attempts))
          (is (string= "recovered-on-3" (plan-test-result-by-id res "r")))))
      ;; 4) FALLBACK catches missing-file error and runs pure backup cleanly.
      (let ((res (lispm-kernel/plan:execute-plan
                  '(:fallback
                    (:perform :read-file :id "r" :path "does-not-exist.txt")
                    (:call :echo :id "fb" :value "fallback-value"))
                  :root dir)))
        (is (string= "fallback-value" (plan-test-result-by-id res "fb")))))))

(deftest plan-execute-parallel-dedup-and-stamp-cache ()
  (with-directory (dir)
    (let* ((file-a (concatenate 'string dir "/a.txt"))
           (file-b (concatenate 'string dir "/b.txt"))
           (cache (lispm-kernel/plan:make-plan-cache)))
      (with-open-file (s file-a :direction :output :if-exists :supersede)
        (write-string (format nil "alpha-1~%alpha-2") s))
      (with-open-file (s file-b :direction :output :if-exists :supersede)
        (write-string (format nil "beta-1~%beta-2") s))
      (let* ((plan '(:allow (:read-fs)
                     (:par
                      (:perform :read-file :id "a1" :path "a.txt")
                      (:perform :read-file :id "a2" :path "./a.txt")
                      (:perform :read-file :id "b1" :path "b.txt"))))
             ;; Freshly written files (< freshness guard) are not reused from stamp cache.
             (fresh1 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
             (fresh2 (lispm-kernel/plan:execute-plan plan :root dir :cache cache)))
        (is (= 0 (getf (getf fresh1 :stats) :cache-hits)))
        (is (= 0 (getf (getf fresh2 :stats) :cache-hits)))
        (with-globals ((lispm-kernel/plan::*plan-cache-freshness-seconds* 0))
          (let* ((res1 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
                 (st1 (getf res1 :stats)))
            (is (eq t (getf res1 :ok)))
            (is (= 3 (getf st1 :original-calls)))
            (is (= 1 (getf st1 :deduped)))
            (is (= 2 (getf st1 :executed)))
            (is (= 0 (getf st1 :cache-hits)))
            (is (string= (format nil "alpha-1~%alpha-2") (plan-test-result-by-id res1 "a1")))
            (is (string= (format nil "alpha-1~%alpha-2") (plan-test-result-by-id res1 "a2")))
            (is (string= (format nil "beta-1~%beta-2") (plan-test-result-by-id res1 "b1")))
            (let* ((res2 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
                   (st2 (getf res2 :stats)))
              (is (= 0 (getf st2 :executed)))
              (is (= 2 (getf st2 :cache-hits))))
            (with-open-file (s file-a :direction :output :if-exists :supersede)
              (write-string "alpha-updated-content" s))
            (let* ((res3 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
                   (st3 (getf res3 :stats)))
              (is (= 1 (getf st3 :executed)))
              (is (= 1 (getf st3 :cache-hits)))
              (is (string= "alpha-updated-content" (plan-test-result-by-id res3 "a1")))
              (is (string= "alpha-updated-content" (plan-test-result-by-id res3 "a2"))))))))))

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
                        (loop
                          (let ((msg (sb-thread:with-mutex (lock)
                                       (find-if (lambda (m)
                                                  (and (consp m)
                                                       (eq (first m) :done)
                                                       (eql (second m) req-id)))
                                                out))))
                            (when msg (return msg))
                            (when (>= (get-internal-real-time) deadline)
                              (return nil))
                            (sleep 0.005))))))
                    (lispm-kernel:handle-message
                     kernel
                     `(:submit 0 :plan-compile
                               (:plan (:call :echo :id "e0" :value 1) :root ,dir)))
                    (let ((msg0 (await-done 0)))
                      ;; Default-OFF: experimental plan jobs fail cleanly until enabled.
                      (is (eq :failed (third msg0))))
                    (with-globals ((lispm-kernel:*experimental-plan* t))
                      (lispm-kernel:handle-message
                       kernel
                       `(:submit 1 :plan-compile
                                 (:plan (:allow (:read-fs)
                                         (:par (:perform :read-file :id "f1" :path "hello.txt")
                                               (:perform :read-file :id "f2" :path "./hello.txt")))
                                  :root ,dir)))
                      (let ((msg1 (await-done 1)))
                        (is (eq :success (third msg1)))
                        (is (equal '(:read-fs) (getf (fourth msg1) :effect-row)))
                        (is (= 1 (getf (getf (fourth msg1) :stats) :deduped))))
                      (lispm-kernel:handle-message
                       kernel
                       `(:submit 2 :plan-run
                                 (:plan (:par (:perform :read-file :id "f1" :path "hello.txt")
                                              (:perform :read-file :id "f2" :path "./hello.txt")
                                              (:call :echo :id "e1" :value 99))
                                  :root ,dir)))
                      (let ((msg2 (await-done 2)))
                        (is (eq :success (third msg2)))
                        (let ((payload (fourth msg2)))
                          (is (string= "hello-kernel-plan" (plan-test-result-by-id payload "f1")))
                          (is (string= "hello-kernel-plan" (plan-test-result-by-id payload "f2")))
                          (is (eql 99 (plan-test-result-by-id payload "e1")))))))
          (lispm-kernel:stop-kernel kernel))))))

(deftest plan-dataflow-static-type-checks-and-cycles ()
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan
     '(:perform :read-file :id "r" :path (:ref "missing"))))
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan
     '(:par
       (:perform :list-dir :id "d" :path ".")
       (:perform :read-file :id "r" :path (:ref "d")))))
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan
     '(:par
       (:perform :read-file :id "r" :path "a.txt")
       (:call :echo :id "e" :value (:ref "r" :field :size)))))
  (signals lispm-kernel/plan:plan-type-error
    (lispm-kernel/plan:compile-plan
     '(:par
       (:call :echo :id "a" :value (:ref "b"))
       (:call :echo :id "b" :value (:ref "a")))))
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
      (let* ((plan '(:allow (:read-fs)
                     (:par
                      (:call :echo :id "sz" :value (:ref "st" :field :size))
                      (:perform :read-file :id "r" :path (:ref "p"))
                      (:perform :stat-file :id "st" :path (:ref "p"))
                      (:call :echo :id "p" :value "data.txt"))))
             (compiled (lispm-kernel/plan:compile-plan plan :root dir))
             (cstats (lispm-kernel/plan:compiled-plan-stats compiled)))
        (is (= 3 (getf cstats :waves)))
        (with-globals ((lispm-kernel/plan::*plan-cache-freshness-seconds* 0))
          (let* ((res1 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
                 (st1 (getf res1 :stats)))
            (is (eq t (getf res1 :ok)))
            (is (string= "dag-line-1" (plan-test-result-by-id res1 "r")))
            (is (plusp (plan-test-result-by-id res1 "sz")))
            (is (= 4 (getf st1 :executed)))
            (let* ((res2 (lispm-kernel/plan:execute-plan plan :root dir :cache cache))
                   (st2 (getf res2 :stats)))
              (is (= 0 (getf st2 :executed)))
              (is (= 4 (getf st2 :cache-hits)))
              (is (string= "dag-line-1" (plan-test-result-by-id res2 "r"))))))))))

(deftest plan-codex-review-regressions ()
  (with-directory (dir)
    (let ((target (path dir "blanks.txt"))
          (empty-dir (path dir "empty-sub"))
          (late-file (path dir "created-later.txt")))
      (make-directory empty-dir)
      (with-open-file (s target :direction :output :if-exists :supersede)
        (write-string (format nil "line1~%~%line3~%line4") s))
      ;; P1 #1: :overlay miss fails closed and does not read real disk.
      (signals lispm-kernel/plan:plan-effect-error
        (lispm-kernel/plan:execute-plan
         '(:pure (:handle (:read-fs :overlay nil)
                  (:perform :read-file :id "r" :path "blanks.txt")))
         :root dir))
      ;; P1 #2: Consumer referencing deduplicated alias ID resolves cleanly.
      (let ((res (lispm-kernel/plan:execute-plan
                  '(:par
                    (:call :echo :id "a" :value "blanks.txt")
                    (:call :echo :id "b" :value "blanks.txt")
                    (:perform :read-file :id "r" :path (:ref "b") :offset 3 :limit 1))
                  :root dir)))
        ;; P1 #8: Blank line 2 preserved so :offset 3 is "line3".
        (is (string= "line3" (plan-test-result-by-id res "r"))))
      ;; P1 #3: Nested (par (seq A B) C) preserves seq barrier (2 waves).
      (let* ((compiled (lispm-kernel/plan:compile-plan
                        '(:par
                          (:seq (:call :echo :id "a" :value 1)
                                (:call :echo :id "b" :value 2))
                          (:call :echo :id "c" :value 3))))
             (stats (lispm-kernel/plan:compiled-plan-stats compiled)))
        (is (= 2 (getf stats :waves))))
      ;; P1 #4 & #5: retry wrapping seq with internal ref + outer consumer.
      (let ((res (lispm-kernel/plan:execute-plan
                  '(:par
                    (:retry (:max 2)
                     (:seq
                      (:call :echo :id "p" :value "blanks.txt")
                      (:perform :read-file :id "r" :path (:ref "p") :offset 1 :limit 1)))
                    (:call :echo :id "out" :value (:ref "r")))
                  :root dir)))
        (is (string= "line1" (plan-test-result-by-id res "out"))))
      ;; P1 #6: Failed fallback primary discards its staged patches!
      (let ((res (lispm-kernel/plan:execute-plan
                  '(:handle (:write-fs :stage-patch)
                    (:fallback
                     (:seq
                      (:perform :write-file :id "w-bad" :path "blanks.txt" :content "abandoned")
                      (:perform :read-file :id "boom" :path "no-such-file.txt"))
                     (:call :echo :id "ok" :value "recovered")))
                  :root dir)))
        (is (string= "recovered" (plan-test-result-by-id res "ok")))
        (is (null (getf res :staged-patches))))
      ;; P1 #7: Directory search conflicts with descendant file write.
      (signals lispm-kernel/plan:plan-effect-error
        (lispm-kernel/plan:compile-plan
         '(:par
           (:perform :search-files :id "s" :path "src" :pattern "foo")
           (:perform :edit-file :id "e" :path "src/a.lisp" :old "x" :new "y"))
         :root dir :strict-par t))
      ;; P2: Backward reference in seq rejected statically.
      (signals lispm-kernel/plan:plan-type-error
        (lispm-kernel/plan:compile-plan
         '(:seq
           (:call :echo :id "first" :value (:ref "second"))
           (:call :echo :id "second" :value 42))))
      ;; P2: Empty directory returns nil without error.
      (let ((res (lispm-kernel/plan:execute-plan
                  '(:perform :list-dir :id "d" :path "empty-sub")
                  :root dir)))
        (is (null (plan-test-result-by-id res "d"))))
      ;; P2: Negative stat-file is not cached across file creation.
      (let ((cache (lispm-kernel/plan:make-plan-cache)))
        (let ((r1 (lispm-kernel/plan:execute-plan
                   '(:perform :stat-file :id "st" :path "created-later.txt")
                   :root dir :cache cache)))
          (is (null (getf (plan-test-result-by-id r1 "st") :exists))))
        (write-file late-file "now-exists")
        (let ((r2 (lispm-kernel/plan:execute-plan
                   '(:perform :stat-file :id "st" :path "created-later.txt")
                   :root dir :cache cache)))
          (is (eq t (getf (plan-test-result-by-id r2 "st") :exists)))))
      ;; P3: Explicit :id "n1" does not collide with anonymous call.
      (let ((res (lispm-kernel/plan:execute-plan
                  '(:par
                    (:call :echo :id "n1" :value 10)
                    (:call :echo :value 20))
                  :root dir)))
        (is (eql 10 (plan-test-result-by-id res "n1"))))
      ;; Re-review P1 #1: Combined seq + dataflow cycle rejected statically.
      (signals lispm-kernel/plan:plan-type-error
        (lispm-kernel/plan:compile-plan
         '(:par
           (:seq (:call :echo :id "a" :value (:ref "c"))
                 (:call :echo :id "b" :value 1))
           (:call :echo :id "c" :value (:ref "b")))))
      ;; Re-review P1 #3: Directory listing cache revalidates against directory stamp.
      (let ((cache (lispm-kernel/plan:make-plan-cache)))
        (let ((r1 (lispm-kernel/plan:execute-plan
                   '(:perform :list-dir :id "d" :path "empty-sub")
                   :root dir :cache cache)))
          (is (null (plan-test-result-by-id r1 "d"))))
        (write-file (path empty-dir "new-entry.txt") "hi")
        (let ((r2 (lispm-kernel/plan:execute-plan
                   '(:perform :list-dir :id "d" :path "empty-sub")
                   :root dir :cache cache)))
          (is (equal '("new-entry.txt") (plan-test-result-by-id r2 "d")))))
      ;; Re-review P2: Multi-entry dotted-pair overlay + :offset/:limit slicing.
      (let ((res (lispm-kernel/plan:execute-plan
                  `(:pure
                    (:handle (:read-fs :overlay (("a.txt" . ,(format nil "l1~%l2~%l3"))
                                                 ("b.txt" . "beta")))
                     (:perform :read-file :id "r" :path "a.txt" :offset 2 :limit 1)))
                  :root dir)))
        (is (string= "l2" (plan-test-result-by-id res "r"))))
      ;; Re-review P2: Empty par inside seq preserves A-before-B barrier.
      (let* ((compiled (lispm-kernel/plan:compile-plan
                        '(:seq (:call :echo :id "a" :value 1)
                               (:par)
                               (:call :echo :id "b" :value 2))))
             (stats (lispm-kernel/plan:compiled-plan-stats compiled)))
        (is (= 2 (getf stats :waves))))
      ;; Re-review P2: External ref to conditional fallback output inside seq rejected.
      (signals lispm-kernel/plan:plan-type-error
        (lispm-kernel/plan:compile-plan
         '(:seq
           (:fallback (:perform :read-file :id "p" :path "blanks.txt")
                      (:call :echo :id "b" :value "alt"))
           (:call :echo :id "use" :value (:ref "b")))))
      ;; Regression: seq + dataflow cycles inside retry and fallback fail at compile time.
      (signals lispm-kernel/plan:plan-type-error
        (lispm-kernel/plan:compile-plan
         '(:retry (:max 2)
           (:seq (:call :echo :id "a" :value (:ref "b"))
                 (:call :echo :id "b" :value 1)))))
      (signals lispm-kernel/plan:plan-type-error
        (lispm-kernel/plan:compile-plan
         '(:fallback
           (:seq (:call :echo :id "a" :value (:ref "b"))
                 (:call :echo :id "b" :value 1))
           (:call :echo :id "ok" :value 2))))
      (signals lispm-kernel/plan:plan-type-error
        (lispm-kernel/plan:compile-plan
         '(:fallback
           (:call :echo :id "ok" :value 1)
           (:seq (:call :echo :id "a" :value (:ref "b"))
                 (:call :echo :id "b" :value 2)))))
      ;; Regression: :strict-par accepts transitive seq ordering and rejects conflicts inside fallback.
      (let* ((compiled (lispm-kernel/plan:compile-plan
                        '(:seq
                          (:perform :write-file :id "w1" :path "x.txt" :content "a")
                          (:call :echo :id "mid" :value 1)
                          (:perform :write-file :id "w2" :path "x.txt" :content "b"))
                        :root dir :strict-par t))
             (stats (lispm-kernel/plan:compiled-plan-stats compiled)))
        (is (= 3 (getf stats :waves))))
      (signals lispm-kernel/plan:plan-effect-error
        (lispm-kernel/plan:compile-plan
         '(:fallback
           (:par (:perform :write-file :id "w1" :path "x.txt" :content "a")
                 (:perform :write-file :id "w2" :path "x.txt" :content "b"))
           (:call :echo :id "b" :value "ok"))
         :root dir :strict-par t))
      ;; Regression: relative :root is applied once for resource, overlay, and staged patches.
      (let* ((compiled (lispm-kernel/plan:compile-plan
                        '(:perform :write-file :id "w" :path "x.txt" :content "hi")
                        :root "sub"))
             (sexp (lispm-kernel/plan:compiled-plan-to-sexp compiled))
             (item (first (getf (first (getf sexp :waves)) :items)))
             (res-path (getf item :resource)))
        (is (and (stringp res-path)
                 (search "/sub/x.txt" res-path)
                 (not (search "sub/sub/x.txt" res-path)))))
      (let ((res (lispm-kernel/plan:execute-plan
                  '(:pure
                    (:handle (:read-fs :overlay (("sub/x.txt" . "nested")
                                                 ("x.txt" . "rel-ok")))
                     (:handle (:write-fs :stage-patch)
                      (:seq
                       (:perform :read-file :id "r" :path "x.txt")
                       (:perform :write-file :id "w" :path "x.txt" :content (:ref "r"))))))
                  :root "sub")))
        (is (string= "rel-ok" (plan-test-result-by-id res "r")))
        (is (string= "sub/x.txt" (getf (first (getf res :staged-patches)) :path))))
      ;; Regression: overlay trailing newline aligns with disk read-forward-lines.
      (let ((res (lispm-kernel/plan:execute-plan
                  `(:pure
                    (:handle (:read-fs :overlay (("nl.txt" . ,(format nil "alpha~%"))))
                     (:perform :read-file :id "r" :path "nl.txt")))
                  :root dir)))
        (is (string= "alpha" (plan-test-result-by-id res "r"))))
      ;; Regression: duplicate invocation keys rejected at parse time.
      (signals lispm-kernel/plan:plan-syntax-error
        (lispm-kernel/plan:compile-plan
         '(:call :echo :value 1 :value (:ref "missing"))))
      ;; Regression: 120-item flat list does not trip wire depth limit; CJK UTF-8 counts wire bytes.
      (let* ((names (loop for i from 1 to 120 collect (format nil "f~D.txt" i)))
             (res (lispm-kernel/plan:execute-plan
                   `(:call :echo :id "l" :value ,names))))
        (is (= 120 (length (plan-test-result-by-id res "l"))))
        (is (< (lispm-kernel/plan::estimate-datum-bytes res lispm-kernel/plan::*plan-max-wire-bytes*)
               lispm-kernel/plan::*plan-max-wire-bytes*))
        (let ((cjk (make-string 1100000 :initial-element (code-char #x4E2D))))
          (is (> (lispm-kernel/plan::estimate-datum-bytes cjk lispm-kernel/plan::*plan-max-wire-bytes*)
                 lispm-kernel/plan::*plan-max-wire-bytes*))))
      ;; Regression: recovery-subplan dedup counts as :deduped, not :cache-hits.
      (let* ((res (lispm-kernel/plan:execute-plan
                   '(:retry (:max 2)
                     (:par (:call :echo :id "e1" :value "same")
                           (:call :echo :id "e2" :value "same")))
                   :use-cache nil))
             (stats (getf res :stats)))
        (is (= 0 (getf stats :cache-hits)))
        (is (= 1 (getf stats :deduped))))
      ;; Regression: pre-compiled plan rejects mismatched execution registry.
      (let* ((custom-reg (make-hash-table :test #'eq))
             (compiled (lispm-kernel/plan:compile-plan
                        '(:call :echo :id "e" :value 1))))
        (signals lispm-kernel/plan:plan-effect-error
          (lispm-kernel/plan:execute-plan compiled :registry custom-reg)))
      ;; Regression: strict-par barrier scheduling is independent of parallel branch order.
      (let ((p1 '(:par (:seq (:perform :write-file :id "w1" :path "a.txt" :content "a")
                             (:perform :read-file :id "r1" :path "b.txt"))
                       (:perform :write-file :id "w2" :path "c.txt" :content "c")))
            (p2 '(:par (:perform :write-file :id "w2" :path "c.txt" :content "c")
                       (:seq (:perform :write-file :id "w1" :path "a.txt" :content "a")
                             (:perform :read-file :id "r1" :path "b.txt")))))
        (let ((c1 (lispm-kernel/plan:compile-plan p1 :root dir :strict-par t))
              (c2 (lispm-kernel/plan:compile-plan p2 :root dir :strict-par t)))
          (is (= 2 (length (lispm-kernel/plan:compiled-plan-waves c1))))
          (is (= 2 (length (lispm-kernel/plan:compiled-plan-waves c2))))))
      ;; Regression: conflict-driven wave shift past a world barrier rechecks post-barrier FS conflicts.
      (let* ((p '(:par (:seq (:perform :run-shell :id "sh" :command "true")
                             (:perform :write-file :id "wa" :path "a.txt" :content "a"))
                       (:perform :read-file :id "rb" :path "b.txt")))
             (c (lispm-kernel/plan:compile-plan p :root dir)))
        (is (= 3 (length (lispm-kernel/plan:compiled-plan-waves c))))))))

(deftest algebraic-sandbox-enforces-roots-denies-symlinks-effects-and-staging ()
  (with-directory (outer)
    (let* ((outer-dir (uiop:ensure-directory-pathname outer))
           (ws (namestring (merge-pathnames "ws/" outer-dir)))
           (git-dir (namestring (merge-pathnames "ws/.git/" outer-dir)))
           (priv-dir (namestring (merge-pathnames "ws/private/" outer-dir)))
           (ok-file (namestring (merge-pathnames "ws/hello.txt" outer-dir)))
           (denied-file (namestring (merge-pathnames "ws/.git/config" outer-dir)))
           (priv-file (namestring (merge-pathnames "ws/private/secret.txt" outer-dir)))
           (outside-file (namestring (merge-pathnames "secret/token.txt" outer-dir)))
           (escape-link (namestring (merge-pathnames "ws/escape.txt" outer-dir)))
           (new-file (namestring (merge-pathnames "ws/new.txt" outer-dir)))
           (ro-file (namestring (merge-pathnames "ws/ro.txt" outer-dir)))
           (st-file (namestring (merge-pathnames "ws/st.txt" outer-dir))))
      (ensure-directories-exist ok-file)
      (ensure-directories-exist denied-file)
      (ensure-directories-exist priv-file)
      (ensure-directories-exist outside-file)
      (with-open-file (s ok-file :direction :output :if-exists :supersede) (write-string "hello-sandbox" s))
      (with-open-file (s denied-file :direction :output :if-exists :supersede) (write-string "git-secret" s))
      (with-open-file (s priv-file :direction :output :if-exists :supersede) (write-string "private-secret" s))
      (with-open-file (s outside-file :direction :output :if-exists :supersede) (write-string "outside-secret" s))
      (sb-posix:symlink outside-file escape-link)
      (let ((policy (lispm-kernel/plan:make-algebraic-sandbox
                     :root ws
                     :allowed-roots (list ws)
                     :deny-paths (list git-dir priv-dir)
                     :allow-effects '(:read-fs)
                     :stage-writes t)))
        ;; 1. In-root read + auto-staged write succeed under :allow-effects (:read-fs) + :stage-writes t.
        (let* ((res (lispm-kernel/plan:execute-plan
                     `(:seq (:perform :read-file :id "r1" :path ,ok-file)
                            (:perform :write-file :id "w1" :path ,new-file
                                      :content "staged-content"))
                     :root ws
                     :sandbox policy
                     :use-cache nil)))
          (is (eq t (getf res :ok)))
          (is (string= "hello-sandbox" (plan-test-result-by-id res "r1")))
          (is (= 1 (length (getf res :staged-patches))))
          (is (null (probe-file new-file))))
        ;; 2. Path outside :allowed-roots rejected with algebraic-sandbox-error.
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan
           `(:perform :read-file :id "bad-out" :path ,outside-file)
           :root ws :sandbox policy :use-cache nil))
        ;; 3. Symlink inside workspace pointing outside :allowed-roots rejected.
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan
           `(:perform :read-file :id "bad-link" :path ,escape-link)
           :root ws :sandbox policy :use-cache nil))
        ;; 4. Path matching :deny-paths (.git) rejected.
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan
           `(:perform :read-file :id "bad-git" :path ,denied-file)
           :root ws :sandbox policy :use-cache nil))
        ;; 5. Disallowed effect (:world) rejected statically before execution.
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan
           '(:perform :run-shell :id "sh" :command "echo nope")
           :root ws :sandbox policy :use-cache nil))
        ;; 6. Fallback cannot swallow algebraic-sandbox-error.
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan
           `(:fallback (:perform :read-file :id "p" :path ,outside-file)
                       (:call :echo :id "b" :value "bypassed"))
           :root ws :sandbox policy :use-cache nil))
        ;; 7. :search-files skips denied .git and escaping symlinks, only matching allowed files.
        (let* ((res (lispm-kernel/plan:execute-plan
                     `(:perform :search-files :id "s1" :path ,ws :pattern "secret|hello")
                     :root ws :sandbox policy :use-cache nil))
               (hits (plan-test-result-by-id res "s1")))
          (is (= 1 (length hits)))
          (is (search "hello.txt" (getf (first hits) :file))))
        ;; 8. Presets (:read-only, :staged, :workspace) + :world routing & fail-closed.
        (let ((ro (lispm-kernel/plan:make-algebraic-sandbox :root ws :preset :read-only))
              (st (lispm-kernel/plan:make-algebraic-sandbox :root ws :preset :staged))
              (ws-unrouted (lispm-kernel/plan:make-algebraic-sandbox :root ws :preset :workspace))
              (routed-calls '()))
          (signals lispm-kernel/plan:algebraic-sandbox-error
            (lispm-kernel/plan:execute-plan
             `(:perform :write-file :id "w-ro" :path ,ro-file :content "x")
             :root ws :sandbox ro :use-cache nil))
          (let ((st-res (lispm-kernel/plan:execute-plan
                         `(:perform :write-file :id "w-st" :path ,st-file :content "ok")
                         :root ws :sandbox st :use-cache nil)))
            (is (= 1 (length (getf st-res :staged-patches)))))
          ;; :workspace defaults :world-policy to :route; without a router it fails closed.
          (signals lispm-kernel/plan:algebraic-sandbox-error
            (lispm-kernel/plan:execute-plan
             '(:perform :run-shell :id "sh1" :command "echo hi")
             :root ws :sandbox ws-unrouted :use-cache nil))
          ;; With a :world-router (e.g. lispm-sandbox), :world routes through it cleanly.
          (let* ((ws-routed (lispm-kernel/plan:make-algebraic-sandbox
                             :root ws :preset :workspace
                             :world-router (lambda (op args sb)
                                             (push (list op (getf args :command)
                                                         (lispm-kernel/plan:algebraic-sandbox-policy-allowed-roots sb))
                                                   routed-calls)
                                             (list :exit 0 :stdout "routed-ok"))))
                 (r-res (lispm-kernel/plan:execute-plan
                         '(:perform :run-shell :id "sh2" :command "echo hi")
                         :root ws :sandbox ws-routed :use-cache nil)))
            (is (= 1 (length routed-calls)))
            (is (string= "routed-ok" (getf (plan-test-result-by-id r-res "sh2") :stdout)))))))))

(deftest algebraic-sandbox-codex-regressions ()
  (with-directory (outer)
    (let* ((outer-dir (uiop:ensure-directory-pathname outer))
           (ws (namestring (merge-pathnames "ws/" outer-dir)))
           (sub-dir (namestring (merge-pathnames "secret/sub/" outer-dir)))
           (secret-file (namestring (merge-pathnames "secret/token.txt" outer-dir)))
           (dir-link (namestring (merge-pathnames "ws/sublink" outer-dir))))
      (ensure-directories-exist (merge-pathnames "ws/ok.txt" outer-dir))
      (ensure-directories-exist sub-dir)
      (with-open-file (s secret-file :direction :output :if-exists :supersede)
        (write-string "top-secret" s))
      (sb-posix:symlink sub-dir dir-link)
      ;; 1. Symlink + `..' resolved in POSIX traversal order (symlink before `..').
      (let ((policy (lispm-kernel/plan:make-algebraic-sandbox :root ws :preset :read-only)))
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan
           `(:perform :read-file :id "r" :path ,(concatenate 'string dir-link "/../token.txt"))
           :root ws :sandbox policy :use-cache nil)))
      ;; 2. Precompiled plan with unhandled :write-fs rejected under :stage-writes t.
      (let* ((compiled (lispm-kernel/plan:compile-plan
                        `(:perform :write-file :id "w" :path ,(namestring (merge-pathnames "ws/x.txt" outer-dir)) :content "x")
                        :root ws))
             (staged-with-write (lispm-kernel/plan:make-algebraic-sandbox
                                 :root ws :allowed-roots (list ws)
                                 :allow-effects '(:read-fs :write-fs) :stage-writes t)))
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan compiled :root ws :sandbox staged-with-write :use-cache nil)))
      ;; 3. Dynamic :ref path checked BEFORE :stage-patch handler runs.
      (let ((staged (lispm-kernel/plan:make-algebraic-sandbox :root ws :preset :staged)))
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan
           `(:seq (:call :echo :id "p" :value ,secret-file)
                  (:perform :write-file :id "w" :path (:ref "p") :content "hijack"))
           :root ws :sandbox staged :use-cache nil)))
      ;; 4. Explicitly empty :allowed-roots nil is rejected by make-algebraic-sandbox.
      (signals lispm-kernel/plan:plan-validation-error
        (lispm-kernel/plan:make-algebraic-sandbox :root ws :allowed-roots nil))
      ;; 5. Routed :world bumps cache epoch even on success.
      (let* ((cache (lispm-kernel/plan:make-plan-cache))
             (epoch-before (lispm-kernel/plan::plan-cache-current-epoch cache))
             (routed (lispm-kernel/plan:make-algebraic-sandbox
                      :root ws :preset :workspace
                      :world-router (lambda (_op _args _sb)
                                      (declare (ignore _op _args _sb))
                                      (list :exit 0 :stdout "ok")))))
        (lispm-kernel/plan:execute-plan
         '(:perform :run-shell :id "sh" :command "true")
         :root ws :sandbox routed :cache cache :use-cache t)
        (is (> (lispm-kernel/plan::plan-cache-current-epoch cache) epoch-before)))
      ;; 6. Missing :world-router fails statically BEFORE earlier :write-file executor runs.
      (let ((wrote-p nil)
            (execs (make-hash-table :test #'eq))
            (ws-unrouted (lispm-kernel/plan:make-algebraic-sandbox :root ws :preset :workspace)))
        (setf (gethash :write-file execs)
              (lambda (_args) (declare (ignore _args)) (setf wrote-p t) t))
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan
           `(:seq (:perform :write-file :id "w" :path ,(namestring (merge-pathnames "ws/early.txt" outer-dir)) :content "x")
                  (:perform :run-shell :id "sh" :command "true"))
           :root ws :sandbox ws-unrouted :executors execs :use-cache nil))
        (is (null wrote-p)))
      ;; 7. Custom operator with (:prefix DIR) resource is validated against sandbox roots.
      (let ((reg (make-hash-table :test #'eq))
            (execs (make-hash-table :test #'eq))
            (policy (lispm-kernel/plan:make-algebraic-sandbox :root ws :preset :read-only)))
        (setf (gethash :scan-tree reg)
              (lispm-kernel/plan:make-op-spec
               :name :scan-tree
               :in-schema (list (lispm-kernel/plan:make-arg-spec :dir :string t))
               :out-type :string
               :effect :read-fs
               :resource-fn (lambda (args root)
                              (declare (ignore root))
                              (list :prefix (getf args :dir)))))
        (setf (gethash :scan-tree execs)
              (lambda (_args) (declare (ignore _args)) "scanned"))
        (let ((ok-res (lispm-kernel/plan:execute-plan
                       `(:perform :scan-tree :id "t1" :dir ,ws)
                       :root ws :registry reg :executors execs :sandbox policy :use-cache nil)))
          (is (string= "scanned" (plan-test-result-by-id ok-res "t1"))))
        (signals lispm-kernel/plan:algebraic-sandbox-error
          (lispm-kernel/plan:execute-plan
           `(:perform :scan-tree :id "t2" :dir ,sub-dir)
           :root ws :registry reg :executors execs :sandbox policy :use-cache nil))))))

(deftest plan-with-fs-id-cache-encapsulation ()
  "Exported `with-plan-fs-id-cache' manages dynamic cache binding, nesting, and single evaluation."
  (let ((fresh-evals 0))
    (is (null lispm-kernel/plan::*plan-fs-id-cache*))
    (lispm-kernel/plan:with-plan-fs-id-cache ()
      (let ((outer lispm-kernel/plan::*plan-fs-id-cache*))
        (is (hash-table-p outer))
        (setf (gethash :outer-marker outer) :present)
        ;; Default nesting reuses the outer cache table.
        (lispm-kernel/plan:with-plan-fs-id-cache ()
          (is (eq outer lispm-kernel/plan::*plan-fs-id-cache*))
          (is (eq :present (gethash :outer-marker lispm-kernel/plan::*plan-fs-id-cache*))))
        ;; :fresh t binds a distinct table and evaluates the :fresh form once.
        (lispm-kernel/plan:with-plan-fs-id-cache (:fresh (progn (incf fresh-evals) t))
          (is (hash-table-p lispm-kernel/plan::*plan-fs-id-cache*))
          (is (not (eq outer lispm-kernel/plan::*plan-fs-id-cache*)))
          (is (null (gethash :outer-marker lispm-kernel/plan::*plan-fs-id-cache*)))
          (setf (gethash :inner-marker lispm-kernel/plan::*plan-fs-id-cache*) :inner))
        ;; Outer cache is untouched after inner :fresh scope exits.
        (is (eq outer lispm-kernel/plan::*plan-fs-id-cache*))
        (is (null (gethash :inner-marker outer)))))
    (is (= 1 fresh-evals))
    (is (null lispm-kernel/plan::*plan-fs-id-cache*))))

(deftest plan-canonical-digest-root-independent ()
  "Pre-scheduling canonical AST digest is root-independent for FS paths and preserves literal strings."
  (let* ((p1 '(:par (:perform :read-file :id "r1" :path "a.txt")
                    (:call :echo :id "e1" :value "/tmp/fixture-a/literal")))
         (p2 '(:par (:perform :read-file :id "r1" :path "a.txt")
                    (:call :echo :id "e1" :value "/tmp/fixture-b/literal")))
         (c1 (lispm-kernel/plan:compiled-plan-to-sexp
              (lispm-kernel/plan:compile-plan p1 :root "/tmp/fixture-a")))
         (c2 (lispm-kernel/plan:compiled-plan-to-sexp
              (lispm-kernel/plan:compile-plan p1 :root "/tmp/fixture-b")))
         (c3 (lispm-kernel/plan:compiled-plan-to-sexp
              (lispm-kernel/plan:compile-plan p2 :root "/tmp/fixture-a")))
         (d1 (getf c1 :canonical-digest))
         (d2 (getf c2 :canonical-digest))
         (d3 (getf c3 :canonical-digest)))
    (is (stringp d1))
    (is (= 64 (length d1)))
    ;; Same plan under different roots has identical canonical AST digest.
    (is (string= d1 d2))
    ;; Non-path :echo literal string is NOT stripped by root prefix.
    (is (not (string= d1 d3)))
    ;; Distinct handler payloads produce distinct canonical AST digests.
    (let* ((hm1 (lispm-kernel/plan:compiled-plan-to-sexp
                 (lispm-kernel/plan:compile-plan
                  '(:handle (:read-fs :mock "val-1")
                            (:perform :read-file :id "r1" :path "a.txt"))
                  :root "/tmp/fixture-a")))
           (hm2 (lispm-kernel/plan:compiled-plan-to-sexp
                 (lispm-kernel/plan:compile-plan
                  '(:handle (:read-fs :mock "val-2")
                            (:perform :read-file :id "r1" :path "a.txt"))
                  :root "/tmp/fixture-a"))))
      (is (not (string= (getf hm1 :canonical-digest)
                        (getf hm2 :canonical-digest)))))))

(deftest plan-sandbox-allowed-ops-and-disallow-handlers ()
  "Sandbox `:allowed-ops' and `:disallow-handlers' enforce operator, handler, and narrowing laws."
  (let* ((policy (lispm-kernel/plan:parse-algebraic-sandbox
                  '(:preset :read-only
                    :allowed-ops (:read-file :stat-file)
                    :disallow-handlers t)
                  "/tmp"))
         (empty-ops (lispm-kernel/plan:parse-algebraic-sandbox
                     '(:preset :read-only :allowed-ops ())
                     "/tmp"))
         (ok-plan (lispm-kernel/plan:compile-plan
                   '(:perform :read-file :id "r1" :path "a.txt")
                   :root "/tmp"))
         (bad-op (lispm-kernel/plan:compile-plan
                  '(:perform :list-dir :id "l1" :path ".")
                  :root "/tmp"))
         (mock-plan (lispm-kernel/plan:compile-plan
                     '(:handle (:read-fs :mock "fake")
                               (:perform :read-file :id "m1" :path "a.txt"))
                     :root "/tmp"))
         (overlay-plan (lispm-kernel/plan:compile-plan
                        '(:handle (:read-fs :overlay (("a.txt" "spoofed")))
                                  (:perform :read-file :id "o1" :path "a.txt"))
                        :root "/tmp")))
    (is (eq ok-plan (lispm-kernel/plan:verify-algebraic-sandbox ok-plan policy)))
    (signals lispm-kernel/plan:algebraic-sandbox-error
      (lispm-kernel/plan:verify-algebraic-sandbox ok-plan empty-ops))
    (signals lispm-kernel/plan:algebraic-sandbox-error
      (lispm-kernel/plan:verify-algebraic-sandbox bad-op policy))
    (signals lispm-kernel/plan:algebraic-sandbox-error
      (lispm-kernel/plan:verify-algebraic-sandbox mock-plan policy))
    (signals lispm-kernel/plan:algebraic-sandbox-error
      (lispm-kernel/plan:verify-algebraic-sandbox overlay-plan policy))
    ;; Combining :stage-writes t and :disallow-handlers t fails cleanly at construction.
    (signals lispm-kernel/plan:plan-validation-error
      (lispm-kernel/plan:make-algebraic-sandbox
       :root "/tmp" :preset :staged :disallow-handlers t))
    ;; Narrowing intersects :allowed-ops and ORs :disallow-handlers.
    (let* ((p-a (lispm-kernel/plan:make-algebraic-sandbox
                 :root "/tmp" :preset :read-only :allowed-ops '(:read-file :stat-file)))
           (p-b (lispm-kernel/plan:make-algebraic-sandbox
                 :root "/tmp" :preset :read-only :allowed-ops '(:stat-file :list-dir)
                 :disallow-handlers t))
           (narrowed (lispm-kernel/plan::narrow-sandbox-policy p-a p-b)))
      (is (equal '(:stat-file) (lispm-kernel/plan::algebraic-sandbox-policy-allowed-ops narrowed)))
      (is (eq t (lispm-kernel/plan::algebraic-sandbox-policy-disallow-handlers narrowed))))))

(deftest plan-cache-lru-eviction ()
  "Bounded plan-cache evicts least-recently-used entries instead of flushing the entire table."
  ;; 1) Entry-count LRU: touching k1 via lookup keeps k1 and evicts k2 when k3 arrives.
  (let ((lispm-kernel/plan::*plan-cache-max-entries* 2)
        (lispm-kernel/plan::*plan-cache-max-bytes* 4096)
        (cache (lispm-kernel/plan::make-plan-cache))
        (spec (lispm-kernel/plan:find-op-spec :echo)))
    (let ((c1 (lispm-kernel/plan:make-plan-call "1" :echo '(:value "a")))
          (c2 (lispm-kernel/plan:make-plan-call "2" :echo '(:value "b")))
          (c3 (lispm-kernel/plan:make-plan-call "3" :echo '(:value "c"))))
      (lispm-kernel/plan::plan-cache-store cache c1 spec "a")
      (lispm-kernel/plan::plan-cache-store cache c2 spec "b")
      ;; Touch c1 so c2 becomes the least recently used entry.
      (multiple-value-bind (v hit) (lispm-kernel/plan::plan-cache-lookup cache c1 spec)
        (is (eq t hit))
        (is (equal "a" v)))
      ;; Inserting c3 must evict c2 only, preserving c1.
      (lispm-kernel/plan::plan-cache-store cache c3 spec "c")
      (multiple-value-bind (v1 h1) (lispm-kernel/plan::plan-cache-lookup cache c1 spec)
        (is (eq t h1))
        (is (equal "a" v1)))
      (multiple-value-bind (v2 h2) (lispm-kernel/plan::plan-cache-lookup cache c2 spec)
        (declare (ignore v2))
        (is (null h2)))
      (multiple-value-bind (v3 h3) (lispm-kernel/plan::plan-cache-lookup cache c3 spec)
        (is (eq t h3))
        (is (equal "c" v3)))))
  ;; 2) Byte-budget LRU + oversized item never wipes existing entries.
  (let ((lispm-kernel/plan::*plan-cache-max-entries* 10)
        (lispm-kernel/plan::*plan-cache-max-bytes* 300)
        (cache (lispm-kernel/plan::make-plan-cache)))
    (lispm-kernel/plan::plan-cache-store-entry
     cache :k1 (lispm-kernel/plan::make-cache-entry "v1" nil 0 120))
    (lispm-kernel/plan::plan-cache-store-entry
     cache :k2 (lispm-kernel/plan::make-cache-entry "v2" nil 0 120))
    ;; Storing :k3 (120 bytes) exceeds 300 -> evicts :k1 only, keeps :k2 and :k3 (240 bytes).
    (lispm-kernel/plan::plan-cache-store-entry
     cache :k3 (lispm-kernel/plan::make-cache-entry "v3" nil 0 120))
    (is (null (gethash :k1 (lispm-kernel/plan::plan-cache-entries cache))))
    (is (not (null (gethash :k2 (lispm-kernel/plan::plan-cache-entries cache)))))
    (is (not (null (gethash :k3 (lispm-kernel/plan::plan-cache-entries cache)))))
    (is (= 240 (lispm-kernel/plan::plan-cache-bytes cache)))
    ;; Oversized entry (> *plan-cache-max-bytes*) is skipped without evicting :k2/:k3.
    (lispm-kernel/plan::plan-cache-store-entry
     cache :huge (lispm-kernel/plan::make-cache-entry "big" nil 0 500))
    (is (null (gethash :huge (lispm-kernel/plan::plan-cache-entries cache))))
    (is (= 2 (hash-table-count (lispm-kernel/plan::plan-cache-entries cache))))
    (is (= 240 (lispm-kernel/plan::plan-cache-bytes cache)))))
