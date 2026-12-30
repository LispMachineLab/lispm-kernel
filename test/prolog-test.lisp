;;;; prolog-test.lisp --- Tests for the embedded Prolog engine and Org projector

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

(defun prolog-run-iso (rules query &key tabled auto-table (max-steps 100000) (max-depth 256) (max-solutions 1000) trace)
  (let ((counter (make-array 1 :element-type 'fixnum :initial-element 0)))
    (multiple-value-bind (clauses dirs) (lispm-kernel/prolog:parse-prolog-program rules counter)
      (let ((tlist (copy-list tabled)))
        (dolist (d dirs)
          (when (eq (first d) :table)
            (push (list (second d) (third d)) tlist)))
        (multiple-value-bind (goals vars) (lispm-kernel/prolog:parse-prolog-query query counter)
          (lispm-kernel/prolog:run-query
           (lispm-kernel/prolog:compile-program clauses :tabled tlist :auto-table auto-table)
           goals vars
           :max-steps max-steps
           :max-depth max-depth
           :max-solutions max-solutions
           :trace trace))))))

(defun binding-value (solution var-name)
  (second (assoc var-name (getf solution :bindings) :test #'string=)))

(deftest prolog-iso-syntax-and-builtins ()
  "Verify ISO Prolog parsing, lists [H|T], cut !, negation \\+, is/2, and findall/3."
  (let* ((rules "
           % list head/tail & arithmetic
           sum_list([], 0).
           sum_list([H|T], S) :- sum_list(T, S1), S is S1 + H.

           % cut & negation
           classify(N, neg) :- N < 0, !.
           classify(0, zero) :- !.
           classify(_, pos).

           item(a). item(b). item(c).
           blocked(b).
           active(X) :- item(X), \\+ blocked(X).
         ")
         (r-sum (prolog-run-iso rules "sum_list([10, 20, 12], Total)."))
         (r-cls (prolog-run-iso rules "classify(-5, A), classify(0, B), classify(7, C)."))
         (r-all (prolog-run-iso rules "findall(X, active(X), Xs).")))
    (is (eq :ok (getf r-sum :status)))
    (is (= 1 (getf r-sum :count)))
    (is (= 42 (binding-value (first (getf r-sum :solutions)) "Total")))
    (is (= 1 (getf r-cls :count)))
    (is (string= "neg" (binding-value (first (getf r-cls :solutions)) "A")))
    (is (string= "zero" (binding-value (first (getf r-cls :solutions)) "B")))
    (is (string= "pos" (binding-value (first (getf r-cls :solutions)) "C")))
    (is (equal '("a" "c") (binding-value (first (getf r-all :solutions)) "Xs")))))

(deftest prolog-sexp-dual-syntax ()
  "Verify native S-expression rules and queries execute identically to ISO Prolog."
  (let ((counter (make-array 1 :element-type 'fixnum :initial-element 0)))
    (multiple-value-bind (clauses dirs)
        (lispm-kernel/prolog:sexp-to-clauses
         '((:table :reach 2)
           (:fact (:edge "a" "b"))
           (:fact (:edge "b" "c"))
           (:fact (:edge "c" "a"))
           (:rule (:reach :?x :?y) (:edge :?x :?y))
           (:rule (:reach :?x :?y) (:reach :?x :?z) (:edge :?z :?y)))
         counter)
      (let ((tlist (loop for d in dirs when (eq (first d) :table) collect (list (second d) (third d)))))
        (multiple-value-bind (goals vars)
            (lispm-kernel/prolog:sexp-to-query '(:reach "a" :?to) counter)
          (let* ((prog (lispm-kernel/prolog:compile-program clauses :tabled tlist))
                 (res (lispm-kernel/prolog:run-query prog goals vars))
                 (targets (sort (mapcar (lambda (s) (binding-value s "TO"))
                                        (getf res :solutions))
                                #'string<)))
            (is (eq :ok (getf res :status)))
            (is (equal '("a" "b" "c") targets))))))))

(deftest prolog-static-check-diagnostics ()
  "Verify prolog-check detects syntax errors, singleton variables, and undefined predicates."
  (let ((bad-syn (lispm-kernel/prolog:check-prolog :rules "foo(X :- bar(X)."))
        (warnings (lispm-kernel/prolog:check-prolog
                   :rules "
                     good(X) :- heading(_, X, _, _, 'TODO').
                     warn_me(X, Unused) :- good(X), hedng(X).
                   ")))
    (is (not (getf bad-syn :ok)))
    (is (= 1 (length (getf bad-syn :errors))))
    (is (getf warnings :ok))
    (is (find :singleton-var (getf warnings :warnings) :key (lambda (w) (getf w :kind))))
    (is (find :undefined-predicate (getf warnings :warnings) :key (lambda (w) (getf w :kind))))))

(deftest prolog-tabling-prevents-left-recursion-loop ()
  "Verify SLG tabling terminates cleanly on left-recursive cyclic graphs."
  (let* ((rules "
           :- table path/2.
           edge(a, b).
           edge(b, c).
           edge(c, a).
           path(X, Y) :- path(X, Z), edge(Z, Y).
           path(X, Y) :- edge(X, Y).
         ")
         (res (prolog-run-iso rules "path(a, X)."))
         (xs (sort (mapcar (lambda (s) (binding-value s "X")) (getf res :solutions)) #'string<)))
    (is (eq :ok (getf res :status)))
    (is (equal '("a" "b" "c") xs))))

(deftest prolog-budgets-stop-non-terminating-queries ()
  "Verify :max-steps and :max-depth cleanly terminate infinite recursion."
  (let ((r-steps (prolog-run-iso "loop :- loop." "loop." :max-steps 50 :max-depth 500))
        (r-depth (prolog-run-iso "loop :- loop." "loop." :max-steps 5000 :max-depth 20))
        (r-sols (prolog-run-iso "nat(0). nat(s(X)) :- nat(X)." "nat(X)." :max-solutions 5)))
    (is (eq :budget-exceeded (getf r-steps :status)))
    (is (eq :max-steps (getf r-steps :reason)))
    (is (eq :ok (getf r-depth :status)))
    (is (= 0 (getf r-depth :count)))
    (is (eq :max-depth (getf r-depth :reason)))
    (is (eq :limit-reached (getf r-sols :status)))
    (is (= 5 (getf r-sols :count)))))

(deftest prolog-org-projection-and-scenarios ()
  "Verify Org projection, transitive dependency/cycle detection, Merkle staleness, and multi-agent conflicts."
  (let* ((tmp (temporary-directory))
         (store (format nil "~A/merkle-store" tmp))
         (repo (format nil "~A/repo" tmp)))
    (unwind-protect
        (progn
          (ensure-directories-exist (format nil "~A/src/" repo))
          ;; Create baseline Merkle commit
          (with-open-file (s (format nil "~A/src/auth.lisp" repo) :direction :output :if-exists :supersede)
            (write-string "(defun login () :v1)\n" s))
          (with-open-file (s (format nil "~A/src/clean.lisp" repo) :direction :output :if-exists :supersede)
            (write-string "(defun clean () :ok)\n" s))
          (let* ((st (lispm-kernel/merkle:open-merkle-store store))
                 (c1 (getf (lispm-kernel/merkle:snapshot-commit st repo :message "base") :commit)))
            ;; Modify auth.lisp and take second Merkle commit
            (with-open-file (s (format nil "~A/src/auth.lisp" repo) :direction :output :if-exists :supersede)
              (write-string "(defun login () :v2)\n" s))
            (let* ((c2 (getf (lispm-kernel/merkle:snapshot-commit st repo :parents (list c1) :message "edit") :commit))
                   (tasks-org "
* DONE Core schema :infra:
  :PROPERTIES:
  :ID: task-core
  :END:
* TODO Build login :auth:
  SCHEDULED: <2026-12-29 Tue 09:00>
  :PROPERTIES:
  :ID: task-login
  :DEPENDS: task-core
  :OWNER: agent-a
  :WORKSPACE: ws-auth
  :END:
  Touches [[file:src/auth.lisp][auth module]].
* TODO Deploy login
  :PROPERTIES:
  :ID: task-deploy
  :DEPENDS: task-login
  :APPROVAL: appr-1
  :END:
* TODO Cycle A
  :PROPERTIES:
  :ID: task-cyc-a
  :DEPENDS: task-cyc-b
  :END:
* TODO Cycle B
  :PROPERTIES:
  :ID: task-cyc-b
  :DEPENDS: task-cyc-a
  :END:
")
                   (memory-org "
* Auth design note :memory:
  :PROPERTIES:
  :ID: mem-auth
  :END:
  Linked to [[id:task-login]] and [[https://example.com/spec]].
* Unrelated note
  :PROPERTIES:
  :ID: mem-clean
  :END:
  Linked to [[file:src/clean.lisp]].
")
                   (blackboard-org "
* NEXT Refactor auth middleware
  :PROPERTIES:
  :ID: bb-1
  :OWNER: agent-b
  :WORKSPACE: ws-auth
  :END:
")
                   (inbox-org "
* WAITING Approve prod deploy
  :PROPERTIES:
  :ID: appr-1
  :END:
"))
              (lispm-kernel/prolog:clear-prolog-caches)
              (multiple-value-bind (org-facts _)
                  (lispm-kernel/prolog:project-org-workspace
                   (list (list :path "tasks.org" :text tasks-org)
                         (list :path "memory.org" :text memory-org)
                         (list :path "blackboard.org" :text blackboard-org)
                         (list :path "inbox.org" :text inbox-org))
                   :workspace "test-ws")
                (declare (ignore _))
                (let* ((merkle-facts (lispm-kernel/prolog:project-merkle-changes
                                      :merkle (list :store store :old-commit c1 :new-commit c2)))
                       (counter (make-array 1 :element-type 'fixnum :initial-element 0)))
                  (multiple-value-bind (prelude-clauses prelude-dirs)
                      (lispm-kernel/prolog:parse-prolog-program
                       (lispm-kernel/prolog:default-lispm-prelude) counter)
                    (let* ((tlist (loop for d in prelude-dirs
                                        when (eq (first d) :table)
                                          collect (list (second d) (third d))))
                           (prog (lispm-kernel/prolog:compile-program
                                  (append org-facts merkle-facts prelude-clauses)
                                  :tabled tlist)))
                      ;; 1. Actionable tasks: task-login (depends on DONE task-core), bb-1, appr-1;
                      ;;    excludes task-deploy (blocked by task-login) and task-cyc-a/b (cycle).
                      (multiple-value-bind (g1 v1)
                          (lispm-kernel/prolog:parse-prolog-query "actionable_task('tasks.org', Id, _)." counter)
                        (let* ((r1 (lispm-kernel/prolog:run-query prog g1 v1))
                               (ids (mapcar (lambda (s) (binding-value s "Id")) (getf r1 :solutions))))
                          (is (equal '("task-login") ids))))
                      ;; Cycle detection
                      (multiple-value-bind (gc vc)
                          (lispm-kernel/prolog:parse-prolog-query "dep_cycle(Id)." counter)
                        (let* ((rc (lispm-kernel/prolog:run-query prog gc vc))
                               (ids (sort (mapcar (lambda (s) (binding-value s "Id")) (getf rc :solutions))
                                          #'string<)))
                          (is (equal '("task-cyc-a" "task-cyc-b") ids))))
                      ;; 2. Merkle staleness propagation: task-login, task-deploy (via DEPENDS), mem-auth (via id link)
                      (multiple-value-bind (g2 v2)
                          (lispm-kernel/prolog:parse-prolog-query "stale_node(_, Id, _, 'src/auth.lisp')." counter)
                        (let* ((r2 (lispm-kernel/prolog:run-query prog g2 v2))
                               (ids (sort (remove-duplicates
                                           (mapcar (lambda (s) (binding-value s "Id")) (getf r2 :solutions))
                                           :test #'string=)
                                          #'string<)))
                          (is (equal '("mem-auth" "task-deploy" "task-login") ids))))
                      ;; 3. Multi-agent workspace conflict & approval wait chain
                      (multiple-value-bind (g3 v3)
                          (lispm-kernel/prolog:parse-prolog-query
                           "workspace_conflict(Ws, A1, Id1, A2, Id2)." counter)
                        (let ((r3 (lispm-kernel/prolog:run-query prog g3 v3)))
                          (is (= 1 (getf r3 :count)))
                          (is (string= "ws-auth" (binding-value (first (getf r3 :solutions)) "Ws")))
                          (is (string= "agent-a" (binding-value (first (getf r3 :solutions)) "A1")))
                          (is (string= "agent-b" (binding-value (first (getf r3 :solutions)) "A2")))))
                      (multiple-value-bind (g4 v4)
                          (lispm-kernel/prolog:parse-prolog-query
                           "waiting_approval(TaskId, ApprovalId)." counter)
                        (let ((r4 (lispm-kernel/prolog:run-query prog g4 v4)))
                          (is (= 1 (getf r4 :count)))
                          (is (string= "task-deploy" (binding-value (first (getf r4 :solutions)) "TaskId")))
                          (is (string= "appr-1" (binding-value (first (getf r4 :solutions)) "ApprovalId")))))
                      ;; 4. Proof explain on proved and failed queries
                      (multiple-value-bind (ge ve)
                          (lispm-kernel/prolog:parse-prolog-query "actionable_task('tasks.org', Id, _)." counter)
                        (let ((re (lispm-kernel/prolog:explain-query prog ge ve)))
                          (is (eq :proved (getf re :status)))
                          (is (listp (getf re :derivation)))))
                      (multiple-value-bind (gf vf)
                          (lispm-kernel/prolog:parse-prolog-query "actionable_task('tasks.org', 'task-deploy', _)." counter)
                        (let ((rf (lispm-kernel/prolog:explain-query prog gf vf)))
                          (is (eq :failed (getf rf :status)))
                          (is (consp (getf rf :failed-goals))))))))))))
      (delete-tree tmp))))

(deftest prolog-explain-and-org-blocks ()
  "Verify #+begin_src prolog extraction and timestamp epoch projection."
  (let ((org "
* TODO Milestone :release:
  DEADLINE: <2026-01-01 Thu 00:00>
  :PROPERTIES:
  :ID: m-1
  :END:
#+begin_src prolog
important(Id) :- tag(Id, release), timestamp(Id, deadline, E), E > 0.
#+end_src
"))
    (multiple-value-bind (facts blocks)
        (lispm-kernel/prolog:project-org-text "plan.org" org)
      (is (= 1 (length blocks)))
      (let ((counter (make-array 1 :element-type 'fixnum :initial-element 0)))
        (multiple-value-bind (rcls rdirs)
            (lispm-kernel/prolog:parse-prolog-program (getf (first blocks) :code) counter)
          (declare (ignore rdirs))
          (multiple-value-bind (goals vars)
              (lispm-kernel/prolog:parse-prolog-query "important(Id)." counter)
            (let* ((prog (lispm-kernel/prolog:compile-program (append facts rcls)))
                   (res (lispm-kernel/prolog:run-query prog goals vars :trace t)))
              (is (= 1 (getf res :count)))
              (is (string= "m-1" (binding-value (first (getf res :solutions)) "Id")))
              (is (listp (getf (first (getf res :solutions)) :trace))))))))))

(deftest prolog-soundness-and-regression-guards ()
  "Regression tests for occurs check, mutual tabling, backtracking undo, budgets, and link normalization."
  ;; 1. Occurs check prevents cyclic term loops
  (let ((res (prolog-run-iso "" "X = [a|X], length(X, N).")))
    (is (eq :ok (getf res :status)))
    (is (= 0 (getf res :count))))
  ;; 2. Mutually recursive tabled predicates reach shared fixpoint
  (let ((res (prolog-run-iso "
:- table p/1.
:- table q/1.
p(X) :- q(X).
p(a).
q(X) :- p(X).
" "p(X), q(Y).")))
    (is (= 1 (getf res :count)))
    (is (string= "a" (binding-value (first (getf res :solutions)) "X")))
    (is (string= "a" (binding-value (first (getf res :solutions)) "Y"))))
  ;; 3. Disequality undoes partial bindings on failed unification
  (let ((res (prolog-run-iso "" "f(X, a) \\= f(b, c), var(X).")))
    (is (= 1 (getf res :count))))
  ;; 4. Failed if-then-else condition restores bindings before else branch
  (let ((res (prolog-run-iso "" "(X = a, fail -> true ; X = b).")))
    (is (= 1 (getf res :count)))
    (is (string= "b" (binding-value (first (getf res :solutions)) "X"))))
  ;; 5. Depth exhaustion is not treated as proof of negation
  (let ((res (prolog-run-iso "loop :- loop." "\\+ loop." :max-depth 8)))
    (is (= 0 (getf res :count))))
  ;; 6. Step budget covers backtracking over large fact sets
  (let* ((facts (with-output-to-string (s)
                  (dotimes (i 200) (format s "item(i~D).~%" i))))
         (res (prolog-run-iso facts "findall(X, item(X), Xs)." :max-steps 10)))
    (is (eq :budget-exceeded (getf res :status))))
  ;; 7. Interleaved variable-headed clauses do not corrupt index buckets
  (let ((res (prolog-run-iso "
r(a, 1).
r(X, 2) :- X = b.
r(c, 3).
r(X, 4) :- X = a.
r(d, 5).
" "r(a, N).")))
    (is (equal '(1 4) (mapcar (lambda (s) (binding-value s "N")) (getf res :solutions)))))
  ;; 8. member/2 preserves caller variable identity on backtracking
  (let ((res (prolog-run-iso "" "member(a, [b, X]), X == a.")))
    (is (= 1 (getf res :count)))
    (is (string= "a" (binding-value (first (getf res :solutions)) "X"))))
  ;; 9. Running the same parsed query twice restores query variables
  (let* ((c1 (make-array 1 :element-type 'fixnum :initial-element 0))
         (c2 (make-array 1 :element-type 'fixnum :initial-element 0)))
    (multiple-value-bind (cls _)
        (lispm-kernel/prolog:parse-prolog-program "item(a). item(b)." c1)
      (declare (ignore _))
      (multiple-value-bind (goals vars)
          (lispm-kernel/prolog:parse-prolog-query "item(X)." c2)
        (let* ((prog (lispm-kernel/prolog:compile-program cls))
               (r1 (lispm-kernel/prolog:run-query prog goals vars))
               (r2 (lispm-kernel/prolog:run-query prog goals vars)))
          (is (= 2 (getf r1 :count)))
          (is (= 2 (getf r2 :count)))))))
  ;; 10. Org file link normalization + DEPENDS_ON support
  (multiple-value-bind (facts _)
      (lispm-kernel/prolog:project-org-text
       "notes/design.org"
       "
* DONE Base
  :PROPERTIES:
  :ID: t1
  :END:
  See [[file:../src/auth.lisp]].
* TODO Child
  :PROPERTIES:
  :ID: t2
  :DEPENDS_ON: t1
  :END:
  Also [[file:./local.el]].
")
    (declare (ignore _))
    (let* ((prelude (lispm-kernel/prolog::parsed-default-prelude))
           (changed (lispm-kernel/prolog:project-merkle-changes
                     :changed-files '("src/auth.lisp" "notes/local.el")))
           (prog (lispm-kernel/prolog:compile-program
                  (append facts changed (car prelude))
                  :tabled (cdr prelude)))
           (c (make-array 1 :element-type 'fixnum :initial-element 0)))
      (multiple-value-bind (goals vars)
          (lispm-kernel/prolog:parse-prolog-query "stale_node(_, t2, _, Path)." c)
        (let* ((res (lispm-kernel/prolog:run-query prog goals vars))
               (paths (sort (mapcar (lambda (s) (binding-value s "Path"))
                                    (getf res :solutions))
                            #'string<)))
          (is (equal '("notes/local.el" "src/auth.lisp") paths))))))
  ;; 11. Stratified negation completes lower-stratum tabled dependency first
  (let ((res (prolog-run-iso "
:- table p/0.
:- table q/1.
p :- \\+ (q(X), X = b).
q(X) :- q(Y), edge(Y, X).
q(a).
edge(a, b).
" "p.")))
    (is (= 0 (getf res :count))))
  ;; 12. Depth-limited table is re-evaluated when called with more depth budget
  (let ((res (prolog-run-iso "
:- table p/0.
deep :- p.
p :- true.
" "(deep ; p)." :max-depth 1)))
    (is (= 1 (getf res :count))))
  ;; 13. findall/3 rejects partial bag after depth exhaustion
  (let ((res (prolog-run-iso "
p(a).
p(b) :- true.
" "findall(X, p(X), [a])." :max-depth 1)))
    (is (= 0 (getf res :count))))
  ;; 14. Cut semantics preserved inside tabled predicates
  (let ((res (prolog-run-iso "
:- table pick/1.
pick(a) :- !.
pick(b).
" "pick(X).")))
    (is (equal '("a") (mapcar (lambda (s) (binding-value s "X")) (getf res :solutions)))))
  ;; 15. Hash-only projection cache miss rejects instead of reading unrelated disk path
  (lispm-kernel/prolog:clear-prolog-caches)
  (let ((signaled nil))
    (handler-case
        (lispm-kernel/prolog:project-org-workspace
         '((:path "Makefile" :hash "0000000000000000"))
         :workspace "test-hash-miss")
      (lispm-kernel/prolog:prolog-error () (setf signaled t)))
    (is signaled))
  ;; 16. Cuts inside helper predicates stay local during table evaluation
  (let ((res (prolog-run-iso "
:- table p/1.
p(a) :- helper.
p(b).
helper :- !.
" "p(X).")))
    (is (equal '("a" "b")
               (mapcar (lambda (s) (binding-value s "X")) (getf res :solutions)))))
  ;; 17. Unstratified negative recursion does not turn into a false proof
  (let ((res (prolog-run-iso "
:- table p/0.
p :- \\+ p.
" "\\+ p.")))
    (is (= 0 (getf res :count)))
    (is (eq :budget-exceeded (getf res :status)))
    (is (eq :non-stratified (getf res :reason))))
  ;; 18. Non-Prolog source blocks do not emit Org link facts
  (multiple-value-bind (facts _)
      (lispm-kernel/prolog:project-org-text
       "doc.org"
       "
* Note
  :PROPERTIES:
  :ID: n1
  :END:
#+begin_src emacs-lisp
;; [[file:src/example.el]]
#+end_src
")
    (declare (ignore _))
    (is (not (find-if (lambda (cl)
                        (string= "link" (lispm-kernel/prolog::pcompound-functor
                                         (lispm-kernel/prolog::pclause-head cl))))
                      facts))))
  ;; 19. Depth budget enforced even when reusing completed table from shallower branch
  (let ((res (prolog-run-iso "
:- table p/0.
p :- true.
deep :- p.
" "(p, fail ; deep)." :max-depth 1)))
    (is (= 0 (getf res :count)))
    (is (getf res :truncated)))
  ;; 20. Dynamic variable meta-calls connect SCCs in tabled programs
  (let ((res (prolog-run-iso "
:- table p/0.
:- table q/0.
p :- G = q, G.
p.
q :- p.
" "p, q.")))
    (is (= 1 (getf res :count))))
  ;; 21. Recursive cut depending on unfinished table is rejected cleanly
  (let ((res (prolog-run-iso "
:- table p/1.
:- table q/1.
p(X) :- q(X), !.
p(b).
q(a).
q(X) :- p(X), fail.
" "p(X).")))
    (is (eq :budget-exceeded (getf res :status)))
    (is (eq :non-stratified (getf res :reason))))
  ;; 22. Helper cut depending on unfinished table is rejected cleanly
  (let ((res (prolog-run-iso "
:- table p/1.
p(a) :- helper.
p(b).
helper :- p(b), !, fail.
helper.
" "p(a).")))
    (is (eq :budget-exceeded (getf res :status)))
    (is (eq :non-stratified (getf res :reason))))
  ;; 23. Cached derivation depth propagates into enclosing tables
  (let ((res (prolog-run-iso "
:- table p/0.
:- table q/0.
q :- true.
p :- q.
deep :- p.
" "(q, fail ; p, fail ; deep)." :max-depth 2)))
    (is (= 0 (getf res :count)))
    (is (getf res :truncated)))
  ;; 24. Recursive table consumption enforces per-answer derivation depth
  (let ((res (prolog-run-iso "
:- table p/1.
p(a).
p(X) :- p(Y), edge(Y, X).
edge(a, b).
edge(b, c).
" "p(X)." :max-depth 1)))
    (is (equal '("a" "b") (mapcar (lambda (s) (binding-value s "X")) (getf res :solutions))))
    (is (getf res :truncated)))
  ;; 25. Committed conditional over unfinished table is rejected cleanly
  (let ((res (prolog-run-iso "
:- table p/1.
p(a).
p(b).
p(c) :- (p(X) -> X = b).
" "p(Y).")))
    (is (eq :budget-exceeded (getf res :status)))
    (is (eq :non-stratified (getf res :reason))))
  ;; 26. Cuts inside variable meta-calls stay local (including in disjunctions)
  (let ((res (prolog-run-iso "
p(a) :- G = !, G.
p(b).
" "p(X).")))
    (is (equal '("a" "b") (mapcar (lambda (s) (binding-value s "X")) (getf res :solutions)))))
  (let ((res (prolog-run-iso "
p(a) :- G = !, (G ; fail).
p(b).
" "p(X).")))
    (is (equal '("a" "b") (mapcar (lambda (s) (binding-value s "X")) (getf res :solutions)))))
  ;; 27. Failed deep branch does not inflate recorded depth of shallow tabled answer
  (let ((res (prolog-run-iso "
:- table p/1.
deep :- true.
p(X) :- (deep, fail ; X = a).
p(b) :- p(Y), Y = a.
" "p(X)." :max-depth 2)))
    (is (equal '("a" "b") (mapcar (lambda (s) (binding-value s "X")) (getf res :solutions)))))
  ;; 28. In-progress table reached at shallower depth is re-evaluated
  (let ((res (prolog-run-iso "
:- table p/0.
:- table q/0.
p :- helper.
p :- q.
helper :- q.
q :- true.
q :- p, fail.
" "p." :max-depth 2)))
    (is (= 1 (getf res :count))))
  ;; 29. member/2 preserves branch depth across backtracking
  (let ((res (prolog-run-iso "
:- table p/1.
p(X) :- member(X, [a, b]).
p(c) :- p(Y), Y = b.
" "p(X)." :max-depth 1)))
    (is (equal '("a" "b") (mapcar (lambda (s) (binding-value s "X")) (getf res :solutions))))
    (is (getf res :truncated)))
  ;; 30. Variable meta-call stays opaque to if-then-else recognition
  (let ((res (prolog-run-iso "" "G = (true -> fail), (G ; true).")))
    (is (= 1 (getf res :count))))
  ;; 31. Conditional does not commit after a depth-pruned earlier branch
  (let ((res (prolog-run-iso "
p(a) :- true.
p(b).
" "(p(X) -> X = b ; fail)." :max-depth 1)))
    (is (= 0 (getf res :count)))
    (is (getf res :truncated)))
  ;; 32. Subquery depth propagates into tabled answer derivation depth
  (let ((res (prolog-run-iso "
:- table p/1.
p(a) :- \\+ fail.
p(b) :- p(X), X = a.
" "p(Y)." :max-depth 2)))
    (is (equal '("a") (mapcar (lambda (s) (binding-value s "Y")) (getf res :solutions))))
    (is (getf res :truncated)))
  ;; 33. Unary minus stays unary and chained non-associative operators are rejected
  (let ((res (prolog-run-iso "" "-X = (0 - X).")))
    (is (= 0 (getf res :count))))
  (let ((chk (lispm-kernel/prolog:check-prolog :query "X = Y = a.")))
    (is (not (getf chk :ok))))
  ;; 34. Depth pruning before/at a pending cut does not backtrack to emit a false proof
  (let ((res (prolog-run-iso "
p :- helper, !, fail.
p.
helper :- true.
" "p." :max-depth 1)))
    (is (= 0 (getf res :count)))
    (is (eq :budget-exceeded (getf res :status)))
    (is (eq :max-depth (getf res :reason))))
  (let ((res (prolog-run-iso "
outer :- p.
p :- !, fail.
p.
" "outer." :max-depth 1)))
    (is (= 0 (getf res :count)))
    (is (eq :budget-exceeded (getf res :status)))
    (is (eq :max-depth (getf res :reason))))
  ;; 35. Exponential shared-term DAG serialization and findall/occurs-check stay bounded
  (let ((res (prolog-run-iso "" "
X1 = f(a, a), X2 = f(X1, X1), X3 = f(X2, X2), X4 = f(X3, X3),
X5 = f(X4, X4), X6 = f(X5, X5), X7 = f(X6, X6), X8 = f(X7, X7),
X9 = f(X8, X8), X10 = f(X9, X9), X11 = f(X10, X10), X12 = f(X11, X11),
X13 = f(X12, X12), X14 = f(X13, X13), X15 = f(X14, X14), X16 = f(X15, X15),
X17 = f(X16, X16), X18 = f(X17, X17), X19 = f(X18, X18), X20 = f(X19, X19),
findall(X20, true, Bag).
")))
    (is (= 1 (getf res :count))))
  ;; 36. Depth-limited conditional before a pending cut does not backtrack to false proof
  (let ((res (prolog-run-iso "
p :- (true -> true), !, fail.
p.
" "p." :max-depth 1)))
    (is (= 0 (getf res :count)))
    (is (eq :budget-exceeded (getf res :status)))
    (is (eq :max-depth (getf res :reason))))
  ;; 37. Variable age preserved when unifying two free variables
  (let ((res (prolog-run-iso "" "X @< Y, X = Z, X @< Y.")))
    (is (= 1 (getf res :count))))
  ;; 38. Depth-pruned tabled call or conditional before/containing cut does not commit/backtrack falsely
  (let ((res (prolog-run-iso "
:- table q/0.
q :- true.
p :- q, !, fail.
p.
" "p." :max-depth 1)))
    (is (= 0 (getf res :count)))
    (is (eq :budget-exceeded (getf res :status)))
    (is (eq :max-depth (getf res :reason))))
  (let ((res (prolog-run-iso "
:- table q/1.
q(a) :- true.
q(b).
p(X) :- q(X), !.
" "p(X)." :max-depth 1)))
    (is (= 0 (getf res :count)))
    (is (eq :budget-exceeded (getf res :status))))
  (let ((res (prolog-run-iso "
p :- (true -> !, fail ; fail).
p.
" "p." :max-depth 1)))
    (is (= 0 (getf res :count)))
    (is (eq :budget-exceeded (getf res :status))))
  ;; 39. DAG arithmetic evaluation is memoized and bounded
  (let ((res (prolog-run-iso "" "
X1 = 1 + 1, X2 = X1 + X1, X3 = X2 + X2, X4 = X3 + X3, X5 = X4 + X4,
X6 = X5 + X5, X7 = X6 + X6, X8 = X7 + X7, X9 = X8 + X8, X10 = X9 + X9,
X11 = X10 + X10, X12 = X11 + X11, X13 = X12 + X12, X14 = X13 + X13,
X15 = X14 + X14, X16 = X15 + X15, X17 = X16 + X16, X18 = X17 + X17,
X19 = X18 + X18, X20 = X19 + X19, Y is X20.
")))
    (is (= 1 (getf res :count)))
    (is (= 1048576 (binding-value (first (getf res :solutions)) "Y"))))
  ;; 40. Per-operation depth exhaustion guard works even after earlier branch hit depth limit
  (let ((res (prolog-run-iso "
:- table q/0.
deep :- helper.
helper :- true.
p :- q, !, fail.
p.
q :- true.
" "(deep ; p)." :max-depth 1)))
    (is (= 0 (getf res :count)))
    (is (eq :budget-exceeded (getf res :status))))
  ;; 41. Tabled calls preserve caller variable age order for @<
  (let ((res (prolog-run-iso "
:- table older/2.
older(A, B) :- A @< B.
" "X @< Y, older(Y, X).")))
    (is (= 0 (getf res :count))))
  ;; 42. term-to-wire stops traversing wide compounds once node budget is exhausted
  (let* ((wide (apply #'lispm-kernel/prolog::make-pcompound
                      "wide" (make-list 50 :initial-element 1)))
         (lispm-kernel/prolog::*max-wire-term-nodes* 5)
         (wire (lispm-kernel/prolog:term-to-wire wide)))
    (is (eq :term (first wire)))
    (is (string= "wide" (second wire)))
    ;; 1 root + 4 args + 1 trailing (:truncated t) = 5 items max, never 50
    (is (<= (length (third wire)) 6))
    (is (equal '(:truncated t) (car (last (third wire))))))
  ;; 43. Arithmetic `/` requires exact integer division while `//` truncates
  (let ((r-exact (prolog-run-iso "" "X is 6 / 2."))
        (r-inexact (prolog-run-iso "" "X is 5 / 2."))
        (r-trunc (prolog-run-iso "" "X is 5 // 2.")))
    (is (= 1 (getf r-exact :count)))
    (is (= 3 (binding-value (first (getf r-exact :solutions)) "X")))
    (is (= 0 (getf r-inexact :count)))
    (is (= 1 (getf r-trunc :count)))
    (is (= 2 (binding-value (first (getf r-trunc :solutions)) "X"))))
  ;; 44. Relational append/3 supports unbound first list
  (let ((r-pre (prolog-run-iso "" "append(X, [b], [a, b])."))
        (r-all (prolog-run-iso "" "append(X, Y, [a, b]).")))
    (is (= 1 (getf r-pre :count)))
    (is (equal '("a") (binding-value (first (getf r-pre :solutions)) "X")))
    (is (= 3 (getf r-all :count))))
  ;; 45. goal-has-cut-p is DAG-safe (does not blow up on exponential shared goal)
  (let ((res (prolog-run-iso "deep :- deep." "
G0 = true, G1 = (G0, G0), G2 = (G1, G1), G3 = (G2, G2), G4 = (G3, G3),
G5 = (G4, G4), G6 = (G5, G5), G7 = (G6, G6), G8 = (G7, G7), G9 = (G8, G8),
G10 = (G9, G9), G11 = (G10, G10), G12 = (G11, G11), G13 = (G12, G12),
G14 = (G13, G13), G15 = (G14, G14), G16 = (G15, G15), G17 = (G16, G16),
G18 = (G17, G17), G19 = (G18, G18), G20 = (G19, G19),
(deep ; G20).
" :max-depth 2 :max-steps 500)))
    (is (eq :budget-exceeded (getf res :status))))
  ;; 46. Block comments immediately after clause terminator `.` parse cleanly
  (let ((res (prolog-run-iso "p(a)./* comment */ p(b)." "p(X).")))
    (is (= 2 (getf res :count))))
  ;; 47. BLOCKED/WAITING tasks are not actionable, and custom #+TODO open states block deps
  (let* ((org (format nil "#+TODO: TODO REVIEW | DONE~%~
* BLOCKED Await credentials~%:PROPERTIES:~%:ID: t-blk~%:END:~%~
* REVIEW Code review~%:PROPERTIES:~%:ID: t-rev~%:END:~%~
* TODO Ship feature~%:PROPERTIES:~%:ID: t-ship~%:DEPENDS: t-rev~%:END:~%"))
         (facts (lispm-kernel/prolog:project-org-text "tasks.org" org))
         (prelude (lispm-kernel/prolog:parse-prolog-program
                   lispm-kernel/prolog::*default-lispm-prelude-source*))
         (prog (lispm-kernel/prolog:compile-program (append facts prelude) :auto-table t)))
    (multiple-value-bind (goals qvars)
        (lispm-kernel/prolog:parse-prolog-query "actionable_task(_, Id, _).")
      (let ((res (lispm-kernel/prolog:run-query prog goals qvars)))
        (is (= 1 (getf res :count)))
        (is (equal "t-rev" (binding-value (first (getf res :solutions)) "Id"))))))
  ;; 48. Tabled failure depth is preserved on cache hit for enclosing negations
  (let ((res (prolog-run-iso "
:- table p/0.
:- table q/0.
q :- helper.
helper :- fail.
p :- \\+ q.
deep :- p.
" "(q ; p, fail ; deep)." :max-depth 4)))
    (is (= 0 (getf res :count)))
    (is (eq :max-depth (getf res :reason))))
  ;; 49. File-wide #+TODO directives apply to preceding headings and do not duplicate default TODOs
  (let* ((org (format nil "* REVIEW Design~%:PROPERTIES:~%:ID: t-rev~%:END:~%~
* TODO Ready~%:PROPERTIES:~%:ID: t-todo~%:END:~%~
#+TODO: TODO REVIEW | DONE~%"))
         (facts (lispm-kernel/prolog:project-org-text "tasks.org" org))
         (prelude (lispm-kernel/prolog:parse-prolog-program
                   lispm-kernel/prolog::*default-lispm-prelude-source*))
         (prog (lispm-kernel/prolog:compile-program (append facts prelude) :auto-table t)))
    (multiple-value-bind (goals qvars)
        (lispm-kernel/prolog:parse-prolog-query "actionable_task(_, Id, _).")
      (let ((res (lispm-kernel/prolog:run-query prog goals qvars)))
        (is (= 2 (getf res :count))))))
  ;; 50. Open-list member/2 and length/2 do not produce false negations
  (let ((r-mem (prolog-run-iso "" "member(a, [a|_])."))
        (r-nmem (prolog-run-iso "" "\\+ member(a, [a|_])."))
        (r-open-nmem (prolog-run-iso "" "\\+ member(b, [a|_])."))
        (r-len (prolog-run-iso "" "length(X, 2)."))
        (r-open-nlen (prolog-run-iso "" "\\+ length(X, N).")))
    (is (= 1 (getf r-mem :count)))
    (is (= 0 (getf r-nmem :count)))
    (is (= 0 (getf r-open-nmem :count)))
    (is (= 1 (getf r-len :count)))
    (is (= 0 (getf r-open-nlen :count))))
  ;; 51. Independent helper cut does not make an enclosing recursive table non-stratified
  (let ((res (prolog-run-iso "
:- table p/1.
p(a) :- helper.
p(X) :- p(X).
helper :- !.
" "p(X).")))
    (is (eq :ok (getf res :status)))
    (is (= 1 (getf res :count)))
    (is (equal "a" (binding-value (first (getf res :solutions)) "X"))))
  ;; 52. File-local #+TODO directive replaces defaults rather than keeping TODO active
  (let* ((org (format nil "#+TODO: IDEA | FINISHED~%~
* TODO Write documentation~%:PROPERTIES:~%:ID: t-plain~%:END:~%~
* IDEA Draft spec~%:PROPERTIES:~%:ID: t-idea~%:END:~%"))
         (facts (lispm-kernel/prolog:project-org-text "notes.org" org))
         (prelude (lispm-kernel/prolog:parse-prolog-program
                   lispm-kernel/prolog::*default-lispm-prelude-source*))
         (prog (lispm-kernel/prolog:compile-program (append facts prelude) :auto-table t)))
    (multiple-value-bind (goals qvars)
        (lispm-kernel/prolog:parse-prolog-query "actionable_task(_, Id, _).")
      (let ((res (lispm-kernel/prolog:run-query prog goals qvars)))
        (is (= 1 (getf res :count)))
        (is (equal "t-idea" (binding-value (first (getf res :solutions)) "Id"))))))
  ;; 53. Uninstantiated meta-calls do not produce false proofs in negation or conditionals
  (let ((r-neg (prolog-run-iso "" "\\+ G."))
        (r-ite (prolog-run-iso "" "(G -> fail ; true).")))
    (is (= 0 (getf r-neg :count)))
    (is (= 0 (getf r-ite :count))))
  ;; 54. Relational append/3 preserves solutions for improper result lists
  (let ((r-imp (prolog-run-iso "" "append(X, b, [a|b]).")))
    (is (= 1 (getf r-imp :count)))
    (is (equal '("a") (binding-value (first (getf r-imp :solutions)) "X"))))
  ;; 55. Org heading parser recognizes tabs after stars, TODO keywords, and before tags
  (let* ((org (format nil "*~CTODO~CTabbed task~C:work:~%:PROPERTIES:~%:ID: t-tab~%:END:~%"
                      #\Tab #\Tab #\Tab))
         (facts (lispm-kernel/prolog:project-org-text "tabs.org" org))
         (prog (lispm-kernel/prolog:compile-program facts)))
    (multiple-value-bind (goals qvars)
        (lispm-kernel/prolog:parse-prolog-query "heading('tabs.org', 't-tab', 1, Title, 'TODO'), tag('t-tab', 'work').")
      (let ((res (lispm-kernel/prolog:run-query prog goals qvars)))
        (is (= 1 (getf res :count)))
        (is (equal "Tabbed task" (binding-value (first (getf res :solutions)) "Title"))))))
  ;; 56. S-expression :table directive rejects non-integer or negative arity
  (let ((bad-str nil) (bad-neg nil))
    (handler-case (lispm-kernel/prolog:sexp-to-clauses '((:table :reach "2")))
      (lispm-kernel/prolog:prolog-syntax-error () (setf bad-str t)))
    (handler-case (lispm-kernel/prolog:sexp-to-clauses '((:table :reach -1)))
      (lispm-kernel/prolog:prolog-syntax-error () (setf bad-neg t)))
    (is bad-str)
    (is bad-neg))
  ;; 57. Non-callable goals and uninstantiated arithmetic do not produce false negations
  (let ((r-noncall (prolog-run-iso "" "G = 42, \\+ G."))
        (r-noncall-ite (prolog-run-iso "" "(42 -> fail ; true)."))
        (r-arith-neg (prolog-run-iso "" "\\+ (X > 0)."))
        (r-arith-ite (prolog-run-iso "" "(X > 0 -> fail ; true)."))
        (r-arith-valid (prolog-run-iso "" "\\+ (1 > 2).")))
    (is (= 0 (getf r-noncall :count)))
    (is (= 0 (getf r-noncall-ite :count)))
    (is (= 0 (getf r-arith-neg :count)))
    (is (= 0 (getf r-arith-ite :count)))
    (is (= 1 (getf r-arith-valid :count))))
  ;; 58. Org comment blocks are excluded from facts/rules and tab-separated prolog headers work
  (let* ((org (format nil "* TODO Active~%:PROPERTIES:~%:ID: t-1~%:END:~%~
#+begin_comment~%[[file:obsolete.el]]~%#+begin_src prolog~%ignored(1).~%#+end_src~%#+end_comment~%~
#+begin_src~Cprolog~%kept(2).~%#+end_src~%" #\Tab)))
    (multiple-value-bind (facts blocks) (lispm-kernel/prolog:project-org-text "c.org" org)
      (let ((prog (lispm-kernel/prolog:compile-program facts)))
        (multiple-value-bind (goals qvars)
            (lispm-kernel/prolog:parse-prolog-query "link('t-1', file, _).")
          (is (= 0 (getf (lispm-kernel/prolog:run-query prog goals qvars) :count)))))
      (is (= 1 (length blocks)))
      (is (string= "kept(2)." (getf (first blocks) :code)))))
  ;; 59. Nonmatching cut clauses do not mark recursive tables non-stratified
  (let ((res (prolog-run-iso "
:- table p/1.
p(a) :- p(a).
p(a).
p(b) :- !.
" "p(a).")))
    (is (eq :ok (getf res :status)))
    (is (= 1 (getf res :count))))
  ;; 60. Ordinary `# ...` Org comment lines do not emit links or timestamps
  (let* ((org (format nil "* TODO Active~%:PROPERTIES:~%:ID: t-c~%:END:~%~
# [[file:obsolete.lisp]]~%[[file:real.lisp]]~%"))
         (facts (lispm-kernel/prolog:project-org-text "c2.org" org))
         (prog (lispm-kernel/prolog:compile-program facts)))
    (multiple-value-bind (goals qvars)
        (lispm-kernel/prolog:parse-prolog-query "link('t-c', file, Path).")
      (let ((res (lispm-kernel/prolog:run-query prog goals qvars)))
        (is (= 1 (getf res :count)))
        (is (equal "real.lisp" (binding-value (first (getf res :solutions)) "Path"))))))
  ;; 61. Failed unification undoes partial bindings before recording failure diagnostics
  (let* ((prog (lispm-kernel/prolog:compile-program
                (lispm-kernel/prolog:parse-prolog-program "p(a, b)."))))
    (multiple-value-bind (goals qvars)
        (lispm-kernel/prolog:parse-prolog-query "p(X, c).")
      (let* ((exp (lispm-kernel/prolog:explain-query prog goals qvars))
             (fg (first (getf exp :failed-goals))))
        (is (eq :failed (getf exp :status)))
        (is (not (search "p(a," (getf fg :goal)))))))
  ;; 62. Forward append/3 doubling is bounded by list/step budgets
  (let ((res (prolog-run-iso "" "
X0 = [a], append(X0, X0, X1), append(X1, X1, X2), append(X2, X2, X3),
append(X3, X3, X4), append(X4, X4, X5), append(X5, X5, X6), append(X6, X6, X7),
append(X7, X7, X8), append(X8, X8, X9), append(X9, X9, X10), append(X10, X10, X11),
append(X11, X11, X12), append(X12, X12, X13), append(X13, X13, X14).
" :max-steps 2000)))
    (is (eq :budget-exceeded (getf res :status))))
  ;; 63. Quoted atom 'table' parses as a regular zero-arity atom, not directive operator
  (let ((res (prolog-run-iso "'table'." "'table'.")))
    (is (= 1 (getf res :count))))
  ;; 64. Failed builtin unification undoes partial bindings before recording failure
  (let* ((prog (lispm-kernel/prolog:compile-program nil)))
    (multiple-value-bind (goals qvars)
        (lispm-kernel/prolog:parse-prolog-query "f(X, a) = f(b, c).")
      (let* ((exp (lispm-kernel/prolog:explain-query prog goals qvars))
             (fg (first (getf exp :failed-goals))))
        (is (eq :failed (getf exp :status)))
        (is (not (search "f(b, a)" (getf fg :goal)))))))
  ;; 65. Org `* COMMENT ...` subtrees are excluded from facts and embedded rules
  (let* ((org (format nil "* COMMENT Disabled~%** TODO Old task~%:PROPERTIES:~%:ID: t-old~%:END:~%~
#+begin_src prolog~%disabled_rule(1).~%#+end_src~%~
* TODO Live task~%:PROPERTIES:~%:ID: t-live~%:END:~%")))
    (multiple-value-bind (facts blocks) (lispm-kernel/prolog:project-org-text "sub.org" org)
      (let ((prog (lispm-kernel/prolog:compile-program facts)))
        (multiple-value-bind (goals qvars)
            (lispm-kernel/prolog:parse-prolog-query "heading('sub.org', Id, _, _, _).")
          (let ((res (lispm-kernel/prolog:run-query prog goals qvars)))
            (is (= 1 (getf res :count)))
            (is (equal "t-live" (binding-value (first (getf res :solutions)) "Id"))))))
      (is (= 0 (length blocks)))))
  ;; 66. COMMENT subtrees do not apply #+TODO directives to the rest of the file
  (let* ((org (format nil "* COMMENT Disabled~%#+TODO: IDEA | FINISHED~%* TODO Live~%:PROPERTIES:~%:ID: t-live~%:END:~%"))
         (facts (lispm-kernel/prolog:project-org-text "cmt.org" org))
         (prelude (lispm-kernel/prolog:parse-prolog-program
                   lispm-kernel/prolog::*default-lispm-prelude-source*))
         (prog (lispm-kernel/prolog:compile-program (append facts prelude) :auto-table t)))
    (multiple-value-bind (goals qvars)
        (lispm-kernel/prolog:parse-prolog-query "actionable_task(_, Id, _).")
      (let ((res (lispm-kernel/prolog:run-query prog goals qvars)))
        (is (= 1 (getf res :count)))
        (is (equal "t-live" (binding-value (first (getf res :solutions)) "Id"))))))
  ;; 67. Unbound string builtins do not produce false negations
  (let ((r1 (prolog-run-iso "" "\\+ string_prefix(X, abc)."))
        (r2 (prolog-run-iso "" "\\+ split_tokens(X, [a]).")))
    (is (= 0 (getf r1 :count)))
    (is (= 0 (getf r2 :count))))
  ;; 68. Named underscore-prefixed query variables are preserved in bindings
  (let ((res (prolog-run-iso "p(a)." "p(_Result).")))
    (is (= 1 (getf res :count)))
    (is (equal "a" (binding-value (first (getf res :solutions)) "_Result"))))
  ;; 69. Org #+begin_example blocks are excluded from links and Prolog rules
  (let* ((org (format nil "* TODO Doc~%:PROPERTIES:~%:ID: t-doc~%:END:~%~
#+begin_example~%[[file:example.el]]~%#+begin_src prolog~%doc_rule(1).~%#+end_src~%#+end_example~%")))
    (multiple-value-bind (facts blocks) (lispm-kernel/prolog:project-org-text "ex.org" org)
      (let ((prog (lispm-kernel/prolog:compile-program facts)))
        (multiple-value-bind (goals qvars)
            (lispm-kernel/prolog:parse-prolog-query "link('t-doc', file, _).")
          (is (= 0 (getf (lispm-kernel/prolog:run-query prog goals qvars) :count)))))
      (is (= 0 (length blocks)))))
  ;; 70. Unterminated :PROPERTIES: drawer recovers cleanly at the next heading
  (let* ((org (format nil "* TODO First~%:PROPERTIES:~%:ID: t-1~%* TODO Second~%:PROPERTIES:~%:ID: t-2~%:END:~%"))
         (facts (lispm-kernel/prolog:project-org-text "unterm.org" org))
         (prog (lispm-kernel/prolog:compile-program facts)))
    (multiple-value-bind (goals qvars)
        (lispm-kernel/prolog:parse-prolog-query "heading('unterm.org', Id, _, _, 'TODO').")
      (let ((res (lispm-kernel/prolog:run-query prog goals qvars)))
        (is (= 2 (getf res :count))))))
  ;; 71. Depth-limited reevaluation preserves recursive tabling instead of looping
  (let ((res (prolog-run-iso "
:- table p/0.
p :- p.
p.
p :- d1.
d1 :- d2.
d2 :- d3.
d3 :- fail.
w :- p.
" "(p, fail ; w)." :max-depth 4 :max-steps 5000)))
    (is (= 1 (getf res :count)))
    (is (not (eq :budget-exceeded (getf res :status)))))
  ;; 72. Parenthesized multi-predicate :- table (p/1, q/1). directives are parsed
  (let ((res (prolog-run-iso "
:- table (p/1, q/1).
p(X) :- q(X).
p(a).
q(X) :- p(X).
" "p(X).")))
    (is (= 1 (getf res :count)))
    (is (equal "a" (binding-value (first (getf res :solutions)) "X")))))
