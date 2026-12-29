;;;; jobs.lisp --- Kernel RPC jobs exposing the embedded Prolog engine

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

;;; Minimal RPC boundary registering `prolog-check', `prolog-query', and
;;; `prolog-explain' on the LispM kernel.

(in-package #:lispm-kernel/prolog)

(defmacro with-prolog-job (&body body)
  "Translate `prolog-error' conditions into protocol `job-error'."
  `(handler-case
       (progn ,@body)
     (prolog-error (c)
       (job-error "~A" (prolog-error-message c)))))

(defun compute-program-cache-key (workspace files merkle changed-files
                                  rules rules-sexp table auto-table
                                  prelude include-org-blocks)
  "Return a deterministic cache key for compiled `pprogram', or NIL if uncacheable."
  (when (and (null merkle)
             (every (lambda (spec)
                      (and (listp spec) (stringp (getf spec :path)) (stringp (getf spec :hash))))
                    files))
    (list (or workspace :default)
          (mapcar (lambda (s) (cons (getf s :path) (getf s :hash))) files)
          changed-files
          (when (stringp rules)
            (sha256-hex (sb-ext:string-to-octets rules :external-format :utf-8)))
          rules-sexp
          table
          (and auto-table t)
          (and prelude t)
          (and include-org-blocks t))))

(defun assemble-program-and-query (input)
  "Parse workspace files, Merkle changes, rules, and query from RPC INPUT plist.
Return (VALUES PROGRAM GOALS NAMED-VARS)."
  (destructuring-bind (&key (workspace :default) files merkle changed-files
                            rules rules-sexp query query-sexp
                            table auto-table prelude include-org-blocks
                            max-steps max-depth max-solutions trace)
      input
    (declare (ignore max-steps max-depth max-solutions trace))
    (let* ((counter (make-array 1 :element-type 'fixnum :initial-element 0))
           (cache-key (compute-program-cache-key workspace files merkle changed-files
                                                 rules rules-sexp table auto-table
                                                 prelude include-org-blocks))
           (cached-prog (when cache-key
                          (sb-thread:with-mutex (*org-cache-lock*)
                            (gethash cache-key *program-cache*))))
           (program
             (progn
               ;; Always validate inline text hashes and keep projection cache populated
               ;; even when reusing a compiled program.
               (when (and cached-prog files)
                 (project-org-workspace files :workspace workspace))
               (or cached-prog
                 (let ((clauses '())
                       (tabled '()))
                   ;; 1. Project Org files incrementally
                   (when files
                     (multiple-value-bind (org-facts org-blocks)
                         (project-org-workspace files :workspace workspace)
                       (setf clauses (nconc clauses org-facts))
                       (when include-org-blocks
                         (dolist (blk org-blocks)
                           (multiple-value-bind (bcls bdirs)
                               (parse-prolog-program (getf blk :code) counter)
                             (setf clauses (nconc clauses bcls))
                             (dolist (d bdirs)
                               (when (eq (first d) :table)
                                 (push (list (second d) (third d)) tabled))))))))
                   ;; 2. Project Merkle file_changed/1 facts
                   (when (or changed-files merkle)
                     (setf clauses (nconc clauses
                                          (project-merkle-changes :changed-files changed-files
                                                                  :merkle merkle))))
                   ;; 3. Optional standard LispM prelude (pre-parsed cache)
                   (when prelude
                     (let ((pair (parsed-default-prelude)))
                       (setf clauses (nconc clauses (copy-list (car pair))))
                       (dolist (ts (cdr pair))
                         (push ts tabled))))
                   ;; 4. User ISO Prolog rules
                   (when (and (stringp rules) (plusp (length (trim-ws rules))))
                     (multiple-value-bind (rcls rdirs) (parse-prolog-program rules counter)
                       (setf clauses (nconc clauses rcls))
                       (dolist (d rdirs)
                         (when (eq (first d) :table)
                           (push (list (second d) (third d)) tabled)))))
                   ;; 5. User S-expression rules
                   (when rules-sexp
                     (multiple-value-bind (scls sdirs) (sexp-to-clauses rules-sexp counter)
                       (setf clauses (nconc clauses scls))
                       (dolist (d sdirs)
                         (when (eq (first d) :table)
                           (push (list (second d) (third d)) tabled)))))
                   ;; 6. Explicit tabled specs
                   (dolist (spec table)
                     (push spec tabled))
                   (let ((compiled (compile-program clauses :tabled tabled :auto-table (and auto-table t))))
                     (when cache-key
                       (sb-thread:with-mutex (*org-cache-lock*)
                         (when (>= (hash-table-count *program-cache*) 16)
                           (clrhash *program-cache*))
                         (setf (gethash cache-key *program-cache*) compiled)))
                       compiled))))))
      ;; 7. Parse query (ISO text or S-expr)
      (multiple-value-bind (goals named-vars)
          (cond
            ((and (stringp query) (plusp (length (trim-ws query))))
             (parse-prolog-query query counter))
            (query-sexp
             (sexp-to-query query-sexp counter))
            (t (signal-prolog-error "Prolog query requires :query or :query-sexp")))
        (values program goals named-vars)))))

(define-job (prolog-check :class :cpu) (input)
  "Run syntax and static checks (singleton variables, undefined predicates) on Prolog rules/query."
  (with-prolog-job
    (destructuring-bind (&key rules rules-sexp query query-sexp known-predicates prelude) input
      (let ((extra-known (copy-list known-predicates)))
        (when prelude
          (dolist (cl (car (parsed-default-prelude)))
            (let ((k (term-pred-key (pclause-head cl))))
              (when k
                (pushnew (list (car k) (cdr k)) extra-known :test #'equal)))))
        (check-prolog :rules rules
                      :rules-sexp rules-sexp
                      :query query
                      :query-sexp query-sexp
                      :known-predicates extra-known)))))

(define-job (prolog-query :class :io) (input)
  "Execute a bounded Prolog query over projected Org/Merkle facts, streaming solutions via `emit'."
  (with-prolog-job
    (let ((max-steps (or (getf input :max-steps) *default-max-steps*))
          (max-depth (or (getf input :max-depth) *default-max-depth*))
          (max-solutions (or (getf input :max-solutions) *default-max-solutions*))
          (trace (and (getf input :trace) t)))
      (check-type max-steps (integer 1 100000000))
      (check-type max-depth (integer 1 10000))
      (check-type max-solutions (integer 1 1000000))
      (multiple-value-bind (program goals named-vars)
          (assemble-program-and-query input)
        (let ((summary (run-query program goals named-vars
                                  :max-steps max-steps
                                  :max-depth max-depth
                                  :max-solutions max-solutions
                                  :trace trace
                                  :on-solution (lambda (sol) (emit sol)))))
          (list :status (getf summary :status)
                :reason (getf summary :reason)
                :count (getf summary :count)
                :steps (getf summary :steps)
                :max-depth-seen (getf summary :max-depth-seen)
                :truncated (getf summary :truncated)))))))

(define-job (prolog-explain :class :io) (input)
  "Return structured derivation tree or failing goals for a Prolog query."
  (with-prolog-job
    (let ((max-steps (or (getf input :max-steps) *default-max-steps*))
          (max-depth (or (getf input :max-depth) *default-max-depth*)))
      (check-type max-steps (integer 1 100000000))
      (check-type max-depth (integer 1 10000))
      (multiple-value-bind (program goals named-vars)
          (assemble-program-and-query input)
        (explain-query program goals named-vars
                       :max-steps max-steps
                       :max-depth max-depth)))))
