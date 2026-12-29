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

(defun program-cache-get (cache-key)
  "Retrieve CACHE-KEY from `*program-cache*' and promote it to most-recent."
  (when cache-key
    (sb-thread:with-mutex (*org-cache-lock*)
      (let ((prog (gethash cache-key *program-cache*)))
        (when prog
          (setf *program-cache-lru*
                (cons cache-key (delete cache-key *program-cache-lru* :test #'equal))))
        prog))))

(defun program-cache-put (cache-key compiled)
  "Store COMPILED under CACHE-KEY in `*program-cache*', evicting only the LRU entry at capacity."
  (when cache-key
    (sb-thread:with-mutex (*org-cache-lock*)
      (setf *program-cache-lru*
            (cons cache-key (delete cache-key *program-cache-lru* :test #'equal)))
      (setf (gethash cache-key *program-cache*) compiled)
      (when (> (hash-table-count *program-cache*) 16)
        (let ((oldest (car (last *program-cache-lru*))))
          (when oldest
            (remhash oldest *program-cache*)
            (setf *program-cache-lru* (butlast *program-cache-lru*)))))))
  compiled)

(defun collect-program-clauses-and-tabled
    (workspace files merkle changed-files rules rules-sexp table prelude include-org-blocks counter)
  "Collect clauses and tabled specs from workspace files, Merkle diff, prelude, and user rules.
Return `(VALUES CLAUSES TABLED)'."
  (let* ((head (list nil))
         (tail head)
         (tabled '()))
    (flet ((append-clauses! (cls)
             (when cls
               (setf (cdr tail) cls
                     tail (last cls))))
           (collect-table-dirs (dirs)
             (dolist (d dirs)
               (when (eq (first d) :table)
                 (push (list (second d) (third d)) tabled)))))
      (when files
        (multiple-value-bind (org-facts org-blocks)
            (project-org-workspace files :workspace workspace)
          (append-clauses! org-facts)
          (when include-org-blocks
            (dolist (blk org-blocks)
              (multiple-value-bind (bcls bdirs) (parse-prolog-program (getf blk :code) counter)
                (append-clauses! bcls)
                (collect-table-dirs bdirs))))))
      (when (or changed-files merkle)
        (append-clauses! (project-merkle-changes :changed-files changed-files :merkle merkle)))
      (when prelude
        (let ((pair (parsed-default-prelude)))
          (append-clauses! (copy-list (car pair)))
          (dolist (ts (cdr pair)) (push ts tabled))))
      (when (and (stringp rules) (plusp (length (trim-ws rules))))
        (multiple-value-bind (rcls rdirs) (parse-prolog-program rules counter)
          (append-clauses! rcls)
          (collect-table-dirs rdirs)))
      (when rules-sexp
        (multiple-value-bind (scls sdirs) (sexp-to-clauses rules-sexp counter)
          (append-clauses! scls)
          (collect-table-dirs sdirs)))
      (dolist (spec table) (push spec tabled)))
    (values (cdr head) tabled)))

(defun assemble-program-and-query (input)
  "Parse workspace files, Merkle changes, rules, and query from RPC INPUT plist.
Return (VALUES PROGRAM GOALS NAMED-VARS)."
  (destructuring-bind (&key (workspace :default) files merkle changed-files
                            rules rules-sexp query query-sexp
                            table auto-table prelude include-org-blocks
                            max-steps max-depth max-solutions trace stream)
      input
    (declare (ignore max-steps max-depth max-solutions trace stream))
    (let* ((counter (make-array 1 :element-type 'fixnum :initial-element 0))
           (cache-key (compute-program-cache-key workspace files merkle changed-files
                                                 rules rules-sexp table auto-table
                                                 prelude include-org-blocks))
           (cached-prog (program-cache-get cache-key))
           (program
             (progn
               (when (and cached-prog files)
                 (validate-org-workspace files :workspace workspace))
               (or cached-prog
                   (multiple-value-bind (clauses tabled)
                       (collect-program-clauses-and-tabled
                        workspace files merkle changed-files rules rules-sexp
                        table prelude include-org-blocks counter)
                     (program-cache-put
                      cache-key
                      (compile-program clauses :tabled tabled
                                               :auto-table (and auto-table t))))))))
      (multiple-value-bind (goals named-vars)
          (cond
            ((and (stringp query) (plusp (length (trim-ws query))))
             (parse-prolog-query query counter))
            (query-sexp (sexp-to-query query-sexp counter))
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
  "Execute a bounded Prolog query over projected Org/Merkle facts.
Streams solutions via `emit' unless `:stream' is explicitly NIL."
  (with-prolog-job
    (let ((max-steps (or (getf input :max-steps) *default-max-steps*))
          (max-depth (or (getf input :max-depth) *default-max-depth*))
          (max-solutions (or (getf input :max-solutions) *default-max-solutions*))
          (trace (and (getf input :trace) t))
          (stream-p (getf input :stream t)))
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
                                  :on-solution (when stream-p (lambda (sol) (emit sol))))))
          (let ((base (list :status (getf summary :status)
                            :reason (getf summary :reason)
                            :count (getf summary :count)
                            :steps (getf summary :steps)
                            :max-depth-seen (getf summary :max-depth-seen)
                            :truncated (getf summary :truncated))))
            (if stream-p
                base
                (append base (list :solutions (getf summary :solutions))))))))))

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
