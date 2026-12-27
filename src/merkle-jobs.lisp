;;;; merkle-jobs.lisp --- Kernel RPC jobs exposing the native Merkle tree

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

;;; Thin RPC boundary registering `:merkle-*' jobs on the LispM kernel.
;;; Maps structured `merkle-error' conditions into protocol `job-error'.

(in-package #:lispm-kernel/merkle)

(defmacro with-merkle-job ((store-var store-dir) &body body)
  "Open STORE-DIR as STORE-VAR and translate `merkle-error' to `job-error'."
  (let ((dir-val (gensym "STORE-DIR")))
    `(let ((,dir-val ,store-dir))
       (unless (and (stringp ,dir-val) (plusp (length ,dir-val)))
         (job-error "Merkle job requires a non-empty :store directory"))
       (handler-case
           (let ((,store-var (open-merkle-store ,dir-val)))
             ,@body)
         (merkle-error (c)
           (job-error "~A" (merkle-error-text c)))))))

(define-job (merkle-snapshot :class :io) (input)
  "Snapshot :ROOT directory into :STORE and return `(:tree OID :git-head H :stats ...)'."
  (destructuring-bind (&key store root ignore max-file-size) input
    (with-merkle-job (st store)
      (unless (stringp root)
        (job-error "merkle-snapshot requires :root"))
      (multiple-value-bind (tree-oid stats)
          (snapshot-directory st root
                              :ignore ignore
                              :max-file-size (or max-file-size *default-max-file-size*))
        (list :tree tree-oid
              :git-head (read-git-head root)
              :stats stats)))))

(define-job (merkle-commit :class :io) (input)
  "Snapshot :ROOT and create an immutable Commit DAG node in :STORE."
  (destructuring-bind (&key store root parents message ref ignore max-file-size require-zero-skips) input
    (with-merkle-job (st store)
      (unless (stringp root)
        (job-error "merkle-commit requires :root"))
      (snapshot-commit st root
                       :parents parents
                       :message message
                       :ref ref
                       :ignore ignore
                       :max-file-size (or max-file-size *default-max-file-size*)
                       :require-zero-skips (and require-zero-skips t)))))

(define-job (merkle-materialize :class :io) (input)
  "Materialize :COMMIT or :TREE from :STORE into :TARGET-DIR."
  (destructuring-bind (&key store commit tree target-dir) input
    (with-merkle-job (st store)
      (unless (stringp target-dir)
        (job-error "merkle-materialize requires :target-dir"))
      (let ((tree-oid (or tree
                          (and commit (merkle-commit-tree-oid (get-commit st commit))))))
        (unless tree-oid
          (job-error "merkle-materialize requires :commit or :tree"))
        (let ((files (materialize-tree st tree-oid target-dir)))
          (list :tree tree-oid :target-dir target-dir :files files))))))

(define-job (merkle-diff :class :io) (input)
  "Diff :OLD-COMMIT/:OLD-TREE against :NEW-COMMIT/:NEW-TREE in :STORE."
  (destructuring-bind (&key store old-commit new-commit old-tree new-tree (unified t)) input
    (with-merkle-job (st store)
      (let ((ot (or old-tree (and old-commit (merkle-commit-tree-oid (get-commit st old-commit)))))
            (nt (or new-tree (and new-commit (merkle-commit-tree-oid (get-commit st new-commit))))))
        (diff-trees st ot nt :unified unified)))))

(define-job (merkle-lca :class :cpu) (input)
  "Find nearest common ancestor commit of :COMMIT-A and :COMMIT-B in :STORE."
  (destructuring-bind (&key store commit-a commit-b) input
    (with-merkle-job (st store)
      (list :lca (find-lca st commit-a commit-b)))))

(define-job (merkle-merge :class :io) (input)
  "3-way DAG merge :SOURCE into :TARGET in :STORE, optionally applying to :TARGET-DIR."
  (destructuring-bind (&key store target source target-dir write-conflicts message ref) input
    (with-merkle-job (st store)
      (merge-commits st target source
                     :target-dir target-dir
                     :write-conflicts write-conflicts
                     :message message
                     :ref ref))))

(define-job (merkle-finalize-merge :class :io) (input)
  "Snapshot resolved :TARGET-DIR and record a 2-parent merge commit in :STORE."
  (destructuring-bind (&key store target-dir target source message ref ignore max-file-size) input
    (with-merkle-job (st store)
      (finalize-merge st target-dir target source
                      :message message
                      :ref ref
                      :ignore ignore
                      :max-file-size (or max-file-size *default-max-file-size*)))))

(define-job (merkle-graph :class :io) (input)
  "Return the ASCII Commit DAG and commit metadata for :STORE."
  (destructuring-bind (&key store refs) input
    (with-merkle-job (st store)
      (dag-graph st :refs refs))))

(define-job (merkle-release :class :io) (input)
  "Release (unpin) :REF from :STORE."
  (destructuring-bind (&key store ref) input
    (with-merkle-job (st store)
      (list :released (and (release-ref st ref) t) :ref ref))))

(define-job (merkle-gc :class :io) (input)
  "Run mark-and-sweep reachability GC on :STORE."
  (destructuring-bind (&key store) input
    (with-merkle-job (st store)
      (gc-store st))))
