;;; lispm-kernel-merkle.el --- Native Merkle tree client for lispm-kernel -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-kernel
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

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

;;; Commentary:

;; Emacs Lisp client for `lispm-kernel''s native SBCL Merkle tree.
;; Exposes asynchronous RPC wrappers for content-addressed snapshots,
;; ephemeral short-chain commits, workspace materialization, subtree-skipping
;; diffs, Commit DAG LCA & 3-way merges, ASCII DAG graphs, ref release, and
;; mark-and-sweep reachability garbage collection — with zero external git
;; binary dependency.

;;; Code:

(require 'cl-lib)
(require 'lispm-kernel)

(define-error 'lispm-kernel-merkle-error "LispM kernel Merkle error" 'lispm-kernel-error)

(defun lispm-kernel-merkle--path (path)
  "Normalize PATH to a local native directory namestring."
  (lispm-kernel-local-path (expand-file-name path)))

(defun lispm-kernel-merkle--submit (runtime job payload on-result owner generation timeout)
  "Submit Merkle JOB with PAYLOAD to RUNTIME, notifying ON-RESULT."
  (unless (lispm-kernel-live-p runtime)
    (signal 'lispm-kernel-merkle-error '("Kernel runtime is not running")))
  (lispm-kernel-submit runtime job payload
                       :owner owner
                       :generation generation
                       :timeout timeout
                       :on-result on-result))

(cl-defun lispm-kernel-merkle-snapshot (runtime store root
                                                &key ignore max-file-size
                                                (owner 0) (generation 0)
                                                (timeout lispm-kernel-request-timeout)
                                                on-result)
  "Snapshot directory ROOT into STORE on RUNTIME.
Pass the result plist to ON-RESULT."
  (lispm-kernel-merkle--submit
   runtime 'merkle-snapshot
   `(:store ,(lispm-kernel-merkle--path store)
     :root ,(lispm-kernel-merkle--path root)
     ,@(when ignore (list :ignore ignore))
     ,@(when max-file-size (list :max-file-size max-file-size)))
   on-result owner generation timeout))

(cl-defun lispm-kernel-merkle-commit (runtime store root
                                              &key parents message ref ignore max-file-size
                                              require-zero-skips
                                              (owner 0) (generation 0)
                                              (timeout lispm-kernel-request-timeout)
                                              on-result)
  "Snapshot ROOT and record a Merkle commit in STORE on RUNTIME.
Optionally link PARENTS, attach MESSAGE, and pin REF.
When REQUIRE-ZERO-SKIPS is non-nil, fail before publishing REF if any file
is skipped during snapshot."
  (lispm-kernel-merkle--submit
   runtime 'merkle-commit
   `(:store ,(lispm-kernel-merkle--path store)
     :root ,(lispm-kernel-merkle--path root)
     ,@(when parents (list :parents parents))
     ,@(when message (list :message message))
     ,@(when ref (list :ref ref))
     ,@(when ignore (list :ignore ignore))
     ,@(when max-file-size (list :max-file-size max-file-size))
     ,@(when require-zero-skips (list :require-zero-skips t)))
   on-result owner generation timeout))

(cl-defun lispm-kernel-merkle-materialize (runtime store target-dir
                                                   &key commit tree
                                                   (owner 0) (generation 0)
                                                   (timeout lispm-kernel-request-timeout)
                                                   on-result)
  "Materialize COMMIT or TREE from STORE into TARGET-DIR on RUNTIME."
  (lispm-kernel-merkle--submit
   runtime 'merkle-materialize
   `(:store ,(lispm-kernel-merkle--path store)
     :target-dir ,(lispm-kernel-merkle--path target-dir)
     ,@(when commit (list :commit commit))
     ,@(when tree (list :tree tree)))
   on-result owner generation timeout))

(cl-defun lispm-kernel-merkle-diff (runtime store
                                            &key old-commit new-commit old-tree new-tree
                                            (unified t)
                                            (owner 0) (generation 0)
                                            (timeout lispm-kernel-request-timeout)
                                            on-result)
  "Diff OLD-COMMIT/OLD-TREE against NEW-COMMIT/NEW-TREE in STORE on RUNTIME."
  (lispm-kernel-merkle--submit
   runtime 'merkle-diff
   `(:store ,(lispm-kernel-merkle--path store)
     ,@(when old-commit (list :old-commit old-commit))
     ,@(when new-commit (list :new-commit new-commit))
     ,@(when old-tree (list :old-tree old-tree))
     ,@(when new-tree (list :new-tree new-tree))
     :unified ,(and unified t))
   on-result owner generation timeout))

(cl-defun lispm-kernel-merkle-lca (runtime store commit-a commit-b
                                           &key (owner 0) (generation 0)
                                           (timeout lispm-kernel-request-timeout)
                                           on-result)
  "Compute the lowest common ancestor of COMMIT-A and COMMIT-B in STORE."
  (lispm-kernel-merkle--submit
   runtime 'merkle-lca
   `(:store ,(lispm-kernel-merkle--path store)
     :commit-a ,commit-a
     :commit-b ,commit-b)
   on-result owner generation timeout))

(cl-defun lispm-kernel-merkle-merge (runtime store target source
                                             &key target-dir write-conflicts message ref
                                             (owner 0) (generation 0)
                                             (timeout lispm-kernel-request-timeout)
                                             on-result)
  "Perform a 3-way Commit DAG merge of SOURCE into TARGET in STORE.
When TARGET-DIR is non-nil, TOCTOU-verify and apply delta atomically."
  (lispm-kernel-merkle--submit
   runtime 'merkle-merge
   `(:store ,(lispm-kernel-merkle--path store)
     :target ,target
     :source ,source
     ,@(when target-dir (list :target-dir (lispm-kernel-merkle--path target-dir)))
     ,@(when write-conflicts (list :write-conflicts t))
     ,@(when message (list :message message))
     ,@(when ref (list :ref ref)))
   on-result owner generation timeout))

(cl-defun lispm-kernel-merkle-finalize-merge (runtime store target-dir target source
                                                      &key message ref ignore max-file-size
                                                      (owner 0) (generation 0)
                                                      (timeout lispm-kernel-request-timeout)
                                                      on-result)
  "Snapshot resolved TARGET-DIR and record a 2-parent merge commit in STORE."
  (lispm-kernel-merkle--submit
   runtime 'merkle-finalize-merge
   `(:store ,(lispm-kernel-merkle--path store)
     :target-dir ,(lispm-kernel-merkle--path target-dir)
     :target ,target
     :source ,source
     ,@(when message (list :message message))
     ,@(when ref (list :ref ref))
     ,@(when ignore (list :ignore ignore))
     ,@(when max-file-size (list :max-file-size max-file-size)))
   on-result owner generation timeout))

(cl-defun lispm-kernel-merkle-graph (runtime store
                                             &key refs
                                             (owner 0) (generation 0)
                                             (timeout lispm-kernel-request-timeout)
                                             on-result)
  "Request the ASCII Commit DAG and commit metadata for STORE on RUNTIME."
  (lispm-kernel-merkle--submit
   runtime 'merkle-graph
   `(:store ,(lispm-kernel-merkle--path store)
     ,@(when refs (list :refs refs)))
   on-result owner generation timeout))

(cl-defun lispm-kernel-merkle-release (runtime store ref
                                               &key (owner 0) (generation 0)
                                               (timeout lispm-kernel-request-timeout)
                                               on-result)
  "Release (unpin) REF from STORE on RUNTIME."
  (lispm-kernel-merkle--submit
   runtime 'merkle-release
   `(:store ,(lispm-kernel-merkle--path store)
     :ref ,ref)
   on-result owner generation timeout))

(cl-defun lispm-kernel-merkle-gc (runtime store
                                          &key (owner 0) (generation 0)
                                          (timeout lispm-kernel-request-timeout)
                                          on-result)
  "Run mark-and-sweep reachability GC on STORE via RUNTIME."
  (lispm-kernel-merkle--submit
   runtime 'merkle-gc
   `(:store ,(lispm-kernel-merkle--path store))
   on-result owner generation timeout))

(provide 'lispm-kernel-merkle)
;;; lispm-kernel-merkle.el ends here
