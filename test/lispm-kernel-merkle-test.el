;;; lispm-kernel-merkle-test.el --- End-to-end ERT tests for native Merkle RPC -*- lexical-binding: t; -*-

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

;; End-to-end Emacs <-> SBCL `lispm-kernel' RPC tests for `lispm-kernel-merkle':
;; snapshot, commit, materialize, diff, DAG merge, graph, release, and GC.

;;; Code:

(require 'ert)
(require 'lispm-kernel)
(require 'lispm-kernel-merkle)

(defconst lispm-kernel-merkle-test-program
  (or (getenv "LISPM_KERNEL_PROGRAM")
      (error "Set LISPM_KERNEL_PROGRAM to the kernel program"))
  "The kernel program the Merkle tests run.")

(defun lispm-kernel-merkle-test--wait (runtime predicate &optional seconds)
  "Take in RUNTIME's messages until PREDICATE is true, at most SECONDS."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.005)
      (lispm-kernel-dispatch runtime))
    (funcall predicate)))

(defun lispm-kernel-merkle-test--call (runtime fn &rest args)
  "Invoke async Merkle client FN on RUNTIME with ARGS and return `(STATUS . VALUE)'."
  (let (done status value)
    (apply fn runtime
           (append args
                   (list :on-result
                         (lambda (kind val)
                           (unless (eq kind 'chunk)
                             (setq status kind value val done t))))))
    (should (lispm-kernel-merkle-test--wait runtime (lambda () done)))
    (cons status value)))

(ert-deftest lispm-kernel-merkle-end-to-end-dag-and-gc ()
  "Verify full snapshot, fork/materialize, diff, DAG merge, graph, and GC via RPC."
  (let* ((tmp (make-temp-file "lispm-merkle-rpc-" t))
         (store (expand-file-name "store" tmp))
         (main-dir (expand-file-name "main" tmp))
         (fork-dir (expand-file-name "fork" tmp))
         (rt (lispm-kernel-start lispm-kernel-merkle-test-program)))
    (unwind-protect
        (progn
          (make-directory main-dir t)
          (should (lispm-kernel-merkle-test--wait
                   rt (lambda () (lispm-kernel-runtime-hello rt))))
          (should (lispm-kernel-feature-p rt :merkle-tree))
          (with-temp-file (expand-file-name "notes.txt" main-dir)
            (insert "line1\nline2\nline3\n"))
          ;; 1. Initial commit on main.
          (let* ((r1 (lispm-kernel-merkle-test--call
                      rt #'lispm-kernel-merkle-commit store main-dir
                      :message "initial" :ref "main"))
                 (c1 (plist-get (cdr r1) :commit)))
            (should (eq (car r1) 'success))
            (should (stringp c1))
            ;; 2. Materialize into isolated fork workspace.
            (let ((mat (lispm-kernel-merkle-test--call
                        rt #'lispm-kernel-merkle-materialize store fork-dir
                        :commit c1)))
              (should (eq (car mat) 'success))
              (should (= 1 (plist-get (cdr mat) :files))))
            ;; 3. Diverge main (line1) and fork (line3 + extra file).
            (with-temp-file (expand-file-name "notes.txt" main-dir)
              (insert "MAIN-1\nline2\nline3\n"))
            (with-temp-file (expand-file-name "notes.txt" fork-dir)
              (insert "line1\nline2\nFORK-3\n"))
            (with-temp-file (expand-file-name "extra.txt" fork-dir)
              (insert "from fork\n"))
            (let* ((rm (lispm-kernel-merkle-test--call
                        rt #'lispm-kernel-merkle-commit store main-dir
                        :parents (list c1) :message "main edit" :ref "main"))
                   (rf (lispm-kernel-merkle-test--call
                        rt #'lispm-kernel-merkle-commit store fork-dir
                        :parents (list c1) :message "fork edit" :ref "fork"))
                   (cm (plist-get (cdr rm) :commit))
                   (cf (plist-get (cdr rf) :commit)))
              (should (eq (car rm) 'success))
              (should (eq (car rf) 'success))
              ;; 4. Diff fork against base.
              (let ((diff (lispm-kernel-merkle-test--call
                           rt #'lispm-kernel-merkle-diff store
                           :old-commit c1 :new-commit cf)))
                (should (eq (car diff) 'success))
                (should (= 2 (length (cdr diff)))))
              ;; 5. Merge fork into main cleanly.
              (let ((mrg (lispm-kernel-merkle-test--call
                          rt #'lispm-kernel-merkle-merge store cm cf
                          :target-dir main-dir :ref "main")))
                (should (eq (car mrg) 'success))
                (should (eq :merged (plist-get (cdr mrg) :status)))
                (should (equal c1 (plist-get (cdr mrg) :lca)))
                (should (file-exists-p (expand-file-name "extra.txt" main-dir)))
                (with-temp-buffer
                  (insert-file-contents (expand-file-name "notes.txt" main-dir))
                  (should (string-match-p "MAIN-1" (buffer-string)))
                  (should (string-match-p "FORK-3" (buffer-string)))))
              ;; 6. Graph & release & GC.
              (let ((graph (lispm-kernel-merkle-test--call
                            rt #'lispm-kernel-merkle-graph store)))
                (should (eq (car graph) 'success))
                (should (string-match-p "\\*M" (plist-get (cdr graph) :graph))))
              (let ((rel (lispm-kernel-merkle-test--call
                          rt #'lispm-kernel-merkle-release store "fork")))
                (should (eq (car rel) 'success))
                (should (plist-get (cdr rel) :released)))
              (let ((gc (lispm-kernel-merkle-test--call
                         rt #'lispm-kernel-merkle-gc store)))
                (should (eq (car gc) 'success))
                (should (> (plist-get (cdr gc) :live) 0))))))
      (lispm-kernel-stop rt)
      (delete-directory tmp t))))

(provide 'lispm-kernel-merkle-test)
;;; lispm-kernel-merkle-test.el ends here
