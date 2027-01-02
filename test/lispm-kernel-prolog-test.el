;;; lispm-kernel-prolog-test.el --- End-to-end ERT tests for embedded Prolog RPC -*- lexical-binding: t; -*-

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

;; End-to-end Emacs <-> SBCL `lispm-kernel' RPC tests for `lispm-kernel-prolog':
;; feature advertisement, `#+begin_src prolog' extraction, incremental content
;; hash sync, streaming `prolog-query', `prolog-check', `prolog-explain',
;; budget limits, and cooperative cancellation.

;;; Code:

(require 'ert)
(require 'lispm-kernel)
(require 'lispm-kernel-merkle)
(require 'lispm-kernel-prolog)

(defconst lispm-kernel-prolog-test-program
  (or (getenv "LISPM_KERNEL_PROGRAM")
      (error "Set LISPM_KERNEL_PROGRAM to the kernel program"))
  "The kernel program the Prolog tests run.")

(defconst lispm-kernel-prolog-test--repo-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name default-directory))))
  "Repository root captured at test file load time.")

(defun lispm-kernel-prolog-test--sidecar ()
  "Return the absolute executable path of `lispm-prolog-ext', or nil if unavailable."
  (let ((env-path (getenv "LISPM_PROLOG_EXT")))
    (cond
     ((and env-path (not (string-empty-p env-path)))
      (let ((resolved (expand-file-name env-path)))
        (when (file-executable-p resolved) resolved)))
     (t
      (let ((sibling (expand-file-name "../lispm-prolog/ext/build/lispm-prolog-ext"
                                       lispm-kernel-prolog-test--repo-root)))
        (when (file-executable-p sibling) sibling))))))

(defun lispm-kernel-prolog-test--wait (runtime predicate &optional seconds)
  "Take in RUNTIME's messages until PREDICATE is true, at most SECONDS."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.005)
      (lispm-kernel-dispatch runtime))
    (funcall predicate)))

(defun lispm-kernel-prolog-test--query (runtime &rest args)
  "Run `lispm-kernel-prolog-query' synchronously and return `(:status S :summary V :solutions L)'."
  (let (done status summary solutions)
    (apply #'lispm-kernel-prolog-query
           runtime
           (append args
                   (list :on-solution (lambda (sol) (push sol solutions))
                         :on-result (lambda (kind val)
                                      (setq status kind summary val done t)))))
    (should (lispm-kernel-prolog-test--wait runtime (lambda () done)))
    (list :status status :summary summary :solutions (nreverse solutions))))

(defun lispm-kernel-prolog-test--binding (sol var)
  "Extract string/int value bound to VAR in SOL."
  (cadr (assoc var (plist-get sol :bindings))))

(ert-deftest lispm-kernel-prolog-extract-blocks ()
  "Verify Emacs extracts `#+begin_src prolog' blocks with accurate line numbers."
  (let* ((org "* Rules\n#+begin_src prolog\nfoo(a).\nbar(X) :- foo(X).\n#+end_src\n")
         (blocks (lispm-kernel-prolog-extract-blocks-from-string org "rules.org")))
    (should (= 1 (length blocks)))
    (should (equal "rules.org" (plist-get (car blocks) :file)))
    (should (= 3 (plist-get (car blocks) :line)))
    (should (string-match-p "bar(X) :- foo(X)\\." (plist-get (car blocks) :code)))))

(ert-deftest lispm-kernel-prolog-end-to-end-org-and-merkle ()
  "Verify sidecar extension mount, incremental sync, actionable tasks, Merkle staleness, check, and explain."
  (let ((sidecar (lispm-kernel-prolog-test--sidecar)))
    (skip-unless sidecar)
    (let* ((tmp (make-temp-file "lispm-prolog-rpc-" t))
           (ws-dir (expand-file-name "ws" tmp))
           (repo-dir (expand-file-name "repo" tmp))
           (store-dir (expand-file-name "store" tmp))
           (tasks-file (expand-file-name "tasks.org" ws-dir))
           (memory-file (expand-file-name "memory.org" ws-dir))
           (bb-file (expand-file-name "blackboard.org" ws-dir))
           (lispm-kernel-extensions `((prolog . ,sidecar)))
           (rt (lispm-kernel-start lispm-kernel-prolog-test-program)))
      (unwind-protect
          (progn
            (make-directory ws-dir t)
            (make-directory repo-dir t)
            (lispm-kernel-prolog-reset-sync-cache rt)
            (should (lispm-kernel-prolog-test--wait
                     rt (lambda () (lispm-kernel-runtime-hello rt))))
            (should (memq :prolog-query (plist-get (lispm-kernel-runtime-hello rt) :jobs)))
            (should (equal (lispm-kernel-mounted-extensions rt)
                           '(("prolog" :jobs (:prolog-check :prolog-explain :prolog-query)))))

          ;; 1. Write sample Org workspace with embedded prolog rule block
          (with-temp-file tasks-file
            (insert "* DONE Base\n  :PROPERTIES:\n  :ID: t-base\n  :END:\n"
                    "* TODO Ready task\n  :PROPERTIES:\n  :ID: t-ready\n"
                    "  :DEPENDS: t-base\n  :OWNER: agent-1\n  :WORKSPACE: ws-a\n  :END:\n"
                    "  See [[file:src.el]].\n"
                    "* TODO Blocked task\n  :PROPERTIES:\n  :ID: t-blocked\n"
                    "  :DEPENDS: t-ready\n  :END:\n"
                    "#+begin_src prolog\ncustom_ready(Id) :- actionable_task('tasks.org', Id, _).\n#+end_src\n"))
          (with-temp-file memory-file
            (insert "* Design note\n  :PROPERTIES:\n  :ID: m-1\n  :END:\n"
                    "  Ref [[id:t-ready]].\n"))
          (with-temp-file bb-file
            (insert "* NEXT Conflict claim\n  :PROPERTIES:\n  :ID: bb-1\n"
                    "  :OWNER: agent-2\n  :WORKSPACE: ws-a\n  :END:\n"))

          ;; 2. Create two Merkle commits modifying src.el
          (with-temp-file (expand-file-name "src.el" repo-dir)
            (insert "(defun f () 1)\n"))
          (let (c1 c2 done1 done2)
            (lispm-kernel-merkle-commit
             rt store-dir repo-dir :message "c1"
             :on-result (lambda (k v) (unless (eq k 'chunk) (setq c1 (plist-get v :commit) done1 t))))
            (should (lispm-kernel-prolog-test--wait rt (lambda () done1)))
            (with-temp-file (expand-file-name "src.el" repo-dir)
              (insert "(defun f () 2)\n"))
            (lispm-kernel-merkle-commit
             rt store-dir repo-dir :parents (list c1) :message "c2"
             :on-result (lambda (k v) (unless (eq k 'chunk) (setq c2 (plist-get v :commit) done2 t))))
            (should (lispm-kernel-prolog-test--wait rt (lambda () done2)))

            ;; 3. First query syncs text; second query uses incremental hash cache (omits :text)
            (let* ((files (list tasks-file memory-file bb-file))
                   (r1 (lispm-kernel-prolog-test--query
                        rt :workspace "e2e" :files files :root ws-dir
                        :prelude t :query "custom_ready(Id)."))
                   (prep2 (lispm-kernel-prolog-prepare-files rt "e2e" files ws-dir)))
              (should (eq (plist-get r1 :status) 'success))
              (should (equal '("t-ready")
                             (mapcar (lambda (s) (lispm-kernel-prolog-test--binding s "Id"))
                                     (plist-get r1 :solutions))))
              ;; Verify incremental sync omitted :text on unchanged files
              (should (cl-every (lambda (spec) (null (plist-get spec :text)))
                                (plist-get prep2 :files)))

              ;; 4. Merkle staleness query
              (let ((r-stale (lispm-kernel-prolog-test--query
                              rt :workspace "e2e" :files files :root ws-dir
                              :merkle (list :store store-dir :old-commit c1 :new-commit c2)
                              :prelude t :query "stale_node(_, Id, _, 'src.el').")))
                (should (eq (plist-get r-stale :status) 'success))
                (let ((ids (sort (delete-dups
                                  (mapcar (lambda (s) (lispm-kernel-prolog-test--binding s "Id"))
                                          (plist-get r-stale :solutions)))
                                 #'string<)))
                  (should (equal '("m-1" "t-blocked" "t-ready") ids))))

              ;; 5. Multi-agent workspace conflict query
              (let ((r-conf (lispm-kernel-prolog-test--query
                             rt :workspace "e2e" :files files :root ws-dir
                             :prelude t
                             :query "workspace_conflict(Ws, A1, _, A2, _).")))
                (should (= 1 (length (plist-get r-conf :solutions))))
                (should (equal "ws-a"
                               (lispm-kernel-prolog-test--binding
                                (car (plist-get r-conf :solutions)) "Ws"))))

              ;; 6. prolog-check & prolog-explain
              (let (chk-done chk-val exp-done exp-val)
                (lispm-kernel-prolog-check
                 rt :rules "bad_rule(X, Unused) :- unknown_pred(X)."
                 :on-result (lambda (k v) (unless (eq k 'chunk) (setq chk-val (cons k v) chk-done t))))
                (should (lispm-kernel-prolog-test--wait rt (lambda () chk-done)))
                (should (eq (car chk-val) 'success))
                (should (plist-get (cdr chk-val) :ok))
                (should (>= (length (plist-get (cdr chk-val) :warnings)) 2))

                (lispm-kernel-prolog-explain
                 rt :workspace "e2e" :files files :root ws-dir
                 :prelude t :query "actionable_task('tasks.org', Id, _)."
                 :on-result (lambda (k v) (unless (eq k 'chunk) (setq exp-val (cons k v) exp-done t))))
                (should (lispm-kernel-prolog-test--wait rt (lambda () exp-done)))
                (should (eq (car exp-val) 'success))
                (should (eq :proved (plist-get (cdr exp-val) :status)))
                (should (listp (plist-get (cdr exp-val) :derivation)))))))
      (lispm-kernel-stop rt)
      (delete-directory tmp t)))))

(ert-deftest lispm-kernel-prolog-budget-and-cancellation-isolation ()
  "Verify non-terminating Prolog sidecar queries terminate on budget/cancel without blocking other jobs."
  (let ((sidecar (lispm-kernel-prolog-test--sidecar)))
    (skip-unless sidecar)
    (let* ((lispm-kernel-extensions `((prolog . ,sidecar)))
           (rt (lispm-kernel-start lispm-kernel-prolog-test-program)))
      (unwind-protect
          (progn
            (should (lispm-kernel-prolog-test--wait
                     rt (lambda () (lispm-kernel-runtime-hello rt))))
            ;; 1. Hard step budget
            (let ((r (lispm-kernel-prolog-test--query
                      rt :rules "loop :- loop." :query "loop." :max-steps 200 :max-depth 500)))
              (should (eq (plist-get r :status) 'success))
              (should (eq :budget-exceeded (plist-get (plist-get r :summary) :status))))
            ;; 2. Cancellation while echo job succeeds cleanly
            (let (q-status q-done echo-val echo-done)
              (let ((req-id (lispm-kernel-prolog-query
                             rt :rules "loop :- loop." :query "loop."
                             :max-steps 10000000 :max-depth 10000
                             :on-result (lambda (k _v) (setq q-status k q-done t)))))
                (lispm-kernel-cancel rt req-id)
                (lispm-kernel-submit rt 'echo "alive"
                                     :on-result (lambda (k v)
                                                  (unless (eq k 'chunk)
                                                    (setq echo-val (cons k v) echo-done t))))
                (should (lispm-kernel-prolog-test--wait rt (lambda () (and q-done echo-done))))
                (should (memq q-status '(cancelled success)))
                (should (equal '(success . "alive") echo-val)))))
        (lispm-kernel-stop rt)))))

(ert-deftest lispm-kernel-prolog-extract-ignores-nested-non-prolog-blocks ()
  "Verify `#+begin_src prolog' lines inside non-Prolog src blocks are ignored."
  (let* ((org (concat "#+begin_src text\n"
                      "#+begin_src prolog\n"
                      "bogus(1).\n"
                      "#+end_src\n"
                      "#+begin_src prolog\n"
                      "real(2).\n"
                      "#+end_src\n"))
         (blocks (lispm-kernel-prolog-extract-blocks-from-string org "doc.org")))
    (should (= 1 (length blocks)))
    (should (equal "real(2)." (plist-get (car blocks) :code)))))

(provide 'lispm-kernel-prolog-test)
;;; lispm-kernel-prolog-test.el ends here
