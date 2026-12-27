;;; lispm-kernel-plan-test.el --- Tests for lispm-kernel-plan -*- lexical-binding: t; -*-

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

;; ERT tests for `lispm-kernel-plan', covering pure surface builders and
;; end-to-end compilation and parallel execution on `lispm-kernel'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-kernel)
(require 'lispm-kernel-plan)

(defconst lispm-kernel-plan-test-program
  (or (getenv "LISPM_KERNEL_PROGRAM")
      (error "Set LISPM_KERNEL_PROGRAM to the kernel program"))
  "The kernel program the plan tests run.")

(defun lispm-kernel-plan-test--wait (runtime predicate &optional seconds)
  "Take in RUNTIME's messages until PREDICATE is true, at most SECONDS."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.005)
      (lispm-kernel-dispatch runtime))
    (funcall predicate)))

(ert-deftest lispm-kernel-plan-builders-validate-surface-syntax ()
  (should (equal (lispm-plan-call :echo :value 42)
                 '(call :echo :value 42)))
  (should (equal (lispm-plan-par (lispm-plan-call :echo :value 1)
                                 (lispm-plan-call :echo :value 2))
                 '(par (call :echo :value 1) (call :echo :value 2))))
  (should-error (lispm-plan-call 'echo :value 1) :type 'lispm-kernel-plan-error)
  (should-error (lispm-plan-call :echo :value) :type 'lispm-kernel-plan-error))

(ert-deftest lispm-kernel-plan-disabled-by-default ()
  (let* ((lispm-kernel-experimental-plan nil)
         (process-environment
          (cl-remove-if (lambda (entry)
                          (string-prefix-p "LISPM_KERNEL_EXPERIMENTAL_PLAN=" entry))
                        (copy-sequence process-environment)))
         (rt (lispm-kernel-start lispm-kernel-plan-test-program)))
    (unwind-protect
        (let ((done nil)
              (status nil))
          (should (lispm-kernel-plan-test--wait
                   rt (lambda () (lispm-kernel-runtime-hello rt))))
          (should-not (lispm-kernel-feature-p rt :experimental-plan))
          (lispm-kernel-plan-compile
           rt (lispm-plan-call :echo :value 1)
           :on-result (lambda (kind _val)
                        (unless (eq kind 'chunk)
                          (setq status kind done t))))
          (should (lispm-kernel-plan-test--wait rt (lambda () done)))
          (should (eq status 'failed)))
      (lispm-kernel-stop rt))))

(ert-deftest lispm-kernel-plan-compile-and-run-roundtrip ()
  (let* ((lispm-kernel-experimental-plan t)
         (dir (make-temp-file "lispm-plan-test-" t))
         (rt (lispm-kernel-start lispm-kernel-plan-test-program)))
    (unwind-protect
        (let ((file-a (expand-file-name "a.txt" dir))
              (file-b (expand-file-name "b.txt" dir)))
          (should (lispm-kernel-plan-test--wait
                   rt (lambda () (lispm-kernel-runtime-hello rt))))
          (should (lispm-kernel-feature-p rt :experimental-plan))
          (with-temp-file file-a (insert "hello-from-a"))
          (with-temp-file file-b (insert "hello-from-b"))
          (let* ((plan (lispm-plan-allow
                '(:read-fs)
                (lispm-plan-par
                 (lispm-plan-perform :read-file :id "a1" :path "a.txt")
                 (lispm-plan-perform :read-file :id "a2" :path "./a.txt")
                 (lispm-plan-perform :read-file :id "b1" :path "b.txt"))))
                 (done nil)
                 (status nil)
                 (payload nil))
            (lispm-kernel-plan-compile
             rt plan :root dir
             :on-result (lambda (kind val)
                          (unless (eq kind 'chunk)
                            (setq status kind payload val done t))))
            (should (lispm-kernel-plan-test--wait rt (lambda () done)))
            (should (eq status 'success))
            (should (= 1 (plist-get (plist-get payload :stats) :deduped)))
            (should (= 1 (plist-get (plist-get payload :stats) :merged)))
            (setq done nil status nil payload nil)
            (lispm-kernel-plan-run
             rt plan :root dir
             :on-result (lambda (kind val)
                          (unless (eq kind 'chunk)
                            (setq status kind payload val done t))))
            (should (lispm-kernel-plan-test--wait rt (lambda () done)))
            (should (eq status 'success))
            (should (equal "hello-from-a" (lispm-plan-result-get payload "a1")))
            (should (equal "hello-from-a" (lispm-plan-result-get payload "a2")))
            (should (equal "hello-from-b" (lispm-plan-result-get payload "b1")))
            ;; After files age past the freshness window, repeated runs hit the stamp cache.
            (sleep-for 3.1)
            (setq done nil status nil payload nil)
            (lispm-kernel-plan-run
             rt plan :root dir
             :on-result (lambda (kind val)
                          (unless (eq kind 'chunk)
                            (setq status kind payload val done t))))
            (should (lispm-kernel-plan-test--wait rt (lambda () done)))
            (should (eq status 'success))
            (setq done nil status nil payload nil)
            (lispm-kernel-plan-run
             rt plan :root dir
             :on-result (lambda (kind val)
                          (unless (eq kind 'chunk)
                            (setq status kind payload val done t))))
            (should (lispm-kernel-plan-test--wait rt (lambda () done)))
            (should (eq status 'success))
            (should (= 0 (plist-get (plist-get payload :stats) :executed)))
            (should (= 2 (plist-get (plist-get payload :stats) :cache-hits)))
            ;; Dataflow DAG with lispm-plan-ref and staged write handler across waves.
            (let ((dag (lispm-plan-allow
                        '(:read-fs)
                        (lispm-plan-handle
                         :write-fs :stage-patch
                         (lispm-plan-par
                          (lispm-plan-perform :read-file :id "r" :path (lispm-plan-ref "p"))
                          (lispm-plan-perform :write-file :id "w" :path "a.txt" :content "staged")
                          (lispm-plan-call :echo :id "p" :value "a.txt"))))))
              (setq done nil status nil payload nil)
              (lispm-kernel-plan-run
               rt dag :root dir
               :on-result (lambda (kind val)
                            (unless (eq kind 'chunk)
                              (setq status kind payload val done t))))
              (should (lispm-kernel-plan-test--wait rt (lambda () done)))
              (should (eq status 'success))
              (should (equal "hello-from-a" (lispm-plan-result-get payload "r")))
              (should (= 1 (length (plist-get payload :staged-patches)))))
            ;; Dotted-pair overlay alist encodes cleanly across the Emacs wire.
            (let ((ov (lispm-plan-pure
                       (lispm-plan-handle
                        :read-fs :overlay
                        (lispm-plan-perform :read-file :id "ov1" :path "a.txt")
                        '(("a.txt" . "overlay-from-emacs"))))))
              (setq done nil status nil payload nil)
              (lispm-kernel-plan-run
               rt ov :root dir
               :on-result (lambda (kind val)
                            (unless (eq kind 'chunk)
                              (setq status kind payload val done t))))
              (should (lispm-kernel-plan-test--wait rt (lambda () done)))
              (should (eq status 'success))
              (should (equal "overlay-from-emacs" (lispm-plan-result-get payload "ov1"))))))
      (lispm-kernel-stop rt)
      (delete-directory dir t))))

(ert-deftest lispm-kernel-plan-default-editor-read-batch-handler ()
  (let ((buf (generate-new-buffer "*lispm-plan-batch-test*"))
        (captured nil))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (insert "buffer-hello"))
          (cl-letf (((symbol-function 'lispm-kernel-agent-effect-reply)
                     (lambda (_rt session effect-id status replies)
                       (setq captured (list session effect-id status replies)))))
            (lispm-kernel-plan-handle-editor-read-batch
             nil "s1" 99
             (list :items
                   (list (list :call-id "c1" :key "c1"
                               :tool "read_buffer"
                               :input-json (format "{\"buffer\":%S}" (buffer-name buf)))
                         (list :call-id "c2" :key "c2"
                               :tool "read_buffer"
                               :input-json "{\"buffer\":\"*no-such-buffer-xyz*\"}")))
             (lambda (tool input-json)
               (let* ((obj (json-parse-string input-json :object-type 'alist))
                      (b (and (equal tool "read_buffer")
                              (get-buffer (cdr (assoc 'buffer obj))))))
                 (if b
                     (with-current-buffer b
                       (cons :ok (buffer-substring-no-properties (point-min) (point-max))))
                   (cons :error "missing buffer")))))
            (should (equal "s1" (nth 0 captured)))
            (should (= 99 (nth 1 captured)))
            (should (eq :ok (nth 2 captured)))
            (let ((r1 (nth 0 (nth 3 captured)))
                  (r2 (nth 1 (nth 3 captured))))
              (should (eq :ok (plist-get r1 :status)))
              (should (equal "buffer-hello" (plist-get r1 :result)))
              (should (eq :error (plist-get r2 :status))))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest lispm-kernel-plan-command-list-propagates-experimental-flag ()
  (skip-unless (and lispm-kernel-plan-test-program
                    (file-executable-p lispm-kernel-plan-test-program)))
  (let* ((lispm-kernel-experimental-plan t)
         (rt (lispm-kernel-start (list lispm-kernel-plan-test-program "--cpu-workers" "1"))))
    (unwind-protect
        (progn
          (should (lispm-kernel-plan-test--wait
                   rt (lambda () (lispm-kernel-runtime-hello rt))))
          (should (memq :experimental-plan
                        (plist-get (lispm-kernel-runtime-hello rt) :features))))
      (lispm-kernel-stop rt))))

(ert-deftest lispm-kernel-algebraic-sandbox-wire-roundtrip ()
  (skip-unless (and lispm-kernel-plan-test-program
                    (file-executable-p lispm-kernel-plan-test-program)))
  (let* ((tmp (make-temp-file "lispm-plan-sb-" t))
         (ws (expand-file-name "ws" tmp))
         (ok-file (expand-file-name "ok.txt" ws))
         (secret (expand-file-name "secret.txt" tmp))
         (lispm-kernel-experimental-plan t)
         (rt (lispm-kernel-start lispm-kernel-plan-test-program)))
    (unwind-protect
        (progn
          (make-directory ws t)
          (with-temp-file ok-file (insert "inside-ws"))
          (with-temp-file secret (insert "outside-ws"))
          (should (lispm-kernel-plan-test--wait
                   rt (lambda () (lispm-kernel-runtime-hello rt))))
          (let ((sb (lispm-algebraic-sandbox
                     :allowed-roots (list ws)
                     :allow-effects '(:read-fs)
                     :stage-writes t))
                (done-ok nil)
                (res-ok nil)
                (done-bad nil)
                (res-bad nil))
            (lispm-kernel-plan-run
             rt
             (lispm-plan-seq
              (lispm-plan-perform :read-file :path ok-file)
              (lispm-plan-perform :write-file :path (expand-file-name "staged.txt" ws) :content "hi"))
             :root ws :sandbox sb :use-cache nil
             :on-result (lambda (k v) (setq done-ok t res-ok (cons k v))))
            (should (lispm-kernel-plan-test--wait rt (lambda () done-ok)))
            (should (eq 'success (car res-ok)))
            (should (= 1 (length (plist-get (cdr res-ok) :staged-patches))))
            (should-not (file-exists-p (expand-file-name "staged.txt" ws)))
            ;; Outside path rejected by sandbox
            (lispm-kernel-plan-run
             rt
             (lispm-plan-perform :read-file :path secret)
             :root ws :sandbox sb :use-cache nil
             :on-result (lambda (k v) (setq done-bad t res-bad (cons k v))))
            (should (lispm-kernel-plan-test--wait rt (lambda () done-bad)))
            (should (eq 'failed (car res-bad)))
            (should (string-match-p "sandbox" (downcase (format "%s" (cdr res-bad)))))))
      (lispm-kernel-stop rt)
      (delete-directory tmp t))))

(ert-deftest lispm-kernel-plan-continuations-branch-resume-and-abort ()
  "Verify :plan-continuations-v1, branch, batched suspend, multi-shot resume, and abort over wire."
  (skip-unless (and lispm-kernel-plan-test-program
                    (file-executable-p lispm-kernel-plan-test-program)))
  (let* ((tmp (make-temp-file "lispm-plan-cont-" t))
         (target (expand-file-name "draft.txt" tmp))
         (lispm-kernel-experimental-plan t)
         (rt (lispm-kernel-start lispm-kernel-plan-test-program)))
    (unwind-protect
        (progn
          (should (lispm-kernel-plan-test--wait
                   rt (lambda () (lispm-kernel-runtime-hello rt))))
          (should (lispm-kernel-feature-p rt :plan-continuations-v1))
          (let* ((plan (lispm-plan-seq
                        (lispm-plan-par
                         (lispm-plan-llm "draft" "write greeting")
                         (lispm-plan-human-approve "ok" "proceed?"))
                        (lispm-plan-branch
                         "act" (list :truthy (lispm-plan-ref "ok"))
                         (lispm-plan-returning
                          (lispm-plan-ref "w1")
                          (lispm-plan-perform :write-file :id "w1"
                                              :path target
                                              :content (lispm-plan-ref "draft")))
                         (lispm-plan-returning
                          (lispm-plan-ref "skip")
                          (lispm-plan-call :echo :id "skip" :value "skipped")))))
                 (sb (lispm-algebraic-sandbox :preset :interactive))
                 (done nil) (status nil) (payload nil))
            ;; Legacy caller without :allow-suspend t fails cleanly instead of suspending
            (lispm-kernel-plan-run
             rt plan :root tmp :sandbox sb :allow-suspend nil
             :on-result (lambda (k v) (unless (eq k 'chunk) (setq status k payload v done t))))
            (should (lispm-kernel-plan-test--wait rt (lambda () done)))
            (should (eq status 'failed))
            ;; With :allow-suspend t, suspends with 2 batched host requests (keyword preset supported)
            (setq done nil status nil payload nil)
            (lispm-kernel-plan-run
             rt plan :root tmp :sandbox :interactive :allow-suspend t
             :on-result (lambda (k v) (unless (eq k 'chunk) (setq status k payload v done t))))
            (should (lispm-kernel-plan-test--wait rt (lambda () done)))
            (should (eq status 'success))
            (should (eq (plist-get payload :status) :suspended))
            (should (= 2 (length (plist-get payload :requests))))
            (let ((handle (plist-get payload :handle)))
              (should (stringp handle))
              ;; Multi-shot fork 1: approve with Unicode text
              (setq done nil status nil payload nil)
              (lispm-kernel-plan-resume
               rt :handle handle :root tmp
               :resolutions '((:id "draft" :value "你好-A") (:id "ok" :value t))
               :on-result (lambda (k v) (unless (eq k 'chunk) (setq status k payload v done t))))
              (should (lispm-kernel-plan-test--wait rt (lambda () done)))
              (should (eq status 'success))
              (should (eq (plist-get payload :status) :completed))
              (should (= 1 (length (plist-get payload :staged-patches))))
              (should (equal "你好-A" (plist-get (plist-get (car (plist-get payload :staged-patches)) :args) :content)))
              ;; Multi-shot fork 2: explicit nil boolean skips write
              (setq done nil status nil payload nil)
              (lispm-kernel-plan-resume
               rt :handle handle :root tmp
               :resolutions '((:id "draft" :value "unused") (:id "ok" :value nil))
               :on-result (lambda (k v) (unless (eq k 'chunk) (setq status k payload v done t))))
              (should (lispm-kernel-plan-test--wait rt (lambda () done)))
              (should (eq status 'success))
              (should (eq (plist-get payload :status) :completed))
              (should (null (plist-get payload :staged-patches)))
              (should (equal "skipped" (lispm-plan-result-get payload "act")))
              ;; Export durable snapshot over wire (:plan-export) and resume from :snapshot
              (setq done nil status nil payload nil)
              (lispm-kernel-plan-export
               rt handle
               :on-result (lambda (k v) (unless (eq k 'chunk) (setq status k payload v done t))))
              (should (lispm-kernel-plan-test--wait rt (lambda () done)))
              (should (eq status 'success))
              (should (plist-get payload :snapshot-v1))
              (should (stringp (plist-get payload :mac)))
              (let ((snap payload))
                (setq done nil status nil payload nil)
                (lispm-kernel-plan-resume
                 rt :snapshot snap :root tmp
                 :resolutions '((:id "draft" :value "from-snapshot") (:id "ok" :value t))
                 :on-result (lambda (k v) (unless (eq k 'chunk) (setq status k payload v done t))))
                (should (lispm-kernel-plan-test--wait rt (lambda () done)))
                (should (eq status 'success))
                (should (eq (plist-get payload :status) :completed))
                (should (equal "from-snapshot"
                               (plist-get (plist-get (car (plist-get payload :staged-patches)) :args)
                                          :content))))
              ;; Abort retires the handle
              (setq done nil status nil payload nil)
              (lispm-kernel-plan-abort
               rt handle
               :on-result (lambda (k v) (unless (eq k 'chunk) (setq status k payload v done t))))
              (should (lispm-kernel-plan-test--wait rt (lambda () done)))
              (should (eq status 'success))
              (should (plist-get payload :aborted)))))
      (lispm-kernel-stop rt)
      (delete-directory tmp t))))

(provide 'lispm-kernel-plan-test)

;;; lispm-kernel-plan-test.el ends here
