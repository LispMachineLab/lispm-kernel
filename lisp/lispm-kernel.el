;;; lispm-kernel.el --- LispM's kernel, a Lisp beside Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-kernel
;; Version: 0.11.3
;; Package-Requires: ((emacs "30.1"))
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

;; The kernel is a Common Lisp program, SBCL's runtime and the kernel's
;; core in one executable, that does work Emacs should not wait on, on
;; threads of its own.  Emacs runs it as a process and the two talk in
;; S-expressions, one per line:
;;
;;   Emacs   (submit ID JOB INPUT :owner O :generation G :priority P)
;;           (cancel ID)  (supersede OWNER GENERATION)  (stats)
;;   kernel  (hello :protocol 1 ...)
;;           (chunk ID DATA) ... (done ID STATUS VALUE)
;;
;; `lispm-kernel-start' runs a kernel and returns its runtime;
;; `lispm-kernel-submit' asks it for a job, and the callback hears each
;; chunk and then, once, how the request ended: `success', `failed',
;; `cancelled' or `rejected' as the kernel says, `timeout' after
;; `lispm-kernel-request-timeout', or `lost' when the kernel exits first.
;; An owner's requests of an older generation than its current one are
;; cancelled and their callbacks hear nothing more.
;;
;; What the kernel writes wakes Emacs as any process output does, and is
;; taken in a slice at a time, `lispm-kernel-slice-seconds' long, giving
;; way to typing: by a timer, or by `lispm-kernel-scheduler', which a
;; host may set to a clock of its own, as LispM Desktop does to its frame
;; clock.  Callbacks run on Emacs's thread and cannot be preempted; they
;; should be short.
;; The program comes from lispm-kernel-program.el.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defconst lispm-kernel-protocol 1
  "The protocol this Lisp speaks; a kernel saying another is refused.")

(define-error 'lispm-kernel-error "LispM kernel error")
(define-error 'lispm-kernel-wire-error "Invalid kernel wire datum" 'lispm-kernel-error)
(define-error 'lispm-kernel-state-error "Kernel state error" 'lispm-kernel-error)

(defgroup lispm-kernel nil
  "LispM's kernel: background work done in a Lisp of its own."
  :group 'applications)

(defcustom lispm-kernel-slice-seconds 0.003
  "Seconds Emacs spends taking in the kernel's messages at a time.
It gives way to typing after them; one callback can take longer."
  :type 'number)

(defcustom lispm-kernel-request-timeout 60
  "Seconds a request may take before its callback hears `timeout'.
The kernel is asked to cancel it.  Nil waits for ever."
  :type '(choice (const :tag "Never" nil) number))

(defcustom lispm-kernel-experimental-plan nil
  "When non-nil, enable experimental Plan IR via environment for local kernels.
This opts into experimental algebraic Plan IR jobs (`plan-compile',
`plan-run'), stamp-cached `read-file-range', and opt-in `P_agents'
algebraic wave scheduling without breaking older kernel executables."
  :type 'boolean)

(defcustom lispm-kernel-extensions nil
  "Alist of process-isolated sidecar extensions to mount for local kernels.
Each entry is `(NAME . PATH)', where NAME is a string or symbol matching
`[A-Za-z0-9_-]{1,64}' and PATH is an executable path or command name.
When non-nil and `lispm-kernel-start' runs a local kernel (HOST is nil),
each entry is passed as `--extension NAME=PATH'."
  :type '(alist :key-type (choice string symbol) :value-type file))

(defconst lispm-kernel-experimental-plan-wrapper-safe t
  "Non-nil when `lispm-kernel-start' activates Plan IR via environment.")

(defvar lispm-kernel-scheduler nil
  "Nil, or a function that schedules the taking in of a runtime's messages.
It is called with the runtime and returns non-nil when it took it; else a
timer does.  It calls `lispm-kernel-dispatch' later, with
`lispm-kernel-slice-seconds' bound to its budget.")

(defvar lispm-kernel-event-functions nil
  "Functions called with `(RUNTIME MESSAGE)' for kernel agent-plane events.")

(defvar lispm-kernel--runtimes nil
  "Runtimes not yet stopped, so unloading can stop them.")

(cl-defstruct (lispm-kernel-runtime (:constructor lispm-kernel--make-runtime)
                                    (:copier nil))
  "A kernel process and what Emacs keeps of its requests."
  process stderr program host hello socket-path event-handler
  (started (float-time))
  (next-id 0)
  ;; Lines received and not yet handled: INCOMING newest first, READY oldest first.
  (incoming nil) (ready nil)
  ;; Pieces of the line being received, newest first.
  (partial nil)
  timer expiry-timer
  (closed nil) (exited nil) exited-at (dispatching nil)
  (overruns 0) last-error
  (requests (make-hash-table :test #'eql))
  (generations (make-hash-table :test #'eql))
  ;; Callbacks waiting for (stats ...) and (pong ...), oldest first, with tail pointer.
  (waiters nil)
  (waiters-tail nil)
  ;; Earliest possible deadline.  Completing it early costs at most one wake.
  expiry-at)

(cl-defstruct (lispm-kernel--pending (:constructor lispm-kernel--pending) (:copier nil))
  "A request waiting for its final word."
  callback owner generation deadline)

;;;; Remote hosts and paths

(declare-function tramp-dissect-file-name "tramp" (name &optional nodefault))
(declare-function tramp-file-name-method "tramp" (vec))
(declare-function tramp-file-name-host "tramp" (vec))
(declare-function tramp-file-name-hop "tramp" (vec))

(defconst lispm-kernel-ssh-methods '("ssh" "scp" "sshx" "scpx")
  "TRAMP methods that connect directly to an SSH host.")

(defun lispm-kernel-ssh-host (path)
  "Return the TRAMP prefix of PATH when it names a single-hop SSH host, else nil."
  (when-let* (((stringp path))
              (prefix (file-remote-p path)))
    (require 'tramp)
    (with-demoted-errors "lispm-kernel-ssh-host: %S"
      (let* ((vec (tramp-dissect-file-name path))
             (method (tramp-file-name-method vec))
             (host (tramp-file-name-host vec))
             (hop (and (fboundp 'tramp-file-name-hop) (tramp-file-name-hop vec))))
        (and (member method lispm-kernel-ssh-methods)
             (null hop)
             (stringp host)
             (not (string-empty-p host))
             prefix)))))

(defun lispm-kernel-same-host-p (runtime path)
  "Return non-nil when PATH belongs to the same host as RUNTIME."
  (and runtime
       (equal (lispm-kernel-runtime-host runtime)
              (and (stringp path) (file-remote-p path)))))

(defun lispm-kernel-local-path (path)
  "Return PATH without its TRAMP remote prefix, if any."
  (if (and (stringp path) (file-remote-p path))
      (file-remote-p path 'localname)
    path))

(defun lispm-kernel-host-path (runtime path)
  "Return PATH on RUNTIME's host, adding RUNTIME's TRAMP prefix when remote."
  (let ((host (if (lispm-kernel-runtime-p runtime)
                  (lispm-kernel-runtime-host runtime)
                runtime)))
    (if (and (stringp host) (stringp path) (not (file-remote-p path)))
        (concat host path)
      path)))

;;;; Starting and stopping

(defun lispm-kernel--env-program-p (arg)
  "Return non-nil when ARG invokes `env' or GNU `genv'."
  (and (stringp arg)
       (member (file-name-nondirectory arg) '("env" "genv"))))

(defun lispm-kernel--env-state-make ()
  "Create mutable env vector `[INH-CLR INH-OVR NXT-CLR NXT-OVR INH-UNK NXT-UNK]'."
  (vector nil nil nil nil nil nil))

(defun lispm-kernel--env-state-note-unknown (state)
  "Mark STATE as having unknown file-provided vars (e.g. `--env0-from')."
  (when state
    (aset state 5 t)))

(defun lispm-kernel--env-state-unknown-p (state)
  "Return non-nil when STATE's inherited env has unknown file-provided vars."
  (and state (aref state 4)))

(defun lispm-kernel--env-state-lookup (state var)
  "Resolve VAR against inherited env STATE, falling back to `getenv'."
  (if (null state)
      (getenv var)
    (let ((entry (assoc var (aref state 1))))
      (cond
       (entry (cdr entry))
       ((aref state 0) nil)
       (t (getenv var))))))

(defun lispm-kernel--env-state-note-clear (state)
  "Record `-i' / `--ignore-environment' in env STATE."
  (when state
    (aset state 2 t)
    (aset state 3 nil)))

(defun lispm-kernel--env-state-note-unset (state var)
  "Record `-u VAR' / `--unset=VAR' in env STATE."
  (when (and state (stringp var))
    (aset state 3 (cons (cons var nil) (aref state 3)))))

(defun lispm-kernel--env-state-note-assign (state arg)
  "Record `NAME=VAL' assignment ARG in env STATE."
  (when (and state (stringp arg))
    (when-let* ((eq-pos (string-match "=" arg)))
      (aset state 3 (cons (cons (substring arg 0 eq-pos) (substring arg (1+ eq-pos)))
                          (aref state 3))))))

(defun lispm-kernel--env-state-enter-nested (state)
  "Promote accumulated child env into inherited env for a nested `env' in STATE."
  (when state
    (aset state 0 (aref state 2))
    (aset state 1 (copy-alist (aref state 3)))
    (aset state 4 (or (aref state 4) (aref state 5)))))

(defun lispm-kernel--env-opt-is-unset-p (tok)
  "Return non-nil when `env' option TOK takes an unset variable operand."
  (or (member tok '("-u" "--unset"))
      (and (string-prefix-p "-" tok)
           (not (string-prefix-p "--" tok))
           (> (length tok) 1)
           (eq (aref tok (1- (length tok))) ?u)
           (let ((k 1) (n (1- (length tok))) (ok t))
             (while (and ok (< k n))
               (unless (memq (aref tok k) '(?i ?v ?0))
                 (setq ok nil))
               (setq k (1+ k)))
             ok))))

(defun lispm-kernel--env-opt-note-short (state tok)
  "Apply short option cluster TOK flags (`-i', attached `-uVAR') to env STATE."
  (when (and state (string-prefix-p "-" tok) (not (string-prefix-p "--" tok)))
    (let ((k 1) (n (length tok)) (done nil))
      (while (and (< k n) (not done))
        (let ((ch (aref tok k)))
          (cond
           ((eq ch ?i)
            (lispm-kernel--env-state-note-clear state)
            (setq k (1+ k)))
           ((memq ch '(?v ?0))
            (setq k (1+ k)))
           ((eq ch ?u)
            (when (< (1+ k) n)
              (lispm-kernel--env-state-note-unset state (substring tok (1+ k))))
            (setq done t))
           (t (setq done t))))))))

(defun lispm-kernel--tokenize-env-s-spans (spec &optional env-state)
  "Tokenize `env -S' SPEC into `((START END . EXPANDED-TOKEN) ...)'."
  (let ((i 0)
        (len (length spec))
        (stop nil)
        (tokens '()))
    (while (and (< i len) (not stop))
      (while (and (< i len) (memq (aref spec i) '(?\s ?\t ?\n ?\r ?\v ?\f)))
        (setq i (1+ i)))
      (cond
       ((>= i len) nil)
       ((eq (aref spec i) ?#)
        (setq stop t))
       (t
        (let ((start i)
              (end i)
              (buf '())
              (quote-ch nil)
              (quoted-seen nil)
              (tok-done nil))
          (while (and (< i len) (not stop) (not tok-done)
                      (or quote-ch (not (memq (aref spec i) '(?\s ?\t ?\n ?\r ?\v ?\f)))))
            (let ((ch (aref spec i)))
              (cond
               ((and (eq quote-ch ?') (eq ch ?\\) (< (1+ i) len)
                     (memq (aref spec (1+ i)) '(?' ?\\)))
                (push (aref spec (1+ i)) buf) (setq i (+ i 2) end i))
               ((and (eq quote-ch ?') (eq ch ?'))
                (setq quote-ch nil i (1+ i) end i))
               ((eq quote-ch ?')
                (push ch buf) (setq i (1+ i) end i))
               ((and (not (eq quote-ch ?'))
                     (eq ch ?$)
                     (< (1+ i) len)
                     (eq (aref spec (1+ i)) ?{)
                     (let ((sub (substring spec (1+ i))))
                       (string-match "\\`{\\([A-Za-z_][A-Za-z0-9_]*\\)}" sub)))
                (let* ((sub (substring spec (1+ i)))
                       (var (and (string-match "\\`{\\([A-Za-z_][A-Za-z0-9_]*\\)}" sub)
                                 (match-string 1 sub)))
                       (adv (match-end 0))
                       (val (or (and var (lispm-kernel--env-state-lookup env-state var)) "")))
                  (dotimes (j (length val))
                    (push (aref val j) buf))
                  (setq i (+ i 1 adv) end i)))
               ((and (eq ch ?\\) (< (1+ i) len))
                (let ((next (aref spec (1+ i))))
                  (setq i (+ i 2))
                  (cond
                   ((eq next ?c) (setq stop t))
                   ((and (eq next ?_) (null quote-ch)) (setq tok-done t))
                   ((eq next ?_) (push ?\s buf) (setq end i))
                   ((eq next ?t) (push ?\t buf) (setq end i))
                   ((eq next ?n) (push ?\n buf) (setq end i))
                   ((eq next ?r) (push ?\r buf) (setq end i))
                   (t (push next buf) (setq end i)))))
               ((and (eq quote-ch ?\") (eq ch ?\"))
                (setq quote-ch nil i (1+ i) end i))
               ((and (null quote-ch) (memq ch '(?' ?\")))
                (setq quote-ch ch quoted-seen t i (1+ i) end i))
               (t
                (push ch buf) (setq i (1+ i) end i)))))
          (when (or buf quoted-seen)
            (push (cons start (cons end (apply #'string (nreverse buf)))) tokens))))))
    (nreverse tokens)))

(defun lispm-kernel--env-opt-takes-arg-p (tok)
  "Return non-nil when `env' option TOK consumes the following argument."
  (or (member tok '("-u" "--unset" "-C" "--chdir" "-P" "-a" "--argv0" "--env0-from" "-L" "-U"))
      (and (string-prefix-p "-" tok)
           (not (string-prefix-p "--" tok))
           (> (length tok) 1)
           (let ((k 1) (n (length tok)) (takes-arg nil))
             (while (< k n)
               (let ((ch (aref tok k)))
                 (cond
                  ((memq ch '(?i ?v ?0)) (setq k (1+ k)))
                  ((and (= k (1- n)) (memq ch '(?u ?C ?P ?a ?L ?U)))
                   (setq takes-arg t k n))
                  (t (setq k n)))))
             takes-arg))))

(defun lispm-kernel--env-token-is-split-p (tok)
  "Return non-nil when `env' option TOK invokes `-S' or `--split-string'."
  (or (member tok '("-S" "--split-string"))
      (string-prefix-p "--split-string=" tok)
      (and (string-prefix-p "-" tok)
           (not (string-prefix-p "--" tok))
           (> (length tok) 1)
           (let ((k 1) (n (length tok)) (hit nil))
             (while (< k n)
               (let ((ch (aref tok k)))
                 (cond
                  ((memq ch '(?i ?v ?0)) (setq k (1+ k)))
                  ((eq ch ?S) (setq hit t k n))
                  (t (setq k n)))))
             hit))))

(defun lispm-kernel--env-known-noarg-opt-p (tok)
  "Return non-nil when `env' option TOK is known not to consume the next arg."
  (or (member tok '("-" "-i" "-v" "-0" "--ignore-environment" "--debug" "--null"
                    "--block-signal" "--default-signal" "--ignore-signal"
                    "--list-signal-handling"))
      (cl-some (lambda (prefix) (string-prefix-p prefix tok))
               '("--unset=" "--chdir=" "--argv0=" "--env0-from="
                 "--block-signal=" "--default-signal=" "--ignore-signal="))
      (and (string-prefix-p "-" tok)
           (not (string-prefix-p "--" tok))
           (> (length tok) 1)
           (let ((k 1) (n (length tok)) (ok t))
             (while (and ok (< k n))
               (let ((ch (aref tok k)))
                 (cond
                  ((memq ch '(?i ?v ?0)) (setq k (1+ k)))
                  ((and (memq ch '(?u ?C ?P ?a ?L ?U)) (< (1+ k) n))
                   (setq k n))
                  (t (setq ok nil)))))
             ok))))

(defun lispm-kernel--splice-nested-raw (spec raw-start raw-end opts-done depth &optional env-state)
  "Splice Plan IR env into nested `-S' raw slice [RAW-START, RAW-END) of SPEC."
  (let ((raw (substring spec raw-start raw-end)))
    (cond
     ((and (>= (length raw) 2)
           (memq (aref raw 0) '(?' ?\"))
           (eq (aref raw (1- (length raw))) (aref raw 0)))
      (let ((inner (substring raw 1 (1- (length raw)))))
        (if (or (string-match-p "\\\\" inner)
                (and (eq (aref raw 0) ?\")
                     (string-match-p "\\${[A-Za-z_][A-Za-z0-9_]*}" inner)))
            (list spec 'nested-s opts-done nil)
          (let ((sub (lispm-kernel--splice-env-s-plan inner opts-done nil (1+ depth) env-state)))
            (if (eq (nth 1 sub) t)
                (if (or (and (eq (aref raw 0) ?') (string-match-p "'" (nth 0 sub)))
                        (and (eq (aref raw 0) ?\") (string-match-p "\"" (nth 0 sub))))
                    (list spec 'nested-s opts-done nil)
                  (list (concat (substring spec 0 (1+ raw-start))
                                (nth 0 sub)
                                (substring spec (1- raw-end)))
                        t (nth 2 sub) (nth 3 sub)))
              (list spec (nth 1 sub) (nth 2 sub) (nth 3 sub)))))))
     ((string-match-p "\\${[A-Za-z_][A-Za-z0-9_]*}" raw)
      (list spec 'nested-s opts-done nil))
     ((not (string-match-p "['\"\\\\]" raw))
      (let ((sub (lispm-kernel--splice-env-s-plan raw opts-done nil (1+ depth) env-state)))
        (if (eq (nth 1 sub) t)
            (list (concat (substring spec 0 raw-start)
                          "'" (nth 0 sub) "'"
                          (substring spec raw-end))
                  t (nth 2 sub) (nth 3 sub))
          (list spec (nth 1 sub) (nth 2 sub) (nth 3 sub)))))
     (t (list spec 'nested-s opts-done nil)))))

(defun lispm-kernel--splice-env-s-plan (spec opts-done need-operand &optional depth env-state)
  "Splice Plan IR env into `env -S' SPEC; return (SPEC STATUS OPTS-DONE NEED-OP)."
  (if (lispm-kernel--env-state-unknown-p env-state)
      (list spec 'nested-s opts-done need-operand)
    (let ((spans (lispm-kernel--tokenize-env-s-spans spec env-state))
        (d (or depth 0))
        (insert-pos nil)
        (spliced-spec nil)
        (need-split nil)
        (nested-s nil))
    (while (and spans (null insert-pos) (null spliced-spec) (not nested-s))
      (let* ((entry (pop spans))
             (pos (car entry))
             (end (cadr entry))
             (tok (cddr entry)))
        (cond
         (need-split
          (setq need-split nil)
          (if (< d 8)
              (let ((res (lispm-kernel--splice-nested-raw spec pos end opts-done d env-state)))
                (pcase (nth 1 res)
                  ('t (setq spliced-spec (nth 0 res)))
                  ('need-split (setq need-split t opts-done (nth 2 res) need-operand (nth 3 res)))
                  ('nested-s (setq nested-s t))
                  (_ (setq opts-done (nth 2 res) need-operand (nth 3 res)))))
            (setq nested-s t)))
         (need-operand
          (when (eq need-operand 'unset)
            (lispm-kernel--env-state-note-unset env-state tok))
          (setq need-operand nil))
         ((and (not opts-done) (equal tok "--"))
          (setq opts-done t))
         ((and (not opts-done) (lispm-kernel--env-token-is-split-p tok))
          (lispm-kernel--env-opt-note-short env-state tok)
          (if (< d 8)
              (let* ((raw-tok (substring spec pos end))
                     (quoted-tok (and (>= (length raw-tok) 2)
                                      (memq (aref raw-tok 0) '(?' ?\"))
                                      (eq (aref raw-tok (1- (length raw-tok))) (aref raw-tok 0))
                                      (not (string-match-p "\\\\" (substring raw-tok 1 (1- (length raw-tok)))))
                                      (not (and (eq (aref raw-tok 0) ?\")
                                                (string-match-p "\\${[A-Za-z_][A-Za-z0-9_]*}"
                                                                (substring raw-tok 1 (1- (length raw-tok))))))))
                     (tok-start (if quoted-tok (1+ pos) pos))
                     (tok-end (if quoted-tok (1- end) end))
                     (eff-tok (if quoted-tok (substring raw-tok 1 (1- (length raw-tok))) raw-tok)))
                (cond
                 ((member tok '("-S" "--split-string"))
                  (if spans
                      (let* ((nxt (pop spans))
                             (res (lispm-kernel--splice-nested-raw
                                   spec (car nxt) (cadr nxt) opts-done d env-state)))
                        (pcase (nth 1 res)
                          ('t (setq spliced-spec (nth 0 res)))
                          ('need-split (setq need-split t opts-done (nth 2 res) need-operand (nth 3 res)))
                          ('nested-s (setq nested-s t))
                          (_ (setq opts-done (nth 2 res) need-operand (nth 3 res)))))
                    (setq need-split t)))
                 ((string-prefix-p "--split-string=" eff-tok)
                  (let* ((val-start (+ tok-start (length "--split-string=")))
                         (res (if quoted-tok
                                  (let ((sub (lispm-kernel--splice-env-s-plan
                                              (substring spec val-start tok-end) opts-done nil (1+ d) env-state))
                                        (qch (aref raw-tok 0)))
                                    (if (eq (nth 1 sub) t)
                                        (if (or (and (eq qch ?') (string-match-p "'" (nth 0 sub)))
                                                (and (eq qch ?\") (string-match-p "\"" (nth 0 sub))))
                                            (list spec 'nested-s opts-done nil)
                                          (list (concat (substring spec 0 val-start)
                                                        (nth 0 sub)
                                                        (substring spec tok-end))
                                                t (nth 2 sub) (nth 3 sub)))
                                      (list spec (nth 1 sub) (nth 2 sub) (nth 3 sub))))
                                (lispm-kernel--splice-nested-raw spec val-start tok-end opts-done d env-state))))
                    (pcase (nth 1 res)
                      ('t (setq spliced-spec (nth 0 res)))
                      ('need-split (setq need-split t opts-done (nth 2 res) need-operand (nth 3 res)))
                      ('nested-s (setq nested-s t))
                      (_ (setq opts-done (nth 2 res) need-operand (nth 3 res))))))
                 ((string-match "\\`-[iv0]*S" eff-tok)
                  (let* ((plen (match-end 0))
                         (val-start (+ tok-start plen))
                         (res (cond
                               ((< val-start tok-end)
                                (if quoted-tok
                                    (let ((sub (lispm-kernel--splice-env-s-plan
                                                (substring spec val-start tok-end) opts-done nil (1+ d) env-state))
                                          (qch (aref raw-tok 0)))
                                      (if (eq (nth 1 sub) t)
                                          (if (or (and (eq qch ?') (string-match-p "'" (nth 0 sub)))
                                                  (and (eq qch ?\") (string-match-p "\"" (nth 0 sub))))
                                              (list spec 'nested-s opts-done nil)
                                            (list (concat (substring spec 0 val-start)
                                                          (nth 0 sub)
                                                          (substring spec tok-end))
                                                  t (nth 2 sub) (nth 3 sub)))
                                        (list spec (nth 1 sub) (nth 2 sub) (nth 3 sub))))
                                  (lispm-kernel--splice-nested-raw spec val-start tok-end opts-done d env-state)))
                               (spans
                                (let ((nxt (pop spans)))
                                  (lispm-kernel--splice-nested-raw
                                   spec (car nxt) (cadr nxt) opts-done d env-state)))
                               (t (list spec 'need-split opts-done nil)))))
                    (pcase (nth 1 res)
                      ('t (setq spliced-spec (nth 0 res)))
                      ('need-split (setq need-split t opts-done (nth 2 res) need-operand (nth 3 res)))
                      ('nested-s (setq nested-s t))
                      (_ (setq opts-done (nth 2 res) need-operand (nth 3 res))))))
                 (t (setq nested-s t))))
            (setq nested-s t)))
         ((and (not opts-done) (lispm-kernel--env-opt-takes-arg-p tok))
          (lispm-kernel--env-opt-note-short env-state tok)
          (when (equal tok "--env0-from")
            (lispm-kernel--env-state-note-unknown env-state))
          (setq need-operand (if (lispm-kernel--env-opt-is-unset-p tok) 'unset t)))
         ((or (equal tok "-")
              (and (not opts-done) (member tok '("-i" "--ignore-environment"))))
          (lispm-kernel--env-state-note-clear env-state))
         ((and (not opts-done) (string-prefix-p "--unset=" tok))
          (lispm-kernel--env-state-note-unset env-state (substring tok (length "--unset="))))
         ((and (not opts-done) (string-prefix-p "--env0-from=" tok))
          (lispm-kernel--env-state-note-unknown env-state))
         ((and (not opts-done) (string-prefix-p "-" tok))
          (if (lispm-kernel--env-known-noarg-opt-p tok)
              (lispm-kernel--env-opt-note-short env-state tok)
            (setq nested-s t)))
         ((string-match-p "=" tok)
          (lispm-kernel--env-state-note-assign env-state tok))
         ((lispm-kernel--env-program-p tok)
          (setq opts-done nil)
          (lispm-kernel--env-state-enter-nested env-state))
         (t
          (setq insert-pos pos)))))
    (cond
     (spliced-spec
      (list spliced-spec t opts-done nil))
     (need-split
      (list spec 'need-split opts-done need-operand))
     (nested-s
      (list spec 'nested-s opts-done need-operand))
     (insert-pos
      (list (concat (substring spec 0 insert-pos)
                    "LISPM_KERNEL_EXPERIMENTAL_PLAN=1 "
                    (substring spec insert-pos))
            t opts-done nil))
     (t
      (list spec nil opts-done need-operand))))))

(defun lispm-kernel--inject-env-plan (command)
  "Insert `LISPM_KERNEL_EXPERIMENTAL_PLAN=1' after `env' options in COMMAND."
  (let ((rest (copy-sequence (cdr command)))
        (opts-done nil)
        (need-operand nil)
        (need-split nil)
        (inserted nil)
        (nested-s nil)
        (env-state (lispm-kernel--env-state-make))
        (out (list (car command))))
    (while (and rest (not nested-s))
      (let ((a (pop rest)))
        (cond
         (inserted (push a out))
         (need-split
          (setq need-split nil)
          (if (stringp a)
              (let ((res (lispm-kernel--splice-env-s-plan a opts-done need-operand 0 env-state)))
                (pcase (nth 1 res)
                  ('nested-s (setq nested-s t))
                  ('need-split
                   (push (nth 0 res) out)
                   (setq need-split t
                         opts-done (nth 2 res)
                         need-operand (nth 3 res)))
                  (_
                   (push (nth 0 res) out)
                   (when (eq (nth 1 res) t) (setq inserted t))
                   (setq opts-done (nth 2 res)
                         need-operand (nth 3 res)))))
            (setq nested-s t)))
         (need-operand
          (when (eq need-operand 'unset)
            (lispm-kernel--env-state-note-unset env-state a))
          (setq need-operand nil)
          (push a out))
         ((not (stringp a))
          (push "LISPM_KERNEL_EXPERIMENTAL_PLAN=1" out)
          (setq inserted t)
          (push a out))
         ((and (not opts-done)
               (string-prefix-p "-" a)
               (not (string-prefix-p "--" a))
               (> (length a) 2)
               (memq (aref a 1) '(?i ?v ?0)))
          (when (eq (aref a 1) ?i)
            (lispm-kernel--env-state-note-clear env-state))
          (push (substring a 0 2) out)
          (push (concat "-" (substring a 2)) rest))
         ((and (not opts-done) (equal a "--"))
          (setq opts-done t)
          (push a out))
         ((and (not opts-done) (member a '("-S" "--split-string")) rest (stringp (car rest)))
          (let ((res (lispm-kernel--splice-env-s-plan (pop rest) opts-done need-operand 0 env-state)))
            (pcase (nth 1 res)
              ('nested-s (setq nested-s t))
              ('need-split
               (push a out)
               (push (nth 0 res) out)
               (setq need-split t
                     opts-done (nth 2 res)
                     need-operand (nth 3 res)))
              (_
               (push a out)
               (push (nth 0 res) out)
               (when (eq (nth 1 res) t) (setq inserted t))
               (setq opts-done (nth 2 res)
                     need-operand (nth 3 res))))))
         ((and (not opts-done) (string-prefix-p "-S" a) (> (length a) 2))
          (let ((res (lispm-kernel--splice-env-s-plan (substring a 2) opts-done need-operand 0 env-state)))
            (pcase (nth 1 res)
              ('nested-s (setq nested-s t))
              ('need-split
               (push (concat "-S" (nth 0 res)) out)
               (setq need-split t
                     opts-done (nth 2 res)
                     need-operand (nth 3 res)))
              (_
               (push (concat "-S" (nth 0 res)) out)
               (when (eq (nth 1 res) t) (setq inserted t))
               (setq opts-done (nth 2 res)
                     need-operand (nth 3 res))))))
         ((and (not opts-done) (string-prefix-p "--split-string=" a))
          (let ((res (lispm-kernel--splice-env-s-plan
                      (substring a (length "--split-string=")) opts-done need-operand 0 env-state)))
            (pcase (nth 1 res)
              ('nested-s (setq nested-s t))
              ('need-split
               (push (concat "--split-string=" (nth 0 res)) out)
               (setq need-split t
                     opts-done (nth 2 res)
                     need-operand (nth 3 res)))
              (_
               (push (concat "--split-string=" (nth 0 res)) out)
               (when (eq (nth 1 res) t) (setq inserted t))
               (setq opts-done (nth 2 res)
                     need-operand (nth 3 res))))))
         ((and (not opts-done) (lispm-kernel--env-opt-takes-arg-p a))
          (lispm-kernel--env-opt-note-short env-state a)
          (when (equal a "--env0-from")
            (lispm-kernel--env-state-note-unknown env-state))
          (push a out)
          (let ((unset-p (lispm-kernel--env-opt-is-unset-p a)))
            (if rest
                (let ((operand (pop rest)))
                  (when unset-p
                    (lispm-kernel--env-state-note-unset env-state operand))
                  (push operand out))
              (setq need-operand (if unset-p 'unset t)))))
         ((or (equal a "-")
              (and (not opts-done) (member a '("-i" "--ignore-environment"))))
          (lispm-kernel--env-state-note-clear env-state)
          (push a out))
         ((and (not opts-done) (string-prefix-p "--unset=" a))
          (lispm-kernel--env-state-note-unset env-state (substring a (length "--unset=")))
          (push a out))
         ((and (not opts-done) (string-prefix-p "--env0-from=" a))
          (lispm-kernel--env-state-note-unknown env-state)
          (push a out))
         ((and (not opts-done) (string-prefix-p "-" a))
          (if (lispm-kernel--env-known-noarg-opt-p a)
              (progn
                (lispm-kernel--env-opt-note-short env-state a)
                (push a out))
            (setq nested-s t)))
         ((string-match-p "=" a)
          (lispm-kernel--env-state-note-assign env-state a)
          (push a out))
         ((lispm-kernel--env-program-p a)
          (setq opts-done nil)
          (lispm-kernel--env-state-enter-nested env-state)
          (push a out))
         (t
          (push "LISPM_KERNEL_EXPERIMENTAL_PLAN=1" out)
          (setq inserted t)
          (push a out)))))
    (if (and inserted (not nested-s))
        (cons (nreverse out) t)
      (cons command nil))))

(defun lispm-kernel--env-clears-inherited-plan-p (command)
  "Return non-nil when `env' COMMAND clears or unsets inherited Plan IR env."
  (let ((rest (copy-sequence (cdr command)))
        (opts-done nil)
        (clears nil)
        (expansions 0)
        (env-state (lispm-kernel--env-state-make)))
    (while (and rest (not clears))
      (let ((a (pop rest)))
        (cond
         ((not (stringp a)) (setq rest nil))
         ((and (not opts-done) (equal a "--")) (setq opts-done t))
         ((and (not opts-done)
               (string-prefix-p "-" a)
               (not (string-prefix-p "--" a))
               (> (length a) 2)
               (memq (aref a 1) '(?i ?v ?0)))
          (when (eq (aref a 1) ?i)
            (setq clears t))
          (push (concat "-" (substring a 2)) rest))
         ((or (equal a "-")
              (and (not opts-done)
                   (member a '("-i" "--ignore-environment"
                               "-uLISPM_KERNEL_EXPERIMENTAL_PLAN"
                               "--unset=LISPM_KERNEL_EXPERIMENTAL_PLAN"))))
          (setq clears t))
         ((and (not opts-done) (member a '("-u" "--unset")))
          (let ((var (pop rest)))
            (if (equal var "LISPM_KERNEL_EXPERIMENTAL_PLAN")
                (setq clears t)
              (lispm-kernel--env-state-note-unset env-state var))))
         ((and (not opts-done) (string-prefix-p "-u" a) (> (length a) 2))
          (lispm-kernel--env-state-note-unset env-state (substring a 2)))
         ((and (not opts-done) (string-prefix-p "--unset=" a))
          (lispm-kernel--env-state-note-unset env-state (substring a (length "--unset="))))
         ((and (not opts-done) (< expansions 16) (member a '("-S" "--split-string"))
               rest (stringp (car rest)))
          (setq expansions (1+ expansions)
                rest (append (mapcar #'cddr (lispm-kernel--tokenize-env-s-spans (pop rest) env-state)) rest)))
         ((and (not opts-done) (< expansions 16) (string-prefix-p "-S" a) (> (length a) 2))
          (setq expansions (1+ expansions)
                rest (append (mapcar #'cddr (lispm-kernel--tokenize-env-s-spans (substring a 2) env-state)) rest)))
         ((and (not opts-done) (< expansions 16) (string-prefix-p "--split-string=" a))
          (setq expansions (1+ expansions)
                rest (append (mapcar #'cddr (lispm-kernel--tokenize-env-s-spans
                                             (substring a (length "--split-string=")) env-state))
                             rest)))
         ((and (not opts-done) (equal a "--env0-from"))
          (pop rest)
          (setq clears t))
         ((and (not opts-done) (string-prefix-p "--env0-from=" a))
          (setq clears t))
         ((and (not opts-done) (lispm-kernel--env-opt-takes-arg-p a))
          (pop rest))
         ((and (not opts-done) (string-prefix-p "--" a))
          (unless (lispm-kernel--env-known-noarg-opt-p a)
            (setq clears t)))
         ((and (not opts-done) (string-prefix-p "-" a)) nil)
         ((string-match-p "=" a)
          (lispm-kernel--env-state-note-assign env-state a)
          (when (string-prefix-p "LISPM_KERNEL_EXPERIMENTAL_PLAN=" a)
            (let ((val (substring a (length "LISPM_KERNEL_EXPERIMENTAL_PLAN="))))
              (when (or (zerop (length val))
                        (member (downcase val) '("0" "false" "no" "off")))
                (setq clears t)))))
         ((lispm-kernel--env-program-p a)
          (setq opts-done nil)
          (lispm-kernel--env-state-enter-nested env-state))
         (t (setq rest nil)))))
    clears))

(defun lispm-kernel--extension-args (extensions)
  "Validate EXTENSIONS alist and return `--extension NAME=PATH' CLI arguments.
Signals `lispm-kernel-state-error' on malformed or improper lists, invalid
names, duplicate extension names, remote TRAMP paths, or empty paths.
Relative paths resolve deterministically against `~/' (independent of the
invoking buffer's `default-directory'); bare command names pass through."
  (unless (proper-list-p extensions)
    (signal 'lispm-kernel-state-error
            (list (format "Invalid lispm-kernel-extensions (expected proper alist): %S" extensions))))
  (let ((seen (make-hash-table :test #'equal))
        (base-dir (expand-file-name "~/"))
        (args nil))
    (dolist (entry extensions (nreverse args))
      (unless (consp entry)
        (signal 'lispm-kernel-state-error
                (list (format "Invalid extension entry (expected (NAME . PATH)): %S" entry))))
      (let* ((raw-name (car entry))
             (raw-path (cdr entry))
             (name (cond
                    ((stringp raw-name) raw-name)
                    ((and (symbolp raw-name) (not (null raw-name)) (not (keywordp raw-name)))
                     (symbol-name raw-name))
                    (t nil))))
        (unless (and (stringp name)
                     (string-match-p "\\`[A-Za-z0-9_-]\\{1,64\\}\\'" name))
          (signal 'lispm-kernel-state-error
                  (list (format "Invalid extension name (use [A-Za-z0-9_-], 1..64 chars): %S"
                                raw-name))))
        (when (gethash name seen)
          (signal 'lispm-kernel-state-error
                  (list (format "Duplicate extension name in lispm-kernel-extensions: %s" name))))
        (unless (and (stringp raw-path) (not (string-empty-p raw-path)))
          (signal 'lispm-kernel-state-error
                  (list (format "Invalid extension path for %s: %S" name raw-path))))
        (when (file-remote-p raw-path)
          (signal 'lispm-kernel-state-error
                  (list (format "Remote TRAMP extension path is not allowed for local kernel %s: %s"
                                name raw-path))))
        (puthash name t seen)
        (let ((resolved (if (or (file-name-directory raw-path)
                                (string-prefix-p "~" raw-path))
                            (expand-file-name raw-path base-dir)
                          raw-path)))
          (push "--extension" args)
          (push (format "%s=%s" name resolved) args))))))

(defun lispm-kernel-mounted-extensions (runtime)
  "Return the mounted extension list advertised in RUNTIME's `hello' greeting."
  (and (lispm-kernel-runtime-p runtime)
       (plist-get (lispm-kernel-runtime-hello runtime) :extensions)))

(defun lispm-kernel-start (program &optional host)
  "Run the kernel PROGRAM and return its runtime.
PROGRAM is an executable file, or a command list (EXECUTABLE . ARGS) such
as an SSH command running the kernel on HOST (a TRAMP remote prefix, or
nil for this computer).  Its standard error goes to the buffer
\" *lispm-kernel*\" (or \" *lispm-kernel HOST*\" when HOST is given)."
  (let* ((base-command (cond
                        ((consp program) program)
                        ((stringp program) (list program))
                        (t nil)))
         (opt-in-local (and lispm-kernel-experimental-plan (null host)))
         (env-wrapper (and opt-in-local
                           (consp base-command)
                           (lispm-kernel--env-program-p (car base-command))))
         (env-res (and env-wrapper (lispm-kernel--inject-env-plan base-command)))
         (env-injected (and env-res (cdr env-res)))
         (_ (when (and env-wrapper (not env-injected)
                       (lispm-kernel--env-clears-inherited-plan-p base-command))
              (signal 'lispm-kernel-state-error
                      (list (format "Cannot inject LISPM_KERNEL_EXPERIMENTAL_PLAN into env -i command: %S"
                                    program)))))
         (ext-args (when (and lispm-kernel-extensions (null host))
                     (lispm-kernel--extension-args lispm-kernel-extensions)))
         (base-cmd (if env-injected (car env-res) base-command))
         (command (if (and (consp base-cmd) ext-args)
                      (append base-cmd ext-args)
                    base-cmd)))
    (unless (and (consp command)
                 (cl-every #'stringp command)
                 (if (consp program)
                     (if (file-name-absolute-p (car command))
                         (file-executable-p (car command))
                       (executable-find (car command)))
                   (file-executable-p (car command))))
      (signal 'lispm-kernel-state-error
              (list (format "No kernel program to run: %S" program))))
    (let* ((runtime (lispm-kernel--make-runtime :program program :host host))
           (default-directory (expand-file-name "~/"))
           (process-environment
            (if (and opt-in-local (not env-injected))
                (cons "LISPM_KERNEL_EXPERIMENTAL_PLAN=1" process-environment)
              process-environment))
           (buffer (get-buffer-create (if host (format " *lispm-kernel %s*" host) " *lispm-kernel*")))
           (stderr (make-pipe-process :name "lispm-kernel stderr" :buffer buffer :noquery t
                                      :coding 'utf-8-unix
                                      :filter #'lispm-kernel--stderr-filter)))
      (setf (lispm-kernel-runtime-stderr runtime) stderr
            (lispm-kernel-runtime-process runtime)
            (make-process :name (if host (format "lispm-kernel<%s>" host) "lispm-kernel")
                          :command command :connection-type 'pipe
                          :noquery t :coding 'utf-8-unix :stderr stderr
                          :filter (lambda (_process string) (lispm-kernel--filter runtime string))
                          :sentinel (lambda (process _event) (lispm-kernel--sentinel runtime process))))
      (push runtime lispm-kernel--runtimes)
      runtime)))

(defun lispm-kernel--read-tcp-endpoint (socket-path)
  "Read `(:host HOST :port PORT)' from Windows endpoint descriptor SOCKET-PATH."
  (when (file-readable-p socket-path)
    (with-temp-buffer
      (insert-file-contents socket-path)
      (let ((data (condition-case nil
                      (read (current-buffer))
                    ((end-of-file invalid-read-syntax) nil))))
        (when (and (listp data)
                   (stringp (plist-get data :host))
                   (integerp (plist-get data :port)))
          data)))))

(defun lispm-kernel-connect (socket-path &optional host)
  "Connect to a persistent LispM kernel listening on SOCKET-PATH.
On Unix, SOCKET-PATH is a Unix domain socket.  On Windows, SOCKET-PATH is
a descriptor file written by `lispm-kernel --socket' containing loopback TCP
endpoint `(:host HOST :port PORT)'.  Return a live `lispm-kernel-runtime'.
HOST, when given, names the TRAMP host prefix for remote path translation."
  (unless (and (stringp socket-path) (not (string-empty-p socket-path)))
    (signal 'lispm-kernel-state-error
            (list (format "Invalid kernel socket path: %S" socket-path))))
  (let* ((runtime (lispm-kernel--make-runtime :program socket-path
                                              :socket-path socket-path
                                              :host host))
         (proc-name (format "lispm-kernel<%s>" (file-name-nondirectory socket-path)))
         (filter (lambda (_process string) (lispm-kernel--filter runtime string)))
         (sentinel (lambda (process _event) (lispm-kernel--sentinel runtime process))))
    (setf (lispm-kernel-runtime-process runtime)
          (if (eq system-type 'windows-nt)
              (let ((endpoint (lispm-kernel--read-tcp-endpoint socket-path)))
                (unless endpoint
                  (signal 'lispm-kernel-state-error
                          (list (format "Cannot read Windows kernel endpoint: %s" socket-path))))
                (make-network-process
                 :name proc-name
                 :family 'ipv4
                 :host (plist-get endpoint :host)
                 :service (plist-get endpoint :port)
                 :coding 'utf-8-unix
                 :noquery t
                 :filter filter
                 :sentinel sentinel))
            (make-network-process
             :name proc-name
             :family 'local
             :service socket-path
             :coding 'utf-8-unix
             :noquery t
             :filter filter
             :sentinel sentinel)))
    (push runtime lispm-kernel--runtimes)
    runtime))

(defun lispm-kernel-detach (runtime)
  "Close Emacs's socket connection to RUNTIME without stopping its daemon.
Active `P_agents' sessions inside the kernel stay alive for reconnect."
  (when runtime
    (lispm-kernel-stop runtime)))

(defun lispm-kernel-quit (runtime)
  "Ask RUNTIME's kernel daemon to shut down cleanly and close its client."
  (when (lispm-kernel-live-p runtime)
    (ignore-errors (lispm-kernel--send runtime '(quit))))
  (when runtime
    (lispm-kernel-stop runtime)))

(defun lispm-kernel-feature-p (runtime feature)
  "Return non-nil when live RUNTIME advertises capability FEATURE."
  (and (lispm-kernel-live-p runtime)
       (memq feature (plist-get (lispm-kernel-runtime-hello runtime) :features))
       t))

(defun lispm-kernel--stderr-filter (process string)
  "Keep the last 64 KiB of STRING printed by kernel PROCESS on standard error."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert string)
        (when (> (buffer-size) 65536)
          (delete-region (point-min) (- (point-max) 65536)))))))

(defun lispm-kernel-live-p (runtime)
  "Return non-nil while RUNTIME's kernel runs and takes requests."
  (and runtime
       (not (lispm-kernel-runtime-closed runtime))
       (not (lispm-kernel-runtime-exited runtime))
       (process-live-p (lispm-kernel-runtime-process runtime))
       t))

(defun lispm-kernel-why-not-running (runtime)
  "Return why RUNTIME's kernel does not run, a sentence, or nil while it does.
A kernel whose exit Emacs has not heard of yet says so from its process."
  (unless (lispm-kernel-live-p runtime)
    (or (lispm-kernel-runtime-last-error runtime)
        (lispm-kernel-runtime-exited runtime)
        (and (lispm-kernel-runtime-closed runtime) "the kernel was stopped")
        (let ((process (lispm-kernel-runtime-process runtime)))
          (format "the kernel exited (%s %s)" (process-status process) (process-exit-status process))))))

(defun lispm-kernel-pending-p (runtime)
  "Return non-nil while RUNTIME has requests waiting or messages to take in."
  (and (not (lispm-kernel-runtime-closed runtime))
       (or (> (hash-table-count (lispm-kernel-runtime-requests runtime)) 0)
           (lispm-kernel-runtime-waiters runtime)
           (lispm-kernel--lines-p runtime))
       t))

(defun lispm-kernel--cancel-timers (runtime)
  "Cancel all active dispatch and expiry timers of RUNTIME."
  (dolist (timer (list (lispm-kernel-runtime-timer runtime) (lispm-kernel-runtime-expiry-timer runtime)))
    (when timer (cancel-timer timer)))
  (setf (lispm-kernel-runtime-timer runtime) nil
        (lispm-kernel-runtime-expiry-timer runtime) nil
        (lispm-kernel-runtime-expiry-at runtime) nil))

(defun lispm-kernel-stop (runtime)
  "Stop RUNTIME's kernel at once, without waiting for its work.
Callbacks waiting hear nothing more."
  (unless (lispm-kernel-runtime-closed runtime)
    (setf (lispm-kernel-runtime-closed runtime) t)
    (setq lispm-kernel--runtimes (delq runtime lispm-kernel--runtimes))
    (lispm-kernel--cancel-timers runtime)
    (clrhash (lispm-kernel-runtime-requests runtime))
    (setf (lispm-kernel-runtime-waiters runtime) nil
          (lispm-kernel-runtime-waiters-tail runtime) nil
          (lispm-kernel-runtime-incoming runtime) nil
          (lispm-kernel-runtime-ready runtime) nil
          (lispm-kernel-runtime-partial runtime) nil)
    (dolist (process (list (lispm-kernel-runtime-process runtime) (lispm-kernel-runtime-stderr runtime)))
      (when (process-live-p process)
        (delete-process process)))
    (dolist (fn lispm-kernel-event-functions)
      (lispm-kernel--call runtime fn runtime '(runtime-lost)))))

(defun lispm-kernel-unload-function ()
  "Stop every kernel before `unload-feature' removes this library."
  (mapc #'lispm-kernel-stop (copy-sequence lispm-kernel--runtimes))
  nil)

;;;; Sending

(defun lispm-kernel--wire-symbol-p (symbol)
  "Return non-nil when SYMBOL's name reads back as that symbol in the kernel.
Allowed characters are ASCII letters, digits and `_/*+<>=!?-', after the
leading colon for a keyword, not starting with `?' and not a number token
such as `1+' or `e1'."
  (let ((name (string-remove-prefix ":" (symbol-name symbol))))
    (and (string-match-p "\\`[a-zA-Z0-9_/*+<>=!-][a-zA-Z0-9_/*+<>=!?-]*\\'" name)
         (not (and (string-match-p "[0-9]" name)
                   (string-match-p "\\`[-+.eE0-9]+\\'" name))))))

(defun lispm-kernel--wire-p (datum &optional depth)
  "Return non-nil when DATUM at nesting DEPTH can cross the wire to the kernel.
Allowed values are integers, strings, plain symbols, proper lists and
vectors of them, nested at most 63 deep so the enclosing command is at
most 64 deep."
  (let ((depth (or depth 0)))
    (and (<= depth 63)
         (cond ((or (null datum) (eq datum t) (integerp datum) (stringp datum)) t)
               ((symbolp datum) (lispm-kernel--wire-symbol-p datum))
               ((consp datum)
                (and (proper-list-p datum)
                     (cl-every (lambda (item) (lispm-kernel--wire-p item (1+ depth))) datum)))
               ((vectorp datum)
                (cl-every (lambda (item) (lispm-kernel--wire-p item (1+ depth))) datum))))))

(defun lispm-kernel--plain (datum)
  "Return DATUM normalized for wire serialization.
Text properties are stripped from strings, and unibyte UTF-8 strings (such
as `json-serialize' output) are decoded into multibyte characters so
`prin1-to-string' does not emit raw octal byte escapes."
  (cond ((stringp datum)
         (let ((s (substring-no-properties datum)))
           (if (multibyte-string-p s)
               s
             (decode-coding-string s 'utf-8))))
        ((proper-list-p datum) (mapcar #'lispm-kernel--plain datum))
        ((and (vectorp datum) (not (stringp datum))) (vconcat (mapcar #'lispm-kernel--plain datum)))
        (t datum)))

(defun lispm-kernel--send (runtime form)
  "Send FORM to RUNTIME's kernel, on one line."
  (let ((print-escape-newlines t)
        (print-escape-control-characters t)
        (print-escape-nonascii nil)
        (print-escape-multibyte nil)
        (print-length nil)
        (print-level nil)
        (print-circle nil)
        ;; (quote x) as it is, not 'x, which the kernel does not read.
        (print-quoted nil)
        (print-integers-as-characters nil))
    (process-send-string (lispm-kernel-runtime-process runtime)
                         (concat (prin1-to-string form) "\n"))))

(cl-defun lispm-kernel-submit (runtime job input &key (owner 0) (generation 0) (priority 0)
                                       on-result (timeout lispm-kernel-request-timeout))
  "Ask RUNTIME's kernel for JOB, a symbol, with INPUT; return the request's id.
INPUT is made of integers, strings, plain symbols, lists and vectors.
ON-RESULT is called with KIND and VALUE for each `chunk' the job emits,
then once with how the request ended: `success' and its result,
`failed' and why, `cancelled', or `rejected' and why (`capacity',
`stale', `unknown-job'); `timeout' when it takes longer than TIMEOUT
seconds, the kernel being asked to cancel it; `lost' when the kernel
exits first.  OWNER's requests of a GENERATION older than one submitted
or superseded later are cancelled, and their callbacks hear nothing
more.  Of PRIORITY, -100 to 100, a higher one runs first."
  (unless (lispm-kernel-live-p runtime)
    (signal 'lispm-kernel-state-error '("The kernel is not running")))
  (setq input (lispm-kernel--plain input))
  (unless (and (symbolp job) (lispm-kernel--wire-p job) (lispm-kernel--wire-p input))
    (signal 'lispm-kernel-wire-error
            (list (format "Only integers, strings, symbols, lists and vectors go to the kernel: %S"
                          input))))
  (unless (and (integerp owner) (integerp generation) (integerp priority) (<= -100 priority 100))
    (signal 'lispm-kernel-wire-error
            '("Owner and generation are integers, priority one from -100 to 100")))
  (let ((generations (lispm-kernel-runtime-generations runtime)))
    (when (< generation (gethash owner generations 0))
      (signal 'lispm-kernel-state-error
              (list (format "Generation %s of owner %s is older than its current one"
                            generation owner))))
    (puthash owner generation generations))
  (let ((id (cl-incf (lispm-kernel-runtime-next-id runtime))))
    (puthash id (lispm-kernel--pending :callback on-result :owner owner :generation generation
                                       :deadline (and timeout (+ (float-time) timeout)))
             (lispm-kernel-runtime-requests runtime))
    (condition-case error
        (lispm-kernel--send runtime `(submit ,id ,job ,input :owner ,owner :generation ,generation
                                             :priority ,priority))
      ;; The kernel went away meanwhile: the request was never made.
      (error (remhash id (lispm-kernel-runtime-requests runtime))
             (signal (car error) (cdr error))))
    (when timeout
      (when-let* ((pending (gethash id (lispm-kernel-runtime-requests runtime))))
        (lispm-kernel--arm-expiry runtime (lispm-kernel--pending-deadline pending))))
    id))

(defun lispm-kernel-cancel (runtime id)
  "Ask RUNTIME's kernel to cancel request ID; its callback hears `cancelled'."
  (when (lispm-kernel-live-p runtime)
    (lispm-kernel--send runtime `(cancel ,id))))

(defun lispm-kernel-supersede (runtime owner generation)
  "Make GENERATION OWNER's current generation in RUNTIME.
Older requests of OWNER are cancelled, and their callbacks hear nothing more."
  (let ((generations (lispm-kernel-runtime-generations runtime)))
    (when (< generation (gethash owner generations 0))
      (signal 'lispm-kernel-state-error
              (list (format "Generation %s of owner %s is older than its current one"
                            generation owner))))
    (puthash owner generation generations))
  (when (lispm-kernel-live-p runtime)
    (lispm-kernel--send runtime `(supersede ,owner ,generation))))

(defun lispm-kernel--enqueue-waiter (runtime entry)
  "Append waiter ENTRY to RUNTIME's waiter queue in O(1) time."
  (let ((cell (list entry)))
    (if (lispm-kernel-runtime-waiters-tail runtime)
        (setcdr (lispm-kernel-runtime-waiters-tail runtime) cell)
      (setf (lispm-kernel-runtime-waiters runtime) cell))
    (setf (lispm-kernel-runtime-waiters-tail runtime) cell)))

(defun lispm-kernel--pop-waiter (runtime kind &optional exact)
  "Remove and return the oldest waiter for KIND in RUNTIME, or nil.
When EXACT is given, remove only that failed send, preserving reply order."
  (let ((prev nil)
        (cursor (lispm-kernel-runtime-waiters runtime))
        (found nil))
    (while (and cursor (not found))
      (if (and (eq (caar cursor) kind) (or (not exact) (eq (car cursor) exact)))
          (progn
            (setq found (car cursor))
            (if prev
                (setcdr prev (cdr cursor))
              (setf (lispm-kernel-runtime-waiters runtime) (cdr cursor)))
            (when (null (cdr cursor))
              (setf (lispm-kernel-runtime-waiters-tail runtime) prev)))
        (setq prev cursor
              cursor (cdr cursor))))
    found))

(defun lispm-kernel--ask (runtime kind form callback)
  "Send FORM to RUNTIME's kernel and pass the KIND reply tail to CALLBACK."
  (when (lispm-kernel-live-p runtime)
    (let ((entry (cons kind callback))
          (sent nil))
      (lispm-kernel--enqueue-waiter runtime entry)
      (unwind-protect
          (progn
            (lispm-kernel--send runtime form)
            (setq sent t))
        (unless sent
          (lispm-kernel--pop-waiter runtime kind entry))))))

(defun lispm-kernel-stats (runtime callback)
  "Call CALLBACK with a plist of what RUNTIME's kernel holds and has done."
  (lispm-kernel--ask runtime 'stats '(stats) (lambda (arguments) (funcall callback (car arguments)))))

(defun lispm-kernel-ping (runtime callback &rest data)
  "Call CALLBACK with DATA once RUNTIME's kernel has echoed it back."
  (lispm-kernel--ask runtime 'pong `(ping ,@data) callback))

(defun lispm-kernel-acp-start (runtime id spec)
  "Start an ACP proxy child process ID with plist SPEC in RUNTIME."
  (unless (lispm-kernel-live-p runtime)
    (signal 'lispm-kernel-state-error '("The kernel is not running")))
  (lispm-kernel--send runtime `(acp-start ,id ,(lispm-kernel--plain spec))))

(defun lispm-kernel-acp-write (runtime id payload)
  "Write UTF-8 JSON-RPC string PAYLOAD to ACP proxy session ID in RUNTIME."
  (unless (lispm-kernel-live-p runtime)
    (signal 'lispm-kernel-state-error '("The kernel is not running")))
  (lispm-kernel--send runtime `(acp-write ,id ,(lispm-kernel--plain payload))))

(defun lispm-kernel-acp-stop (runtime id)
  "Stop ACP proxy session ID in RUNTIME."
  (when (lispm-kernel-live-p runtime)
    (lispm-kernel--send runtime `(acp-stop ,id))))

(defun lispm-kernel-clear-caches (runtime)
  "Make RUNTIME's kernel forget what its jobs keep between requests."
  (when (lispm-kernel-live-p runtime)
    (lispm-kernel--send runtime '(clear-caches))))

(defun lispm-kernel-send-control (runtime form)
  "Validate and send control-plane FORM (without request id) to RUNTIME."
  (unless (lispm-kernel-live-p runtime)
    (signal 'lispm-kernel-state-error '("The kernel is not running")))
  (let ((plain (lispm-kernel--plain form)))
    (unless (lispm-kernel--wire-p plain)
      (signal 'lispm-kernel-wire-error
              (list (format "Control form is not wire-safe: %S" plain))))
    (lispm-kernel--send runtime plain)
    t))

;;;; Receiving

(defun lispm-kernel--filter (runtime string)
  "Queue the lines of STRING, output of RUNTIME's kernel, and schedule them."
  (unless (lispm-kernel-runtime-closed runtime)
    (let ((start 0) newline)
      (while (setq newline (string-search "\n" string start))
        (let ((piece (substring string start newline)))
          (push (if (lispm-kernel-runtime-partial runtime)
                    (prog1 (apply #'concat (nreverse (cons piece (lispm-kernel-runtime-partial runtime))))
                      (setf (lispm-kernel-runtime-partial runtime) nil))
                  piece)
                (lispm-kernel-runtime-incoming runtime)))
        (setq start (1+ newline)))
      (when (< start (length string))
        (push (substring string start) (lispm-kernel-runtime-partial runtime))))
    (lispm-kernel--schedule runtime)))

(defun lispm-kernel--sentinel (runtime process)
  "Note that RUNTIME's kernel PROCESS has exited."
  (unless (or (process-live-p process) (lispm-kernel-runtime-closed runtime))
    (setf (lispm-kernel-runtime-exited runtime)
          (format "the kernel exited (%s %s)" (process-status process) (process-exit-status process))
          (lispm-kernel-runtime-exited-at runtime) (float-time))
    (lispm-kernel--schedule runtime)))

(defun lispm-kernel--tick (runtime)
  "Run one scheduled dispatch slice for RUNTIME."
  (setf (lispm-kernel-runtime-timer runtime) nil)
  (lispm-kernel-dispatch runtime))

(defun lispm-kernel--schedule (runtime)
  "Have RUNTIME's messages taken in soon, by `lispm-kernel-scheduler' or a timer."
  (unless (or (lispm-kernel-runtime-closed runtime)
              (and lispm-kernel-scheduler (funcall lispm-kernel-scheduler runtime))
              (lispm-kernel-runtime-timer runtime))
    (setf (lispm-kernel-runtime-timer runtime)
          (run-at-time 0 nil #'lispm-kernel--tick runtime))))

(defun lispm-kernel--next-line (runtime)
  "Return the oldest line of RUNTIME not handled yet, removing it, or nil."
  (unless (lispm-kernel-runtime-ready runtime)
    (setf (lispm-kernel-runtime-ready runtime) (nreverse (lispm-kernel-runtime-incoming runtime))
          (lispm-kernel-runtime-incoming runtime) nil))
  (pop (lispm-kernel-runtime-ready runtime)))

(defun lispm-kernel--lines-p (runtime)
  "Return non-nil when RUNTIME has queued incoming or ready lines."
  (or (lispm-kernel-runtime-ready runtime) (lispm-kernel-runtime-incoming runtime)))

(defun lispm-kernel-dispatching-p (runtime)
  "Return non-nil when RUNTIME is actively dispatching a callback."
  (and (lispm-kernel-runtime-p runtime)
       (not (null (lispm-kernel-runtime-dispatching runtime)))))

(defconst lispm-kernel--input-poll-lines 8
  "Maximum messages between native input checks during a burst.")

(defconst lispm-kernel--input-poll-seconds 0.00025
  "Check for native input after this interval at the next message boundary.")

(defsubst lispm-kernel--requeued-input-p ()
  "Return non-nil if Emacs already has input queued for the command loop."
  (or unread-command-events unread-input-method-events
      unread-post-input-method-events))

(defun lispm-kernel--dispatch-lines (runtime)
  "Process queued lines of RUNTIME until input or the slice deadline."
  (let ((deadline (+ (float-time) (max 0 lispm-kernel-slice-seconds)))
        (first t)
        (left 0)
        (poll-at 0.0))
    (catch 'lispm-kernel-yield
      (while (and (not (lispm-kernel-runtime-closed runtime))
                  (lispm-kernel--lines-p runtime))
        ;; Always make progress.  Thereafter check queued keys and the
        ;; deadline on every line.  A native poll can enter AppKit, so
        ;; share a negative result only across a short burst of replies.
        (if first
            (setq first nil)
          (let ((now (float-time)))
            (when (or (lispm-kernel--requeued-input-p) (>= now deadline))
              (throw 'lispm-kernel-yield nil))
            (when (or (zerop left) (>= now poll-at))
              (when (input-pending-p)
                (throw 'lispm-kernel-yield nil))
              (setq now (float-time))
              (when (>= now deadline)
                (throw 'lispm-kernel-yield nil))
              (setq left lispm-kernel--input-poll-lines
                    poll-at (+ now lispm-kernel--input-poll-seconds)))
            (cl-decf left)))
        (lispm-kernel--handle runtime (lispm-kernel--next-line runtime))))))

(defun lispm-kernel-dispatch (runtime)
  "Take in RUNTIME's messages for up to `lispm-kernel-slice-seconds'.
At least one message is processed per slice, yielding to pending input
afterwards and rescheduling any remainder.  Never re-enters itself."
  (unless (or (lispm-kernel-runtime-closed runtime) (lispm-kernel-runtime-dispatching runtime))
    (setf (lispm-kernel-runtime-dispatching runtime) t)
    (unwind-protect
        (progn
          (lispm-kernel--dispatch-lines runtime)
          (unless (lispm-kernel-runtime-closed runtime)
            (lispm-kernel--expire runtime)
            (when (and (lispm-kernel-runtime-exited runtime) (not (lispm-kernel--lines-p runtime)))
              (lispm-kernel--abandon runtime))))
      (setf (lispm-kernel-runtime-dispatching runtime) nil)
      (when (and (not (lispm-kernel-runtime-closed runtime)) (lispm-kernel--lines-p runtime))
        (lispm-kernel--schedule runtime)))))

(defun lispm-kernel--handle (runtime line)
  "Act on LINE, one message of RUNTIME's kernel."
  (pcase (condition-case error
             (car (read-from-string line))
           (error (list 'unreadable (error-message-string error))))
    (`(hello . ,properties)
     (setf (lispm-kernel-runtime-hello runtime) properties)
     (unless (eql (plist-get properties :protocol) lispm-kernel-protocol)
       (setf (lispm-kernel-runtime-last-error runtime)
             (format "the kernel speaks protocol %S, not %S"
                     (plist-get properties :protocol) lispm-kernel-protocol))
       (lispm-kernel--abandon runtime)))
    (`(chunk ,id ,data) (lispm-kernel--deliver runtime id 'chunk data nil))
    (`(done ,id ,status ,value) (lispm-kernel--deliver runtime id status value t))
    (`(,(and kind (or 'stats 'pong)) . ,arguments)
     (when-let* ((waiter (lispm-kernel--pop-waiter runtime kind)))
       (lispm-kernel--call runtime (cdr waiter) arguments)))
    ((and message
          (guard (memq (car message)
                       '(turn-event editor-effect-request approval-request
                                    agent-snapshot agent-list acp-event))))
     (when-let* ((handler (lispm-kernel-runtime-event-handler runtime)))
       (lispm-kernel--call runtime handler message))
     (dolist (fn lispm-kernel-event-functions)
       (lispm-kernel--call runtime fn runtime message)))
    (message (setf (lispm-kernel-runtime-last-error runtime) message))))

(defun lispm-kernel--call (runtime function &rest arguments)
  "Call FUNCTION with ARGUMENTS, keeping an error it signals in RUNTIME."
  (when function
    (let ((started (float-time)))
      (condition-case error
          (apply function arguments)
        (error (setf (lispm-kernel-runtime-last-error runtime) error)))
      (when (> (- (float-time) started) lispm-kernel-slice-seconds)
        (cl-incf (lispm-kernel-runtime-overruns runtime))))))

(defun lispm-kernel--current-p (runtime pending)
  "Return non-nil when PENDING's generation is current in RUNTIME."
  (= (lispm-kernel--pending-generation pending)
     (gethash (lispm-kernel--pending-owner pending) (lispm-kernel-runtime-generations runtime) 0)))

(defun lispm-kernel--deliver (runtime id kind value final)
  "Deliver KIND and VALUE to request ID's callback in RUNTIME; FINAL ends it."
  (let ((pending (gethash id (lispm-kernel-runtime-requests runtime))))
    (when pending
      (when final
        (remhash id (lispm-kernel-runtime-requests runtime))
        (when (zerop (hash-table-count (lispm-kernel-runtime-requests runtime)))
          (lispm-kernel--disarm runtime)))
      (when (lispm-kernel--current-p runtime pending)
        (lispm-kernel--call runtime (lispm-kernel--pending-callback pending) kind value)))))

(defun lispm-kernel--disarm (runtime)
  "Cancel only the request deadline alarm of RUNTIME."
  (when-let* ((timer (lispm-kernel-runtime-expiry-timer runtime)))
    (cancel-timer timer))
  (setf (lispm-kernel-runtime-expiry-timer runtime) nil
        (lispm-kernel-runtime-expiry-at runtime) nil))

(defun lispm-kernel--arm-expiry (runtime deadline)
  "Move the single alarm earlier if DEADLINE precedes it in RUNTIME."
  (let ((at (lispm-kernel-runtime-expiry-at runtime)))
    (when (and deadline (or (not at) (< deadline at)))
      (lispm-kernel--disarm runtime)
      (setf (lispm-kernel-runtime-expiry-at runtime) deadline
            (lispm-kernel-runtime-expiry-timer runtime)
            (run-at-time (max 0 (- deadline (float-time))) nil
                         #'lispm-kernel--expire runtime t)))))

(defun lispm-kernel--earliest-deadline (runtime)
  "Return the earliest pending deadline in RUNTIME, or nil."
  (let (earliest)
    (maphash (lambda (_id pending)
               (when-let* ((d (lispm-kernel--pending-deadline pending)))
                 (when (or (not earliest) (< d earliest))
                   (setq earliest d))))
             (lispm-kernel-runtime-requests runtime))
    earliest))

(defun lispm-kernel--expire (runtime &optional alarm)
  "Settle expired requests in RUNTIME.  ALARM also handles early wakes.
A normal dispatch slice does no table walk until the cached lower bound."
  (when-let* ((at (lispm-kernel-runtime-expiry-at runtime))
              (now (float-time))
              ((or alarm (>= now at))))
    (lispm-kernel--disarm runtime)
    (let (expired next (settled-all nil))
      (maphash (lambda (id pending)
                 (when-let* ((d (lispm-kernel--pending-deadline pending)))
                   (cond ((<= d now) (push id expired))
                         ((or (not next) (< d next)) (setq next d)))))
               (lispm-kernel-runtime-requests runtime))
      ;; Arm before callbacks, which may stop the runtime or submit new work.
      (lispm-kernel--arm-expiry runtime next)
      (unwind-protect
          (progn
            (dolist (id (sort expired #'<))
              (when (gethash id (lispm-kernel-runtime-requests runtime))
                (condition-case err (lispm-kernel-cancel runtime id)
                  (error (setf (lispm-kernel-runtime-last-error runtime) err)))
                (lispm-kernel--deliver runtime id 'timeout nil t)))
            (setq settled-all t))
        (unless (or settled-all (lispm-kernel-runtime-closed runtime))
          (lispm-kernel--arm-expiry runtime (lispm-kernel--earliest-deadline runtime)))))))

(defun lispm-kernel--abandon (runtime)
  "End every request of RUNTIME with `lost': its kernel will not answer."
  (unless (lispm-kernel-runtime-last-error runtime)
    (setf (lispm-kernel-runtime-last-error runtime) (lispm-kernel-runtime-exited runtime)))
  (unless (lispm-kernel-runtime-exited runtime)
    (setf (lispm-kernel-runtime-exited runtime) (lispm-kernel-runtime-last-error runtime)))
  (unless (lispm-kernel-runtime-exited-at runtime)
    (setf (lispm-kernel-runtime-exited-at runtime) (float-time)))
  (let (ids)
    (maphash (lambda (id _) (push id ids)) (lispm-kernel-runtime-requests runtime))
    (dolist (id (sort ids #'<))
      (lispm-kernel--deliver runtime id 'lost nil t)))
  (setf (lispm-kernel-runtime-waiters runtime) nil
        (lispm-kernel-runtime-waiters-tail runtime) nil)
  (lispm-kernel--cancel-timers runtime)
  (when (process-live-p (lispm-kernel-runtime-process runtime))
    (delete-process (lispm-kernel-runtime-process runtime)))
  (let ((stderr (lispm-kernel-runtime-stderr runtime)))
    (when (process-live-p stderr)
      ;; What it said last, read before its pipe goes.
      (accept-process-output stderr 0 nil t)
      (delete-process stderr)))
  (dolist (fn lispm-kernel-event-functions)
    (lispm-kernel--call runtime fn runtime '(runtime-lost))))

(provide 'lispm-kernel)
;;; lispm-kernel.el ends here
