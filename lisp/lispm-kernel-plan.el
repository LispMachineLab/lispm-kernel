;;; lispm-kernel-plan.el --- Typed algebraic plan DSL for lispm-kernel -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-kernel
;; Version: 0.11.2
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

;; Surface S-expression builders and kernel client functions for
;; `lispm-kernel/plan'.  Emacs constructs algebraic plans as plain data
;; (`lispm-plan-par', `lispm-plan-seq', `lispm-plan-call') and submits
;; them to `lispm-kernel' over the S-expression wire for static schema
;; checking, deduplication, batch fusion, stamp caching, and native
;; multi-threaded wave execution.

;;; Code:

(require 'cl-lib)
(require 'lispm-kernel)
(require 'lispm-kernel-exec)

(define-error 'lispm-kernel-plan-error "LispM kernel plan error" 'lispm-kernel-error)

;;;; Pure surface AST builders

(defun lispm-plan-call (op &rest args)
  "Construct a pure plan call node for pure operator OP with keyword ARGS.
OP must be a keyword symbol such as `:echo'.  Effectful operators must
use `lispm-plan-perform'.  ARGS must be a proper keyword-value plist."
  (unless (keywordp op)
    (signal 'lispm-kernel-plan-error
            (list (format "Plan operator must be a keyword, got %S" op))))
  (unless (cl-evenp (length args))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan call arguments must be key-value pairs: %S" args))))
  (cons 'call (cons op (copy-sequence args))))

(defun lispm-plan-perform (op &rest args)
  "Construct an explicit effectful plan node for operator OP with ARGS.
OP must be a keyword symbol such as `:read-file' or `:write-file'.
ARGS must be a proper keyword-value plist."
  (unless (keywordp op)
    (signal 'lispm-kernel-plan-error
            (list (format "Plan effect operator must be a keyword, got %S" op))))
  (unless (cl-evenp (length args))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan perform arguments must be key-value pairs: %S" args))))
  (cons 'perform (cons op (copy-sequence args))))

(defun lispm-plan-pure (body)
  "Wrap BODY in a static purity assertion requiring an empty effect row."
  (list 'pure body))

(defun lispm-plan-allow (effects body)
  "Wrap BODY in a static capability boundary permitting only EFFECTS."
  (unless (and (listp effects) (cl-every #'keywordp effects))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan allow effects must be a list of keywords: %S" effects))))
  (list 'allow (copy-sequence effects) body))

(defun lispm-plan--encode-overlay-config (config)
  "Encode overlay alist CONFIG into wire-safe two-element proper lists."
  (mapcar (lambda (entry)
            (cond
             ((and (consp entry) (stringp (car entry))
                   (consp (cdr entry)) (null (cddr entry)) (stringp (cadr entry)))
              (list (car entry) (cadr entry)))
             ((and (consp entry) (stringp (car entry)) (stringp (cdr entry)))
              (list (car entry) (cdr entry)))
             (t
              (signal 'lispm-kernel-plan-error
                      (list (format "Invalid overlay entry: %S" entry))))))
          config))

(defun lispm-plan-handle (effect strategy body &optional config)
  "Wrap BODY in an algebraic effect handler for EFFECT using STRATEGY.
STRATEGY is one of `:stage-patch', `:overlay', or `:mock'.  Optional
CONFIG supplies strategy data such as an overlay alist or mock value.
Dotted-pair overlay alists are encoded as proper two-element lists for
the kernel wire."
  (unless (and (keywordp effect) (keywordp strategy))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan handle requires keyword effect and strategy: %S %S"
                          effect strategy))))
  (let ((wire-cfg (if (and (eq strategy :overlay) (listp config))
                      (lispm-plan--encode-overlay-config config)
                    config)))
    (list 'handle
          (if (or wire-cfg (eq strategy :overlay))
              (list effect strategy wire-cfg)
            (list effect strategy))
          body)))

(defun lispm-plan-retry (max-attempts body)
  "Wrap idempotent BODY in a retry combinator up to MAX-ATTEMPTS."
  (cl-check-type max-attempts (integer 1 16))
  (list 'retry (list :max max-attempts) body))

(defun lispm-plan-fallback (primary backup)
  "Wrap rollback-safe PRIMARY with a BACKUP plan on failure."
  (list 'fallback primary backup))

(defun lispm-plan-returning (ref body)
  "Wrap branch or splice BODY with an explicit exported return REF."
  (unless (and (consp ref) (memq (car ref) '(ref :ref)))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan returning requires a (ref ...) form: %S" ref))))
  (list 'returning ref body))

(defun lispm-plan-branch (id test then-arm else-arm)
  "Construct a Selective conditional plan node.
ID is an optional string, TEST is a predicate form, and THEN-ARM and
ELSE-ARM are explicit `(returning ...)' or leaf plan arms."
  (when id
    (unless (and (stringp id) (> (length id) 0))
      (signal 'lispm-kernel-plan-error
              (list (format "Plan branch id must be a non-empty string or nil: %S" id)))))
  (unless (and (consp test) (keywordp (car test)))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan branch test must be a predicate form: %S" test))))
  (list 'branch
        (if id (list :id id :test test) (list :test test))
        then-arm else-arm))

(defun lispm-plan-splice (id plan-ref allow-effects &optional imports out-type)
  "Construct a monotonically attenuated dynamic splice node.
ID is an optional string, PLAN-REF is a `(ref ...)' form, ALLOW-EFFECTS
is a list of effect keywords (may be nil for pure-only), IMPORTS is an
optional list of `(:name STRING :ref (ref ...))' entries, and OUT-TYPE is
an optional type tag."
  (when id
    (unless (and (stringp id) (> (length id) 0))
      (signal 'lispm-kernel-plan-error
              (list (format "Plan splice id must be a non-empty string or nil: %S" id)))))
  (unless (and (consp plan-ref) (memq (car plan-ref) '(ref :ref)))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan splice requires a (ref ...) :plan form: %S" plan-ref))))
  (unless (and (listp allow-effects) (cl-every #'keywordp allow-effects))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan splice :allow must be a list of effect keywords: %S" allow-effects))))
  (append (list 'splice)
          (when id (list :id id))
          (list :plan plan-ref :allow (copy-sequence allow-effects))
          (when imports (list :imports (copy-sequence imports)))
          (when out-type (list :out-type out-type))))

(defun lispm-plan-llm (id prompt &rest args)
  "Construct a suspendable `:llm-complete' effect node.
ID is the call identifier, PROMPT is the prompt string, and ARGS are
additional keyword arguments."
  (apply #'lispm-plan-perform :llm-complete :id id :prompt prompt args))

(defun lispm-plan-human-approve (id prompt &optional title)
  "Construct a suspendable `:human-approve' effect node.
ID is the call identifier, PROMPT is the approval prompt, and optional
TITLE is a short heading."
  (if title
      (lispm-plan-perform :human-approve :id id :prompt prompt :title title)
    (lispm-plan-perform :human-approve :id id :prompt prompt)))

(defun lispm-plan-human-input (id prompt &optional default)
  "Construct a suspendable `:human-input' effect node.
ID is the call identifier, PROMPT is the question, and optional DEFAULT
supplies an initial value."
  (if default
      (lispm-plan-perform :human-input :id id :prompt prompt :default default)
    (lispm-plan-perform :human-input :id id :prompt prompt)))

(defun lispm-plan-par (&rest children)
  "Construct an Applicative parallel plan node from CHILDREN."
  (cons 'par (copy-sequence children)))

(defun lispm-plan-seq (&rest children)
  "Construct a barrier-ordered sequential plan node from CHILDREN."
  (cons 'seq (copy-sequence children)))

(defun lispm-plan-ref (target-id &optional field)
  "Construct a typed dataflow reference to TARGET-ID's output.
When FIELD is non-nil, it must be a keyword projecting a field from a
`:plist' output."
  (unless (and (stringp target-id) (> (length target-id) 0))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan ref target-id must be a non-empty string, got %S" target-id))))
  (when (and field (not (keywordp field)))
    (signal 'lispm-kernel-plan-error
            (list (format "Plan ref field must be a keyword, got %S" field))))
  (if field
      (list 'ref target-id :field field)
      (list 'ref target-id)))

(defun lispm-plan-result-get (run-result id)
  "Return the value associated with call ID in RUN-RESULT, or nil."
  (let ((entry (cl-find id (plist-get run-result :results)
                        :key (lambda (item) (plist-get item :id))
                        :test #'equal)))
    (and entry (plist-get entry :value))))

;;;; Kernel wire client functions

(declare-function tramp-tramp-file-p "tramp" (name))
(declare-function tramp-dissect-file-name "tramp" (name &optional nodefault))
(declare-function tramp-file-name-localname "tramp" (vec))

(defun lispm-kernel-plan--raw-tramp-localname (path remote-prefix)
  "Extract raw unexpanded remote localname from PATH with REMOTE-PREFIX.
Normalizes empty or home-relative remote localnames to `~' for kernel expansion."
  (let* ((raw (cond
               ((and (stringp remote-prefix)
                     (string-prefix-p remote-prefix path))
                (substring path (length remote-prefix)))
               ((and (fboundp 'tramp-tramp-file-p)
                     (tramp-tramp-file-p path)
                     (fboundp 'tramp-dissect-file-name)
                     (fboundp 'tramp-file-name-localname))
                (or (tramp-file-name-localname (tramp-dissect-file-name path)) ""))
               (t (lispm-kernel-local-path path)))))
    (cond
     ((zerop (length raw)) "~")
     ((or (string-prefix-p "/" raw) (string-prefix-p "~" raw)) raw)
     (t (concat "~/" raw)))))

(defun lispm-kernel-plan--local-root (runtime root)
  "Validate ROOT against RUNTIME's host and return its host-local path.
Preserves `..' segments and defers `~' expansion to the target kernel."
  (let ((raw (if (null root) "." root)))
    (unless (and (stringp raw) (> (length raw) 0))
      (signal 'lispm-kernel-wire-error
              (list (format "Plan root must be a non-empty string: %S" raw))))
    (cond
     ((file-remote-p raw)
      (unless (lispm-kernel-same-host-p runtime raw)
        (signal 'lispm-kernel-state-error
                (list (format "Plan root %S does not match kernel host" raw))))
      (lispm-kernel-plan--raw-tramp-localname raw (file-remote-p raw)))
     ((string-prefix-p "~" raw)
      (if (lispm-kernel-same-host-p runtime "/")
          raw
        (let ((base-dir (or default-directory ".")))
          (unless (lispm-kernel-same-host-p runtime base-dir)
            (signal 'lispm-kernel-state-error
                    (list (format "Plan root %S does not match kernel host" base-dir))))
          raw)))
     ((file-name-absolute-p raw)
      (unless (lispm-kernel-same-host-p runtime raw)
        (signal 'lispm-kernel-state-error
                (list (format "Plan root %S does not match kernel host" raw))))
      raw)
     (t
      (let ((base-dir (or default-directory ".")))
        (unless (lispm-kernel-same-host-p runtime base-dir)
          (signal 'lispm-kernel-state-error
                  (list (format "Plan root %S does not match kernel host" base-dir))))
        (let* ((base-remote (file-remote-p base-dir))
               (base-local (if base-remote
                               (lispm-kernel-plan--raw-tramp-localname base-dir base-remote)
                             base-dir)))
          (if (equal raw ".")
              base-local
            (concat (file-name-as-directory base-local) raw))))))))

(defun lispm-kernel-plan--local-path (runtime path &optional remote-prefix)
  "Validate PATH against RUNTIME's host when remote and return host-local path.
Preserves `..' segments and defers `~' expansion to the target kernel."
  (cond
   ((and (stringp path) (file-remote-p path))
    (let ((remote (file-remote-p path)))
      (unless (lispm-kernel-same-host-p runtime path)
        (signal 'lispm-kernel-state-error
                (list (format "Plan path %S does not match kernel host" path))))
      (lispm-kernel-plan--raw-tramp-localname path remote)))
   ((and (stringp path) (string-prefix-p "~" path))
    (if (lispm-kernel-same-host-p runtime "/")
        path
      (let ((prefix (or remote-prefix
                        (let ((base-dir (or default-directory ".")))
                          (and (lispm-kernel-same-host-p runtime base-dir)
                               (file-remote-p base-dir))))))
        (unless prefix
          (signal 'lispm-kernel-state-error
                  (list (format "Plan path %S does not match kernel host" path))))
        path)))
   (t path)))

(defun lispm-kernel-plan--normalize-plist (runtime plist &optional remote-prefix)
  "Normalize TRAMP and home-relative `:path' and `:files' in PLIST for RUNTIME."
  (unless (proper-list-p plist)
    (signal 'lispm-kernel-wire-error
            (list "Plan call arguments must be a proper list")))
  (let ((out '())
        (tail plist))
    (while (consp tail)
      (let ((k (car tail))
            (rest (cdr tail)))
        (push k out)
        (when (consp rest)
          (let ((v (car rest)))
            (push (cond
                   ((and (eq k :path) (stringp v))
                    (lispm-kernel-plan--local-path runtime v remote-prefix))
                   ((and (eq k :files) (listp v))
                    (unless (proper-list-p v)
                      (signal 'lispm-kernel-wire-error
                              (list "Plan :files argument must be a proper list")))
                    (mapcar (lambda (p)
                              (lispm-kernel-plan--local-path runtime p remote-prefix))
                            v))
                   (t v))
                  out))
          (setq tail (cdr rest)))
        (unless (consp rest)
          (setq tail nil))))
    (nreverse out)))

(defun lispm-kernel-plan--normalize-form (runtime form &optional remote-prefix)
  "Return a copy of plan FORM with remote and home-relative paths normalized."
  (if (not (consp form))
      form
    (let ((head (car form)))
      (cond
       ((memq head '(call :call perform :perform))
        (if (consp (cdr form))
            (cons head (cons (cadr form)
                             (lispm-kernel-plan--normalize-plist
                              runtime (cddr form) remote-prefix)))
          form))
       ((memq head '(handle :handle))
        (if (= (length form) 3)
            (let* ((spec (cadr form))
                   (body (caddr form))
                   (norm-spec
                    (if (and (listp spec)
                             (= (length spec) 3)
                             (eq (cadr spec) :overlay)
                             (listp (caddr spec)))
                        (list (car spec) :overlay
                              (mapcar (lambda (entry)
                                        (if (and (consp entry) (stringp (car entry)))
                                            (cons (lispm-kernel-plan--local-path
                                                   runtime (car entry) remote-prefix)
                                                  (cdr entry))
                                          entry))
                                      (caddr spec)))
                      spec)))
              (list head norm-spec
                    (lispm-kernel-plan--normalize-form runtime body remote-prefix)))
          form))
       ((memq head '(par :par seq :seq))
        (cons head (mapcar (lambda (c)
                             (lispm-kernel-plan--normalize-form runtime c remote-prefix))
                           (cdr form))))
       ((memq head '(pure :pure))
        (if (= (length form) 2)
            (list head (lispm-kernel-plan--normalize-form runtime (cadr form) remote-prefix))
          form))
       ((memq head '(allow :allow retry :retry))
        (if (= (length form) 3)
            (list head (cadr form)
                  (lispm-kernel-plan--normalize-form runtime (caddr form) remote-prefix))
          form))
       ((memq head '(fallback :fallback))
        (if (= (length form) 3)
            (list head
                  (lispm-kernel-plan--normalize-form runtime (cadr form) remote-prefix)
                  (lispm-kernel-plan--normalize-form runtime (caddr form) remote-prefix))
          form))
       ((memq head '(branch :branch))
        (if (= (length form) 4)
            (list head (cadr form)
                  (lispm-kernel-plan--normalize-form runtime (caddr form) remote-prefix)
                  (lispm-kernel-plan--normalize-form runtime (cadddr form) remote-prefix))
          form))
       ((memq head '(returning :returning))
        (if (= (length form) 3)
            (list head (cadr form)
                  (lispm-kernel-plan--normalize-form runtime (caddr form) remote-prefix))
          form))
       ((memq head '(splice :splice))
        form)
       (t form)))))

(defun lispm-kernel-plan--remote-prefix-for-root (runtime root)
  "Return validated TRAMP prefix for RUNTIME from ROOT or `default-directory'."
  (or (and (stringp root) (file-remote-p root))
      (let ((base-dir (or default-directory ".")))
        (and (lispm-kernel-same-host-p runtime base-dir)
             (file-remote-p base-dir)))))

(cl-defun lispm-algebraic-sandbox (&key preset
                                        (allowed-roots :unspecified)
                                        deny-paths
                                        (allow-effects :unspecified)
                                        (allowed-ops :unspecified)
                                        (disallow-handlers :unspecified)
                                        (stage-writes :unspecified)
                                        world-policy)
  "Build an Algebraic Sandbox policy plist for plan compile and run calls.
Optional PRESET is one of `:read-only', `:staged', or `:workspace'.
ALLOWED-ROOTS and DENY-PATHS are lists of path strings.  ALLOW-EFFECTS,
when supplied, restricts the plan's unhandled effect row to that list of
keywords (pass nil for pure-only).  ALLOWED-OPS, when supplied,
restricts leaf operators to that exact keyword allowlist.
DISALLOW-HANDLERS non-nil rejects all effect handlers (`:mock', `:overlay',
`:stage-patch') and dynamic `splice' nodes; cannot be combined with
STAGE-WRITES non-nil (which injects `:stage-patch').  STAGE-WRITES non-nil
automatically wraps `:write-fs' operations in `:stage-patch' (zero disk
writes).  WORLD-POLICY is `:route' (default), `:deny', or `:allow'."
  (let ((out '()))
    (when preset
      (unless (memq preset '(:read-only :staged :workspace :interactive))
        (signal 'lispm-kernel-plan-error
                (list (format "Sandbox :preset must be :read-only, :staged, :workspace, or :interactive: %S"
                              preset))))
      (setq out (append out (list :preset preset))))
    (when world-policy
      (unless (memq world-policy '(:route :deny :allow))
        (signal 'lispm-kernel-plan-error
                (list (format "Sandbox :world-policy must be :route, :deny, or :allow: %S"
                              world-policy))))
      (setq out (append out (list :world-policy world-policy))))
    (unless (eq stage-writes :unspecified)
      (setq out (append out (list :stage-writes (and stage-writes t)))))
    (unless (eq disallow-handlers :unspecified)
      (when (and disallow-handlers
                 (or (and (not (eq stage-writes :unspecified)) stage-writes)
                     (and (eq stage-writes :unspecified)
                          (memq preset '(:staged :interactive)))))
        (signal 'lispm-kernel-plan-error
                (list "Sandbox :disallow-handlers t cannot be combined with :stage-writes t")))
      (setq out (append out (list :disallow-handlers (and disallow-handlers t)))))
    (unless (eq allowed-ops :unspecified)
      (unless (and (listp allowed-ops) (cl-every #'keywordp allowed-ops))
        (signal 'lispm-kernel-plan-error
                (list (format "Sandbox :allowed-ops must be a list of keywords: %S"
                              allowed-ops))))
      (setq out (append out (list :allowed-ops (copy-sequence allowed-ops)))))
    (unless (eq allow-effects :unspecified)
      (unless (and (listp allow-effects) (cl-every #'keywordp allow-effects))
        (signal 'lispm-kernel-plan-error
                (list (format "Sandbox :allow-effects must be a list of keywords: %S"
                              allow-effects))))
      (setq out (append out (list :allow-effects (copy-sequence allow-effects)))))
    (when deny-paths
      (unless (and (listp deny-paths) (cl-every #'stringp deny-paths))
        (signal 'lispm-kernel-plan-error
                (list (format "Sandbox :deny-paths must be a list of strings: %S"
                              deny-paths))))
      (setq out (append out (list :deny-paths (copy-sequence deny-paths)))))
    (unless (eq allowed-roots :unspecified)
      (unless (and (consp allowed-roots) (cl-every #'stringp allowed-roots))
        (signal 'lispm-kernel-plan-error
                (list (format "Sandbox :allowed-roots must be a non-empty list of strings: %S"
                              allowed-roots))))
      (setq out (append out (list :allowed-roots (copy-sequence allowed-roots)))))
    (or out (list :world-policy :route))))

(defun lispm-kernel-plan--normalize-sandbox (runtime sandbox &optional remote-prefix)
  "Normalize TRAMP and home-relative paths in SANDBOX plist or preset keyword."
  (when sandbox
    (when (keywordp sandbox)
      (setq sandbox (list :preset sandbox)))
    (unless (proper-list-p sandbox)
      (signal 'lispm-kernel-wire-error
              (list (format "Plan :sandbox must be a proper plist or preset keyword: %S" sandbox))))
    (let ((out '())
          (tail sandbox))
      (while (consp tail)
        (let ((k (car tail))
              (rest (cdr tail)))
          (push k out)
          (when (consp rest)
            (let ((v (car rest)))
              (push (if (and (memq k '(:allowed-roots :deny-paths)) (listp v))
                        (mapcar (lambda (p)
                                  (if (stringp p)
                                      (lispm-kernel-plan--local-path runtime p remote-prefix)
                                    p))
                                v)
                      v)
                    out))
            (setq tail (cdr rest)))
          (unless (consp rest)
            (setq tail nil))))
      (nreverse out))))

(cl-defun lispm-kernel-plan-compile (runtime plan &key (root default-directory)
                                             strict-par sandbox allow-suspend on-result
                                             (owner 0) (generation 0) (priority 0)
                                             (timeout lispm-kernel-request-timeout))
  "Submit PLAN to RUNTIME's `:plan-compile' job for static check and scheduling.
ROOT is the workspace root used to canonicalize relative file paths.
When STRICT-PAR is non-nil, conflicting calls inside a `par' combinator
fail compilation instead of being partitioned into sequential waves.
Optional SANDBOX is a policy plist from `lispm-algebraic-sandbox'.
When ALLOW-SUSPEND is non-nil, unhandled `:llm' and `:human' effects are
permitted to compile into `:suspend' waves.
ON-RESULT, OWNER, GENERATION, PRIORITY, and TIMEOUT behave as in
`lispm-kernel-submit'."
  (let* ((local-root (lispm-kernel-plan--local-root runtime root))
         (remote-prefix (lispm-kernel-plan--remote-prefix-for-root runtime root))
         (norm-sb (lispm-kernel-plan--normalize-sandbox runtime sandbox remote-prefix))
         (input (append (list :plan (lispm-kernel-plan--normalize-form runtime plan remote-prefix)
                              :root local-root
                              :strict-par (and strict-par t))
                        (when allow-suspend (list :allow-suspend t))
                        (when norm-sb (list :sandbox norm-sb)))))
    (lispm-kernel-submit runtime 'plan-compile input
                         :owner owner
                         :generation generation
                         :priority priority
                         :on-result on-result
                         :timeout timeout)))

(cl-defun lispm-kernel-plan-run (runtime plan &key (root default-directory)
                                         (use-cache t) strict-par (threads 4)
                                         sandbox allow-suspend consistency
                                         workflow-id on-result
                                         (owner 0) (generation 0) (priority 0)
                                         (timeout lispm-kernel-request-timeout))
  "Submit PLAN to RUNTIME's `:plan-run' job for parallel wave execution.
ROOT is the workspace root.  When USE-CACHE is non-nil, stamp-validated
caching is enabled for pure and `:read-fs' operators.  THREADS bounds
the kernel subworker parallelism per wave.  Optional SANDBOX is a policy
plist from `lispm-algebraic-sandbox'.  When ALLOW-SUSPEND is non-nil,
unhandled `:llm' and `:human' effects suspend and return `:handle'.
Optional CONSISTENCY (`:snapshot' or `:frozen-prefix') and WORKFLOW-ID
are sent only when supplied so legacy kernels without
`:plan-continuations-v1' stay compatible.
ON-RESULT, OWNER, GENERATION, PRIORITY, and TIMEOUT behave as in
`lispm-kernel-submit'."
  (cl-check-type threads (integer 1 32))
  (let* ((local-root (lispm-kernel-plan--local-root runtime root))
         (remote-prefix (lispm-kernel-plan--remote-prefix-for-root runtime root))
         (norm-sb (lispm-kernel-plan--normalize-sandbox runtime sandbox remote-prefix))
         (input (append (list :plan (lispm-kernel-plan--normalize-form runtime plan remote-prefix)
                              :root local-root
                              :use-cache (and use-cache t)
                              :strict-par (and strict-par t)
                              :threads threads)
                        (when allow-suspend (list :allow-suspend t))
                        (when consistency (list :consistency consistency))
                        (when workflow-id (list :workflow-id workflow-id))
                        (when norm-sb (list :sandbox norm-sb)))))
    (lispm-kernel-submit runtime 'plan-run input
                         :owner owner
                         :generation generation
                         :priority priority
                         :on-result on-result
                         :timeout timeout)))

(cl-defun lispm-kernel-plan-export (runtime handle &key on-result
                                            (owner 0) (generation 0) (priority 0)
                                            (timeout lispm-kernel-request-timeout))
  "Submit a `:plan-export' job to RUNTIME for durable resident HANDLE."
  (lispm-kernel-submit runtime 'plan-export (list :handle handle)
                       :owner owner
                       :generation generation
                       :priority priority
                       :on-result on-result
                       :timeout timeout))

(cl-defun lispm-kernel-plan-resume (runtime &key handle snapshot resolutions
                                            (use-cache t) (threads 4)
                                            sandbox (root default-directory)
                                            consistency on-result
                                            (owner 0) (generation 0) (priority 0)
                                            (timeout lispm-kernel-request-timeout))
  "Submit a `:plan-resume' job to RUNTIME with HANDLE or authenticated SNAPSHOT.
RESOLUTIONS must be a proper list of `(:id ID :value VAL)' plists."
  (cl-check-type threads (integer 1 32))
  (let* ((remote-prefix (lispm-kernel-plan--remote-prefix-for-root runtime root))
         (norm-sb (lispm-kernel-plan--normalize-sandbox runtime sandbox remote-prefix))
         (input (append (when handle (list :handle handle))
                        (when snapshot (list :snapshot snapshot))
                        (list :resolutions resolutions
                              :use-cache (and use-cache t)
                              :threads threads)
                        (when consistency (list :consistency consistency))
                        (when norm-sb (list :sandbox norm-sb)))))
    (lispm-kernel-submit runtime 'plan-resume input
                         :owner owner
                         :generation generation
                         :priority priority
                         :on-result on-result
                         :timeout timeout)))

(cl-defun lispm-kernel-plan-abort (runtime handle &key on-result
                                           (owner 0) (generation 0) (priority 0)
                                           (timeout lispm-kernel-request-timeout))
  "Submit a `:plan-abort' job to RUNTIME to retire resident continuation HANDLE."
  (lispm-kernel-submit runtime 'plan-abort (list :handle handle)
                       :owner owner
                       :generation generation
                       :priority priority
                       :on-result on-result
                       :timeout timeout))

(defun lispm-kernel-plan--integer-min-digits (n)
  "Return a zero-allocation lower bound on decimal digits of integer N."
  (if (zerop n)
      1
    (max 1 (/ (* (1+ (logb n)) 3) 10))))

(defun lispm-kernel-plan--bounded-format-s (datum max-chars)
  "Format DATUM like `%s' with cycle safety, aborting past MAX-CHARS.
Return the formatted string, or nil if output would exceed MAX-CHARS."
  (with-temp-buffer
    (catch 'lispm-kernel-plan--overflow
      (let* ((count 0)
             (print-length nil)
             (print-level nil)
             (print-circle t)
             (print-quoted nil)
             (standard-output
              (lambda (ch)
                (setq count (1+ count))
                (when (> count max-chars)
                  (throw 'lispm-kernel-plan--overflow nil))
                (insert ch))))
        (princ datum))
      (buffer-string))))

(defun lispm-kernel-plan--batch-wire-classify (datum max-chars &optional base-depth)
  "Classify DATUM for a batch effect reply as `ok', `fallback', or `oversized'.
Iterative bounded pass tracking wire-safe validity (including leaf depth and
memoized subtree heights) and cycle-aware fallback size without Lisp stack risk."
  (let ((visited (make-hash-table :test 'eq))
        (wire-ok t)
        (wire-min 0)
        (circle-min 0)
        (nodes 0)
        (max-nodes (max 65536 (* 4 max-chars)))
        (overflow nil)
        (cap (1+ max-chars))
        (result-stack nil)
        (work (list (list 'enter datum (or base-depth 0)))))
    (cl-labels
        ((check-overflow ()
           (when (or (> nodes max-nodes)
                     (and (> circle-min max-chars)
                          (or (not wire-ok) (> wire-min max-chars))))
             (setq overflow t)))
         (add-wire (n)
           (setq wire-min (min cap (+ wire-min n)))
           (check-overflow))
         (add-circle (n)
           (setq circle-min (+ circle-min n))
           (check-overflow))
         (finish-list (obj entries init-w init-h init-next)
           (let ((acc-w init-w)
                 (acc-h init-h)
                 (has-next init-next))
             (dolist (entry entries)
               (let ((cell (nth 0 entry))
                     (ew (nth 1 entry))
                     (eh (nth 2 entry)))
                 (setq acc-w (min cap (+ ew (if has-next (1+ acc-w) acc-w)))
                       acc-h (max eh acc-h)
                       has-next t)
                 (puthash cell (cons (min cap (+ 2 acc-w)) acc-h) visited)))
             (let ((memo (gethash obj visited)))
               (push (if (consp memo) memo (cons 0 0)) result-stack)))))
      (while (and work (not overflow))
        (let* ((task (pop work))
               (kind (car task)))
          (cond
           ((eq kind 'enter)
            (let ((obj (nth 1 task))
                  (depth (nth 2 task)))
              (setq nodes (1+ nodes))
              (when (> depth 63)
                (setq wire-ok nil))
              (check-overflow)
              (cond
               (overflow
                (push (cons 0 0) result-stack))
               ((or (null obj) (eq obj t))
                (let ((w (if obj 1 3)))
                  (add-wire w)
                  (add-circle w)
                  (push (cons w 0) result-stack)))
               ((integerp obj)
                (let ((w (lispm-kernel-plan--integer-min-digits obj)))
                  (add-wire w)
                  (add-circle w)
                  (push (cons w 0) result-stack)))
               ((stringp obj)
                (let* ((w (if (multibyte-string-p obj)
                              (length obj)
                            (/ (length obj) 4)))
                       (wire-w (+ 2 w)))
                  (add-wire wire-w)
                  (if (gethash obj visited)
                      (add-circle (min w 3))
                    (puthash obj t visited)
                    (add-circle w))
                  (push (cons wire-w 0) result-stack)))
               ((symbolp obj)
                (let ((w (length (symbol-name obj))))
                  (unless (and (fboundp 'lispm-kernel--wire-symbol-p)
                               (lispm-kernel--wire-symbol-p obj)
                               (<= w 256))
                    (setq wire-ok nil))
                  (add-wire w)
                  (add-circle w)
                  (push (cons w 0) result-stack)))
               ((consp obj)
                (let ((state (gethash obj visited)))
                  (cond
                   ((eq state 'active)
                    (setq wire-ok nil)
                    (add-circle 3)
                    (push (cons 0 0) result-stack))
                   ((consp state)
                    (when (> (+ depth (cdr state)) 63)
                      (setq wire-ok nil))
                    (add-wire (car state))
                    (add-circle 3)
                    (push state result-stack))
                   (t
                    (puthash obj 'active visited)
                    (add-wire 2)
                    (add-circle 2)
                    (if overflow
                        (push (cons 0 0) result-stack)
                      ;; Incrementally step list cells: walk each car before marking the next cdr active.
                      (push (list 'step-list obj obj depth nil nil) work)
                      (push (list 'enter (car obj) (1+ depth)) work))))))
               ((vectorp obj)
                (let ((state (gethash obj visited)))
                  (cond
                   ((eq state 'active)
                    (setq wire-ok nil)
                    (add-circle 3)
                    (push (cons 0 0) result-stack))
                   ((consp state)
                    (when (> (+ depth (cdr state)) 63)
                      (setq wire-ok nil))
                    (add-wire (car state))
                    (add-circle (if (zerop (length obj)) 2 3))
                    (push state result-stack))
                   (t
                    (puthash obj 'active visited)
                    (let ((len (length obj)))
                      (add-wire (+ 2 (max 0 (1- len))))
                      (add-circle (+ 2 (max 0 (1- len))))
                      (cond
                       (overflow
                        (push (cons 0 0) result-stack))
                       ((zerop len)
                        (let ((memo (cons 2 0)))
                          (puthash obj memo visited)
                          (push memo result-stack)))
                       (t
                        ;; Incrementally schedule one vector element at a time.
                        (push (list 'step-vec obj 0 len (+ 2 (1- len)) 0 depth) work)
                        (push (list 'enter (aref obj 0) (1+ depth)) work))))))))
               (t
                (setq wire-ok nil)
                (add-circle 1)
                (push (cons 1 0) result-stack)))))
           ((eq kind 'step-list)
            (let* ((obj (nth 1 task))
                   (cur (nth 2 task))
                   (depth (nth 3 task))
                   (entries (nth 4 task))
                   (had-dotted (nth 5 task))
                   (res (pop result-stack)))
              (if had-dotted
                  ;; Dotted tail finished: back-propagate suffix sizes.
                  (finish-list obj entries (min cap (+ 3 (car res))) (1+ (cdr res)) t)
                ;; Car of `cur' just finished.
                (push (list cur (car res) (1+ (cdr res))) entries)
                (let ((nxt (cdr cur)))
                  (cond
                   ((null nxt)
                    (finish-list obj entries 0 0 nil))
                   ((consp nxt)
                    (let ((cstate (gethash nxt visited)))
                      (cond
                       ((eq cstate 'active)
                        (setq wire-ok nil)
                        (add-circle 3)
                        (finish-list obj entries 0 0 nil))
                       ((consp cstate)
                        (when (> (+ depth (cdr cstate)) 63)
                          (setq wire-ok nil))
                        (let ((rem-w (max 0 (- (car cstate) 2))))
                          (add-wire (1+ rem-w))
                          (add-circle 3)
                          (finish-list obj entries rem-w (cdr cstate) t)))
                       (t
                        (puthash nxt 'active visited)
                        (setq nodes (1+ nodes))
                        (add-wire 1)
                        (add-circle 1)
                        (if overflow
                            (push (cons 0 0) result-stack)
                          (push (list 'step-list obj nxt depth entries nil) work)
                          (push (list 'enter (car nxt) (1+ depth)) work))))))
                   (t
                    ;; Dotted tail.
                    (setq wire-ok nil)
                    (add-circle 3)
                    (if overflow
                        (push (cons 0 0) result-stack)
                      (push (list 'step-list obj cur depth entries t) work)
                      (push (list 'enter nxt (1+ depth)) work))))))))
           ((eq kind 'step-vec)
            (let* ((obj (nth 1 task))
                   (idx (nth 2 task))
                   (len (nth 3 task))
                   (sub-w (nth 4 task))
                   (sub-h (nth 5 task))
                   (depth (nth 6 task))
                   (res (pop result-stack)))
              (setq sub-w (min cap (+ sub-w (car res)))
                    sub-h (max sub-h (1+ (cdr res))))
              (let ((nxt (1+ idx)))
                (if (< nxt len)
                    (progn
                      (push (list 'step-vec obj nxt len sub-w sub-h depth) work)
                      (push (list 'enter (aref obj nxt) (1+ depth)) work))
                  (let ((memo (cons sub-w sub-h)))
                    (puthash obj memo visited)
                    (push memo result-stack)))))))))
      (cond
       (overflow 'oversized)
       (wire-ok (if (> wire-min max-chars) 'oversized 'ok))
       (t 'fallback)))))

(defun lispm-kernel-plan-handle-editor-read-batch (runtime session effect-id payload
                                                           &optional dispatch-fn)
  "Handle a coalesced `:editor-read-batch' PAYLOAD for SESSION's EFFECT-ID.
Each item in PAYLOAD's `:items' is evaluated via DISPATCH-FN, called with
`(TOOL INPUT-JSON)' and returning a cons `(STATUS . RESULT)' where STATUS
is `:ok' or `:error'.  DISPATCH-FN is required so the host preserves its
buffer visibility, formatting, and revision semantics.  Replies once to
RUNTIME with `lispm-kernel-agent-effect-reply'."
  (let* ((items (plist-get payload :items))
         (max-total-chars 262144)
         (err-msg "Editor read batch output budget exceeded")
         (err-len (length err-msg))
         (used-chars 0)
         (remaining (length items))
         (replied nil))
    (unwind-protect
        (let ((replies
               (mapcar
                (lambda (item)
                  (setq remaining (1- remaining))
                  (let* ((call-id (plist-get item :call-id))
                         (key (plist-get item :key))
                         (tool (plist-get item :tool))
                         (input-json (or (plist-get item :input-json) "{}"))
                         (reserve (* remaining err-len))
                         (avail (max 0 (- max-total-chars used-chars reserve)))
                         (outcome-pair
                          (cond
                           ((not (functionp dispatch-fn))
                            (let ((msg "Editor read batch requires a host dispatch-fn"))
                              (cons (cons :error msg) (length msg))))
                           ((< avail err-len)
                            (cons (cons :error err-msg) err-len))
                           (t
                            (let* ((raw
                                    (condition-case err
                                        (funcall dispatch-fn tool input-json)
                                      (error (cons :error (error-message-string err)))))
                                   (status (if (consp raw) (car raw) :error))
                                   (raw-v (if (consp raw) (cdr raw) raw)))
                              (cond
                               ;; Preflight string lengths before copying or decoding.
                               ((and (stringp raw-v)
                                     (if (multibyte-string-p raw-v)
                                         (> (length raw-v) avail)
                                       (> (length raw-v) (* 4 avail))))
                                (cons (cons :error err-msg) err-len))
                               ((stringp raw-v)
                                (let* ((val (if (fboundp 'lispm-kernel--plain)
                                                (lispm-kernel--plain raw-v)
                                              (copy-sequence (substring-no-properties raw-v))))
                                       (val-len (length val)))
                                  (if (> val-len avail)
                                      (cons (cons :error err-msg) err-len)
                                    (cons (cons status val) val-len))))
                               ((null raw-v)
                                (cons (cons status nil) 0))
                               (t
                                (pcase (lispm-kernel-plan--batch-wire-classify raw-v avail 3)
                                  ('oversized
                                   (cons (cons :error err-msg) err-len))
                                  ('ok
                                   (let* ((val (if (fboundp 'lispm-kernel--plain)
                                                   (lispm-kernel--plain raw-v)
                                                 (copy-tree raw-v t)))
                                          (val-len
                                           (let ((print-escape-newlines t)
                                                 (print-escape-control-characters t)
                                                 (print-escape-nonascii nil)
                                                 (print-escape-multibyte nil)
                                                 (print-length nil)
                                                 (print-level nil)
                                                 (print-circle nil)
                                                 (print-quoted nil)
                                                 (print-integers-as-characters nil))
                                             (length (prin1-to-string val)))))
                                     (if (> val-len avail)
                                         (cons (cons :error err-msg) err-len)
                                       (cons (cons status val) val-len))))
                                  (_
                                   (let ((val (lispm-kernel-plan--bounded-format-s raw-v avail)))
                                     (if (null val)
                                         (cons (cons :error err-msg) err-len)
                                       (cons (cons status val) (length val)))))))))))))
                    (setq used-chars (+ used-chars (cdr outcome-pair)))
                    (let ((outcome (car outcome-pair)))
                      (list :call-id call-id
                            :key key
                            :status (car outcome)
                            :result (cdr outcome)))))
                items)))
          (let ((inhibit-quit t))
            (lispm-kernel-agent-effect-reply runtime session effect-id :ok replies)
            (setq replied t)))
      (unless replied
        (let ((inhibit-quit t))
          (ignore-errors
            (lispm-kernel-agent-effect-reply
             runtime session effect-id :error "Editor read batch interrupted")))))))

(provide 'lispm-kernel-plan)

;;; lispm-kernel-plan.el ends here
