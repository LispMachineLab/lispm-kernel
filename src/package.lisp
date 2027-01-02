;;;; package.lisp --- The kernel's packages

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

;;; The kernel is a Common Lisp process that Emacs starts and talks to in
;;; S-expressions, one per line, over the process's standard input and
;;; output.  Emacs asks for work; the kernel does it on threads of its
;;; own and answers with chunks and one final word for each request.
;;;
;;;   wire      the S-expressions both sides read and print
;;;   json      JSON, as agents write their transcripts
;;;   files     stat with nanoseconds, directories, byte ranges
;;;   kernel    requests, worker pools, the outbox, the protocol, downloads,
;;;             programs
;;;   sessions  the agents' sessions, read from their transcripts

(defpackage #:lispm-kernel/csp
  (:use #:common-lisp)
  (:documentation "Lock-free CSP channels, cancellation gates, credit sinks and work-helping pools.")
  (:export #:mbox
           #:make-mbox
           #:mbox-p
           #:mbox-send
           #:mbox-recv
           #:mbox-try-recv
           #:mbox-drain
           #:mbox-count
           #:mbox-empty-p
           #:cancel-token
           #:make-cancel-token
           #:cancel-token-p
           #:cancel!
           #:cancelled-p
           #:await-cancel
           #:register-cancel-hook
           #:unregister-cancel-hook
           #:credit-sink
           #:make-credit-sink
           #:stream-credit
           #:make-stream-credit
           #:stream-credit-p
           #:stream-credit-waiting
           #:stream-credit-limit
           #:credit-sink-put-control
           #:credit-sink-put-chunk
           #:credit-sink-try-put-chunk
           #:credit-sink-register-room-hook
           #:credit-sink-unregister-room-hook
           #:credit-sink-take
           #:credit-sink-close
           #:credit-sink-waiting
           #:credit-sink-peak
           #:credit-sink-closed-p
           #:work-group
           #:make-work-group
           #:stop-work-group
           #:work-group-map))

(defpackage #:lispm-kernel/wire
  (:use #:common-lisp)
  (:documentation "S-expression wire reader and printer between Emacs and the kernel.")
  (:export #:wire-error
           #:*new-keyword-budget*
           #:read-message
           #:write-message
           #:message-string))

(defpackage #:lispm-kernel/json
  (:use #:common-lisp)
  (:documentation "Strict RFC 8259 JSON parser matching Emacs's json-parse-string.")
  (:export #:json-error
           #:parse-json
           #:encode-json
           #:json-object
           #:make-json-object
           #:json-object-p
           #:json-object-pairs
           #:json-number
           #:json-number-p
           #:json-number-text
           #:json-get))

(defpackage #:lispm-kernel/files
  (:use #:common-lisp)
  (:documentation "Nanosecond file stamps, directory listing and bounded byte-range reading.")
  (:export #:stamp
           #:stamp-p
           #:stamp-kind
           #:stamp-size
           #:stamp-mtime
           #:stamp-ctime
           #:stamp-inode
           #:stamp-device
           #:stamp=
           #:file-stamp
           #:directory-names
           #:map-directory-names
           #:split-path-root
           #:transcript-read
           #:transcript-read-head
           #:transcript-read-tail
           #:transcript-read-stamp
           #:transcript-read-cut
           #:transcript-read-size
           #:transcript-read-covered
           #:read-head-and-tail
           #:read-file-octets
           #:with-regular-file
           #:read-range
           #:octets-text
           #:octet-lines
           #:native-stat-p
           #:path-separator-p
           #:drive-prefix-p
           #:absolute-path-p
           #:normalize-path-separators
           #:trim-trailing-separator
           #:parent-directory-path
           #:join-path
           #:home-directory-path
           #:symlink-path-p
           #:readlink-path
           #:atomic-rename-file
           #:file-executable-p
           #:chmod-if-unix
           #:unlink-file-quietly
           #:temporary-directory-path))

(defpackage #:lispm-kernel
  (:use #:common-lisp #:lispm-kernel/csp #:lispm-kernel/wire)
  (:documentation "CSP request coordinator, priority worker pools, credit outbox and built-in jobs.")
  (:export #:+protocol+
           #:main
           ;; Structured conditions
           #:kernel-error
           #:message-error
           #:job-error
           #:fetch-error
           #:exec-error
           #:regex-error
           #:extension-error
           ;; Sidecar kernel extensions (v1)
           #:parse-extension-spec
           #:mount-extension
           #:unmount-extension
           #:unmount-all-extensions
           #:list-mounted-extensions
           ;; Defining work
           #:define-job
           #:emit
           #:checkpoint
           #:current-cancel-token
           #:parallel-map
           #:*cache-clearers*
           #:*background-stoppers*
           ;; A kernel in this process
           #:start-kernel
           #:stop-kernel
           #:stop-background-helpers
           #:handle-message
           #:handle-line
           #:kernel-stats
           ;; SSE decoding and agent control plane
           #:make-sse-decoder
           #:sse-feed
           #:sse-finish
           #:*agent-visible-flush-ms*
           #:*agent-hidden-flush-ms*
           #:*agent-effect-timeout*
           #:*agent-max-events*
           #:*agent-chunk-limit*
           #:*experimental-plan*
           #:kernel-epoch
           #:kernel-agent-snapshot
           #:kernel-agent-list
           #:run-socket-server
           ;; Search helpers shared with plan execution
           #:compile-matcher
           #:searchable-directory-p
           #:make-glob-predicate
           #:expand-search-entries
           #:scan-one-file
           ;; ACP proxy pure coalescing core
           #:make-acp-coalescer
           #:acp-coalescer-empty-p
           #:classify-acp-line
           #:acp-coalescer-push
           #:acp-coalescer-flush
           #:acp-ensure-newline))

(defpackage #:lispm-kernel/sessions
  (:use #:common-lisp #:lispm-kernel/csp #:lispm-kernel/json #:lispm-kernel/files)
  (:documentation "Parallel discovery and snapshot-isolated caching of Codex and Claude sessions.")
  (:import-from #:lispm-kernel
                #:job-error
                #:define-job
                #:emit
                #:checkpoint
                #:parallel-map
                #:*cache-clearers*
                #:*background-stoppers*)
  (:export #:scan-error
           #:scan
           #:clear-caches
           #:human-text-p
           #:content-text
           #:file-name-base))

(defpackage #:lispm-kernel/plan
  (:use #:common-lisp #:lispm-kernel/files)
  (:documentation "Typed algebraic Plan IR, pure rewrite passes, stamp cache, and parallel kernel execution.")
  (:import-from #:lispm-kernel
                #:job-error
                #:define-job
                #:checkpoint
                #:parallel-map
                #:*cache-clearers*
                #:*experimental-plan*
                #:compile-matcher
                #:searchable-directory-p
                #:make-glob-predicate
                #:expand-search-entries
                #:scan-one-file)
  (:export ;; Conditions
           #:plan-error
           #:plan-syntax-error
           #:plan-type-error
           #:plan-effect-error
           #:plan-budget-error
           #:algebraic-sandbox-error
           #:plan-continuation-error
           #:plan-snapshot-stale-error
           #:plan-validation-error
           ;; Algebraic sandbox policy
           #:algebraic-sandbox-policy
           #:make-algebraic-sandbox
           #:algebraic-sandbox-policy-p
           #:algebraic-sandbox-policy-allowed-roots
           #:algebraic-sandbox-policy-deny-paths
           #:algebraic-sandbox-policy-allow-effects
           #:algebraic-sandbox-policy-allow-effects-p
           #:algebraic-sandbox-policy-stage-writes
           #:algebraic-sandbox-policy-world-policy
           #:algebraic-sandbox-policy-world-router
           #:parse-algebraic-sandbox
           #:apply-algebraic-sandbox-wrapper
           #:algebraic-sandbox-path-allowed-p
           #:check-algebraic-sandbox-path
           #:verify-algebraic-sandbox
           #:derive-child-sandbox
           #:volatile-pseudo-path-p
           #:effect-domain
           ;; Operator specification & registry
           #:arg-spec
           #:make-arg-spec
           #:arg-spec-p
           #:arg-spec-key
           #:arg-spec-type
           #:arg-spec-required
           #:op-spec
           #:make-op-spec
           #:op-spec-p
           #:op-spec-name
           #:op-spec-in-schema
           #:op-spec-out-type
           #:op-spec-host
           #:op-spec-effect
           #:op-spec-algebra
           #:op-spec-resource-fn
           #:op-spec-merge-key-fn
           #:op-spec-suspendable
           #:default-op-registry
           #:find-op-spec
           ;; Algebraic predicates
           #:op-pure-p
           #:op-idempotent-p
           #:op-commutative-p
           #:op-cacheable-p
           #:op-batchable-p
           #:op-suspendable-p
           #:effect-host-p
           #:calls-commute-p
           #:calls-conflict-p
           #:effect-row-empty-p
           #:effect-row-subset-p
           #:effect-row-union
           #:effect-row-remove
           ;; Typed Plan AST
           #:plan-node
           #:plan-node-p
           #:plan-call
           #:make-plan-call
           #:plan-call-p
           #:plan-call-id
           #:plan-call-op
           #:plan-call-args
           #:plan-call-canonical-key
           #:plan-call-resource
           #:plan-call-lexical-resource
           #:plan-call-effectful
           #:plan-call-handlers
           #:plan-par
           #:make-plan-par
           #:plan-par-p
           #:plan-par-children
           #:plan-seq
           #:make-plan-seq
           #:plan-seq-p
           #:plan-seq-children
           #:plan-pure
           #:make-plan-pure
           #:plan-pure-p
           #:plan-pure-body
           #:plan-allow
           #:make-plan-allow
           #:plan-allow-p
           #:plan-allow-effects
           #:plan-allow-body
           #:plan-handle
           #:make-plan-handle
           #:plan-handle-p
           #:plan-handle-effect
           #:plan-handle-strategy
           #:plan-handle-config
           #:plan-handle-body
           #:plan-retry
           #:make-plan-retry
           #:plan-retry-p
           #:plan-retry-max-attempts
           #:plan-retry-body
           #:plan-fallback
           #:make-plan-fallback
           #:plan-fallback-p
           #:plan-fallback-primary
           #:plan-fallback-backup
           #:plan-branch
           #:make-plan-branch
           #:plan-branch-p
           #:plan-branch-id
           #:plan-branch-predicate
           #:plan-branch-then-branch
           #:plan-branch-else-branch
           #:plan-branch-then-return
           #:plan-branch-else-return
           #:plan-branch-compiled-then
           #:plan-branch-compiled-else
           #:plan-branch-out-type
           #:plan-branch-may-suspend
           #:plan-splice
           #:make-plan-splice
           #:plan-splice-p
           #:plan-splice-id
           #:plan-splice-source-ref
           #:plan-splice-allowed-effects
           #:plan-splice-imports
           #:plan-splice-out-type
           #:plan-splice-handlers
           #:plan-batch
           #:make-plan-batch
           #:plan-batch-p
           #:plan-batch-op
           #:plan-batch-merge-group
           #:plan-batch-members
           #:plan-ref
           #:make-plan-ref
           #:plan-ref-p
           #:plan-ref-id
           #:plan-ref-target-id
           #:plan-ref-canonical-key
           #:plan-arg-ref
           #:make-plan-arg-ref
           #:plan-arg-ref-p
           #:plan-arg-ref-target-id
           #:plan-arg-ref-field
           #:plan-wave
           #:make-plan-wave
           #:plan-wave-p
           #:plan-wave-index
           #:plan-wave-items
           #:plan-wave-kind
           #:compiled-plan
           #:compiled-plan-p
           #:compiled-plan-waves
           #:compiled-plan-refs
           #:compiled-plan-stats
           #:compiled-plan-root
           #:compiled-plan-effect-row
           ;; Pure compiler passes
           #:parse-plan
           #:infer-effect-row
           #:type-check-plan
           #:canonicalize-plan
           #:compile-plan
           #:compiled-plan-to-sexp
           ;; Stamp/epoch cache & execution
           #:plan-cache
           #:make-plan-cache
           #:plan-cache-p
           #:plan-cache-epoch
           #:plan-cache-clear
           #:plan-cache-invalidate-path
           #:plan-cache-bump-epoch
           #:plan-cache-current-epoch
           #:plan-cache-get-file
           #:plan-cache-put-file
           #:plan-cache-invalidate-kernel-path
           #:plan-cache-bump-kernel-epoch
           #:with-plan-fs-id-cache
           #:execute-plan
           #:resume-plan
           #:abort-plan-continuation
           #:export-durable-continuation
           #:restore-durable-continuation
           #:clear-plan-continuations
           #:*plan-max-splice-depth*
           #:clear-plan-caches))

(defpackage #:lispm-kernel/merkle
  (:use #:common-lisp #:lispm-kernel/files)
  (:documentation "Pure SBCL content-addressed Merkle tree, ephemeral short-chain DAG, 3-way merge, and reachability GC.")
  (:import-from #:lispm-kernel
                #:job-error
                #:define-job
                #:checkpoint
                #:*cache-clearers*)
  (:export ;; Conditions
           #:merkle-error
           #:merkle-path-error
           #:merkle-object-error
           #:merkle-toctou-error
           ;; SHA-256 hashing
           #:sha256-octets
           #:octets-hex
           #:sha256-hex
           #:sha256-tagged
           #:valid-oid-p
           ;; Pure line diff & 3-way merge
           #:binary-octets-p
           #:unified-diff
           #:merge3-octets
           ;; Store & structs
           #:merkle-store
           #:open-merkle-store
           #:merkle-store-p
           #:merkle-store-dir
           #:clear-merkle-caches
           #:tree-entry
           #:make-tree-entry
           #:tree-entry-p
           #:tree-entry-name
           #:tree-entry-kind
           #:tree-entry-mode
           #:tree-entry-oid
           #:merkle-commit
           #:merkle-commit-p
           #:merkle-commit-oid
           #:merkle-commit-parents
           #:merkle-commit-tree-oid
           #:merkle-commit-git-head
           #:merkle-commit-timestamp
           #:merkle-commit-message
           ;; CAS & Merkle operations
           #:safe-relative-path-p
           #:read-git-head
           #:put-blob
           #:get-blob
           #:put-tree
           #:get-tree
           #:create-commit
           #:get-commit
           #:put-ref
           #:get-ref
           #:list-refs
           #:release-ref
           #:snapshot-directory
           #:snapshot-commit
           #:materialize-tree
           #:diff-trees
           #:find-lca
           #:merge-commits
           #:finalize-merge
           #:dag-graph
           #:gc-store))

(defpackage #:lispm-kernel/prolog
  (:use #:common-lisp #:lispm-kernel/files)
  (:documentation "Zero-dependency embedded Prolog engine and incremental Org-mode fact projector.")
  (:import-from #:lispm-kernel
                #:job-error
                #:define-job
                #:emit
                #:checkpoint
                #:*cache-clearers*)
  (:import-from #:lispm-kernel/merkle
                #:merkle-error
                #:open-merkle-store
                #:get-commit
                #:merkle-commit-tree-oid
                #:snapshot-directory
                #:diff-trees
                #:sha256-hex)
  (:export ;; Conditions
           #:prolog-error
           #:prolog-error-message
           #:prolog-syntax-error
           #:prolog-syntax-error-line
           #:prolog-syntax-error-column
           #:prolog-budget-error
           #:prolog-budget-error-reason
           ;; Terms & unification
           #:pvar
           #:pvar-p
           #:pvar-id
           #:pvar-name
           #:pcompound
           #:pcompound-p
           #:pcompound-functor
           #:pcompound-arity
           #:pcompound-args
           #:pnil
           #:pnil-p
           #:*nil-term*
           #:pclause
           #:pclause-p
           #:pclause-head
           #:pclause-body
           #:make-pcompound
           #:make-pclause
           #:plist-from-lisp
           #:deref
           #:term-to-string
           #:term-to-wire
           #:sexp-to-clauses
           #:sexp-to-query
           ;; Parsing & static checking
           #:parse-prolog-program
           #:parse-prolog-query
           #:check-prolog
           ;; Execution & explanation
           #:compile-program
           #:run-query
           #:explain-query
           ;; Org projection & Merkle bridge
           #:project-org-text
           #:project-org-workspace
           #:project-merkle-changes
           #:default-lispm-prelude
           #:clear-prolog-caches))
