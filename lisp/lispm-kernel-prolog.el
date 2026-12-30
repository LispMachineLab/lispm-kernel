;;; lispm-kernel-prolog.el --- Embedded Prolog query client for lispm-kernel -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-kernel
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

;; Emacs Lisp client for `lispm-kernel''s embedded Prolog engine over
;; projected Org-mode facts and Merkle diff state.
;;
;; Extracts `#+begin_src prolog' rule blocks from Org files, synchronizes
;; Org workspace files incrementally by SHA-256 content hash, and exposes
;; asynchronous RPC wrappers (`lispm-kernel-prolog-check',
;; `lispm-kernel-prolog-query', `lispm-kernel-prolog-explain') plus read-only
;; relational query helpers for `lispm-agent'.

;;; Code:

(require 'cl-lib)
(require 'lispm-kernel)

(define-error 'lispm-kernel-prolog-error "LispM kernel Prolog error" 'lispm-kernel-error)

(defvar lispm-kernel-prolog--synced-hashes (make-hash-table :test #'eq :weakness 'key)
  "Weak map from RUNTIME -> hash table of `(WORKSPACE . REL-PATH)' -> SHA-256 hex.")

(defvar lispm-kernel-prolog--file-stat-cache (make-hash-table :test #'equal)
  "Map from ABS-PATH -> `(MTIME SIZE HASH TEXT)' avoiding redundant disk reads.")

(defvar lispm-kernel-prolog--retry-handles (make-hash-table :test #'eq :weakness 'key)
  "Weak map from RUNTIME -> hash table of ORIG-ID -> retry handle plist.")

(defun lispm-kernel-prolog--retry-table (runtime &optional create)
  "Return retry handle table for RUNTIME; allocate when CREATE is non-nil."
  (or (gethash runtime lispm-kernel-prolog--retry-handles)
      (when create
        (let ((tbl (make-hash-table :test #'eql)))
          (puthash runtime tbl lispm-kernel-prolog--retry-handles)
          tbl))))

(defun lispm-kernel-prolog--cancel-retry (runtime id)
  "Propagate `lispm-kernel-cancel' on RUNTIME from ID to any active retry."
  (when-let* ((tbl (lispm-kernel-prolog--retry-table runtime))
              (handle (gethash id tbl)))
    (plist-put handle :cancelled t)
    (when-let* ((retry-id (plist-get handle :retry-id)))
      (plist-put handle :retry-id nil)
      (lispm-kernel-cancel runtime retry-id))))

(advice-add 'lispm-kernel-cancel :after #'lispm-kernel-prolog--cancel-retry)

;;;; Pure Org block extraction & incremental hash sync

(defconst lispm-kernel-prolog--default-todo-keywords
  '("TODO" "NEXT" "IN-PROGRESS" "WAITING" "BLOCKED" "DONE" "CANCELLED" "CANCELED")
  "Default Org TODO keywords matching kernel `*default-todo-keywords*'.")

(defun lispm-kernel-prolog--comment-heading-level (line keywords)
  "Return heading level if LINE is a `* [TODO] [#X] COMMENT' heading, else nil.
KEYWORDS is the active list of Org TODO keywords for the file."
  (let ((case-fold-search nil))
    (when (string-match "\\`\\(\\*+\\)[ \t]+\\(.*\\)\\'" line)
      (let* ((lvl (length (match-string 1 line)))
             (rest (string-trim-left (match-string 2 line))))
        ;; Strip optional recognized TODO keyword
        (when (string-match "\\`\\([^ \t]+\\)[ \t]+\\(.*\\)\\'" rest)
          (when (member (match-string 1 rest) keywords)
            (setq rest (string-trim-left (match-string 2 rest)))))
        ;; Strip optional priority cookie [#A]
        (when (string-match "\\`\\[#.\\][ \t]+\\(.*\\)\\'" rest)
          (setq rest (string-trim-left (match-string 1 rest))))
        (when (string-match-p "\\`COMMENT\\(?:[ \t]\\|\\'\\)" rest)
          lvl)))))

(defun lispm-kernel-prolog--extract-todo-keywords (lines)
  "Return file-local TODO keywords from `#+TODO:' in LINES, or defaults."
  (let ((in-src nil)
        (in-comment nil)
        (in-example nil)
        (comment-subtree-level nil)
        (declared nil))
    (dolist (line lines)
      (let ((down (downcase line))
            (active-kws (or declared lispm-kernel-prolog--default-todo-keywords)))
        (cond
         (in-comment
          (when (string-match-p "\\`[ \t]*#\\+end_comment[ \t]*\\'" down)
            (setq in-comment nil)))
         (in-example
          (when (string-match-p "\\`[ \t]*#\\+end_example[ \t]*\\'" down)
            (setq in-example nil)))
         (in-src
          (when (string-match-p "\\`[ \t]*#\\+end_src[ \t]*\\'" down)
            (setq in-src nil)))
         (comment-subtree-level
          (when (string-match "\\`\\(\\*+\\)[ \t]+" line)
            (let ((lvl (length (match-string 1 line))))
              (when (<= lvl comment-subtree-level)
                (setq comment-subtree-level
                      (lispm-kernel-prolog--comment-heading-level line active-kws))))))
         ((lispm-kernel-prolog--comment-heading-level line active-kws)
          (setq comment-subtree-level
                (lispm-kernel-prolog--comment-heading-level line active-kws)))
         ((string-match-p "\\`[ \t]*#\\+begin_comment\\(?:[ \t].*\\)?\\'" down)
          (setq in-comment t))
         ((string-match-p "\\`[ \t]*#\\+begin_example\\(?:[ \t].*\\)?\\'" down)
          (setq in-example t))
         ((string-match-p "\\`[ \t]*#\\+begin_src\\(?:[ \t].*\\)?\\'" down)
          (setq in-src t))
         ((string-match "\\`[ \t]*#\\+\\(?:seq_\\)?todo:[ \t]*\\(.*\\)\\'" down)
          (let* ((raw (substring line (- (length line) (length (match-string 1 down))))))
            (dolist (w (split-string raw "[ \t,]+" t))
              (unless (string= w "|")
                (let ((kw (if (string-match "\\`\\([^(]+\\)(" w) (match-string 1 w) w)))
                  (cl-pushnew kw declared :test #'string=)))))))))
    (or declared lispm-kernel-prolog--default-todo-keywords)))

(defun lispm-kernel-prolog-extract-blocks-from-string (text &optional file)
  "Extract `#+begin_src prolog' blocks from Org TEXT for optional FILE.
Return a list of plists `(:file FILE :line LINE :code STRING)'."
  (let* ((lines (split-string text "\r?\n"))
         (keywords (lispm-kernel-prolog--extract-todo-keywords lines))
         (line-no 0)
         (in-block nil)
         (in-other-block nil)
         (in-comment nil)
         (in-example nil)
         (comment-subtree-level nil)
         (start-line 0)
         (acc nil)
         (blocks nil))
    (dolist (line lines)
      (setq line-no (1+ line-no))
      (let ((down (downcase line)))
        (cond
         (in-comment
          (when (string-match-p "\\`[ \t]*#\\+end_comment[ \t]*\\'" down)
            (setq in-comment nil)))
         (in-example
          (when (string-match-p "\\`[ \t]*#\\+end_example[ \t]*\\'" down)
            (setq in-example nil)))
         (in-block
          (if (string-match-p "\\`[ \t]*#\\+end_src[ \t]*\\'" down)
              (progn
                (push (list :file (or file "")
                            :line start-line
                            :code (mapconcat #'identity (nreverse acc) "\n"))
                      blocks)
                (setq in-block nil acc nil))
            (push line acc)))
         (in-other-block
          (when (string-match-p "\\`[ \t]*#\\+end_src[ \t]*\\'" down)
            (setq in-other-block nil)))
         (comment-subtree-level
          (when (string-match "\\`\\(\\*+\\)[ \t]+" line)
            (let ((lvl (length (match-string 1 line))))
              (when (<= lvl comment-subtree-level)
                (setq comment-subtree-level
                      (lispm-kernel-prolog--comment-heading-level line keywords))))))
         ((lispm-kernel-prolog--comment-heading-level line keywords)
          (setq comment-subtree-level
                (lispm-kernel-prolog--comment-heading-level line keywords)))
         ((string-match-p "\\`[ \t]*#\\+begin_comment\\(?:[ \t].*\\)?\\'" down)
          (setq in-comment t))
         ((string-match-p "\\`[ \t]*#\\+begin_example\\(?:[ \t].*\\)?\\'" down)
          (setq in-example t))
         ((string-match-p "\\`[ \t]*#\\+begin_src[ \t]+prolog\\(?:[ \t].*\\)?\\'" down)
          (setq in-block t start-line (1+ line-no) acc nil))
         ((string-match-p "\\`[ \t]*#\\+begin_src\\(?:[ \t].*\\)?\\'" down)
          (setq in-other-block t)))))
    (nreverse blocks)))

(defun lispm-kernel-prolog-extract-blocks (file)
  "Read Org FILE and return extracted `#+begin_src prolog' block plists."
  (with-temp-buffer
    (insert-file-contents file)
    (lispm-kernel-prolog-extract-blocks-from-string
     (buffer-substring-no-properties (point-min) (point-max))
     file)))

(defun lispm-kernel-prolog--runtime-cache (runtime &optional create)
  "Return synced file-hash table for RUNTIME; allocate when CREATE is non-nil."
  (or (gethash runtime lispm-kernel-prolog--synced-hashes)
      (when create
        (let ((tbl (make-hash-table :test #'equal)))
          (puthash runtime tbl lispm-kernel-prolog--synced-hashes)
          tbl))))

(defun lispm-kernel-prolog-reset-sync-cache (&optional runtime)
  "Clear cached synced file hashes for RUNTIME, or all runtimes if NIL."
  (if (null runtime)
      (progn
        (clrhash lispm-kernel-prolog--synced-hashes)
        (clrhash lispm-kernel-prolog--file-stat-cache))
    (remhash runtime lispm-kernel-prolog--synced-hashes)))

(defun lispm-kernel-prolog--read-file-text (abs-path)
  "Return UTF-8 text of ABS-PATH without modifying buffers."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents abs-path))
    (buffer-substring-no-properties (point-min) (point-max))))

(defun lispm-kernel-prolog--commit-synced-hashes (sent-hashes)
  "Record SENT-HASHES `(((RUNTIME WORKSPACE REL) . HASH) ...)' as acknowledged."
  (dolist (entry sent-hashes)
    (let* ((key (car entry))
           (rt (car key))
           (subkey (cons (cadr key) (caddr key)))
           (tbl (lispm-kernel-prolog--runtime-cache rt t)))
      (puthash subkey (cdr entry) tbl))))

(defun lispm-kernel-prolog--invalidate-workspace-hashes (runtime workspace)
  "Forget synced file hashes for WORKSPACE on RUNTIME so next call resends text."
  (when-let* ((tbl (lispm-kernel-prolog--runtime-cache runtime)))
    (let ((keys nil))
      (maphash (lambda (k _v)
                 (when (equal (car k) workspace)
                   (push k keys)))
               tbl)
      (dolist (k keys)
        (remhash k tbl)))))

(defun lispm-kernel-prolog--normalize-sexp (form)
  "Encode S-expr Prolog variables in FORM as wire-safe `(:prolog-var \"X\")'."
  (cond
   ((symbolp form)
    (let ((name (symbol-name form)))
      (cond
       ((string-prefix-p ":?" name)
        (let ((v (upcase (substring name 2))))
          (list :prolog-var (if (string-empty-p v) "_" v))))
       ((string-prefix-p "?" name)
        (let ((v (upcase (substring name 1))))
          (list :prolog-var (if (string-empty-p v) "_" v))))
       (t form))))
   ((consp form)
    (mapcar #'lispm-kernel-prolog--normalize-sexp form))
   ((vectorp form)
    (vconcat (mapcar #'lispm-kernel-prolog--normalize-sexp form)))
   (t form)))

(defun lispm-kernel-prolog--normalize-merkle (merkle)
  "Normalize `:store' and `:root' paths in MERKLE plist for the kernel."
  (when (listp merkle)
    (let ((out (copy-sequence merkle)))
      (dolist (key '(:store :root))
        (when-let* ((val (plist-get out key))
                    ((stringp val)))
          (let ((expanded (expand-file-name val)))
            (setq out (plist-put out key
                                 (if (fboundp 'lispm-kernel-local-path)
                                     (lispm-kernel-local-path expanded)
                                   expanded))))))
      out)))

(defun lispm-kernel-prolog--read-file-cached (abs-path)
  "Return `(HASH . TEXT)' for ABS-PATH using mtime/size stat cache when unchanged."
  (let* ((attrs (file-attributes abs-path))
         (mtime (and attrs (file-attribute-modification-time attrs)))
         (size (and attrs (file-attribute-size attrs)))
         (cached (and attrs (gethash abs-path lispm-kernel-prolog--file-stat-cache))))
    (if (and cached
             (equal (nth 0 cached) mtime)
             (eql (nth 1 cached) size))
        (cons (nth 2 cached) (nth 3 cached))
      (let* ((text (lispm-kernel-prolog--read-file-text abs-path))
             (hash (secure-hash 'sha256 (encode-coding-string text 'utf-8))))
        (when attrs
          (when (>= (hash-table-count lispm-kernel-prolog--file-stat-cache) 1024)
            (clrhash lispm-kernel-prolog--file-stat-cache))
          (puthash abs-path (list mtime size hash text)
                   lispm-kernel-prolog--file-stat-cache))
        (cons hash text)))))

(defun lispm-kernel-prolog-prepare-files (runtime workspace files &optional root skip-extract)
  "Prepare incremental file specs for FILES in WORKSPACE on RUNTIME.
Each element of FILES may be a file path string or a plist
`(:path REL :text TEXT)'.  Optional ROOT normalizes relative paths.
When SKIP-EXTRACT is non-nil, omit client-side `:extracted-rules' scanning.
Unchanged files omit `:text' so the kernel reuses its cached projection."
  (let ((specs nil)
        (full-specs nil)
        (rules-parts nil)
        (sent-hashes nil)
        (all-hashes nil)
        (norm-root (when root (expand-file-name root))))
    (dolist (entry files)
      (let* ((abs (cond
                   ((stringp entry)
                    (expand-file-name entry norm-root))
                   ((and (listp entry) (plist-get entry :abs-path))
                    (expand-file-name (plist-get entry :abs-path) norm-root))
                   ((and (listp entry) (null (plist-get entry :text))
                         (plist-get entry :path))
                    (expand-file-name (plist-get entry :path) norm-root))
                   ((listp entry) nil)
                   (t (signal 'lispm-kernel-prolog-error
                              (list (format "Invalid file spec: %S" entry))))))
             (rel (cond
                   ((stringp entry)
                    (if norm-root (file-relative-name abs norm-root) entry))
                   ((listp entry)
                    (let ((p (plist-get entry :path)))
                      (cond
                       ((and p norm-root (file-name-absolute-p p))
                        (file-relative-name (expand-file-name p) norm-root))
                       (p p)
                       (abs (if norm-root (file-relative-name abs norm-root) abs)))))
                   (t (signal 'lispm-kernel-prolog-error
                              (list (format "Invalid file spec: %S" entry))))))
             (inline-p (and (listp entry) (stringp (plist-get entry :text))))
             (pair (if inline-p
                       (let ((txt (plist-get entry :text)))
                         (cons (secure-hash 'sha256 (encode-coding-string txt 'utf-8)) txt))
                     (lispm-kernel-prolog--read-file-cached abs)))
             (hash (car pair))
             (text (cdr pair))
             (cache-key (list runtime workspace rel))
             (rt-tbl (lispm-kernel-prolog--runtime-cache runtime))
             (prev-hash (and rt-tbl (gethash (cons workspace rel) rt-tbl))))
        (unless skip-extract
          (dolist (blk (lispm-kernel-prolog-extract-blocks-from-string text rel))
            (push (plist-get blk :code) rules-parts)))
        (push (cons cache-key hash) all-hashes)
        (push (list :path rel :hash hash :text text) full-specs)
        (if (and prev-hash (string= prev-hash hash))
            (push (list :path rel :hash hash) specs)
          (push (cons cache-key hash) sent-hashes)
          (push (list :path rel :hash hash :text text) specs))))
    (list :files (nreverse specs)
          :full-files (nreverse full-specs)
          :extracted-rules (when rules-parts
                             (mapconcat #'identity (nreverse rules-parts) "\n"))
          :sent-hashes (nreverse sent-hashes)
          :all-hashes (nreverse all-hashes))))

;;;; Core RPC wrappers

(defun lispm-kernel-prolog--submit (runtime job payload on-result owner generation timeout)
  "Submit Prolog JOB with PAYLOAD to RUNTIME, notifying ON-RESULT."
  (unless (lispm-kernel-live-p runtime)
    (signal 'lispm-kernel-prolog-error '("Kernel runtime is not running")))
  (lispm-kernel-submit runtime job payload
                       :owner owner
                       :generation generation
                       :timeout timeout
                       :on-result on-result))

(cl-defun lispm-kernel-prolog-check (runtime
                                     &key rules rules-sexp query query-sexp
                                     known-predicates prelude
                                     (owner 0) (generation 0)
                                     (timeout lispm-kernel-request-timeout)
                                     on-result)
  "Run syntax and static checks (`prolog-check') on RUNTIME.
Checks RULES, RULES-SEXP, QUERY, and QUERY-SEXP against KNOWN-PREDICATES
and optional PRELUDE.  Submits with OWNER, GENERATION, and TIMEOUT,
passing the diagnostics plist to ON-RESULT."
  (lispm-kernel-prolog--submit
   runtime 'prolog-check
   `(,@(when rules (list :rules rules))
     ,@(when rules-sexp (list :rules-sexp (lispm-kernel-prolog--normalize-sexp rules-sexp)))
     ,@(when query (list :query query))
     ,@(when query-sexp (list :query-sexp (lispm-kernel-prolog--normalize-sexp query-sexp)))
     ,@(when known-predicates (list :known-predicates known-predicates))
     ,@(when prelude (list :prelude t)))
   on-result owner generation timeout))

(defun lispm-kernel-prolog--build-query-payload
    (runtime workspace files root merkle changed-files rules rules-sexp
             query query-sexp table auto-table prelude include-org-blocks
             max-steps max-depth max-solutions trace &optional stream-p)
  "Construct query payload plist for RUNTIME and WORKSPACE.
Bundles FILES, ROOT, MERKLE, CHANGED-FILES, RULES, RULES-SEXP, QUERY,
QUERY-SEXP, TABLE, AUTO-TABLE, PRELUDE, INCLUDE-ORG-BLOCKS, MAX-STEPS,
MAX-DEPTH, MAX-SOLUTIONS, TRACE, and STREAM-P."
  (let* ((effective-root (or root (and (listp merkle) (plist-get merkle :root))))
         (norm-merkle (lispm-kernel-prolog--normalize-merkle merkle))
         (prepared (when files
                     (lispm-kernel-prolog-prepare-files runtime workspace files effective-root t)))
         (file-specs (plist-get prepared :files))
         (full-specs (plist-get prepared :full-files))
         (sent-hashes (plist-get prepared :sent-hashes))
         (all-hashes (plist-get prepared :all-hashes))
         (make-payload
          (lambda (fspecs)
            `(,@(when workspace (list :workspace workspace))
              ,@(when fspecs (list :files fspecs))
              ,@(when norm-merkle (list :merkle norm-merkle))
              ,@(when changed-files (list :changed-files changed-files))
              ,@(when rules (list :rules rules))
              ,@(when rules-sexp (list :rules-sexp (lispm-kernel-prolog--normalize-sexp rules-sexp)))
              ,@(when query (list :query query))
              ,@(when query-sexp (list :query-sexp (lispm-kernel-prolog--normalize-sexp query-sexp)))
              ,@(when table (list :table table))
              ,@(when auto-table (list :auto-table t))
              ,@(when prelude (list :prelude t))
              ,@(when include-org-blocks (list :include-org-blocks t))
              ,@(when max-steps (list :max-steps max-steps))
              ,@(when max-depth (list :max-depth max-depth))
              ,@(when max-solutions (list :max-solutions max-solutions))
              ,@(when trace (list :trace t))
              :stream ,(and stream-p t)))))
    (list :payload (funcall make-payload file-specs)
          :full-payload (when full-specs (funcall make-payload full-specs))
          :sent-hashes sent-hashes
          :all-hashes all-hashes)))

(defun lispm-kernel-prolog--cache-miss-error-p (value)
  "Return non-nil when kernel error VALUE indicates an evicted hash-only Org file."
  (and (stringp value)
       (string-match-p "Cache miss for hash-only Org file" value)))

(defun lispm-kernel-prolog--prune-retries (runtime rt-retries)
  "Remove settled or superseded retry handles from RT-RETRIES for RUNTIME."
  (when (and rt-retries (lispm-kernel-runtime-p runtime))
    (let ((reqs (lispm-kernel-runtime-requests runtime))
          (gens (lispm-kernel-runtime-generations runtime))
          (stale nil))
      (maphash
       (lambda (orig-id handle)
         (let ((retry-id (plist-get handle :retry-id))
               (h-owner (plist-get handle :owner))
               (h-gen (plist-get handle :generation)))
           (when (or (and (not (gethash orig-id reqs))
                          (not (and retry-id (gethash retry-id reqs))))
                     (and (numberp h-gen)
                          (/= h-gen (gethash h-owner gens 0))))
             (push orig-id stale))))
       rt-retries)
      (dolist (id stale)
        (remhash id rt-retries)))))

(defun lispm-kernel-prolog--submit-with-retry
    (runtime job workspace built owner generation timeout on-solution on-result)
  "Submit JOB on RUNTIME for WORKSPACE with BUILT payload, retrying once.
Forwards OWNER, GENERATION, TIMEOUT, ON-SOLUTION, and ON-RESULT while
maintaining cancellation through the returned request ID across retries."
  (let* ((deadline (when (numberp timeout) (+ (float-time) timeout)))
         (payload (plist-get built :payload))
         (full-payload (plist-get built :full-payload))
         (sent-hashes (plist-get built :sent-hashes))
         (all-hashes (plist-get built :all-hashes))
         (had-omitted (and full-payload (< (length sent-hashes) (length all-hashes))))
         (handle (list :cancelled nil :retry-id nil :owner owner :generation generation))
         (rt-retries (lispm-kernel-prolog--retry-table runtime t))
         (orig-id nil))
    (lispm-kernel-prolog--prune-retries runtime rt-retries)
    (setq orig-id
          (lispm-kernel-prolog--submit
           runtime job payload
           (lambda (kind value)
             (cond
              ((eq kind 'chunk)
               (when on-solution (funcall on-solution value)))
              ((and (memq kind '(failed error)) had-omitted
                    (lispm-kernel-prolog--cache-miss-error-p value))
               (lispm-kernel-prolog--invalidate-workspace-hashes runtime workspace)
               (cond
                ((plist-get handle :cancelled)
                 (remhash orig-id rt-retries)
                 (when on-result (funcall on-result 'cancelled nil)))
                ((and deadline (<= (- deadline (float-time)) 0))
                 (remhash orig-id rt-retries)
                 (when on-result (funcall on-result 'timeout nil)))
                (t
                 (condition-case err
                     (let* ((remaining (when deadline (- deadline (float-time))))
                            (retry-id
                             (lispm-kernel-prolog--submit
                              runtime job full-payload
                              (lambda (rk rv)
                                (if (eq rk 'chunk)
                                    (when on-solution (funcall on-solution rv))
                                  (remhash orig-id rt-retries)
                                  (when (eq rk 'success)
                                    (lispm-kernel-prolog--commit-synced-hashes all-hashes))
                                  (when on-result (funcall on-result rk rv))))
                              owner generation remaining)))
                       (plist-put handle :retry-id retry-id))
                   (error
                    (remhash orig-id rt-retries)
                    (when on-result
                      (funcall on-result 'failed (error-message-string err))))))))
              (t
               (remhash orig-id rt-retries)
               (cond
                ((eq kind 'success)
                 (lispm-kernel-prolog--commit-synced-hashes sent-hashes))
                ((and (memq kind '(failed error))
                      (lispm-kernel-prolog--cache-miss-error-p value))
                 (lispm-kernel-prolog--invalidate-workspace-hashes runtime workspace)))
               (when on-result (funcall on-result kind value)))))
           owner generation timeout))
    (puthash orig-id handle rt-retries)
    orig-id))

(cl-defun lispm-kernel-prolog-query (runtime
                                     &key (workspace "default") files root
                                     merkle changed-files rules rules-sexp
                                     query query-sexp table auto-table
                                     prelude (include-org-blocks t)
                                     max-steps max-depth max-solutions trace
                                     (owner 0) (generation 0)
                                     (timeout lispm-kernel-request-timeout)
                                     on-solution on-result)
  "Execute a bounded Prolog query on RUNTIME over WORKSPACE facts.
Projects FILES under ROOT plus MERKLE and CHANGED-FILES, combining RULES,
RULES-SEXP, QUERY, QUERY-SEXP, TABLE, AUTO-TABLE, PRELUDE, and
INCLUDE-ORG-BLOCKS under MAX-STEPS, MAX-DEPTH, MAX-SOLUTIONS, and TRACE.
Submits with OWNER, GENERATION, and TIMEOUT, invoking ON-SOLUTION for
chunks and ON-RESULT for completion."
  (let ((built (lispm-kernel-prolog--build-query-payload
                runtime workspace files root merkle changed-files
                rules rules-sexp query query-sexp table auto-table
                prelude include-org-blocks max-steps max-depth max-solutions trace
                (not (null on-solution)))))
    (lispm-kernel-prolog--submit-with-retry
     runtime 'prolog-query workspace built owner generation timeout
     on-solution on-result)))

(cl-defun lispm-kernel-prolog-explain (runtime
                                       &key (workspace "default") files root
                                       merkle changed-files rules rules-sexp
                                       query query-sexp table auto-table
                                       prelude (include-org-blocks t)
                                       max-steps max-depth
                                       (owner 0) (generation 0)
                                       (timeout lispm-kernel-request-timeout)
                                       on-result)
  "Return derivation tree or failing goals for a Prolog query on RUNTIME.
Projects WORKSPACE FILES under ROOT plus MERKLE and CHANGED-FILES with
RULES, RULES-SEXP, QUERY, QUERY-SEXP, TABLE, AUTO-TABLE, PRELUDE, and
INCLUDE-ORG-BLOCKS under MAX-STEPS and MAX-DEPTH.  Submits with OWNER,
GENERATION, TIMEOUT, and ON-RESULT."
  (let ((built (lispm-kernel-prolog--build-query-payload
                runtime workspace files root merkle changed-files
                rules rules-sexp query query-sexp table auto-table
                prelude include-org-blocks max-steps max-depth nil nil)))
    (lispm-kernel-prolog--submit-with-retry
     runtime 'prolog-explain workspace built owner generation timeout
     nil on-result)))

;;;; Read-only query helpers for lispm-agent

(cl-defun lispm-kernel-prolog-actionable-tasks (runtime files
                                                        &key (workspace "default") root
                                                        rules max-solutions
                                                        (owner 0) (generation 0)
                                                        (timeout lispm-kernel-request-timeout)
                                                        on-solution on-result)
  "Query actionable tasks on RUNTIME across Org FILES in WORKSPACE.
Normalizes paths under ROOT with optional RULES and MAX-SOLUTIONS,
submitting with OWNER, GENERATION, TIMEOUT, ON-SOLUTION, and ON-RESULT."
  (lispm-kernel-prolog-query
   runtime
   :workspace workspace
   :files files
   :root root
   :rules rules
   :prelude t
   :query "actionable_task(File, Id, Title)."
   :max-solutions max-solutions
   :owner owner
   :generation generation
   :timeout timeout
   :on-solution on-solution
   :on-result on-result))

(cl-defun lispm-kernel-prolog-stale-notes (runtime files
                                                   &key (workspace "default") root
                                                   merkle changed-files rules max-solutions
                                                   (owner 0) (generation 0)
                                                   (timeout lispm-kernel-request-timeout)
                                                   on-solution on-result)
  "Query Org headings on RUNTIME in WORKSPACE FILES linked to changed paths.
Joins ROOT-relative links against MERKLE or CHANGED-FILES with optional
RULES and MAX-SOLUTIONS, forwarding OWNER, GENERATION, TIMEOUT,
ON-SOLUTION, and ON-RESULT."
  (lispm-kernel-prolog-query
   runtime
   :workspace workspace
   :files files
   :root root
   :merkle merkle
   :changed-files changed-files
   :rules rules
   :prelude t
   :query "stale_node(File, Id, Title, Path)."
   :max-solutions max-solutions
   :owner owner
   :generation generation
   :timeout timeout
   :on-solution on-solution
   :on-result on-result))

(cl-defun lispm-kernel-prolog-agent-conflicts (runtime files
                                                       &key (workspace "default") root
                                                       rules max-solutions
                                                       (owner 0) (generation 0)
                                                       (timeout lispm-kernel-request-timeout)
                                                       on-solution on-result)
  "Query multi-agent workspace conflicts on RUNTIME across Org FILES.
Runs in WORKSPACE under ROOT with optional RULES and MAX-SOLUTIONS,
forwarding OWNER, GENERATION, TIMEOUT, ON-SOLUTION, and ON-RESULT."
  (lispm-kernel-prolog-query
   runtime
   :workspace workspace
   :files files
   :root root
   :rules rules
   :prelude t
   :query "workspace_conflict(Workspace, Agent1, Id1, Agent2, Id2)."
   :max-solutions max-solutions
   :owner owner
   :generation generation
   :timeout timeout
   :on-solution on-solution
   :on-result on-result))

(provide 'lispm-kernel-prolog)
;;; lispm-kernel-prolog.el ends here
