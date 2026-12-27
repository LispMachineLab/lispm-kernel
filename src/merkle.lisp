;;;; merkle.lisp --- Pure SBCL Merkle Tree CAS, Ephemeral Short-Chain DAG, Merge & GC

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

;;; Native Common Lisp content-addressed Merkle tree with zero external git
;;; or C library dependencies.  Models Agent workspace history as an ephemeral
;;; short-chain Commit DAG anchored on a project root (and optional pure-Lisp
;;; `.git/HEAD' provenance hash), with nanosecond stat-cached incremental
;;; snapshots, O(1) identical-subtree diff skipping, 3-way DAG merging with
;;; TOCTOU verification and rollback, and mark-and-sweep reachability GC.

(in-package #:lispm-kernel/merkle)

;;;; Structured conditions

(define-condition merkle-error (error)
  ((text :initarg :text :reader merkle-error-text))
  (:report (lambda (c stream)
             (write-string (merkle-error-text c) stream))))

(define-condition merkle-path-error (merkle-error)
  ((path :initarg :path :reader merkle-path-error-path)))

(define-condition merkle-object-error (merkle-error)
  ((oid :initarg :oid :reader merkle-object-error-oid)))

(define-condition merkle-toctou-error (merkle-error)
  ((path :initarg :path :reader merkle-toctou-error-path)))

;;;; Constants and data model

(defparameter *default-ignored-directories*
  '(".git" ".lispm-merkle" "node_modules" "target" "dist" "build"
    "__pycache__" ".venv" ".elpa" ".cask" ".direnv" ".cache")
  "Directory basenames skipped by default during Merkle snapshots.")

(defparameter *default-max-file-size* (* 10 1024 1024)
  "Default maximum file size in bytes (10 MiB) snapshotted into the CAS.")

(defstruct (tree-entry (:constructor make-tree-entry (name kind mode oid)) (:copier nil))
  "One canonical entry in a Merkle directory tree."
  (name "" :type string :read-only t)
  (kind :blob :type (member :blob :tree) :read-only t)
  (mode #o100644 :type fixnum :read-only t)
  (oid "" :type string :read-only t))

(defstruct (merkle-commit
            (:constructor make-merkle-commit (oid parents tree-oid git-head timestamp message))
            (:copier nil))
  "One immutable Commit DAG node in an ephemeral Merkle short-chain."
  (oid "" :type string :read-only t)
  (parents nil :type list :read-only t)
  (tree-oid "" :type string :read-only t)
  (git-head nil :type (or null string) :read-only t)
  (timestamp 0 :type integer :read-only t)
  (message "" :type string :read-only t))

(defstruct (merkle-store (:constructor %make-merkle-store (dir)) (:copier nil))
  "A content-addressed Merkle object store with an in-memory nanosecond stat cache."
  (dir "" :type string :read-only t)
  (stat-cache (make-hash-table :test #'equal) :type hash-table :read-only t)
  (lock (sb-thread:make-mutex :name "merkle-store") :read-only t))

(defvar *store-registry* (make-hash-table :test #'equal)
  "Map from normalized store directory namestring to `merkle-store'.")

(defvar *store-registry-lock* (sb-thread:make-mutex :name "merkle-store-registry")
  "Lock guarding `*store-registry*'.")

;;;; Path and ref predicates

(defun trim-trailing-slash (path)
  "Return PATH without trailing slashes (preserving root \"/\")."
  (let ((trimmed (string-right-trim "/" path)))
    (if (zerop (length trimmed)) "/" trimmed)))

(defun join-path (base rel)
  "Join native namestring BASE and relative segment REL."
  (let ((b (trim-trailing-slash base)))
    (if (string= b "/")
        (concatenate 'string "/" rel)
        (concatenate 'string b "/" rel))))

(defun split-slash-segments (path)
  "Split PATH on `/' into a list of path segments."
  (let ((segments '()) (pos 0) (len (length path)))
    (loop
      (let ((slash (position #\/ path :start pos)))
        (if slash
            (progn
              (push (subseq path pos slash) segments)
              (setf pos (1+ slash)))
            (progn
              (push (subseq path pos len) segments)
              (return)))))
    (nreverse segments)))

(defun safe-relative-path-p (path)
  "Return true when PATH is a safe relative path (no traversal, absolute, NUL, or .git)."
  (and (stringp path)
       (plusp (length path))
       (not (char= (char path 0) #\/))
       (not (position #\Nul path))
       (let ((segs (split-slash-segments path)))
         (every (lambda (seg)
                  (and (plusp (length seg))
                       (string/= seg ".")
                       (string/= seg "..")
                       (string/= seg ".git")))
                segs))))

(defun safe-ref-name-p (ref)
  "Return true when REF is a safe Merkle ref name."
  (and (stringp ref)
       (plusp (length ref))
       (<= (length ref) 200)
       (not (char= (char ref 0) #\/))
       (not (char= (char ref (1- (length ref))) #\/))
       (every (lambda (ch)
                (or (alphanumericp ch)
                    (find ch "._/-")))
              ref)
       (every (lambda (seg)
                (and (plusp (length seg))
                     (string/= seg ".")
                     (string/= seg "..")))
              (split-slash-segments ref))))

(defun check-safe-relative-path (path)
  "Validate PATH or signal `merkle-path-error'."
  (unless (safe-relative-path-p path)
    (error 'merkle-path-error
           :path path
           :text (format nil "Unsafe relative path: ~S" path)))
  path)

(defun check-safe-ref-name (ref)
  "Validate REF or signal `merkle-path-error'."
  (unless (safe-ref-name-p ref)
    (error 'merkle-path-error
           :path ref
           :text (format nil "Unsafe ref name: ~S" ref)))
  ref)

(defun check-valid-oid (oid)
  "Validate OID or signal `merkle-object-error'."
  (unless (valid-oid-p oid)
    (error 'merkle-object-error
           :oid oid
           :text (format nil "Invalid Merkle OID: ~S" oid)))
  oid)

;;;; Store lifecycle and atomic I/O

(defun ensure-dir (path &optional (mode #o700))
  "Create directory PATH and parents if missing, applying MODE to leaf."
  (let ((clean (trim-trailing-slash path)))
    (ensure-directories-exist
     (sb-ext:parse-native-namestring (concatenate 'string clean "/")))
    (handler-case (sb-posix:chmod clean mode)
      (sb-posix:syscall-error () nil))
    clean))

(defun open-merkle-store (dir)
  "Open or create a `merkle-store' at DIR, reusing the cached instance if open."
  (check-type dir string)
  (let ((norm (trim-trailing-slash dir)))
    (ensure-dir norm #o700)
    (ensure-dir (join-path norm "objects") #o700)
    (ensure-dir (join-path norm "refs") #o700)
    (sb-thread:with-mutex (*store-registry-lock*)
      (or (gethash norm *store-registry*)
          (setf (gethash norm *store-registry*) (%make-merkle-store norm))))))

(defun clear-merkle-caches ()
  "Clear in-memory stat caches across all open Merkle stores."
  (sb-thread:with-mutex (*store-registry-lock*)
    (maphash (lambda (_k store)
               (declare (ignore _k))
               (sb-thread:with-mutex ((merkle-store-lock store))
                 (clrhash (merkle-store-stat-cache store))))
             *store-registry*)))

(pushnew #'clear-merkle-caches *cache-clearers*)

(defun write-octets-atomic (path octets &optional (mode #o600))
  "Atomically write OCTETS to PATH with MODE via temp file + rename."
  (let* ((slash (position #\/ path :from-end t))
         (parent (if slash (subseq path 0 slash) "."))
         (seq (sb-ext:atomic-incf (car (load-time-value (cons 0 nil)))))
         (tmp (format nil "~A/.tmp-~D-~D" parent (sb-posix:getpid) seq)))
    (ensure-dir parent #o700)
    (let ((committed nil))
      (unwind-protect
           (progn
             (with-open-file (out (sb-ext:parse-native-namestring tmp)
                                  :direction :output
                                  :if-exists :supersede
                                  :element-type 'octet)
               (write-sequence octets out))
             (handler-case (sb-posix:chmod tmp mode)
               (sb-posix:syscall-error () nil))
             (sb-posix:rename tmp path)
             (setf committed t))
        (unless committed
          (handler-case (sb-posix:unlink tmp)
            (sb-posix:syscall-error () nil)))))))

;;;; Low-level CAS object storage

(defun object-path (store oid)
  "Return the on-disk path for OID inside STORE."
  (check-valid-oid oid)
  (join-path (join-path (join-path (merkle-store-dir store) "objects")
                        (subseq oid 0 2))
             (subseq oid 2)))

(defun frame-object (tag payload)
  "Build the tagged wire bytes `TAG LEN\\0PAYLOAD' for CAS storage."
  (let* ((header (sb-ext:string-to-octets (format nil "~A ~D" tag (length payload))
                                          :external-format :utf-8))
         (hlen (length header))
         (plen (length payload))
         (buf (make-array (+ hlen 1 plen) :element-type 'octet)))
    (replace buf header :start1 0)
    (setf (aref buf hlen) 0)
    (replace buf payload :start1 (1+ hlen))
    buf))

(defun put-raw-object (store tag payload)
  "Store PAYLOAD under TAG in STORE and return its 64-char SHA-256 OID."
  (check-type payload octet-vector)
  (let* ((framed (frame-object tag payload))
         (oid (sha256-hex framed))
         (path (object-path store oid)))
    (unless (file-stamp path :follow nil)
      (write-octets-atomic path framed #o600))
    oid))

(defun read-all-octets (path)
  "Read entire regular file at PATH into an octet vector, or nil if absent."
  (let ((st (file-stamp path :follow nil)))
    (when (and st (eq (stamp-kind st) :regular))
      (read-file-octets path (max 1 (stamp-size st))))))

(defun get-raw-object (store oid expected-tag)
  "Load and verify CAS object OID from STORE expecting EXPECTED-TAG."
  (check-valid-oid oid)
  (let* ((path (object-path store oid))
         (raw (read-all-octets path)))
    (unless raw
      (error 'merkle-object-error
             :oid oid
             :text (format nil "Missing Merkle object: ~A" oid)))
    (let ((nul (position 0 raw)))
      (unless nul
        (error 'merkle-object-error
               :oid oid
               :text (format nil "Corrupt Merkle object header: ~A" oid)))
      (let* ((header (octets-text raw 0 nul))
             (space (position #\Space header))
             (tag (and space (subseq header 0 space)))
             (decl-len (and space (ignore-errors (parse-integer header :start (1+ space)))))
             (payload (subseq raw (1+ nul))))
        (unless (and tag (string= tag expected-tag)
                     (integerp decl-len) (= decl-len (length payload)))
          (error 'merkle-object-error
                 :oid oid
                 :text (format nil "Merkle object ~A failed tag/length check (expected ~A, got ~S)"
                               oid expected-tag tag)))
        payload))))

;;;; Canonical S-expression encoding for Tree & Commit objects

(defun encode-canonical-sexp (form)
  "Encode FORM as deterministic UTF-8 octets."
  (let* ((*package* (find-package :keyword))
         (*print-case* :downcase)
         (*print-pretty* nil)
         (*print-circle* nil)
         (*print-readably* nil)
         (text (prin1-to-string form)))
    (sb-ext:string-to-octets text :external-format :utf-8)))

(defun decode-canonical-sexp (octets oid)
  "Safely decode canonical UTF-8 S-expression OCTETS with `*read-eval*' nil."
  (handler-case
      (let ((*read-eval* nil)
            (*package* (find-package :keyword)))
        (read-from-string (octets-text octets 0 (length octets))))
    (error (c)
      (error 'merkle-object-error
             :oid oid
             :text (format nil "Corrupt Merkle object ~A: ~A" oid c)))))

;;;; Blobs, Trees, Commits, and Refs

(defun put-blob (store octets)
  "Store raw OCTETS as a blob in STORE and return its OID."
  (put-raw-object store "blob" octets))

(defun get-blob (store oid)
  "Return the raw octet vector for blob OID in STORE."
  (get-raw-object store oid "blob"))

(defun put-tree (store entries)
  "Store canonical sorted list of `tree-entry' ENTRIES in STORE and return tree OID."
  (let* ((sorted (sort (copy-list entries) #'string< :key #'tree-entry-name))
         (sexp (mapcar (lambda (e)
                         (list (tree-entry-name e)
                               (tree-entry-kind e)
                               (tree-entry-mode e)
                               (tree-entry-oid e)))
                       sorted)))
    (put-raw-object store "tree" (encode-canonical-sexp sexp))))

(defun get-tree (store oid)
  "Return the list of `tree-entry' structs for tree OID in STORE."
  (let ((form (decode-canonical-sexp (get-raw-object store oid "tree") oid)))
    (unless (listp form)
      (error 'merkle-object-error :oid oid :text (format nil "Malformed tree ~A" oid)))
    (mapcar (lambda (row)
              (destructuring-bind (name kind mode entry-oid) row
                (make-tree-entry name kind mode entry-oid)))
            form)))

(defun put-ref (store ref commit-oid)
  "Pin REF in STORE to COMMIT-OID atomically."
  (check-safe-ref-name ref)
  (check-valid-oid commit-oid)
  (let ((path (join-path (join-path (merkle-store-dir store) "refs") ref)))
    (write-octets-atomic
     path
     (sb-ext:string-to-octets (concatenate 'string commit-oid (string #\Newline))
                              :external-format :utf-8)
     #o600)
    commit-oid))

(defun get-ref (store ref)
  "Return the commit OID pinned by REF in STORE, or nil if absent."
  (check-safe-ref-name ref)
  (let* ((path (join-path (join-path (merkle-store-dir store) "refs") ref))
         (raw (read-all-octets path)))
    (when raw
      (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return)
                                  (octets-text raw 0 (length raw)))))
        (when (valid-oid-p trimmed) trimmed)))))

(defun release-ref (store ref)
  "Unpin REF from STORE.  Return true if it existed and was removed."
  (check-safe-ref-name ref)
  (let ((path (join-path (join-path (merkle-store-dir store) "refs") ref)))
    (handler-case (progn (sb-posix:unlink path) t)
      (sb-posix:syscall-error () nil))))

(defun list-refs (store)
  "Return an alist of `(REF-NAME . COMMIT-OID)' for all live refs in STORE."
  (let ((refs-root (join-path (merkle-store-dir store) "refs"))
        (acc '()))
    (labels ((walk (dir prefix)
               (multiple-value-bind (names _u ok) (directory-names dir)
                 (declare (ignore _u))
                 (when ok
                   (dolist (name (sort names #'string<))
                     (unless (char= (char name 0) #\.)
                       (let* ((full (join-path dir name))
                              (rel (if prefix (concatenate 'string prefix "/" name) name))
                              (st (file-stamp full :follow nil)))
                         (when st
                           (case (stamp-kind st)
                             (:directory (walk full rel))
                             (:regular
                              (let ((oid (get-ref store rel)))
                                (when oid (push (cons rel oid) acc)))))))))))))
      (walk refs-root nil))
    (nreverse acc)))

(defun create-commit (store tree-oid &key parents git-head message ref timestamp)
  "Create an immutable Commit DAG node in STORE and optionally pin REF."
  (check-valid-oid tree-oid)
  (dolist (p parents) (check-valid-oid p))
  (let* ((ts (or timestamp (- (get-universal-time) 2208988800)))
         (msg (or message ""))
         (form (list :parents (copy-list parents)
                     :tree tree-oid
                     :git-head git-head
                     :timestamp ts
                     :message msg))
         (oid (put-raw-object store "commit" (encode-canonical-sexp form))))
    (when ref
      (put-ref store ref oid))
    (make-merkle-commit oid (copy-list parents) tree-oid git-head ts msg)))

(defun get-commit (store oid)
  "Load `merkle-commit' OID from STORE."
  (let ((form (decode-canonical-sexp (get-raw-object store oid "commit") oid)))
    (unless (and (listp form) (valid-oid-p (getf form :tree)))
      (error 'merkle-object-error :oid oid :text (format nil "Malformed commit ~A" oid)))
    (make-merkle-commit oid
                        (getf form :parents)
                        (getf form :tree)
                        (getf form :git-head)
                        (or (getf form :timestamp) 0)
                        (or (getf form :message) ""))))

;;;; Pure-Lisp `.git/HEAD' provenance anchor (zero git subprocess)

(defun read-trimmed-text (path)
  "Read small UTF-8 file PATH and trim surrounding whitespace, or nil."
  (let ((raw (read-all-octets path)))
    (when (and raw (<= (length raw) 65536))
      (string-trim '(#\Space #\Tab #\Newline #\Return)
                   (octets-text raw 0 (length raw))))))

(defun resolve-git-dir (root)
  "Return the `.git' directory namestring for ROOT, or nil if not a Git repo."
  (let* ((dot-git (join-path root ".git"))
         (st (file-stamp dot-git :follow nil)))
    (when st
      (case (stamp-kind st)
        (:directory dot-git)
        (:regular
         (let ((line (read-trimmed-text dot-git)))
           (when (and line (>= (length line) 8)
                      (string= line "gitdir: " :end1 8))
             (let ((target (subseq line 8)))
               (if (and (plusp (length target)) (char= (char target 0) #\/))
                   (trim-trailing-slash target)
                   (trim-trailing-slash (join-path root target)))))))))))

(defun lookup-packed-ref (git-dir ref-path)
  "Scan `<GIT-DIR>/packed-refs' for REF-PATH and return its hex OID, or nil."
  (let ((raw (read-all-octets (join-path git-dir "packed-refs"))))
    (when raw
      (dolist (line (octet-lines raw))
        (when (and (plusp (length line))
                   (char/= (char line 0) #\#)
                   (char/= (char line 0) #\^))
          (let ((sp (position #\Space line)))
            (when (and sp (string= (subseq line (1+ sp)) ref-path))
              (return (subseq line 0 sp)))))))))

(defun read-git-head (root)
  "Return the Git HEAD commit hash for ROOT using pure Lisp I/O, or nil."
  (let ((git-dir (resolve-git-dir (trim-trailing-slash root))))
    (when git-dir
      (let ((head (read-trimmed-text (join-path git-dir "HEAD"))))
        (when head
          (if (and (>= (length head) 5) (string= head "ref: " :end1 5))
              (let ((ref-path (subseq head 5)))
                (or (read-trimmed-text (join-path git-dir ref-path))
                    (lookup-packed-ref git-dir ref-path)))
              head))))))

;;;; Incremental nanosecond-stat-cached directory snapshot

(defun file-executable-p (path)
  "Return true when PATH has the owner-execute bit set."
  (handler-case (plusp (logand #o100 (sb-posix:stat-mode (sb-posix:lstat path))))
    (sb-posix:syscall-error () nil)))

(defun snapshot-regular-file (store full-path st max-size stats)
  "Snapshot one regular file at FULL-PATH using STORE's nanosecond stat cache.
Return (VALUES MODE BLOB-OID) or NIL when skipped."
  (cond
    ((> (stamp-size st) max-size)
     (incf (getf stats :skipped))
     nil)
    (t
     (let ((cached (sb-thread:with-mutex ((merkle-store-lock store))
                     (gethash full-path (merkle-store-stat-cache store)))))
       (if (and cached (stamp= (car cached) st))
           (progn
             (incf (getf stats :files))
             (incf (getf stats :cached))
             (values (cadr cached) (cddr cached)))
           (multiple-value-bind (octets read-st truncated)
               (read-file-octets full-path max-size)
             (if (or (null octets) truncated)
                 (progn
                   (incf (getf stats :skipped))
                   nil)
                 (let ((mode (if (file-executable-p full-path) #o100755 #o100644))
                       (oid (put-blob store octets)))
                   (sb-thread:with-mutex ((merkle-store-lock store))
                     (setf (gethash full-path (merkle-store-stat-cache store))
                           (cons (or read-st st) (cons mode oid))))
                   (incf (getf stats :files))
                   (incf (getf stats :hashed))
                   (values mode oid)))))))))

(defun snapshot-directory (store root &key ignore (max-file-size *default-max-file-size*))
  "Snapshot directory ROOT into STORE's Merkle CAS.
Return (VALUES TREE-OID STATS-PLIST).  Symlinks, ignored directories, and files
exceeding MAX-FILE-SIZE are skipped safely."
  (let* ((norm-root (trim-trailing-slash root))
         (ignored (append *default-ignored-directories* ignore))
         (stats (list :files 0 :cached 0 :hashed 0 :skipped 0)))
    (unless (let ((st (file-stamp norm-root :follow t)))
              (and st (eq (stamp-kind st) :directory)))
      (error 'merkle-path-error
             :path norm-root
             :text (format nil "Snapshot root is not a directory: ~A" norm-root)))
    (labels ((walk-dir (dir)
               (checkpoint)
               (multiple-value-bind (names _u ok) (directory-names dir)
                 (declare (ignore _u))
                 (let ((entries '()))
                   (when ok
                     (dolist (name (sort names #'string<))
                       (unless (member name ignored :test #'string=)
                         (let* ((full (join-path dir name))
                                (st (file-stamp full :follow nil)))
                           (when st
                             (case (stamp-kind st)
                               (:directory
                                (let ((sub-oid (walk-dir full)))
                                  (push (make-tree-entry name :tree #o040000 sub-oid) entries)))
                               (:regular
                                (multiple-value-bind (mode blob-oid)
                                    (snapshot-regular-file store full st max-file-size stats)
                                  (when blob-oid
                                    (push (make-tree-entry name :blob mode blob-oid) entries))))
                               (t
                                (incf (getf stats :skipped)))))))))
                   (put-tree store entries)))))
      (values (walk-dir norm-root) stats))))

(defun snapshot-commit (store root &key parents message ref ignore
                                        (max-file-size *default-max-file-size*)
                                        require-zero-skips)
  "Snapshot ROOT and create a Commit DAG node anchored on current `.git/HEAD'.
When REQUIRE-ZERO-SKIPS is non-nil, refuse to create or publish REF if any file was skipped.
Return a plist `(:commit OID :tree TREE-OID :git-head HEAD :git-head-changed BOOL :stats STATS)'."
  (let* ((git-head (read-git-head root))
         (parent-head (when parents
                        (merkle-commit-git-head (get-commit store (first parents)))))
         (head-changed (and parent-head git-head (string/= parent-head git-head))))
    (multiple-value-bind (tree-oid stats)
        (snapshot-directory store root :ignore ignore :max-file-size max-file-size)
      (when (and require-zero-skips (plusp (getf stats :skipped 0)))
        (error "Merkle snapshot skipped ~D file(s); refusing to publish ref ~S"
               (getf stats :skipped 0) ref))
      (let ((commit (create-commit store tree-oid
                                   :parents parents
                                   :git-head git-head
                                   :message message
                                   :ref ref)))
        (list :commit (merkle-commit-oid commit)
              :tree tree-oid
              :git-head git-head
              :git-head-changed (and head-changed t)
              :stats stats)))))

;;;; Materialization & tree flattening

(defun materialize-tree (store tree-oid target-dir)
  "Materialize Merkle TREE-OID from STORE into isolated `0700' directory TARGET-DIR.
Return the number of files written."
  (check-valid-oid tree-oid)
  (let ((root (ensure-dir target-dir #o700))
        (count 0))
    (labels ((write-tree (oid dir rel-prefix)
               (checkpoint)
               (dolist (entry (get-tree store oid))
                 (let* ((name (tree-entry-name entry))
                        (rel (if rel-prefix
                                 (concatenate 'string rel-prefix "/" name)
                                 name)))
                   (check-safe-relative-path rel)
                   (let ((dest (join-path dir name)))
                     (ecase (tree-entry-kind entry)
                       (:tree
                        (ensure-dir dest #o700)
                        (write-tree (tree-entry-oid entry) dest rel))
                       (:blob
                        (let ((octets (get-blob store (tree-entry-oid entry)))
                              (mode (if (= (tree-entry-mode entry) #o100755) #o755 #o644)))
                          (write-octets-atomic dest octets mode)
                          (incf count)))))))))
      (write-tree tree-oid root nil))
    count))

(defun flatten-tree (store tree-oid)
  "Flatten TREE-OID into a hash-table mapping relative path -> (MODE . BLOB-OID)."
  (let ((table (make-hash-table :test #'equal)))
    (when tree-oid
      (labels ((walk (oid prefix)
                 (dolist (entry (get-tree store oid))
                   (let ((rel (if prefix
                                  (concatenate 'string prefix "/" (tree-entry-name entry))
                                  (tree-entry-name entry))))
                     (ecase (tree-entry-kind entry)
                       (:tree (walk (tree-entry-oid entry) rel))
                       (:blob (setf (gethash rel table)
                                    (cons (tree-entry-mode entry) (tree-entry-oid entry)))))))))
        (walk tree-oid nil)))
    table))

(defun build-tree-from-flat-map (store flat-map)
  "Build canonical nested Merkle trees in STORE from FLAT-MAP (rel-path -> (MODE . BLOB-OID))."
  (let ((root-node (make-hash-table :test #'equal)))
    (maphash (lambda (rel val)
               (check-safe-relative-path rel)
               (let ((segs (split-slash-segments rel))
                     (node root-node))
                 (loop for (seg . rest) on segs do
                   (if rest
                       (setf node (or (gethash seg node)
                                      (setf (gethash seg node) (make-hash-table :test #'equal))))
                       (setf (gethash seg node) val)))))
             flat-map)
    (labels ((emit-node (node)
               (let ((entries '()))
                 (maphash (lambda (name val)
                            (if (hash-table-p val)
                                (push (make-tree-entry name :tree #o040000 (emit-node val)) entries)
                                (push (make-tree-entry name :blob (car val) (cdr val)) entries)))
                          node)
                 (put-tree store entries))))
      (emit-node root-node))))

;;;; O(1)-subtree-skipping Merkle diff

(defun diff-trees (store old-tree-oid new-tree-oid &key (unified t))
  "Diff OLD-TREE-OID against NEW-TREE-OID, skipping identical subtree OIDs in O(1).
Return a list of plists `(:path P :status :added|:deleted|:modified :old-oid O :new-oid N :diff D)'."
  (let ((changes '()))
    (labels ((emit-change (path status old-oid new-oid)
               (let ((diff-text
                       (when unified
                         (unified-diff path
                                       (when old-oid (get-blob store old-oid))
                                       (when new-oid (get-blob store new-oid))))))
                 (push (list :path path :status status
                             :old-oid old-oid :new-oid new-oid
                             :diff diff-text)
                       changes)))
             (emit-subtree (oid prefix status)
               (dolist (e (get-tree store oid))
                 (let ((rel (if prefix
                                (concatenate 'string prefix "/" (tree-entry-name e))
                                (tree-entry-name e))))
                   (ecase (tree-entry-kind e)
                     (:tree (emit-subtree (tree-entry-oid e) rel status))
                     (:blob (if (eq status :added)
                                (emit-change rel :added nil (tree-entry-oid e))
                                (emit-change rel :deleted (tree-entry-oid e) nil)))))))
             (walk-pair (old-oid new-oid prefix)
               (checkpoint)
               (when (and old-oid new-oid (string= old-oid new-oid))
                 (return-from walk-pair nil))
               (cond
                 ((null old-oid) (emit-subtree new-oid prefix :added))
                 ((null new-oid) (emit-subtree old-oid prefix :deleted))
                 (t
                  (let ((old-map (make-hash-table :test #'equal))
                        (new-map (make-hash-table :test #'equal))
                        (names '()))
                    (dolist (e (get-tree store old-oid))
                      (setf (gethash (tree-entry-name e) old-map) e)
                      (push (tree-entry-name e) names))
                    (dolist (e (get-tree store new-oid))
                      (setf (gethash (tree-entry-name e) new-map) e)
                      (unless (gethash (tree-entry-name e) old-map)
                        (push (tree-entry-name e) names)))
                    (dolist (name (sort names #'string<))
                      (let* ((oe (gethash name old-map))
                             (ne (gethash name new-map))
                             (rel (if prefix (concatenate 'string prefix "/" name) name)))
                        (cond
                          ((and oe ne
                                (eq (tree-entry-kind oe) (tree-entry-kind ne))
                                (string= (tree-entry-oid oe) (tree-entry-oid ne))))
                          ((and oe ne (eq (tree-entry-kind oe) :tree) (eq (tree-entry-kind ne) :tree))
                           (walk-pair (tree-entry-oid oe) (tree-entry-oid ne) rel))
                          ((and oe ne (eq (tree-entry-kind oe) :blob) (eq (tree-entry-kind ne) :blob))
                           (emit-change rel :modified (tree-entry-oid oe) (tree-entry-oid ne)))
                          (t
                           (when oe
                             (if (eq (tree-entry-kind oe) :tree)
                                 (emit-subtree (tree-entry-oid oe) rel :deleted)
                                 (emit-change rel :deleted (tree-entry-oid oe) nil)))
                           (when ne
                             (if (eq (tree-entry-kind ne) :tree)
                                 (emit-subtree (tree-entry-oid ne) rel :added)
                                 (emit-change rel :added nil (tree-entry-oid ne)))))))))))))
      (walk-pair old-tree-oid new-tree-oid nil))
    (nreverse changes)))

;;;; Commit DAG LCA & ASCII Graph

(defun collect-ancestors (store start-oid)
  "Return hash-table mapping reachable commit OID -> minimum BFS distance from START-OID."
  (let ((dist (make-hash-table :test #'equal))
        (queue (list (cons start-oid 0))))
    (setf (gethash start-oid dist) 0)
    (loop while queue do
      (let* ((item (pop queue))
             (oid (car item))
             (d (cdr item))
             (commit (get-commit store oid)))
        (dolist (parent (merkle-commit-parents commit))
          (unless (gethash parent dist)
            (setf (gethash parent dist) (1+ d))
            (setf queue (nconc queue (list (cons parent (1+ d)))))))))
    dist))

(defun find-lca (store commit-a commit-b)
  "Return the nearest common ancestor commit OID of COMMIT-A and COMMIT-B, or nil."
  (check-valid-oid commit-a)
  (check-valid-oid commit-b)
  (if (string= commit-a commit-b)
      commit-a
      (let ((anc-a (collect-ancestors store commit-a))
            (anc-b (collect-ancestors store commit-b))
            (best-oid nil)
            (best-score most-positive-fixnum))
        (maphash (lambda (oid da)
                   (let ((db (gethash oid anc-b)))
                     (when db
                       (let ((score (+ da db)))
                         (when (< score best-score)
                           (setf best-score score best-oid oid))))))
                 anc-a)
        best-oid)))

(defun dag-graph (store &key refs)
  "Render an ASCII Commit DAG for REFS (or all refs in STORE).
Return plist `(:graph STRING :commits LIST :refs ALIST)'."
  (let* ((ref-alist (if refs
                        (loop for r in refs
                              for oid = (get-ref store r)
                              when oid collect (cons r oid))
                        (list-refs store)))
         (ref-by-oid (make-hash-table :test #'equal))
         (visited (make-hash-table :test #'equal))
         (commits '()))
    (dolist (pair ref-alist)
      (push (car pair) (gethash (cdr pair) ref-by-oid)))
    (labels ((visit (oid)
               (unless (gethash oid visited)
                 (setf (gethash oid visited) t)
                 (let ((c (get-commit store oid)))
                   (push c commits)
                   (dolist (p (merkle-commit-parents c))
                     (visit p))))))
      (dolist (pair ref-alist)
        (visit (cdr pair))))
    (setf commits (sort commits #'> :key #'merkle-commit-timestamp))
    (let ((graph
            (with-output-to-string (out)
              (dolist (c commits)
                (let* ((oid (merkle-commit-oid c))
                       (short (subseq oid 0 8))
                       (labels (gethash oid ref-by-oid))
                       (parents (merkle-commit-parents c))
                       (marker (if (> (length parents) 1) "*M" "* ")))
                  (format out "~A ~A~@[ (~{~A~^, ~})~]~@[ [<- ~{~A~^, ~}]~] ~A~%"
                          marker short labels
                          (when parents (mapcar (lambda (p) (subseq p 0 8)) parents))
                          (merkle-commit-message c)))))))
      (list :graph graph
            :refs (mapcar (lambda (p) (list (car p) (cdr p))) ref-alist)
            :commits (mapcar (lambda (c)
                               (list :oid (merkle-commit-oid c)
                                     :parents (merkle-commit-parents c)
                                     :tree (merkle-commit-tree-oid c)
                                     :git-head (merkle-commit-git-head c)
                                     :timestamp (merkle-commit-timestamp c)
                                     :message (merkle-commit-message c)))
                             commits)))))

;;;; 3-Way Tree Merge with TOCTOU verification & rollback

(defun merge-flat-maps (store base-map ours-map theirs-map)
  "Perform 3-way merge of BASE-MAP, OURS-MAP, THEIRS-MAP.
Return (VALUES MERGED-MAP CONFLICTS CHANGED-PATHS)."
  (let ((keys (make-hash-table :test #'equal))
        (merged (make-hash-table :test #'equal))
        (conflicts '())
        (changed '()))
    (dolist (tbl (list base-map ours-map theirs-map))
      (maphash (lambda (k _v) (declare (ignore _v)) (setf (gethash k keys) t)) tbl))
    (let ((all-paths (sort (loop for k being the hash-keys of keys collect k) #'string<)))
      (dolist (path all-paths)
        (let ((b (gethash path base-map))
              (o (gethash path ours-map))
              (th (gethash path theirs-map)))
          (cond
            ((equal o th)
             (when o (setf (gethash path merged) o)))
            ((equal o b)
             (push path changed)
             (when th (setf (gethash path merged) th)))
            ((equal th b)
             (when o (setf (gethash path merged) o)))
            ((and o th)
             (multiple-value-bind (merged-octets conflict-p)
                 (merge3-octets (when b (get-blob store (cdr b)))
                                (get-blob store (cdr o))
                                (get-blob store (cdr th)))
               (let ((oid (put-blob store merged-octets)))
                 (setf (gethash path merged) (cons (car o) oid))
                 (push path changed)
                 (when conflict-p (push path conflicts)))))
            (t
             ;; Modify/delete conflict: preserve surviving side and flag conflict.
             (let ((survivor (or o th)))
               (when survivor (setf (gethash path merged) survivor))
               (push path changed)
               (push path conflicts)))))))
    (values merged (nreverse conflicts) (nreverse changed))))

(defun verify-target-toctou (target-dir ours-map changed-paths)
  "Verify every file in CHANGED-PATHS under TARGET-DIR still matches OURS-MAP.
Signal `merkle-toctou-error' if any target file was modified concurrently."
  (dolist (rel changed-paths)
    (check-safe-relative-path rel)
    (let* ((full (join-path target-dir rel))
           (expected (gethash rel ours-map))
           (st (file-stamp full :follow nil)))
      (cond
        ((null expected)
         (when st
           (error 'merkle-toctou-error
                  :path rel
                  :text (format nil "Target file created concurrently: ~A" rel))))
        ((or (null st) (not (eq (stamp-kind st) :regular)))
         (error 'merkle-toctou-error
                :path rel
                :text (format nil "Target file removed or replaced concurrently: ~A" rel)))
        (t
         (let* ((live-octets (read-all-octets full))
                (live-oid (and live-octets (sha256-tagged "blob" live-octets))))
           (unless (and live-oid (string= live-oid (cdr expected)))
             (error 'merkle-toctou-error
                    :path rel
                    :text (format nil "Target file modified concurrently: ~A" rel)))))))))

(defun apply-delta-with-rollback (store target-dir merged-map changed-paths)
  "Apply CHANGED-PATHS from MERGED-MAP to TARGET-DIR with rollback on error."
  (let ((backups '())
        (committed nil))
    (unwind-protect
         (progn
           (dolist (rel changed-paths)
             (let* ((full (join-path target-dir rel))
                    (existing (read-all-octets full))
                    (ex-mode (when existing
                               (if (file-executable-p full) #o755 #o644)))
                    (entry (gethash rel merged-map)))
               (push (list full existing ex-mode) backups)
               (if entry
                   (let ((octets (get-blob store (cdr entry)))
                         (mode (if (= (car entry) #o100755) #o755 #o644)))
                     (write-octets-atomic full octets mode))
                   (handler-case (sb-posix:unlink full)
                     (sb-posix:syscall-error () nil)))))
           (setf committed t))
      (unless committed
        (dolist (b backups)
          (destructuring-bind (full existing ex-mode) b
            (handler-case
                (if existing
                    (write-octets-atomic full existing (or ex-mode #o644))
                    (sb-posix:unlink full))
              (error () nil))))))))

(defun merge-commits (store target-commit source-commit
                      &key target-dir write-conflicts message ref)
  "Merge SOURCE-COMMIT into TARGET-COMMIT in STORE using full Commit DAG LCA.
When TARGET-DIR is given, TOCTOU-verifies live files and applies delta atomically.
Return a plist with `:status' (`:merged' or `:conflict'), `:lca', `:commit',
`:conflicts', and `:changed'."
  (let* ((tc (get-commit store target-commit))
         (sc (get-commit store source-commit))
         (lca (find-lca store target-commit source-commit))
         (base-tree (when lca (merkle-commit-tree-oid (get-commit store lca))))
         (base-map (flatten-tree store base-tree))
         (ours-map (flatten-tree store (merkle-commit-tree-oid tc)))
         (theirs-map (flatten-tree store (merkle-commit-tree-oid sc))))
    (multiple-value-bind (merged-map conflicts changed)
        (merge-flat-maps store base-map ours-map theirs-map)
      (when (and target-dir (or (null conflicts) write-conflicts))
        (verify-target-toctou target-dir ours-map changed)
        (apply-delta-with-rollback store target-dir merged-map changed))
      (if conflicts
          (list :status :conflict
                :lca lca
                :conflicts conflicts
                :changed changed)
          (let* ((merged-tree (build-tree-from-flat-map store merged-map))
                 (commit (create-commit
                          store merged-tree
                          :parents (list target-commit source-commit)
                          :git-head (or (when target-dir (read-git-head target-dir))
                                        (merkle-commit-git-head tc))
                          :message (or message
                                       (format nil "Merge ~A into ~A"
                                               (subseq source-commit 0 8)
                                               (subseq target-commit 0 8)))
                          :ref ref)))
            (list :status :merged
                  :lca lca
                  :commit (merkle-commit-oid commit)
                  :tree merged-tree
                  :conflicts nil
                  :changed changed))))))

(defun finalize-merge (store target-dir target-commit source-commit
                       &key message ref ignore (max-file-size *default-max-file-size*))
  "Snapshot resolved TARGET-DIR and create a 2-parent merge commit in STORE."
  (check-valid-oid target-commit)
  (check-valid-oid source-commit)
  (multiple-value-bind (tree-oid stats)
      (snapshot-directory store target-dir :ignore ignore :max-file-size max-file-size)
    (let ((commit (create-commit
                   store tree-oid
                   :parents (list target-commit source-commit)
                   :git-head (read-git-head target-dir)
                   :message (or message
                                (format nil "Finalize merge ~A into ~A"
                                        (subseq source-commit 0 8)
                                        (subseq target-commit 0 8)))
                   :ref ref)))
      (list :status :merged
            :commit (merkle-commit-oid commit)
            :tree tree-oid
            :stats stats))))

;;;; Mark-and-sweep reachability GC

(defun mark-tree-reachable (store tree-oid live)
  "Mark TREE-OID and all descendant trees and blobs in hash-table LIVE."
  (unless (gethash tree-oid live)
    (setf (gethash tree-oid live) t)
    (dolist (entry (get-tree store tree-oid))
      (ecase (tree-entry-kind entry)
        (:tree (mark-tree-reachable store (tree-entry-oid entry) live))
        (:blob (setf (gethash (tree-entry-oid entry) live) t))))))

(defun mark-commit-reachable (store commit-oid live)
  "Mark COMMIT-OID, its ancestor commits, and their trees/blobs in LIVE."
  (unless (gethash commit-oid live)
    (setf (gethash commit-oid live) t)
    (let ((commit (get-commit store commit-oid)))
      (mark-tree-reachable store (merkle-commit-tree-oid commit) live)
      (dolist (parent (merkle-commit-parents commit))
        (mark-commit-reachable store parent live)))))

(defun gc-store (store)
  "Mark-and-sweep garbage collect unreachable objects from STORE.
Return plist `(:live N :deleted M :bytes-freed B)'."
  (let ((live (make-hash-table :test #'equal))
        (objects-dir (join-path (merkle-store-dir store) "objects"))
        (deleted 0)
        (bytes-freed 0))
    (dolist (pair (list-refs store))
      (mark-commit-reachable store (cdr pair) live))
    (multiple-value-bind (buckets _u ok) (directory-names objects-dir)
      (declare (ignore _u))
      (when ok
        (dolist (bucket buckets)
          (when (= (length bucket) 2)
            (let ((bdir (join-path objects-dir bucket)))
              (multiple-value-bind (files _u2 ok2) (directory-names bdir)
                (declare (ignore _u2))
                (when ok2
                  (dolist (fname files)
                    (let ((oid (concatenate 'string bucket fname)))
                      (when (and (valid-oid-p oid) (not (gethash oid live)))
                        (let* ((full (join-path bdir fname))
                               (st (file-stamp full :follow nil)))
                          (handler-case
                              (progn
                                (sb-posix:unlink full)
                                (incf deleted)
                                (when st (incf bytes-freed (stamp-size st))))
                            (sb-posix:syscall-error () nil)))))))))))))
    (list :live (hash-table-count live)
          :deleted deleted
          :bytes-freed bytes-freed)))
