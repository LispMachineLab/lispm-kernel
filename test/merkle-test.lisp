;;;; merkle-test.lisp --- Tests for the pure SBCL Merkle tree, DAG, merge & GC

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

(in-package #:lispm-kernel/test)

(deftest merkle-sha256-nist-vectors ()
  ;; FIPS 180-4 test vectors: "", "abc", and 2-block message.
  (is (string= "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
               (lispm-kernel/merkle:sha256-hex (octets ""))))
  (is (string= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
               (lispm-kernel/merkle:sha256-hex (octets "abc"))))
  (is (string= "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
               (lispm-kernel/merkle:sha256-hex
                (octets "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"))))
  (is (lispm-kernel/merkle:valid-oid-p
       (lispm-kernel/merkle:sha256-tagged "blob" (octets "hello"))))
  (is (not (string= (lispm-kernel/merkle:sha256-tagged "blob" (octets "same"))
                    (lispm-kernel/merkle:sha256-tagged "tree" (octets "same"))))))

(deftest merkle-safe-relative-path-guards ()
  (is (lispm-kernel/merkle:safe-relative-path-p "src/main.lisp"))
  (is (lispm-kernel/merkle:safe-relative-path-p "a/b/c.txt"))
  (is (not (lispm-kernel/merkle:safe-relative-path-p "")))
  (is (not (lispm-kernel/merkle:safe-relative-path-p "/etc/passwd")))
  (is (not (lispm-kernel/merkle:safe-relative-path-p "../escape.txt")))
  (is (not (lispm-kernel/merkle:safe-relative-path-p "a/../b")))
  (is (not (lispm-kernel/merkle:safe-relative-path-p ".git/HEAD")))
  (is (not (lispm-kernel/merkle:safe-relative-path-p "sub/.git/config"))))

(deftest merkle-snapshot-dedup-stat-cache-and-security ()
  (with-directory (dir)
    (let* ((store (lispm-kernel/merkle:open-merkle-store (path dir "store")))
           (proj (make-directory (path dir "proj"))))
      (write-file (path proj "a.txt") "hello")
      (write-file (path proj "sub/b.txt") "world")
      ;; Ignored directory & symlink & oversized file must be skipped safely.
      (write-file (path proj "node_modules/x.js") "ignored")
      (sb-posix:symlink (path proj "a.txt") (path proj "link.txt"))
      (write-octets (path proj "big.bin") (make-array 2048 :element-type '(unsigned-byte 8)
                                                           :initial-element 65))
      (multiple-value-bind (tree1 stats1)
          (lispm-kernel/merkle:snapshot-directory store proj :max-file-size 1024)
        (is (lispm-kernel/merkle:valid-oid-p tree1))
        (is (= 2 (getf stats1 :files)))
        (is (= 2 (getf stats1 :hashed)))
        (is (= 0 (getf stats1 :cached)))
        (is (= 2 (getf stats1 :skipped)))
        ;; Second snapshot without changes hits nanosecond stat cache 100%.
        (multiple-value-bind (tree2 stats2)
            (lispm-kernel/merkle:snapshot-directory store proj :max-file-size 1024)
          (is (string= tree1 tree2))
          (is (= 2 (getf stats2 :cached)))
          (is (= 0 (getf stats2 :hashed))))
        ;; Editing a.txt leaves sub/ tree OID completely identical!
        (let ((sub-oid-1 (lispm-kernel/merkle:tree-entry-oid
                          (find "sub" (lispm-kernel/merkle:get-tree store tree1)
                                :key #'lispm-kernel/merkle:tree-entry-name :test #'string=))))
          (write-file (path proj "a.txt") "hello-v2")
          (multiple-value-bind (tree3 stats3)
              (lispm-kernel/merkle:snapshot-directory store proj :max-file-size 1024)
            (let ((sub-oid-3 (lispm-kernel/merkle:tree-entry-oid
                              (find "sub" (lispm-kernel/merkle:get-tree store tree3)
                                    :key #'lispm-kernel/merkle:tree-entry-name :test #'string=))))
              (is (not (string= tree1 tree3)))
              (is (string= sub-oid-1 sub-oid-3))
              (is (= 1 (getf stats3 :cached)))
              (is (= 1 (getf stats3 :hashed))))))))))

(deftest merkle-ephemeral-short-chain-git-head-anchor ()
  (with-directory (dir)
    (let* ((store (lispm-kernel/merkle:open-merkle-store (path dir "store")))
           (proj (make-directory (path dir "proj"))))
      (write-file (path proj ".git/HEAD") "ref: refs/heads/main")
      (write-file (path proj ".git/refs/heads/main")
                  "1111111111111111111111111111111111111111")
      (write-file (path proj "app.lisp") "(defun hi () 1)")
      (let ((c1 (lispm-kernel/merkle:snapshot-commit store proj :message "turn 1" :ref "main")))
        (is (string= "1111111111111111111111111111111111111111" (getf c1 :git-head)))
        (is (not (getf c1 :git-head-changed)))
        ;; User makes a real git commit -> HEAD changes -> kernel flags :git-head-changed.
        (write-file (path proj ".git/refs/heads/main")
                    "2222222222222222222222222222222222222222")
        (let ((c2 (lispm-kernel/merkle:snapshot-commit
                   store proj :parents (list (getf c1 :commit)) :message "turn 2")))
          (is (string= "2222222222222222222222222222222222222222" (getf c2 :git-head)))
          (is (getf c2 :git-head-changed)))))))

(deftest merkle-materialize-and-subtree-diff ()
  (with-directory (dir)
    (let* ((store (lispm-kernel/merkle:open-merkle-store (path dir "store")))
           (proj (make-directory (path dir "proj")))
           (fork-dir (path dir "fork-ws")))
      (write-file (path proj "keep.txt") "line1" "line2")
      (write-file (path proj "sub/change.txt") "old")
      (let* ((c1 (lispm-kernel/merkle:snapshot-commit store proj :message "base"))
             (count (lispm-kernel/merkle:materialize-tree store (getf c1 :tree) fork-dir)))
        (is (= 2 count))
        ;; Modify materialized fork workspace independently.
        (write-file (path fork-dir "sub/change.txt") "new")
        (write-file (path fork-dir "added.txt") "fresh")
        (let* ((c2 (lispm-kernel/merkle:snapshot-commit
                    store fork-dir :parents (list (getf c1 :commit)) :message "fork edit"))
               (diffs (lispm-kernel/merkle:diff-trees store (getf c1 :tree) (getf c2 :tree))))
          (is (= 2 (length diffs)))
          (is (equal '("added.txt" "sub/change.txt")
                     (mapcar (lambda (d) (getf d :path)) diffs)))
          (is (search "+new" (getf (second diffs) :diff))))))))

(deftest merkle-dag-lca-parallel-nested-merge-and-toctou ()
  (with-directory (dir)
    (let* ((store (lispm-kernel/merkle:open-merkle-store (path dir "store")))
           (main-dir (make-directory (path dir "main")))
           (a-dir (path dir "branch-a"))
           (b-dir (path dir "branch-b")))
      (write-file (path main-dir "shared.txt") "line1" "line2" "line3" "line4" "line5")
      (let* ((c0 (lispm-kernel/merkle:snapshot-commit store main-dir :message "root" :ref "main"))
             (root-oid (getf c0 :commit)))
        ;; Fork A from root, edit top of shared.txt + add a.txt
        (lispm-kernel/merkle:materialize-tree store (getf c0 :tree) a-dir)
        (write-file (path a-dir "shared.txt") "LINE1-A" "line2" "line3" "line4" "line5")
        (write-file (path a-dir "a.txt") "from A")
        (let* ((ca (lispm-kernel/merkle:snapshot-commit
                    store a-dir :parents (list root-oid) :message "branch A" :ref "branch-a"))
               (a-oid (getf ca :commit)))
          ;; Nested fork B from A, edit bottom of shared.txt + add b.txt
          (lispm-kernel/merkle:materialize-tree store (getf ca :tree) b-dir)
          (write-file (path b-dir "shared.txt") "LINE1-A" "line2" "line3" "line4" "LINE5-B")
          (write-file (path b-dir "b.txt") "from B")
          (let* ((cb (lispm-kernel/merkle:snapshot-commit
                      store b-dir :parents (list a-oid) :message "nested B" :ref "branch-b"))
                 (b-oid (getf cb :commit)))
            ;; Main edits middle line cleanly (non-overlapping with A and B!)
            (write-file (path main-dir "shared.txt") "line1" "line2" "LINE3-MAIN" "line4" "line5")
            (let* ((cm (lispm-kernel/merkle:snapshot-commit
                        store main-dir :parents (list root-oid) :message "main edit" :ref "main"))
                   (m-oid (getf cm :commit)))
              ;; Verify LCA(main, B) == root, LCA(A, B) == A.
              (is (string= root-oid (lispm-kernel/merkle:find-lca store m-oid b-oid)))
              (is (string= a-oid (lispm-kernel/merkle:find-lca store a-oid b-oid)))
              ;; TOCTOU guard: tampering with main-dir before merge must signal merkle-toctou-error!
              (write-file (path main-dir "shared.txt") "UNCOMMITTED-TAMPER")
              (signals lispm-kernel/merkle:merkle-toctou-error
                (lispm-kernel/merkle:merge-commits store m-oid b-oid :target-dir main-dir))
              ;; Restore main-dir to match m-oid and perform clean 3-way DAG merge.
              (write-file (path main-dir "shared.txt") "line1" "line2" "LINE3-MAIN" "line4" "line5")
              (let ((res (lispm-kernel/merkle:merge-commits
                          store m-oid b-oid :target-dir main-dir :ref "main")))
                (is (eq :merged (getf res :status)))
                (is (string= root-oid (getf res :lca)))
                (let* ((merge-commit (lispm-kernel/merkle:get-commit store (getf res :commit)))
                       (merged-text (octets-text (read-file-octets (path main-dir "shared.txt") 4096)
                                                 0 (stamp-size (file-stamp (path main-dir "shared.txt"))))))
                  (is (equal (list m-oid b-oid) (lispm-kernel/merkle:merkle-commit-parents merge-commit)))
                  (is (search "LINE1-A" merged-text))
                  (is (search "LINE3-MAIN" merged-text))
                  (is (search "LINE5-B" merged-text))
                  (is (not (null (file-stamp (path main-dir "a.txt")))))
                  (is (not (null (file-stamp (path main-dir "b.txt"))))))))))))))

(deftest merkle-conflict-markers-finalize-and-gc ()
  (with-directory (dir)
    (let* ((store (lispm-kernel/merkle:open-merkle-store (path dir "store")))
           (main-dir (make-directory (path dir "main")))
           (fork-dir (path dir "fork")))
      (write-file (path main-dir "c.txt") "base-line")
      (let* ((c0 (lispm-kernel/merkle:snapshot-commit store main-dir :message "init" :ref "main")))
        (lispm-kernel/merkle:materialize-tree store (getf c0 :tree) fork-dir)
        ;; Use distinct byte lengths so in-place overwrites within the same
        ;; Linux coarse mtime tick (~4ms) never hit a racy-stat cache match.
        (write-file (path main-dir "c.txt") "main-line-edited")
        (write-file (path fork-dir "c.txt") "fork-line-branch")
        (let* ((cm (lispm-kernel/merkle:snapshot-commit
                    store main-dir :parents (list (getf c0 :commit)) :message "main" :ref "main"))
               (cf (lispm-kernel/merkle:snapshot-commit
                    store fork-dir :parents (list (getf c0 :commit)) :message "fork" :ref "fork"))
               (res (lispm-kernel/merkle:merge-commits
                     store (getf cm :commit) (getf cf :commit)
                     :target-dir main-dir :write-conflicts t)))
          (is (eq :conflict (getf res :status)))
          (is (equal '("c.txt") (getf res :conflicts)))
          (let ((marked (octets-text (read-file-octets (path main-dir "c.txt") 4096)
                                     0 (stamp-size (file-stamp (path main-dir "c.txt"))))))
            (is (search "<<<<<<< ours" marked))
            (is (search ">>>>>>> theirs" marked)))
          ;; Resolve conflict and finalize 2-parent merge commit.
          (write-file (path main-dir "c.txt") "resolved-line")
          (let ((fin (lispm-kernel/merkle:finalize-merge
                      store main-dir (getf cm :commit) (getf cf :commit) :ref "main")))
            (is (eq :merged (getf fin :status)))
            ;; Add an unreferenced orphan commit and verify GC sweeps it while keeping main!
            (write-file (path fork-dir "orphan.txt") "garbage-data")
            (let* ((orphan (lispm-kernel/merkle:snapshot-commit store fork-dir :message "orphan" :ref "temp"))
                   (released (lispm-kernel/merkle:release-ref store "temp"))
                   (gc (lispm-kernel/merkle:gc-store store)))
              (is released)
              (is (>= (getf gc :deleted) 3))
              (is (plusp (getf gc :live)))
              (signals lispm-kernel/merkle:merkle-object-error
                (lispm-kernel/merkle:get-commit store (getf orphan :commit)))
              ;; Main merge commit still loads cleanly after GC.
              (is (lispm-kernel/merkle:merkle-commit-p
                   (lispm-kernel/merkle:get-commit store (getf fin :commit)))))))))))
