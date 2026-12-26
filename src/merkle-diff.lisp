;;;; merkle-diff.lisp --- Pure Common Lisp line diff and 3-way merge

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

;;; Pure functional line-level diff and 3-way merge (diff3) over octet
;;; vectors.  Zero external binaries, zero mutable global state.

(in-package #:lispm-kernel/merkle)

(declaim (ftype (function (octet-vector) boolean) binary-octets-p)
         (ftype (function (string (or null octet-vector) (or null octet-vector)
                                  &key (:context (integer 0 100)))
                          simple-string)
                unified-diff)
         (ftype (function ((or null octet-vector) (or null octet-vector) (or null octet-vector)
                           &key (:ours-label string) (:theirs-label string))
                          (values octet-vector boolean))
                merge3-octets))

(defparameter +binary-probe-bytes+ 8192
  "Maximum prefix bytes scanned for NUL when classifying binary blobs.")

(defparameter +lcs-cell-limit+ 4000000
  "Maximum DP table cells before falling back to coarse whole-hunk diff.")

(defun binary-octets-p (octets)
  "Return true when OCTETS appears to be binary (contains a NUL byte)."
  (check-type octets octet-vector)
  (let ((limit (min (length octets) +binary-probe-bytes+)))
    (not (null (position 0 octets :end limit)))))

(defun octets-to-lines (octets)
  "Decode OCTETS as UTF-8 and return (VALUES LINE-VECTOR TRAILING-NEWLINE-P)."
  (if (or (null octets) (zerop (length octets)))
      (values (make-array 0) nil)
      (let* ((text (sb-ext:octets-to-string
                    octets :external-format '(:utf-8 :replacement #\REPLACEMENT_CHARACTER)))
             (len (length text))
             (trailing (and (plusp len) (char= (char text (1- len)) #\Newline)))
             (limit (if trailing (1- len) len))
             (lines '())
             (pos 0))
        (loop while (<= pos limit) do
          (let ((nl (position #\Newline text :start pos :end limit)))
            (if nl
                (progn
                  (push (subseq text pos nl) lines)
                  (setf pos (1+ nl)))
                (progn
                  (push (subseq text pos limit) lines)
                  (return)))))
        (values (coerce (nreverse lines) 'simple-vector) trailing))))

(defun lines-to-octets (lines trailing-newline-p)
  "Encode vector or list of LINES into UTF-8 octets with optional TRAILING-NEWLINE-P."
  (let* ((seq (if (vectorp lines) lines (coerce lines 'simple-vector)))
         (n (length seq)))
    (if (zerop n)
        (make-array 0 :element-type 'octet)
        (let ((text (with-output-to-string (out)
                      (dotimes (i n)
                        (when (plusp i) (write-char #\Newline out))
                        (write-string (svref seq i) out))
                      (when trailing-newline-p
                        (write-char #\Newline out)))))
          (sb-ext:string-to-octets text :external-format :utf-8)))))

(defun trim-common-ends (a b)
  "Return (VALUES PREFIX-LEN SUFFIX-LEN) of identical lines at ends of A and B."
  (let* ((na (length a))
         (nb (length b))
         (min-n (min na nb))
         (prefix 0)
         (suffix 0))
    (loop while (and (< prefix min-n)
                     (string= (svref a prefix) (svref b prefix)))
          do (incf prefix))
    (loop while (and (< (+ prefix suffix) min-n)
                     (string= (svref a (- na 1 suffix))
                              (svref b (- nb 1 suffix))))
          do (incf suffix))
    (values prefix suffix)))

(defun lcs-edit-middle (a a0 a1 b b0 b1)
  "Compute edit operations for A[A0..A1) -> B[B0..B1) as a list of (OP . LINE)."
  (let ((m (- a1 a0))
        (n (- b1 b0)))
    (cond
      ((zerop m)
       (loop for j from b0 below b1 collect (cons :insert (svref b j))))
      ((zerop n)
       (loop for i from a0 below a1 collect (cons :delete (svref a i))))
      ((> (* m n) +lcs-cell-limit+)
       (nconc (loop for i from a0 below a1 collect (cons :delete (svref a i)))
              (loop for j from b0 below b1 collect (cons :insert (svref b j)))))
      (t
       (let ((dp (make-array (list (1+ m) (1+ n)) :element-type 'fixnum :initial-element 0)))
         (loop for i from (1- m) downto 0 do
           (loop for j from (1- n) downto 0 do
             (setf (aref dp i j)
                   (if (string= (svref a (+ a0 i)) (svref b (+ b0 j)))
                       (1+ (aref dp (1+ i) (1+ j)))
                       (max (aref dp (1+ i) j) (aref dp i (1+ j)))))))
         (let ((ops '()) (i 0) (j 0))
           (loop while (or (< i m) (< j n)) do
             (cond
               ((and (< i m) (< j n) (string= (svref a (+ a0 i)) (svref b (+ b0 j))))
                (push (cons :equal (svref a (+ a0 i))) ops)
                (incf i) (incf j))
               ((and (< i m) (or (= j n) (>= (aref dp (1+ i) j) (aref dp i (1+ j)))))
                (push (cons :delete (svref a (+ a0 i))) ops)
                (incf i))
               (t
                (push (cons :insert (svref b (+ b0 j))) ops)
                (incf j))))
           (nreverse ops)))))))

(defun diff-line-vectors (a b)
  "Return edit script of (OP . LINE) transforming vector A into vector B."
  (multiple-value-bind (prefix suffix) (trim-common-ends a b)
    (let* ((na (length a))
           (nb (length b))
           (head (loop for i below prefix collect (cons :equal (svref a i))))
           (mid (lcs-edit-middle a prefix (- na suffix) b prefix (- nb suffix)))
           (tail (loop for i from (- na suffix) below na collect (cons :equal (svref a i)))))
      (nconc head mid tail))))

(defun format-unified-hunk (stream ops start end old-start new-start)
  "Write one unified diff hunk from OPS[START..END) to STREAM."
  (let ((old-count 0) (new-count 0))
    (loop for k from start below end
          for op = (car (svref ops k)) do
            (ecase op
              (:equal (incf old-count) (incf new-count))
              (:delete (incf old-count))
              (:insert (incf new-count))))
    (format stream "@@ -~D,~D +~D,~D @@~%" old-start old-count new-start new-count)
    (loop for k from start below end
          for (op . line) = (svref ops k) do
            (write-char (ecase op (:equal #\Space) (:delete #\-) (:insert #\+)) stream)
            (write-string line stream)
            (terpri stream))))

(defun unified-diff (path old-octets new-octets &key (context 3))
  "Return a unified diff string for PATH from OLD-OCTETS to NEW-OCTETS."
  (let ((old (or old-octets (make-array 0 :element-type 'octet)))
        (new (or new-octets (make-array 0 :element-type 'octet))))
    (cond
      ((equalp old new) "")
      ((or (binary-octets-p old) (binary-octets-p new))
       (format nil "--- a/~A~%+++ b/~A~%Binary files differ~%" path path))
      (t
       (multiple-value-bind (a) (octets-to-lines old)
         (multiple-value-bind (b) (octets-to-lines new)
           (let* ((ops (coerce (diff-line-vectors a b) 'simple-vector))
                  (n (length ops))
                  (changed (loop for i below n unless (eq (car (svref ops i)) :equal) collect i)))
             (if (null changed)
                 ""
                 (with-output-to-string (out)
                   (format out "--- ~A~%+++ ~A~%"
                           (if old-octets (concatenate 'string "a/" path) "/dev/null")
                           (if new-octets (concatenate 'string "b/" path) "/dev/null"))
                   (let ((ranges '()))
                     (dolist (idx changed)
                       (let ((lo (max 0 (- idx context)))
                             (hi (min n (+ idx context 1))))
                         (if (and ranges (<= lo (cdar ranges)))
                             (setf (cdar ranges) (max (cdar ranges) hi))
                             (push (cons lo hi) ranges))))
                     (dolist (range (nreverse ranges))
                       (let ((old-line 1) (new-line 1))
                         (dotimes (k (car range))
                           (ecase (car (svref ops k))
                             (:equal (incf old-line) (incf new-line))
                             (:delete (incf old-line))
                             (:insert (incf new-line))))
                         (format-unified-hunk out ops (car range) (cdr range)
                                              old-line new-line)))))))))))))

;;;; 3-Way Line Merge (diff3)

(defstruct (edit-hunk (:constructor make-edit-hunk (start end lines)) (:copier nil))
  "A replacement of base lines [START, END) with LINES."
  (start 0 :type fixnum :read-only t)
  (end 0 :type fixnum :read-only t)
  (lines nil :type list :read-only t))

(defun extract-edit-hunks (base target)
  "Return a list of `edit-hunk' describing how BASE transforms into TARGET."
  (let ((ops (diff-line-vectors base target))
        (hunks '())
        (base-pos 0)
        (hunk-start nil)
        (hunk-lines nil))
    (flet ((flush ()
             (when hunk-start
               (push (make-edit-hunk hunk-start base-pos (nreverse hunk-lines)) hunks)
               (setf hunk-start nil hunk-lines nil))))
      (dolist (op ops)
        (ecase (car op)
          (:equal
           (flush)
           (incf base-pos))
          (:delete
           (unless hunk-start (setf hunk-start base-pos))
           (incf base-pos))
          (:insert
           (unless hunk-start (setf hunk-start base-pos))
           (push (cdr op) hunk-lines))))
      (flush))
    (nreverse hunks)))

(defun hunks-overlap-p (h1 h2)
  "Return true when two base-indexed hunks H1 and H2 overlap or collide at one point."
  (or (< (max (edit-hunk-start h1) (edit-hunk-start h2))
         (min (edit-hunk-end h1) (edit-hunk-end h2)))
      (= (edit-hunk-start h1) (edit-hunk-start h2)
         (edit-hunk-end h1) (edit-hunk-end h2))))

(defun apply-hunks-to-slice (base lo hi hunks)
  "Apply HUNKS contained in base range [LO, HI) to BASE and return resulting line list."
  (let ((out '())
        (pos lo))
    (dolist (h hunks)
      (loop for i from pos below (edit-hunk-start h) do (push (svref base i) out))
      (dolist (line (edit-hunk-lines h)) (push line out))
      (setf pos (edit-hunk-end h)))
    (loop for i from pos below hi do (push (svref base i) out))
    (nreverse out)))

(defun merge3-lines (base ours theirs &key (ours-label "ours") (theirs-label "theirs"))
  "Perform a 3-way line merge of BASE, OURS, and THEIRS.
Return (VALUES MERGED-LINE-LIST CONFLICT-P)."
  (let ((oh (extract-edit-hunks base ours))
        (th (extract-edit-hunks base theirs))
        (pos 0)
        (out '())
        (conflict nil))
    (flet ((emit-base-until (limit)
             (loop for i from pos below limit do (push (svref base i) out))
             (setf pos limit))
           (emit-lines (lines)
             (dolist (line lines) (push line out))))
      (loop while (or oh th) do
        (cond
          ((null th)
           (let ((h (pop oh)))
             (emit-base-until (edit-hunk-start h))
             (emit-lines (edit-hunk-lines h))
             (setf pos (edit-hunk-end h))))
          ((null oh)
           (let ((h (pop th)))
             (emit-base-until (edit-hunk-start h))
             (emit-lines (edit-hunk-lines h))
             (setf pos (edit-hunk-end h))))
          ((and (< (edit-hunk-end (first oh)) (edit-hunk-start (first th)))
                (not (hunks-overlap-p (first oh) (first th))))
           (let ((h (pop oh)))
             (emit-base-until (edit-hunk-start h))
             (emit-lines (edit-hunk-lines h))
             (setf pos (edit-hunk-end h))))
          ((and (< (edit-hunk-end (first th)) (edit-hunk-start (first oh)))
                (not (hunks-overlap-p (first oh) (first th))))
           (let ((h (pop th)))
             (emit-base-until (edit-hunk-start h))
             (emit-lines (edit-hunk-lines h))
             (setf pos (edit-hunk-end h))))
          (t
           ;; Overlapping region: expand cluster until disjoint from next hunks.
           (let* ((lo (min (edit-hunk-start (first oh)) (edit-hunk-start (first th))))
                  (hi (max (edit-hunk-end (first oh)) (edit-hunk-end (first th))))
                  (o-cluster '())
                  (t-cluster '()))
             (loop
               (let ((grew nil))
                 (loop while (and oh (<= (edit-hunk-start (first oh)) hi)) do
                   (let ((h (pop oh)))
                     (setf hi (max hi (edit-hunk-end h)) grew t)
                     (push h o-cluster)))
                 (loop while (and th (<= (edit-hunk-start (first th)) hi)) do
                   (let ((h (pop th)))
                     (setf hi (max hi (edit-hunk-end h)) grew t)
                     (push h t-cluster)))
                 (unless grew (return))))
             (emit-base-until lo)
             (let ((o-lines (apply-hunks-to-slice base lo hi (nreverse o-cluster)))
                   (t-lines (apply-hunks-to-slice base lo hi (nreverse t-cluster))))
               (if (equal o-lines t-lines)
                   (emit-lines o-lines)
                   (progn
                     (setf conflict t)
                     (push (format nil "<<<<<<< ~A" ours-label) out)
                     (emit-lines o-lines)
                     (push "=======" out)
                     (emit-lines t-lines)
                     (push (format nil ">>>>>>> ~A" theirs-label) out))))
             (setf pos hi)))))
      (emit-base-until (length base)))
    (values (nreverse out) conflict)))

(defun merge3-octets (base-octets ours-octets theirs-octets
                      &key (ours-label "ours") (theirs-label "theirs"))
  "Perform a 3-way merge of octet vectors BASE-OCTETS, OURS-OCTETS, THEIRS-OCTETS.
Return (VALUES MERGED-OCTETS CONFLICT-P)."
  (let ((base (or base-octets (make-array 0 :element-type 'octet)))
        (ours (or ours-octets (make-array 0 :element-type 'octet)))
        (theirs (or theirs-octets (make-array 0 :element-type 'octet))))
    (cond
      ((equalp ours theirs) (values ours nil))
      ((equalp base ours) (values theirs nil))
      ((equalp base theirs) (values ours nil))
      ((or (binary-octets-p base) (binary-octets-p ours) (binary-octets-p theirs))
       (values ours t))
      (t
       (multiple-value-bind (b-lines b-nl) (octets-to-lines base)
         (multiple-value-bind (o-lines o-nl) (octets-to-lines ours)
           (multiple-value-bind (t-lines t-nl) (octets-to-lines theirs)
             (multiple-value-bind (merged conflict-p)
                 (merge3-lines b-lines o-lines t-lines
                               :ours-label ours-label
                               :theirs-label theirs-label)
               (values (lines-to-octets merged (or o-nl t-nl b-nl))
                       conflict-p)))))))))
