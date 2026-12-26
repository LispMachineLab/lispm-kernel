;;;; merkle-hash.lisp --- Pure SBCL FIPS 180-4 SHA-256 for Merkle CAS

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

;;; Pure Common Lisp SHA-256 operating directly on octet vectors with zero
;;; external dependencies.  All Merkle objects use domain-separated headers
;;; ("blob <len>\0", "tree <len>\0", "commit <len>\0") so distinct object
;;; types can never collide in the content-addressed store.

(in-package #:lispm-kernel/merkle)

(deftype octet () '(unsigned-byte 8))
(deftype octet-vector () '(simple-array (unsigned-byte 8) (*)))
(deftype u32 () '(unsigned-byte 32))
(deftype u32-vector () '(simple-array (unsigned-byte 32) (*)))

(declaim (ftype (function (octet-vector &key (:start fixnum) (:end fixnum))
                          (simple-array (unsigned-byte 8) (32)))
                sha256-octets)
         (ftype (function (octet-vector) simple-string) octets-hex sha256-hex)
         (ftype (function (string octet-vector) simple-string) sha256-tagged)
         (ftype (function (t) boolean) valid-oid-p))

(defparameter +sha256-k+
  (make-array
   64 :element-type 'u32
   :initial-contents
   '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
     #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
     #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
     #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
     #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
     #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
     #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
     #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2))
  "FIPS 180-4 SHA-256 round constants.")

(defparameter +sha256-iv+
  (make-array
   8 :element-type 'u32
   :initial-contents
   '(#x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a
     #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))
  "FIPS 180-4 SHA-256 initial hash values.")

(defparameter +hex-digits+ "0123456789abcdef"
  "Lowercase hexadecimal alphabet.")

(declaim (inline u32+ rotr32 read-be32 write-be32))

(defun u32+ (&rest values)
  (declare (optimize (speed 3) (safety 0)))
  (let ((acc 0))
    (declare (type u32 acc))
    (dolist (v values acc)
      (declare (type u32 v))
      (setf acc (logand #xffffffff (+ acc v))))))

(defun rotr32 (x n)
  (declare (type u32 x)
           (type (integer 0 31) n)
           (optimize (speed 3) (safety 0)))
  (logand #xffffffff (logior (ash x (- n)) (ash x (- 32 n)))))

(defun read-be32 (octets offset)
  (declare (type octet-vector octets)
           (type fixnum offset)
           (optimize (speed 3) (safety 0)))
  (logior (ash (aref octets offset) 24)
          (ash (aref octets (+ offset 1)) 16)
          (ash (aref octets (+ offset 2)) 8)
          (aref octets (+ offset 3))))

(defun write-be32 (octets offset value)
  (declare (type octet-vector octets)
           (type fixnum offset)
           (type u32 value)
           (optimize (speed 3) (safety 0)))
  (setf (aref octets offset) (logand #xff (ash value -24))
        (aref octets (+ offset 1)) (logand #xff (ash value -16))
        (aref octets (+ offset 2)) (logand #xff (ash value -8))
        (aref octets (+ offset 3)) (logand #xff value)))

(defun sha256-compress-block (state block offset w)
  "Compress one 64-byte block from BLOCK at OFFSET into 8-word STATE using scratch W."
  (declare (type (simple-array u32 (8)) state)
           (type octet-vector block)
           (type fixnum offset)
           (type (simple-array u32 (64)) w)
           (optimize (speed 3) (safety 0)))
  (let ((k +sha256-k+))
    (declare (type (simple-array u32 (64)) k))
    (dotimes (i 16)
      (setf (aref w i) (read-be32 block (+ offset (* i 4)))))
    (loop for i from 16 below 64 do
      (let* ((w15 (aref w (- i 15)))
             (w2 (aref w (- i 2)))
             (s0 (logxor (rotr32 w15 7) (rotr32 w15 18) (ash w15 -3)))
             (s1 (logxor (rotr32 w2 17) (rotr32 w2 19) (ash w2 -10))))
        (setf (aref w i) (u32+ (aref w (- i 16)) s0 (aref w (- i 7)) s1))))
    (let ((a (aref state 0)) (b (aref state 1))
          (c (aref state 2)) (d (aref state 3))
          (e (aref state 4)) (f (aref state 5))
          (g (aref state 6)) (h (aref state 7)))
      (declare (type u32 a b c d e f g h))
      (dotimes (i 64)
        (let* ((s1 (logxor (rotr32 e 6) (rotr32 e 11) (rotr32 e 25)))
               (ch (logxor (logand e f) (logand (logand #xffffffff (lognot e)) g)))
               (temp1 (u32+ h s1 ch (aref k i) (aref w i)))
               (s0 (logxor (rotr32 a 2) (rotr32 a 13) (rotr32 a 22)))
               (maj (logxor (logand a b) (logand a c) (logand b c)))
               (temp2 (u32+ s0 maj)))
          (setf h g g f f e e (u32+ d temp1)
                d c c b b a a (u32+ temp1 temp2))))
      (setf (aref state 0) (u32+ (aref state 0) a)
            (aref state 1) (u32+ (aref state 1) b)
            (aref state 2) (u32+ (aref state 2) c)
            (aref state 3) (u32+ (aref state 3) d)
            (aref state 4) (u32+ (aref state 4) e)
            (aref state 5) (u32+ (aref state 5) f)
            (aref state 6) (u32+ (aref state 6) g)
            (aref state 7) (u32+ (aref state 7) h)))))

(defun sha256-pad-tail (octets start end total-len)
  "Build the final 64-byte or 128-byte padded SHA-256 tail buffer."
  (let* ((rem (- end start))
         (tail-len (if (< rem 56) 64 128))
         (tail (make-array tail-len :element-type 'octet :initial-element 0))
         (bit-len (* total-len 8)))
    (replace tail octets :start1 0 :start2 start :end2 end)
    (setf (aref tail rem) #x80)
    (write-be32 tail (- tail-len 8) (logand #xffffffff (ash bit-len -32)))
    (write-be32 tail (- tail-len 4) (logand #xffffffff bit-len))
    tail))

(defun sha256-octets (octets &key (start 0) (end (length octets)))
  "Compute the 32-byte SHA-256 digest of OCTETS from START to END."
  (check-type octets octet-vector)
  (let ((state (make-array 8 :element-type 'u32))
        (w (make-array 64 :element-type 'u32 :initial-element 0))
        (pos start)
        (total-len (- end start)))
    (replace state +sha256-iv+)
    (loop while (<= (+ pos 64) end) do
      (sha256-compress-block state octets pos w)
      (incf pos 64))
    (let ((tail (sha256-pad-tail octets pos end total-len)))
      (loop for off from 0 below (length tail) by 64 do
        (sha256-compress-block state tail off w)))
    (let ((digest (make-array 32 :element-type 'octet)))
      (dotimes (i 8 digest)
        (write-be32 digest (* i 4) (aref state i))))))

(defun octets-hex (digest)
  "Encode octet vector DIGEST as a lowercase hexadecimal string."
  (check-type digest octet-vector)
  (let* ((n (length digest))
         (out (make-string (* n 2)))
         (digits +hex-digits+))
    (dotimes (i n out)
      (let ((byte (aref digest i)))
        (setf (char out (* i 2)) (char digits (ash byte -4))
              (char out (1+ (* i 2))) (char digits (logand byte #x0f)))))))

(defun sha256-hex (octets)
  "Return the 64-character lowercase SHA-256 hex digest of OCTETS."
  (octets-hex (sha256-octets octets)))

(defun sha256-tagged (tag payload)
  "Return the domain-separated SHA-256 OID for TAG and octet vector PAYLOAD."
  (check-type tag string)
  (check-type payload octet-vector)
  (let* ((header-str (format nil "~A ~D" tag (length payload)))
         (header (sb-ext:string-to-octets header-str :external-format :utf-8))
         (hlen (length header))
         (plen (length payload))
         (buf (make-array (+ hlen 1 plen) :element-type 'octet)))
    (replace buf header :start1 0)
    (setf (aref buf hlen) 0)
    (replace buf payload :start1 (1+ hlen))
    (sha256-hex buf)))

(defun hex-lower-char-p (ch)
  "Return true when CH is a lowercase hexadecimal digit."
  (or (char<= #\0 ch #\9)
      (char<= #\a ch #\f)))

(defun valid-oid-p (value)
  "Return true when VALUE is a valid 64-character lowercase SHA-256 OID string."
  (and (stringp value)
       (= (length value) 64)
       (every #'hex-lower-char-p value)))
