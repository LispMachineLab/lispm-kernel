;;;; files.lisp --- Stat with nanoseconds, directories, byte ranges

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

;;; Files are named by native namestrings, never CL pathnames, whose
;;; parsing would take * and [ in a name for wildcards.
;;;
;;; A file's stamp is what tells one version of it from another: its kind,
;;; size, modification and change times in nanoseconds, inode and device.
;;; Emacs's `file-attributes' has nanoseconds; sb-posix has seconds only,
;;; so the C library's stat is called here with struct stat laid out as
;;; each system lays it out.  The layout is checked against sb-posix once,
;;; on first use; where it is unknown or wrong, sb-posix's seconds serve.

(in-package #:lispm-kernel/files)

(declaim (ftype (function (t t) boolean) stamp=)
         (ftype (function () boolean) native-stat-p)
         (ftype (function (string &key (:follow t)) (or null stamp)) file-stamp)
         (ftype (function (string) (values list fixnum boolean)) directory-names)
         (ftype (function ((simple-array (unsigned-byte 8) (*))
                           &key (:start fixnum) (:end fixnum) (:drop-first t) (:drop-last t))
                          list)
                octet-lines)
         (ftype (function (stream (integer 0) (integer 0)) (simple-array (unsigned-byte 8) (*)))
                read-range)
         (ftype (function (string (integer 0) (integer 0)) (or null transcript-read))
                read-head-and-tail)
         (ftype (function (string (integer 0))
                          (values (or null (simple-array (unsigned-byte 8) (*)))
                                  (or null stamp)
                                  boolean))
                read-file-octets))

(defstruct (stamp (:constructor make-stamp (kind size mtime ctime inode device))
                  (:copier nil))
  "What one version of a file is."
  (kind :other :type (member :regular :directory :symlink :other) :read-only t)
  (size 0 :type integer :read-only t)
  (mtime 0 :type integer :read-only t)  ; nanoseconds since the epoch
  (ctime 0 :type integer :read-only t)
  (inode 0 :type integer :read-only t)
  (device 0 :type integer :read-only t))

(defun stamp= (a b)
  "Return true when stamps A and B are of one version of a file."
  (and (stamp-p a) (stamp-p b)
       (eq (stamp-kind a) (stamp-kind b))
       (= (stamp-size a) (stamp-size b))
       (= (stamp-mtime a) (stamp-mtime b))
       (= (stamp-ctime a) (stamp-ctime b))
       (= (stamp-inode a) (stamp-inode b))
       (= (stamp-device a) (stamp-device b))))

(defun mode-kind (mode)
  (case (logand mode #o170000)
    (#o100000 :regular)
    (#o040000 :directory)
    (#o120000 :symlink)
    (t :other)))

;;;; Cross-platform path and filesystem utilities

(defun path-separator-p (char)
  "Return true when CHAR is a path separator on this platform."
  (or (char= char #\/)
      #+win32 (char= char #\\)))

(defun drive-prefix-p (path)
  "Return true when PATH begins with a Windows drive prefix like `C:/' or `C:\\'."
  (and (stringp path)
       (>= (length path) 2)
       (alpha-char-p (char path 0))
       (char= (char path 1) #\:)))

(defun absolute-path-p (path)
  "Return true when PATH is an absolute native path."
  (and (stringp path)
       (plusp (length path))
       (or (char= (char path 0) #\/)
           #+win32
           (or (and (>= (length path) 3)
                    (drive-prefix-p path)
                    (path-separator-p (char path 2)))
               (and (>= (length path) 2)
                    (char= (char path 0) #\\)
                    (char= (char path 1) #\\))))))

(defun normalize-path-separators (path)
  "Return PATH with backslashes normalized to forward slashes on Windows."
  #+win32
  (if (and (stringp path) (find #\\ path))
      (substitute #\/ #\\ path)
      path)
  #-win32
  path)

(defun split-path-root (path)
  "Split normalized PATH into (values ROOT REMAINDER ABSOLUTE-P).
ROOT is \"/\", \"X:/\" (Windows drive), \"//server/share\" (Windows UNC), or \"\"."
  (let ((norm (normalize-path-separators path)))
    (cond
      ((and (>= (length norm) 3)
            (drive-prefix-p norm)
            (char= (char norm 2) #\/))
       (values (subseq norm 0 3) (subseq norm 3) t))
      #+win32
      ((and (>= (length norm) 2)
            (char= (char norm 0) #\/)
            (char= (char norm 1) #\/))
       (let* ((s1 (position #\/ norm :start 2))
              (s2 (and s1 (position #\/ norm :start (1+ s1)))))
         (cond (s2 (values (subseq norm 0 s2) (subseq norm (1+ s2)) t))
               (s1 (values norm "" t))
               (t (values "//" (subseq norm 2) t)))))
      ((and (plusp (length norm)) (char= (char norm 0) #\/))
       (values "/" (subseq norm 1) t))
      (t
       (values "" norm nil)))))

(defun trim-trailing-separator (path)
  "Return PATH without trailing separators, preserving root `/' or `X:/'."
  (let* ((norm (normalize-path-separators path))
         (trimmed (string-right-trim "/" norm)))
    (cond ((zerop (length trimmed)) "/")
          #+win32
          ((and (= (length trimmed) 2) (drive-prefix-p trimmed))
           (concatenate 'string trimmed "/"))
          (t trimmed))))

(defun parent-directory-path (path)
  "Return the parent directory of normalized path PATH."
  (let ((clean (trim-trailing-separator path)))
    (cond ((string= clean "/") "/")
          #+win32
          ((and (= (length clean) 3)
                (drive-prefix-p clean)
                (char= (char clean 2) #\/))
           clean)
          (t
           (let ((slash (position #\/ clean :from-end t)))
             (cond ((null slash) ".")
                   ((zerop slash) "/")
                   #+win32
                   ((and (= slash 2) (drive-prefix-p clean))
                    (subseq clean 0 3))
                   (t (subseq clean 0 slash))))))))

(defun join-path (base rel)
  "Join native namestring BASE and relative segment REL."
  (let ((b (trim-trailing-separator base)))
    (cond ((string= b "/")
           (concatenate 'string "/" rel))
          #+win32
          ((and (= (length b) 3) (drive-prefix-p b) (char= (char b 2) #\/))
           (concatenate 'string b rel))
          (t
           (concatenate 'string b "/" rel)))))

(defun home-directory-path (&optional user)
  "Return home directory namestring for current user or USER, or nil."
  (if (or (null user) (zerop (length user)))
      (or (let ((env-home (sb-ext:posix-getenv "HOME")))
            (and (stringp env-home) (plusp (length env-home)) env-home))
          #+win32
          (let ((profile (sb-ext:posix-getenv "USERPROFILE")))
            (and (stringp profile) (plusp (length profile))
                 (normalize-path-separators profile)))
          #+win32
          (let ((drive (sb-ext:posix-getenv "HOMEDRIVE"))
                (hpath (sb-ext:posix-getenv "HOMEPATH")))
            (and (stringp drive) (plusp (length drive))
                 (stringp hpath) (plusp (length hpath))
                 (normalize-path-separators (concatenate 'string drive hpath))))
          #+unix
          (let ((pw (ignore-errors (sb-posix:getpwuid (sb-posix:getuid)))))
            (and pw (sb-posix:passwd-dir pw))))
      #+unix
      (let ((pw (ignore-errors (sb-posix:getpwnam user))))
        (and pw (sb-posix:passwd-dir pw)))
      #-unix
      nil))

(defun temporary-directory-path ()
  "Return the host temporary directory without a trailing slash."
  (let ((dir (or #+win32 (sb-ext:posix-getenv "TEMP")
                 #+win32 (sb-ext:posix-getenv "TMP")
                 (sb-ext:posix-getenv "TMPDIR")
                 #+win32 "C:/Windows/Temp"
                 #-win32 "/tmp")))
    (trim-trailing-separator dir)))

(defun chmod-if-unix (path mode)
  "Apply POSIX MODE to PATH on Unix hosts; no-op on Windows."
  #-unix (declare (ignore path mode))
  #+unix
  (handler-case (sb-posix:chmod path mode)
    (sb-posix:syscall-error () nil))
  #-unix nil)

(defun unlink-file-quietly (path)
  "Remove file PATH if present, ignoring missing or syscall errors."
  #+unix
  (handler-case (sb-posix:unlink path)
    (sb-posix:syscall-error () nil))
  #-unix
  (handler-case (delete-file (sb-ext:parse-native-namestring path))
    ((or file-error sb-posix:syscall-error) () nil)))

(defun symlink-path-p (path)
  "Return true when PATH itself is a symbolic link or reparse point."
  #+unix
  (let ((lst (ignore-errors (sb-posix:lstat path))))
    (and lst (sb-posix:s-islnk (sb-posix:stat-mode lst)) t))
  #-unix
  (let ((st (file-stamp path :follow nil)))
    (and st (eq (stamp-kind st) :symlink))))

(defun readlink-path (path)
  "Return the symlink target of PATH on Unix, or nil."
  #-unix (declare (ignore path))
  #+unix
  (ignore-errors (sb-posix:readlink path))
  #-unix nil)

(defun file-executable-p (path)
  "Return true when PATH has the owner-execute bit set on Unix."
  #-unix (declare (ignore path))
  #+unix
  (handler-case (plusp (logand #o100 (sb-posix:stat-mode (sb-posix:lstat path))))
    (sb-posix:syscall-error () nil))
  #-unix nil)

#+win32
(sb-alien:define-alien-routine ("MoveFileExW" %win32-move-file-ex-w) sb-alien:int
  (existing (sb-alien:c-string :external-format :ucs-2))
  (new (sb-alien:c-string :external-format :ucs-2))
  (flags sb-alien:unsigned-int))

(defun atomic-rename-file (src dst)
  "Atomically replace DST with SRC."
  #+unix
  (sb-posix:rename src dst)
  #+win32
  (when (zerop (%win32-move-file-ex-w src dst 1)) ; MOVEFILE_REPLACE_EXISTING = 1
    (error "MoveFileExW failed renaming ~A to ~A" src dst)))

;;;; struct stat, as each system lays it out

#+unix
(progn
;;; Offsets in bytes; DEVICE and MODE give their widths, the rest are 64
;;; bits; a time is a timespec, seconds then nanoseconds.
(defparameter *stat-layout*
  #+(and darwin (or arm64 x86-64))
  '(:bytes 144 :device (0 4) :mode (4 2) :inode 8 :mtime 48 :ctime 64 :size 96)
  #+(and linux x86-64)
  '(:bytes 144 :device (0 8) :inode 8 :mode (24 4) :size 48 :mtime 88 :ctime 104)
  #+(and linux arm64)
  '(:bytes 128 :device (0 8) :inode 8 :mode (16 4) :size 48 :mtime 88 :ctime 104)
  #-(or (and darwin (or arm64 x86-64)) (and linux (or x86-64 arm64)))
  nil
  "Where struct stat keeps what a stamp needs here, or nil when unknown.")

;;; Intel macOS names the stat of 64-bit inodes, the layout above, apart.
(macrolet ((define-stat-call (name c-name argument-type)
             `(defun ,name (argument buffer)
                (sb-alien:alien-funcall
                 (sb-alien:extern-alien ,c-name (function sb-alien:int ,argument-type
                                                          sb-alien:system-area-pointer))
                 argument buffer))))
  (define-stat-call %stat #+(and darwin x86-64) "stat$INODE64" #-(and darwin x86-64) "stat"
    sb-alien:c-string)
  (define-stat-call %lstat #+(and darwin x86-64) "lstat$INODE64" #-(and darwin x86-64) "lstat"
    sb-alien:c-string)
  (define-stat-call %fstat #+(and darwin x86-64) "fstat$INODE64" #-(and darwin x86-64) "fstat"
    sb-alien:int))

(defun layout-stamp (buffer)
  "Return the stamp in BUFFER, a struct stat laid out as `*stat-layout*'."
  (let ((sap (sb-sys:vector-sap buffer)))
    (flet ((field (name)
             (let ((place (getf *stat-layout* name)))
               (if (consp place)
                   (destructuring-bind (offset bytes) place
                     (ecase bytes
                       (2 (sb-sys:sap-ref-16 sap offset))
                       (4 (sb-sys:sap-ref-32 sap offset))
                       (8 (sb-sys:sap-ref-64 sap offset))))
                   (sb-sys:sap-ref-64 sap place))))
           (timespec (name)
             (let ((offset (getf *stat-layout* name)))
               (+ (* (sb-sys:signed-sap-ref-64 sap offset) 1000000000)
                  (sb-sys:signed-sap-ref-64 sap (+ offset 8))))))
      (make-stamp (mode-kind (field :mode))
                  (sb-sys:signed-sap-ref-64 sap (getf *stat-layout* :size))
                  (timespec :mtime) (timespec :ctime) (field :inode) (field :device)))))

(defun call-stamp (function argument)
  (let ((buffer (make-array (getf *stat-layout* :bytes) :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (buffer)
      (when (zerop (funcall function argument (sb-sys:vector-sap buffer)))
        (layout-stamp buffer)))))

(defun posix-stamp (stat)
  (make-stamp (mode-kind (sb-posix:stat-mode stat))
              (sb-posix:stat-size stat)
              (* (sb-posix:stat-mtime stat) 1000000000)
              (* (sb-posix:stat-ctime stat) 1000000000)
              (sb-posix:stat-ino stat)
              (sb-posix:stat-dev stat)))

(defvar *native-stat* :unknown
  "Whether the C library's stat is called with `*stat-layout*': :unknown
until first used, then t or nil.")

(defun check-native-stat ()
  "Return true when the native stat reads what sb-posix reads of /."
  (and *stat-layout*
       (handler-case
           (let ((native (call-stamp #'%stat "/"))
                 (posix (posix-stamp (sb-posix:stat "/"))))
             (and native
                  (eq (stamp-kind native) :directory)
                  (= (stamp-inode native) (stamp-inode posix))
                  (= (stamp-device native) (stamp-device posix))
                  (= (stamp-size native) (stamp-size posix))
                  (= (floor (stamp-mtime native) 1000000000)
                     (floor (stamp-mtime posix) 1000000000))
                  (= (floor (stamp-ctime native) 1000000000)
                     (floor (stamp-ctime posix) 1000000000))))
         (sb-posix:syscall-error () nil))))

(defun native-stat-p ()
  "Return true when stamps have nanoseconds, the native stat being right here."
  (when (eq *native-stat* :unknown)
    (setf *native-stat* (and (check-native-stat) t)))
  *native-stat*)

(defun file-stamp (path &key (follow t))
  "Return the stamp of the file PATH names, or nil when it cannot be had.
FOLLOW nil stamps a symbolic link itself, not what it points to."
  (handler-case
      (if (native-stat-p)
          (call-stamp (if follow #'%stat #'%lstat) path)
          (posix-stamp (if follow (sb-posix:stat path) (sb-posix:lstat path))))
    ((or sb-posix:syscall-error file-error sb-int:character-encoding-error) () nil)))

(defun descriptor-stamp (fd)
  (if (native-stat-p)
      (call-stamp #'%fstat fd)
      (handler-case (posix-stamp (sb-posix:fstat fd))
        (sb-posix:syscall-error () nil))))
) ; #+unix

#+win32
(progn
(defconstant +win32-epoch-diff-100ns+ 116444736000000000
  "100-nanosecond intervals between 1601-01-01 and 1970-01-01.")
(defconstant +win32-file-attribute-directory+ #x0010)
(defconstant +win32-file-attribute-reparse-point+ #x0400)
(defconstant +win32-file-flag-backup-semantics+ #x02000000)
(defconstant +win32-file-flag-open-reparse-point+ #x00200000)
(defconstant +win32-file-share-all+ #x00000007)
(defconstant +win32-open-existing+ 3)
(defconstant +win32-error-file-not-found+ 2)
(defconstant +win32-error-no-more-files+ 18)

(sb-alien:define-alien-routine ("CreateFileW" %win32-create-file-w) sb-alien:size-t
  (path (sb-alien:c-string :external-format :ucs-2))
  (desired-access sb-alien:unsigned-int)
  (share-mode sb-alien:unsigned-int)
  (security-attrs sb-alien:system-area-pointer)
  (creation-disposition sb-alien:unsigned-int)
  (flags-and-attrs sb-alien:unsigned-int)
  (template-file sb-alien:size-t))

(sb-alien:define-alien-routine ("GetFileInformationByHandle" %win32-get-file-info-by-handle) sb-alien:int
  (handle sb-alien:size-t)
  (info sb-alien:system-area-pointer))

(sb-alien:define-alien-routine ("CloseHandle" %win32-close-handle) sb-alien:int
  (handle sb-alien:size-t))

(sb-alien:define-alien-routine ("GetLastError" %win32-files-get-last-error) sb-alien:unsigned-int)

(sb-alien:define-alien-routine ("FindFirstFileW" %win32-find-first-file-w) sb-alien:size-t
  (pattern (sb-alien:c-string :external-format :ucs-2))
  (data sb-alien:system-area-pointer))

(sb-alien:define-alien-routine ("FindNextFileW" %win32-find-next-file-w) sb-alien:int
  (handle sb-alien:size-t)
  (data sb-alien:system-area-pointer))

(sb-alien:define-alien-routine ("FindClose" %win32-find-close) sb-alien:int
  (handle sb-alien:size-t))

(defun win32-invalid-handle-value ()
  "Return Win32 INVALID_HANDLE_VALUE as an unsigned pointer-sized integer."
  (1- (ash 1 #+64-bit 64 #-64-bit 32)))

(defun win32-filetime-ns (sap offset)
  "Read a Win32 FILETIME at OFFSET in SAP and return Unix nanoseconds."
  (let* ((lo (sb-sys:sap-ref-32 sap offset))
         (hi (sb-sys:sap-ref-32 sap (+ offset 4)))
         (ticks (logior lo (ash hi 32))))
    (* (- ticks +win32-epoch-diff-100ns+) 100)))

(defun native-stat-p ()
  "Return true on Windows where GetFileInformationByHandle provides 100ns timestamps."
  t)

(defun file-stamp (path &key (follow t))
  "Return the stamp of PATH using Win32 CreateFileW + GetFileInformationByHandle.
When FOLLOW is true, follows symbolic links and returns nil for dangling links.
Provides real volume serial (device) and 64-bit file index (inode)."
  (handler-case
      (let* ((flags (if follow
                        +win32-file-flag-backup-semantics+
                        (logior +win32-file-flag-backup-semantics+
                                +win32-file-flag-open-reparse-point+)))
             (handle (%win32-create-file-w path 0 +win32-file-share-all+
                                           (sb-sys:int-sap 0)
                                           +win32-open-existing+ flags 0)))
        (unless (= handle (win32-invalid-handle-value))
          (unwind-protect
               (let ((buf (make-array 52 :element-type '(unsigned-byte 8) :initial-element 0)))
                 (sb-sys:with-pinned-objects (buf)
                   (when (not (zerop (%win32-get-file-info-by-handle handle (sb-sys:vector-sap buf))))
                     (let* ((sap (sb-sys:vector-sap buf))
                            (attrs (sb-sys:sap-ref-32 sap 0))
                            (ctime (win32-filetime-ns sap 4))
                            (mtime (win32-filetime-ns sap 20))
                            (device (sb-sys:sap-ref-32 sap 28))
                            (size-hi (sb-sys:sap-ref-32 sap 32))
                            (size-lo (sb-sys:sap-ref-32 sap 36))
                            (size (logior size-lo (ash size-hi 32)))
                            (ino-hi (sb-sys:sap-ref-32 sap 44))
                            (ino-lo (sb-sys:sap-ref-32 sap 48))
                            (inode (logior ino-lo (ash ino-hi 32)))
                            (kind (cond ((and (not follow)
                                              (plusp (logand attrs +win32-file-attribute-reparse-point+)))
                                         :symlink)
                                        ((plusp (logand attrs +win32-file-attribute-directory+))
                                         :directory)
                                        (t :regular))))
                       (make-stamp kind size mtime ctime inode device)))))
            (%win32-close-handle handle))))
    ((or file-error sb-int:character-encoding-error) () nil)))
) ; #+win32

;;;; Directories

#+unix
(defun map-directory-names (path fn &key on-error on-undecodable)
  "Stream entry names of directory PATH (excluding . and ..) to FN.
Return T on success or NIL if PATH could not be opened.
When ON-ERROR is non-nil, call it with any read error instead of stopping quietly.
When ON-UNDECODABLE is non-nil, call it with any decoding error."
  (let ((directory (handler-case (sb-posix:opendir path)
                     ((or sb-posix:syscall-error file-error sb-int:character-encoding-error) () nil))))
    (if (or (null directory) (sb-alien:null-alien directory))
        nil
        (unwind-protect
             (progn
               (loop
                 (let ((entry (handler-case (sb-posix:readdir directory)
                                (sb-posix:syscall-error (err)
                                  (when on-error (funcall on-error err))
                                  nil))))
                   (when (or (null entry) (sb-alien:null-alien entry))
                     (return))
                   (let ((name (handler-case (sb-posix:dirent-name entry)
                                 ((or sb-int:character-decoding-error sb-posix:syscall-error) (err)
                                   (when on-undecodable (funcall on-undecodable err))
                                   nil))))
                     (when (and name (string/= name ".") (string/= name ".."))
                       (funcall fn name)))))
               t)
          (sb-posix:closedir directory)))))

#+unix
(defun directory-names (path)
  "Return a fresh list of the entry names of directory PATH, excluding . and ..
The caller owns the returned list and may sort or mutate it in place.
The second value counts entries whose names could not be decoded, which
are left out; the third is nil when PATH could not be listed at all."
  (let ((names '())
        (undecodable 0))
    (declare (type fixnum undecodable))
    (if (map-directory-names path
                             (lambda (name) (push name names))
                             :on-undecodable (lambda (err)
                                               (declare (ignore err))
                                               (incf undecodable)))
        (values names undecodable t)
        (values '() 0 nil))))

#+win32
(defun win32-find-data-name (buf)
  "Decode the NUL-terminated UTF-16LE cFileName at offset 44 of WIN32_FIND_DATAW BUF."
  (let* ((start 44)
         (end (loop for i from start below 564 by 2
                    when (and (zerop (aref buf i)) (zerop (aref buf (1+ i))))
                      return i
                    finally (return 564))))
    (sb-ext:octets-to-string buf :start start :end end :external-format :ucs-2le)))

#+win32
(defun map-directory-names (path fn &key on-error on-undecodable)
  "Stream entry names of directory PATH (excluding . and ..) to FN on Windows.
Return T on success or NIL if PATH cannot be opened as a directory.
Calls ON-ERROR with the Win32 error code on enumeration failure."
  (declare (ignore on-undecodable))
  (let* ((st (file-stamp path))
         (pattern (concatenate 'string (trim-trailing-separator path) "/*")))
    (if (not (and st (eq (stamp-kind st) :directory)))
        nil
        (let* ((buf (make-array 592 :element-type '(unsigned-byte 8) :initial-element 0))
               (invalid (win32-invalid-handle-value))
               (handle (sb-sys:with-pinned-objects (buf)
                         (%win32-find-first-file-w pattern (sb-sys:vector-sap buf)))))
          (if (= handle invalid)
              (let ((err (%win32-files-get-last-error)))
                (if (= err +win32-error-file-not-found+)
                    t
                    (progn
                      (when on-error (funcall on-error err))
                      nil)))
              (unwind-protect
                   (progn
                     (loop
                       (let ((name (win32-find-data-name buf)))
                         (when (and (plusp (length name))
                                    (string/= name ".")
                                    (string/= name ".."))
                           (funcall fn name)))
                       (when (zerop (sb-sys:with-pinned-objects (buf)
                                      (%win32-find-next-file-w handle (sb-sys:vector-sap buf))))
                         (let ((err (%win32-files-get-last-error)))
                           (unless (= err +win32-error-no-more-files+)
                             (when on-error (funcall on-error err))))
                         (return)))
                     t)
                (%win32-find-close handle)))))))

#+win32
(defun directory-names (path)
  "Return a fresh list of entry names of directory PATH on Windows."
  (let ((names '())
        (had-error nil))
    (if (and (map-directory-names path
                                  (lambda (name) (push name names))
                                  :on-error (lambda (err)
                                              (declare (ignore err))
                                              (setf had-error t)))
             (not had-error))
        (values names 0 t)
        (values '() 0 nil))))

;;;; Reading

(defun octets-text (octets start end)
  "Return OCTETS from START to END, decoded as UTF-8.
Invalid UTF-8 reads as U+FFFD."
  (sb-ext:octets-to-string octets :start start :end end
                                  :external-format '(:utf-8 :replacement #\REPLACEMENT_CHARACTER)))

(defun octet-lines (octets &key (start 0) (end (length octets)) drop-first drop-last)
  "Return the lines of OCTETS between START and END, decoded as UTF-8.
Invalid UTF-8 reads as U+FFFD.  DROP-FIRST leaves out the text up to the
first newline, cut by START; DROP-LAST the text after the last, cut by
END.  Empty lines are left out."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((lines '())
        (position start))
    (when drop-first
      (let ((newline (position 10 octets :start start :end end)))
        (setf position (if newline (1+ newline) end))))
    (loop
      (let ((newline (position 10 octets :start position :end end)))
        (when (and (null newline) drop-last)
          (return))
        (let ((stop (or newline end)))
          (when (< position stop)
            (push (octets-text octets position stop) lines))
          (if newline
              (setf position (1+ newline))
              (return)))))
    (nreverse lines)))

#+unix
(defun open-regular (path)
  "Return a descriptor of PATH open for reading and its stamp, or nil when
it is no regular file or cannot be opened.  It is opened without waiting,
so a FIFO in its place cannot hold the thread."
  (let ((fd (handler-case (sb-posix:open path (logior sb-posix:o-rdonly sb-posix:o-nonblock))
              ((or sb-posix:syscall-error file-error sb-int:character-encoding-error) () nil))))
    (when fd
      (let ((stamp (descriptor-stamp fd)))
        (if (and stamp (eq (stamp-kind stamp) :regular))
            (values fd stamp)
            (progn (sb-posix:close fd) nil))))))

(defun read-range (stream start end)
  "Return the octets of STREAM from START to END, fewer if it is shorter."
  (let ((buffer (make-array (- end start) :element-type '(unsigned-byte 8))))
    (file-position stream start)
    (let ((count (read-sequence buffer stream)))
      (if (= count (length buffer))
          buffer
          (subseq buffer 0 count)))))

#+unix
(defmacro with-regular-file ((stream stamp path) &body body)
  "Run BODY with STREAM reading octets of regular file PATH, STAMP its
stamp; return nil without running it when PATH is none."
  (let ((path-val (gensym "PATH"))
        (fd (gensym "FD")))
    `(let ((,path-val ,path))
       (multiple-value-bind (,fd ,stamp) (open-regular ,path-val)
         (when ,fd
           (let ((,stream nil))
             (unwind-protect
                  (progn
                    (setf ,stream (sb-sys:make-fd-stream ,fd :input t :element-type '(unsigned-byte 8)
                                                             :buffering :full :name ,path-val))
                    ,@body)
               (if ,stream (close ,stream) (sb-posix:close ,fd)))))))))

#+win32
(defmacro with-regular-file ((stream stamp path) &body body)
  "Run BODY with STREAM reading octets of regular file PATH, STAMP its
stamp; return nil without running it when PATH is none."
  (let ((path-val (gensym "PATH")))
    `(let* ((,path-val ,path)
            (,stamp (file-stamp ,path-val)))
       (when (and ,stamp (eq (stamp-kind ,stamp) :regular))
         (handler-case
             (with-open-file (,stream (sb-ext:parse-native-namestring ,path-val)
                                      :direction :input
                                      :element-type '(unsigned-byte 8))
               ,@body)
           ((or file-error stream-error) () nil))))))

(defstruct (transcript-read
            (:constructor make-transcript-read (head tail stamp cut size covered))
            (:copier nil))
  "What `read-head-and-tail' read of a transcript: HEAD and TAIL, the
lines of its head and tail, STAMP of the file, CUT, the line the two leave
out between them, SIZE of the file, and COVERED, true when head, line and
tail hold every complete line of it."
  (head nil :read-only t)
  (tail nil :read-only t)
  (stamp nil :read-only t)
  (cut nil :read-only t)
  (size 0 :read-only t)
  (covered nil :read-only t))

(defun boundary-line (head tail)
  "Return the line HEAD and TAIL leave out between them, or nil when they
leave out none.  HEAD ends, and TAIL begins, where one line is cut in
two, or where HEAD ends on a newline and TAIL begins on the next line."
  (let* ((start (let ((newline (position 10 head :from-end t)))
                  (if newline (1+ newline) 0)))
         (end (or (position 10 tail) (length tail)))
         ;; Joined before it is decoded, so a character the boundary cuts in
         ;; two is still the one character the file holds.
         (octets (concatenate '(vector (unsigned-byte 8))
                              (subseq head start) (subseq tail 0 end)))
         (line (octets-text octets 0 (length octets))))
    (and (plusp (length line)) line)))

(defun read-head-and-tail (path head-bytes tail-bytes)
  "Return a `transcript-read' of the head and tail of regular file PATH,
or nil when it is none or cannot be read.
The head is the first HEAD-BYTES, its last line left out when the file
goes on; the tail, read only when the file is longer than HEAD-BYTES, is
the last TAIL-BYTES after the head, its first line left out.  So lispm-agent
reads a transcript.  Its cut is the line the head and tail leave out
between them, when the tail begins where the head ends and they cut one,
and it is covered when head, line and tail hold every complete line of the
file."
  (handler-case
      (with-regular-file (stream stamp path)
        (let* ((size (stamp-size stamp))
               (head-end (min size head-bytes))
               (head (read-range stream 0 head-end))
               (tail (when (and (> size head-bytes) (plusp tail-bytes))
                       (read-range stream (max head-bytes (- size tail-bytes)) size))))
          (make-transcript-read
           (octet-lines head :drop-last (< head-end size))
           (and tail (octet-lines tail :drop-first t))
           stamp
           (and tail (<= size (+ head-bytes tail-bytes)) (boundary-line head tail))
           size
           (or (<= size head-bytes)
               (and tail (<= size (+ head-bytes tail-bytes)))))))
    ((or stream-error file-error sb-posix:syscall-error) () nil)))

(defun read-file-octets (path limit)
  "Return the octets of regular file PATH and its stamp, or nil when it is
none or cannot be read.  A file longer than LIMIT gives its last LIMIT
octets, and true as third value."
  (handler-case
      (with-regular-file (stream stamp path)
        (let ((size (stamp-size stamp)))
          (values (read-range stream (max 0 (- size limit)) size)
                  stamp
                  (> size limit))))
    ((or stream-error file-error sb-posix:syscall-error) () nil)))
