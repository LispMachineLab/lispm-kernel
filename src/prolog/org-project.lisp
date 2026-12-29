;;;; org-project.lisp --- Pure Org-mode fact projector and Merkle diff bridge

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

;;; Deterministic projection from Org-mode files and Merkle diff state into
;;; base Prolog facts:
;;;   heading(File, Id, Level, Title, TodoState)
;;;   parent(ChildId, ParentId)
;;;   tag(Id, Tag)
;;;   prop(Id, Key, Value)
;;;   link(FromId, Type, Target)
;;;   timestamp(Id, Kind, Epoch)
;;;   file_changed(Path)

(in-package #:lispm-kernel/prolog)

(defparameter *default-todo-keywords*
  '("TODO" "NEXT" "BLOCKED" "WAITING" "IN-PROGRESS" "DONE" "CANCELLED" "CANCELED")
  "Default LispM Org TODO state keywords recognized during projection.")

(defconstant +unix-epoch-universal-offset+ 2208988800
  "Seconds between Common Lisp universal time (1900-01-01) and Unix epoch (1970-01-01).")

;;;; Pure Org line helpers

(defun split-lines (text)
  "Split TEXT into a list of line strings without CR/LF endings."
  (let ((len (length text))
        (pos 0)
        (lines '()))
    (loop while (<= pos len) do
      (let ((nl (position #\Newline text :start pos)))
        (if nl
            (let ((end (if (and (> nl pos) (char= (char text (1- nl)) #\Return))
                           (1- nl)
                           nl)))
              (push (subseq text pos end) lines)
              (setf pos (1+ nl)))
            (let ((end (if (and (> len pos) (char= (char text (1- len)) #\Return))
                           (1- len)
                           len)))
              (push (subseq text pos end) lines)
              (return)))))
    (nreverse lines)))

(defun trim-ws (s)
  (string-trim '(#\Space #\Tab #\Return) s))

(defun horiz-ws-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab)))

(defun heading-stars (line)
  "Return heading level (count of leading `*') if LINE is an Org heading, else NIL."
  (let ((len (length line))
        (i 0))
    (loop while (and (< i len) (char= (char line i) #\*)) do (incf i))
    (when (and (plusp i) (< i len) (horiz-ws-p (char line i)))
      i)))

(defun valid-tag-char-p (ch)
  (or (alphanumericp ch) (find ch "_@#%:")))

(defun parse-heading-tags (text)
  "Split trailing `:tag1:tag2:' from heading TEXT. Return (VALUES CLEAN-TEXT TAGS)."
  (let* ((trimmed (string-right-trim '(#\Space #\Tab) text))
         (len (length trimmed)))
    (when (and (>= len 3) (char= (char trimmed (1- len)) #\:))
      (let ((sp (position-if #'horiz-ws-p trimmed :from-end t)))
        (let* ((candidate-start (if sp (1+ sp) 0))
               (candidate (subseq trimmed candidate-start)))
          (when (and (>= (length candidate) 3)
                     (char= (char candidate 0) #\:)
                     (every #'valid-tag-char-p candidate))
            (let ((tags '())
                  (pos 1)
                  (clen (length candidate)))
              (loop while (< pos clen) do
                (let ((next (position #\: candidate :start pos)))
                  (unless next (return))
                  (when (> next pos)
                    (push (subseq candidate pos next) tags))
                  (setf pos (1+ next))))
              (when tags
                (return-from parse-heading-tags
                  (values (string-right-trim '(#\Space #\Tab)
                                             (subseq trimmed 0 candidate-start))
                          (nreverse tags)))))))))
    (values trimmed nil)))

(defun commented-heading-title-p (title)
  "Return true when heading TITLE starts with Org's `COMMENT' subtree keyword."
  (and (>= (length title) 7)
       (string= title "COMMENT" :end1 7)
       (or (= (length title) 7)
           (horiz-ws-p (char title 7)))))

(defun parse-heading-line (line level todo-keywords)
  "Parse heading LINE at LEVEL. Return (VALUES TITLE TODO-STATE TAGS)."
  (multiple-value-bind (without-tags tags)
      (parse-heading-tags (trim-ws (subseq line (1+ level))))
    (let ((rest without-tags)
          (todo ""))
      ;; Optional TODO keyword at start
      (let* ((sp (position-if #'horiz-ws-p rest))
             (first-word (if sp (subseq rest 0 sp) rest)))
        (when (member first-word todo-keywords :test #'string=)
          (setf todo first-word
                rest (if sp (trim-ws (subseq rest (1+ sp))) ""))))
      ;; Optional priority cookie [#A]
      (when (and (>= (length rest) 4)
                 (char= (char rest 0) #\[)
                 (char= (char rest 1) #\#)
                 (char= (char rest 3) #\]))
        (setf rest (trim-ws (subseq rest 4))))
      (values rest todo tags))))

(defun parse-todo-directive (line)
  "If LINE is `#+TODO:' or `#+SEQ_TODO:', return `(VALUES ALL-KWS OPEN-KWS DONE-KWS)'."
  (let ((trimmed (trim-ws line)))
    (when (or (and (>= (length trimmed) 7) (string-equal trimmed "#+TODO:" :end1 7))
              (and (>= (length trimmed) 11) (string-equal trimmed "#+SEQ_TODO:" :end1 11)))
      (let* ((colon (position #\: trimmed))
             (words (split-token-string (subseq trimmed (1+ colon))))
             (bar-pos (position "|" words :test #'string=))
             (clean (lambda (w)
                      (let ((paren (position #\( w)))
                        (if paren (subseq w 0 paren) w))))
             (open-kws '())
             (done-kws '()))
        (cond
          (bar-pos
           (setf open-kws (mapcar clean (subseq words 0 bar-pos))
                 done-kws (mapcar clean (subseq words (1+ bar-pos)))))
          (words
           (let ((cleaned (mapcar clean words)))
             (setf open-kws (butlast cleaned)
                   done-kws (last cleaned)))))
        (values (append open-kws done-kws) open-kws done-kws)))))

(defun parse-property-line (line)
  "If LINE is `:KEY: VALUE', return (VALUES UPPER-KEY TRIMMED-VALUE), else NIL."
  (let* ((trimmed (trim-ws line))
         (len (length trimmed)))
    (when (and (>= len 3) (char= (char trimmed 0) #\:))
      (let ((end-colon (position #\: trimmed :start 1)))
        (when (and end-colon (> end-colon 1))
          (let ((key (string-upcase (subseq trimmed 1 end-colon)))
                (val (trim-ws (subseq trimmed (1+ end-colon)))))
            (unless (or (string= key "PROPERTIES") (string= key "END"))
              (values key val))))))))

(defun parse-org-timestamp-epoch (text start)
  "Parse `<YYYY-MM-DD ... [HH:MM]>' or `[YYYY-MM-DD ... [HH:MM]]' starting at START.
Return integer Unix epoch seconds, or NIL."
  (let* ((len (length text))
         (open-pos (loop for i from start below len
                         when (member (char text i) '(#\< #\[))
                           return i)))
    (when (and open-pos (<= (+ open-pos 11) len))
      (let* ((close-ch (if (char= (char text open-pos) #\<) #\> #\]))
             (close-pos (position close-ch text :start (1+ open-pos))))
        (when close-pos
          (let ((inner (subseq text (1+ open-pos) close-pos)))
            (when (and (>= (length inner) 10)
                       (char= (char inner 4) #\-)
                       (char= (char inner 7) #\-))
              (handler-case
                  (let* ((year (parse-integer inner :start 0 :end 4))
                         (month (parse-integer inner :start 5 :end 7))
                         (day (parse-integer inner :start 8 :end 10))
                         (hour 0)
                         (minute 0)
                         (colon (position #\: inner :start 10)))
                    (when (and colon (>= colon 12) (< (+ colon 2) (length inner)))
                      (setf hour (parse-integer inner :start (- colon 2) :end colon)
                            minute (parse-integer inner :start (1+ colon) :end (+ colon 3))))
                    (- (encode-universal-time 0 minute hour day month year 0)
                       +unix-epoch-universal-offset+))
                (error () nil)))))))))

(defun extract-planning-timestamps (line)
  "Extract `((KIND . EPOCH) ...)' for SCHEDULED/DEADLINE/CLOSED on LINE."
  (let ((results '()))
    (dolist (spec '(("SCHEDULED:" . "scheduled")
                    ("DEADLINE:" . "deadline")
                    ("CLOSED:" . "closed")))
      (let ((pos (search (car spec) line)))
        (when pos
          (let ((epoch (parse-org-timestamp-epoch line (+ pos (length (car spec))))))
            (when epoch
              (push (cons (cdr spec) epoch) results))))))
    (nreverse results)))

(defun normalize-relative-path (base-file target)
  "Resolve relative file link TARGET against BASE-FILE into a clean path.
Preserves leading `/' when BASE-FILE is absolute."
  (if (or (zerop (length target)) (char= (char target 0) #\/))
      target
      (let* ((abs-p (and base-file (plusp (length base-file))
                         (char= (char base-file 0) #\/)))
             (slash (and base-file (position #\/ base-file :from-end t)))
             (combined (if slash
                           (concatenate 'string (subseq base-file 0 (1+ slash)) target)
                           target))
             (parts '())
             (len (length combined))
             (pos 0))
        (loop while (< pos len) do
          (let* ((next (or (position #\/ combined :start pos) len))
                 (seg (subseq combined pos next)))
            (cond
              ((or (zerop (length seg)) (string= seg ".")))
              ((string= seg "..")
               (cond
                 ((and parts (not (string= (first parts) ".."))) (pop parts))
                 ((not abs-p) (push seg parts))))
              (t (push seg parts)))
            (setf pos (1+ next))))
        (format nil "~A~{~A~^/~}" (if abs-p "/" "") (nreverse parts)))))

(defun classify-org-link (raw-target &optional base-file)
  "Classify Org link RAW-TARGET into `(TYPE . TARGET)' or NIL."
  (cond
    ((and (>= (length raw-target) 3) (string-equal raw-target "id:" :end1 3))
     (cons "id" (subseq raw-target 3)))
    ((and (>= (length raw-target) 5) (string-equal raw-target "file:" :end1 5))
     (let* ((rest (subseq raw-target 5))
            (anchor (search "::" rest))
            (clean (if anchor (subseq rest 0 anchor) rest)))
       (cons "file" (normalize-relative-path base-file clean))))
    ((or (and (>= (length raw-target) 2) (string= raw-target "./" :end1 2))
         (and (>= (length raw-target) 3) (string= raw-target "../" :end1 3))
         (and (>= (length raw-target) 1) (char= (char raw-target 0) #\/)))
     (let* ((anchor (search "::" raw-target))
            (clean (if anchor (subseq raw-target 0 anchor) raw-target)))
       (cons "file" (normalize-relative-path base-file clean))))
    ((or (and (>= (length raw-target) 7) (string-equal raw-target "http://" :end1 7))
         (and (>= (length raw-target) 8) (string-equal raw-target "https://" :end1 8)))
     (cons "url" raw-target))
    (t nil)))

(defun extract-org-links (line &optional base-file)
  "Extract `((TYPE . TARGET) ...)' for all `[[...]]' Org links on LINE."
  (let ((pos 0)
        (len (length line))
        (out '()))
    (loop while (< pos len) do
      (let ((open (search "[[" line :start2 pos)))
        (unless open (return))
        (let ((close (search "]]" line :start2 (+ open 2))))
          (unless close (return))
          (let* ((inner (subseq line (+ open 2) close))
                 (sep (search "][" inner))
                 (raw (if sep (subseq inner 0 sep) inner))
                 (classified (classify-org-link raw base-file)))
            (when classified
              (push classified out)))
          (setf pos (+ close 2)))))
    (nreverse out)))

(defun begin-any-src-block-p (line)
  "Return true when LINE begins any `#+begin_src' Org source block."
  (let ((trimmed (trim-ws line)))
    (and (>= (length trimmed) 11)
         (string-equal trimmed "#+begin_src" :end1 11)
         (or (= (length trimmed) 11)
             (whitespace-char-p (char trimmed 11))))))

(defun begin-prolog-block-p (line)
  "Return true when LINE begins a `#+begin_src prolog' source block."
  (let ((trimmed (trim-ws line)))
    (and (>= (length trimmed) 18)
         (string-equal trimmed "#+begin_src" :end1 11)
         (horiz-ws-p (char trimmed 11))
         (let ((rest (trim-ws (subseq trimmed 12))))
           (or (string-equal rest "prolog")
               (and (> (length rest) 6)
                    (string-equal rest "prolog" :end1 6)
                    (whitespace-char-p (char rest 6))))))))

(defun end-src-block-p (line)
  "Return true when LINE ends an Org source block (`#+end_src')."
  (string-equal (trim-ws line) "#+end_src"))

(defun begin-comment-block-p (line)
  "Return true when LINE begins an Org comment block (`#+begin_comment')."
  (let ((trimmed (trim-ws line)))
    (and (>= (length trimmed) 15)
         (string-equal trimmed "#+begin_comment" :end1 15)
         (or (= (length trimmed) 15)
             (whitespace-char-p (char trimmed 15))))))

(defun end-comment-block-p (line)
  "Return true when LINE ends an Org comment block (`#+end_comment')."
  (string-equal (trim-ws line) "#+end_comment"))

(defun begin-example-block-p (line)
  "Return true when LINE begins an Org literal example block (`#+begin_example')."
  (let ((trimmed (trim-ws line)))
    (and (>= (length trimmed) 15)
         (string-equal trimmed "#+begin_example" :end1 15)
         (or (= (length trimmed) 15)
             (whitespace-char-p (char trimmed 15))))))

(defun end-example-block-p (line)
  "Return true when LINE ends an Org literal example block (`#+end_example')."
  (string-equal (trim-ws line) "#+end_example"))

(defun org-comment-line-p (line)
  "Return true when LINE is an ordinary Org comment (`#' alone or followed by whitespace)."
  (let ((trimmed (trim-ws line)))
    (and (plusp (length trimmed))
         (char= (char trimmed 0) #\#)
         (or (= (length trimmed) 1)
             (horiz-ws-p (char trimmed 1))))))

;;;; Pure Org document projector

(defstruct (org-heading-rec (:constructor make-org-heading-rec (file line level title todo tags)) (:copier nil))
  "Intermediate Org heading record prior to final ID resolution."
  (file "" :type string :read-only t)
  (line 0 :type fixnum :read-only t)
  (level 0 :type fixnum :read-only t)
  (title "" :type string :read-only t)
  (todo "" :type string :read-only t)
  (tags nil :type list :read-only t)
  (id nil :type (or null string))
  (parent-id nil :type (or null string))
  (props nil :type list)
  (links nil :type list)
  (timestamps nil :type list))

(defun finalize-heading-id (rec)
  (or (org-heading-rec-id rec)
      (setf (org-heading-rec-id rec)
            (format nil "~A#L~D" (org-heading-rec-file rec) (org-heading-rec-line rec)))))

(defun heading-record-facts (rec)
  "Emit base Prolog fact `pclause's for one finalized `org-heading-rec'."
  (let ((id (finalize-heading-id rec))
        (facts '())
        (seen-links (make-hash-table :test #'equal)))
    (push (make-pclause (make-pcompound "heading"
                                        (org-heading-rec-file rec)
                                        id
                                        (org-heading-rec-level rec)
                                        (org-heading-rec-title rec)
                                        (org-heading-rec-todo rec))
                        nil :source-line (org-heading-rec-line rec))
          facts)
    (when (org-heading-rec-parent-id rec)
      (push (make-pclause (make-pcompound "parent" id (org-heading-rec-parent-id rec))
                          nil :source-line (org-heading-rec-line rec))
            facts))
    (dolist (tg (org-heading-rec-tags rec))
      (push (make-pclause (make-pcompound "tag" id tg)
                          nil :source-line (org-heading-rec-line rec))
            facts))
    (dolist (pair (nreverse (copy-list (org-heading-rec-props rec))))
      (push (make-pclause (make-pcompound "prop" id (car pair) (cdr pair))
                          nil :source-line (org-heading-rec-line rec))
            facts))
    (dolist (pair (nreverse (copy-list (org-heading-rec-links rec))))
      (unless (gethash pair seen-links)
        (setf (gethash pair seen-links) t)
        (push (make-pclause (make-pcompound "link" id (car pair) (cdr pair))
                            nil :source-line (org-heading-rec-line rec))
              facts)))
    (dolist (pair (nreverse (copy-list (org-heading-rec-timestamps rec))))
      (push (make-pclause (make-pcompound "timestamp" id (car pair) (cdr pair))
                          nil :source-line (org-heading-rec-line rec))
            facts))
    (nreverse facts)))

(defun prescan-org-todo-directives (lines default-keywords)
  "Scan file-wide `#+TODO:'/`#+SEQ_TODO:' directives outside source/comment/example blocks
and COMMENT subtrees. Return `(VALUES KEYWORDS OPEN-STATES DONE-STATES)'."
  (let ((in-src nil) (in-comment nil) (in-example nil) (comment-level nil)
        (declared-kws '()) (open-states '()) (done-states '()))
    (dolist (line lines)
      (cond
        (in-comment (when (end-comment-block-p line) (setf in-comment nil)))
        (in-example (when (end-example-block-p line) (setf in-example nil)))
        (in-src (when (end-src-block-p line) (setf in-src nil)))
        (comment-level
         (let ((lvl (heading-stars line)))
           (when (and lvl (<= lvl comment-level))
             (setf comment-level nil)
             (multiple-value-bind (title _todo _tags)
                 (parse-heading-line line lvl (or declared-kws default-keywords))
               (declare (ignore _todo _tags))
               (when (commented-heading-title-p title) (setf comment-level lvl))))))
        ((begin-comment-block-p line) (setf in-comment t))
        ((begin-example-block-p line) (setf in-example t))
        ((begin-any-src-block-p line) (setf in-src t))
        (t
         (let ((lvl (heading-stars line)))
           (if lvl
               (multiple-value-bind (title _todo _tags)
                   (parse-heading-line line lvl (or declared-kws default-keywords))
                 (declare (ignore _todo _tags))
                 (when (commented-heading-title-p title) (setf comment-level lvl)))
               (multiple-value-bind (extra-kw open-kw done-kw) (parse-todo-directive line)
                 (when extra-kw
                   (dolist (kw extra-kw) (pushnew kw declared-kws :test #'string=))
                   (dolist (kw open-kw) (pushnew kw open-states :test #'string=))
                   (dolist (kw done-kw) (pushnew kw done-states :test #'string=)))))))))
    (values (or declared-kws (copy-list default-keywords)) open-states done-states)))

(defun collect-org-projection-facts (file headings custom-open-states custom-done-states)
  "Convert finalized HEADINGS and custom TODO state lists into base Prolog fact clauses."
  (let ((all-facts '())
        (idx 0))
    (dolist (st (nreverse custom-open-states))
      (push (make-pclause (make-pcompound "org_todo_state" file st "open") nil) all-facts))
    (dolist (st (nreverse custom-done-states))
      (push (make-pclause (make-pcompound "org_todo_state" file st "done") nil) all-facts))
    (dolist (rec (nreverse headings))
      (incf idx)
      (when (zerop (logand idx 127)) (checkpoint))
      (dolist (f (heading-record-facts rec)) (push f all-facts)))
    (nreverse all-facts)))

(defun project-org-text (file text &key (todo-keywords *default-todo-keywords*))
  "Project Org-mode TEXT from FILE into (VALUES FACT-CLAUSES PROLOG-BLOCKS).
PROLOG-BLOCKS is a list of `(:file FILE :line LINE :code STRING)' extracted from
`#+begin_src prolog' blocks."
  (check-type file string)
  (check-type text string)
  (let ((lines (split-lines text)))
    (multiple-value-bind (keywords custom-open-states custom-done-states)
        (prescan-org-todo-directives lines todo-keywords)
      (let ((headings '()) (stack '()) (current nil) (in-props nil)
            (in-prolog nil) (in-other-src nil) (in-comment nil) (in-example nil)
            (comment-subtree-level nil) (prolog-start-line 0) (prolog-lines '()) (blocks '()))
        (labels ((close-props ()
                   (setf in-props nil)
                   (when current
                     (finalize-heading-id current)
                     (when (and stack (eq (first stack) current))
                       (setf (org-heading-rec-id (first stack)) (org-heading-rec-id current)))))
                 (open-heading (line line-no lvl)
                   (multiple-value-bind (title todo tags) (parse-heading-line line lvl keywords)
                     (if (commented-heading-title-p title)
                         (setf comment-subtree-level lvl current nil)
                         (let ((rec (make-org-heading-rec file line-no lvl title todo tags)))
                           (dolist (lnk (extract-org-links title file))
                             (push lnk (org-heading-rec-links rec)))
                           (loop while (and stack (>= (org-heading-rec-level (first stack)) lvl))
                                 do (pop stack))
                           (when stack
                             (setf (org-heading-rec-parent-id rec) (finalize-heading-id (first stack))))
                           (push rec stack)
                           (push rec headings)
                           (setf current rec))))))
          (loop for line in lines for line-no from 1 do
            (cond
              (in-comment (when (end-comment-block-p line) (setf in-comment nil)))
              (in-example (when (end-example-block-p line) (setf in-example nil)))
              (comment-subtree-level
               (let ((lvl (heading-stars line)))
                 (when (and lvl (<= lvl comment-subtree-level))
                   (setf comment-subtree-level nil)
                   (open-heading line line-no lvl))))
              (in-prolog
               (if (end-src-block-p line)
                   (progn
                     (push (list :file file :line prolog-start-line
                                 :code (format nil "~{~A~^~%~}" (nreverse prolog-lines)))
                           blocks)
                     (setf in-prolog nil prolog-lines nil))
                   (push line prolog-lines)))
              (in-other-src (when (end-src-block-p line) (setf in-other-src nil)))
              ((begin-comment-block-p line) (setf in-comment t))
              ((begin-example-block-p line) (setf in-example t))
              ((begin-prolog-block-p line) (setf in-prolog t prolog-start-line (1+ line-no) prolog-lines nil))
              ((begin-any-src-block-p line) (setf in-other-src t))
              (in-props
               (cond
                 ((string-equal (trim-ws line) ":END:") (close-props))
                 ((heading-stars line) (close-props) (open-heading line line-no (heading-stars line)))
                 (current
                  (multiple-value-bind (k v) (parse-property-line line)
                    (when k
                      (when (and (string= k "ID") (plusp (length v)))
                        (setf (org-heading-rec-id current) v))
                      (push (cons k v) (org-heading-rec-props current)))))))
              (t
               (let ((lvl (heading-stars line)))
                 (cond
                   (lvl (open-heading line line-no lvl))
                   (current
                    (cond
                      ((string-equal (trim-ws line) ":PROPERTIES:") (setf in-props t))
                      ((org-comment-line-p line) nil)
                      (t
                       (dolist (ts (extract-planning-timestamps line))
                         (push ts (org-heading-rec-timestamps current)))
                       (dolist (lnk (extract-org-links line file))
                         (push lnk (org-heading-rec-links current))))))))))))
        (values (collect-org-projection-facts file headings custom-open-states custom-done-states)
                (nreverse blocks))))))

;;;; Incremental content-hash workspace cache

(defstruct (cached-org-file (:constructor make-cached-org-file (hash facts blocks)) (:copier nil))
  "Cached Org projection keyed by content SHA-256."
  (hash "" :type string :read-only t)
  (facts nil :type list :read-only t)
  (blocks nil :type list :read-only t))

(defvar *org-cache-lock* (sb-thread:make-mutex :name "prolog-org-cache"))
(defvar *org-projection-cache* (make-hash-table :test #'equal)
  "Map from `(WORKSPACE-ID REL-PATH HASH)' to `cached-org-file'.")
(defvar *org-latest-hash* (make-hash-table :test #'equal)
  "Map from `(WORKSPACE-ID . REL-PATH)' to latest cached hash for incremental eviction.")
(defvar *org-cached-facts-count* 0
  "Approximate total facts retained in `*org-projection-cache*'.")
(defparameter *max-org-cached-facts* 250000
  "Maximum total facts retained across `*org-projection-cache*'.")

(defvar *program-cache* (make-hash-table :test #'equal)
  "Bounded cache of compiled `pprogram' instances keyed by workspace/rules signature.")
(defvar *program-cache-lru* '()
  "Recency-ordered keys in `*program-cache*' (most recent first, protected by `*org-cache-lock*').")
(defvar *parsed-prelude-cache* nil
  "Cached `(CLAUSES . TABLED)' for `*default-lispm-prelude-source*'.")

(defun clear-prolog-caches ()
  "Clear cached Org-to-Prolog projections and compiled programs."
  (sb-thread:with-mutex (*org-cache-lock*)
    (clrhash *org-projection-cache*)
    (clrhash *org-latest-hash*)
    (setf *org-cached-facts-count* 0)
    (clrhash *program-cache*)
    (setf *program-cache-lru* nil))
  t)

(pushnew 'clear-prolog-caches *cache-clearers*)

(defparameter *max-org-file-bytes* (* 16 1024 1024)
  "Maximum Org file size in bytes read by the Prolog projector.")

(defun read-utf8-file-text (path)
  "Read file at PATH as UTF-8 text and return (VALUES TEXT SHA256-HEX)."
  (multiple-value-bind (octets stamp truncated)
      (read-file-octets path *max-org-file-bytes*)
    (declare (ignore stamp))
    (unless octets
      (signal-prolog-error "Cannot read Org file: ~A" path))
    (when truncated
      (signal-prolog-error "Org file exceeds ~D bytes limit: ~A" *max-org-file-bytes* path))
    (let ((hash (sha256-hex octets))
          (text (octets-text octets 0 (length octets))))
      (values text hash))))

(defun project-one-file-spec (workspace spec)
  "Project or retrieve cached Org file SPEC for WORKSPACE.
SPEC may be a pathname string or a plist `(:path REL :abs-path ABS :hash H :text TEXT)'.
Return (VALUES FACTS BLOCKS)."
  (let* ((rel (if (stringp spec) spec (or (getf spec :path) (getf spec :abs-path))))
         (abs (if (stringp spec) spec (or (getf spec :abs-path) (getf spec :path))))
         (given-hash (when (listp spec) (getf spec :hash)))
         (given-text (when (listp spec) (getf spec :text)))
         (ws (or workspace :default)))
    (unless (stringp rel)
      (signal-prolog-error "Org file spec requires :path string: ~S" spec))
    ;; Fast path: caller provided content hash without text -> content-addressed cache lookup
    (when (and (stringp given-hash) (null given-text))
      (let ((hit (sb-thread:with-mutex (*org-cache-lock*)
                   (gethash (list ws rel given-hash) *org-projection-cache*))))
        (when hit
          (return-from project-one-file-spec
            (values (cached-org-file-facts hit) (cached-org-file-blocks hit))))
        ;; Cache miss for hash-only reference without explicit :abs-path: reject so client resends text.
        (unless (and (listp spec) (stringp (getf spec :abs-path)))
          (signal-prolog-error "Cache miss for hash-only Org file ~A (hash ~A); resend :text"
                               rel given-hash))))
    ;; Obtain text and verified content hash
    (multiple-value-bind (text hash)
        (if (stringp given-text)
            (let ((computed (sha256-hex (sb-ext:string-to-octets given-text :external-format :utf-8))))
              (when (and (stringp given-hash) (not (string= computed given-hash)))
                (signal-prolog-error "Inline Org text hash mismatch for ~A (expected ~A, got ~A)"
                                     rel given-hash computed))
              (values given-text computed))
            (if (and (stringp abs) (probe-file abs))
                (multiple-value-bind (disk-text disk-hash) (read-utf8-file-text abs)
                  (when (and (stringp given-hash) (not (string= disk-hash given-hash)))
                    (signal-prolog-error "Org file hash mismatch for ~A (expected ~A, got ~A)"
                                         rel given-hash disk-hash))
                  (values disk-text disk-hash))
                (signal-prolog-error "Missing text or unreadable Org file for ~A (hash ~A)"
                                     rel given-hash)))
      ;; Check content-addressed cache after computing verified hash
      (let* ((cache-key (list ws rel hash))
             (hit (sb-thread:with-mutex (*org-cache-lock*)
                    (gethash cache-key *org-projection-cache*))))
        (when hit
          (return-from project-one-file-spec
            (values (cached-org-file-facts hit) (cached-org-file-blocks hit))))
        (multiple-value-bind (facts blocks) (project-org-text rel text)
          (let ((fcount (length facts))
                (path-key (cons ws rel)))
            (sb-thread:with-mutex (*org-cache-lock*)
              ;; Re-check under lock to avoid double-counting concurrent fills.
              (let ((existing (gethash cache-key *org-projection-cache*)))
                (when existing
                  (return-from project-one-file-spec
                    (values (cached-org-file-facts existing)
                            (cached-org-file-blocks existing)))))
              ;; Evict obsolete version for this path to bound retained memory.
              (let ((old-hash (gethash path-key *org-latest-hash*)))
                (when (and old-hash (not (string= old-hash hash)))
                  (let* ((old-key (list ws rel old-hash))
                         (old-entry (gethash old-key *org-projection-cache*)))
                    (when old-entry
                      (decf *org-cached-facts-count* (length (cached-org-file-facts old-entry)))
                      (remhash old-key *org-projection-cache*)))))
              ;; Skip retaining projections that exceed the total fact budget on their own.
              (when (<= fcount *max-org-cached-facts*)
                (when (or (>= (hash-table-count *org-projection-cache*) 512)
                          (> (+ *org-cached-facts-count* fcount) *max-org-cached-facts*))
                  (clrhash *org-projection-cache*)
                  (clrhash *org-latest-hash*)
                  (setf *org-cached-facts-count* 0))
                (setf (gethash cache-key *org-projection-cache*)
                      (make-cached-org-file hash facts blocks)
                      (gethash path-key *org-latest-hash*) hash)
                (incf *org-cached-facts-count* fcount))))
          (values facts blocks))))))

(defun validate-org-workspace (files &key (workspace :default))
  "Validate all Org file specs in FILES for WORKSPACE without aggregating fact lists.
Ensures hash-only entries exist in cache and inline text hashes match."
  (dolist (spec files)
    (checkpoint)
    (project-one-file-spec workspace spec))
  t)

(defun project-org-workspace (files &key (workspace :default))
  "Incrementally project all Org file specs in FILES for WORKSPACE.
Return (VALUES ALL-FACTS ALL-BLOCKS)."
  (let ((all-facts '())
        (all-blocks '()))
    (dolist (spec files)
      (checkpoint)
      (multiple-value-bind (facts blocks) (project-one-file-spec workspace spec)
        (dolist (f facts) (push f all-facts))
        (dolist (b blocks) (push b all-blocks))))
    (values (nreverse all-facts) (nreverse all-blocks))))

;;;; Merkle diff -> file_changed(Path) bridge

(defun project-merkle-changes (&key changed-files merkle)
  "Build `file_changed(Path)' fact clauses from CHANGED-FILES and/or MERKLE diff spec.
MERKLE is a plist `(:store DIR :old-commit OID :new-commit OID :old-tree OID :new-tree OID :root DIR)'."
  (let ((paths '())
        (seen (make-hash-table :test #'equal)))
    (flet ((add-path (p)
             (when (and (stringp p) (plusp (length p)) (not (gethash p seen)))
               (setf (gethash p seen) t)
               (push p paths))))
      (dolist (p changed-files) (add-path p))
      (when merkle
        (destructuring-bind (&key store old-commit new-commit old-tree new-tree root ignore) merkle
          (unless (and (stringp store) (plusp (length store)))
            (signal-prolog-error "Merkle bridge requires non-empty :store"))
          (handler-case
              (let* ((st (open-merkle-store store))
                     (ot (or old-tree
                             (and old-commit (merkle-commit-tree-oid (get-commit st old-commit)))))
                     (nt (or new-tree
                             (and new-commit (merkle-commit-tree-oid (get-commit st new-commit)))
                             (and root (nth-value 0 (snapshot-directory st root :ignore ignore))))))
                (when (or ot nt)
                  (dolist (change (diff-trees st ot nt :unified nil))
                    (add-path (getf change :path)))))
            (merkle-error (e)
              (signal-prolog-error "Merkle bridge error: ~A" e))))))
    (mapcar (lambda (p) (make-pclause (make-pcompound "file_changed" p) nil))
            (nreverse paths))))

;;;; Standard LispM prelude rules

(defparameter *default-lispm-prelude-source*
  "
:- table depends_trans/2.
:- table linked_file/2.

open_todo_state('TODO').
open_todo_state('NEXT').
open_todo_state('BLOCKED').
open_todo_state('WAITING').
open_todo_state('IN-PROGRESS').

blocked_todo_state('BLOCKED').
blocked_todo_state('WAITING').

open_todo_state(File, State) :-
    org_todo_state(File, State, 'open').
open_todo_state(File, State) :-
    \\+ org_todo_state(File, _, 'open'),
    \\+ org_todo_state(File, _, 'done'),
    open_todo_state(State).

actionable_todo_state(File, State) :-
    open_todo_state(File, State),
    \\+ blocked_todo_state(State).

task_depends(Id, Dep) :-
    prop(Id, 'DEPENDS', Raw),
    split_tokens(Raw, Deps),
    member(Dep, Deps).
task_depends(Id, Dep) :-
    prop(Id, 'DEPENDS_ON', Raw),
    split_tokens(Raw, Deps),
    member(Dep, Deps).

depends_trans(A, B) :- task_depends(A, B).
depends_trans(A, B) :- depends_trans(A, C), task_depends(C, B).

dep_cycle(Id) :- depends_trans(Id, Id).

blocked_by_open_dep(Id) :-
    depends_trans(Id, Dep),
    heading(DepFile, Dep, _, _, State),
    open_todo_state(DepFile, State).

actionable_task(File, Id, Title) :-
    heading(File, Id, _, Title, State),
    actionable_todo_state(File, State),
    \\+ dep_cycle(Id),
    \\+ blocked_by_open_dep(Id).

linked_file(Id, Path) :- link(Id, file, Path).
linked_file(Id, Path) :- link(Id, id, Other), linked_file(Other, Path).
linked_file(Id, Path) :- task_depends(Id, Other), linked_file(Other, Path).

stale_node(File, Id, Title, Path) :-
    heading(File, Id, _, Title, _),
    linked_file(Id, Path),
    file_changed(Path).

agent_claim(Id, Agent, Workspace) :-
    prop(Id, 'OWNER', Agent),
    prop(Id, 'WORKSPACE', Workspace).

workspace_conflict(Workspace, Agent1, Id1, Agent2, Id2) :-
    agent_claim(Id1, Agent1, Workspace),
    agent_claim(Id2, Agent2, Workspace),
    Agent1 @< Agent2.

waiting_approval(TaskId, ApprovalId) :-
    prop(TaskId, 'APPROVAL', ApprovalId),
    heading(AppFile, ApprovalId, _, _, State),
    open_todo_state(AppFile, State).
"
  "Built-in LispM relational rule prelude for actionable tasks, staleness, and conflicts.")

(defun default-lispm-prelude ()
  "Return the standard LispM Prolog rule prelude source string."
  *default-lispm-prelude-source*)

(defun parsed-default-prelude ()
  "Return cached `(CLAUSES . TABLED-SPECS)' for the standard LispM prelude."
  (or *parsed-prelude-cache*
      (let ((counter (make-array 1 :element-type 'fixnum :initial-element 0)))
        (multiple-value-bind (pcls pdirs)
            (parse-prolog-program *default-lispm-prelude-source* counter)
          (let ((tlist (loop for d in pdirs
                             when (eq (first d) :table)
                               collect (list (second d) (third d)))))
            (setf *parsed-prelude-cache* (cons pcls tlist)))))))
