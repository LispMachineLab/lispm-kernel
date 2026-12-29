;;;; parser.lisp --- Lightweight ISO Prolog lexer and precedence-climbing parser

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

;;; Standard ISO Prolog subset parser for `#+begin_src prolog' blocks and LLM
;;; queries: clauses (`head :- body.'), directives (`:- table p/n.'), lists
;;; (`[a, b]', `[H|T]'), cut (`!'), negation (`\+'), arithmetic (`is'), and
;;; comparison operators.

(in-package #:lispm-kernel/prolog)

;;;; Lexer

(defstruct (ptoken (:constructor make-ptoken (kind value line column)) (:copier nil))
  "One lexical token with 1-based LINE and COLUMN."
  (kind :eof :type keyword :read-only t)
  (value nil :read-only t)
  (line 1 :type fixnum :read-only t)
  (column 1 :type fixnum :read-only t))

(defun ident-char-p (ch)
  (or (alpha-char-p ch) (digit-char-p ch) (char= ch #\_)))

(defun whitespace-char-p (ch)
  (member ch '(#\Space #\Tab #\Return #\Newline #\Page)))

(defun tokenize-prolog (text)
  "Tokenize ISO Prolog TEXT into a vector of `ptoken' ending with `:eof'."
  (let ((len (length text))
        (pos 0)
        (line 1)
        (col 1)
        (tokens (make-array 64 :adjustable t :fill-pointer 0)))
    (labels ((peek (&optional (offset 0))
               (let ((i (+ pos offset)))
                 (when (< i len) (char text i))))
             (advance ()
               (let ((ch (char text pos)))
                 (incf pos)
                 (if (char= ch #\Newline)
                     (progn (incf line) (setf col 1))
                     (incf col))
                 ch))
             (emit-tok (kind val l c)
               (vector-push-extend (make-ptoken kind val l c) tokens))
             (skip-ws-and-comments ()
               (loop
                 (let ((ch (peek)))
                   (cond
                     ((null ch) (return))
                     ((whitespace-char-p ch) (advance))
                     ((char= ch #\%)
                      (loop while (and (peek) (not (char= (peek) #\Newline)))
                            do (advance)))
                     ((and (char= ch #\/) (eql (peek 1) #\*))
                      (let ((sl line) (sc col))
                        (advance) (advance)
                        (loop
                          (cond
                            ((null (peek))
                             (signal-syntax-error sl sc "Unterminated /* block comment"))
                            ((and (char= (peek) #\*) (eql (peek 1) #\/))
                             (advance) (advance) (return))
                            (t (advance))))))
                     (t (return))))))
             (read-quoted (quote-char kind)
               (let ((sl line) (sc col) (out (make-string-output-stream)))
                 (advance)
                 (loop
                   (let ((ch (peek)))
                     (cond
                       ((null ch)
                        (signal-syntax-error sl sc "Unterminated quoted literal"))
                       ((char= ch quote-char)
                        (advance)
                        (if (and (char= quote-char #\') (eql (peek) #\'))
                            (progn (advance) (write-char #\' out))
                            (progn
                              (emit-tok kind (get-output-stream-string out) sl sc)
                              (return))))
                       ((char= ch #\\)
                        (advance)
                        (let ((esc (peek)))
                          (unless esc
                            (signal-syntax-error sl sc "Trailing backslash in literal"))
                          (advance)
                          (write-char (case esc
                                        (#\n #\Newline)
                                        (#\t #\Tab)
                                        (#\r #\Return)
                                        (t esc))
                                      out)))
                       (t (write-char (advance) out)))))))
             (read-number ()
               (let ((sl line) (sc col) (start pos))
                 (loop while (and (peek) (digit-char-p (peek))) do (advance))
                 (emit-tok :int (parse-integer text :start start :end pos) sl sc)))
             (read-ident ()
               (let ((sl line) (sc col) (start pos) (first-ch (peek)))
                 (loop while (and (peek) (ident-char-p (peek))) do (advance))
                 (let ((word (subseq text start pos)))
                   (if (or (upper-case-p first-ch) (char= first-ch #\_))
                       (emit-tok :var word sl sc)
                       (emit-tok :atom word sl sc)))))
             (read-operator ()
               (let ((sl line) (sc col) (c0 (peek)) (c1 (peek 1)) (c2 (peek 2)))
                 (cond
                   ;; 3-char operators
                   ((and (eql c0 #\=) (eql c1 #\:) (eql c2 #\=))
                    (advance) (advance) (advance) (emit-tok :op "=:=" sl sc))
                   ((and (eql c0 #\=) (eql c1 #\\) (eql c2 #\=))
                    (advance) (advance) (advance) (emit-tok :op "=\\=" sl sc))
                   ((and (eql c0 #\\) (eql c1 #\=) (eql c2 #\=))
                    (advance) (advance) (advance) (emit-tok :op "\\==" sl sc))
                   ((and (eql c0 #\@) (eql c1 #\=) (eql c2 #\<))
                    (advance) (advance) (advance) (emit-tok :op "@=<" sl sc))
                   ((and (eql c0 #\@) (eql c1 #\>) (eql c2 #\=))
                    (advance) (advance) (advance) (emit-tok :op "@>=" sl sc))
                   ;; 2-char operators
                   ((and (eql c0 #\:) (eql c1 #\-))
                    (advance) (advance) (emit-tok :op ":-" sl sc))
                   ((and (eql c0 #\-) (eql c1 #\>))
                    (advance) (advance) (emit-tok :op "->" sl sc))
                   ((and (eql c0 #\\) (eql c1 #\+))
                    (advance) (advance) (emit-tok :op "\\+" sl sc))
                   ((and (eql c0 #\\) (eql c1 #\=))
                    (advance) (advance) (emit-tok :op "\\=" sl sc))
                   ((and (eql c0 #\=) (eql c1 #\=))
                    (advance) (advance) (emit-tok :op "==" sl sc))
                   ((and (eql c0 #\=) (eql c1 #\<))
                    (advance) (advance) (emit-tok :op "=<" sl sc))
                   ((and (eql c0 #\>) (eql c1 #\=))
                    (advance) (advance) (emit-tok :op ">=" sl sc))
                   ((and (eql c0 #\@) (eql c1 #\<))
                    (advance) (advance) (emit-tok :op "@<" sl sc))
                   ((and (eql c0 #\@) (eql c1 #\>))
                    (advance) (advance) (emit-tok :op "@>" sl sc))
                   ((and (eql c0 #\/) (eql c1 #\/))
                    (advance) (advance) (emit-tok :op "//" sl sc))
                   ;; Single-char punctuation & operators
                   ((char= c0 #\.)
                    (advance)
                    (if (or (null (peek))
                            (whitespace-char-p (peek))
                            (char= (peek) #\%)
                            (and (eql (peek) #\/) (eql (peek 1) #\*)))
                        (emit-tok :dot "." sl sc)
                        (emit-tok :op "." sl sc)))
                   ((member c0 '(#\( #\) #\[ #\] #\| #\, #\; #\!))
                    (advance)
                    (emit-tok (ecase c0
                                (#\( :lparen) (#\) :rparen)
                                (#\[ :lbrack) (#\] :rbrack)
                                (#\| :bar) (#\, :comma)
                                (#\; :semi) (#\! :cut))
                              (string c0) sl sc))
                   ((member c0 '(#\= #\< #\> #\+ #\- #\* #\/))
                    (advance)
                    (emit-tok :op (string c0) sl sc))
                   (t
                    (signal-syntax-error sl sc "Unexpected character ~S" c0))))))
      (loop
        (skip-ws-and-comments)
        (let ((ch (peek)))
          (cond
            ((null ch)
             (emit-tok :eof nil line col)
             (return tokens))
            ((char= ch #\') (read-quoted #\' :qatom))
            ((char= ch #\") (read-quoted #\" :string))
            ((digit-char-p ch) (read-number))
            ((or (alpha-char-p ch) (char= ch #\_)) (read-ident))
            (t (read-operator))))))))

;;;; Parser state & precedence table

(defparameter *max-parser-nesting* 256
  "Maximum recursive parser nesting depth to prevent native control-stack overflow.")

(defstruct (pparser (:constructor make-pparser (tokens counter)) (:copier nil))
  "Recursive-descent + precedence-climbing parser state."
  (tokens #() :type vector :read-only t)
  (pos 0 :type fixnum)
  (depth 0 :type fixnum)
  (counter nil :read-only t)
  (var-table (make-hash-table :test #'equal)))

(defun p-peek (p &optional (offset 0))
  (let ((i (+ (pparser-pos p) offset))
        (toks (pparser-tokens p)))
    (if (< i (length toks))
        (aref toks i)
        (aref toks (1- (length toks))))))

(defun p-next (p)
  (prog1 (p-peek p)
    (when (< (pparser-pos p) (1- (length (pparser-tokens p))))
      (incf (pparser-pos p)))))

(defun p-expect (p kind &optional value)
  (let ((tok (p-peek p)))
    (unless (and (eq (ptoken-kind tok) kind)
                 (or (null value) (equal (ptoken-value tok) value)))
      (signal-syntax-error (ptoken-line tok) (ptoken-column tok)
                           "Expected ~A~@[ ~S~], got ~A (~S)"
                           kind value (ptoken-kind tok) (ptoken-value tok)))
    (p-next p)))

(defun infix-op-info (tok)
  "Return (VALUES OP-NAME PREC ASSOC) for infix operator TOK, or NIL.
ASSOC is `:xfy' (right-assoc), `:yfx' (left-assoc), or `:xfx' (non-assoc)."
  (case (ptoken-kind tok)
    (:semi (values ";" 1100 :xfy))
    (:comma (values "," 1000 :xfy))
    ((:op :atom)
     (let ((v (ptoken-value tok)))
       (cond
         ((string= v ":-") (values ":-" 1200 :xfx))
         ((string= v "->") (values "->" 1050 :xfy))
         ((member v '("=" "\\=" "==" "\\==" "is" "=:=" "=\\=" "<" "=<" ">" ">="
                      "@<" "@=<" "@>" "@>=")
                  :test #'string=)
          (values v 700 :xfx))
         ((member v '("+" "-") :test #'string=)
          (values v 500 :yfx))
         ((member v '("*" "//" "/" "mod" "rem") :test #'string=)
          (values v 400 :yfx))
         (t nil))))
    (t nil)))

(defun parse-term (p &optional (max-prec 1200))
  "Parse a Prolog term with precedence <= MAX-PREC under `*max-parser-nesting*'."
  (when (>= (pparser-depth p) *max-parser-nesting*)
    (let ((tok (p-peek p)))
      (signal-syntax-error (ptoken-line tok) (ptoken-column tok)
                           "Prolog term nesting exceeds limit (~D)" *max-parser-nesting*)))
  (incf (pparser-depth p))
  (unwind-protect
       (let ((lhs (parse-prefix p max-prec))
             (lhs-prec 0))
         (loop
           (let ((tok (p-peek p)))
             (multiple-value-bind (op prec assoc) (infix-op-info tok)
               (when (or (null op) (> prec max-prec))
                 (return lhs))
               (when (and (eq assoc :xfx) (>= lhs-prec prec))
                 (signal-syntax-error (ptoken-line tok) (ptoken-column tok)
                                      "Non-associative operator ~A cannot be chained" op))
               (p-next p)
               (let* ((rhs-max (if (eq assoc :xfy) prec (1- prec)))
                      (rhs (parse-term p rhs-max)))
                 (setf lhs (make-pcompound op lhs rhs)
                       lhs-prec prec))))))
    (decf (pparser-depth p))))

(defun parse-prefix (p max-prec)
  "Parse prefix operators (`\\+', unary `-', `:-') or a primary term."
  (let ((tok (p-peek p)))
    (cond
      ((and (eq (ptoken-kind tok) :op) (string= (ptoken-value tok) "\\+") (<= 900 max-prec))
       (p-next p)
       (make-pcompound "\\+" (parse-term p 900)))
      ((and (eq (ptoken-kind tok) :op) (string= (ptoken-value tok) "-") (<= 200 max-prec))
       (p-next p)
       (let ((next (p-peek p)))
         (if (eq (ptoken-kind next) :int)
             (progn (p-next p) (- (ptoken-value next)))
             (make-pcompound "-" (parse-term p 200)))))
      ((and (eq (ptoken-kind tok) :op) (string= (ptoken-value tok) ":-") (<= 1200 max-prec))
       (p-next p)
       (make-pcompound ":-" (parse-term p 1200)))
      ((and (eq (ptoken-kind tok) :atom)
            (string= (ptoken-value tok) "table")
            (<= 1150 max-prec)
            (not (eq (ptoken-kind (p-peek p 1)) :lparen)))
       (p-next p)
       (make-pcompound "table" (parse-term p 1150)))
      (t (parse-primary p)))))

(defun parse-primary (p)
  "Parse an atom, compound, integer, string, variable, cut, list, or parenthesized term."
  (let ((tok (p-peek p)))
    (case (ptoken-kind tok)
      (:int (p-next p) (ptoken-value tok))
      (:string (p-next p) (ptoken-value tok))
      (:cut (p-next p) "!")
      (:var
       (p-next p)
       (let ((name (ptoken-value tok)))
         (if (string= name "_")
             (make-pvar (pparser-counter p) "_")
             (or (gethash name (pparser-var-table p))
                 (setf (gethash name (pparser-var-table p))
                       (make-pvar (pparser-counter p) name))))))
      ((:atom :qatom)
       (p-next p)
       (let ((name (ptoken-value tok)))
         (if (eq (ptoken-kind (p-peek p)) :lparen)
             (parse-compound-args p name)
             name)))
      (:lparen
       (p-next p)
       (let ((inner (parse-term p 1200)))
         (p-expect p :rparen)
         inner))
      (:lbrack (parse-list p))
      (t (signal-syntax-error (ptoken-line tok) (ptoken-column tok)
                              "Unexpected token ~A (~S) in term"
                              (ptoken-kind tok) (ptoken-value tok))))))

(defun parse-compound-args (p functor)
  "Parse `(arg1, arg2, ...)' following FUNCTOR."
  (p-expect p :lparen)
  (let ((args '()))
    (unless (eq (ptoken-kind (p-peek p)) :rparen)
      (loop
        (push (parse-term p 999) args)
        (if (eq (ptoken-kind (p-peek p)) :comma)
            (p-next p)
            (return))))
    (p-expect p :rparen)
    (make-pcompound-vec functor (coerce (nreverse args) 'simple-vector))))

(defun parse-list (p)
  "Parse `[a, b]' or `[H|T]' or `[]'."
  (p-expect p :lbrack)
  (when (eq (ptoken-kind (p-peek p)) :rbrack)
    (p-next p)
    (return-from parse-list *nil-term*))
  (let ((items '())
        (tail *nil-term*))
    (loop
      (push (parse-term p 999) items)
      (cond
        ((eq (ptoken-kind (p-peek p)) :comma)
         (p-next p))
        ((eq (ptoken-kind (p-peek p)) :bar)
         (p-next p)
         (setf tail (parse-term p 999))
         (return))
        (t (return))))
    (p-expect p :rbrack)
    (plist-from-lisp (nreverse items) tail)))

;;;; Clause & query entrypoints

(defun flatten-conjunction (term)
  "Flatten nested `,'/2 conjunction TERM into a proper list of goal terms."
  (if (and (pcompound-p term)
           (= (pcompound-arity term) 2)
           (string= (pcompound-functor term) ","))
      (nconc (flatten-conjunction (svref (pcompound-args term) 0))
             (flatten-conjunction (svref (pcompound-args term) 1)))
      (list term)))

(defun parse-table-spec (spec-term line col)
  "Parse `pred/arity' or `(p1/n1, p2/n2)' from a `:- table ...' directive."
  (let ((specs (flatten-conjunction spec-term))
        (out '()))
    (dolist (s specs (nreverse out))
      (unless (and (pcompound-p s)
                   (= (pcompound-arity s) 2)
                   (string= (pcompound-functor s) "/")
                   (stringp (svref (pcompound-args s) 0))
                   (integerp (svref (pcompound-args s) 1))
                   (>= (svref (pcompound-args s) 1) 0))
        (signal-syntax-error line col "Invalid table directive spec: ~A" (term-to-string s)))
      (push (list :table (svref (pcompound-args s) 0) (svref (pcompound-args s) 1)) out))))

(defun parse-prolog-program (text &optional (counter (make-array 1 :element-type 'fixnum :initial-element 0)))
  "Parse ISO Prolog program TEXT into (VALUES CLAUSES DIRECTIVES)."
  (check-type text string)
  (let ((p (make-pparser (tokenize-prolog text) counter))
        (clauses '())
        (directives '()))
    (loop while (not (eq (ptoken-kind (p-peek p)) :eof)) do
      (clrhash (pparser-var-table p))
      (let* ((start-tok (p-peek p))
             (line (ptoken-line start-tok))
             (col (ptoken-column start-tok))
             (term (parse-term p 1200)))
        (p-expect p :dot)
        (cond
          ;; Directive: :- table p/n.
          ((and (pcompound-p term)
                (= (pcompound-arity term) 1)
                (string= (pcompound-functor term) ":-"))
           (let ((body (svref (pcompound-args term) 0)))
             (if (and (pcompound-p body)
                      (= (pcompound-arity body) 1)
                      (string= (pcompound-functor body) "table"))
                 (dolist (d (parse-table-spec (svref (pcompound-args body) 0) line col))
                   (push d directives))
                 (if (and (stringp body) (string= body "table"))
                     (signal-syntax-error line col "Directive :- table requires pred/arity")
                     (push (list :directive body line) directives)))))
          ;; Rule: Head :- Body.
          ((and (pcompound-p term)
                (= (pcompound-arity term) 2)
                (string= (pcompound-functor term) ":-"))
           (let ((head (svref (pcompound-args term) 0))
                 (body (svref (pcompound-args term) 1)))
             (unless (term-pred-key head)
               (signal-syntax-error line col "Clause head must be callable: ~A" (term-to-string head)))
             (push (make-pclause head (flatten-conjunction body) :source-line line) clauses)))
          ;; Unit fact: Head.
          (t
           (unless (term-pred-key term)
             (signal-syntax-error line col "Fact must be callable: ~A" (term-to-string term)))
           (push (make-pclause term nil :source-line line) clauses)))))
    (values (nreverse clauses) (nreverse directives))))

(defun parse-prolog-query (text &optional (counter (make-array 1 :element-type 'fixnum :initial-element 0)))
  "Parse ISO Prolog query TEXT into (VALUES GOALS NAMED-VAR-ALIST).
A trailing `.' is optional."
  (check-type text string)
  (let ((p (make-pparser (tokenize-prolog text) counter)))
    (when (eq (ptoken-kind (p-peek p)) :eof)
      (signal-syntax-error 1 1 "Query cannot be empty"))
    (let ((term (parse-term p 1200)))
      (when (eq (ptoken-kind (p-peek p)) :dot)
        (p-next p))
      (unless (eq (ptoken-kind (p-peek p)) :eof)
        (let ((tok (p-peek p)))
          (signal-syntax-error (ptoken-line tok) (ptoken-column tok)
                               "Unexpected trailing token ~A (~S) in query"
                               (ptoken-kind tok) (ptoken-value tok))))
      (let ((vars '()))
        (maphash (lambda (name var)
                   (unless (string= name "_")
                     (push (cons name var) vars)))
                 (pparser-var-table p))
        (values (flatten-conjunction term)
                (sort vars #'string< :key #'car))))))
