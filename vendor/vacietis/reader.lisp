;;;; vendor/vacietis/reader.lisp
;;;; Vendored & remodeled from vsedach/Vacietis (compiler/reader.lisp)
;;;; Original copyright (C) 2010, 2011, 2012 Vladimir Sedach <vsedach@gmail.com>
;;;; Licensed under the LLGPL (see vendor/vacietis/LICENSE).
;;;;
;;;; Decoupled from Quicklisp, named-readtables, cl-ppcre, cl-fad, and anaphora.
;;;; Uses a plain ANSI CL readtable (*c-readtable*) bound locally during parsing,
;;;; supports gcc -E -P preprocessed .i files as default input while retaining
;;;; standalone read-c-macro support for macro-only C files, and emits structured
;;;; C89/C99 AST forms ready for direct lowering into CANTO Layer-6 MiniSurface.

(in-package #:vacietis)

;;; ===========================================================================
;;; 1. Plain ANSI CL Readtable & Error Reporting
;;; ===========================================================================

(defparameter *c-readtable* (copy-readtable nil)
  "Plain ANSI CL readtable bound locally during C tokenization/parsing.")

(defvar %in nil)
(defvar *c-file* nil)
(defvar *line-number* 1)

(define-condition c-reader-error (error)
  ((c-file      :reader c-file      :initform *c-file*)
   (line-number :reader line-number :initform *line-number*)
   (msg         :reader msg         :initarg  :msg))
  (:report (lambda (condition stream)
             (write-string (msg condition) stream))))

(defun read-error (msg &rest args)
  (error (make-condition
          'c-reader-error
          :msg (format nil "Error reading C stream~@[ from ~A~]~@[ at line ~D~]: ~?"
                       *c-file* *line-number* msg args))))

;;; ===========================================================================
;;; 2. Token Representation & Pure ANSI CL C Lexer (with read-c-macro)
;;; ===========================================================================

(defstruct ctok
  kind  ; :ident :int :float :str :char :op :eof
  val   ; string or integer
  line
  (ty nil)) ; optional integer literal type keyword (:i32 :u32 :i64 :u64)

(defparameter *multi-char-ops*
  '("..." "<<=" ">>="
    "+=" "-=" "*=" "/=" "%=" "&=" "^=" "|="
    "==" "!=" "<=" ">=" "&&" "||" "<<" ">>" "++" "--" "->"))

(defun c-ident-start-p (ch)
  (and ch (or (alpha-char-p ch) (char= ch #\_) (char= ch #\$))))

(defun c-ident-char-p (ch)
  (and ch (or (alphanumericp ch) (char= ch #\_) (char= ch #\$))))

(defun c-hex-digit-p (ch)
  (and ch (or (digit-char-p ch 16))))

(defun c-octal-digit-p (ch)
  (and ch (char<= #\0 ch #\7)))

(defun c-ws-p (ch)
  (and ch (member ch '(#\Space #\Tab #\Return #\Page #\Vt))))

(defun make-char-buf ()
  (make-array 16 :element-type 'character :adjustable t :fill-pointer 0))

(defun c-read-char ()
  (let ((c (read-char %in nil nil)))
    (when (eql c #\Newline)
      (incf *line-number*))
    c))

(defun c-unread-char (c)
  (when c
    (when (eql c #\Newline)
      (decf *line-number*))
    (unread-char c %in)))

(defun c-peek-char ()
  (peek-char nil %in nil nil))

(defun skip-c-comment ()
  "Skip // or /* ... */ comment after initial '/' has been consumed. Returns T if comment skipped."
  (let ((nxt (c-peek-char)))
    (cond
      ((eql nxt #\/)
       (c-read-char)
       (loop for ch = (c-read-char)
             while (and ch (not (char= ch #\Newline))))
       t)
      ((eql nxt #\*)
       (c-read-char)
       (loop with prev = #\Nul
             for ch = (c-read-char)
             while ch
             do (when (and (char= prev #\*) (char= ch #\/))
                  (return t))
                (setf prev ch))
       t)
      (t nil))))

(defun read-pp-line ()
  "Read remainder of a preprocessor line, handling backslash-newline continuations."
  (let ((buf (make-char-buf)))
    (loop for ch = (c-read-char)
          while ch
          do (cond
               ((char= ch #\\)
                (let ((nxt (c-peek-char)))
                  (cond
                    ((eql nxt #\Newline) (c-read-char))
                    ((eql nxt #\Return)
                     (c-read-char)
                     (when (eql (c-peek-char) #\Newline) (c-read-char)))
                    (t (vector-push-extend ch buf)))))
               ((char= ch #\Newline)
                (return))
               (t (vector-push-extend ch buf))))
    (string-trim '(#\Space #\Tab #\Return) buf)))

(defun parse-hex-escape ()
  (let ((val 0))
    (loop for ch = (c-peek-char)
          while (and ch (digit-char-p ch 16))
          do (setf val (+ (* val 16) (digit-char-p (c-read-char) 16))))
    (code-char (logand val #xFF))))

(defun parse-octal-escape (first-ch)
  (let ((val (- (char-code first-ch) (char-code #\0))))
    (loop repeat 2
          for ch = (c-peek-char)
          while (c-octal-digit-p ch)
          do (setf val (+ (* val 8) (- (char-code (c-read-char)) (char-code #\0)))))
    (code-char (logand val #xFF))))

(defun read-c-escaped-char (ch)
  (if (char= ch #\\)
      (let ((e (c-read-char)))
        (case e
          (#\a (code-char 7))
          (#\b (code-char 8))
          (#\f (code-char 12))
          (#\n #\Newline)
          (#\r #\Return)
          (#\t #\Tab)
          (#\v (code-char 11))
          (#\\ #\\)
          (#\' #\')
          (#\" #\")
          (#\? #\?)
          (#\x (parse-hex-escape))
          (otherwise
           (if (c-octal-digit-p e)
               (parse-octal-escape e)
               e))))
      ch))

(defun read-c-char-lit ()
  (let ((ch (c-read-char))
        (val 0))
    (loop while (and ch (not (char= ch #\')))
          do (let ((c2 (read-c-escaped-char ch)))
               (setf val (+ (ash val 8) (char-code c2))))
             (setf ch (c-read-char)))
    val))

(defun read-c-string-lit ()
  (let ((buf (make-char-buf)))
    (loop for ch = (c-read-char)
          while ch
          do (cond
               ((char= ch #\") (return))
               (t (vector-push-extend (read-c-escaped-char ch) buf))))
    (coerce buf 'string)))

(defun parse-c-hex-float (int-hex frac-hex exp-str is-f32)
  "Parse C99 hexadecimal floating-point literal 0xH[.H]p[+-]D into IEEE-754 float."
  (let* ((int-val  (if (> (length int-hex) 0) (parse-integer int-hex :radix 16) 0))
         (frac-len (length frac-hex))
         (frac-val (if (> frac-len 0) (parse-integer frac-hex :radix 16) 0))
         (exp-val  (if (> (length exp-str) 0) (parse-integer exp-str :radix 10) 0))
         (mant     (+ (ash int-val (* 4 frac-len)) frac-val))
         (bin-exp  (- exp-val (* 4 frac-len)))
         (raw-val  (if (zerop mant)
                       0.0d0
                       (let* ((r (* mant (expt 2 bin-exp))))
                         (coerce r (if is-f32 'single-float 'double-float))))))
    (if is-f32 (coerce raw-val 'single-float) (coerce raw-val 'double-float))))

(defun parse-c-dec-float (s is-f32)
  "Parse C decimal floating-point literal string into exact single-float or double-float."
  (let* ((norm (with-output-to-string (out)
                 (let ((n (length s)))
                   (loop for i from 0 below n
                         for ch = (char s i)
                         do (cond
                              ((member ch '(#\e #\E))
                               (write-char (if is-f32 #\f #\d) out))
                              (t (write-char ch out))))
                   ;; Handle trailing dot like "1." or "0." -> "1.0"
                   (when (and (> n 0) (char= (char s (1- n)) #\.))
                     (write-char #\0 out)))))
         (*readtable* (copy-readtable nil))
         (*read-default-float-format* (if is-f32 'single-float 'double-float))
         (v (or (ignore-errors (read-from-string norm)) 0.0d0)))
    (if is-f32 (coerce v 'single-float) (coerce v 'double-float))))

(defun infer-c-int-lit-type (val u-flag l-count hex-or-oct-p)
  "Compute LP64 C99 §6.4.4.1 integer literal type keyword (:i32 :u32 :i64 :u64)."
  (cond
    ((and u-flag (>= l-count 1)) :u64)
    (u-flag (if (> val #xFFFFFFFF) :u64 :u32))
    ((>= l-count 1) (if (> val #x7FFFFFFFFFFFFFFF) :u64 :i64))
    (hex-or-oct-p
     (cond
       ((<= val #x7FFFFFFF) :i32)
       ((<= val #xFFFFFFFF) :u32)
       ((<= val #x7FFFFFFFFFFFFFFF) :i64)
       (t :u64)))
    (t
     (cond
       ((<= val #x7FFFFFFF) :i32)
       ((<= val #x7FFFFFFFFFFFFFFF) :i64)
       (t :u64)))))

(defun read-c-number-tok (first-ch line)
  (let ((buf (make-char-buf))
        (is-float (char= first-ch #\.))
        (is-f32 nil))
    (vector-push-extend first-ch buf)
    (cond
      ((and (char= first-ch #\0)
            (member (c-peek-char) '(#\x #\X)))
       (vector-push-extend (c-read-char) buf)
       (let ((int-hex (make-char-buf))
             (frac-hex (make-char-buf))
             (exp-buf (make-char-buf))
             (is-hex-float nil))
         (loop for ch = (c-peek-char)
               while (and ch (digit-char-p ch 16))
               do (let ((c (c-read-char)))
                    (vector-push-extend c buf)
                    (vector-push-extend c int-hex)))
         (when (eql (c-peek-char) #\.)
           (setf is-hex-float t)
           (c-read-char)
           (loop for ch = (c-peek-char)
                 while (and ch (digit-char-p ch 16))
                 do (vector-push-extend (c-read-char) frac-hex)))
         (when (member (c-peek-char) '(#\p #\P))
           (setf is-hex-float t)
           (c-read-char)
           (when (member (c-peek-char) '(#\+ #\-))
             (vector-push-extend (c-read-char) exp-buf))
           (loop for ch = (c-peek-char)
                 while (and ch (digit-char-p ch))
                 do (vector-push-extend (c-read-char) exp-buf)))
         (if is-hex-float
             (progn
               (loop while (member (c-peek-char) '(#\f #\F #\l #\L))
                     do (when (member (c-peek-char) '(#\f #\F)) (setf is-f32 t))
                        (c-read-char))
               (make-ctok :kind :float
                          :val (parse-c-hex-float (coerce int-hex 'string)
                                                  (coerce frac-hex 'string)
                                                  (coerce exp-buf 'string)
                                                  is-f32)
                          :line line))
             (let ((u-flag nil)
                   (l-count 0))
               ;; Parse integer suffixes u/U/l/L
               (loop while (member (c-peek-char) '(#\u #\U #\l #\L))
                     for s = (c-read-char)
                     do (if (member s '(#\u #\U))
                            (setf u-flag t)
                            (incf l-count)))
               (let ((val (if (> (length buf) 2)
                              (parse-integer (subseq buf 2) :radix 16)
                              0)))
                 (make-ctok :kind :int
                            :val val
                            :ty (infer-c-int-lit-type val u-flag l-count t)
                            :line line))))))
      ((and (char= first-ch #\0)
            (member (c-peek-char) '(#\b #\B)))
       (c-read-char)
       (let ((bstr (make-char-buf))
             (u-flag nil)
             (l-count 0))
         (loop for ch = (c-peek-char)
               while (and ch (member ch '(#\0 #\1)))
               do (vector-push-extend (c-read-char) bstr))
         (loop while (member (c-peek-char) '(#\u #\U #\l #\L))
               for s = (c-read-char)
               do (if (member s '(#\u #\U))
                      (setf u-flag t)
                      (incf l-count)))
         (let ((val (if (> (length bstr) 0) (parse-integer bstr :radix 2) 0)))
           (make-ctok :kind :int
                      :val val
                      :ty (infer-c-int-lit-type val u-flag l-count t)
                      :line line))))
      (t
       (loop for ch = (c-peek-char)
             while (and ch (or (digit-char-p ch)
                               (char= ch #\.)
                               (member ch '(#\e #\E))))
             do (cond
                  ((char= ch #\.)
                   (setf is-float t)
                   (vector-push-extend (c-read-char) buf))
                  ((member ch '(#\e #\E))
                   (setf is-float t)
                   (vector-push-extend (c-read-char) buf)
                   (when (member (c-peek-char) '(#\+ #\-))
                     (vector-push-extend (c-read-char) buf)))
                  (t (vector-push-extend (c-read-char) buf))))
       ;; Parse float/int suffixes
       (let ((u-flag nil)
             (l-count 0))
         (loop while (member (c-peek-char) '(#\u #\U #\l #\L #\f #\F))
               for s = (c-read-char)
               do (cond
                    ((member s '(#\f #\F)) (setf is-float t is-f32 t))
                    ((member s '(#\u #\U)) (setf u-flag t))
                    ((member s '(#\l #\L)) (incf l-count))))
         (if is-float
             (make-ctok :kind :float
                        :val (parse-c-dec-float (coerce buf 'string) is-f32)
                        :line line)
             (let* ((s (coerce buf 'string))
                    (oct-p (and (> (length s) 1) (char= (char s 0) #\0)))
                    (val (if oct-p
                             (parse-integer s :radix 8 :junk-allowed t)
                             (parse-integer s :radix 10))))
               (make-ctok :kind :int
                          :val val
                          :ty (infer-c-int-lit-type val u-flag l-count oct-p)
                          :line line))))))))

(defun read-c-ident-str (first-ch)
  (let ((buf (make-char-buf)))
    (vector-push-extend first-ch buf)
    (loop for ch = (c-peek-char)
          while (c-ident-char-p ch)
          do (vector-push-extend (c-read-char) buf))
    (coerce buf 'string)))

;;; Standalone macro support (Vacietis read-c-macro without cl-ppcre)
(defun read-c-macro ()
  "Handle standalone #define / #undef / #line / #pragma directives."
  (let* ((line (read-pp-line))
         (trimmed (string-left-trim '(#\Space #\Tab) line)))
    (when (> (length trimmed) 0)
      (let* ((sp (position-if (lambda (c) (member c '(#\Space #\Tab #\())) trimmed))
             (dir (if sp (subseq trimmed 0 sp) trimmed))
             (rest (if sp (string-left-trim '(#\Space #\Tab) (subseq trimmed sp)) "")))
        (cond
          ((string= dir "define")
           (let* ((end-name (position-if-not #'c-ident-char-p rest))
                  (mname (if end-name (subseq rest 0 end-name) rest))
                  (after (if end-name (subseq rest end-name) "")))
             (when (and (> (length mname) 0)
                        (not (and (> (length after) 0) (char= (char after 0) #\())))
               (setf (gethash mname (compiler-state-pp *compiler-state*))
                     (string-trim '(#\Space #\Tab) after)))))
          ((string= dir "undef")
           (let* ((end-name (position-if-not #'c-ident-char-p rest))
                  (mname (if end-name (subseq rest 0 end-name) rest)))
             (remhash mname (compiler-state-pp *compiler-state*))))
          ((string= dir "line")
           (let ((n (parse-integer rest :junk-allowed t)))
             (when n (setf *line-number* n)))
           (let* ((q1 (position #\" rest))
                  (q2 (when q1 (position #\" rest :start (1+ q1)))))
             (when (and q1 q2)
               (setf *c-file* (subseq rest (1+ q1) q2)))))
          ((string= dir "pragma")
           (let* ((pstr (string-trim '(#\Space #\Tab #\Return) rest))
                  (sp2  (position-if (lambda (c) (member c '(#\Space #\Tab))) pstr))
                  (p1   (if sp2 (subseq pstr 0 sp2) pstr))
                  (p2   (if sp2 (string-trim '(#\Space #\Tab) (subseq pstr sp2)) "")))
             (when (string-equal p1 "canto")
               (cond
                 ((string-equal p2 "chord")
                  (return-from read-c-macro
                    (make-ctok :kind :canto-pragma :val :chord :line *line-number*)))
                 ((string-equal p2 "canon")
                  (return-from read-c-macro
                    (make-ctok :kind :canto-pragma :val :canon :line *line-number*)))
                 ((string-equal p2 "fugue")
                  (return-from read-c-macro
                    (make-ctok :kind :canto-pragma :val :fugue :line *line-number*)))
                 ((string-equal p2 "voice")
                  (return-from read-c-macro
                    (make-ctok :kind :canto-pragma :val :voice :line *line-number*)))))))
          ((digit-char-p (char dir 0))
           (let ((n (parse-integer dir :junk-allowed t)))
             (when n (setf *line-number* n)))
           (let* ((q1 (position #\" rest))
                  (q2 (when q1 (position #\" rest :start (1+ q1)))))
             (when (and q1 q2)
               (setf *c-file* (subseq rest (1+ q1) q2))))))))))

(defun tokenize-c-stream (stream &optional filename)
  "Tokenize a C89/C99/GNU stream into a vector of CTOK structs (with adjacent string concat)."
  (let ((*readtable* *c-readtable*)
        (%in stream)
        (*c-file* filename)
        (*line-number* 1)
        (raw-toks '()))
    (loop
      (let ((ch (c-read-char)))
        (unless ch (return))
        (cond
          ((or (c-ws-p ch) (char= ch #\Newline)) nil)
          ((char= ch #\\)
           ;; Line continuation outside string
           (when (eql (c-peek-char) #\Newline) (c-read-char)))
          ((char= ch #\#)
           (let ((ptok (read-c-macro)))
             (when (ctok-p ptok) (push ptok raw-toks))))
          ((and (char= ch #\/) (skip-c-comment)) nil)
          ;; Wide char/string prefix L"..." or L'...'
          ((and (char= ch #\L) (eql (c-peek-char) #\"))
           (c-read-char)
           (push (make-ctok :kind :str :val (read-c-string-lit) :ty :wide :line *line-number*) raw-toks))
          ((and (char= ch #\L) (eql (c-peek-char) #\'))
           (c-read-char)
           (push (make-ctok :kind :int :val (read-c-char-lit) :line *line-number*) raw-toks))
          ((char= ch #\")
           (push (make-ctok :kind :str :val (read-c-string-lit) :line *line-number*) raw-toks))
          ((char= ch #\')
           (push (make-ctok :kind :int :val (read-c-char-lit) :line *line-number*) raw-toks))
          ((digit-char-p ch)
           (push (read-c-number-tok ch *line-number*) raw-toks))
          ((and (char= ch #\.) (let ((p (c-peek-char))) (and p (digit-char-p p))))
           (push (read-c-number-tok ch *line-number*) raw-toks))
          ((c-ident-start-p ch)
           (let* ((ln *line-number*)
                  (id (read-c-ident-str ch))
                  (macro-val (and *compiler-state*
                                  (gethash id (compiler-state-pp *compiler-state*)))))
             (if (and macro-val (stringp macro-val) (> (length macro-val) 0))
                 (let ((sub-toks (with-input-from-string (ms macro-val)
                                   (tokenize-c-stream ms filename))))
                   (loop for i from 0 below (1- (length sub-toks))
                         do (push (aref sub-toks i) raw-toks)))
                 (push (make-ctok :kind :ident :val id :line ln) raw-toks))))
          (t
           (let* ((ln *line-number*)
                  (c1 (string ch))
                  (p1 (c-peek-char))
                  (c2 (when p1 (concatenate 'string c1 (string p1)))))
             (cond
               ((and c2 (member c2 '("<<" ">>" "..") :test #'string=))
                (c-read-char)
                (let* ((p2 (c-peek-char))
                       (c3 (when p2 (concatenate 'string c2 (string p2)))))
                  (if (and c3 (member c3 *multi-char-ops* :test #'string=))
                      (progn
                        (c-read-char)
                        (push (make-ctok :kind :op :val c3 :line ln) raw-toks))
                      (if (string= c2 "..")
                          (progn
                            (c-unread-char p1)
                            (push (make-ctok :kind :op :val c1 :line ln) raw-toks))
                          (push (make-ctok :kind :op :val c2 :line ln) raw-toks)))))
               ((and c2 (member c2 *multi-char-ops* :test #'string=))
                (c-read-char)
                (push (make-ctok :kind :op :val c2 :line ln) raw-toks))
               (t
                (push (make-ctok :kind :op :val c1 :line ln) raw-toks))))))))
    ;; Reverse and concatenate adjacent string literals ("a" "b" -> "ab")
    (let ((ordered (nreverse raw-toks))
          (merged (make-array 64 :adjustable t :fill-pointer 0)))
      (loop while ordered
            for tok = (pop ordered)
            do (if (eq (ctok-kind tok) :str)
                   (let ((parts (list (ctok-val tok)))
                         (is-wide (eq (ctok-ty tok) :wide)))
                     (loop while (and ordered (eq (ctok-kind (car ordered)) :str))
                           for next-tok = (pop ordered)
                           do (when (eq (ctok-ty next-tok) :wide) (setf is-wide t))
                              (push (ctok-val next-tok) parts))
                     (vector-push-extend
                      (make-ctok :kind :str
                                 :val (apply #'concatenate 'string (nreverse parts))
                                 :ty (when is-wide :wide)
                                 :line (ctok-line tok))
                      merged))
                   (vector-push-extend tok merged)))
      (vector-push-extend (make-ctok :kind :eof :val "" :line *line-number*) merged)
      merged)))

;;; ===========================================================================
;;; 3. Parser State & GNU Extension Skippers
;;; ===========================================================================

(defstruct cparser
  toks
  (pos 0)
  (structs-emitted '())  ; reversed list of (:struct name slots packed-p) or (:union ...)
  (externs-emitted '())  ; reversed list of (:extern name params ret-ty variadic-p)
  (globals-emitted '())  ; reversed list of (:global name type init static-p)
  (fns-emitted     '())  ; reversed list of (:fn name params ret-ty body static-p)
  (local-types-stack '()) ; list of hash-tables for nested block scopes
  (scope-depth     0)
  (scope-undo-stack '()) ; list of undo lists ((table key found-p old-val) ...)
  (cur-fn-name     nil)
  (static-local-idx 0))

(defun cp-push-scope (cp)
  (incf (cparser-scope-depth cp))
  (push nil (cparser-scope-undo-stack cp)))

(defun cp-pop-scope (cp)
  (when (> (cparser-scope-depth cp) 0)
    (decf (cparser-scope-depth cp))
    (dolist (entry (pop (cparser-scope-undo-stack cp)))
      (destructuring-bind (tbl key found-p old-val) entry
        (if found-p
            (setf (gethash key tbl) old-val)
            (remhash key tbl))))))

(defun cp-record-binding (cp tbl key new-val)
  (when (and (> (cparser-scope-depth cp) 0)
             (cparser-scope-undo-stack cp))
    (multiple-value-bind (old-val found-p) (gethash key tbl)
      (push (list tbl key found-p old-val) (first (cparser-scope-undo-stack cp)))))
  (setf (gethash key tbl) new-val))

(defun cp-bound-in-cur-scope-p (cp tbl key)
  (and (> (cparser-scope-depth cp) 0)
       (some (lambda (entry) (and (eq (first entry) tbl) (equal (second entry) key)))
             (first (cparser-scope-undo-stack cp)))))

(defun cp-peek (cp &optional (offset 0))
  (let ((i (+ (cparser-pos cp) offset))
        (v (cparser-toks cp)))
    (if (< i (length v))
        (aref v i)
        (aref v (1- (length v))))))

(defun cp-eof-p (cp)
  (eq (ctok-kind (cp-peek cp)) :eof))

(defun cp-next (cp)
  (let ((tok (cp-peek cp)))
    (unless (eq (ctok-kind tok) :eof)
      (incf (cparser-pos cp)))
    tok))

(defun cp-is-op (cp s &optional (offset 0))
  (let ((t0 (cp-peek cp offset)))
    (and (eq (ctok-kind t0) :op) (string= (ctok-val t0) s))))

(defun cp-is-ident (cp s &optional (offset 0))
  (let ((t0 (cp-peek cp offset)))
    (and (eq (ctok-kind t0) :ident) (string= (ctok-val t0) s))))

(defun cp-eat-op (cp s)
  (when (cp-is-op cp s)
    (cp-next cp)
    t))

(defun cp-expect-op (cp s)
  (unless (cp-eat-op cp s)
    (let ((tok (cp-peek cp)))
      (read-error "Expected '~A' at line ~D, got ~S (~S)"
                  s (ctok-line tok) (ctok-kind tok) (ctok-val tok)))))

(defun cp-skip-balanced (cp open-op close-op)
  (when (cp-eat-op cp open-op)
    (let ((depth 1))
      (loop while (and (> depth 0) (not (cp-eof-p cp)))
            for tok = (cp-next cp)
            do (cond
                 ((and (eq (ctok-kind tok) :op) (string= (ctok-val tok) open-op))
                  (incf depth))
                 ((and (eq (ctok-kind tok) :op) (string= (ctok-val tok) close-op))
                  (decf depth)))))))

(defun cp-skip-gnu-attrs (cp)
  "Skip __attribute__((...)), __asm__(...), and return T if packed attribute seen."
  (let ((packed nil))
    (loop
      (cond
        ((or (cp-is-ident cp "__attribute__")
             (cp-is-ident cp "__attribute"))
         (cp-next cp)
         (let ((start (cparser-pos cp)))
           (cp-skip-balanced cp "(" ")")
           (loop for i from start below (cparser-pos cp)
                 for tk = (aref (cparser-toks cp) i)
                 when (and (eq (ctok-kind tk) :ident)
                           (or (string= (ctok-val tk) "packed")
                               (string= (ctok-val tk) "__packed__")))
                   do (setf packed t))))
        ((or (cp-is-ident cp "__asm__")
             (cp-is-ident cp "__asm")
             (cp-is-ident cp "asm"))
         (cp-next cp)
         (when (cp-is-ident cp "volatile") (cp-next cp))
         (cp-skip-balanced cp "(" ")"))
        ((cp-is-ident cp "__extension__")
         (cp-next cp))
        (t (return packed))))))

(defun cp-skip-ptr-qualifiers (cp)
  (loop while (and (eq (ctok-kind (cp-peek cp)) :ident)
                   (member (ctok-val (cp-peek cp))
                           '("const" "volatile" "restrict" "__restrict" "__restrict__"
                             "__const" "__volatile__" "__extension__")
                           :test #'string=))
        do (cp-next cp)))

;;; ===========================================================================
;;; 4. Type Specifiers, Structs, Unions, Enums & Declarators
;;; ===========================================================================

(defun c-typedef-name-p (name)
  (and *compiler-state*
       (not (null (gethash name (compiler-state-typedefs *compiler-state*))))))

(defun c-type-start-p (cp &optional (offset 0))
  (let ((tok (cp-peek cp offset)))
    (and (eq (ctok-kind tok) :ident)
         (let ((s (ctok-val tok)))
           (or (member s *basic-c-type-names* :test #'string=)
               (member s *type-qualifier-names* :test #'string=)
               (member s '("struct" "union" "enum" "typedef"
                           "__attribute__" "__attribute" "__typeof__" "typeof")
                       :test #'string=)
               (c-typedef-name-p s))))))

(defun fresh-anon-name (prefix)
  (incf (compiler-state-anon-counter *compiler-state*))
  (format nil "__anon_~A_~D" prefix (compiler-state-anon-counter *compiler-state*)))

(defun parse-struct-or-union-spec (cp is-union)
  "Parse struct/union [tag] [{ fields... }] [__attribute__((packed))]."
  (cp-next cp) ; consume 'struct' or 'union'
  (let ((packed-p (cp-skip-gnu-attrs cp))
        (tag nil))
    (when (eq (ctok-kind (cp-peek cp)) :ident)
      (setf tag (ctok-val (cp-next cp))))
    (when (cp-skip-gnu-attrs cp) (setf packed-p t))
    (let ((tbl (if is-union
                   (compiler-state-unions *compiler-state*)
                   (compiler-state-structs *compiler-state*)))
          (in-block (> (cparser-scope-depth cp) 0)))
      (if (cp-eat-op cp "{")
          (let* ((reuse-local (and in-block tag (cp-bound-in-cur-scope-p cp tbl tag) (gethash tag tbl)))
                 (name (cond
                         (reuse-local (if is-union (union-type-name reuse-local) (struct-type-name reuse-local)))
                         ((and in-block tag) (fresh-anon-name tag))
                         (tag tag)
                         (t (fresh-anon-name (if is-union "union" "struct")))))
                 (agg (or reuse-local
                          (unless in-block (gethash name tbl))
                          (if is-union
                              (make-union-type :name name :slots nil :packed-p packed-p)
                              (make-struct-type :name name :slots nil :packed-p packed-p))))
                 (slots '()))
            ;; Register early for self-referential pointer fields (e.g. struct mobj_s *next;)
            (setf (gethash name tbl) agg)
            (when (and in-block tag (not reuse-local))
              (cp-record-binding cp tbl tag agg))
            (loop until (or (cp-eof-p cp) (cp-eat-op cp "}"))
                  do (cp-skip-gnu-attrs cp)
                     (cond
                       ((cp-eat-op cp ";") nil)
                       (t
                        (multiple-value-bind (base-ty _st _ex _td _pk)
                            (parse-decl-specifiers cp)
                          (declare (ignore _st _ex _td _pk))
                          (if (cp-eat-op cp ";")
                              ;; Anonymous nested struct/union: preserve as unnamed aggregate slot
                              ;; so unions overlap at offset 0 instead of flattening sequentially!
                              (when (or (struct-type-p base-ty) (union-type-p base-ty))
                                (push (cons nil base-ty) slots))
                              (loop
                                (if (cp-eat-op cp ":")
                                    ;; Unnamed bitfield: e.g. `unsigned : 3;` or `int : 0;`
                                    (let ((bw (truncate (parse-const-expr cp))))
                                      (cp-skip-gnu-attrs cp)
                                      (push (cons nil (cons base-ty bw)) slots))
                                    (multiple-value-bind (fname ftype)
                                        (parse-declarator cp base-ty)
                                      (let ((bw (when (cp-eat-op cp ":")
                                                  (truncate (parse-const-expr cp)))))
                                        (cp-skip-gnu-attrs cp)
                                        (cond
                                          (bw
                                           (push (cons fname (cons ftype bw)) slots))
                                          (fname
                                           (push (cons fname ftype) slots))))))
                                (unless (cp-eat-op cp ",")
                                  (cp-expect-op cp ";")
                                  (return))))))))
            (when (cp-skip-gnu-attrs cp) (setf packed-p t))
            (if is-union
                (setf (union-type-slots agg) (nreverse slots)
                      (union-type-packed-p agg) packed-p)
                (setf (struct-type-slots agg) (nreverse slots)
                      (struct-type-packed-p agg) packed-p))
            (push (list (if is-union :union :struct) name
                        (if is-union (union-type-slots agg) (struct-type-slots agg))
                        packed-p)
                  (cparser-structs-emitted cp))
            agg)
          ;; Forward reference: struct Foo
          (let ((existing (when tag (gethash tag tbl))))
            (or existing
                (let* ((name (cond
                               ((and in-block tag) (fresh-anon-name tag))
                               (tag tag)
                               (t (fresh-anon-name (if is-union "union" "struct")))))
                       (agg (if is-union
                                (make-union-type :name name :slots nil)
                                (make-struct-type :name name :slots nil))))
                  (setf (gethash name tbl) agg)
                  (when (and in-block tag)
                    (cp-record-binding cp tbl tag agg))
                  agg)))))))

(defun parse-enum-spec (cp)
  "Parse enum [tag] [{ NAME [= const-expr], ... }]."
  (cp-next cp) ; consume 'enum'
  (let ((tag nil)
        (etbl (compiler-state-enum-types *compiler-state*)))
    (when (eq (ctok-kind (cp-peek cp)) :ident)
      (setf tag (ctok-val (cp-next cp))))
    (if (cp-eat-op cp "{")
        (let ((cur-val 0)
              (has-neg nil))
          (loop until (or (cp-eof-p cp) (cp-eat-op cp "}"))
                do (let ((ename (ctok-val (cp-next cp))))
                     (when (cp-eat-op cp "=")
                       (setf cur-val (eval-const-expr cp (parse-assign-expr cp))))
                     (when (< cur-val 0) (setf has-neg t))
                     (cp-record-binding cp (compiler-state-enums *compiler-state*) ename cur-val)
                     (incf cur-val)
                     (cp-eat-op cp ",")))
          ;; GCC / SysV AMD64 ABI: enum with only non-negative values is unsigned int
          (let ((ety (make-enum-type :name tag :signed-p has-neg)))
            (when tag
              (cp-record-binding cp etbl tag ety))
            ety))
        (or (and tag (gethash tag etbl))
            (make-enum-type :name tag :signed-p t)))))

(defun parse-decl-specifiers (cp)
  "Parse C declaration specifiers (storage class, qualifiers, base type).
Returns (values c-type static-p extern-p typedef-p packed-p inline-p)."
  (let ((static-p nil)
        (extern-p nil)
        (typedef-p nil)
        (packed-p nil)
        (inline-p nil)
        (signed-flag nil)
        (unsigned-flag nil)
        (short-flag nil)
        (const-flag nil)
        (long-count 0)
        (base-kind nil)
        (resolved-type nil))
    (loop
      (when (cp-skip-gnu-attrs cp) (setf packed-p t))
      (let ((tok (cp-peek cp)))
        (unless (eq (ctok-kind tok) :ident) (return))
        (let ((s (ctok-val tok)))
          (cond
            ((string= s "static")   (cp-next cp) (setf static-p t))
            ((string= s "extern")   (cp-next cp) (setf extern-p t))
            ((string= s "typedef")  (cp-next cp) (setf typedef-p t))
            ((member s '("inline" "__inline" "__inline__") :test #'string=)
             (cp-next cp) (setf inline-p t))
            ((member s '("const" "__const") :test #'string=)
             (cp-next cp) (setf const-flag t))
            ((member s '("volatile" "auto" "register"
                         "restrict" "__restrict" "__restrict__" "__extension__" "_Noreturn"
                         "__volatile__")
                     :test #'string=)
             (cp-next cp))
            ((or (string= s "signed") (string= s "__signed__"))
             (cp-next cp) (setf signed-flag t))
            ((string= s "unsigned")
             (cp-next cp) (setf unsigned-flag t))
            ((string= s "short")
             (cp-next cp) (setf short-flag t))
            ((string= s "long")
             (cp-next cp) (incf long-count))
            ((member s '("void" "char" "int" "float" "double" "_Bool" "bool"
                         "_Float32" "_Float64" "_Float128" "_Float32x" "_Float64x"
                         "__builtin_va_list" "__int128")
                     :test #'string=)
             (cp-next cp)
             (setf base-kind s))
            ((string= s "struct")
             (setf resolved-type (parse-struct-or-union-spec cp nil)))
            ((string= s "union")
             (setf resolved-type (parse-struct-or-union-spec cp t)))
            ((string= s "enum")
             (setf resolved-type (parse-enum-spec cp)))
            ((and (null resolved-type) (null base-kind) (null signed-flag)
                  (null unsigned-flag) (null short-flag) (= long-count 0)
                  (c-typedef-name-p s))
             (cp-next cp)
             (setf resolved-type (gethash s (compiler-state-typedefs *compiler-state*))))
            (t (return))))))
    (let ((final-ty
            (cond
              (resolved-type resolved-type)
              ((equal base-kind "void")   (make-c-prim :void))
              ((member base-kind '("float" "_Float32") :test #'equal) (make-c-prim :f32))
              ((and (equal base-kind "double") (>= long-count 1))
               (make-c-prim :f80))
              ((member base-kind '("double" "_Float64" "_Float128" "_Float32x" "_Float64x") :test #'equal)
               (make-c-prim :f64))
              ((or (equal base-kind "_Bool") (equal base-kind "bool")) (make-c-prim :bool))
              ((equal base-kind "__builtin_va_list") (make-array-type :element-type (make-c-prim :u64) :dimensions '(3)))
              ((equal base-kind "__int128") (make-c-prim (if unsigned-flag :u64 :i64)))
              ((equal base-kind "char")
               (let ((p (make-c-prim (if unsigned-flag :u8 :i8))))
                 (setf (prim-type-c-rank p)
                       (cond (signed-flag :schar)
                             (unsigned-flag :uchar)
                             (t :char)))
                 p))
              (short-flag
               (make-c-prim (if unsigned-flag :u16 :i16)))
              ((>= long-count 1)
               (let ((p (make-c-prim (if unsigned-flag :u64 :i64))))
                 (setf (prim-type-c-rank p) (if (>= long-count 2) :llong :long))
                 p))
              (unsigned-flag
               (make-c-prim :u32))
              (t (make-c-prim :i32)))))
      (when (and const-flag (c-type-p final-ty))
        (setf final-ty (copy-structure final-ty))
        (setf (c-type-const-p final-ty) t))
      (values final-ty static-p extern-p typedef-p packed-p inline-p))))

(defun parse-param-list-decl (cp)
  "Parse `(param1, param2, ...)` after opening `(` has been consumed.
Returns (values params variadic-p) where params is list of (name . c-type)."
  (let ((params '())
        (variadic-p nil)
        (anon-idx 0))
    (cond
      ((cp-eat-op cp ")") (return-from parse-param-list-decl (values nil nil)))
      ;; (void) -> 0 params
      ((and (cp-is-ident cp "void") (cp-is-op cp ")" 1))
       (cp-next cp) (cp-next cp)
       (return-from parse-param-list-decl (values nil nil))))
    (loop
      (cond
        ((cp-eat-op cp "...")
         (setf variadic-p t)
         (cp-expect-op cp ")")
         (return))
        (t
         (multiple-value-bind (pty _st _ex _td _pk)
             (parse-decl-specifiers cp)
           (declare (ignore _st _ex _td _pk))
           (multiple-value-bind (pname full-ty fp vp is-fn)
               (parse-declarator cp pty :allow-abstract t)
             ;; Array and function parameters decay to pointers in C!
             (cond
               ((array-type-p full-ty)
                (setf full-ty (make-pointer-to :type (array-type-element-type full-ty))))
               (is-fn
                (setf full-ty (make-fn-ptr-type :ret-type full-ty
                                                :param-types (mapcar #'cdr fp)
                                                :variadic-p vp))))
             (let ((final-name (or pname (format nil "__p~D" (incf anon-idx)))))
               (push (cons final-name full-ty) params))))
         (cp-skip-gnu-attrs cp)
         (unless (cp-eat-op cp ",")
           (cp-expect-op cp ")")
           (return)))))
    (values (nreverse params) variadic-p)))

(defstruct (fn-sig-type (:include c-type))
  "Internal declarator-construction node representing a function type before pointer decay."
  ret-type
  params
  variadic-p)

(defun subst-decl-hole (ty replacement)
  "Substitute :__decl_hole__ inside TY with REPLACEMENT, collapsing ptr(fn-sig) -> fn-ptr-type."
  (cond
    ((eq ty :__decl_hole__) replacement)
    ((pointer-to-p ty)
     (let ((inner (subst-decl-hole (pointer-to-type ty) replacement)))
       (if (fn-sig-type-p inner)
           (make-fn-ptr-type :ret-type (fn-sig-type-ret-type inner)
                             :param-types (mapcar #'cdr (fn-sig-type-params inner))
                             :variadic-p (fn-sig-type-variadic-p inner))
           (make-pointer-to :type inner))))
    ((array-type-p ty)
     (make-array-type :element-type (subst-decl-hole (array-type-element-type ty) replacement)
                      :dimensions (array-type-dimensions ty)))
    ((fn-sig-type-p ty)
     (make-fn-sig-type :ret-type (subst-decl-hole (fn-sig-type-ret-type ty) replacement)
                       :params (fn-sig-type-params ty)
                       :variadic-p (fn-sig-type-variadic-p ty)))
    ((fn-ptr-type-p ty)
     (make-fn-ptr-type :ret-type (subst-decl-hole (fn-ptr-type-ret-type ty) replacement)
                       :param-types (fn-ptr-type-param-types ty)
                       :variadic-p (fn-ptr-type-variadic-p ty)))
    (t ty)))

(defun parse-array-dim (cp)
  "Parse the inside of `[ ... ]` after `[` has been consumed, supporting C99 qualifiers and `[*]`."
  (loop while (and (eq (ctok-kind (cp-peek cp)) :ident)
                   (member (ctok-val (cp-peek cp))
                           '("static" "const" "volatile" "restrict"
                             "__restrict" "__restrict__" "__const" "__volatile__")
                           :test #'string=))
        do (cp-next cp))
  (cond
    ((cp-eat-op cp "]") nil)
    ((and (cp-is-op cp "*")
          (eq (ctok-kind (cp-peek cp 1)) :op)
          (string= (ctok-val (cp-peek cp 1)) "]"))
     (cp-next cp)
     (cp-next cp)
     nil)
    (t
     (let ((expr (parse-assign-expr cp)))
       (cp-expect-op cp "]")
       (if (const-expr-p expr)
           (eval-const-expr cp expr)
           (list :vla-dim expr))))))

(defun parse-declarator-raw (cp base-type &key (allow-abstract nil))
  "Parse C declarator using spiral-rule hole substitution. Returns (values name full-type)."
  (let ((ty base-type)
        (name nil)
        (inner-ty nil)
        (has-inner nil))
    ;; Leading pointers: * [const|restrict|volatile|__attribute__] ...
    (cp-skip-gnu-attrs cp)
    (loop while (cp-eat-op cp "*")
          do (let ((ptr-const nil))
               (loop while (and (eq (ctok-kind (cp-peek cp)) :ident)
                                (member (ctok-val (cp-peek cp))
                                        '("const" "restrict" "__restrict" "__restrict__"
                                          "volatile" "__const" "__volatile__")
                                        :test #'string=))
                     do (when (member (ctok-val (cp-peek cp)) '("const" "__const") :test #'string=)
                          (setf ptr-const t))
                        (cp-next cp))
               (cp-skip-gnu-attrs cp)
               (setf ty (make-pointer-to :type ty :const-p ptr-const))))
    (cp-skip-gnu-attrs cp)
    ;; Direct declarator: name OR ( declarator ) OR abstract
    (cond
      ((cp-is-op cp "(")
       ;; Check whether `(` starts a grouped declarator (e.g. `(*p)[4]`, `(*f(int))(int)`, `(ATTR *)`)
       ;; vs an abstract function parameter list `(int, ...)`.
       (let ((saved-pos (cparser-pos cp)))
         (cp-next cp) ; eat '('
         (cp-skip-gnu-attrs cp)
         (if (or (cp-is-op cp "*")
                 (cp-is-op cp "(")
                 (cp-is-op cp "[")
                 (and (eq (ctok-kind (cp-peek cp)) :ident)
                      (not (c-type-start-p cp))))
             (multiple-value-bind (sub-name sub-ty)
                 (parse-declarator-raw cp :__decl_hole__ :allow-abstract t)
               (cp-skip-gnu-attrs cp)
               (cp-expect-op cp ")")
               (setf name sub-name
                     inner-ty sub-ty
                     has-inner t))
             ;; Not a grouped declarator — restore so postfix handles `(params)`
             (setf (cparser-pos cp) saved-pos))))
      ((eq (ctok-kind (cp-peek cp)) :ident)
       (setf name (ctok-val (cp-next cp))))
      ((not allow-abstract)
       nil))
    ;; Postfix declarators: [dim] or (params), applied to outer TY before substituting into INNER-TY
    (let ((dims '()))
      (loop
        (cond
          ((cp-eat-op cp "[")
           (push (parse-array-dim cp) dims))
          ((cp-eat-op cp "(")
           (when dims
             (setf ty (make-array-type :element-type ty :dimensions (nreverse dims))
                   dims '()))
           (multiple-value-bind (ps vp) (parse-param-list-decl cp)
             (setf ty (make-fn-sig-type :ret-type ty :params ps :variadic-p vp))))
          (t (return))))
      (when dims
        (setf ty (make-array-type :element-type ty :dimensions (nreverse dims)))))
    (values name (if has-inner (subst-decl-hole inner-ty ty) ty))))

(defun parse-declarator (cp base-type &key (allow-abstract nil))
  "Parse C declarator (pointers, parens/fn-ptrs, ptr-to-array, name, arrays, function params).
Returns (values name full-type fn-params-or-nil variadic-p is-fn-decl)."
  (multiple-value-bind (name full-ty)
      (parse-declarator-raw cp base-type :allow-abstract allow-abstract)
    (if (fn-sig-type-p full-ty)
        (values name
                (fn-sig-type-ret-type full-ty)
                (fn-sig-type-params full-ty)
                (fn-sig-type-variadic-p full-ty)
                t)
        (values name full-ty nil nil nil))))

(defun parse-type-name (cp)
  "Parse an abstract type name (used inside casts `(int *)x` and `sizeof(struct S)`)."
  (multiple-value-bind (base-ty _st _ex _td _pk)
      (parse-decl-specifiers cp)
    (declare (ignore _st _ex _td _pk))
    (multiple-value-bind (_name full-ty)
        (parse-declarator cp base-ty :allow-abstract t)
      (declare (ignore _name))
      full-ty)))

;;; ===========================================================================
;;; 5. Expression Parser (Full C89/C99 Precedence & Constant Folding)
;;; ===========================================================================

(defun parse-expr (cp)
  "Parse comma-separated expression."
  (let ((lhs (parse-assign-expr cp)))
    (loop while (cp-eat-op cp ",")
          do (setf lhs `(:comma ,lhs ,(parse-assign-expr cp))))
    lhs))

(defun parse-assign-expr (cp)
  (let ((lhs (parse-ternary-expr cp)))
    (let ((tok (cp-peek cp)))
      (if (and (eq (ctok-kind tok) :op)
               (member (ctok-val tok)
                       '("=" "+=" "-=" "*=" "/=" "%=" "<<=" ">>=" "&=" "^=" "|=")
                       :test #'string=))
          (let ((op (ctok-val (cp-next cp)))
                (rhs (parse-assign-expr cp)))
            (if (string= op "=")
                `(:assign ,lhs ,rhs)
                `(:compound-assign ,op ,lhs ,rhs)))
          lhs))))

(defun parse-ternary-expr (cp)
  (let ((cond-ex (parse-lor-expr cp)))
    (if (cp-eat-op cp "?")
        (let ((then-ex (parse-expr cp)))
          (cp-expect-op cp ":")
          (let ((else-ex (parse-ternary-expr cp)))
            `(:ternary ,cond-ex ,then-ex ,else-ex)))
        cond-ex)))

(defun parse-lor-expr (cp)
  (let ((lhs (parse-land-expr cp)))
    (loop while (cp-eat-op cp "||")
          do (setf lhs `(:lor ,lhs ,(parse-land-expr cp))))
    lhs))

(defun parse-land-expr (cp)
  (let ((lhs (parse-bitor-expr cp)))
    (loop while (cp-eat-op cp "&&")
          do (setf lhs `(:land ,lhs ,(parse-bitor-expr cp))))
    lhs))

(defun parse-bitor-expr (cp)
  (let ((lhs (parse-bitxor-expr cp)))
    (loop while (cp-eat-op cp "|")
          do (setf lhs `(:binop :or ,lhs ,(parse-bitxor-expr cp))))
    lhs))

(defun parse-bitxor-expr (cp)
  (let ((lhs (parse-bitand-expr cp)))
    (loop while (cp-eat-op cp "^")
          do (setf lhs `(:binop :xor ,lhs ,(parse-bitand-expr cp))))
    lhs))

(defun parse-bitand-expr (cp)
  (let ((lhs (parse-eq-expr cp)))
    (loop while (cp-eat-op cp "&")
          do (setf lhs `(:binop :and ,lhs ,(parse-eq-expr cp))))
    lhs))

(defun parse-eq-expr (cp)
  (let ((lhs (parse-rel-expr cp)))
    (loop
      (cond
        ((cp-eat-op cp "==") (setf lhs `(:binop :eq ,lhs ,(parse-rel-expr cp))))
        ((cp-eat-op cp "!=") (setf lhs `(:binop :ne ,lhs ,(parse-rel-expr cp))))
        (t (return lhs))))))

(defun parse-rel-expr (cp)
  (let ((lhs (parse-shift-expr cp)))
    (loop
      (cond
        ((cp-eat-op cp "<")  (setf lhs `(:binop :lt ,lhs ,(parse-shift-expr cp))))
        ((cp-eat-op cp "<=") (setf lhs `(:binop :le ,lhs ,(parse-shift-expr cp))))
        ((cp-eat-op cp ">")  (setf lhs `(:binop :gt ,lhs ,(parse-shift-expr cp))))
        ((cp-eat-op cp ">=") (setf lhs `(:binop :ge ,lhs ,(parse-shift-expr cp))))
        (t (return lhs))))))

(defun parse-shift-expr (cp)
  (let ((lhs (parse-add-expr cp)))
    (loop
      (cond
        ((cp-eat-op cp "<<") (setf lhs `(:binop :shl ,lhs ,(parse-add-expr cp))))
        ((cp-eat-op cp ">>") (setf lhs `(:binop :shr ,lhs ,(parse-add-expr cp))))
        (t (return lhs))))))

(defun parse-add-expr (cp)
  (let ((lhs (parse-mul-expr cp)))
    (loop
      (cond
        ((cp-eat-op cp "+") (setf lhs `(:binop :add ,lhs ,(parse-mul-expr cp))))
        ((cp-eat-op cp "-") (setf lhs `(:binop :sub ,lhs ,(parse-mul-expr cp))))
        (t (return lhs))))))

(defun parse-mul-expr (cp)
  (let ((lhs (parse-cast-expr cp)))
    (loop
      (cond
        ((cp-eat-op cp "*") (setf lhs `(:binop :mul ,lhs ,(parse-cast-expr cp))))
        ((cp-eat-op cp "/") (setf lhs `(:binop :div ,lhs ,(parse-cast-expr cp))))
        ((cp-eat-op cp "%") (setf lhs `(:binop :mod ,lhs ,(parse-cast-expr cp))))
        (t (return lhs))))))

(defun parse-cast-expr (cp)
  (if (and (cp-is-op cp "(") (c-type-start-p cp 1))
      (let ((saved (cparser-pos cp)))
        (cp-next cp) ; eat '('
        (let ((ty (parse-type-name cp)))
          (if (cp-eat-op cp ")")
              (if (cp-is-op cp "{")
                  ;; C99 compound literal: (struct S){ ... }
                  `(:compound-lit ,ty ,(parse-initializer cp))
                  `(:cast ,ty ,(parse-cast-expr cp)))
              (progn
                (setf (cparser-pos cp) saved)
                (parse-unary-expr cp)))))
      (parse-unary-expr cp)))

(defun parse-unary-expr (cp)
  (cond
    ((cp-eat-op cp "++") `(:pre-inc :inc ,(parse-unary-expr cp)))
    ((cp-eat-op cp "--") `(:pre-inc :dec ,(parse-unary-expr cp)))
    ((cp-eat-op cp "&")  `(:addr ,(parse-cast-expr cp)))
    ((cp-eat-op cp "*")  `(:deref ,(parse-cast-expr cp)))
    ((cp-eat-op cp "+")  (parse-cast-expr cp))
    ((cp-eat-op cp "-")  `(:unary :neg ,(parse-cast-expr cp)))
    ((cp-eat-op cp "~")  `(:unary :bitnot ,(parse-cast-expr cp)))
    ((cp-eat-op cp "!")  `(:unary :not ,(parse-cast-expr cp)))
    ((cp-is-ident cp "sizeof")
     (cp-next cp)
     (if (and (cp-is-op cp "(") (c-type-start-p cp 1))
         (progn
           (cp-next cp)
           (let ((ty (parse-type-name cp)))
             (cp-expect-op cp ")")
             `(:sizeof-type ,ty)))
         `(:sizeof-expr ,(parse-unary-expr cp))))
    ((or (cp-is-ident cp "__builtin_offsetof") (cp-is-ident cp "offsetof"))
     (cp-next cp)
     (cp-expect-op cp "(")
     (let* ((ty (parse-type-name cp))
            (total-off 0)
            (cur-ty ty))
       (cp-expect-op cp ",")
       (let ((fld (ctok-val (cp-next cp))))
         (multiple-value-bind (off fty) (struct-member-offset-and-type cur-ty fld)
           (when off (incf total-off off) (setf cur-ty fty))))
       (loop
         (cond
           ((cp-eat-op cp ".")
            (let ((fld (ctok-val (cp-next cp))))
              (multiple-value-bind (off fty) (struct-member-offset-and-type cur-ty fld)
                (when off (incf total-off off) (setf cur-ty fty)))))
           ((cp-eat-op cp "[")
            (let ((idx (eval-const-expr cp (parse-expr cp))))
              (cp-expect-op cp "]")
              (let ((elem-ty (if (array-type-p cur-ty)
                                 (array-type-element-type cur-ty)
                                 cur-ty)))
                (when (integerp idx)
                  (incf total-off (* idx (type-size elem-ty))))
                (setf cur-ty elem-ty))))
           (t (return))))
       (cp-expect-op cp ")")
       `(:lit ,total-off)))
    ((cp-is-ident cp "__builtin_va_arg")
     (cp-next cp)
     (cp-expect-op cp "(")
     (let ((ap-expr (parse-assign-expr cp)))
       (cp-expect-op cp ",")
       (let ((ty (parse-type-name cp)))
         (cp-expect-op cp ")")
         `(:va-arg ,ty ,ap-expr))))
    ((cp-is-ident cp "__builtin_expect")
     (cp-next cp)
     (cp-expect-op cp "(")
     (let ((e (parse-assign-expr cp)))
       (when (cp-eat-op cp ",") (parse-assign-expr cp))
       (cp-expect-op cp ")")
       e))
    ((cp-is-ident cp "__extension__")
     (cp-next cp)
     (parse-cast-expr cp))
    (t (parse-postfix-expr cp))))

(defun parse-postfix-expr (cp)
  (let ((expr (parse-primary-expr cp)))
    (loop
      (cond
        ((cp-eat-op cp "[")
         (let ((idx (parse-expr cp)))
           (cp-expect-op cp "]")
           (setf expr `(:index ,expr ,idx))))
        ((cp-eat-op cp "(")
         (let ((args '()))
           (unless (cp-eat-op cp ")")
             (loop
               (push (parse-assign-expr cp) args)
               (unless (cp-eat-op cp ",")
                 (cp-expect-op cp ")")
                 (return))))
           (setf expr `(:call ,expr ,(nreverse args)))))
        ((cp-eat-op cp ".")
         (let ((fld (ctok-val (cp-next cp))))
           (setf expr `(:field-val ,expr ,fld))))
        ((cp-eat-op cp "->")
         (let ((fld (ctok-val (cp-next cp))))
           (setf expr `(:field-ptr ,expr ,fld))))
        ((cp-eat-op cp "++")
         (setf expr `(:post-inc :inc ,expr)))
        ((cp-eat-op cp "--")
         (setf expr `(:post-inc :dec ,expr)))
        (t (return expr))))))

(defun parse-primary-expr (cp)
  (let ((tok (cp-peek cp)))
    (cond
      ((eq (ctok-kind tok) :int)
       (cp-next cp)
       (if (ctok-ty tok)
           `(:lit ,(ctok-val tok) ,(ctok-ty tok))
           `(:lit ,(ctok-val tok))))
      ((eq (ctok-kind tok) :float)
       (cp-next cp)
       `(:lit ,(or (ctok-val tok) 0.0d0)))
      ((eq (ctok-kind tok) :str)
       (cp-next cp)
       (if (eq (ctok-ty tok) :wide)
           `(:wstr ,(ctok-val tok))
           `(:str ,(ctok-val tok))))
      ((eq (ctok-kind tok) :ident)
       (cp-next cp)
       (let* ((name (ctok-val tok))
              (shadowed (some (lambda (tbl) (gethash name tbl))
                              (cparser-local-types-stack cp)))
              (enum-v (unless shadowed
                        (gethash name (compiler-state-enums *compiler-state*)))))
         (cond
           ((string= name "_Generic")
            (parse-generic-expr cp))
           (enum-v `(:lit ,enum-v))
           ((and (not shadowed)
                 (member name '("__func__" "__FUNCTION__" "__PRETTY_FUNCTION__") :test #'string=))
            `(:str ,(or (cparser-cur-fn-name cp) "")))
           ((string= name "NULL") '(:lit 0))
            ((and (not shadowed) (string= name "nullptr")) '(:lit 0))
            ((and (not shadowed) (string= name "true")) '(:lit 1))
            ((and (not shadowed) (string= name "false")) '(:lit 0))
           (t `(:var ,name)))))
      ((cp-eat-op cp "(")
       (if (cp-eat-op cp "{")
           ;; GNU statement expression: ({ stmt; ...; expr; })
           (let ((stmts (parse-block-stmts cp)))
             (cp-expect-op cp ")")
             `(:stmt-expr ,stmts))
           (let ((inner (parse-expr cp)))
             (cp-expect-op cp ")")
             inner)))
      (t
       (read-error "Unexpected token in expression at line ~D: ~S (~S)"
                   (ctok-line tok) (ctok-kind tok) (ctok-val tok))))))

(defun parse-initializer (cp)
  "Parse scalar expression or brace-enclosed initializer list `{ ... }`, including nested C99 designators."
  (if (cp-eat-op cp "{")
      (let ((items '()))
        (loop until (or (cp-eof-p cp) (cp-eat-op cp "}"))
              do (if (or (cp-is-op cp ".") (cp-is-op cp "["))
                     (let ((path '()))
                       (loop while (or (cp-is-op cp ".") (cp-is-op cp "["))
                             do (cond
                                  ((cp-eat-op cp ".")
                                   (push (list :field (ctok-val (cp-next cp))) path))
                                  ((cp-eat-op cp "[")
                                   (let ((idx (truncate (eval-const-expr cp (parse-assign-expr cp)))))
                                     (if (cp-eat-op cp "...")
                                         (let ((hi (truncate (eval-const-expr cp (parse-assign-expr cp)))))
                                           (cp-expect-op cp "]")
                                           (push (list :idx-range idx hi) path))
                                         (progn
                                           (cp-expect-op cp "]")
                                           (push (list :idx idx) path)))))))
                       (cp-eat-op cp "=")
                       (let ((val (parse-initializer cp))
                             (rpath (nreverse path)))
                         (if (= (length rpath) 1)
                             (let ((step (first rpath)))
                               (cond
                                 ((eq (first step) :field)
                                  (push `(:desig-field ,(second step) ,val) items))
                                 ((eq (first step) :idx-range)
                                  (loop for k from (second step) to (third step)
                                        do (push `(:desig-idx ,k ,val) items)))
                                 (t
                                  (push `(:desig-idx ,(second step) ,val) items))))
                             (push `(:desig-path ,rpath ,val) items))))
                     (push (parse-initializer cp) items))
                 (cp-eat-op cp ","))
        `(:init-list ,(nreverse items)))
      (parse-assign-expr cp)))

(defun parse-const-expr (cp)
  (eval-const-expr cp (parse-ternary-expr cp)))

(defun c-strip-top-qual (ty)
  "C11 §6.5.1.1 lvalue conversion: array-to-pointer decay and strip top-level const."
  (cond
    ((array-type-p ty)
     (make-pointer-to :type (array-type-element-type ty)))
    ((c-type-p ty)
     (let ((c (copy-structure ty)))
       (setf (c-type-const-p c) nil)
       c))
    (t ty)))

(defun c-types-compatible-p (t1 t2)
  "Check C11 type compatibility for _Generic selection."
  (cond
    ((eq t1 t2) t)
    ((or (null t1) (null t2)) nil)
    ((not (eq (c-type-const-p t1) (c-type-const-p t2))) nil)
    ((and (prim-type-p t1) (prim-type-p t2))
     (and (eq (prim-type-kind t1) (prim-type-kind t2))
          (let ((r1 (prim-type-c-rank t1))
                (r2 (prim-type-c-rank t2)))
            ;; Distinguish char vs signed char vs unsigned char, and long vs long long
            (cond
              ((or (member r1 '(:char :schar :uchar)) (member r2 '(:char :schar :uchar)))
               (eq (or r1 :char) (or r2 :char)))
              ((or (member r1 '(:long :llong)) (member r2 '(:long :llong)))
               (eq (or r1 :long) (or r2 :long)))
              (t t)))))
    ((and (enum-type-p t1) (enum-type-p t2))
     (equal (enum-type-name t1) (enum-type-name t2)))
    ((and (struct-type-p t1) (struct-type-p t2))
     (equal (struct-type-name t1) (struct-type-name t2)))
    ((and (union-type-p t1) (union-type-p t2))
     (equal (union-type-name t1) (union-type-name t2)))
    ((and (pointer-to-p t1) (pointer-to-p t2))
     (c-types-compatible-p (pointer-to-type t1) (pointer-to-type t2)))
    ((and (array-type-p t1) (array-type-p t2))
     (and (equal (array-type-dimensions t1) (array-type-dimensions t2))
          (c-types-compatible-p (array-type-element-type t1) (array-type-element-type t2))))
    ((and (fn-ptr-type-p t1) (fn-ptr-type-p t2))
     (and (c-types-compatible-p (fn-ptr-type-ret-type t1) (fn-ptr-type-ret-type t2))
          (= (length (fn-ptr-type-param-types t1)) (length (fn-ptr-type-param-types t2)))
          (every #'c-types-compatible-p (fn-ptr-type-param-types t1) (fn-ptr-type-param-types t2))))
    (t nil)))

(defun parse-generic-expr (cp)
  "Parse C11 _Generic(controlling-expr, type-name : assign-expr, ..., default : assign-expr)."
  (cp-expect-op cp "(")
  (let* ((ctrl-expr (parse-assign-expr cp))
         (ctrl-ty   (c-strip-top-qual (eval-expr-c-type ctrl-expr cp)))
         (matched   nil)
         (has-match nil)
         (default-e nil))
    (cp-expect-op cp ",")
    (loop until (or (cp-eof-p cp) (cp-eat-op cp ")"))
          do (if (cp-is-ident cp "default")
                 (progn
                   (cp-next cp)
                   (cp-expect-op cp ":")
                   (setf default-e (parse-assign-expr cp)))
                 (let ((assoc-ty (parse-type-name cp)))
                   (cp-expect-op cp ":")
                   (let ((assoc-expr (parse-assign-expr cp)))
                     (when (and (not has-match)
                                (c-types-compatible-p ctrl-ty assoc-ty))
                       (setf matched assoc-expr
                             has-match t)))))
             (cp-eat-op cp ","))
    (cond
      (has-match matched)
      (default-e default-e)
      (t (read-error "_Generic controlling expression did not match any association")))))

(defun eval-expr-c-type (expr &optional cp)
  "Infer the static C type of EXPR for constant-expression sizeof(expr) and _Generic evaluation."
  (cond
    ((typep expr 'single-float) (make-c-prim :f32))
    ((floatp expr)              (make-c-prim :f64))
    ((integerp expr)
     (if (or (> expr #x7FFFFFFF) (< expr (- #x80000000)))
         (let ((p (make-c-prim :i64))) (setf (prim-type-c-rank p) :long) p)
         (make-c-prim :i32)))
    ((not (consp expr)) (make-c-prim :i32))
    (t
     (case (car expr)
       (:lit (if (third expr)
                 (let ((p (make-c-prim (third expr))))
                   (when (member (third expr) '(:i64 :u64))
                     (setf (prim-type-c-rank p) :long))
                   p)
                 (eval-expr-c-type (second expr) cp)))
       (:str (let ((ch (make-c-prim :i8)))
               (setf (prim-type-c-rank ch) :char)
               (make-array-type :element-type ch
                                :dimensions (list (1+ (length (second expr)))))))
       (:wstr (make-array-type :element-type (make-c-prim :i32)
                               :dimensions (list (1+ (length (second expr))))))
       (:var
        (let ((vname (second expr)))
          (or (when cp
                (some (lambda (tbl) (gethash vname tbl)) (cparser-local-types-stack cp)))
              (and *compiler-state*
                   (gethash vname (compiler-state-var-types *compiler-state*)))
              (let ((fsig (and *compiler-state*
                               (gethash vname (compiler-state-fn-sigs *compiler-state*)))))
                (when fsig
                  (make-fn-ptr-type :ret-type (second fsig)
                                    :param-types (mapcar #'cdr (first fsig))
                                    :variadic-p (third fsig))))
              (make-c-prim :i32))))
       (:binop
        (let ((t1 (eval-expr-c-type (third expr) cp))
              (t2 (eval-expr-c-type (fourth expr) cp)))
          (cond
            ((member (second expr) '(:eq :ne :lt :le :gt :ge)) (make-c-prim :i32))
            ((pointer-to-p t1) t1)
            ((pointer-to-p t2) t2)
            ((and (prim-type-p t1) (eq (prim-type-kind t1) :f64)) t1)
            ((and (prim-type-p t2) (eq (prim-type-kind t2) :f64)) t2)
            ((and (prim-type-p t1) (eq (prim-type-kind t1) :f32)) t1)
            ((and (prim-type-p t2) (eq (prim-type-kind t2) :f32)) t2)
            ((and (prim-type-p t1) (>= (prim-type-size t1) 8)) t1)
            ((and (prim-type-p t2) (>= (prim-type-size t2) 8)) t2)
            (t (make-c-prim :i32)))))
       (:cast (second expr))
       (:compound-lit (second expr))
       ((:sizeof-type :sizeof-expr) (make-c-prim :u64))
       ((:deref :index)
        (let ((inner (eval-expr-c-type (second expr) cp)))
          (cond
            ((array-type-p inner)
             (let ((dims (cdr (array-type-dimensions inner))))
               (if dims
                   (make-array-type :element-type (array-type-element-type inner) :dimensions dims)
                   (array-type-element-type inner))))
            ((pointer-to-p inner) (pointer-to-type inner))
            (t (make-c-prim :i32)))))
       ((:field-val :field-ptr)
        (let* ((base (eval-expr-c-type (second expr)))
               (st (resolve-named-aggregate
                    (cond
                      ((and (eq (car expr) :field-ptr) (pointer-to-p base)) (pointer-to-type base))
                      (t base))))
               (fld (third expr)))
          (cond
            ((struct-type-p st)
             (let ((slot (assoc fld (struct-type-slots st) :test #'equal)))
               (if slot (slot-type slot) (make-c-prim :i32))))
            ((union-type-p st)
             (let ((slot (assoc fld (union-type-slots st) :test #'equal)))
               (if slot (slot-type slot) (make-c-prim :i32))))
            (t (make-c-prim :i32)))))
       (:addr (make-pointer-to :type (eval-expr-c-type (second expr))))
       (:unary
        (if (eq (second expr) :not)
            (make-c-prim :i32)
            (eval-expr-c-type (third expr))))
       (:ternary
        (let ((tt (eval-expr-c-type (third expr)))
              (et (eval-expr-c-type (fourth expr))))
          (if (>= (type-size tt) (type-size et)) tt et)))
       (:binop
        (let ((op (second expr))
              (lt (eval-expr-c-type (third expr)))
              (rt (eval-expr-c-type (fourth expr))))
          (cond
            ((member op '(:eq :ne :lt :le :gt :ge)) (make-c-prim :i32))
            ((and (eq op :sub) (pointer-to-p lt) (pointer-to-p rt)) (make-c-prim :i64))
            ((pointer-to-p lt) lt)
            ((pointer-to-p rt) rt)
            ((or (and (prim-type-p lt) (eq (prim-type-kind lt) :f64))
                 (and (prim-type-p rt) (eq (prim-type-kind rt) :f64)))
             (make-c-prim :f64))
            ((or (and (prim-type-p lt) (eq (prim-type-kind lt) :f32))
                 (and (prim-type-p rt) (eq (prim-type-kind rt) :f32)))
             (make-c-prim :f32))
            ((>= (type-size lt) (type-size rt))
             (if (< (type-size lt) 4) (make-c-prim :i32) lt))
            (t
             (if (< (type-size rt) 4) (make-c-prim :i32) rt)))))
       ((:assign :compound-assign :pre-inc :post-inc)
        (eval-expr-c-type (if (member (car expr) '(:assign)) (second expr) (third expr))))
       (:comma (eval-expr-c-type (third expr)))
       (otherwise (make-c-prim :i32))))))

(defun const-expr-p (expr)
  "Return T if EXPR is a C compile-time constant expression evaluable by EVAL-CONST-EXPR."
  (cond
    ((realp expr) t)
    ((not (consp expr)) nil)
    (t
     (case (car expr)
       ((:lit :sizeof-type :sizeof-expr) t)
       (:var (not (null (gethash (second expr) (compiler-state-enums *compiler-state*)))))
       ((:cast :unary) (const-expr-p (third expr)))
       (:ternary (and (const-expr-p (second expr))
                      (const-expr-p (third expr))
                      (const-expr-p (fourth expr))))
       ((:land :lor) (and (const-expr-p (second expr))
                          (const-expr-p (third expr))))
       (:binop (and (const-expr-p (third expr))
                    (const-expr-p (fourth expr))))
       (otherwise nil)))))

(defun eval-const-expr (cp expr)
  "Fold a C constant expression into an integer or IEEE-754 float (for array sizes, enums, cases, globals)."
  (declare (ignore cp))
  (cond
    ((realp expr) expr)
    ((not (consp expr)) 0)
    (t
     (case (car expr)
       (:lit (second expr))
       (:var (or (gethash (second expr) (compiler-state-enums *compiler-state*)) 0))
       (:sizeof-type (type-size (second expr)))
       (:sizeof-expr (type-size (eval-expr-c-type (second expr))))
       (:cast
        (let ((ty (second expr))
              (v  (eval-const-expr nil (third expr))))
          (cond
            ((not (realp v)) 0)
            ((and (prim-type-p ty) (eq (prim-type-kind ty) :f32)) (float v 1.0f0))
            ((and (prim-type-p ty) (eq (prim-type-kind ty) :f64)) (float v 1.0d0))
            ((or (prim-type-p ty) (enum-type-p ty) (pointer-to-p ty)) (truncate v))
            (t v))))
       (:unary
        (let ((v (eval-const-expr nil (third expr))))
          (ecase (second expr)
            (:neg    (- v))
            (:bitnot (lognot (truncate v)))
            (:not    (if (zerop v) 1 0)))))
       (:ternary
        (if (not (zerop (eval-const-expr nil (second expr))))
            (eval-const-expr nil (third expr))
            (eval-const-expr nil (fourth expr))))
       (:land (if (and (not (zerop (eval-const-expr nil (second expr))))
                       (not (zerop (eval-const-expr nil (third expr)))))
                  1 0))
       (:lor  (if (or (not (zerop (eval-const-expr nil (second expr))))
                      (not (zerop (eval-const-expr nil (third expr)))))
                  1 0))
       (:binop
        (let ((l (eval-const-expr nil (third expr)))
              (r (eval-const-expr nil (fourth expr))))
          (ecase (second expr)
            (:add (+ l r))
            (:sub (- l r))
            (:mul (* l r))
            (:div (cond
                    ((and (zerop r) (or (floatp l) (floatp r))) 0.0d0)
                    ((zerop r) 0)
                    ((or (floatp l) (floatp r)) (/ l r))
                    (t (truncate l r))))
            (:mod (if (zerop (truncate r)) 0 (rem (truncate l) (truncate r))))
            (:shl (ash (truncate l) (truncate r)))
            (:shr (ash (truncate l) (- (truncate r))))
            (:and (logand (truncate l) (truncate r)))
            (:or  (logior (truncate l) (truncate r)))
            (:xor (logxor (truncate l) (truncate r)))
            (:eq  (if (= l r) 1 0))
            (:ne  (if (/= l r) 1 0))
            (:lt  (if (< l r) 1 0))
            (:le  (if (<= l r) 1 0))
            (:gt  (if (> l r) 1 0))
            (:ge  (if (>= l r) 1 0)))))
       (otherwise 0)))))

;;; ===========================================================================
;;; 6. Statement Parser (Block, Control Flow, Local Declarations)
;;; ===========================================================================

(defun parse-block-stmts (cp)
  "Parse `{ stmt* }` after `{` has been consumed. Returns list of statement forms."
  (push (make-hash-table :test #'equal) (cparser-local-types-stack cp))
  (cp-push-scope cp)
  (let ((stmts '()))
    (loop until (or (cp-eof-p cp) (cp-eat-op cp "}"))
          do (let ((s (parse-statement cp)))
               (cond
                 ((null s) nil)
                 ((and (consp s) (eq (car s) :stmt-list))
                  (dolist (sub (cdr s)) (when sub (push sub stmts))))
                 (t (push s stmts)))))
    (cp-pop-scope cp)
    (pop (cparser-local-types-stack cp))
    (nreverse stmts)))

(defun skip-brace-elided-element (items ty)
  "Consume one element of C type TY from flat initializer list ITEMS (C99 §6.7.9).
Returns remaining ITEMS."
  (let ((rty (resolve-named-aggregate ty)))
    (cond
      ((null items) nil)
      ;; Braced sub-initializer or compound literal always consumes exactly 1 item
      ((and (consp (car items)) (member (caar items) '(:init-list :compound-lit)))
       (cdr items))
      ;; String literal initializing char/wchar array consumes 1 item
      ((and (array-type-p rty)
            (consp (car items))
            (member (caar items) '(:str :wstr)))
       (cdr items))
      ((struct-type-p rty)
       (let ((rem items))
         (dolist (sl (struct-type-slots rty) rem)
           (unless (or (eql (slot-bit-width sl) 0)
                       (and (null (slot-name sl)) (slot-bit-width sl)))
             (when rem
               (setf rem (skip-brace-elided-element rem (slot-type sl))))))))
      ((union-type-p rty)
       (let ((sl0 (first (struct-type-slots-or-union rty))))
         (if sl0
             (skip-brace-elided-element items (slot-type sl0))
             (cdr items))))
      ((array-type-p rty)
       (let* ((dims (array-type-dimensions rty))
              (n    (or (first dims) 1))
              (sub-ty (if (cdr dims)
                          (make-array-type :element-type (array-type-element-type rty)
                                           :dimensions (cdr dims))
                          (array-type-element-type rty)))
              (rem items))
         (dotimes (_ n rem)
           (when rem
             (setf rem (skip-brace-elided-element rem sub-ty))))))
      (t (cdr items)))))

(defun struct-type-slots-or-union (rty)
  (cond
    ((struct-type-p rty) (struct-type-slots rty))
    ((union-type-p rty)  (union-type-slots rty))
    (t nil)))

(defun compute-init-array-len (init &optional elem-ty)
  "Compute the array length implied by an initializer (handling C99 designated indices and brace elision)."
  (cond
    ((and (consp init) (member (car init) '(:str :wstr)))
     (1+ (length (second init))))
    ((and (consp init) (eq (car init) :init-list))
     (let* ((items (second init))
            (has-desig (some (lambda (el)
                               (and (consp el)
                                    (member (car el) '(:desig-idx :desig-path :desig-field))))
                             items))
            (r-ety (when elem-ty (resolve-named-aggregate elem-ty))))
       (if (and r-ety (not has-desig)
                (or (struct-type-p r-ety) (union-type-p r-ety) (array-type-p r-ety)))
           ;; C99 §6.7.9 brace-elision aware count
           (let ((count 0)
                 (rem items))
             (loop while rem
                   do (setf rem (skip-brace-elided-element rem r-ety))
                      (incf count))
             (max 1 count))
           (let ((pos 0)
                 (max-len 0))
             (dolist (el items (max 1 max-len))
               (cond
                 ((and (consp el) (eq (car el) :desig-idx))
                  (setf pos (1+ (second el))))
                 ((and (consp el) (eq (car el) :desig-path)
                       (consp (first (second el))) (eq (first (first (second el))) :idx))
                  (setf pos (1+ (second (first (second el))))))
                 (t (incf pos)))
               (when (> pos max-len) (setf max-len pos)))))))
    (t 1)))

(defun parse-static-assert (cp)
  "Parse and evaluate C11 _Static_assert(const-expr [, string-lit]);."
  (cp-next cp) ; consume _Static_assert / static_assert
  (cp-expect-op cp "(")
  (let ((cond-val (parse-const-expr cp))
        (msg ""))
    (when (cp-eat-op cp ",")
      (when (eq (ctok-kind (cp-peek cp)) :str)
        (setf msg (ctok-val (cp-next cp)))))
    (cp-expect-op cp ")")
    (cp-eat-op cp ";")
    (when (zerop cond-val)
      (read-error "_Static_assert failed~@[: ~A~]" (when (> (length msg) 0) msg)))
    nil))

(defun parse-local-decl (cp)
  "Parse local variable declaration(s) inside a block. Returns (:stmt-list ...)."
  (multiple-value-bind (base-ty static-p extern-p typedef-p _pk)
      (parse-decl-specifiers cp)
    (declare (ignore _pk))
    (when (cp-eat-op cp ";")
      (return-from parse-local-decl nil))
    (let ((stmts '()))
      (loop
        (multiple-value-bind (vname vtype fp vp is-fn)
            (parse-declarator cp base-ty)
          (cp-skip-gnu-attrs cp)
          (let ((init (when (cp-eat-op cp "=")
                        (parse-initializer cp))))
            ;; Auto-size unsized array from initializer: int a[] = {1,2,3}; or int a[] = {[10]=1};
            (when (and (array-type-p vtype)
                       (null (first (array-type-dimensions vtype)))
                       init)
              (let* ((rest-dims (cdr (array-type-dimensions vtype)))
                     (ety (if rest-dims
                              (make-array-type :element-type (array-type-element-type vtype)
                                               :dimensions rest-dims)
                              (array-type-element-type vtype))))
                (setf (array-type-dimensions vtype)
                      (cons (compute-init-array-len init ety) rest-dims))))
            (cond
              (typedef-p
               (when vname
                 (cp-record-binding cp (compiler-state-typedefs *compiler-state*) vname vtype)))
              (is-fn
               (when vname
                 (push (list :extern vname fp vtype vp)
                       (cparser-externs-emitted cp))))
              (extern-p
               (when vname
                 (push (list :extern-var vname vtype)
                       (cparser-globals-emitted cp))))
              (static-p
               ;; Promote function-local static variable to file-scope static global!
               (when vname
                 (when (cparser-local-types-stack cp)
                   (setf (gethash vname (first (cparser-local-types-stack cp))) vtype))
                 (let ((mangled (format nil "__sloc_~A_~A_~D"
                                        (or (cparser-cur-fn-name cp) "fn")
                                        vname
                                        (incf (cparser-static-local-idx cp)))))
                   (push (list :global mangled vtype init t)
                         (cparser-globals-emitted cp))
                   (push `(:static-alias ,vname ,mangled ,vtype) stmts))))
              (vname
               (when (cparser-local-types-stack cp)
                 (setf (gethash vname (first (cparser-local-types-stack cp))) vtype))
               (push `(:let ,vname ,vtype ,init) stmts)))))
        (unless (cp-eat-op cp ",")
          (cp-expect-op cp ";")
          (return)))
      `(:stmt-list ,@(nreverse stmts)))))

(defun wrap-stmt-list (s)
  (cond
    ((null s) nil)
    ((and (consp s) (eq (car s) :block)) (second s))
    ((and (consp s) (eq (car s) :stmt-list)) (cdr s))
    (t (list s))))

(defun parse-statement (cp)
  (cond
    ((and (not (cp-eof-p cp)) (eq (ctok-kind (cp-peek cp)) :canto-pragma))
     (let* ((pval (ctok-val (cp-next cp)))
            (st   (parse-statement cp)))
       (cond
         ((and (member pval '(:chord :canon) :test #'eq)
               (consp st) (member (car st) '(:while :for) :test #'eq))
          (append st (list pval)))
         ((and (eq pval :fugue) (consp st) (eq (car st) :block))
          `(:canto-fugue ,(second st)))
         ((eq pval :voice)
          `(:canto-voice ,st))
         (t st))))
    ((cp-eat-op cp ";") nil)
    ((cp-eat-op cp "{")
     `(:block ,(parse-block-stmts cp)))
    ((cp-is-ident cp "if")
     (cp-next cp)
     (cp-expect-op cp "(")
     (let ((cond-ex (parse-expr cp)))
       (cp-expect-op cp ")")
       (let ((then-s (wrap-stmt-list (parse-statement cp)))
             (else-s (when (cp-is-ident cp "else")
                       (cp-next cp)
                       (wrap-stmt-list (parse-statement cp)))))
         `(:if ,cond-ex ,then-s ,else-s))))
    ((cp-is-ident cp "while")
     (cp-next cp)
     (cp-expect-op cp "(")
     (let ((cond-ex (parse-expr cp)))
       (cp-expect-op cp ")")
       `(:while ,cond-ex ,(wrap-stmt-list (parse-statement cp)))))
    ((cp-is-ident cp "do")
     (cp-next cp)
     (let ((body (wrap-stmt-list (parse-statement cp))))
       (unless (cp-is-ident cp "while")
         (read-error "Expected 'while' after 'do' body at line ~D" (ctok-line (cp-peek cp))))
       (cp-next cp)
       (cp-expect-op cp "(")
       (let ((cond-ex (parse-expr cp)))
         (cp-expect-op cp ")")
         (cp-expect-op cp ";")
         `(:do-while ,body ,cond-ex))))
    ((cp-is-ident cp "for")
     (cp-next cp)
     (cp-expect-op cp "(")
     (let* ((init-stmts
              (cond
                ((cp-eat-op cp ";") nil)
                ((c-type-start-p cp) (wrap-stmt-list (parse-local-decl cp)))
                (t (let ((e (parse-expr cp)))
                     (cp-expect-op cp ";")
                     (list `(:expr-stmt ,e))))))
            (cond-ex (if (cp-eat-op cp ";")
                         nil
                         (prog1 (parse-expr cp) (cp-expect-op cp ";"))))
            (step-stmts (if (cp-eat-op cp ")")
                            nil
                            (prog1 (list `(:expr-stmt ,(parse-expr cp)))
                              (cp-expect-op cp ")"))))
            (body (wrap-stmt-list (parse-statement cp))))
       `(:for ,init-stmts ,cond-ex ,step-stmts ,body)))
    ((cp-is-ident cp "switch")
     (cp-next cp)
     (cp-expect-op cp "(")
     (let ((expr (parse-expr cp)))
       (cp-expect-op cp ")")
       `(:switch ,expr ,(wrap-stmt-list (parse-statement cp)))))
    ((cp-is-ident cp "case")
     (cp-next cp)
     (let ((v (parse-const-expr cp)))
       (cp-expect-op cp ":")
       (let ((after (unless (or (cp-eof-p cp) (cp-is-op cp "}"))
                      (parse-statement cp))))
         `(:stmt-list (:case ,v)
                      ,@(if (and (consp after) (eq (car after) :stmt-list))
                            (cdr after)
                            (when after (list after)))))))
    ((and (cp-is-ident cp "default") (cp-is-op cp ":" 1))
     (cp-next cp)
     (cp-next cp) ; eat ':'
     (let ((after (unless (or (cp-eof-p cp) (cp-is-op cp "}"))
                    (parse-statement cp))))
       `(:stmt-list (:default)
                    ,@(if (and (consp after) (eq (car after) :stmt-list))
                          (cdr after)
                          (when after (list after))))))
    ((cp-is-ident cp "break")
     (cp-next cp) (cp-expect-op cp ";") '(:break))
    ((cp-is-ident cp "continue")
     (cp-next cp) (cp-expect-op cp ";") '(:continue))
    ((cp-is-ident cp "return")
     (cp-next cp)
     (if (cp-eat-op cp ";")
         '(:return nil)
         (let ((e (parse-expr cp)))
           (cp-expect-op cp ";")
           `(:return ,e))))
    ((cp-is-ident cp "goto")
     (cp-next cp)
     (let ((lbl (ctok-val (cp-next cp))))
       (cp-expect-op cp ";")
       `(:goto ,lbl)))
    ((or (cp-is-ident cp "_Static_assert") (cp-is-ident cp "static_assert"))
     (parse-static-assert cp))
    ((or (cp-is-ident cp "asm") (cp-is-ident cp "__asm") (cp-is-ident cp "__asm__"))
     (read-error "Inline assembly (~A) is not supported in CANTO at line ~D"
                 (ctok-val (cp-peek cp)) (ctok-line (cp-peek cp))))
    ;; Labeled statement: `ident : stmt`
    ((and (eq (ctok-kind (cp-peek cp)) :ident)
          (cp-is-op cp ":" 1)
          (not (cp-is-ident cp "default")))
     (let ((lbl (ctok-val (cp-next cp))))
       (cp-next cp) ; eat ':'
       (let ((after (parse-statement cp)))
         `(:stmt-list (:label ,lbl) ,@(wrap-stmt-list after)))))
    ;; Local declaration (C89/C99)
    ((c-type-start-p cp)
     (parse-local-decl cp))
    ;; Expression statement
    (t
     (let ((e (parse-expr cp)))
       (cp-expect-op cp ";")
       `(:expr-stmt ,e)))))

;;; ===========================================================================
;;; 7. Top-Level Translation Unit Parser
;;; ===========================================================================

(defun parse-toplevel-decl (cp)
  (cp-skip-gnu-attrs cp)
  (cond
    ((cp-eat-op cp ";") nil)
    ((or (cp-is-ident cp "_Static_assert") (cp-is-ident cp "static_assert"))
     (parse-static-assert cp))
    (t
     (multiple-value-bind (base-ty static-p extern-p typedef-p _pk inline-p)
         (parse-decl-specifiers cp)
       (declare (ignore _pk))
       (when (cp-eat-op cp ";")
         (return-from parse-toplevel-decl nil))
       (loop
         (multiple-value-bind (name ty fn-params variadic-p is-fn)
             (parse-declarator cp base-ty)
           (cp-skip-gnu-attrs cp)
           (cond
             (typedef-p
              (when name
                (setf (gethash name (compiler-state-typedefs *compiler-state*)) ty)))
             ;; Function definition: `type name(params) { ... }`
             ((and is-fn (cp-is-op cp "{"))
              (cp-next cp)
              (setf (cparser-cur-fn-name cp) name)
              (let ((pframe (make-hash-table :test #'equal)))
                (dolist (pm fn-params)
                  (setf (gethash (car pm) pframe) (cdr pm)))
                (push pframe (cparser-local-types-stack cp)))
              (let ((body (parse-block-stmts cp))
                    (eff-static-p (or static-p (and inline-p (not extern-p)))))
                (pop (cparser-local-types-stack cp))
                (setf (cparser-cur-fn-name cp) nil)
                (setf (gethash name (compiler-state-fn-sigs *compiler-state*))
                      (list fn-params ty variadic-p))
                (push (list :fn name fn-params ty body eff-static-p variadic-p)
                      (cparser-fns-emitted cp)))
              (return))
             ;; Function prototype / extern declaration
             (is-fn
              (when name
                (setf (gethash name (compiler-state-fn-sigs *compiler-state*))
                      (list fn-params ty variadic-p))
                (push (list :extern name fn-params ty variadic-p)
                      (cparser-externs-emitted cp))))
             ;; Global variable declaration / definition
             (t
              (let ((init (when (cp-eat-op cp "=")
                            (parse-initializer cp))))
                ;; Auto-size unsized array from initializer: char *sprnames[] = {"TROO", ...};
                (when (and (array-type-p ty)
                           (null (first (array-type-dimensions ty)))
                           init)
                  (let* ((rest-dims (cdr (array-type-dimensions ty)))
                         (ety (if rest-dims
                                  (make-array-type :element-type (array-type-element-type ty)
                                                   :dimensions rest-dims)
                                  (array-type-element-type ty))))
                    (setf (array-type-dimensions ty)
                          (cons (compute-init-array-len init ety) rest-dims))))
                (when name
                  (setf (gethash name (compiler-state-var-types *compiler-state*)) ty)
                  (unless (and extern-p (null init))
                    (push (list :global name ty init static-p)
                          (cparser-globals-emitted cp)))
                  (when (and extern-p (null init))
                    (push (list :extern-var name ty)
                          (cparser-globals-emitted cp))))))))
         (unless (cp-eat-op cp ",")
           (cp-eat-op cp ";")
           (return)))))))

(defun read-c-unit-from-string (source &optional filename)
  "Parse a C89/C99 translation unit string using the remodeled Vacietis reader.
Returns a plist (:structs ... :externs ... :globals ... :fns ... :state ...)."
  (let* ((*compiler-state* (make-compiler-state))
         (toks (with-input-from-string (s source)
                 (tokenize-c-stream s filename)))
         (cp   (make-cparser :toks toks)))
    (loop until (cp-eof-p cp)
          do (parse-toplevel-decl cp))
    (list :structs (nreverse (cparser-structs-emitted cp))
          :externs (nreverse (cparser-externs-emitted cp))
          :globals (nreverse (cparser-globals-emitted cp))
          :fns     (nreverse (cparser-fns-emitted cp))
          :state   *compiler-state*)))

(defun read-c-unit-from-file (path)
  (let ((text (with-open-file (in path :direction :input :external-format :utf-8)
                (with-output-to-string (out)
                  (loop for line = (read-line in nil nil)
                        while line
                        do (write-line line out))))))
    (read-c-unit-from-string text (namestring path))))
