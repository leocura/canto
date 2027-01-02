;;;; mini-ast.lisp — Lexer, Types, C-ABI Struct Layout, Parser & DAG Prosodic Scheduler
;;;; Part of canto-mini.lisp (loaded in fixed order; zero external dependencies).

(in-package #:canto.mini)

(declaim (ftype function
                parse-lor parse-land parse-cmp parse-bitor parse-bitxor
                parse-bitand parse-shift parse-add parse-mul parse-unary
                parse-postfix parse-primary parse-stmt temp-reg-p))

;;; ===========================================================================
;;; 1. Lexer (Types, Structs, Globals, Strings, Control Flow, Calls)
;;; ===========================================================================

(defstruct tok kind val line)

(defparameter *mini-keywords*
  '(("fn"       . :fn)
    ("extern"   . :extern)
    ("struct"   . :struct)
    ("global"   . :global)
    ("let"      . :let)
    ("if"       . :if)
    ("else"     . :else)
    ("while"    . :while)
    ("break"    . :break)
    ("continue" . :continue)
    ("return"   . :return)
    ("sizeof"   . :sizeof)
    ("raw_goto" . :raw-goto)))

(defun ident-start-p (ch)
  (or (alpha-char-p ch) (char= ch #\_)))

(defun ident-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_)))

(defun hex-digit-p (ch)
  (or (digit-char-p ch)
      (and (characterp ch)
           (find (char-downcase ch) "abcdef"))))

(defun tokenize-mini (src)
  "Tokenize Canto-Mini source into a list of TOK structs."
  (let ((len (length src))
        (i 0)
        (line 1)
        (tokens '()))
    (labels ((peek (&optional (offset 0))
               (let ((idx (+ i offset)))
                 (when (< idx len) (char src idx))))
             (emit (kind val)
               (push (make-tok :kind kind :val val :line line) tokens)))
      (loop while (< i len)
            for ch = (peek)
            do (cond
                 ((char= ch #\Newline)
                  (incf line) (incf i))
                 ((member ch '(#\Space #\Tab #\Return))
                  (incf i))
                 ;; Line comment //
                 ((and (char= ch #\/) (eql (peek 1) #\/))
                  (loop while (and (< i len) (char/= (peek) #\Newline))
                        do (incf i)))
                 ;; String literal "..."
                 ((char= ch #\")
                  (incf i)
                  (let ((s (with-output-to-string (out)
                             (loop while (< i len)
                                   for c = (peek)
                                   do (incf i)
                                      (cond
                                        ((char= c #\") (return))
                                        ((char= c #\\)
                                         (when (< i len)
                                           (let ((e (peek)))
                                             (incf i)
                                             (write-char
                                              (case e
                                                (#\n #\Newline)
                                                (#\t #\Tab)
                                                (#\r #\Return)
                                                (#\0 (code-char 0))
                                                (#\" #\")
                                                (#\\ #\\)
                                                (otherwise e))
                                              out))))
                                        (t (write-char c out)))))))
                    (emit :str s)))
                 ;; 3-char ops
                 ((and (char= ch #\<) (eql (peek 1) #\<) (eql (peek 2) #\<))
                  (emit :rol "<<<") (incf i 3))
                 ((and (char= ch #\.) (eql (peek 1) #\.) (eql (peek 2) #\.))
                  (emit :ellipsis "...") (incf i 3))
                 ;; 2-char ops
                 ((and (char= ch #\-) (eql (peek 1) #\>)) (emit :arrow "->") (incf i 2))
                 ((and (char= ch #\&) (eql (peek 1) #\&)) (emit :land  "&&") (incf i 2))
                 ((and (char= ch #\|) (eql (peek 1) #\|)) (emit :lor   "||") (incf i 2))
                 ((and (char= ch #\<) (eql (peek 1) #\<)) (emit :shl   "<<") (incf i 2))
                 ((and (char= ch #\>) (eql (peek 1) #\>)) (emit :shr   ">>") (incf i 2))
                 ((and (char= ch #\=) (eql (peek 1) #\=)) (emit :eq    "==") (incf i 2))
                 ((and (char= ch #\!) (eql (peek 1) #\=)) (emit :ne    "!=") (incf i 2))
                 ((and (char= ch #\<) (eql (peek 1) #\=)) (emit :le    "<=") (incf i 2))
                 ((and (char= ch #\>) (eql (peek 1) #\=)) (emit :ge    ">=") (incf i 2))
                 ;; Single-char ops & delimiters
                 ((char= ch #\+) (emit :plus   "+") (incf i))
                 ((char= ch #\-) (emit :minus  "-") (incf i))
                 ((char= ch #\*) (emit :star   "*") (incf i))
                 ((char= ch #\/) (emit :slash  "/") (incf i))
                 ((char= ch #\%) (emit :pct    "%") (incf i))
                 ((char= ch #\&) (emit :amp    "&") (incf i))
                 ((char= ch #\|) (emit :pipe   "|") (incf i))
                 ((char= ch #\^) (emit :caret  "^") (incf i))
                 ((char= ch #\~) (emit :tilde  "~") (incf i))
                 ((char= ch #\!) (emit :bang   "!") (incf i))
                 ((char= ch #\<) (emit :lt     "<") (incf i))
                 ((char= ch #\>) (emit :gt     ">") (incf i))
                 ((char= ch #\=) (emit :assign "=") (incf i))
                 ((char= ch #\() (emit :lparen "(") (incf i))
                 ((char= ch #\)) (emit :rparen ")") (incf i))
                 ((char= ch #\{) (emit :lbrace "{") (incf i))
                 ((char= ch #\}) (emit :rbrace "}") (incf i))
                 ((char= ch #\[) (emit :lbrack "[") (incf i))
                 ((char= ch #\]) (emit :rbrack "]") (incf i))
                 ((char= ch #\,) (emit :comma  ",") (incf i))
                 ((char= ch #\:) (emit :colon  ":") (incf i))
                 ((char= ch #\;) (emit :semi   ";") (incf i))
                 ((char= ch #\.) (emit :dot    ".") (incf i))
                 ;; Hex literal 0x...
                 ((and (char= ch #\0)
                       (member (peek 1) '(#\x #\X)))
                  (incf i 2)
                  (let ((start i))
                    (loop while (and (< i len) (hex-digit-p (peek))) do (incf i))
                    (when (= i start)
                      (error "Canto-Mini lex error at L~D: empty hex literal" line))
                    (emit :int (parse-integer (subseq src start i) :radix 16))))
                 ;; Decimal literal
                 ((digit-char-p ch)
                  (let ((start i))
                    (loop while (and (< i len) (digit-char-p (peek))) do (incf i))
                    (emit :int (parse-integer (subseq src start i)))))
                 ;; Identifier / keyword
                 ((ident-start-p ch)
                  (let ((start i))
                    (loop while (and (< i len) (ident-char-p (peek))) do (incf i))
                    (let* ((word (subseq src start i))
                           (kw (assoc word *mini-keywords* :test #'string=)))
                      (if kw
                          (emit (cdr kw) word)
                          (emit :ident word)))))
                 (t
                  (error "Canto-Mini lex error at L~D: unexpected character '~C'" line ch))))
      (emit :eof "")
      (nreverse tokens))))

;;; ===========================================================================
;;; 2. Type System & System V C-ABI Struct Layout
;;; ===========================================================================
;;; Types are pure keyword/string/integer trees (no non-keyword symbols as CARs),
;;; so canto.stage4's walk-ast-tags never mistakes a type for an AST tag:
;;;   (:u8) (:i8) (:u16) (:i16) (:u32) (:i32) (:u64) (:i64) (:void)
;;;   (:ptr <base-type>)
;;;   (:array <elem-type> <count>)
;;;   (:struct "Name")

(defstruct struct-layout
  name
  size
  align
  union-p
  packed-p
  fields) ; list of (field-name type offset size)

(defun float-to-ieee32-bits (val)
  "Convert a CL real to its exact unsigned 32-bit IEEE-754 binary32 bit pattern."
  (let ((sf (coerce val 'single-float)))
    #+sbcl
    (logand (sb-kernel:single-float-bits sf) #xFFFFFFFF)
    #-sbcl
    (let ((sign-bit (if (< (float-sign sf) 0.0f0) #x80000000 0)))
      (if (zerop sf)
          sign-bit
          (multiple-value-bind (sig exp sgn) (integer-decode-float sf)
            (declare (ignore sgn))
            (let* ((bits (integer-length sig))
                   (e    (+ exp bits -1)))
              (cond
                ((> e 127) (logior sign-bit #x7F800000))
                ((< e -126)
                 (let ((shift (- -149 exp)))
                   (logior sign-bit (logand (ash sig (- shift)) #x7FFFFF))))
                (t
                 (let* ((biased (+ e 127))
                        (frac   (logand (ash sig (- 24 bits)) #x7FFFFF)))
                   (logior sign-bit (ash biased 23) frac))))))))))

(defun float-to-ieee64-bits (val)
  "Convert a CL real to its exact unsigned 64-bit IEEE-754 binary64 bit pattern."
  (let ((df (coerce val 'double-float)))
    #+sbcl
    (logior (ash (logand (sb-kernel:double-float-high-bits df) #xFFFFFFFF) 32)
            (logand (sb-kernel:double-float-low-bits df) #xFFFFFFFF))
    #-sbcl
    (let ((sign-bit (if (< (float-sign df) 0.0d0) #x8000000000000000 0)))
      (if (zerop df)
          sign-bit
          (multiple-value-bind (sig exp sgn) (integer-decode-float df)
            (declare (ignore sgn))
            (let* ((bits (integer-length sig))
                   (e    (+ exp bits -1)))
              (cond
                ((> e 1023) (logior sign-bit #x7FF0000000000000))
                ((< e -1022)
                 (let ((shift (- -1074 exp)))
                   (logior sign-bit (logand (ash sig (- shift)) #xFFFFFFFFFFFFF))))
                (t
                 (let* ((biased (+ e 1023))
                        (frac   (logand (ash sig (- 53 bits)) #xFFFFFFFFFFFFF)))
                   (logior sign-bit (ash biased 52) frac))))))))))

(defun float-to-x87-80-bits (val)
  "Convert a CL real (exact rational, integer, or float) to its exact IEEE-754 80-bit
x87 extended precision encoding (values sig64 sign-exp16) with round-to-nearest-even,
subnormals, Inf/NaN, and zero double-float round-trip."
  (cond
    ;; Handle IEEE float NaN / Inf / signed zero explicitly
    ((floatp val)
     #+sbcl
     (when (sb-ext:float-nan-p val)
       (return-from float-to-x87-80-bits (values #xC000000000000000 #x7FFF)))
     #+sbcl
     (when (sb-ext:float-infinity-p val)
       (let ((sign-bit (if (< val 0) #x8000 0)))
         (return-from float-to-x87-80-bits
           (values #x8000000000000000 (logior sign-bit #x7FFF)))))
     (when (zerop val)
       (return-from float-to-x87-80-bits
         (values 0 (if (< (float-sign val) 0) #x8000 0))))
     ;; Finite non-zero float -> exact rational conversion
     (float-to-x87-80-bits (rational val)))
    ;; Exact rational (integer or ratio)
    ((zerop val)
     (values 0 0))
    (t
     (let* ((neg-p    (< val 0))
            (sign-bit (if neg-p #x8000 0))
            (aval     (abs val))
            (num      (numerator aval))
            (den      (denominator aval))
            ;; Compute exact integer e = floor(log2(num / den)) so 2^e <= num/den < 2^(e+1)
            (e        (- (integer-length num) (integer-length den))))
       (if (>= e 0)
           (progn
             (loop while (< num (ash den e)) do (decf e))
             (loop while (>= num (ash den (1+ e))) do (incf e)))
           (progn
             (loop while (< (ash num (- e)) den) do (decf e))
             (loop while (>= (ash num (- (1+ e))) den) do (incf e))))
       (cond
         ;; Overflow to +/-Inf
         ((> e 16383)
          (values #x8000000000000000 (logior sign-bit #x7FFF)))
         ;; Underflow strictly below half of smallest subnormal (2^-16446) -> +/-0
         ((< e -16446)
          (values 0 sign-bit))
         ;; Normal range: -16382 <= e <= 16383
         ((>= e -16382)
          (let* ((shift (- 63 e))
                 (num-s (if (>= shift 0) (ash num shift) num))
                 (den-s (if (>= shift 0) den (ash den (- shift)))))
            (multiple-value-bind (q rem) (floor num-s den-s)
              (let ((rem2 (ash rem 1)))
                (when (or (> rem2 den-s) (and (= rem2 den-s) (oddp q)))
                  (incf q)))
              (when (= q (ash 1 64))
                (setf q (ash 1 63))
                (incf e)
                (when (> e 16383)
                  (return-from float-to-x87-80-bits
                    (values #x8000000000000000 (logior sign-bit #x7FFF)))))
              (values (logand q #xFFFFFFFFFFFFFFFF)
                      (logior sign-bit (logand (+ e 16383) #x7FFF))))))
         ;; Subnormal range: -16446 <= e <= -16383 (biased exp = 0, scale = 2^16445)
         (t
          (let ((num-s (ash num 16445)))
            (multiple-value-bind (q rem) (floor num-s den)
              (let ((rem2 (ash rem 1)))
                (when (or (> rem2 den) (and (= rem2 den) (oddp q)))
                  (incf q)))
              (if (= q (ash 1 63))
                  ;; Rounded up to smallest normal 2^-16382
                  (values q (logior sign-bit 1))
                  (values (logand q #xFFFFFFFFFFFFFFFF) sign-bit))))))))))

(defun type-prim-p (ty)
  (and (consp ty)
       (member (car ty) '(:bool :u8 :i8 :u16 :i16 :u32 :i32 :u64 :i64 :f32 :f64 :f80 :void))))

(defun type-bool-p (ty)
  (and (consp ty) (eq (car ty) :bool)))

(defun type-float-p (ty)
  (and (consp ty) (member (car ty) '(:f32 :f64))))

(defun type-f32-p (ty)
  (and (consp ty) (eq (car ty) :f32)))

(defun type-f64-p (ty)
  (and (consp ty) (eq (car ty) :f64)))

(defun type-f80-p (ty)
  (and (consp ty) (eq (car ty) :f80)))

(defun type-signed-p (ty)
  (and (consp ty) (member (car ty) '(:i8 :i16 :i32 :i64 :f32 :f64 :f80))))

(defun type-64-p (ty)
  (and (consp ty) (member (car ty) '(:i64 :u64 :ptr :fn-ptr))))

(defun type-ptr-p (ty)
  (and (consp ty) (eq (car ty) :ptr)))

(defun type-fn-ptr-p (ty)
  (and (consp ty) (eq (car ty) :fn-ptr)))

(defun type-array-p (ty)
  (and (consp ty) (eq (car ty) :array)))

(defun type-struct-p (ty)
  (and (consp ty) (eq (car ty) :struct)))

(defun type-union-p (ty)
  (and (consp ty) (eq (car ty) :union)))

(defun type-aggregate-p (ty)
  (or (type-struct-p ty) (type-union-p ty)))

(defun array-decay-type (ty)
  (if (type-array-p ty)
      (if (cdddr ty)
          `(:ptr (:array ,(second ty) ,@(cdddr ty)))
          `(:ptr ,(second ty)))
      ty))

(defun type-pointee (ty)
  (cond
    ((type-ptr-p ty) (second ty))
    ((type-array-p ty)
     (if (cdddr ty)
         `(:array ,(second ty) ,@(cdddr ty))
         (second ty)))
    ;; Untyped parameter indexed as array defaults to 32-bit element stride
    (t '(:i32))))

(defun align-up (n align)
  (if (<= align 1)
      n
      (* align (ceiling n align))))

(defun type-size (ty struct-table)
  (cond
    ((null ty) 4)
    (t
     (ecase (car ty)
       ((:bool :u8 :i8)   1)
       ((:u16 :i16) 2)
       ((:u32 :i32 :f32) 4)
       ((:u64 :i64 :f64) 8)
       ((:f80 :i128 :u128 :f128) 16)
       (:void       0)
       ((:ptr :fn-ptr) 8)
       (:array      (* (third ty) (type-size (second ty) struct-table)))
       ((:struct :union)
        (let ((lay (gethash (second ty) struct-table)))
          (if lay (struct-layout-size lay) 8)))))))

(defun type-align (ty struct-table)
  (cond
    ((null ty) 4)
    (t
     (ecase (car ty)
       ((:bool :u8 :i8)   1)
       ((:u16 :i16) 2)
       ((:u32 :i32 :f32) 4)
       ((:u64 :i64 :f64) 8)
       ((:f80 :i128 :u128 :f128) 16)
       (:void       1)
       ((:ptr :fn-ptr) 8)
       (:array      (type-align (second ty) struct-table))
       ((:struct :union)
        (let ((lay (gethash (second ty) struct-table)))
          (if lay (struct-layout-align lay) 8)))))))

(defun compute-struct-layouts (struct-defs)
  "Compute System V AMD64 C-ABI field offsets, bitfield packing, alignment, and tail-padded size for structs & unions.
Each field entry is (fname fty byte-off storage-size bit-off bit-width) where bit-off/bit-width are NIL for regular fields."
  (let ((table (make-hash-table :test #'equal)))
    ;; Pre-seed placeholders for forward/mutually-recursive pointer references
    (dolist (sd struct-defs)
      (let ((name (second sd))
            (union-p (member (car sd) '(mini-union typed-union))))
        (unless (gethash name table)
          (setf (gethash name table)
                (make-struct-layout :name name :size 0 :align 1 :union-p union-p :fields '())))))
    ;; Iterate until nested struct/union sizes and alignments converge
    (loop repeat (max 2 (1+ (length struct-defs)))
          for changed = nil
          do (dolist (sd struct-defs)
               (let* ((union-p  (member (car sd) '(mini-union typed-union)))
                      (name     (second sd))
                      (fspecs   (third sd))
                      (packed-p (fourth sd))
                      (prev     (gethash name table))
                      (prev-sz  (when prev (struct-layout-size prev)))
                      (prev-al  (when prev (struct-layout-align prev))))
                 (when fspecs
                   (if union-p
                       (let ((max-sz 0)
                             (max-al 1)
                             (fields '()))
                         (dolist (fs fspecs)
                           (let* ((fname  (first fs))
                                  (fty    (second fs))
                                  (bw     (when (eq (third fs) :bf) (fourth fs)))
                                  (falign (when (eq (third fs) :align) (fourth fs)))
                                  (fal    (max (or falign 1) (if packed-p 1 (type-align fty table))))
                                  (fsz    (type-size fty table)))
                             (unless (and bw (string= fname ""))
                               (when (> fal max-al) (setf max-al fal)))
                             (when (> fsz max-sz) (setf max-sz fsz))
                             (if bw
                                 (when (> bw 0)
                                   (push (list fname fty 0 fsz 0 bw) fields))
                                 (push (list fname fty 0 fsz nil nil) fields))))
                         (let* ((total-sz (max 1 (align-up max-sz max-al)))
                                (final-al max-al))
                           (when (or (not (eql total-sz prev-sz)) (not (eql final-al prev-al)))
                             (setf changed t))
                           (setf (gethash name table)
                                 (make-struct-layout :name name
                                                     :size total-sz
                                                     :align final-al
                                                     :union-p t
                                                     :packed-p packed-p
                                                     :fields (nreverse fields)))))
                       (let ((bit-off 0)
                             (max-al  1)
                             (fields  '()))
                         (dolist (fs fspecs)
                           (let* ((fname  (first fs))
                                  (fty    (second fs))
                                  (bw     (when (eq (third fs) :bf) (fourth fs)))
                                  (falign (when (eq (third fs) :align) (fourth fs)))
                                  (fal    (max (or falign 1) (if packed-p 1 (type-align fty table))))
                                  (fsz    (type-size fty table)))
                             (cond
                               ((null bw)
                                (setf bit-off (align-up bit-off (* 8 fal)))
                                (when (> fal max-al) (setf max-al fal))
                                (push (list fname fty (floor bit-off 8) fsz nil nil) fields)
                                (incf bit-off (* 8 fsz)))
                               ((= bw 0)
                                ;; Zero-width bitfield forces alignment to next storage unit boundary
                                (let ((ubits (max 8 (* 8 (max 1 fsz)))))
                                  (setf bit-off (align-up bit-off ubits))))
                               (t
                                (unless (string= fname "")
                                  (when (> fal max-al) (setf max-al fal)))
                                (let ((ubits (max 8 (* 8 (max 1 fsz)))))
                                  (if packed-p
                                      (let* ((byte-off (floor bit-off 8))
                                             (boff     (mod bit-off 8))
                                             (need-bytes (ceiling (+ boff bw) 8))
                                             (ssz (cond ((<= need-bytes 1) 1)
                                                        ((<= need-bytes 2) 2)
                                                        ((<= need-bytes 4) 4)
                                                        (t 8))))
                                        (push (list fname fty byte-off ssz boff bw) fields)
                                        (incf bit-off bw))
                                      (let ((unit-start (* ubits (floor bit-off ubits))))
                                        (when (> (+ (- bit-off unit-start) bw) ubits)
                                          (setf bit-off (+ unit-start ubits)))
                                        (let* ((unit-byte (* (max 1 fsz) (floor bit-off ubits)))
                                               (boff      (mod bit-off ubits)))
                                          (push (list fname fty unit-byte (max 1 fsz) boff bw) fields)
                                          (incf bit-off bw)))))))))
                         (let* ((total-sz (if (null fields)
                                              0
                                              (max 1 (align-up (ceiling bit-off 8) max-al))))
                                (final-al max-al))
                           (when (or (not (eql total-sz prev-sz)) (not (eql final-al prev-al)))
                             (setf changed t))
                           (setf (gethash name table)
                                 (make-struct-layout :name name
                                                     :size total-sz
                                                     :align final-al
                                                     :union-p nil
                                                     :packed-p packed-p
                                                     :fields (nreverse fields)))))))))
          unless changed do (return))
    table))

(defun sysv-merge-class (c1 c2)
  "System V AMD64 ABI §3.2.3 eightbyte class merge rule."
  (cond
    ((eq c1 c2) c1)
    ((eq c1 :no-class) c2)
    ((eq c2 :no-class) c1)
    ((or (eq c1 :memory) (eq c2 :memory)) :memory)
    ((or (eq c1 :integer) (eq c2 :integer)) :integer)
    (t :sse)))

(defun classify-sysv-aggregate (ty struct-table)
  "Classify a struct/union type for System V AMD64 pass/return.
Returns (:memory) for size > 16 or unaligned packed aggregates,
or a 1..2 element list of :integer / :sse eightbyte classes."
  (let* ((sz (type-size ty struct-table))
         (lay (when (type-aggregate-p ty) (gethash (second ty) struct-table))))
    (cond
      ((or (null lay) (> sz 16) (struct-layout-packed-p lay))
       '(:memory))
      (t
       (let* ((n-eb (if (> sz 8) 2 1))
              (eb   (make-array n-eb :initial-element :no-class)))
         (labels ((mark-ty (fty base-off)
                    (cond
                      ((type-f80-p fty)
                       (dotimes (i n-eb)
                         (setf (aref eb i) :memory)))
                      ((type-float-p fty)
                       (let ((idx (floor base-off 8)))
                         (when (< idx n-eb)
                           (setf (aref eb idx) (sysv-merge-class (aref eb idx) :sse)))))
                      ((type-array-p fty)
                       (let* ((ety (second fty))
                              (cnt (or (third fty) 0))
                              (esz (max 1 (type-size ety struct-table))))
                         (dotimes (i cnt)
                           (mark-ty ety (+ base-off (* i esz))))))
                      ((type-aggregate-p fty)
                       (let ((slay (gethash (second fty) struct-table)))
                         (when slay
                           (dolist (f (struct-layout-fields slay))
                             (if (sixth f)
                                 (let ((idx (floor (+ base-off (third f)) 8)))
                                   (when (< idx n-eb)
                                     (setf (aref eb idx) (sysv-merge-class (aref eb idx) :integer))))
                                 (mark-ty (second f) (+ base-off (third f))))))))
                      (t
                       (let ((idx (floor base-off 8)))
                         (when (< idx n-eb)
                           (setf (aref eb idx) (sysv-merge-class (aref eb idx) :integer))))))))
           (mark-ty ty 0))
         (let ((res (loop for i from 0 below n-eb
                          for c = (aref eb i)
                          collect (if (eq c :no-class) :integer c))))
           (if (member :memory res) '(:memory) res)))))))

(defun find-struct-field (struct-name field-name struct-table)
  "Find FIELD-NAME in STRUCT-NAME, recursing into unnamed nested structs/unions."
  (let ((lay (gethash struct-name struct-table)))
    (when lay
      (or (assoc field-name (struct-layout-fields lay) :test #'string=)
          (dolist (f (struct-layout-fields lay))
            (when (and (string= (first f) "") (type-aggregate-p (second f)))
              (let ((sub (find-struct-field (second (second f)) field-name struct-table)))
                (when sub
                  (return (list (first sub) (second sub)
                                (+ (third f) (third sub))
                                (fourth sub) (fifth sub) (sixth sub)))))))))))

(defun lookup-struct-field (struct-name field-name struct-table)
  (let ((lay (gethash struct-name struct-table)))
    (unless lay (error "Unknown struct/union '~A'" struct-name))
    (or (find-struct-field struct-name field-name struct-table)
        (error "Struct/union '~A' has no field '~A'" struct-name field-name))))

;;; ===========================================================================
;;; 3. Recursive-Descent Parser -> Layer 6 AST (MiniSurface)
;;; ===========================================================================

(defstruct pstate tokens)

(defun p-peek (ps &optional (n 0))
  (nth n (pstate-tokens ps)))

(defun p-kind (ps &optional (n 0))
  (let ((tk (p-peek ps n)))
    (if tk (tok-kind tk) :eof)))

(defun p-next (ps)
  (pop (pstate-tokens ps)))

(defun p-expect (ps kind)
  (let ((tk (p-peek ps)))
    (unless (and tk (eq (tok-kind tk) kind))
      (error "Canto-Mini parse error at L~D: expected ~A, got ~A (~S)"
             (if tk (tok-line tk) 0) kind (if tk (tok-kind tk) :eof) (if tk (tok-val tk) "")))
    (p-next ps)))

(defun parse-type (ps)
  "Parse type syntax: *T, u8/i8/u16/i16/i32/u32/i64/u64/void, StructName, or T[N]."
  (let ((base
          (cond
            ((eq (p-kind ps) :star)
             (p-next ps)
             `(:ptr ,(parse-type ps)))
            ((eq (p-kind ps) :ident)
             (let ((w (tok-val (p-next ps))))
               (cond
                 ((string= w "u8")   '(:u8))
                 ((string= w "i8")   '(:i8))
                 ((string= w "u16")  '(:u16))
                 ((string= w "i16")  '(:i16))
                 ((string= w "u32")  '(:u32))
                 ((string= w "i32")  '(:i32))
                 ((string= w "u64")  '(:u64))
                 ((string= w "i64")  '(:i64))
                 ((string= w "void") '(:void))
                 (t `(:struct ,w)))))
            (t
             (error "Canto-Mini parse error at L~D: expected type, got ~A"
                    (tok-line (p-peek ps)) (p-kind ps))))))
    (if (eq (p-kind ps) :lbrack)
        (progn
          (p-next ps)
          (let ((cnt (tok-val (p-expect ps :int))))
            (p-expect ps :rbrack)
            `(:array ,base ,cnt)))
        base)))

(defun parse-expr (ps)
  (parse-lor ps))

(defun parse-lor (ps)
  (let ((lhs (parse-land ps)))
    (loop while (eq (p-kind ps) :lor)
          do (p-next ps)
             (setf lhs `(mini-lor ,lhs ,(parse-land ps))))
    lhs))

(defun parse-land (ps)
  (let ((lhs (parse-cmp ps)))
    (loop while (eq (p-kind ps) :land)
          do (p-next ps)
             (setf lhs `(mini-land ,lhs ,(parse-cmp ps))))
    lhs))

(defun parse-cmp (ps)
  (let ((lhs (parse-bitor ps)))
    (loop while (member (p-kind ps) '(:eq :ne :lt :le :gt :ge))
          for op = (p-kind ps)
          do (p-next ps)
             (setf lhs `(mini-binop ,op ,lhs ,(parse-bitor ps))))
    lhs))

(defun parse-bitor (ps)
  (let ((lhs (parse-bitxor ps)))
    (loop while (eq (p-kind ps) :pipe)
          do (p-next ps)
             (setf lhs `(mini-binop :or ,lhs ,(parse-bitxor ps))))
    lhs))

(defun parse-bitxor (ps)
  (let ((lhs (parse-bitand ps)))
    (loop while (eq (p-kind ps) :caret)
          do (p-next ps)
             (setf lhs `(mini-binop :xor ,lhs ,(parse-bitand ps))))
    lhs))

(defun parse-bitand (ps)
  (let ((lhs (parse-shift ps)))
    (loop while (eq (p-kind ps) :amp)
          do (p-next ps)
             (setf lhs `(mini-binop :and ,lhs ,(parse-shift ps))))
    lhs))

(defun parse-shift (ps)
  (let ((lhs (parse-add ps)))
    (loop while (member (p-kind ps) '(:shl :shr :rol))
          for op = (p-kind ps)
          do (p-next ps)
             (setf lhs `(mini-binop ,op ,lhs ,(parse-add ps))))
    lhs))

(defun parse-add (ps)
  (let ((lhs (parse-mul ps)))
    (loop while (member (p-kind ps) '(:plus :minus))
          for op = (if (eq (p-kind ps) :plus) :add :sub)
          do (p-next ps)
             (setf lhs `(mini-binop ,op ,lhs ,(parse-mul ps))))
    lhs))

(defun parse-mul (ps)
  (let ((lhs (parse-unary ps)))
    (loop while (member (p-kind ps) '(:star :slash :pct))
          for op = (ecase (p-kind ps)
                     (:star  :mul)
                     (:slash :div)
                     (:pct   :mod))
          do (p-next ps)
             (setf lhs `(mini-binop ,op ,lhs ,(parse-unary ps))))
    lhs))

(defun parse-unary (ps)
  (cond
    ((eq (p-kind ps) :minus)
     (p-next ps)
     `(mini-binop :sub (mini-lit 0) ,(parse-unary ps)))
    ((eq (p-kind ps) :tilde)
     (p-next ps)
     `(mini-binop :xor ,(parse-unary ps) (mini-lit #xFFFFFFFF)))
    ((eq (p-kind ps) :bang)
     (p-next ps)
     `(mini-binop :eq ,(parse-unary ps) (mini-lit 0)))
    ((eq (p-kind ps) :amp)
     (p-next ps)
     `(mini-addr ,(parse-unary ps)))
    ((eq (p-kind ps) :star)
     (p-next ps)
     `(mini-deref ,(parse-unary ps)))
    (t (parse-postfix ps))))

(defun parse-arg-list (ps)
  (p-expect ps :lparen)
  (let ((args '()))
    (unless (eq (p-kind ps) :rparen)
      (push (parse-expr ps) args)
      (loop while (eq (p-kind ps) :comma)
            do (p-next ps)
               (push (parse-expr ps) args)))
    (p-expect ps :rparen)
    (nreverse args)))

(defun parse-postfix (ps)
  (let ((node (parse-primary ps)))
    (loop
      (cond
        ((eq (p-kind ps) :lbrack)
         (p-next ps)
         (let ((idx (parse-expr ps)))
           (p-expect ps :rbrack)
           (setf node `(mini-index ,node ,idx))))
        ((eq (p-kind ps) :arrow)
         (p-next ps)
         (let ((fld (tok-val (p-expect ps :ident))))
           (setf node `(mini-field-ptr ,node ,fld))))
        ((eq (p-kind ps) :dot)
         (p-next ps)
         (let ((fld (tok-val (p-expect ps :ident))))
           (setf node `(mini-field-val ,node ,fld))))
        (t (return node))))))

(defun parse-primary (ps)
  (ecase (p-kind ps)
    (:int
     `(mini-lit ,(tok-val (p-next ps))))
    (:str
     `(mini-str ,(tok-val (p-next ps))))
    (:sizeof
     (p-next ps)
     (p-expect ps :lparen)
     (let ((ty (parse-type ps)))
       (p-expect ps :rparen)
       `(mini-sizeof ,ty)))
    (:ident
     (let ((name (tok-val (p-next ps))))
       (if (eq (p-kind ps) :lparen)
           `(mini-call ,name ,(parse-arg-list ps))
           `(mini-var ,name))))
    (:lparen
     (p-next ps)
     (let ((e (parse-expr ps)))
       (p-expect ps :rparen)
       e))))

(defun parse-block (ps)
  (p-expect ps :lbrace)
  (let ((stmts '()))
    (loop until (member (p-kind ps) '(:rbrace :eof))
          do (push (parse-stmt ps) stmts))
    (p-expect ps :rbrace)
    (nreverse stmts)))

(defun parse-if-stmt (ps)
  (p-expect ps :if)
  (p-expect ps :lparen)
  (let ((cond-e (parse-expr ps)))
    (p-expect ps :rparen)
    (let ((then-body (parse-block ps))
          (else-body (when (eq (p-kind ps) :else)
                       (p-next ps)
                       (if (eq (p-kind ps) :if)
                           (list (parse-if-stmt ps))
                           (parse-block ps)))))
      `(mini-if ,cond-e ,then-body ,else-body))))

(defun parse-stmt (ps)
  (case (p-kind ps)
    (:let
     (p-next ps)
     (let ((name (tok-val (p-expect ps :ident)))
           (ty   nil)
           (init nil))
       (when (eq (p-kind ps) :colon)
         (p-next ps)
         (setf ty (parse-type ps)))
       (when (eq (p-kind ps) :assign)
         (p-next ps)
         (setf init (parse-expr ps)))
       (p-expect ps :semi)
       `(mini-let ,name ,ty ,init)))
    (:if
     (parse-if-stmt ps))
    (:while
     (p-next ps)
     (p-expect ps :lparen)
     (let ((cond-e (parse-expr ps)))
       (p-expect ps :rparen)
       (let ((body (parse-block ps)))
         `(mini-while ,cond-e ,body))))
    (:break
     (p-next ps)
     (p-expect ps :semi)
     '(mini-break))
    (:continue
     (p-next ps)
     (p-expect ps :semi)
     '(mini-continue))
    (:return
     (p-next ps)
     (if (eq (p-kind ps) :semi)
         (progn (p-next ps) '(mini-return nil))
         (let ((expr (parse-expr ps)))
           (p-expect ps :semi)
           `(mini-return ,expr))))
    (:raw-goto
     (p-next ps)
     (let ((target (tok-val (p-expect ps :ident))))
       (p-expect ps :semi)
       `(raw-goto ,target)))
    (otherwise
     ;; Assignment target (var, arr[i], p->f, s.f, *p) or expression statement (e.g. fn call)
     (let ((lhs (parse-expr ps)))
       (cond
         ((eq (p-kind ps) :assign)
          (p-next ps)
          (let ((rhs (parse-expr ps)))
            (p-expect ps :semi)
            `(mini-set ,lhs ,rhs)))
         (t
          (p-expect ps :semi)
          `(mini-expr-stmt ,lhs)))))))

(defun parse-struct-decl (ps)
  (p-expect ps :struct)
  (let ((name (tok-val (p-expect ps :ident)))
        (fields '()))
    (p-expect ps :lbrace)
    (loop until (member (p-kind ps) '(:rbrace :eof))
          do (let ((fname (tok-val (p-expect ps :ident))))
               (p-expect ps :colon)
               (let ((fty (parse-type ps)))
                 (p-expect ps :semi)
                 (push (list fname fty) fields))))
    (p-expect ps :rbrace)
    `(mini-struct ,name ,(nreverse fields))))

(defun parse-global-decl (ps)
  (p-expect ps :global)
  (let ((name (tok-val (p-expect ps :ident)))
        (ty   nil)
        (init nil))
    (p-expect ps :colon)
    (setf ty (parse-type ps))
    (when (eq (p-kind ps) :assign)
      (p-next ps)
      (let ((neg nil))
        (when (eq (p-kind ps) :minus)
          (p-next ps)
          (setf neg t))
        (let ((v (tok-val (p-expect ps :int))))
          (setf init (if neg (- v) v)))))
    (p-expect ps :semi)
    `(mini-global ,name ,ty ,init)))

(defun parse-param-list (ps)
  "Parse parameter list: (a, b) or (a: i32, b: *u8, ...). Returns (values params variadic-p)."
  (p-expect ps :lparen)
  (let ((params '())
        (variadic nil))
    (unless (eq (p-kind ps) :rparen)
      (loop
        (if (eq (p-kind ps) :ellipsis)
            (progn (p-next ps) (setf variadic t) (return))
            (let ((pname (tok-val (p-expect ps :ident)))
                  (pty   '(:i32)))
              (when (eq (p-kind ps) :colon)
                (p-next ps)
                (setf pty (parse-type ps)))
              (push (list pname pty) params)))
        (if (eq (p-kind ps) :comma)
            (p-next ps)
            (return))))
    (p-expect ps :rparen)
    (values (nreverse params) variadic)))

(defun parse-extern-decl (ps)
  (p-expect ps :extern)
  (p-expect ps :fn)
  (let ((name (tok-val (p-expect ps :ident))))
    (multiple-value-bind (params variadic) (parse-param-list ps)
      (let ((ret-ty '(:i32)))
        (when (eq (p-kind ps) :arrow)
          (p-next ps)
          (setf ret-ty (parse-type ps)))
        (p-expect ps :semi)
        `(mini-extern ,name ,params ,ret-ty ,variadic)))))

(defun parse-fn-decl (ps)
  (p-expect ps :fn)
  (let ((name (tok-val (p-expect ps :ident))))
    (multiple-value-bind (params variadic) (parse-param-list ps)
      (declare (ignore variadic))
      (let ((ret-ty '(:i32)))
        (when (eq (p-kind ps) :arrow)
          (p-next ps)
          (setf ret-ty (parse-type ps)))
        (let ((body (parse-block ps)))
          `(mini-fn ,name ,params ,ret-ty ,body))))))

(defun parse-mini-program (src)
  "Parse Canto-Mini source string into Layer 6 (mini-module structs externs globals fns) AST."
  (let ((ps (make-pstate :tokens (tokenize-mini src)))
        (structs '())
        (externs '())
        (globals '())
        (fns     '()))
    (loop until (eq (p-kind ps) :eof)
          do (ecase (p-kind ps)
               (:struct (push (parse-struct-decl ps) structs))
               (:extern (push (parse-extern-decl ps) externs))
               (:global (push (parse-global-decl ps) globals))
               (:fn     (push (parse-fn-decl ps) fns))))
    `(mini-module ,(nreverse structs)
                  ,(nreverse externs)
                  ,(nreverse globals)
                  ,(nreverse fns))))

;;; ===========================================================================
;;; 4. Helpers: Alphabetic Registers, Rhyme Quartets & DAG Prosodic Packer
;;; ===========================================================================

(defparameter *mini-rhyme-quartets*
  '(("rate"  "gate"  "cap"   "trap")
    ("state" "wait"  "map"   "snap")
    ("late"  "date"  "gap"   "wrap")
    ("weight" "fate" "tap"   "lap")
    ("count" "mount" "bound" "round")
    ("sum"   "num"   "done"  "one")
    ("node"  "code"  "go"    "flow")
    ("load"  "mode"  "low"   "row")
    ("check" "deck"  "pen"   "len")
    ("line"  "sign"  "byte"  "write")
    ("bit"   "hit"   "end"   "send")
    ("lock"  "block" "jump"  "bump")
    ("flag"  "tag"   "slot"  "hot")
    ("loop"  "group" "found" "sound")))

(defun select-mini-quartet (idx)
  (nth (mod idx (length *mini-rhyme-quartets*)) *mini-rhyme-quartets*))

(defun idx-to-alpha (n)
  "Convert non-negative integer N to strictly alphabetic tag (a..z, aa..)."
  (let ((chars '())
        (x n))
    (loop
      (multiple-value-bind (q r) (floor x 26)
        (push (code-char (+ (char-code #\a) r)) chars)
        (if (zerop q)
            (return (coerce chars 'string))
            (setf x (1- q)))))))

(defun var-to-reg (name)
  (format nil "%v_~A" name))

(defvar *chord-hint-loops* (make-hash-table :test #'equal)
  "Loop header labels explicitly annotated with `#pragma canto chord`.")

(defun op-stress (kind)
  "Map CFG op keyword to prosodic stress: 0 (unstressed ALU) or 1 (stressed MEM/MUL/FPU/CALL/CTRL)."
  (ecase kind
    ((:mov :select :lea-local :lea-global :lea-str :lea-fn :add-off :cast :fcvt :neg :fneg :bitnot :bswap64
      :add :sub :and :or :xor :shl :shr :rol :cmp :test :fcmp :f80-cmp :pad-alu
      :vbroadcast-f64 :vadd-f64 :vsub-f64) 0)
    ((:load-idx :store-idx :load-off :store-off :vload-off :vstore-off :load-global :store-global
      :load-f80 :store-f80 :mov-f80 :f80-binop :f80-neg :f80-cvt-from :f80-cvt-to
      :memcpy :memzero :alloca :stacksave :stackrestore
      :vload-idx-f64 :vstore-idx-f64 :vmul-f64
      :mul :div :mod :fadd :fsub :fmul :fdiv :call :call-indirect :va-start :va-arg :va-arg-agg :pad-mem-mid :pad-mem-rhyme :br :jmp :ret) 1)))

(defun op-pir-mnemonic (kind)
  (ecase kind
    (:mov "mov")
    ((:lea-local :lea-global :lea-str :lea-fn) "lea")
    (:cast "cast") (:fcvt "fcvt")
    (:select "cmov")
    (:neg "neg") (:fneg "fneg") (:bitnot "not") (:bswap64 "bswap")
    ((:add :add-off) "add") (:sub "sub") (:mul "mul") (:div "div") (:mod "mod")
    (:fadd "fadd") (:fsub "fsub") (:fmul "fmul") (:fdiv "fdiv")
    (:vbroadcast-f64 "vmov") (:vadd-f64 "vadd") (:vsub-f64 "vsub") (:vmul-f64 "vmul")
    (:vload-idx-f64 "vload") (:vstore-idx-f64 "vstore")
    (:and "and") (:or  "or")  (:xor "xor") (:shl "shl") (:shr "shr") (:rol "rol")
    ((:cmp :fcmp :f80-cmp) "cmp")
    (:test "test")
    ((:load-idx :load-off :vload-off :load-global) "load")
    ((:store-idx :store-off :vstore-off :store-global) "store")
    (:load-f80 "f80load") (:store-f80 "f80store") (:mov-f80 "f80mov")
    (:f80-binop "f80op") (:f80-neg "f80neg") ((:f80-cvt-to :f80-cvt-from) "f80cvt")
    (:memcpy "memcpy") (:memzero "memzero")
    (:va-start "vastart") ((:va-arg :va-arg-agg) "vaarg")
    (:alloca "alloca") (:stacksave "stacksave") (:stackrestore "stackrestore")
    ((:call :call-indirect) "call")
    (:pad-alu "xor") (:pad-mem-mid "mul") (:pad-mem-rhyme "mul")
    (:br "br") (:jmp "jmp") (:ret "ret")))

(defun reg-operand-p (x)
  (and (stringp x) (> (length x) 0) (char= (char x 0) #\%)))

(defun collect-regs-in-list (xs)
  (loop for x in xs
        if (reg-operand-p x) collect x
        else if (consp x) append (collect-regs-in-list x)))

(defun local-var-reg-p (r)
  (and (stringp r) (>= (length r) 3) (string= (subseq r 0 3) "%v_")))

(defun cfg-op-reads (op)
  "Return list of virtual registers (and :mem for memory/call/addressable-local ops) read by CFG-OP."
  ;; cfg-op shape: (cfg-op kind dst args...)
  (let* ((kind (second op))
         (dst  (third op))
         (args (cdddr op))
         (regs (collect-regs-in-list args))
         (base (case kind
                 ((:load-idx :vload-idx-f64 :load-off :vload-off :load-global :load-f80 :f80-cmp :f80-cvt-to :call :call-indirect :va-start :va-arg :alloca :stacksave) (cons :mem regs))
                 ((:store-idx :vstore-idx-f64 :store-off :vstore-off :store-global :store-f80 :mov-f80 :f80-binop :f80-neg :f80-cvt-from :memcpy :memzero :va-arg-agg :stackrestore)
                  (cons :mem (if (reg-operand-p dst) (cons dst regs) regs)))
                 (otherwise regs))))
    (if (and (not (member :mem base :test #'eq))
             (some #'local-var-reg-p regs))
        (cons :mem base)
        base)))

(defun cfg-op-writes (op)
  "Return list of virtual registers (and :mem for stores/calls/volatile/addressable-locals) written by CFG-OP."
  (let ((kind (second op))
        (dst  (third op)))
    (case kind
      ((:store-idx :vstore-idx-f64 :store-off :vstore-off :store-global :store-f80 :mov-f80 :f80-binop :f80-neg :f80-cvt-from :memcpy :memzero :stackrestore) (list :mem))
      ((:vload-off :call :call-indirect :va-start :va-arg :va-arg-agg :alloca :stacksave) (if (reg-operand-p dst) (list :mem dst) (list :mem)))
      (otherwise (cond
                   ((local-var-reg-p dst) (list :mem dst))
                   ((reg-operand-p dst)   (list dst))
                   (t nil))))))

(defun ops-conflict-p (earlier later)
  "True if EARLIER and LATER have a RAW, WAR, WAW, or memory/call ordering dependency."
  (let ((w1 (cfg-op-writes earlier))
        (r1 (cfg-op-reads  earlier))
        (w2 (cfg-op-writes later))
        (r2 (cfg-op-reads  later)))
    (or (intersection w1 r2 :test #'equal)
        (intersection r1 w2 :test #'equal)
        (intersection w1 w2 :test #'equal))))

(defun coupled-cmp-select-consumer (op pending)
  "If OP is a :cmp or :test defining a temp used solely by a :select in PENDING, return that :select op."
  (when (and (member (second op) '(:cmp :test) :test #'eq) (temp-reg-p (third op)))
    (let ((dst (third op))
          (sel nil)
          (uses 0))
      (dolist (p pending)
        (unless (eq p op)
          (when (member dst (cfg-op-reads p) :test #'equal)
            (incf uses)
            (when (and (eq (second p) :select) (equal (fourth p) dst))
              (setf sel p)))))
      (when (and sel (= uses 1))
        sel))))

(defun pick-ready-op (pending target-stress &key preferred-op (allow-coupled-cmp t))
  "Dependency-DAG lookahead: return a ready op in PENDING with TARGET-STRESS, or NIL.
Keeps coupled (:cmp/:test -> :select) pairs adjacent by deferring :cmp/:test until :select's
other dependencies are scheduled, prioritizes PREFERRED-OP next, and prefers ready ops that
unblock a waiting op of the opposite stress class (improving strict-meter packing density)."
  (labels ((ready-p (op)
             (let ((prior '()))
               (dolist (p pending)
                 (when (eq p op) (return))
                 (push p prior))
               (not (some (lambda (prev) (ops-conflict-p prev op)) prior))))
           (unblocks-opposite-stress-p (op)
             (let ((opp (- 1 target-stress))
                   (ws (cfg-op-writes op)))
               (when ws
                 (some (lambda (p)
                         (and (not (eq p op))
                              (= (op-stress (second p)) opp)
                              (intersection ws (cfg-op-reads p) :test #'equal)))
                       pending))))
           (cmp-blocked-by-select-p (op)
             (let ((sel (coupled-cmp-select-consumer op pending)))
               (when sel
                 (or (not allow-coupled-cmp)
                     ;; Defer :cmp/:test until every op before :select (other than :cmp/:test itself)
                     ;; that conflicts with :select has already been scheduled.
                     (let ((prior '()))
                       (dolist (p pending)
                         (when (eq p sel) (return))
                         (unless (eq p op) (push p prior)))
                       (some (lambda (prev) (ops-conflict-p prev sel)) prior)))))))
    ;; 1. If a coupled :select was just unlocked by its :cmp/:test, emit it immediately.
    (when (and preferred-op
               (= (op-stress (second preferred-op)) target-stress)
               (member preferred-op pending :test #'eq)
               (ready-p preferred-op))
      (return-from pick-ready-op preferred-op))
    ;; 2. Normal ready scan: defer coupled :cmp/:test, and prefer ops that unblock opposite stress.
    (let ((first-ready nil)
          (fallback-cmp nil))
      (dolist (op pending)
        (when (and (= (op-stress (second op)) target-stress) (ready-p op))
          (if (cmp-blocked-by-select-p op)
              (unless fallback-cmp (setf fallback-cmp op))
              (progn
                (when (unblocks-opposite-stress-p op)
                  (return-from pick-ready-op op))
                (unless first-ready (setf first-ready op))))))
      (when first-ready
        (return-from pick-ready-op first-ready))
      ;; 3. If nothing else is ready and allow-coupled-cmp is T, don't deadlock on a deferred :cmp/:test.
      (when (and allow-coupled-cmp fallback-cmp
                 (let ((sel (coupled-cmp-select-consumer fallback-cmp pending)))
                   (not (some (lambda (prev)
                                (and (not (eq prev fallback-cmp))
                                     (not (eq prev sel))
                                     (ops-conflict-p prev sel)))
                              pending))))
        fallback-cmp))))

(defun simulate-meter-prefix (pending prefix line-idx)
  "Dry-run scheduling PREFIX stresses against PENDING without mutating PENDING.
Returns (values real-count total-pads total-ops)."
  (let ((sim (copy-list pending))
        (real 0)
        (pref nil))
    (loop for cell on prefix
          for st = (car cell)
          for next-st = (cadr cell)
          for allow-cmp = (and next-st (= next-st 0))
          do (let ((chosen (pick-ready-op sim st :preferred-op pref :allow-coupled-cmp allow-cmp)))
               (setf pref nil)
               (when chosen
                 (setf pref (coupled-cmp-select-consumer chosen sim))
                 (setf sim (remove chosen sim :count 1))
                 (incf real))))
    (let* ((plen (length prefix))
           (prefix-pads (- plen real))
           (ends-with-term (and (null sim) (oddp line-idx)))
           (total-pads (+ prefix-pads (if ends-with-term 0 1))))
      (values real total-pads (1+ plen)))))

(defun choose-line-meter (pending line-idx allow-6op-p &key hot-p)
  "Select the minimum-pad valid CANTO meter prefix for the next line:
  - Anapestic (0 0 1 0 0 [1]) in 6/8 when ALU-dense and couplet byte budget allows
  - Choriambic (1 0 0 [1]) in 4/4 when memory/mul-leading ops reduce pads or avoid leading pad
  - Iambic (0 1 0 [1]) in 4/4 as the balanced default.
When HOT-P is true (loop depth >= 1), prioritize strict pad-density reduction aggressively."
  (multiple-value-bind (i-real i-pads i-tot) (simulate-meter-prefix pending '(0 1 0) line-idx)
    (multiple-value-bind (c-real c-pads c-tot) (simulate-meter-prefix pending '(1 0 0) line-idx)
      (let ((best-prefix '(0 1 0))
            (best-real i-real)
            (best-pads i-pads)
            (best-tot  i-tot))
        ;; Prefer Choriambic (1 0 0 1) when it packs more real ops or avoids leading ALU pad on stress-1 head
        (when (or (> c-real i-real)
                  (and (= c-real i-real)
                       (< c-pads i-pads))
                  (and (= c-real i-real)
                       (= c-pads i-pads)
                       pending
                       (= (op-stress (second (first pending))) 1)))
          (setf best-prefix '(1 0 0)
                best-real   c-real
                best-pads   c-pads
                best-tot    c-tot))
        ;; Prefer Anapestic (0 0 1 0 0 1) in 6/8 when couplet budget permits and pad density strictly drops
        ;; (or ties in pad density while packing strictly more real ops into fewer stanzas)
        (when (and allow-6op-p (>= (length pending) (if hot-p 2 3)))
          (multiple-value-bind (a-real a-pads a-tot) (simulate-meter-prefix pending '(0 0 1 0 0) line-idx)
            (when (and (>= a-real (if hot-p 2 3))
                       (or (< (* a-pads best-tot) (* best-pads a-tot))
                           (and (= (* a-pads best-tot) (* best-pads a-tot))
                                (> a-real best-real))))
              (setf best-prefix '(0 0 1 0 0)))))
        best-prefix))))

(defun ritornello-block-label-p (blk-label)
  "Return T if BLK-LABEL is a Ritornello refrain block (deduplicated tail or shared epilogue)."
  (and (stringp blk-label)
       (not (null (search "ritornello" blk-label :test #'char-equal)))))

(defun find-br-cmp-op (ops term)
  "If TERM is (cfg-br cond ...) and OPS contains a single-use :cmp/:test defining COND
with no subsequent conflicting op in OPS, return that op so the scheduler can
right-align it directly before cfg-br (preserving cmp/test+jcc fusion in --meter=strict)."
  (when (and (eq (car term) 'cfg-br) ops)
    (let* ((cond-reg (second term))
           (cmp-op (find-if (lambda (op)
                              (and (member (second op) '(:cmp :test) :test #'eq)
                                   (equal (third op) cond-reg)))
                            ops :from-end t)))
      (when cmp-op
        (let ((after (cdr (member cmp-op ops :test #'eq))))
          (unless (some (lambda (op) (ops-conflict-p cmp-op op)) after)
            cmp-op))))))

(defun schedule-block-to-stanzas (fn-name block-label ops term stanza-counter-cell &key pinned-quartet-idx hot-p)
  "Adaptive multi-meter DAG scheduler: packs OPS + TERM into Stage-1-verified
4/4 Iambic (0 1 0 1), 4/4 Choriambic (1 0 0 1), or 6/8 Anapestic (0 0 1 0 0 1)
stanzas (couplets <= 48B or quatrains <= 64B) with exact AABB/AA CMU rhymes.
When PINNED-QUARTET-IDX is non-nil (Ritornello refrain), pins the stanza's
end-rhyme quartet to the function's home refrain rhyme."
  (let* ((br-cmp (find-br-cmp-op ops term))
         (pending (if br-cmp (remove br-cmp (copy-list ops) :count 1 :test #'eq) (copy-list ops)))
         (stanzas '())
         (cur-lines '())
         (cur-quartet nil)
         (cur-has-6op nil)
         (real-scheduled 0)
         (dag-reordered 0)
         (pad-count 0)
         (preferred-next nil))
    (labels ((ensure-quartet ()
               (unless cur-quartet
                 (if pinned-quartet-idx
                     (setf cur-quartet (select-mini-quartet pinned-quartet-idx))
                     (progn
                       (setf cur-quartet (select-mini-quartet (car stanza-counter-cell)))
                       (incf (car stanza-counter-cell))))))
             (line-rhyme-word (line-idx)
               (nth (mod line-idx 4) cur-quartet))
             (take-op (stress &optional (allow-coupled-cmp t))
               (let ((chosen (pick-ready-op pending stress
                                            :preferred-op preferred-next
                                            :allow-coupled-cmp allow-coupled-cmp)))
                 (setf preferred-next nil)
                 (when chosen
                   (setf preferred-next (coupled-cmp-select-consumer chosen pending))
                   (unless (eq chosen (first pending))
                     (incf dag-reordered))
                   (setf pending (remove chosen pending :count 1))
                   (incf real-scheduled))
                 chosen))
             (flush-stanza (stanza-sub-idx)
               (when cur-lines
                 (let ((sname (if (zerop stanza-sub-idx)
                                  (format nil "~A_~A" fn-name block-label)
                                  (format nil "~A_~A_s~D" fn-name block-label stanza-sub-idx))))
                   (push `(sched-stanza ,sname ,(nreverse cur-lines)) stanzas)
                   (setf cur-lines '()
                         cur-quartet nil
                         cur-has-6op nil)))))
      (let ((sub-idx 0)
            (term-emitted nil))
        (loop until term-emitted
              do (ensure-quartet)
                 (let* ((line-idx (length cur-lines))
                        (rword (line-rhyme-word line-idx))
                        ;; 6-op (24B) lines are permitted in 2-line couplets (<= 48B <= 64B fixed32 budget)
                        (allow-6op-p (< line-idx 2))
                        (prefix (choose-line-meter pending line-idx allow-6op-p :hot-p hot-p))
                        (plen (length prefix))
                        ;; Reserve the final stress-0 beat on an odd line when br-cmp is pending
                        ;; and all non-br-cmp ops can finish before that final beat.
                        (place-br-cmp-here
                          (and br-cmp
                               (oddp line-idx)
                               (let ((sim (copy-list pending)))
                                 (dolist (st (butlast prefix))
                                   (let ((c (pick-ready-op sim st)))
                                     (when c (setf sim (remove c sim :count 1)))))
                                 (null sim))))
                        (line-ops
                          (loop for cell on prefix
                                for idx from 0
                                for st = (car cell)
                                for next-st = (cadr cell)
                                for allow-cmp = (and next-st (= next-st 0))
                                collect (if (and place-br-cmp-here (= idx (1- plen)))
                                            (progn
                                              (incf real-scheduled)
                                              (let ((op br-cmp))
                                                (setf br-cmp nil)
                                                `(sched-op ,@(cdr op))))
                                            (let ((chosen (take-op st allow-cmp)))
                                              (if chosen
                                                  `(sched-op ,@(cdr chosen))
                                                  (progn
                                                    (incf pad-count)
                                                    (if (= st 0)
                                                        '(sched-op :pad-alu "%pad" "%pad" "%pad")
                                                        '(sched-op :pad-mem-mid "%pad" "%pad" "%pad")))))))))
                   (when (= plen 5)
                     (setf cur-has-6op t))
                   (cond
                     ((and (null pending) (null br-cmp) (oddp line-idx))
                      (let ((tail-op `(sched-term ,(car term) ,rword ,@(cdr term))))
                        (push `(sched-line ,rword ,@line-ops ,tail-op) cur-lines)
                        (setf term-emitted t)
                        (flush-stanza sub-idx)))
                     (t
                      (incf pad-count)
                      (let ((tail-op `(sched-op :pad-mem-rhyme "%pad" "%pad" ,(format nil "%~A" rword)))
                            (max-lines (if cur-has-6op 2 4)))
                        (push `(sched-line ,rword ,@line-ops ,tail-op) cur-lines)
                        (when (= (length cur-lines) max-lines)
                          (flush-stanza sub-idx)
                          (incf sub-idx)))))))))
    (values (nreverse stanzas) real-scheduled dag-reordered pad-count)))

(defun try-schedule-single-line-block (ops term rword &key (allow-6op-p t))
  "Attempt to pack an entire CFG basic block (OPS + TERM) into a single Stage-1-verified
metered line (4/4 Iambic, 4/4 Choriambic, or 6/8 Anapestic) ending on TERM with rhyme RWORD.
Returns (values sched-line real-cnt reord-cnt pad-cnt line-ops-len) or NIL if >= 2 lines needed."
  (let ((br-cmp (find-br-cmp-op ops term)))
    (labels ((try-prefix (prefix)
               (let ((pending (if br-cmp
                                  (remove br-cmp (copy-list ops) :count 1 :test #'eq)
                                  (copy-list ops)))
                     (line-ops '())
                     (real-c 0)
                     (reord-c 0)
                     (pad-c 0)
                     (pref nil)
                     (sched-prefix (if br-cmp (butlast prefix) prefix)))
                 ;; When BR-CMP is present, schedule all other ops into (butlast prefix) and
                 ;; right-align BR-CMP into the final stress-0 beat directly before cfg-br.
                 (loop for cell on sched-prefix
                       for st = (car cell)
                       for next-st = (cadr cell)
                       for allow-cmp = (and next-st (= next-st 0))
                       for chosen = (pick-ready-op pending st
                                                   :preferred-op pref
                                                   :allow-coupled-cmp allow-cmp)
                       do (setf pref nil)
                          (if chosen
                              (progn
                                (setf pref (coupled-cmp-select-consumer chosen pending))
                                (unless (eq chosen (first pending))
                                  (incf reord-c))
                                (setf pending (remove chosen pending :count 1))
                                (incf real-c)
                                (push `(sched-op ,@(cdr chosen)) line-ops))
                              (progn
                                (incf pad-c)
                                (push (if (= st 0)
                                          '(sched-op :pad-alu "%pad" "%pad" "%pad")
                                          '(sched-op :pad-mem-mid "%pad" "%pad" "%pad"))
                                      line-ops))))
                 (when (null pending)
                   (when br-cmp
                     (incf real-c)
                     (push `(sched-op ,@(cdr br-cmp)) line-ops))
                   (let ((tail-op `(sched-term ,(car term) ,rword ,@(cdr term))))
                     (values `(sched-line ,rword ,@(nreverse line-ops) ,tail-op)
                             real-c reord-c pad-c (1+ (length prefix))))))))
      (multiple-value-bind (i-ln i-r i-d i-p i-len) (try-prefix '(0 1 0))
        (multiple-value-bind (c-ln c-r c-d c-p c-len) (try-prefix '(1 0 0))
          (cond
            ((and i-ln c-ln)
             ;; Prefer Choriambic if fewer pads, or tie with stress-1 head (except 1-op cmp+br prefers Iambic)
             (if (or (< c-p i-p)
                     (and (= c-p i-p)
                          ops
                          (= (op-stress (second (first ops))) 1)))
                 (values c-ln c-r c-d c-p c-len)
                 (values i-ln i-r i-d i-p i-len)))
            (i-ln (values i-ln i-r i-d i-p i-len))
            (c-ln (values c-ln c-r c-d c-p c-len))
            (allow-6op-p
             (try-prefix '(0 0 1 0 0)))
            (t nil)))))))

(defun stichomythia-hot-block-p (blk-label)
  "Return T if BLK-LABEL looks like a loop or branch interior block (prioritized for pairing)."
  (let ((s (string-downcase (or blk-label ""))))
    (and (not (search "pre" s))
         (not (search "done" s))
         (or (search "hdr" s)
             (search "body" s)
             (search "loop" s)
             (search "then" s)
             (search "else" s)
             (search "for" s)
             (search "while" s)
             (search "do" s)))))

(defun block-heat-score (blk-label loop-depths)
  "Return numeric execution heat score for BLK-LABEL using real CFG loop depth (when available)
plus label-heuristic tie-breaking. Higher score = hotter block that should avoid solo padding."
  (let ((d (if loop-depths (gethash blk-label loop-depths 0) 0)))
    (+ (* d 10)
       (if (stichomythia-hot-block-p blk-label) 1 0))))

(defun schedule-fn-blocks-to-stanzas (fn-name blocks stanza-counter-cell &key loop-depths)
  "Stichomythia cross-block couplet scheduler: pairs consecutive 1-line-eligible basic blocks
(e.g. loop header + body, then + else) into shared AA rhyming couplets (<= 12 ops, 1 cache line)
while preserving exact CFG block order, per-line assembly labels, Ritornello refrain rhyme pinning,
heat-aware odd-run splitting (minimizing hot-loop solo padding), and Stage-1/5 verification."
  (let ((all-stanzas '())
        (total-real 0)
        (total-reord 0)
        (total-pad 0)
        (fn-home-qidx (car stanza-counter-cell))
        (n (length blocks))
        (blk-vec (coerce blocks 'vector))
        (one-line-p (make-array (length blocks) :initial-element nil)))
    ;; Pre-classify which blocks fit cleanly into a single metered line.
    ;; Ritornello blocks participate in Stichomythia pairing to avoid 7-pad empty couplets,
    ;; while pinning any stanza containing a Ritornello block to the function's home rhyme.
    (dotimes (i n)
      (let ((blk (aref blk-vec i)))
        (when (try-schedule-single-line-block (third blk) (fourth blk) "flow" :allow-6op-p t)
          (setf (aref one-line-p i) t))))
    ;; If the final block is a 1-line ritornello_epilogue (0-op cfg-ret, no fallthrough)
    ;; and would be emitted solo, relocate it right after an earlier unmatched solo 1-line
    ;; block whose terminator does not target the next block.
    (when (and (>= n 3)
               (aref one-line-p (1- n))
               (let ((last-b (aref blk-vec (1- n))))
                 (and (ritornello-block-label-p (second last-b))
                      (null (third last-b))
                      (eq (car (fourth last-b)) 'cfg-ret))))
      (let ((tail-run 0))
        (loop for idx from (1- n) downto 0
              while (aref one-line-p idx)
              do (incf tail-run))
        (when (oddp tail-run)
          (let ((target-k nil)
                (limit (- n tail-run))
                (idx 0))
            (loop while (< idx limit)
                  do (if (not (aref one-line-p idx))
                         (incf idx)
                         (let ((j idx))
                           (loop while (and (< j limit) (aref one-line-p j)) do (incf j))
                           (let ((rlen (- j idx)))
                             (when (oddp rlen)
                               (let* ((cand (1- j))
                                      (cb (aref blk-vec cand))
                                      (cterm (fourth cb))
                                      (next-lbl (second (aref blk-vec (1+ cand))))
                                      (falls-to-next
                                        (case (car cterm)
                                          (cfg-jmp (string= (second cterm) next-lbl))
                                          (cfg-br  (or (string= (third cterm) next-lbl)
                                                       (string= (fourth cterm) next-lbl)))
                                          (otherwise nil))))
                                 (when (and (>= cand 1) (not falls-to-next))
                                   (setf target-k cand)))))
                           (setf idx j))))
            (when target-k
              (let* ((ep-blk (aref blk-vec (1- n)))
                     (new-list (loop for idx from 0 below (1- n)
                                     collect (aref blk-vec idx)
                                     when (= idx target-k)
                                       collect ep-blk)))
                (setf blk-vec (coerce new-list 'vector))
                (dotimes (idx n)
                  (let ((blk (aref blk-vec idx)))
                    (setf (aref one-line-p idx)
                          (not (null (try-schedule-single-line-block
                                      (third blk) (fourth blk) "flow" :allow-6op-p t))))))))))))
    (labels ((emit-solo (blk)
               (multiple-value-bind (stzs r d p)
                   (schedule-block-to-stanzas fn-name (second blk) (third blk) (fourth blk)
                                              stanza-counter-cell
                                              :pinned-quartet-idx
                                              (when (ritornello-block-label-p (second blk))
                                                fn-home-qidx)
                                              :hot-p (and loop-depths
                                                          (> (gethash (second blk) loop-depths 0) 0)))
                 (dolist (s stzs) (push s all-stanzas))
                 (incf total-real r)
                 (incf total-reord d)
                 (incf total-pad p)))
             (emit-pair (b1 b2)
               (let* ((is-rit (or (ritornello-block-label-p (second b1))
                                  (ritornello-block-label-p (second b2))))
                      (quartet (if is-rit
                                   (select-mini-quartet fn-home-qidx)
                                   (select-mini-quartet (car stanza-counter-cell))))
                      (rw1 (first quartet))
                      (rw2 (second quartet)))
                 (unless is-rit
                   (incf (car stanza-counter-cell)))
                 (multiple-value-bind (ln1 r1 d1 p1 len1)
                     (try-schedule-single-line-block (third b1) (fourth b1) rw1 :allow-6op-p t)
                   (declare (ignore len1))
                   (multiple-value-bind (ln2 r2 d2 p2 len2)
                       (try-schedule-single-line-block (third b2) (fourth b2) rw2 :allow-6op-p t)
                     (declare (ignore len2))
                     (let ((sname (format nil "~A_~A__~A" fn-name (second b1) (second b2)))
                           (line-labels (list (cons 0 (second b1)) (cons 1 (second b2)))))
                       (push `(sched-stanza ,sname ,(list ln1 ln2) ,line-labels) all-stanzas)
                       (incf total-real (+ r1 r2))
                       (incf total-reord (+ d1 d2))
                       (incf total-pad (+ p1 p2)))))))
             (emit-quatrain (b1 b2 b3 b4)
               (let* ((is-rit (or (ritornello-block-label-p (second b1))
                                  (ritornello-block-label-p (second b2))
                                  (ritornello-block-label-p (second b3))
                                  (ritornello-block-label-p (second b4))))
                      (quartet (if is-rit
                                   (select-mini-quartet fn-home-qidx)
                                   (select-mini-quartet (car stanza-counter-cell))))
                      (rw1 (first quartet))
                      (rw2 (second quartet))
                      (rw3 (third quartet))
                      (rw4 (fourth quartet)))
                 (multiple-value-bind (ln1 r1 d1 p1 len1)
                     (try-schedule-single-line-block (third b1) (fourth b1) rw1 :allow-6op-p t)
                   (multiple-value-bind (ln2 r2 d2 p2 len2)
                       (try-schedule-single-line-block (third b2) (fourth b2) rw2 :allow-6op-p t)
                     (multiple-value-bind (ln3 r3 d3 p3 len3)
                         (try-schedule-single-line-block (third b3) (fourth b3) rw3 :allow-6op-p t)
                       (multiple-value-bind (ln4 r4 d4 p4 len4)
                           (try-schedule-single-line-block (third b4) (fourth b4) rw4 :allow-6op-p t)
                         (if (and ln1 ln2 ln3 ln4 (<= (+ len1 len2 len3 len4) 16))
                             (progn
                               (unless is-rit
                                 (incf (car stanza-counter-cell)))
                               (let ((sname (format nil "~A_~A__~A__~A__~A"
                                                    fn-name (second b1) (second b2) (second b3) (second b4)))
                                     (line-labels (list (cons 0 (second b1))
                                                        (cons 1 (second b2))
                                                        (cons 2 (second b3))
                                                        (cons 3 (second b4)))))
                                 (push `(sched-stanza ,sname ,(list ln1 ln2 ln3 ln4) ,line-labels) all-stanzas)
                                 (incf total-real (+ r1 r2 r3 r4))
                                 (incf total-reord (+ d1 d2 d3 d4))
                                 (incf total-pad (+ p1 p2 p3 p4))))
                             (progn
                               (emit-pair b1 b2)
                               (emit-pair b3 b4)))))))))
             (emit-even-run (start end)
               (loop while (< start end)
                     do (if (<= (+ start 4) end)
                            (progn
                              (emit-quatrain (aref blk-vec start)
                                             (aref blk-vec (+ start 1))
                                             (aref blk-vec (+ start 2))
                                             (aref blk-vec (+ start 3)))
                              (incf start 4))
                            (progn
                              (emit-pair (aref blk-vec start) (aref blk-vec (1+ start)))
                              (incf start 2))))))
      (let ((i 0))
        (loop while (< i n)
              do (if (not (aref one-line-p i))
                     (progn
                       (emit-solo (aref blk-vec i))
                       (incf i))
                     ;; Maximal contiguous run [i, j) of 1-line-eligible blocks
                     (let ((j i))
                       (loop while (and (< j n) (aref one-line-p j)) do (incf j))
                       (let ((run-len (- j i)))
                         (cond
                           ((= run-len 1)
                            (emit-solo (aref blk-vec i))
                            (incf i))
                           (t
                            ;; For an odd-length run >= 3, pick the coldest block at an even offset
                            ;; (0, 2, ..., run-len-1) to emit solo so deeper/hotter loop blocks
                            ;; always pack together into shared Stichomythia AABB quatrains / AA couplets!
                            (if (oddp run-len)
                                (let ((best-off (1- run-len))
                                      (best-heat (block-heat-score (second (aref blk-vec (1- j))) loop-depths)))
                                  (loop for off from 0 below run-len by 2
                                        for h = (block-heat-score (second (aref blk-vec (+ i off))) loop-depths)
                                        when (< h best-heat)
                                          do (setf best-heat h best-off off))
                                  (let ((solo-idx (+ i best-off)))
                                    (emit-even-run i solo-idx)
                                    (emit-solo (aref blk-vec solo-idx))
                                    (emit-even-run (1+ solo-idx) j)
                                    (setf i j)))
                                (progn
                                  (emit-even-run i j)
                                  (setf i j)))))))))))
    (values (nreverse all-stanzas) total-real total-reord total-pad)))

