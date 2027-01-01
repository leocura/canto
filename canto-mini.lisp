;;;; canto-mini.lisp — CANTO-Mini v2: Typed, Structured, Linkable Rhyming Systems Compiler
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).
;;;;
;;;; Features:
;;;;   - Types & C-ABI Memory Layout: u8/i8/u16/i16/i32/u32/i64/u64/void, *T,
;;;;     struct definitions with SysV C-ABI padding/offsets, sizeof(T), local arrays/structs
;;;;   - Globals & Strings: .rodata string literals, .data initialized scalars, .bss arrays
;;;;   - Structured Control Flow: if / else if / else, while, break, continue,
;;;;     short-circuit && / ||, unary ! / - / ~ / & / * (raw_goto abolished: E0501)
;;;;   - Real Calls & Linking: internal function calls, extern fn (including variadic
;;;;     libc functions like printf), PIE-safe SysV AMD64 ABI, standalone ELF executables
;;;;   - 6-Layer Nanopass Tower (canto.stage4) + Dependency-DAG Prosodic Scheduler +
;;;;     Auto-Rhymer + Stage 1 Scansion/Rhyme/64B Verifier + Stage 5 D12 Attestation
;;;;
;;;; Usage:
;;;;   sbcl --script canto-mini.lisp --test
;;;;   sbcl --script canto-mini.lisp --emit-bench <out.s> [--pir <out.pir>] [--midi <out.mid>]
;;;;   sbcl --script canto-mini.lisp --emit-standalone <out.s> [--pir <out.pir>] [--midi <out.mid>]
;;;;   sbcl --script canto-mini.lisp <input.canto> <out.s> [--pir <out.pir>] [--midi <out.mid>]

(eval-when (:compile-toplevel :load-toplevel :execute)
  (labels ((load-without-main (filename)
             (let ((path (merge-pathnames filename
                                          (or *load-truename* *default-pathname-defaults*))))
               (with-open-file (in path :direction :input :external-format :utf-8)
                 (let ((*package* (find-package '#:cl-user)))
                   (loop for form = (read in nil :eof)
                         until (eq form :eof)
                         unless (and (consp form)
                                     (symbolp (car form))
                                     (string= (symbol-name (car form)) "MAIN")
                                     (null (cdr form)))
                           do (eval form)))))))
    (unless (find-package '#:canto.stage1) (load-without-main "canto-stage1.lisp"))
    (unless (find-package '#:canto.stage4) (load-without-main "canto-stage4.lisp"))
    (unless (find-package '#:canto.stage5) (load-without-main "canto-stage5.lisp"))))

(defpackage #:canto.mini
  (:use #:cl)
  (:export #:compile-mini-source
           #:compile-mini-ast
           #:*allow-c-goto*
           #:*meter-mode*
           #:*pic-mode*
           #:*canto-mini-as-library*
           #:mini-payload-p
           #:mini-payload-asm-text
           #:mini-payload-pir-text
           #:mini-payload-d12-seals
           #:mini-payload-stanza-count
           #:mini-payload-real-ops
           #:mini-payload-dag-reordered
           #:mini-payload-pad-ops
           #:*bench-programs-source*
           #:*standalone-sys-source*
           #:run-tests
           #:main))

(in-package #:canto.mini)

(defvar *allow-c-goto* nil
  "When T, permits legacy C89 goto/label lowering (mini-c-goto/mini-label). Default NIL keeps goto abolished (E0501).")

(defvar *meter-mode* :strict
  "Prosodic emission mode: :STRICT emits full %r11d metrical padding; :SOFT keeps DAG scheduling, Stage 1 verification, and Stage 5 D12 attestation while eliding %r11d pad ops in x86-64 emission.")

(defvar *pic-mode* nil
  "When T, emits position-independent code (-fPIC): GOT loads (G@GOTPCREL(%rip)) for non-static globals and @PLT for non-static/extern calls.")

(defvar *canto-mini-as-library* nil
  "When T, suppresses auto-running (main) when canto-mini.lisp is loaded as a library.")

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
  "Convert a CL real to its exact 80-bit x87 extended precision (values sig64 sign-exp16)."
  (let* ((df (coerce val 'double-float))
         (sign-bit (if (< (float-sign df) 0.0d0) #x8000 0)))
    (if (zerop df)
        (values 0 sign-bit)
        (multiple-value-bind (sig exp sgn) (integer-decode-float df)
          (declare (ignore sgn))
          (let* ((bits   (integer-length sig))
                 (e      (+ exp bits -1))
                 (biased (+ e 16383))
                 (sig80  (ash sig (- 64 bits))))
            (values (logand sig80 #xFFFFFFFFFFFFFFFF)
                    (logior sign-bit (logand biased #x7FFF))))))))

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
       (:f80        16)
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
       (:f80        16)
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
                           (let* ((fname (first fs))
                                  (fty   (second fs))
                                  (bw    (when (eq (third fs) :bf) (fourth fs)))
                                  (fal   (if packed-p 1 (type-align fty table)))
                                  (fsz   (type-size fty table)))
                             (unless (and bw (string= fname ""))
                               (when (> fal max-al) (setf max-al fal)))
                             (when (> fsz max-sz) (setf max-sz fsz))
                             (if bw
                                 (when (> bw 0)
                                   (push (list fname fty 0 fsz 0 bw) fields))
                                 (push (list fname fty 0 fsz nil nil) fields))))
                         (let* ((total-sz (max 1 (align-up max-sz (if packed-p 1 max-al))))
                                (final-al (if packed-p 1 max-al)))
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
                           (let* ((fname (first fs))
                                  (fty   (second fs))
                                  (bw    (when (eq (third fs) :bf) (fourth fs)))
                                  (fal   (if packed-p 1 (type-align fty table)))
                                  (fsz   (type-size fty table)))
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
                                              (max 1 (align-up (ceiling bit-off 8) (if packed-p 1 max-al)))))
                                (final-al (if packed-p 1 max-al)))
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
      :add :sub :and :or :xor :shl :shr :rol :cmp :test :fcmp :pad-alu
      :vbroadcast-f64 :vadd-f64 :vsub-f64) 0)
    ((:load-idx :store-idx :load-off :store-off :load-global :store-global :load-f80 :store-f80 :memcpy :memzero :alloca
      :vload-idx-f64 :vstore-idx-f64 :vmul-f64
      :mul :div :mod :fadd :fsub :fmul :fdiv :call :call-indirect :va-start :va-arg :va-arg-agg :pad-mem-mid :pad-mem-rhyme :br :jmp :ret) 1)))

(defun op-pir-mnemonic (kind)
  (ecase kind
    ((:mov :lea-local :lea-global :lea-str :lea-fn :cast :fcvt) "mov")
    (:select "cmov")
    ((:neg :fneg :bitnot :bswap64) "xor")
    ((:add :add-off) "add") (:sub "sub") (:mul "mul") (:div "div") (:mod "mod")
    (:fadd "fadd") (:fsub "fsub") (:fmul "fmul") (:fdiv "fdiv")
    (:vbroadcast-f64 "vmov") (:vadd-f64 "vadd") (:vsub-f64 "vsub") (:vmul-f64 "vmul")
    (:vload-idx-f64 "vload") (:vstore-idx-f64 "vstore")
    (:and "and") (:or  "or")  (:xor "xor") (:shl "shl") (:shr "shr") (:rol "rol")
    ((:cmp :fcmp) "cmp")
    (:test "test")
    ((:load-idx :load-off :load-global :load-f80 :va-arg :va-arg-agg) "load")
    ((:store-idx :store-off :store-global :store-f80 :memcpy :memzero :va-start) "store")
    (:alloca "alloca")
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
                 ((:load-idx :vload-idx-f64 :load-off :load-global :load-f80 :call :call-indirect :va-start :va-arg :alloca) (cons :mem regs))
                 ((:store-idx :vstore-idx-f64 :store-off :store-global :store-f80 :memcpy :memzero :va-arg-agg)
                  (cons :mem (if (reg-operand-p dst) (cons dst regs) regs)))
                 (otherwise regs))))
    (if (and (not (member :mem base :test #'eq))
             (some #'local-var-reg-p regs))
        (cons :mem base)
        base)))

(defun cfg-op-writes (op)
  "Return list of virtual registers (and :mem for stores/calls/addressable-locals) written by CFG-OP."
  (let ((kind (second op))
        (dst  (third op)))
    (case kind
      ((:store-idx :vstore-idx-f64 :store-off :store-global :store-f80 :memcpy :memzero) (list :mem))
      ((:call :call-indirect :va-start :va-arg :va-arg-agg :alloca) (if (reg-operand-p dst) (list :mem dst) (list :mem)))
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

(defun choose-line-meter (pending line-idx allow-6op-p)
  "Select the minimum-pad valid CANTO meter prefix for the next line:
  - Anapestic (0 0 1 0 0 [1]) in 6/8 when ALU-dense and couplet byte budget allows
  - Choriambic (1 0 0 [1]) in 4/4 when memory/mul-leading ops reduce pads or avoid leading pad
  - Iambic (0 1 0 [1]) in 4/4 as the balanced default."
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
        (when (and allow-6op-p (>= (length pending) 3))
          (multiple-value-bind (a-real a-pads a-tot) (simulate-meter-prefix pending '(0 0 1 0 0) line-idx)
            (when (and (>= a-real 3)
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

(defun schedule-block-to-stanzas (fn-name block-label ops term stanza-counter-cell &key pinned-quartet-idx)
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
                        (prefix (choose-line-meter pending line-idx allow-6op-p))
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

(defun schedule-fn-blocks-to-stanzas (fn-name blocks stanza-counter-cell)
  "Stichomythia cross-block couplet scheduler: pairs consecutive 1-line-eligible basic blocks
(e.g. loop header + body, then + else) into shared AA rhyming couplets (<= 12 ops, 1 cache line)
while preserving exact CFG block order, per-line assembly labels, Ritornello refrain rhyme pinning,
and Stage-1/5 verification."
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
                                                fn-home-qidx))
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
                       (incf total-pad (+ p1 p2))))))))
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
                            ;; For an odd-length run >= 3 where the first block is cold (e.g. entry/pre)
                            ;; and the next is hot (e.g. loop header), emit the cold block solo so hot
                            ;; loop blocks pair together in the same cache line!
                            (when (and (oddp run-len)
                                       (not (stichomythia-hot-block-p (second (aref blk-vec i))))
                                       (stichomythia-hot-block-p (second (aref blk-vec (1+ i)))))
                              (emit-solo (aref blk-vec i))
                              (incf i))
                            (loop while (<= (+ i 2) j)
                                  do (emit-pair (aref blk-vec i) (aref blk-vec (1+ i)))
                                     (incf i 2))
                            (when (< i j)
                              (emit-solo (aref blk-vec i))
                              (incf i))))))))))
    (values (nreverse all-stanzas) total-real total-reord total-pad)))

;;; ===========================================================================
;;; 5. Layer 5 -> Layer 4 CFG Lowering (Types, Structs, Globals, Control Flow, Calls)
;;; ===========================================================================

(defstruct mod-env
  structs     ; hash-table: name -> struct-layout
  globals     ; hash-table: name -> (ty init size static-p)
  fns         ; hash-table: name -> (params ret-ty extern-p variadic-p static-p)
  (strings '()) ; list of (label . string-text)
  (str-idx 0))

(defun me-intern-string (me text)
  (let ((existing (rassoc text (mod-env-strings me) :test #'string=)))
    (if existing
        (car existing)
        (let ((lbl (format nil ".L_str_~D" (mod-env-str-idx me))))
          (incf (mod-env-str-idx me))
          (push (cons lbl text) (mod-env-strings me))
          lbl))))

(defstruct cfg-builder
  fn-name
  env           ; mod-env
  (ret-type '(:i32))
  (num-params 0)
  (n-gp-params 0)
  (n-fp-params 0)
  (n-stack-params 0)
  (temp-idx 0)
  (lbl-idx 0)
  (locals '())      ; list of reg names
  (local-types (make-hash-table :test #'equal)) ; var-name -> type
  (regions '())     ; list of (reg-name . byte-size) for inline stack structs/arrays
  (blocks '())
  (loop-stack '())  ; list of (continue-label . break-label)
  (break-stack '()) ; list of break-label (for both loops and switch)
  (switch-stack '()) ; list of (case-ht . def-label) for enclosing switches
  cur-label
  cur-ops)

(defun cb-fresh-temp (cb)
  (let ((reg (format nil "%t~A" (idx-to-alpha (cfg-builder-temp-idx cb)))))
    (incf (cfg-builder-temp-idx cb))
    (pushnew reg (cfg-builder-locals cb) :test #'string=)
    reg))

(defun cb-fresh-label (cb prefix)
  (let ((lbl (format nil "~A_~A" prefix (idx-to-alpha (cfg-builder-lbl-idx cb)))))
    (incf (cfg-builder-lbl-idx cb))
    lbl))

(defun cb-emit (cb op)
  (push op (cfg-builder-cur-ops cb)))

(defun cb-start-block (cb label)
  (setf (cfg-builder-cur-label cb) label
        (cfg-builder-cur-ops cb) '()))

(defun cb-finish-block (cb term)
  (when (cfg-builder-cur-label cb)
    (push `(cfg-block ,(cfg-builder-cur-label cb)
                      ,(nreverse (cfg-builder-cur-ops cb))
                      ,term)
          (cfg-builder-blocks cb))
    (setf (cfg-builder-cur-label cb) nil
          (cfg-builder-cur-ops cb) '())))

(defun lookup-var-type (cb name)
  (or (gethash name (cfg-builder-local-types cb))
      (let ((g (gethash name (mod-env-globals (cfg-builder-env cb)))))
        (when g (first g)))
      (let ((f (gethash name (mod-env-fns (cfg-builder-env cb)))))
        (when f `(:fn-ptr ,(second f))))
      '(:i32)))

(defun global-var-p (cb name)
  (and (not (gethash name (cfg-builder-local-types cb)))
       (not (null (gethash name (mod-env-globals (cfg-builder-env cb)))))))

(defun fn-symbol-p (cb name)
  (and (not (gethash name (cfg-builder-local-types cb)))
       (not (gethash name (mod-env-globals (cfg-builder-env cb))))
       (not (null (gethash name (mod-env-fns (cfg-builder-env cb)))))))

(defun promote-binop-type (lt rt)
  (cond
    ((type-ptr-p lt) lt)
    ((type-ptr-p rt) rt)
    ((or (type-f64-p lt) (type-f64-p rt)) '(:f64))
    ((or (type-f32-p lt) (type-f32-p rt)) '(:f32))
    ((or (equal lt '(:u64)) (equal rt '(:u64))) '(:u64))
    ((or (equal lt '(:i64)) (equal rt '(:i64))) '(:i64))
    ((or (equal lt '(:u32)) (equal rt '(:u32))) '(:u32))
    (t '(:i32))))

(defun infer-expr-type (cb expr &key (decay-array t))
  "Infer static type of a Layer 5 typed expression."
  (let ((st (mod-env-structs (cfg-builder-env cb))))
    (ecase (car expr)
      (t-lit
       (let ((v (second expr))
             (ety (third expr)))
         (cond
           (ety ety)
           ((typep v 'single-float) '(:f32))
           ((typep v 'double-float) '(:f64))
           ((floatp v) '(:f64))
           ((or (> v #x7FFFFFFF) (< v (- #x80000000))) '(:i64))
           (t '(:i32)))))
      (t-sizeof      '(:u64))
      (t-sizeof-expr '(:u64))
      (t-str         '(:ptr (:i8)))
      (t-fn-ref
       (let ((finfo (gethash (second expr) (mod-env-fns (cfg-builder-env cb)))))
         `(:fn-ptr ,(if finfo (second finfo) '(:i32)))))
      (t-var
       (let ((ty (lookup-var-type cb (second expr))))
         (if decay-array (array-decay-type ty) ty)))
      (t-cast (second expr))
      (t-compound-lit (second expr))
      (t-addr
       (let ((inner (second expr)))
         `(:ptr ,(infer-expr-type cb inner :decay-array nil))))
      (t-deref
       (let* ((pty (infer-expr-type cb (second expr)))
              (res (if (type-fn-ptr-p pty) pty (type-pointee pty))))
         (if decay-array (array-decay-type res) res)))
      (t-index
       (let* ((lt (infer-expr-type cb (second expr)))
              (rt (infer-expr-type cb (third expr)))
              (ptr-ty (if (or (type-ptr-p lt) (type-array-p lt))
                          lt
                          (if (or (type-ptr-p rt) (type-array-p rt)) rt lt)))
              (res (type-pointee ptr-ty)))
         (if decay-array (array-decay-type res) res)))
      (t-field-ptr
       (let* ((pty (infer-expr-type cb (second expr)))
              (sty (type-pointee pty)))
         (unless (type-aggregate-p sty)
           (error "Arrow '->' applied to non-struct/union pointer type ~S" pty))
         (let ((fty (second (lookup-struct-field (second sty) (third expr) st))))
           (if decay-array (array-decay-type fty) fty))))
      (t-field-val
       (let ((sty (infer-expr-type cb (second expr))))
         (unless (type-aggregate-p sty)
           (error "Dot '.' applied to non-struct/union type ~S" sty))
         (let ((fty (second (lookup-struct-field (second sty) (third expr) st))))
           (if decay-array (array-decay-type fty) fty))))
      (t-call
       (let ((finfo (gethash (second expr) (mod-env-fns (cfg-builder-env cb)))))
         (if finfo (second finfo) '(:i32))))
      (t-va-start '(:i32))
      (t-va-copy '(:i32))
      (t-va-arg (second expr))
      (t-alloca '(:ptr (:void)))
      (t-call-indirect
       (let ((fty (infer-expr-type cb (second expr))))
         (cond
           ((type-fn-ptr-p fty) (second fty))
           ((and (type-ptr-p fty) (type-fn-ptr-p (second fty))) (second (second fty)))
           (t '(:i32)))))
      (t-land '(:i32))
      (t-lor  '(:i32))
      (t-ternary
       (let ((tt (infer-expr-type cb (third expr)))
             (et (infer-expr-type cb (fourth expr))))
         (cond
           ((or (equal tt '(:void)) (equal et '(:void))) '(:void))
           ((or (type-ptr-p tt) (type-fn-ptr-p tt)) tt)
           ((or (type-ptr-p et) (type-fn-ptr-p et)) et)
           (t (promote-binop-type tt et)))))
      (t-comma
       (infer-expr-type cb (third expr)))
      (t-stmt-expr
       (labels ((reg-lets (sts)
                  (dolist (s sts)
                    (when (consp s)
                      (case (car s)
                        (t-let (when (third s)
                                 (setf (gethash (second s) (cfg-builder-local-types cb)) (third s))))
                        (t-block (reg-lets (second s)))
                        (t-if (reg-lets (third s)) (reg-lets (fourth s)))
                        ((t-while t-do-while) (reg-lets (third s)))
                        (t-for (when (second s) (reg-lets (list (second s))))
                               (reg-lets (fifth s))))))))
         (let ((sts (second expr)))
           (reg-lets sts)
           (let ((last-st (car (last sts))))
             (if (and (consp last-st) (eq (car last-st) 't-expr-stmt))
                 (infer-expr-type cb (second last-st))
                 '(:void))))))
      (t-unary
       (cond
         ((eq (second expr) :not) '(:i32))
         ((eq (second expr) :bswap64) '(:u64))
         (t (let ((it (infer-expr-type cb (third expr))))
              (cond
                ((type-float-p it) it)
                ((type-64-p it) it)
                (t '(:i32)))))))
      ((t-pre-inc t-post-inc)
       (infer-expr-type cb (third expr)))
      (t-assign
       (infer-expr-type cb (second expr)))
      (t-compound-assign
       (infer-expr-type cb (third expr)))
      (t-binop
       (let ((op (second expr)))
         (if (member op '(:eq :ne :lt :le :gt :ge))
             '(:i32)
             (let ((lt (infer-expr-type cb (third expr)))
                   (rt (infer-expr-type cb (fourth expr))))
               (cond
                 ((and (eq op :sub) (type-ptr-p lt) (type-ptr-p rt)) '(:i64))
                 ((and (member op '(:add :sub)) (type-ptr-p lt)) lt)
                 ((and (eq op :add) (type-ptr-p rt)) rt)
                 ((member op '(:shl :shr))
                  (if (type-64-p lt) lt (if (equal lt '(:u32)) '(:u32) '(:i32))))
                 (t (promote-binop-type lt rt))))))))))

(defun split-index-operands (cb idx-expr)
  "Return (values base-expr index-expr) for a[i] or i[a]."
  (let* ((lhs (second idx-expr))
         (rhs (third idx-expr))
         (lt  (infer-expr-type cb lhs))
         (rt  (infer-expr-type cb rhs)))
    (if (and (not (or (type-ptr-p lt) (type-array-p lt)))
             (or (type-ptr-p rt) (type-array-p rt)))
        (values rhs lhs)
        (values lhs rhs))))

(defun lower-lvalue-addr (cb lval)
  "Lower an lvalue expression to a virtual register holding its memory address."
  (let* ((me (cfg-builder-env cb))
         (st (mod-env-structs me)))
    (ecase (car lval)
      (t-var
       (let ((name (second lval))
             (dst  (cb-fresh-temp cb)))
         (cond
           ((global-var-p cb name)
            (cb-emit cb `(cfg-op :lea-global ,dst ,name)))
           ((fn-symbol-p cb name)
            (cb-emit cb `(cfg-op :lea-fn ,dst ,name)))
           (t
            (let ((vty (lookup-var-type cb name)))
              (if (or (type-aggregate-p vty) (type-array-p vty) (type-f80-p vty))
                  (cb-emit cb `(cfg-op :mov ,dst ,(var-to-reg name)))
                  (cb-emit cb `(cfg-op :lea-local ,dst ,(var-to-reg name)))))))
         dst))
      (t-deref
       (lower-expr-to-cfg cb (second lval)))
      (t-index
       (multiple-value-bind (base-ex idx-ex) (split-index-operands cb lval)
         (let* ((base-reg (lower-expr-to-cfg cb base-ex))
                (idx-reg  (lower-expr-to-cfg cb idx-ex))
                (idx-ty   (infer-expr-type cb idx-ex))
                (ety      (infer-expr-type cb lval :decay-array nil))
                (stride   (max 1 (type-size ety st)))
                (idx64    (cb-fresh-temp cb))
                (scaled   (cb-fresh-temp cb))
                (dst      (cb-fresh-temp cb)))
           (cb-emit cb `(cfg-op :cast ,idx64 ,idx-reg
                                ,(if (type-64-p idx-ty) 8 4)
                                ,(if (type-signed-p idx-ty) 1 0) 8 1))
           (if (= stride 1)
               (cb-emit cb `(cfg-op :add ,dst ,base-reg ,idx64 8))
               (progn
                 (cb-emit cb `(cfg-op :mul ,scaled ,idx64 ,stride 8))
                 (cb-emit cb `(cfg-op :add ,dst ,base-reg ,scaled 8))))
           dst)))
      (t-field-ptr
       (let* ((ptr-reg (lower-expr-to-cfg cb (second lval)))
              (pty     (infer-expr-type cb (second lval)))
              (sty     (type-pointee pty))
              (finfo   (lookup-struct-field (second sty) (third lval) st))
              (foff    (third finfo))
              (dst     (cb-fresh-temp cb)))
         (if (zerop foff)
             ptr-reg
             (progn
               (cb-emit cb `(cfg-op :add-off ,dst ,ptr-reg ,foff))
               dst))))
      (t-field-val
       (let* ((base-reg (lower-lvalue-addr cb (second lval)))
              (sty      (infer-expr-type cb (second lval)))
              (finfo    (lookup-struct-field (second sty) (third lval) st))
              (foff     (third finfo))
              (dst      (cb-fresh-temp cb)))
         (if (zerop foff)
             base-reg
             (progn
               (cb-emit cb `(cfg-op :add-off ,dst ,base-reg ,foff))
               dst)))))))

(defun bitfield-lvalue-info (cb lval)
  "If LVAL is a bitfield access (t-field-ptr or t-field-val), return (values base-expr is-ptr finfo), else NIL."
  (when (and (consp lval) (member (car lval) '(t-field-ptr t-field-val)))
    (let* ((st    (mod-env-structs (cfg-builder-env cb)))
           (is-p  (eq (car lval) 't-field-ptr))
           (bty   (infer-expr-type cb (second lval)))
           (sty   (if is-p (type-pointee bty) bty))
           (finfo (when (type-aggregate-p sty)
                    (lookup-struct-field (second sty) (third lval) st))))
      (when (and finfo (sixth finfo))
        (values (second lval) is-p finfo)))))

(defun emit-extract-bitfield (cb raw-reg boff bw signed-p)
  "Extract BW bits starting at bit offset BOFF from RAW-REG with sign/zero extension."
  (cond
    (signed-p
     (let* ((shl-amt (- 64 (+ boff bw)))
            (shr-amt (- 64 bw))
            (s1      (if (> shl-amt 0)
                         (let ((t1 (cb-fresh-temp cb)))
                           (cb-emit cb `(cfg-op :shl ,t1 ,raw-reg ,shl-amt 8))
                           t1)
                         raw-reg))
            (dst     (cb-fresh-temp cb)))
       (if (> shr-amt 0)
           (cb-emit cb `(cfg-op :shr ,dst ,s1 ,shr-amt 8 1))
           (cb-emit cb `(cfg-op :mov ,dst ,s1)))
       dst))
    (t
     (let* ((s1 (if (> boff 0)
                    (let ((t1 (cb-fresh-temp cb)))
                      (cb-emit cb `(cfg-op :shr ,t1 ,raw-reg ,boff 8 0))
                      t1)
                    raw-reg)))
       (if (< bw 64)
           (let ((mask (1- (ash 1 bw)))
                 (dst  (cb-fresh-temp cb)))
             (cb-emit cb `(cfg-op :and ,dst ,s1 ,mask 8))
             dst)
           s1)))))

(defun emit-load-bitfield (cb base-reg foff fsz boff bw signed-p)
  (let ((raw (cb-fresh-temp cb)))
    (cb-emit cb `(cfg-op :load-off ,raw ,base-reg ,foff ,fsz 0))
    (emit-extract-bitfield cb raw boff bw signed-p)))

(defun emit-store-bitfield (cb base-reg foff fsz boff bw val-reg signed-p)
  "Read-modify-write BW bits at (BASE-REG + FOFF, bit BOFF) and return the truncated/extended value."
  (let* ((mask       (if (< bw 64) (1- (ash 1 bw)) #xFFFFFFFFFFFFFFFF))
         (clear-mask (logand (lognot (ash mask boff)) #xFFFFFFFFFFFFFFFF))
         (cur        (cb-fresh-temp cb))
         (cleared    (cb-fresh-temp cb))
         (masked     (cb-fresh-temp cb))
         (shifted    (if (> boff 0) (cb-fresh-temp cb) masked))
         (merged     (cb-fresh-temp cb)))
    (cb-emit cb `(cfg-op :load-off ,cur ,base-reg ,foff ,fsz 0))
    (cb-emit cb `(cfg-op :and ,cleared ,cur ,clear-mask 8))
    (if (< bw 64)
        (cb-emit cb `(cfg-op :and ,masked ,val-reg ,mask 8))
        (cb-emit cb `(cfg-op :mov ,masked ,val-reg)))
    (when (> boff 0)
      (cb-emit cb `(cfg-op :shl ,shifted ,masked ,boff 8)))
    (cb-emit cb `(cfg-op :or ,merged ,cleared ,shifted 8))
    (cb-emit cb `(cfg-op :store-off ,merged ,base-reg ,foff ,fsz))
    (emit-extract-bitfield cb masked 0 bw signed-p)))

(defun emit-store-lvalue (cb lhs val)
  "Emit store of VAL register into LHS lvalue."
  (let* ((me (cfg-builder-env cb))
         (st (mod-env-structs me))
         (lty (infer-expr-type cb lhs)))
    (multiple-value-bind (bf-base bf-ptr-p bf-info) (bitfield-lvalue-info cb lhs)
      (cond
        (bf-info
         (let ((base-reg (if bf-ptr-p
                             (lower-expr-to-cfg cb bf-base)
                             (lower-lvalue-addr cb bf-base))))
           (emit-store-bitfield cb base-reg (third bf-info) (fourth bf-info)
                                (fifth bf-info) (sixth bf-info) val
                                (type-signed-p (second bf-info)))))
        ((or (type-aggregate-p lty) (type-f80-p lty))
         (let ((dst-addr (lower-lvalue-addr cb lhs)))
           (cb-emit cb `(cfg-op :memcpy ,dst-addr ,val ,(type-size lty st)))))
        ((eq (car lhs) 't-var)
         (let ((name (second lhs)))
           (if (global-var-p cb name)
               (let ((gty (first (gethash name (mod-env-globals me)))))
                 (cb-emit cb `(cfg-op :store-global ,val ,name ,(type-size gty st))))
               (cb-emit cb `(cfg-op :mov ,(var-to-reg name) ,val)))))
        ((and (eq (car lhs) 't-index)
              (member (type-size lty st) '(1 2 4 8)))
         (multiple-value-bind (base-ex idx-ex) (split-index-operands cb lhs)
           (let ((base-reg (lower-expr-to-cfg cb base-ex))
                 (idx-reg  (lower-expr-to-cfg cb idx-ex))
                 (idx-ty   (infer-expr-type cb idx-ex)))
             (cb-emit cb `(cfg-op :store-idx ,val ,base-reg ,idx-reg ,(type-size lty st)
                                  ,(if (type-64-p idx-ty) 8 4)
                                  ,(if (type-signed-p idx-ty) 1 0))))))
        (t
         (let ((addr (lower-lvalue-addr cb lhs)))
           (cb-emit cb `(cfg-op :store-off ,val ,addr 0 ,(type-size lty st)))))))))

(defun fn-ptr-param-types (fty)
  (let ((raw (cond
               ((type-fn-ptr-p fty) (third fty))
               ((and (type-ptr-p fty) (type-fn-ptr-p (second fty))) (third (second fty)))
               (t nil))))
    (when (and (consp raw) (eq (car raw) :params))
      (cdr raw))))

(defun emit-coerce-val (cb val src-ty dst-ty)
  "Coerce virtual register VAL from SRC-TY to DST-TY when floating-point conversion is required."
  (let ((st (mod-env-structs (cfg-builder-env cb))))
    (cond
      ((or (null src-ty) (null dst-ty) (equal src-ty dst-ty) (equal dst-ty '(:void)))
       val)
      ;; Any scalar -> :f80 (allocate 16B x87 extended temp)
      ((type-f80-p dst-ty)
       (let ((f64-val (emit-coerce-val cb val src-ty '(:f64)))
             (tmp     (cb-fresh-temp cb)))
         (push (cons tmp 16) (cfg-builder-regions cb))
         (cb-emit cb `(cfg-op :lea-local ,tmp ,tmp))
         (cb-emit cb `(cfg-op :store-f80 ,tmp ,f64-val))
         tmp))
      ;; :f80 -> scalar (load as :f64 then coerce)
      ((type-f80-p src-ty)
       (let ((f64-tmp (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :load-f80 ,f64-tmp ,val))
         (emit-coerce-val cb f64-tmp '(:f64) dst-ty)))
      ;; Any scalar -> _Bool (C99 §6.3.1.2: 0 if zero, 1 if non-zero)
      ((type-bool-p dst-ty)
       (let ((dst (cb-fresh-temp cb)))
         (if (type-float-p src-ty)
             (let ((z (cb-fresh-temp cb)))
               (cb-emit cb `(cfg-op :mov ,z 0))
               (cb-emit cb `(cfg-op :fcmp ,dst :ne ,val ,z ,(if (type-f32-p src-ty) 4 8))))
             (let ((sw (max 1 (type-size src-ty st))))
               (cb-emit cb `(cfg-op :cmp ,dst :ne ,val 0 ,(if (= sw 8) 8 4) 0))))
         dst))
      ;; Float <-> Float
      ((and (type-f32-p src-ty) (type-f64-p dst-ty))
       (let ((dst (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :fcvt ,dst ,val :f32-to-f64))
         dst))
      ((and (type-f64-p src-ty) (type-f32-p dst-ty))
       (let ((dst (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :fcvt ,dst ,val :f64-to-f32))
         dst))
      ;; Int -> Float
      ((and (not (type-float-p src-ty)) (type-float-p dst-ty))
       (let* ((sw  (max 1 (type-size src-ty st)))
              (ss  (if (type-signed-p src-ty) 1 0))
              (in-reg val)
              (dst (cb-fresh-temp cb))
              (to-f64 (type-f64-p dst-ty)))
         (when (< sw 4)
           (setf in-reg (cb-fresh-temp cb))
           (cb-emit cb `(cfg-op :cast ,in-reg ,val ,sw ,ss 4 ,ss))
           (setf sw 4))
         (let ((kind (cond
                       ((and (= sw 8) (= ss 1)) (if to-f64 :i64-to-f64 :i64-to-f32))
                       ((and (= sw 8) (= ss 0)) (if to-f64 :u64-to-f64 :u64-to-f32))
                       ((= ss 1)                (if to-f64 :i32-to-f64 :i32-to-f32))
                       (t                       (if to-f64 :u32-to-f64 :u32-to-f32)))))
           (cb-emit cb `(cfg-op :fcvt ,dst ,in-reg ,kind))
           dst)))
      ;; Float -> Int
      ((and (type-float-p src-ty) (not (type-float-p dst-ty)))
       (let* ((dw  (max 1 (type-size dst-ty st)))
              (ds  (if (type-signed-p dst-ty) 1 0))
              (from-f64 (type-f64-p src-ty))
              (tmp (cb-fresh-temp cb))
              (kind (cond
                      ((and (= dw 8) (= ds 1)) (if from-f64 :f64-to-i64 :f32-to-i64))
                      ((and (= dw 8) (= ds 0)) (if from-f64 :f64-to-u64 :f32-to-u64))
                      ((and (= dw 4) (= ds 0)) (if from-f64 :f64-to-u32 :f32-to-u32))
                      (t                       (if from-f64 :f64-to-i32 :f32-to-i32)))))
         (cb-emit cb `(cfg-op :fcvt ,tmp ,val ,kind))
         (if (< dw 4)
             (let ((narrow (cb-fresh-temp cb)))
               (cb-emit cb `(cfg-op :cast ,narrow ,tmp 4 1 ,dw ,ds))
               narrow)
             tmp)))
      ;; Scalar integer/pointer widening or narrowing (e.g., i32 -> i64 sign-extension on x86-64)
      ((and (not (type-float-p src-ty)) (not (type-float-p dst-ty))
            (not (type-aggregate-p src-ty)) (not (type-aggregate-p dst-ty))
            (not (type-array-p src-ty)) (not (type-array-p dst-ty)))
       (let ((sw (max 1 (type-size src-ty st)))
             (dw (max 1 (type-size dst-ty st)))
             (ss (if (type-signed-p src-ty) 1 0))
             (ds (if (type-signed-p dst-ty) 1 0)))
         (if (/= sw dw)
             (let ((dst (cb-fresh-temp cb)))
               (cb-emit cb `(cfg-op :cast ,dst ,val ,sw ,ss ,dw ,ds))
               dst)
             val)))
      (t val))))

(defun lower-cond-to-cfg (cb expr)
  "Lower a branch condition expression to a 0/1 or integer truthy register, handling floats NaN-safely."
  (let ((ty  (infer-expr-type cb expr))
        (reg (lower-expr-to-cfg cb expr)))
    (if (type-float-p ty)
        (let ((z   (cb-fresh-temp cb))
              (res (cb-fresh-temp cb)))
          (cb-emit cb `(cfg-op :mov ,z 0))
          (cb-emit cb `(cfg-op :fcmp ,res :ne ,reg ,z ,(if (type-f64-p ty) 8 4)))
          res)
        reg)))

(defun emit-binary-op-val (cb op lhs-reg rhs-reg lt rt rty)
  "Emit CFG ops for binary operator OP on already-evaluated LHS-REG and RHS-REG."
  (let* ((me (cfg-builder-env cb))
         (st (mod-env-structs me))
         (dst (cb-fresh-temp cb)))
    (cond
      ;; Pointer + int
      ((and (eq op :add) (type-ptr-p lt))
       (let ((stride (max 1 (type-size (type-pointee lt) st)))
             (idx64  (cb-fresh-temp cb))
             (scaled (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :cast ,idx64 ,rhs-reg
                              ,(if (type-64-p rt) 8 4) ,(if (type-signed-p rt) 1 0) 8 1))
         (if (= stride 1)
             (cb-emit cb `(cfg-op :add ,dst ,lhs-reg ,idx64 8))
             (progn
               (cb-emit cb `(cfg-op :mul ,scaled ,idx64 ,stride 8))
               (cb-emit cb `(cfg-op :add ,dst ,lhs-reg ,scaled 8))))
         dst))
      ;; int + Pointer
      ((and (eq op :add) (type-ptr-p rt))
       (let ((stride (max 1 (type-size (type-pointee rt) st)))
             (idx64  (cb-fresh-temp cb))
             (scaled (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :cast ,idx64 ,lhs-reg
                              ,(if (type-64-p lt) 8 4) ,(if (type-signed-p lt) 1 0) 8 1))
         (if (= stride 1)
             (cb-emit cb `(cfg-op :add ,dst ,rhs-reg ,idx64 8))
             (progn
               (cb-emit cb `(cfg-op :mul ,scaled ,idx64 ,stride 8))
               (cb-emit cb `(cfg-op :add ,dst ,rhs-reg ,scaled 8))))
         dst))
      ;; Pointer - Pointer -> (ptr1 - ptr2) / sizeof(*ptr1)
      ((and (eq op :sub) (type-ptr-p lt) (type-ptr-p rt))
       (let ((stride (max 1 (type-size (type-pointee lt) st)))
             (diff   (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :sub ,diff ,lhs-reg ,rhs-reg 8))
         (if (= stride 1)
             diff
             (progn
               (cb-emit cb `(cfg-op :div ,dst ,diff ,stride 8 1))
               dst))))
      ;; Pointer - int
      ((and (eq op :sub) (type-ptr-p lt))
       (let ((stride (max 1 (type-size (type-pointee lt) st)))
             (idx64  (cb-fresh-temp cb))
             (scaled (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :cast ,idx64 ,rhs-reg
                              ,(if (type-64-p rt) 8 4) ,(if (type-signed-p rt) 1 0) 8 1))
         (if (= stride 1)
             (cb-emit cb `(cfg-op :sub ,dst ,lhs-reg ,idx64 8))
             (progn
               (cb-emit cb `(cfg-op :mul ,scaled ,idx64 ,stride 8))
               (cb-emit cb `(cfg-op :sub ,dst ,lhs-reg ,scaled 8))))
         dst))
      ;; Comparisons (float SSE2 vs integer signed/unsigned 32/64-bit)
      ((member op '(:eq :ne :lt :le :gt :ge))
       (let* ((cty (promote-binop-type lt rt)))
         (if (type-float-p cty)
             (let ((l (emit-coerce-val cb lhs-reg lt cty))
                   (r (emit-coerce-val cb rhs-reg rt cty))
                   (w (if (type-f64-p cty) 8 4)))
               (cb-emit cb `(cfg-op :fcmp ,dst ,op ,l ,r ,w))
               dst)
             (let* (
              (w   (if (type-64-p cty) 8 4))
              (sgn (if (type-signed-p cty) 1 0))
              (l   lhs-reg)
              (r   rhs-reg))
         (when (and (= w 8) (not (type-64-p lt)))
           (setf l (cb-fresh-temp cb))
           (cb-emit cb `(cfg-op :cast ,l ,lhs-reg 4 ,(if (type-signed-p lt) 1 0) 8 ,sgn)))
         (when (and (= w 8) (not (type-64-p rt)))
           (setf r (cb-fresh-temp cb))
           (cb-emit cb `(cfg-op :cast ,r ,rhs-reg 4 ,(if (type-signed-p rt) 1 0) 8 ,sgn)))
               (cb-emit cb `(cfg-op :cmp ,dst ,op ,l ,r ,w ,sgn))
               dst))))
      ;; Floating-point arithmetic (+, -, *, /)
      ((and (type-float-p rty) (member op '(:add :sub :mul :div)))
       (let ((l   (emit-coerce-val cb lhs-reg lt rty))
             (r   (emit-coerce-val cb rhs-reg rt rty))
             (w   (if (type-f64-p rty) 8 4))
             (fop (ecase op (:add :fadd) (:sub :fsub) (:mul :fmul) (:div :fdiv))))
         (cb-emit cb `(cfg-op ,fop ,dst ,l ,r ,w))
         dst))
      ;; Right shift (arithmetic vs logical based on LHS signedness)
      ((eq op :shr)
       (let ((w   (if (type-64-p rty) 8 4))
             (sgn (if (type-signed-p lt) 1 0)))
         (cb-emit cb `(cfg-op :shr ,dst ,lhs-reg ,rhs-reg ,w ,sgn))
         dst))
      ;; Division / Modulo (signed vs unsigned, 32-bit vs 64-bit)
      ((member op '(:div :mod))
       (let* ((w   (if (type-64-p rty) 8 4))
              (sgn (if (type-signed-p rty) 1 0))
              (l   lhs-reg)
              (r   rhs-reg))
         (when (and (= w 8) (not (type-64-p lt)))
           (setf l (cb-fresh-temp cb))
           (cb-emit cb `(cfg-op :cast ,l ,lhs-reg 4 ,(if (type-signed-p lt) 1 0) 8 ,sgn)))
         (when (and (= w 8) (not (type-64-p rt)))
           (setf r (cb-fresh-temp cb))
           (cb-emit cb `(cfg-op :cast ,r ,rhs-reg 4 ,(if (type-signed-p rt) 1 0) 8 ,sgn)))
         (cb-emit cb `(cfg-op ,op ,dst ,l ,r ,w ,sgn))
         dst))
      ;; General ALU (+, -, *, &, |, ^, <<, <<<)
      (t
       (let* ((w   (if (type-64-p rty) 8 4))
              (sgn (if (type-signed-p rty) 1 0))
              (l   lhs-reg)
              (r   rhs-reg))
         (when (and (= w 8) (not (eq op :shl)) (not (type-64-p lt)))
           (setf l (cb-fresh-temp cb))
           (cb-emit cb `(cfg-op :cast ,l ,lhs-reg 4 ,(if (type-signed-p lt) 1 0) 8 ,sgn)))
         (when (and (= w 8) (not (eq op :shl)) (not (type-64-p rt)))
           (setf r (cb-fresh-temp cb))
           (cb-emit cb `(cfg-op :cast ,r ,rhs-reg 4 ,(if (type-signed-p rt) 1 0) 8 ,sgn)))
         (cb-emit cb `(cfg-op ,op ,dst ,l ,r ,w))
         dst)))))

(defun lower-expr-to-cfg (cb expr)
  "Lower a Layer 5 typed expression into CFG ops; return virtual register holding result."
  (let* ((me (cfg-builder-env cb))
         (st (mod-env-structs me)))
    (ecase (car expr)
      (t-lit
       (let ((dst (cb-fresh-temp cb))
             (v   (second expr)))
         (cond
           ((typep v 'single-float)
            (cb-emit cb `(cfg-op :mov ,dst ,(float-to-ieee32-bits v))))
           ((floatp v)
            (cb-emit cb `(cfg-op :mov ,dst ,(float-to-ieee64-bits v))))
           (t
            (cb-emit cb `(cfg-op :mov ,dst ,v))))
         dst))
      (t-sizeof
       (let ((dst (cb-fresh-temp cb))
             (sz  (type-size (second expr) st)))
         (cb-emit cb `(cfg-op :mov ,dst ,sz))
         dst))
      (t-sizeof-expr
       (let* ((inner (second expr))
              (ty (infer-expr-type cb inner :decay-array nil))
              (dst (cb-fresh-temp cb))
              (sz  (type-size ty st)))
         (cb-emit cb `(cfg-op :mov ,dst ,sz))
         dst))
      (t-str
       (let ((lbl (me-intern-string me (second expr)))
             (dst (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :lea-str ,dst ,lbl))
         dst))
      (t-fn-ref
       (let ((dst (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :lea-fn ,dst ,(second expr)))
         dst))
      (t-var
       (let ((name (second expr)))
         (cond
           ((global-var-p cb name)
            (let* ((ginfo (gethash name (mod-env-globals me)))
                   (gty   (first ginfo))
                   (dst   (cb-fresh-temp cb)))
              (if (or (type-array-p gty) (type-aggregate-p gty) (type-f80-p gty))
                  (cb-emit cb `(cfg-op :lea-global ,dst ,name))
                  (cb-emit cb `(cfg-op :load-global ,dst ,name
                                       ,(type-size gty st)
                                       ,(if (type-signed-p gty) 1 0))))
              dst))
           ((fn-symbol-p cb name)
            (let ((dst (cb-fresh-temp cb)))
              (cb-emit cb `(cfg-op :lea-fn ,dst ,name))
              dst))
           (t
            (var-to-reg name)))))
      (t-cast
       (let* ((dst-ty (second expr))
              (src-ex (third expr))
              (src-ty (infer-expr-type cb src-ex))
              (src-reg (lower-expr-to-cfg cb src-ex)))
         (cond
           ((equal dst-ty '(:void)) src-reg)
           ((type-aggregate-p dst-ty) src-reg)
           ((or (type-float-p src-ty) (type-float-p dst-ty)
                (type-f80-p src-ty) (type-f80-p dst-ty)
                (type-bool-p dst-ty))
            (emit-coerce-val cb src-reg src-ty dst-ty))
           (t
            (let ((dst (cb-fresh-temp cb))
                  (sw  (max 1 (type-size src-ty st)))
                  (ss  (if (type-signed-p src-ty) 1 0))
                  (dw  (max 1 (type-size dst-ty st)))
                  (ds  (if (type-signed-p dst-ty) 1 0)))
              (cb-emit cb `(cfg-op :cast ,dst ,src-reg ,sw ,ss ,dw ,ds))
              dst)))))
      (t-addr
       (lower-lvalue-addr cb (second expr)))
      (t-deref
       (let* ((pty     (infer-expr-type cb (second expr)))
              (ptr-reg (lower-expr-to-cfg cb (second expr)))
              (ety     (infer-expr-type cb expr :decay-array nil)))
         (if (or (type-fn-ptr-p pty) (type-aggregate-p ety) (type-array-p ety) (type-f80-p ety))
             ptr-reg
             (let ((w   (max 1 (type-size ety st)))
                   (sgn (if (type-signed-p ety) 1 0))
                   (dst (cb-fresh-temp cb)))
               (cb-emit cb `(cfg-op :load-off ,dst ,ptr-reg 0 ,w ,sgn))
               dst))))
      (t-index
       (let* ((ety (infer-expr-type cb expr :decay-array nil))
              (w   (max 1 (type-size ety st))))
         (cond
           ((or (type-aggregate-p ety) (type-array-p ety) (type-f80-p ety))
            (lower-lvalue-addr cb expr))
           ((member w '(1 2 4 8))
            (multiple-value-bind (base-ex idx-ex) (split-index-operands cb expr)
              (let ((base-reg (lower-expr-to-cfg cb base-ex))
                    (idx-reg  (lower-expr-to-cfg cb idx-ex))
                    (idx-ty   (infer-expr-type cb idx-ex))
                    (sgn      (if (type-signed-p ety) 1 0))
                    (dst      (cb-fresh-temp cb)))
                (cb-emit cb `(cfg-op :load-idx ,dst ,base-reg ,idx-reg ,w ,sgn
                                     ,(if (type-64-p idx-ty) 8 4)
                                     ,(if (type-signed-p idx-ty) 1 0)))
                dst)))
           (t
            (let ((addr (lower-lvalue-addr cb expr))
                  (sgn  (if (type-signed-p ety) 1 0))
                  (dst  (cb-fresh-temp cb)))
              (cb-emit cb `(cfg-op :load-off ,dst ,addr 0 ,w ,sgn))
              dst)))))
      (t-compound-lit
       (let* ((ty   (second expr))
              (init (third expr)))
         (cond
           ((or (type-aggregate-p ty) (type-array-p ty))
            (let ((tmp (cb-fresh-temp cb))
                  (sz  (max 1 (type-size ty st))))
              (push (cons tmp sz) (cfg-builder-regions cb))
              (cb-emit cb `(cfg-op :lea-local ,tmp ,tmp))
              (cb-emit cb `(cfg-op :memzero ,tmp ,sz))
              (cond
                ((and (consp init) (eq (car init) 't-init-list))
                 (lower-local-init-list cb tmp ty (second init) 0))
                ((and (consp init) (eq (car init) 't-str) (type-array-p ty))
                 (let ((sreg (lower-expr-to-cfg cb init))
                       (cpy-sz (min sz (1+ (length (second init))))))
                   (cb-emit cb `(cfg-op :memcpy ,tmp ,sreg ,cpy-sz))))
                (init
                 (let ((sreg (lower-expr-to-cfg cb init)))
                   (cb-emit cb `(cfg-op :memcpy ,tmp ,sreg ,sz)))))
              tmp))
           (t
            (let* ((inner (if (and (consp init) (eq (car init) 't-init-list))
                              (or (first (second init)) '(t-lit 0))
                              init))
                   (ity   (infer-expr-type cb inner))
                   (raw   (lower-expr-to-cfg cb inner)))
              (emit-coerce-val cb raw ity ty))))))
      (t-field-ptr
       (let* ((ptr-reg (lower-expr-to-cfg cb (second expr)))
              (pty     (infer-expr-type cb (second expr)))
              (sty     (type-pointee pty))
              (finfo   (lookup-struct-field (second sty) (third expr) st))
              (fty     (second finfo))
              (foff    (third finfo))
              (fsz     (fourth finfo))
              (boff    (fifth finfo))
              (bw      (sixth finfo))
              (sgn     (if (type-signed-p fty) 1 0))
              (dst     (cb-fresh-temp cb)))
         (cond
           (bw
            (emit-load-bitfield cb ptr-reg foff fsz boff bw (type-signed-p fty)))
           ((or (type-aggregate-p fty) (type-array-p fty) (type-f80-p fty))
            (if (zerop foff)
                ptr-reg
                (progn
                  (cb-emit cb `(cfg-op :add-off ,dst ,ptr-reg ,foff))
                  dst)))
           (t
            (cb-emit cb `(cfg-op :load-off ,dst ,ptr-reg ,foff ,fsz ,sgn))
            dst))))
      (t-field-val
       (let* ((base-expr (second expr))
              (sty      (infer-expr-type cb base-expr))
              (base-reg (if (member (car base-expr) '(t-call t-call-indirect t-compound-lit t-ternary t-comma t-assign t-cast))
                            (lower-expr-to-cfg cb base-expr)
                            (lower-lvalue-addr cb base-expr)))
              (finfo    (lookup-struct-field (second sty) (third expr) st))
              (fty      (second finfo))
              (foff     (third finfo))
              (fsz      (fourth finfo))
              (boff     (fifth finfo))
              (bw       (sixth finfo))
              (sgn      (if (type-signed-p fty) 1 0))
              (dst      (cb-fresh-temp cb)))
         (cond
           (bw
            (emit-load-bitfield cb base-reg foff fsz boff bw (type-signed-p fty)))
           ((or (type-aggregate-p fty) (type-array-p fty) (type-f80-p fty))
            (if (zerop foff)
                base-reg
                (progn
                  (cb-emit cb `(cfg-op :add-off ,dst ,base-reg ,foff))
                  dst)))
           (t
            (cb-emit cb `(cfg-op :load-off ,dst ,base-reg ,foff ,fsz ,sgn))
            dst))))
      (t-call
       (let* ((fname    (second expr))
              (arg-exprs (third expr))
              (is-var-fptr (or (gethash fname (cfg-builder-local-types cb))
                               (gethash fname (mod-env-globals me))))
              (finfo    (unless is-var-fptr (gethash fname (mod-env-fns me))))
              (fparams  (when finfo (first finfo)))
              (ret-ty   (if is-var-fptr
                            (let ((fty (lookup-var-type cb fname)))
                              (cond
                                ((type-fn-ptr-p fty) (second fty))
                                ((and (type-ptr-p fty) (type-fn-ptr-p (second fty))) (second (second fty)))
                                (t '(:i32))))
                            (if finfo (second finfo) '(:i32))))
              (fp-ptys  (when is-var-fptr (fn-ptr-param-types (lookup-var-type cb fname))))
              (ext-p    (if (and finfo (third finfo)) 1 0))
              (var-p    (if (and finfo (fourth finfo)) 1 0))
              (agg-ret-p (type-aggregate-p ret-ty))
              (agg-ret-classes (when agg-ret-p (classify-sysv-aggregate ret-ty st)))
              (sret-p   (and agg-ret-p (equal agg-ret-classes '(:memory))))
              (ret-reg  (when agg-ret-p
                          (let ((r (cb-fresh-temp cb))
                                (rsz (max 1 (type-size ret-ty st))))
                            (push (cons r rsz) (cfg-builder-regions cb))
                            (cb-emit cb `(cfg-op :lea-local ,r ,r))
                            r)))
              (raw-arg-specs
                (loop for ae in arg-exprs
                      for idx from 0
                      for aty = (infer-expr-type cb ae)
                      for areg = (lower-expr-to-cfg cb ae)
                      for decl-ty = (cond
                                      ((and fparams (< idx (length fparams))) (second (nth idx fparams)))
                                      ((and fp-ptys (< idx (length fp-ptys))) (nth idx fp-ptys))
                                      (t nil))
                      for eff-ty = (cond
                                     (decl-ty decl-ty)
                                     ;; C default argument promotion for variadic / unprototyped args: float -> double
                                     ((and (or (= var-p 1) (null fparams)) (type-f32-p aty)) '(:f64))
                                     (t aty))
                      collect (cond
                                ((type-aggregate-p eff-ty)
                                 (list areg :agg (max 1 (type-size eff-ty st))
                                       (classify-sysv-aggregate eff-ty st)
                                       (type-align eff-ty st)))
                                ((type-f80-p eff-ty)
                                 (let ((coerced (emit-coerce-val cb areg aty eff-ty)))
                                   (list coerced :agg 16 '(:memory) 16)))
                                (t
                                 (let* ((coerced (emit-coerce-val cb areg aty eff-ty))
                                        (acls (cond ((type-f32-p eff-ty) :f32)
                                                    ((type-f64-p eff-ty) :f64)
                                                    (t :gp))))
                                   (list coerced acls))))))
              (arg-specs (if sret-p
                             (cons (list ret-reg :gp) raw-arg-specs)
                             raw-arg-specs))
              (ret-cls  (cond
                          (sret-p :sret)
                          (agg-ret-p (list* :agg-ret ret-reg (max 1 (type-size ret-ty st)) agg-ret-classes))
                          ((type-f32-p ret-ty) :f32)
                          ((type-f64-p ret-ty) :f64)
                          (t :gp)))
              (dst      (cb-fresh-temp cb)))
         (if is-var-fptr
             (let ((fptr-reg (lower-expr-to-cfg cb `(t-var ,fname))))
               (cb-emit cb `(cfg-op :call-indirect ,dst ,fptr-reg ,arg-specs ,ret-cls)))
             (cb-emit cb `(cfg-op :call ,dst ,fname ,ext-p ,var-p ,arg-specs ,ret-cls)))
         (if agg-ret-p ret-reg dst)))
      (t-va-start
       (let* ((ap-reg (lower-expr-to-cfg cb (second expr)))
              (dst    (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :va-start ,dst ,ap-reg
                              ,(cfg-builder-n-gp-params cb)
                              ,(cfg-builder-n-fp-params cb)
                              ,(cfg-builder-n-stack-params cb)))
         dst))
      (t-va-copy
       (let* ((dst-ap (lower-expr-to-cfg cb (second expr)))
              (src-ap (lower-expr-to-cfg cb (third expr)))
              (res    (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :memcpy ,dst-ap ,src-ap 24))
         (cb-emit cb `(cfg-op :mov ,res 0))
         res))
      (t-alloca
       (let* ((sz-reg (lower-expr-to-cfg cb (second expr)))
              (dst    (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :alloca ,dst ,sz-reg))
         dst))
      (t-va-arg
       (let* ((vty    (second expr))
              (ap-reg (lower-expr-to-cfg cb (third expr))))
         (if (or (type-aggregate-p vty) (type-f80-p vty))
             (let* ((sz      (max 1 (type-size vty st)))
                    (alloc   (* 8 (ceiling sz 8)))
                    (classes (if (type-f80-p vty) '(:memory) (classify-sysv-aggregate vty st)))
                    (align   (type-align vty st))
                    (dst     (cb-fresh-temp cb)))
               (push (cons dst alloc) (cfg-builder-regions cb))
               (cb-emit cb `(cfg-op :lea-local ,dst ,dst))
               (cb-emit cb `(cfg-op :va-arg-agg ,dst ,ap-reg ,sz ,classes ,align))
               dst)
             (let ((fp-p (if (type-float-p vty) 1 0))
                   (dst  (cb-fresh-temp cb)))
               (cb-emit cb `(cfg-op :va-arg ,dst ,ap-reg ,fp-p))
               dst))))
      (t-call-indirect
       (let* ((fptr-reg (lower-expr-to-cfg cb (second expr)))
              (fty      (infer-expr-type cb (second expr)))
              (ret-ty   (infer-expr-type cb expr))
              (fp-ptys  (fn-ptr-param-types fty))
              (agg-ret-p (type-aggregate-p ret-ty))
              (agg-ret-classes (when agg-ret-p (classify-sysv-aggregate ret-ty st)))
              (sret-p   (and agg-ret-p (equal agg-ret-classes '(:memory))))
              (ret-reg  (when agg-ret-p
                          (let ((r (cb-fresh-temp cb))
                                (rsz (max 1 (type-size ret-ty st))))
                            (push (cons r rsz) (cfg-builder-regions cb))
                            (cb-emit cb `(cfg-op :lea-local ,r ,r))
                            r)))
              (raw-arg-specs
                (loop for ae in (third expr)
                      for idx from 0
                      for aty = (infer-expr-type cb ae)
                      for areg = (lower-expr-to-cfg cb ae)
                      for decl-ty = (when (and fp-ptys (< idx (length fp-ptys))) (nth idx fp-ptys))
                      for eff-ty = (or decl-ty (if (type-f32-p aty) '(:f64) aty))
                      collect (cond
                                ((type-aggregate-p eff-ty)
                                 (list areg :agg (max 1 (type-size eff-ty st))
                                       (classify-sysv-aggregate eff-ty st)
                                       (type-align eff-ty st)))
                                ((type-f80-p eff-ty)
                                 (let ((coerced (emit-coerce-val cb areg aty eff-ty)))
                                   (list coerced :agg 16 '(:memory) 16)))
                                (t
                                 (let* ((coerced (emit-coerce-val cb areg aty eff-ty))
                                        (acls (cond ((type-f32-p eff-ty) :f32)
                                                    ((type-f64-p eff-ty) :f64)
                                                    (t :gp))))
                                   (list coerced acls))))))
              (arg-specs (if sret-p
                             (cons (list ret-reg :gp) raw-arg-specs)
                             raw-arg-specs))
              (ret-cls  (cond
                          (sret-p :sret)
                          (agg-ret-p (list* :agg-ret ret-reg (max 1 (type-size ret-ty st)) agg-ret-classes))
                          ((type-f32-p ret-ty) :f32)
                          ((type-f64-p ret-ty) :f64)
                          (t :gp)))
              (dst      (cb-fresh-temp cb)))
         (cb-emit cb `(cfg-op :call-indirect ,dst ,fptr-reg ,arg-specs ,ret-cls))
         (if agg-ret-p ret-reg dst)))
      (t-land
       (let* ((res       (cb-fresh-temp cb))
              (rhs-lbl   (cb-fresh-label cb "land_rhs"))
              (false-lbl (cb-fresh-label cb "land_f"))
              (end-lbl   (cb-fresh-label cb "land_end"))
              (lreg      (lower-cond-to-cfg cb (second expr))))
         (cb-finish-block cb `(cfg-br ,lreg ,rhs-lbl ,false-lbl))
         (cb-start-block cb rhs-lbl)
         (let ((rreg (lower-cond-to-cfg cb (third expr))))
           (cb-emit cb `(cfg-op :cmp ,res :ne ,rreg 0 8 0))
           (cb-finish-block cb `(cfg-jmp ,end-lbl)))
         (cb-start-block cb false-lbl)
         (cb-emit cb `(cfg-op :mov ,res 0))
         (cb-finish-block cb `(cfg-jmp ,end-lbl))
         (cb-start-block cb end-lbl)
         res))
      (t-lor
       (let* ((res      (cb-fresh-temp cb))
              (true-lbl (cb-fresh-label cb "lor_t"))
              (rhs-lbl  (cb-fresh-label cb "lor_rhs"))
              (end-lbl  (cb-fresh-label cb "lor_end"))
              (lreg     (lower-cond-to-cfg cb (second expr))))
         (cb-finish-block cb `(cfg-br ,lreg ,true-lbl ,rhs-lbl))
         (cb-start-block cb true-lbl)
         (cb-emit cb `(cfg-op :mov ,res 1))
         (cb-finish-block cb `(cfg-jmp ,end-lbl))
         (cb-start-block cb rhs-lbl)
         (let ((rreg (lower-cond-to-cfg cb (third expr))))
           (cb-emit cb `(cfg-op :cmp ,res :ne ,rreg 0 8 0))
           (cb-finish-block cb `(cfg-jmp ,end-lbl)))
         (cb-start-block cb end-lbl)
         res))
      (t-ternary
       (let* ((res      (cb-fresh-temp cb))
              (tt       (infer-expr-type cb (third expr)))
              (et       (infer-expr-type cb (fourth expr)))
              (void-p   (or (equal tt '(:void)) (equal et '(:void))))
              (res-ty   (cond
                          (void-p '(:void))
                          ((or (type-ptr-p tt) (type-fn-ptr-p tt)) tt)
                          ((or (type-ptr-p et) (type-fn-ptr-p et)) et)
                          (t (promote-binop-type tt et))))
              (then-lbl (cb-fresh-label cb "tern_t"))
              (else-lbl (cb-fresh-label cb "tern_e"))
              (end-lbl  (cb-fresh-label cb "tern_end"))
              (cond-reg (lower-cond-to-cfg cb (second expr))))
         (cb-finish-block cb `(cfg-br ,cond-reg ,then-lbl ,else-lbl))
         (cb-start-block cb then-lbl)
         (if void-p
             (progn
               (lower-expr-to-cfg cb (third expr))
               (cb-finish-block cb `(cfg-jmp ,end-lbl)))
             (let* ((treg (lower-expr-to-cfg cb (third expr)))
                    (tc   (emit-coerce-val cb treg tt res-ty)))
               (cb-emit cb `(cfg-op :mov ,res ,tc))
               (cb-finish-block cb `(cfg-jmp ,end-lbl))))
         (cb-start-block cb else-lbl)
         (if void-p
             (progn
               (lower-expr-to-cfg cb (fourth expr))
               (cb-finish-block cb `(cfg-jmp ,end-lbl)))
             (let* ((ereg (lower-expr-to-cfg cb (fourth expr)))
                    (ec   (emit-coerce-val cb ereg et res-ty)))
               (cb-emit cb `(cfg-op :mov ,res ,ec))
               (cb-finish-block cb `(cfg-jmp ,end-lbl))))
         (cb-start-block cb end-lbl)
         (when void-p
           (cb-emit cb `(cfg-op :mov ,res 0)))
         res))
      (t-comma
       (lower-expr-to-cfg cb (second expr))
       (lower-expr-to-cfg cb (third expr)))
      (t-stmt-expr
       (let* ((sts (second expr))
              (last-st (car (last sts))))
         (if (null sts)
             (let ((z (cb-fresh-temp cb)))
               (cb-emit cb `(cfg-op :mov ,z 0))
               z)
             (progn
               (lower-stmts-to-cfg cb (butlast sts))
               (if (and (consp last-st) (eq (car last-st) 't-expr-stmt))
                   (lower-expr-to-cfg cb (second last-st))
                   (progn
                     (lower-stmts-to-cfg cb (list last-st))
                     (let ((z (cb-fresh-temp cb)))
                       (cb-emit cb `(cfg-op :mov ,z 0))
                       z)))))))
      (t-unary
       (let* ((op (second expr))
              (val (lower-expr-to-cfg cb (third expr)))
              (ty  (infer-expr-type cb (third expr)))
              (w   (cond ((type-f64-p ty) 8)
                         ((type-f32-p ty) 4)
                         ((type-64-p ty) 8)
                         (t 4)))
              (dst (cb-fresh-temp cb)))
         (ecase op
           (:not
            (if (type-float-p ty)
                (let ((z (cb-fresh-temp cb)))
                  (cb-emit cb `(cfg-op :mov ,z 0))
                  (cb-emit cb `(cfg-op :fcmp ,dst :eq ,val ,z ,w)))
                (cb-emit cb `(cfg-op :cmp ,dst :eq ,val 0 ,w 0))))
           (:neg
            (if (type-float-p ty)
                (cb-emit cb `(cfg-op :fneg ,dst ,val ,w))
                (cb-emit cb `(cfg-op :neg ,dst ,val ,w))))
           (:bitnot  (cb-emit cb `(cfg-op :bitnot ,dst ,val ,w)))
           (:bswap64 (cb-emit cb `(cfg-op :bswap64 ,dst ,val))))
         dst))
      ((t-pre-inc t-post-inc)
       (let* ((post-p (eq (car expr) 't-post-inc))
              (binop  (if (eq (second expr) :inc) :add :sub))
              (lval   (third expr))
              (lty    (infer-expr-type cb lval))
              (one    (cb-fresh-temp cb))
              (one-ty (if (type-float-p lty) lty '(:i32)))
              (old    (cb-fresh-temp cb)))
         (cond
           ((type-f64-p lty) (cb-emit cb `(cfg-op :mov ,one ,(float-to-ieee64-bits 1.0d0))))
           ((type-f32-p lty) (cb-emit cb `(cfg-op :mov ,one ,(float-to-ieee32-bits 1.0f0))))
           (t                (cb-emit cb `(cfg-op :mov ,one 1))))
         (multiple-value-bind (bf-base bf-ptr-p bf-info) (bitfield-lvalue-info cb lval)
           (cond
             (bf-info
              (let* ((base-reg (if bf-ptr-p
                                   (lower-expr-to-cfg cb bf-base)
                                   (lower-lvalue-addr cb bf-base)))
                     (sgn-p    (type-signed-p (second bf-info)))
                     (bf-old   (emit-load-bitfield cb base-reg (third bf-info) (fourth bf-info)
                                                   (fifth bf-info) (sixth bf-info) sgn-p))
                     (raw-new  (emit-binary-op-val cb binop bf-old one lty one-ty lty))
                     (bf-new   (emit-store-bitfield cb base-reg (third bf-info) (fourth bf-info)
                                                    (fifth bf-info) (sixth bf-info) raw-new sgn-p)))
                (if post-p bf-old bf-new)))
             ((and (eq (car lval) 't-var) (not (global-var-p cb (second lval))))
              (let* ((vreg (var-to-reg (second lval))))
                (cb-emit cb `(cfg-op :mov ,old ,vreg))
                (let ((new (emit-binary-op-val cb binop old one lty one-ty lty)))
                  (cb-emit cb `(cfg-op :mov ,vreg ,new))
                  (if post-p old new))))
             (t
              (let* ((addr (lower-lvalue-addr cb lval))
                     (w    (max 1 (type-size lty st)))
                     (sgn  (if (type-signed-p lty) 1 0)))
                (cb-emit cb `(cfg-op :load-off ,old ,addr 0 ,w ,sgn))
                (let ((new (emit-binary-op-val cb binop old one lty one-ty lty)))
                  (cb-emit cb `(cfg-op :store-off ,new ,addr 0 ,w))
                  (if post-p old new))))))))
      (t-assign
       (let* ((lhs (second expr))
              (lty (infer-expr-type cb lhs))
              (rty (infer-expr-type cb (third expr)))
              (raw (lower-expr-to-cfg cb (third expr)))
              (val (emit-coerce-val cb raw rty lty))
              (res (emit-store-lvalue cb lhs val)))
         (if (bitfield-lvalue-info cb lhs) res val)))
      (t-compound-assign
       (let* ((op   (second expr))
              (lhs  (third expr))
              (rhs-ex (fourth expr))
              (lty  (infer-expr-type cb lhs))
              (rty  (infer-expr-type cb rhs-ex))
              (res-ty (if (type-ptr-p lty) lty (promote-binop-type lty rty))))
         (multiple-value-bind (bf-base bf-ptr-p bf-info) (bitfield-lvalue-info cb lhs)
           (cond
             (bf-info
              (let* ((base-reg (if bf-ptr-p
                                   (lower-expr-to-cfg cb bf-base)
                                   (lower-lvalue-addr cb bf-base)))
                     (sgn-p    (type-signed-p (second bf-info)))
                     (bf-old   (emit-load-bitfield cb base-reg (third bf-info) (fourth bf-info)
                                                   (fifth bf-info) (sixth bf-info) sgn-p))
                     (rreg     (lower-expr-to-cfg cb rhs-ex))
                     (raw-new  (emit-binary-op-val cb op bf-old rreg lty rty res-ty))
                     (coerced  (emit-coerce-val cb raw-new res-ty lty)))
                (emit-store-bitfield cb base-reg (third bf-info) (fourth bf-info)
                                     (fifth bf-info) (sixth bf-info) coerced sgn-p)))
             ((and (eq (car lhs) 't-var) (not (global-var-p cb (second lhs))))
              (let* ((vreg (var-to-reg (second lhs)))
                     (rreg (lower-expr-to-cfg cb rhs-ex))
                     (raw-new (emit-binary-op-val cb op vreg rreg lty rty res-ty))
                     (new (emit-coerce-val cb raw-new res-ty lty)))
                (cb-emit cb `(cfg-op :mov ,vreg ,new))
                new))
             (t
              (let* ((addr (lower-lvalue-addr cb lhs))
                     (w    (max 1 (type-size lty st)))
                     (sgn  (if (type-signed-p lty) 1 0))
                     (old  (cb-fresh-temp cb)))
                (cb-emit cb `(cfg-op :load-off ,old ,addr 0 ,w ,sgn))
                (let* ((rreg (lower-expr-to-cfg cb rhs-ex))
                       (raw-new (emit-binary-op-val cb op old rreg lty rty res-ty))
                       (new (emit-coerce-val cb raw-new res-ty lty)))
                  (cb-emit cb `(cfg-op :store-off ,new ,addr 0 ,w))
                  new)))))))
      (t-binop
       (let* ((op   (second expr))
              (lt   (infer-expr-type cb (third expr)))
              (rt   (infer-expr-type cb (fourth expr)))
              (lhs  (lower-expr-to-cfg cb (third expr)))
              (rhs  (lower-expr-to-cfg cb (fourth expr)))
              (rty  (infer-expr-type cb expr)))
         (emit-binary-op-val cb op lhs rhs lt rt rty))))))

(defun lower-local-init-value (cb base-reg target-ty val-expr off &optional boff bw)
  "Store a single local initializer expression (or nested init-list / string) at BASE-REG + OFF."
  (let ((st (mod-env-structs (cfg-builder-env cb))))
    (cond
      (bw
       (let* ((ety-in (infer-expr-type cb val-expr))
              (raw (lower-expr-to-cfg cb val-expr))
              (vreg (emit-coerce-val cb raw ety-in target-ty)))
         (emit-store-bitfield cb base-reg off (max 1 (type-size target-ty st))
                              boff bw vreg (type-signed-p target-ty))))
      ((and (consp val-expr) (eq (car val-expr) 't-init-list))
       (if (or (type-aggregate-p target-ty) (type-array-p target-ty))
           (lower-local-init-list cb base-reg target-ty (second val-expr) off)
           ;; Superfluous braces around scalar initializer: e.g. { (1) }
           (when (second val-expr)
             (lower-local-init-value cb base-reg target-ty (first (second val-expr)) off boff bw))))
      ((and (consp val-expr) (eq (car val-expr) 't-str) (type-array-p target-ty))
       (let* ((sreg (lower-expr-to-cfg cb val-expr))
              (dst-addr (if (zerop off)
                            base-reg
                            (let ((t1 (cb-fresh-temp cb)))
                              (cb-emit cb `(cfg-op :add-off ,t1 ,base-reg ,off))
                              t1)))
              (cpy-sz (min (max 1 (type-size target-ty st)) (1+ (length (second val-expr))))))
         (cb-emit cb `(cfg-op :memcpy ,dst-addr ,sreg ,cpy-sz))))
      ((or (type-aggregate-p target-ty) (type-f80-p target-ty))
       (let ((sz (type-size target-ty st)))
         (when (> sz 0)
           (let* ((ety-in (infer-expr-type cb val-expr))
                  (raw  (lower-expr-to-cfg cb val-expr))
                  (sreg (if (type-f80-p target-ty) (emit-coerce-val cb raw ety-in target-ty) raw))
                  (dst-addr (if (zerop off)
                                base-reg
                                (let ((t1 (cb-fresh-temp cb)))
                                  (cb-emit cb `(cfg-op :add-off ,t1 ,base-reg ,off))
                                  t1))))
             (cb-emit cb `(cfg-op :memcpy ,dst-addr ,sreg ,sz))))))
      (t
       (let* ((ety-in (infer-expr-type cb val-expr))
              (raw (lower-expr-to-cfg cb val-expr))
              (vreg (emit-coerce-val cb raw ety-in target-ty)))
         (cb-emit cb `(cfg-op :store-off ,vreg ,base-reg ,off ,(max 1 (type-size target-ty st)))))))))

(defun lower-local-desig-path (cb base-reg cur-ty path val-expr cur-off)
  (let ((st (mod-env-structs (cfg-builder-env cb))))
    (if (null path)
        (lower-local-init-value cb base-reg cur-ty val-expr cur-off)
        (let ((step (first path))
              (rest (rest path)))
          (cond
            ((and (eq (first step) :field) (type-aggregate-p cur-ty))
             (let* ((finfo (lookup-struct-field (second cur-ty) (second step) st))
                    (fty   (second finfo))
                    (foff  (+ cur-off (third finfo)))
                    (boff  (fifth finfo))
                    (bw    (sixth finfo)))
               (if (null rest)
                   (lower-local-init-value cb base-reg fty val-expr foff boff bw)
                   (lower-local-desig-path cb base-reg fty rest val-expr foff))))
            ((and (eq (first step) :idx) (type-array-p cur-ty))
             (let* ((ety  (second cur-ty))
                    (esz  (max 1 (type-size ety st)))
                    (eoff (+ cur-off (* (second step) esz))))
               (lower-local-desig-path cb base-reg ety rest val-expr eoff))))))))

(defun consume-local-init-items (cb base-reg ty items base-off &key (already-braced nil))
  "C99 §6.7.9 brace-elision consumer for local aggregate/array initializers.
Returns remaining ITEMS."
  (let ((st (mod-env-structs (cfg-builder-env cb))))
    (cond
      ((null items) nil)
      ((and (not already-braced)
            (consp (car items))
            (eq (caar items) 't-init-list))
       (lower-local-init-value cb base-reg ty (car items) base-off)
       (cdr items))
      ((and (not already-braced)
            (type-array-p ty)
            (consp (car items))
            (eq (caar items) 't-str))
       (lower-local-init-value cb base-reg ty (car items) base-off)
       (cdr items))
      ((and (not already-braced)
            (type-aggregate-p ty)
            (type-aggregate-p (infer-expr-type cb (car items))))
       (lower-local-init-value cb base-reg ty (car items) base-off)
       (cdr items))
      ((type-array-p ty)
       (let* ((ety (second ty))
              (cnt (or (third ty) 0))
              (esz (max 1 (type-size ety st)))
              (rem items))
         (if (> cnt 0)
             (dotimes (i cnt rem)
               (when rem
                 (setf rem (consume-local-init-items cb base-reg ety rem (+ base-off (* i esz))))))
             (let ((i 0))
               (loop while rem
                     do (setf rem (consume-local-init-items cb base-reg ety rem (+ base-off (* i esz))))
                        (incf i))
               rem))))
      ((type-union-p ty)
       (let* ((lay (gethash (second ty) st))
              (f0  (when lay (first (struct-layout-fields lay)))))
         (if f0
             (consume-local-init-items cb base-reg (second f0) items (+ base-off (third f0)))
             (cdr items))))
      ((type-struct-p ty)
       (let* ((lay (gethash (second ty) st))
              (fields (when lay (struct-layout-fields lay)))
              (rem items))
         (dolist (f fields rem)
           (unless (and (string= (first f) "") (sixth f))
             (when rem
               (if (sixth f)
                   (progn
                     (lower-local-init-value cb base-reg (second f) (car rem)
                                             (+ base-off (third f)) (fifth f) (sixth f))
                     (setf rem (cdr rem)))
                   (setf rem (consume-local-init-items cb base-reg (second f) rem
                                                       (+ base-off (third f))))))))))
      (t
       (lower-local-init-value cb base-reg ty (car items) base-off)
       (cdr items)))))

(defun lower-local-init-list (cb base-reg ty init-elems base-off)
  "Store elements of a local aggregate/array initializer list into stack region at BASE-REG + BASE-OFF."
  (let* ((st (mod-env-structs (cfg-builder-env cb)))
         (has-desig (some (lambda (el)
                            (and (consp el)
                                 (member (car el) '(t-desig-idx t-desig-field t-desig-path))))
                          init-elems)))
    (cond
      ((and (not has-desig) (or (type-array-p ty) (type-aggregate-p ty)))
       (consume-local-init-items cb base-reg ty init-elems base-off :already-braced t))
      ((type-array-p ty)
       (let* ((ety (second ty))
              (esz (max 1 (type-size ety st)))
              (pos 0))
         (dolist (el init-elems)
           (cond
             ((and (consp el) (eq (car el) 't-desig-idx))
              (let ((idx (second el)))
                (lower-local-init-value cb base-reg ety (third el) (+ base-off (* idx esz)))
                (setf pos (1+ idx))))
             ((and (consp el) (eq (car el) 't-desig-path))
              (lower-local-desig-path cb base-reg ty (second el) (third el) base-off)
              (when (eq (first (first (second el))) :idx)
                (setf pos (1+ (second (first (second el)))))))
             (t
              (lower-local-init-value cb base-reg ety el (+ base-off (* pos esz)))
              (incf pos))))))
      ((type-aggregate-p ty)
       (let* ((lay (gethash (second ty) st))
              (fields (when lay (struct-layout-fields lay)))
              (n (length fields))
              (pos 0))
         (dolist (el init-elems)
           (cond
             ((and (consp el) (eq (car el) 't-desig-field))
              (let ((idx (position (second el) fields :key #'first :test #'string=)))
                (if idx
                    (let ((f (nth idx fields)))
                      (lower-local-init-value cb base-reg (second f) (third el)
                                              (+ base-off (third f)) (fifth f) (sixth f))
                      (setf pos (1+ idx)))
                    (let ((f (find-struct-field (second ty) (second el) st)))
                      (when f
                        (lower-local-init-value cb base-reg (second f) (third el)
                                                (+ base-off (third f)) (fifth f) (sixth f)))))))
             ((and (consp el) (eq (car el) 't-desig-path))
              (lower-local-desig-path cb base-reg ty (second el) (third el) base-off)
              (when (eq (first (first (second el))) :field)
                (let ((idx (position (second (first (second el))) fields :key #'first :test #'string=)))
                  (when idx (setf pos (1+ idx))))))
             (t
              ;; Skip unnamed bitfields in positional init (keep unnamed nested structs/unions)
              (loop while (and (< pos n)
                               (string= (first (nth pos fields)) "")
                               (sixth (nth pos fields)))
                    do (incf pos))
              (when (< pos n)
                (let ((f (nth pos fields)))
                  (lower-local-init-value cb base-reg (second f) el
                                          (+ base-off (third f)) (fifth f) (sixth f))
                  (incf pos)))))))))))

(defun stmt-has-entry-label-p (stmt)
  "Return T if STMT is or contains a t-label, t-case, or t-default (not crossing nested t-switch for case/default)."
  (case (car stmt)
    ((t-label t-case t-default) t)
    (t-block (some #'stmt-has-entry-label-p (second stmt)))
    (t-if    (or (some #'stmt-has-entry-label-p (third stmt))
                 (some #'stmt-has-entry-label-p (fourth stmt))))
    (t-while (some #'stmt-has-entry-label-p (third stmt)))
    (t-for   (some #'stmt-has-entry-label-p (fifth stmt)))
    (t-do-while (some #'stmt-has-entry-label-p (second stmt)))
    (t-switch (some (lambda (s)
                      (and (not (member (car s) '(t-case t-default) :test #'eq))
                           (stmt-has-entry-label-p s)))
                    (third stmt)))
    (otherwise nil)))

(defun collect-switch-cases (cb stmts)
  "Walk STMTS (stopping at nested t-switch) to collect all t-case/t-default targets.
Returns (values case-list case-ht def-lbl)."
  (let ((case-list '())
        (case-ht   (make-hash-table :test #'eql))
        (def-lbl   nil))
    (labels ((walk (ss)
               (dolist (st ss)
                 (case (car st)
                   (t-case
                    (let ((v (second st)))
                      (unless (gethash v case-ht)
                        (let ((lbl (cb-fresh-label cb "sw_case")))
                          (setf (gethash v case-ht) lbl)
                          (push (cons v lbl) case-list)))))
                   (t-default
                    (unless def-lbl
                      (setf def-lbl (cb-fresh-label cb "sw_def"))))
                   (t-block    (walk (second st)))
                   (t-if       (walk (third st)) (walk (fourth st)))
                   (t-while    (walk (third st)))
                   (t-for      (walk (fifth st)))
                   (t-do-while (walk (second st)))
                   (t-switch   nil)))))
      (walk stmts))
    (values (nreverse case-list) case-ht def-lbl)))

(defun emit-switch-dispatch (cb val-reg sw-w sw-sgn case-list def-lbl)
  "Emit O(N) linear dispatch for <=6 cases or O(log N) binary-search dispatch for >6 cases."
  (cond
    ((null case-list)
     (cb-finish-block cb `(cfg-jmp ,def-lbl)))
    ((<= (length case-list) 6)
     (loop for (cval . clbl) in case-list
           for rest on case-list
           for next-lbl = (if (cdr rest) (cb-fresh-label cb "sw_chk") def-lbl)
           do (let ((cmp-reg (cb-fresh-temp cb)))
                (cb-emit cb `(cfg-op :cmp ,cmp-reg :eq ,val-reg ,cval ,sw-w ,sw-sgn))
                (cb-finish-block cb `(cfg-br ,cmp-reg ,clbl ,next-lbl)))
              (when (cdr rest)
                (cb-start-block cb next-lbl))))
    (t
     (let* ((mask (if (= sw-w 8) #xFFFFFFFFFFFFFFFF #xFFFFFFFF))
            (key-fn (if (= sw-sgn 1)
                        #'car
                        (lambda (p) (logand (car p) mask))))
            (sorted (coerce (sort (copy-list case-list) #'< :key key-fn) 'vector)))
       (labels ((emit-bs (lo hi)
                  (cond
                    ((> lo hi)
                     (cb-finish-block cb `(cfg-jmp ,def-lbl)))
                    ((= lo hi)
                     (let* ((entry (aref sorted lo))
                            (cmp-reg (cb-fresh-temp cb)))
                       (cb-emit cb `(cfg-op :cmp ,cmp-reg :eq ,val-reg ,(car entry) ,sw-w ,sw-sgn))
                       (cb-finish-block cb `(cfg-br ,cmp-reg ,(cdr entry) ,def-lbl))))
                    (t
                     (let* ((mid (floor (+ lo hi) 2))
                            (entry (aref sorted mid))
                            (mval (car entry))
                            (mlbl (cdr entry))
                            (neq-lbl (cb-fresh-label cb "sw_ne"))
                            (cmp-eq (cb-fresh-temp cb)))
                       (cb-emit cb `(cfg-op :cmp ,cmp-eq :eq ,val-reg ,mval ,sw-w ,sw-sgn))
                       (cb-finish-block cb `(cfg-br ,cmp-eq ,mlbl ,neq-lbl))
                       (cb-start-block cb neq-lbl)
                       (cond
                         ((= lo mid)
                          (emit-bs (1+ mid) hi))
                         ((= mid hi)
                          (emit-bs lo (1- mid)))
                         (t
                          (let ((lt-lbl (cb-fresh-label cb "sw_lt"))
                                (gt-lbl (cb-fresh-label cb "sw_gt"))
                                (cmp-lt (cb-fresh-temp cb)))
                            (cb-emit cb `(cfg-op :cmp ,cmp-lt :lt ,val-reg ,mval ,sw-w ,sw-sgn))
                            (cb-finish-block cb `(cfg-br ,cmp-lt ,lt-lbl ,gt-lbl))
                            (cb-start-block cb lt-lbl)
                            (emit-bs lo (1- mid))
                            (cb-start-block cb gt-lbl)
                            (emit-bs (1+ mid) hi)))))))))
         (emit-bs 0 (1- (length sorted))))))))

(defun lower-stmts-to-cfg (cb stmts)
  (let* ((me (cfg-builder-env cb))
         (st (mod-env-structs me)))
    (dolist (stmt stmts)
      ;; Allow labels/cases/defaults to start a new reachable block even after a return/break/goto!
      (cond
        ((eq (car stmt) 't-label)
         (let ((lbl (format nil "clbl_~A" (second stmt))))
           (when (cfg-builder-cur-label cb)
             (cb-finish-block cb `(cfg-jmp ,lbl)))
           (cb-start-block cb lbl)))
        ((eq (car stmt) 't-case)
         (let* ((top (first (cfg-builder-switch-stack cb)))
                (lbl (and top (gethash (second stmt) (car top)))))
           (unless lbl (error "MiniCFG: 'case' outside of switch in ~A" (cfg-builder-fn-name cb)))
           (when (cfg-builder-cur-label cb)
             (cb-finish-block cb `(cfg-jmp ,lbl)))
           (cb-start-block cb lbl)))
        ((eq (car stmt) 't-default)
         (let* ((top (first (cfg-builder-switch-stack cb)))
                (lbl (and top (cdr top))))
           (unless lbl (error "MiniCFG: 'default' outside of switch in ~A" (cfg-builder-fn-name cb)))
           (when (cfg-builder-cur-label cb)
             (cb-finish-block cb `(cfg-jmp ,lbl)))
           (cb-start-block cb lbl)))
        ((and (null (cfg-builder-cur-label cb))
              (or (eq (car stmt) 't-let)
                  (stmt-has-entry-label-p stmt)))
         ;; Unreachable declaration or compound stmt containing case/default/label: open dead block so lowering proceeds
         (cb-start-block cb (cb-fresh-label cb "dead"))))
      (when (cfg-builder-cur-label cb)
        (ecase (car stmt)
          ((t-label t-case t-default) nil)
        (t-c-goto
         (let ((lbl (format nil "clbl_~A" (second stmt))))
           (cb-finish-block cb `(cfg-jmp ,lbl))))
        (t-block
         (lower-stmts-to-cfg cb (second stmt)))
        (t-let
         (let* ((name (second stmt))
                (ty   (or (third stmt)
                          (when (fourth stmt) (infer-expr-type cb (fourth stmt)))
                          '(:i32)))
                (init (fourth stmt))
                (vreg (var-to-reg name)))
           (setf (gethash name (cfg-builder-local-types cb)) ty)
           (pushnew vreg (cfg-builder-locals cb) :test #'string=)
           (cond
             ((or (type-array-p ty) (type-aggregate-p ty) (type-f80-p ty))
              (let ((sz (max 1 (type-size ty st))))
                (push (cons vreg sz) (cfg-builder-regions cb))
                (cb-emit cb `(cfg-op :lea-local ,vreg ,vreg))
                (when init
                  (cb-emit cb `(cfg-op :memzero ,vreg ,sz))
                  (cond
                    ((and (consp init) (eq (car init) 't-init-list) (not (type-f80-p ty)))
                     (lower-local-init-list cb vreg ty (second init) 0))
                    ((and (consp init) (eq (car init) 't-str) (type-array-p ty))
                     (let ((sreg (lower-expr-to-cfg cb init))
                           (cpy-sz (min sz (1+ (length (second init))))))
                       (cb-emit cb `(cfg-op :memcpy ,vreg ,sreg ,cpy-sz))))
                    ((type-f80-p ty)
                     (let* ((inner (if (and (consp init) (eq (car init) 't-init-list))
                                       (or (first (second init)) '(t-lit 0))
                                       init))
                            (ity  (infer-expr-type cb inner))
                            (raw  (lower-expr-to-cfg cb inner))
                            (sreg (emit-coerce-val cb raw ity ty)))
                       (cb-emit cb `(cfg-op :memcpy ,vreg ,sreg 16))))
                    (t
                     (let ((sreg (lower-expr-to-cfg cb init)))
                       (cb-emit cb `(cfg-op :memcpy ,vreg ,sreg ,sz))))))))
             (init
              (let* ((ity (infer-expr-type cb init))
                     (raw (lower-expr-to-cfg cb init))
                     (val (emit-coerce-val cb raw ity ty)))
                (cb-emit cb `(cfg-op :mov ,vreg ,val))))
             (t
              (cb-emit cb `(cfg-op :mov ,vreg 0))))))
        (t-set
         (let* ((lhs (second stmt))
                (lty (infer-expr-type cb lhs))
                (rty (infer-expr-type cb (third stmt)))
                (raw (lower-expr-to-cfg cb (third stmt)))
                (val (emit-coerce-val cb raw rty lty)))
           (emit-store-lvalue cb lhs val)))
        (t-expr-stmt
         (lower-expr-to-cfg cb (second stmt)))
        (t-return
         (if (second stmt)
             (let* ((rty (infer-expr-type cb (second stmt)))
                    (raw (lower-expr-to-cfg cb (second stmt)))
                    (val-reg (emit-coerce-val cb raw rty (cfg-builder-ret-type cb))))
               (cb-finish-block cb `(cfg-ret ,val-reg)))
             (let ((z (cb-fresh-temp cb)))
               (cb-emit cb `(cfg-op :mov ,z 0))
               (cb-finish-block cb `(cfg-ret ,z)))))
        (t-break
         (let ((brk (first (cfg-builder-break-stack cb))))
           (unless brk (error "MiniCFG: 'break' outside of loop/switch in ~A" (cfg-builder-fn-name cb)))
           (cb-finish-block cb `(cfg-jmp ,brk))))
        (t-continue
         (let ((top (first (cfg-builder-loop-stack cb))))
           (unless top (error "MiniCFG: 'continue' outside of loop in ~A" (cfg-builder-fn-name cb)))
           (cb-finish-block cb `(cfg-jmp ,(car top)))))
        (t-if
         (let* ((cond-reg  (lower-cond-to-cfg cb (second stmt)))
                (then-body (third stmt))
                (else-body (fourth stmt))
                (then-lbl  (cb-fresh-label cb "then"))
                (else-lbl  (when else-body (cb-fresh-label cb "else")))
                (merge-lbl (cb-fresh-label cb "endif")))
           (cb-finish-block cb `(cfg-br ,cond-reg ,then-lbl ,(or else-lbl merge-lbl)))
           (cb-start-block cb then-lbl)
           (lower-stmts-to-cfg cb then-body)
           (when (cfg-builder-cur-label cb)
             (cb-finish-block cb `(cfg-jmp ,merge-lbl)))
           (when else-body
             (cb-start-block cb else-lbl)
             (lower-stmts-to-cfg cb else-body)
             (when (cfg-builder-cur-label cb)
               (cb-finish-block cb `(cfg-jmp ,merge-lbl))))
           (cb-start-block cb merge-lbl)))
        (t-while
         (let* ((hdr-lbl  (cb-fresh-label cb "loop"))
                (body-lbl (cb-fresh-label cb "body"))
                (exit-lbl (cb-fresh-label cb "done")))
           (when (eq (fourth stmt) :chord)
             (setf (gethash hdr-lbl *chord-hint-loops*) t))
           (cb-finish-block cb `(cfg-jmp ,hdr-lbl))
           (cb-start-block cb hdr-lbl)
           (let ((cond-reg (lower-cond-to-cfg cb (second stmt))))
             (cb-finish-block cb `(cfg-br ,cond-reg ,body-lbl ,exit-lbl)))
           (push (cons hdr-lbl exit-lbl) (cfg-builder-loop-stack cb))
           (push exit-lbl (cfg-builder-break-stack cb))
           (cb-start-block cb body-lbl)
           (lower-stmts-to-cfg cb (third stmt))
           (pop (cfg-builder-break-stack cb))
           (pop (cfg-builder-loop-stack cb))
           (when (cfg-builder-cur-label cb)
             (cb-finish-block cb `(cfg-jmp ,hdr-lbl)))
           (cb-start-block cb exit-lbl)))
        (t-for
         (let* ((init-stmts (second stmt))
                (cond-expr  (third stmt))
                (step-stmts (fourth stmt))
                (body-stmts (fifth stmt))
                (hdr-lbl    (cb-fresh-label cb "for_hdr"))
                (body-lbl   (cb-fresh-label cb "for_body"))
                (step-lbl   (cb-fresh-label cb "for_step"))
                (exit-lbl   (cb-fresh-label cb "for_done")))
           (when (eq (sixth stmt) :chord)
             (setf (gethash hdr-lbl *chord-hint-loops*) t))
           (lower-stmts-to-cfg cb init-stmts)
           (when (cfg-builder-cur-label cb)
             (cb-finish-block cb `(cfg-jmp ,hdr-lbl)))
           (cb-start-block cb hdr-lbl)
           (if cond-expr
               (let ((cond-reg (lower-cond-to-cfg cb cond-expr)))
                 (cb-finish-block cb `(cfg-br ,cond-reg ,body-lbl ,exit-lbl)))
               (cb-finish-block cb `(cfg-jmp ,body-lbl)))
           (push (cons step-lbl exit-lbl) (cfg-builder-loop-stack cb))
           (push exit-lbl (cfg-builder-break-stack cb))
           (cb-start-block cb body-lbl)
           (lower-stmts-to-cfg cb body-stmts)
           (pop (cfg-builder-break-stack cb))
           (pop (cfg-builder-loop-stack cb))
           (when (cfg-builder-cur-label cb)
             (cb-finish-block cb `(cfg-jmp ,step-lbl)))
           (cb-start-block cb step-lbl)
           (lower-stmts-to-cfg cb step-stmts)
           (when (cfg-builder-cur-label cb)
             (cb-finish-block cb `(cfg-jmp ,hdr-lbl)))
           (cb-start-block cb exit-lbl)))
        (t-do-while
         (let* ((body-stmts (second stmt))
                (cond-expr  (third stmt))
                (body-lbl   (cb-fresh-label cb "do_body"))
                (cond-lbl   (cb-fresh-label cb "do_cond"))
                (exit-lbl   (cb-fresh-label cb "do_done")))
           (cb-finish-block cb `(cfg-jmp ,body-lbl))
           (push (cons cond-lbl exit-lbl) (cfg-builder-loop-stack cb))
           (push exit-lbl (cfg-builder-break-stack cb))
           (cb-start-block cb body-lbl)
           (lower-stmts-to-cfg cb body-stmts)
           (pop (cfg-builder-break-stack cb))
           (pop (cfg-builder-loop-stack cb))
           (when (cfg-builder-cur-label cb)
             (cb-finish-block cb `(cfg-jmp ,cond-lbl)))
           (cb-start-block cb cond-lbl)
           (let ((cond-reg (lower-cond-to-cfg cb cond-expr)))
             (cb-finish-block cb `(cfg-br ,cond-reg ,body-lbl ,exit-lbl)))
           (cb-start-block cb exit-lbl)))
        (t-switch
         (let* ((sw-expr  (second stmt))
                (sw-ty    (infer-expr-type cb sw-expr))
                (val-reg  (lower-expr-to-cfg cb sw-expr))
                (body     (third stmt))
                (exit-lbl (cb-fresh-label cb "sw_done")))
           (multiple-value-bind (case-list case-ht raw-def-lbl)
               (collect-switch-cases cb body)
             (let* ((def-lbl (or raw-def-lbl exit-lbl))
                    (sw-w    (if (or (type-64-p sw-ty)
                                     (some (lambda (p)
                                             (and (integerp (car p))
                                                  (or (> (car p) #x7FFFFFFF)
                                                      (< (car p) (- #x80000000)))))
                                           case-list))
                                 8 4))
                    (sw-sgn  (if (type-signed-p sw-ty) 1 0)))
               (emit-switch-dispatch cb val-reg sw-w sw-sgn case-list def-lbl)
               (push (cons case-ht raw-def-lbl) (cfg-builder-switch-stack cb))
               (push exit-lbl (cfg-builder-break-stack cb))
               (lower-stmts-to-cfg cb body)
               (pop (cfg-builder-break-stack cb))
               (pop (cfg-builder-switch-stack cb))
               (when (cfg-builder-cur-label cb)
                 (cb-finish-block cb `(cfg-jmp ,exit-lbl)))
               (cb-start-block cb exit-lbl))))))))))

(defun lower-fn-to-cfg (tfn me)
  (let* ((name     (second tfn))
         (params   (third tfn))
         (ret-ty   (fourth tfn))
         (body     (fifth tfn))
         (static-p (sixth tfn))
         (st       (mod-env-structs me))
         (sret-p   (and (type-aggregate-p ret-ty)
                        (equal (classify-sysv-aggregate ret-ty st) '(:memory))))
         (n-gp     (if sret-p 1 0))
         (n-fp     0)
         (n-stk    0))
    (dolist (p params)
      (let ((pty (second p)))
        (cond
          ((or (type-aggregate-p pty) (type-f80-p pty))
           (let* ((sz (max 1 (type-size pty st)))
                  (pal (type-align pty st))
                  (classes (if (type-f80-p pty) '(:memory) (classify-sysv-aggregate pty st)))
                  (need-gp (count :integer classes))
                  (need-fp (count :sse classes)))
             (if (or (equal classes '(:memory))
                     (> (+ n-gp need-gp) 6)
                     (> (+ n-fp need-fp) 8))
                 (progn
                   (when (and (>= pal 16) (oddp n-stk)) (incf n-stk))
                   (incf n-stk (ceiling sz 8)))
                 (progn (incf n-gp need-gp) (incf n-fp need-fp)))))
          ((type-float-p pty)
           (if (< n-fp 8) (incf n-fp) (incf n-stk)))
          (t
           (if (< n-gp 6) (incf n-gp) (incf n-stk))))))
    (let ((cb (make-cfg-builder :fn-name name :env me :ret-type ret-ty
                                :num-params (length params)
                                :n-gp-params n-gp :n-fp-params n-fp :n-stack-params n-stk)))
      (dolist (p params)
        (let ((pname (first p))
              (pty   (second p)))
          (setf (gethash pname (cfg-builder-local-types cb)) pty)
          (pushnew (var-to-reg pname) (cfg-builder-locals cb) :test #'string=)
          (when (or (type-aggregate-p pty) (type-f80-p pty))
            (push (cons (var-to-reg pname) (max 1 (type-size pty st)))
                  (cfg-builder-regions cb)))))
    (cb-start-block cb "entry")
    (lower-stmts-to-cfg cb body)
    (when (cfg-builder-cur-label cb)
      (let ((z (cb-fresh-temp cb)))
        (cb-emit cb `(cfg-op :mov ,z 0))
        (cb-finish-block cb `(cfg-ret ,z))))
    ;; Ensure every non-parameter local aggregate/array region has its :lea-local initialized
    ;; at function entry so `goto` / `switch` jumping over a declaration never leaves its slot uninitialized.
    (let* ((param-vregs (mapcar (lambda (p) (var-to-reg (first p))) params))
           (all-regions (nreverse (cfg-builder-regions cb)))
           (blocks      (nreverse (cfg-builder-blocks cb)))
           (init-leas   (loop for reg in all-regions
                              for rname = (car reg)
                              unless (member rname param-vregs :test #'string=)
                                collect `(cfg-op :lea-local ,rname ,rname))))
      (when (and init-leas blocks)
        (let ((entry (first blocks)))
          (setf (first blocks)
                `(cfg-block ,(second entry)
                            ,(append init-leas (third entry))
                            ,(fourth entry)))))
      `(cfg-fn ,name ,(mapcar #'first params)
               ,(nreverse (cfg-builder-locals cb))
               ,all-regions
               ,blocks
               ,static-p)))))

;;; ===========================================================================
;;; 6. P-IR Rendering & PIE-Safe SysV AMD64 x86-64 Codegen
;;; ===========================================================================

(defstruct mini-payload
  sched-ast
  mod-env
  pir-text
  asm-text
  d12-seals
  stanza-count
  real-ops
  dag-reordered
  pad-ops)

(defun format-pir-op (op)
  "Render a SCHED-OP or SCHED-TERM as a valid Stage 1 P-IR instruction string."
  (ecase (car op)
    (sched-op
     (let ((kind (second op))
           (dst  (third op))
           (args (cdddr op)))
       (case kind
         (:pad-alu       "xor %pad, %pad, %pad")
         (:pad-mem-mid   "mul %pad, %pad, %pad")
         (:pad-mem-rhyme (format nil "mul %pad, %pad, ~A" (second args)))
         (:mov           (format nil "mov ~A, ~A" dst (first args)))
         (:select        (format nil "cmov ~A, ~A, ~A, ~A" dst (first args) (second args) (third args)))
         (:cast          (format nil "mov ~A, ~A, ~D, ~D" dst (first args) (or (second args) 8) (or (third args) 1)))
         (:fcvt          (format nil "mov ~A, ~A, ~A" dst (first args)
                                 (string-downcase (symbol-name (second args)))))
         (:add-off       (format nil "add ~A, ~A, ~D" dst (first args) (second args)))
         (:lea-local     (format nil "mov ~A, ~A" dst (first args)))
         (:lea-global    (format nil "mov ~A, %g_~A" dst (first args)))
         (:lea-fn        (format nil "mov ~A, %fn_~A" dst (first args)))
         (:lea-str       (format nil "mov ~A, %str_~A" dst (string-trim '(#\.) (princ-to-string (first args)))))
         ((:neg :fneg :bitnot :bswap64) (format nil "xor ~A, ~A, %zero" dst (first args)))
         ((:cmp :fcmp)   (format nil "cmp ~A, ~A~A, ~A, ~A" dst
                                 (string-downcase (symbol-name (first args)))
                                 (if (and (eq kind :cmp) (eql (fifth args) 0)) "u" "")
                                 (second args) (third args)))
         (:test          (format nil "test ~A, ~A, ~A, ~A" dst
                                 (string-downcase (symbol-name (first args)))
                                 (second args) (third args)))
         (:load-idx      (format nil "load ~A, [~A], ~A, ~D" dst (first args) (second args) (or (third args) 8)))
         (:vload-idx-f64 (format nil "vload ~A, [~A], ~A" dst (first args) (second args)))
         (:load-off      (format nil "load ~A, [~A], ~D, ~D" dst (first args) (second args) (or (third args) 8)))
         (:load-global   (format nil "load ~A, [%g_~A]" dst (first args)))
         (:load-f80      (format nil "load ~A, [~A]" dst (first args)))
         (:store-idx     (format nil "store ~A, [~A], ~A, ~D" dst (first args) (second args) (or (third args) 8)))
         (:vstore-idx-f64 (format nil "vstore ~A, [~A], ~A" dst (first args) (second args)))
         (:vbroadcast-f64 (format nil "vmov ~A, ~A" dst (first args)))
         (:store-off     (format nil "store ~A, [~A], ~D, ~D" dst (first args) (second args) (or (third args) 8)))
         (:store-global  (format nil "store ~A, [%g_~A]" dst (first args)))
         (:store-f80     (format nil "store ~A, [~A]" dst (first args)))
         (:memcpy        (format nil "store ~A, [~A]" dst (first args)))
         (:memzero       (format nil "store ~A, [~A]" dst dst))
         (:call          (let ((cargs (mapcar (lambda (a) (if (consp a) (first a) a)) (fourth args))))
                           (if cargs
                               (format nil "call ~A, ~A~{, ~A~}" dst (first args) cargs)
                               (format nil "call ~A, ~A" dst (first args)))))
         (:call-indirect (let ((cargs (mapcar (lambda (a) (if (consp a) (first a) a)) (second args))))
                           (if cargs
                               (format nil "call ~A, ~A~{, ~A~}" dst (first args) cargs)
                               (format nil "call ~A, ~A" dst (first args)))))
         (:va-start      (format nil "store ~A, [~A]" dst (first args)))
         (:va-arg        (format nil "load ~A, [~A]" dst (first args)))
         (:va-arg-agg    (format nil "load ~A, [~A]" dst (first args)))
         (:alloca        (format nil "alloca ~A, ~A" dst (first args)))
         (otherwise      (format nil "~A ~A, ~A, ~A"
                                 (op-pir-mnemonic kind) dst (first args) (second args))))))
    (sched-term
     (let ((tkind (second op))
           (rword (third op))
           (targs (cdddr op)))
       (ecase tkind
         (cfg-br  (format nil "br ~A, label %~A" (first targs) rword))
         (cfg-jmp (format nil "jmp label %~A" rword))
         (cfg-ret (format nil "ret %~A" rword)))))))

(defun render-sched-to-pir (sched-ast)
  (with-output-to-string (out)
    (dolist (sfn (second sched-ast))
      (dolist (stz (sixth sfn))
        (format out "; Stanza ~A:~%" (second stz))
        (dolist (ln (third stz))
          (let ((ops (cddr ln)))
            (format out "  ~{~A~^ | ~}~%" (mapcar #'format-pir-op ops))))
        (terpri out)))))

(defparameter *sysv-arg-regs* '("%rdi" "%rsi" "%rdx" "%rcx" "%r8" "%r9"))
(defparameter *sysv-xmm-regs* '("%xmm0" "%xmm1" "%xmm2" "%xmm3" "%xmm4" "%xmm5" "%xmm6" "%xmm7"))

(defun cmp-setcc (pred &optional (signed-p t))
  (ecase pred
    (:eq "sete")
    (:ne "setne")
    (:lt (if signed-p "setl" "setb"))
    (:le (if signed-p "setle" "setbe"))
    (:gt (if signed-p "setg" "seta"))
    (:ge (if signed-p "setge" "setae"))))

(defun cmp-jcc (pred &optional (signed-p t))
  (ecase pred
    (:eq "je")
    (:ne "jne")
    (:lt (if signed-p "jl" "jb"))
    (:le (if signed-p "jle" "jbe"))
    (:gt (if signed-p "jg" "ja"))
    (:ge (if signed-p "jge" "jae"))))

(defun pad-op-p (op)
  (and (eq (car op) 'sched-op)
       (member (second op) '(:pad-alu :pad-mem-mid :pad-mem-rhyme) :test #'eq)))

(defun count-fn-reg-reads (stanzas)
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (stz stanzas counts)
      (dolist (ln (third stz))
        (dolist (op (cddr ln))
          (cond
            ((eq (car op) 'sched-op)
             (let ((kind (second op))
                   (dst  (third op))
                   (args (cdddr op)))
               (dolist (r (collect-regs-in-list args))
                 (incf (gethash r counts 0)))
               (when (member kind '(:store-idx :store-off :store-global :memcpy :memzero) :test #'eq)
                 (when (reg-operand-p dst)
                   (incf (gethash dst counts 0))))))
            ((eq (car op) 'sched-term)
             (dolist (r (collect-regs-in-list (cdddr op)))
               (incf (gethash r counts 0))))))))))

(defun asm-label (fn-name block-label)
  (format nil ".L_~A_~A" fn-name block-label))

(defun emit-escaped-asciz (out str)
  (write-char #\" out)
  (loop for ch across str
        for code = (char-code ch)
        do (cond
             ((char= ch #\\) (write-string "\\\\" out))
             ((char= ch #\") (write-string "\\\"" out))
             ((char= ch #\Newline) (write-string "\\n" out))
             ((char= ch #\Tab) (write-string "\\t" out))
             ((char= ch #\Return) (write-string "\\r" out))
             ((or (< code 32) (> code 126))
              (format out "\\~3,'0O" code))
             (t (write-char ch out))))
  (write-char #\" out))

(defun emit-global-data-item (out ty init me)
  "Recursively emit .data directives for scalar, pointer, string, array, struct, or union initializers."
  (let* ((st (mod-env-structs me))
         (sz (type-size ty st)))
    (cond
      ((or (null init) (eq init :zero))
       (when (> sz 0) (format out "    .zero ~D~%" sz)))
      ;; Char array initialized by string literal: char s[8] = "DOOM";
      ((and (type-array-p ty)
            (member (car (second ty)) '(:i8 :u8))
            (consp init) (eq (car init) :str))
       (let* ((text (second init))
              (len  (length text))
              (cap  (third ty)))
         (loop for i from 0 below (min len cap)
               do (format out "    .byte ~D~%" (char-code (char text i))))
         (when (< len cap)
           (format out "    .zero ~D~%" (- cap len)))))
      ;; Array initialized by list
      ((and (type-array-p ty) (consp init) (eq (car init) :init-list))
       (let* ((ety   (second ty))
              (count (third ty))
              (esz   (type-size ety st))
              (elems (second init))
              (emitted 0))
         (dolist (el elems)
           (when (< emitted count)
             (emit-global-data-item out ety el me)
             (incf emitted)))
         (when (< emitted count)
           (format out "    .zero ~D~%" (* (- count emitted) esz)))))
      ;; Struct initialized by list (supports mixed bitfields + pointers/strings/nested aggregates)
      ((and (type-struct-p ty) (consp init) (eq (car init) :init-list))
       (let* ((lay    (gethash (second ty) st))
              (fields (struct-layout-fields lay))
              (elems  (second init))
              (pairs  (loop for f in fields
                            collect (cons f (if elems (pop elems) nil))))
              (cur-off 0))
         (loop while pairs
               do (let* ((p0   (car pairs))
                         (f0   (car p0))
                         (foff (third f0))
                         (fsz  (fourth f0))
                         (bw0  (sixth f0)))
                    (if bw0
                        ;; Collect contiguous bitfield entries overlapping this bitfield region
                        (let ((bf-start foff)
                              (bf-end   (+ foff fsz))
                              (bf-group (list p0)))
                          (setf pairs (cdr pairs))
                          (loop while (and pairs (sixth (caar pairs)))
                                do (let* ((pf   (caar pairs))
                                          (pfo  (third pf))
                                          (pfsz (fourth pf)))
                                     (if (<= pfo bf-end)
                                         (progn
                                           (setf bf-end (max bf-end (+ pfo pfsz)))
                                           (push (pop pairs) bf-group))
                                         (return))))
                          (when (> bf-start cur-off)
                            (format out "    .zero ~D~%" (- bf-start cur-off))
                            (setf cur-off bf-start))
                          (let* ((span (- bf-end bf-start))
                                 (buf  (make-array span :element-type '(unsigned-byte 8) :initial-element 0)))
                            (dolist (bp (nreverse bf-group))
                              (let* ((bf   (car bp))
                                     (bel  (cdr bp))
                                     (bo   (- (third bf) bf-start))
                                     (bsz  (fourth bf))
                                     (bit0 (fifth bf))
                                     (bw   (sixth bf)))
                                (when (and bel (not (eq bel :zero)) (realp bel))
                                  (let* ((iv  (logand (truncate bel) (1- (ash 1 bw))))
                                         (cur 0))
                                    (dotimes (b bsz)
                                      (when (< (+ bo b) span)
                                        (setf cur (logior cur (ash (aref buf (+ bo b)) (* 8 b))))))
                                    (setf cur (logior cur (ash iv bit0)))
                                    (dotimes (b bsz)
                                      (when (< (+ bo b) span)
                                        (setf (aref buf (+ bo b)) (logand (ash cur (* -8 b)) #xFF))))))))
                            (dotimes (i span)
                              (format out "    .byte ~D~%" (aref buf i)))
                            (setf cur-off bf-end)))
                        (progn
                          (setf pairs (cdr pairs))
                          (when (> foff cur-off)
                            (format out "    .zero ~D~%" (- foff cur-off))
                            (setf cur-off foff))
                          (emit-global-data-item out (second f0) (cdr p0) me)
                          (incf cur-off fsz)))))
         (when (> sz cur-off)
           (format out "    .zero ~D~%" (- sz cur-off)))))
      ;; Union initialized by designated field
      ((and (type-union-p ty) (consp init) (eq (car init) :union-init))
       (let* ((lay   (gethash (second ty) st))
              (fname (second init))
              (val   (third init))
              (f     (or (find-struct-field (second ty) fname st)
                         (first (struct-layout-fields lay)))))
         (if f
             (progn
               (emit-global-data-item out (second f) val me)
               (when (> sz (fourth f))
                 (format out "    .zero ~D~%" (- sz (fourth f)))))
             (format out "    .zero ~D~%" sz))))
      ;; Union initialized by list (initializes first field, zero-pads remainder)
      ((and (type-union-p ty) (consp init) (eq (car init) :init-list))
       (let* ((lay    (gethash (second ty) st))
              (f0     (first (struct-layout-fields lay)))
              (el0    (first (second init))))
         (if f0
             (progn
               (emit-global-data-item out (second f0) el0 me)
               (when (> sz (fourth f0))
                 (format out "    .zero ~D~%" (- sz (fourth f0)))))
             (format out "    .zero ~D~%" sz))))
      ;; Unwrap single-element init list for scalar
      ((and (consp init) (eq (car init) :init-list))
       (emit-global-data-item out ty (first (second init)) me))
      ;; String literal pointer
      ((and (consp init) (eq (car init) :str))
       (let ((lbl (me-intern-string me (second init))))
         (format out "    .quad ~A~%" lbl)))
      ;; Symbol reference (function pointer or global address)
      ((and (consp init) (eq (car init) :sym))
       (format out "    .quad ~A~%" (second init)))
      ;; Symbol + constant byte offset
      ((and (consp init) (eq (car init) :sym-off))
       (format out "    .quad ~A+~D~%" (second init) (third init)))
      ;; _Bool scalar normalization (C99 §6.3.1.2)
      ((type-bool-p ty)
       (let ((bval (cond
                     ((realp init) (if (zerop init) 0 1))
                     ((and (consp init) (member (car init) '(:str :sym :sym-off))) 1)
                     (t 0))))
         (format out "    .byte ~D~%" bval)))
      ;; Floating-point scalar (:f32 / :f64 / :f80)
      ((and (type-f32-p ty) (realp init))
       (format out "    .long 0x~8,'0X~%" (float-to-ieee32-bits init)))
      ((and (type-f64-p ty) (realp init))
       (format out "    .quad 0x~16,'0X~%" (float-to-ieee64-bits init)))
      ((and (type-f80-p ty) (realp init))
       (multiple-value-bind (sig80 sign-exp) (float-to-x87-80-bits init)
         (format out "    .quad 0x~16,'0X~%    .word 0x~4,'0X~%    .zero 6~%" sig80 sign-exp)))
      ;; Integer scalar (including truncated float if cast/assigned)
      ((realp init)
       (let ((iv (truncate init)))
         (ecase sz
           (1 (format out "    .byte ~D~%" (logand iv #xFF)))
           (2 (format out "    .word ~D~%" (logand iv #xFFFF)))
           (4 (format out "    .long ~D~%" (logand iv #xFFFFFFFF)))
           (8 (format out "    .quad ~D~%" iv)))))
      (t
       (when (> sz 0) (format out "    .zero ~D~%" sz))))))

(defparameter *callee-saved-gprs*
  '(("%rbx" . "%ebx") ("%r12" . "%r12d") ("%r13" . "%r13d") ("%r14" . "%r14d") ("%r15" . "%r15d"))
  "SysV AMD64 callee-saved GPRs available for function-local register allocation.")

(defparameter *alloc-xmm-regs*
  '("%xmm8" "%xmm9" "%xmm10" "%xmm11" "%xmm12" "%xmm13" "%xmm14" "%xmm15")
  "XMM registers reserved for scalar float/double local & temp allocation (saved around calls).")

(defun allocate-xmm-regs (stanzas params fn-param-tys fn-ret-ty reg-offs gpr-alloc)
  "Allocate up to 8 hottest eligible pure-scalar-FP virtual registers to %xmm8..%xmm15.
Returns (values xmm-map used-xmms) where xmm-map maps vreg -> (xmm-reg . width-bytes)
and used-xmms is a list of (vreg xmm-reg width-bytes)."
  (let ((disqual   (make-hash-table :test #'equal))
        (fp-widths (make-hash-table :test #'equal))
        (mem-widths (make-hash-table :test #'equal))
        (counts    (make-hash-table :test #'equal)))
    (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k disqual) t)) reg-offs)
    (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k disqual) t)) gpr-alloc)
    (labels ((disq (x) (when (reg-operand-p x) (setf (gethash x disqual) t)))
             (bump (x &optional (w 1))
               (when (reg-operand-p x) (incf (gethash x counts 0) w)))
             (mark-fp (x w)
               (when (reg-operand-p x)
                 (let ((prev (gethash x fp-widths)))
                   (cond
                     ((null prev) (setf (gethash x fp-widths) w))
                     ((not (eql prev w)) (setf (gethash x fp-widths) :conflict))))))
             (mark-mem (x w)
               (when (reg-operand-p x)
                 (if (member w '(4 8))
                     (let ((prev (gethash x mem-widths)))
                       (cond
                         ((null prev) (setf (gethash x mem-widths) w))
                         ((not (eql prev w)) (setf (gethash x mem-widths) :conflict))))
                     (disq x)))))
      ;; Classify parameters
      (loop for p in params
            for idx from 0
            for pty = (when (and fn-param-tys (< idx (length fn-param-tys))) (nth idx fn-param-tys))
            for vr = (var-to-reg p)
            do (cond
                 ((type-f32-p pty) (mark-fp vr 4) (bump vr))
                 ((type-f64-p pty) (mark-fp vr 8) (bump vr))
                 (t (disq vr))))
      (dolist (stz stanzas)
        (dolist (ln (third stz))
          (dolist (op (cddr ln))
            (case (car op)
              (sched-op
               (let ((kind (second op))
                     (dst  (third op))
                     (args (cdddr op)))
                 (case kind
                   ((:pad-alu :pad-mem-mid :pad-mem-rhyme) nil)
                   (:mov
                    (bump dst)
                    (bump (first args)))
                   ((:fadd :fsub :fmul :fdiv)
                    (let ((w (or (third args) 8)))
                      (mark-fp dst w) (bump dst 2)
                      (mark-fp (first args) w) (bump (first args) 2)
                      (mark-fp (second args) w) (bump (second args) 2)))
                   (:vbroadcast-f64
                    (mark-fp dst 16) (bump dst 4)
                    (mark-fp (first args) 8) (bump (first args) 2))
                   ((:vadd-f64 :vsub-f64 :vmul-f64)
                    (mark-fp dst 16) (bump dst 4)
                    (mark-fp (first args) 16) (bump (first args) 4)
                    (mark-fp (second args) 16) (bump (second args) 4))
                   ((:vload-idx-f64 :vstore-idx-f64)
                    (mark-fp dst 16) (bump dst 4)
                    (disq (first args)) (disq (second args)))
                   (:fneg
                    (let ((w (or (second args) 8)))
                      (mark-fp dst w) (bump dst 2)
                      (mark-fp (first args) w) (bump (first args) 2)))
                   (:fcmp
                    (let ((w (or (fourth args) 8)))
                      (disq dst)
                      (mark-fp (second args) w) (bump (second args) 2)
                      (mark-fp (third args) w) (bump (third args) 2)))
                   (:fcvt
                    (let ((src (first args)) (ckind (second args)))
                      (case ckind
                        (:f32-to-f64 (mark-fp src 4) (mark-fp dst 8) (bump src) (bump dst))
                        (:f64-to-f32 (mark-fp src 8) (mark-fp dst 4) (bump src) (bump dst))
                        ((:i32-to-f32 :u32-to-f32 :i64-to-f32 :u64-to-f32)
                         (disq src) (mark-fp dst 4) (bump dst))
                        ((:i32-to-f64 :u32-to-f64 :i64-to-f64 :u64-to-f64)
                         (disq src) (mark-fp dst 8) (bump dst))
                        ((:f32-to-i32 :f32-to-u32 :f32-to-i64 :f32-to-u64)
                         (mark-fp src 4) (disq dst) (bump src))
                        ((:f64-to-i32 :f64-to-u32 :f64-to-i64 :f64-to-u64)
                         (mark-fp src 8) (disq dst) (bump src))
                        (otherwise (disq src) (disq dst)))))
                   (:load-idx
                    (mark-mem dst (third args)) (bump dst)
                    (disq (first args)) (disq (second args)))
                   (:store-idx
                    (mark-mem dst (third args)) (bump dst)
                    (disq (first args)) (disq (second args)))
                   (:load-off
                    (mark-mem dst (third args)) (bump dst)
                    (disq (first args)))
                   (:store-off
                    (mark-mem dst (third args)) (bump dst)
                    (disq (first args)))
                   (:load-global
                    (mark-mem dst (second args)) (bump dst))
                   (:store-global
                    (mark-mem dst (second args)) (bump dst))
                   (:va-arg
                    (disq (first args))
                    (if (eql (second args) 1)
                        (progn (mark-fp dst 8) (bump dst))
                        (disq dst)))
                   (:call
                    (let ((arg-specs (fourth args))
                          (ret-cls   (or (fifth args) :gp)))
                      (cond
                        ((eq ret-cls :f32) (mark-fp dst 4) (bump dst))
                        ((eq ret-cls :f64) (mark-fp dst 8) (bump dst))
                        (t (disq dst)))
                      (dolist (aspec arg-specs)
                        (let ((ar   (if (consp aspec) (first aspec) aspec))
                              (acls (if (consp aspec) (second aspec) :gp)))
                          (cond
                            ((eq acls :f32) (mark-fp ar 4) (bump ar))
                            ((eq acls :f64) (mark-fp ar 8) (bump ar))
                            (t (disq ar)))))))
                   (:call-indirect
                    (let ((fptr (first args))
                          (arg-specs (second args))
                          (ret-cls   (or (third args) :gp)))
                      (disq fptr)
                      (cond
                        ((eq ret-cls :f32) (mark-fp dst 4) (bump dst))
                        ((eq ret-cls :f64) (mark-fp dst 8) (bump dst))
                        (t (disq dst)))
                      (dolist (aspec arg-specs)
                        (let ((ar   (if (consp aspec) (first aspec) aspec))
                              (acls (if (consp aspec) (second aspec) :gp)))
                          (cond
                            ((eq acls :f32) (mark-fp ar 4) (bump ar))
                            ((eq acls :f64) (mark-fp ar 8) (bump ar))
                            (t (disq ar)))))))
                   (otherwise
                    (disq dst)
                    (dolist (r (collect-regs-in-list args)) (disq r))))))
              (sched-term
               (let ((tkind (second op))
                     (targs (cdddr op)))
                 (case tkind
                   (cfg-br (disq (first targs)))
                   (cfg-ret
                    (cond
                      ((type-f32-p fn-ret-ty) (mark-fp (first targs) 4) (bump (first targs)))
                      ((type-f64-p fn-ret-ty) (mark-fp (first targs) 8) (bump (first targs)))
                      (t (disq (first targs))))))))))))
      (let ((cands '()))
        (maphash (lambda (v cnt)
                   (let ((fw (gethash v fp-widths))
                         (mw (gethash v mem-widths)))
                     (when (and (>= cnt 2)
                                (not (gethash v disqual))
                                (member fw '(4 8 16))
                                (or (null mw) (eql mw fw)))
                       (push (cons v cnt) cands))))
                 counts)
        (setf cands (sort cands #'> :key #'cdr))
        (let ((xmm-map (make-hash-table :test #'equal))
              (used '()))
          (loop for c in cands
                for xreg in *alloc-xmm-regs*
                do (let* ((v (car c))
                          (fw (gethash v fp-widths)))
                     (setf (gethash v xmm-map) (cons xreg fw))
                     (push (list v xreg fw) used)))
          (values xmm-map (nreverse used)))))))

(defun allocate-callee-saved-gprs (stanzas params fn-param-tys fn-ret-ty reg-offs)
  "Allocate up to 5 hottest eligible virtual registers to callee-saved GPRs.
Returns (values reg-map used-list) where reg-map maps vreg -> (reg64 . reg32) and
used-list is a list of (vreg reg64 reg32)."
  (let ((disqual (make-hash-table :test #'equal))
        (counts  (make-hash-table :test #'equal)))
    (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k disqual) t)) reg-offs)
    ;; Disqualify float parameters
    (loop for p in params
          for idx from 0
          for pty = (when (and fn-param-tys (< idx (length fn-param-tys))) (nth idx fn-param-tys))
          when (or (type-f32-p pty) (type-f64-p pty))
          do (setf (gethash (var-to-reg p) disqual) t))
    (flet ((disq (x) (when (reg-operand-p x) (setf (gethash x disqual) t)))
           (bump (x &optional (w 1))
             (when (reg-operand-p x)
               (incf (gethash x counts 0) w))))
      (dolist (stz stanzas)
        (dolist (ln (third stz))
          (dolist (op (cddr ln))
            (case (car op)
              (sched-op
               (let ((kind (second op))
                     (dst  (third op))
                     (args (cdddr op)))
                 (case kind
                   ((:pad-alu :pad-mem-mid :pad-mem-rhyme) nil)
                   (:lea-local
                    (disq (first args))
                    (bump dst))
                   ((:fadd :fsub :fmul :fdiv :fneg :fcmp :fcvt
                     :vbroadcast-f64 :vadd-f64 :vsub-f64 :vmul-f64)
                    (disq dst)
                    (dolist (r (collect-regs-in-list args)) (disq r)))
                   ((:vload-idx-f64 :vstore-idx-f64)
                    (disq dst)
                    (bump (first args)) (bump (second args)))
                   (:va-arg
                    (when (eql (second args) 1) (disq dst))
                    (bump dst)
                    (bump (first args)))
                   (:call
                    (let ((arg-specs (fourth args))
                          (ret-cls   (or (fifth args) :gp)))
                      (when (member ret-cls '(:f32 :f64) :test #'eq) (disq dst))
                      (dolist (aspec arg-specs)
                        (when (and (consp aspec) (member (second aspec) '(:f32 :f64) :test #'eq))
                          (disq (first aspec))))
                      (bump dst)
                      (dolist (r (collect-regs-in-list arg-specs)) (bump r))))
                   (:call-indirect
                    (let ((fptr (first args))
                          (arg-specs (second args))
                          (ret-cls   (or (third args) :gp)))
                      (when (member ret-cls '(:f32 :f64) :test #'eq) (disq dst))
                      (dolist (aspec arg-specs)
                        (when (and (consp aspec) (member (second aspec) '(:f32 :f64) :test #'eq))
                          (disq (first aspec))))
                      (bump dst)
                      (bump fptr)
                      (dolist (r (collect-regs-in-list arg-specs)) (bump r))))
                   (otherwise
                    (bump dst)
                    (dolist (r (collect-regs-in-list args)) (bump r))))))
              (sched-term
               (let ((tkind (second op))
                     (targs (cdddr op)))
                 (case tkind
                   (cfg-br  (bump (first targs)))
                   (cfg-ret
                    (if (or (type-f32-p fn-ret-ty) (type-f64-p fn-ret-ty))
                        (disq (first targs))
                        (bump (first targs))))))))))))
    ;; Sort eligible vregs by use+def frequency (preferring hot vars with >= 2 refs)
    (let ((cands '()))
      (maphash (lambda (v cnt)
                 (when (and (>= cnt 2) (not (gethash v disqual)))
                   (push (cons v cnt) cands)))
               counts)
      (setf cands (sort cands #'> :key #'cdr))
      (let ((reg-map (make-hash-table :test #'equal))
            (used '()))
        (loop for c in cands
              for gpr in *callee-saved-gprs*
              do (let ((v (car c)))
                   (setf (gethash v reg-map) gpr)
                   (push (list v (car gpr) (cdr gpr)) used)))
        (values reg-map (nreverse used) (nthcdr (length *callee-saved-gprs*) cands))))))

(defun allocate-scratch-gprs (stanzas params rest-cands reg-alloc fn-sret-p fn-agg-ret-p)
  "Allocate remaining hottest non-parameter eligible GPRs to caller-saved scratch GPRs
(%r8, %r9, %rsi, %rdi, and %r10 when safe). Returns list of (vreg reg64 reg32) allocated."
  (let ((has-va-agg  nil)
        (has-memops  nil)
        (has-r10-use (or fn-agg-ret-p nil))
        (param-regs  (mapcar #'var-to-reg params)))
    (dolist (stz stanzas)
      (dolist (ln (third stz))
        (dolist (op (cddr ln))
          (when (eq (car op) 'sched-op)
            (let ((k (second op))
                  (args (cdddr op)))
              (case k
                (:va-arg-agg (setf has-va-agg t has-memops t has-r10-use t))
                ((:memcpy :memzero) (setf has-memops t))
                ((:load-global :store-global :call-indirect) (setf has-r10-use t))
                (:call
                 (let ((ret-cls (or (fifth args) :gp)))
                   (when (and (consp ret-cls) (eq (car ret-cls) :agg-ret))
                     (setf has-r10-use t))))))))))
    (let ((pool (append '(("%r9" . "%r9d"))
                        (unless has-va-agg '(("%r8" . "%r8d")))
                        (unless (or has-memops fn-sret-p) '(("%rsi" . "%esi") ("%rdi" . "%edi")))
                        (unless has-r10-use '(("%r10" . "%r10d")))))
          (used '()))
      (dolist (c rest-cands)
        (when (null pool) (return))
        (let ((v (car c)))
          (unless (or (gethash v reg-alloc)
                      (member v param-regs :test #'string=))
            (let ((gpr (pop pool)))
              (setf (gethash v reg-alloc) gpr)
              (push (list v (car gpr) (cdr gpr)) used)))))
      (nreverse used))))

(defun compute-fn-liveness (stanzas fn-name)
  "Backward dataflow liveness, loop-depth weights, interference graph, move/2-op affinities,
and per-call live-out sets over scheduled STANZAS.
Returns (values weights interf live-across-call call-live-out affinities)."
  (let* ((units '())
         (lbl-to-idx (make-hash-table :test #'equal))
         (cur-ops '())
         (cur-lbl nil))
    (flet ((flush-unit ()
             (when (or cur-lbl cur-ops)
               (let ((idx (length units)))
                 (when cur-lbl (setf (gethash cur-lbl lbl-to-idx) idx))
                 (push (cons cur-lbl (nreverse cur-ops)) units)
                 (setf cur-lbl nil cur-ops '())))))
      (dolist (stz stanzas)
        (let ((sname (second stz))
              (lines (third stz))
              (line-labels (fourth stz)))
          (unless line-labels
            (flush-unit)
            (setf cur-lbl sname))
          (loop for ln in lines
                for l-idx from 0
                do (let ((blbl (cdr (assoc l-idx line-labels))))
                     (when blbl
                       (flush-unit)
                       (setf cur-lbl (format nil "~A_~A" fn-name blbl))))
                   (dolist (op (cddr ln))
                     (unless (pad-op-p op)
                       (push op cur-ops))))))
      (flush-unit))
    (let* ((uvec (coerce (nreverse units) 'vector))
           (n    (length uvec))
           (succs (make-array n :initial-element nil))
           (depth (make-array n :initial-element 0))
           (live-in  (make-array n :initial-element nil))
           (live-out (make-array n :initial-element nil)))
      ;; Build CFG edges & conservative loop depth
      (dotimes (u n)
        (let* ((ops (cdr (aref uvec u)))
               (last-op (car (last ops)))
               (edges
                 (if (and last-op (eq (car last-op) 'sched-term))
                     (let ((tk (second last-op))
                           (ta (cdddr last-op)))
                       (case tk
                         (cfg-jmp
                          (let ((ti (gethash (format nil "~A_~A" fn-name (first ta)) lbl-to-idx)))
                            (when ti (list ti))))
                         (cfg-br
                          (let ((t1 (gethash (format nil "~A_~A" fn-name (second ta)) lbl-to-idx))
                                (t2 (gethash (format nil "~A_~A" fn-name (third ta)) lbl-to-idx)))
                            (remove nil (list t1 t2))))
                         (cfg-ret nil)
                         (otherwise (when (< (1+ u) n) (list (1+ u))))))
                     (when (< (1+ u) n) (list (1+ u))))))
          (setf (aref succs u) edges)
          (dolist (v edges)
            (when (<= v u)
              (loop for k from v to u do (incf (aref depth k)))))))
      ;; Helper: reads & writes of a sched-op / sched-term
      (labels ((op-rw (op)
                 (ecase (car op)
                   (sched-op
                    (let ((kind (second op))
                          (dst  (third op))
                          (args (cdddr op)))
                      (case kind
                        ((:pad-alu :pad-mem-mid :pad-mem-rhyme) (values nil nil))
                        ((:store-idx :vstore-idx-f64 :store-off :store-global :store-f80
                          :memcpy :memzero :va-arg-agg)
                         (values (if (reg-operand-p dst)
                                     (cons dst (collect-regs-in-list args))
                                     (collect-regs-in-list args))
                                 nil))
                        (otherwise
                         (values (collect-regs-in-list args)
                                 (when (reg-operand-p dst) (list dst)))))))
                   (sched-term
                    (let ((tk (second op))
                          (ta (cdddr op)))
                      (case tk
                        ((cfg-br cfg-ret)
                         (values (if (reg-operand-p (first ta)) (list (first ta)) nil) nil))
                        (otherwise (values nil nil)))))))
               (set-equal-ht (a b)
                 (and (= (hash-table-count a) (hash-table-count b))
                      (block cmp
                        (maphash (lambda (k v) (declare (ignore v))
                                   (unless (gethash k b) (return-from cmp nil)))
                                 a)
                        t)))
               (copy-ht (src)
                 (let ((dst (make-hash-table :test #'equal)))
                   (maphash (lambda (k v) (setf (gethash k dst) v)) src)
                   dst)))
        (dotimes (u n)
          (setf (aref live-in u)  (make-hash-table :test #'equal)
                (aref live-out u) (make-hash-table :test #'equal)))
        ;; Fixed-point backward liveness
        (loop with changed = t
              while changed
              do (setf changed nil)
                 (loop for u from (1- n) downto 0
                       do (let ((out-ht (make-hash-table :test #'equal)))
                            (dolist (s (aref succs u))
                              (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k out-ht) t))
                                       (aref live-in s)))
                            (let ((in-ht (copy-ht out-ht)))
                              (dolist (op (reverse (cdr (aref uvec u))))
                                (multiple-value-bind (uses defs) (op-rw op)
                                  (dolist (d defs) (remhash d in-ht))
                                  (dolist (r uses) (setf (gethash r in-ht) t))))
                              (unless (and (set-equal-ht out-ht (aref live-out u))
                                           (set-equal-ht in-ht (aref live-in u)))
                                (setf (aref live-out u) out-ht
                                      (aref live-in u)  in-ht
                                      changed t))))))
        ;; Build interference graph, loop-weighted counts, affinities, and call-live-out
        (let ((weights (make-hash-table :test #'equal))
              (interf  (make-hash-table :test #'equal))
              (live-across-call (make-hash-table :test #'equal))
              (call-live-out    (make-hash-table :test #'eq))
              (affinities       (make-hash-table :test #'equal)))
          (flet ((add-edge (a b)
                   (unless (string= a b)
                     (let ((ha (or (gethash a interf)
                                   (setf (gethash a interf) (make-hash-table :test #'equal))))
                           (hb (or (gethash b interf)
                                   (setf (gethash b interf) (make-hash-table :test #'equal)))))
                       (setf (gethash b ha) t
                             (gethash a hb) t))))
                 (add-aff (a b w)
                   (when (and (reg-operand-p a) (reg-operand-p b) (not (string= a b)))
                     (push (cons b w) (gethash a affinities))
                     (push (cons a w) (gethash b affinities)))))
            (dotimes (u n)
              (let ((w (expt 10 (min 3 (aref depth u))))
                    (live (copy-ht (aref live-out u))))
                (dolist (op (reverse (cdr (aref uvec u))))
                  (multiple-value-bind (uses defs) (op-rw op)
                    (dolist (r uses) (incf (gethash r weights 0) w))
                    (dolist (d defs) (incf (gethash d weights 0) w))
                    ;; Interference: each def interferes with all live-out regs (except mov src)
                    (let* ((is-mov (and (eq (car op) 'sched-op) (eq (second op) :mov)))
                           (mov-src (when is-mov (fourth op))))
                      (dolist (d defs)
                        (maphash (lambda (v _) (declare (ignore _))
                                   (unless (and is-mov (equal v mov-src))
                                     (add-edge d v)))
                                 live)))
                    ;; Affinities for coalescing (mov, 2-op ALU, 2-op SSE2)
                    (when (eq (car op) 'sched-op)
                      (let ((k (second op)) (d (third op)) (a (cdddr op)))
                        (cond
                          ((eq k :mov) (add-aff d (first a) (* 2 w)))
                          ((member k '(:add :sub :xor :and :or :shl :shr :rol
                                       :vadd-f64 :vsub-f64 :vmul-f64 :fadd :fsub :fmul) :test #'eq)
                           (add-aff d (first a) w)
                           (when (member k '(:add :xor :and :or :vadd-f64 :vmul-f64 :fadd :fmul) :test #'eq)
                             (add-aff d (second a) w))))))
                    ;; Update live set backward
                    (dolist (d defs) (remhash d live))
                    ;; Record live-across-call for :call / :call-indirect
                    (when (and (eq (car op) 'sched-op)
                               (member (second op) '(:call :call-indirect) :test #'eq))
                      (let ((clive '()))
                        (maphash (lambda (v _) (declare (ignore _))
                                   (setf (gethash v live-across-call) t)
                                   (push v clive))
                                 live)
                        ;; Also keep agg-ret destination pointer live across call
                        (let* ((args (cdddr op))
                               (ret-cls (if (eq (second op) :call) (fifth args) (third args))))
                          (when (and (consp ret-cls) (eq (car ret-cls) :agg-ret)
                                     (reg-operand-p (second ret-cls)))
                            (setf (gethash (second ret-cls) live-across-call) t)
                            (pushnew (second ret-cls) clive :test #'string=)))
                        (setf (gethash op call-live-out) clive)))
                    (dolist (r uses) (setf (gethash r live) t)))))))
          (values weights interf live-across-call call-live-out affinities))))))

(defun allocate-gprs-graph-coloring (stanzas params fn-param-tys fn-ret-ty reg-offs fn-sret-p fn-agg-ret-p
                                     weights interf live-across-call affinities &optional me)
  "Graph-coloring GPR allocator with loop-depth weights, move/2-op coalescing,
leaf scratch-first preference, and parameter ABI-register pinning.
Returns (values reg-map used-callee-regs used-scratch-regs)."
  (let ((disqual (make-hash-table :test #'equal))
        (has-va-agg nil)
        (has-memops nil)
        (has-r10-use (or fn-agg-ret-p nil))
        (all-vregs (make-hash-table :test #'equal)))
    (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k disqual) t)) reg-offs)
    (loop for p in params
          for idx from 0
          for pty = (when (and fn-param-tys (< idx (length fn-param-tys))) (nth idx fn-param-tys))
          when (or (type-f32-p pty) (type-f64-p pty) (type-aggregate-p pty) (type-f80-p pty))
          do (setf (gethash (var-to-reg p) disqual) t))
    (flet ((disq (x) (when (reg-operand-p x) (setf (gethash x disqual) t)))
           (mark (x) (when (reg-operand-p x) (setf (gethash x all-vregs) t))))
      (dolist (stz stanzas)
        (dolist (ln (third stz))
          (dolist (op (cddr ln))
            (case (car op)
              (sched-op
               (let ((kind (second op)) (dst (third op)) (args (cdddr op)))
                 (case kind
                   ((:pad-alu :pad-mem-mid :pad-mem-rhyme) nil)
                   (:lea-local (disq (first args)) (mark dst))
                   ((:fadd :fsub :fmul :fdiv :fneg :fcmp :fcvt
                     :vbroadcast-f64 :vadd-f64 :vsub-f64 :vmul-f64)
                    (disq dst)
                    (dolist (r (collect-regs-in-list args)) (disq r)))
                   ((:vload-idx-f64 :vstore-idx-f64)
                    (disq dst) (mark (first args)) (mark (second args)))
                   (:va-arg
                    (when (eql (second args) 1) (disq dst))
                    (mark dst) (mark (first args)))
                   (:va-arg-agg
                    (setf has-va-agg t has-memops t has-r10-use t)
                    (mark dst) (dolist (r (collect-regs-in-list args)) (mark r)))
                   ((:memcpy :memzero)
                    (setf has-memops t)
                    (mark dst) (dolist (r (collect-regs-in-list args)) (mark r)))
                   ((:load-global :store-global)
                    (when (or (null me)
                              (let ((ginfo (gethash (first args) (mod-env-globals me))))
                                (or (null ginfo)
                                    (fifth ginfo)
                                    (and *pic-mode* (not (fourth ginfo))))))
                      (setf has-r10-use t))
                    (mark dst) (dolist (r (collect-regs-in-list args)) (mark r)))
                   (:call
                    (let ((arg-specs (fourth args)) (ret-cls (or (fifth args) :gp)))
                      (when (member ret-cls '(:f32 :f64) :test #'eq) (disq dst))
                      (when (and (consp ret-cls) (eq (car ret-cls) :agg-ret)) (setf has-r10-use t))
                      (dolist (aspec arg-specs)
                        (when (and (consp aspec) (member (second aspec) '(:f32 :f64) :test #'eq))
                          (disq (first aspec))))
                      (mark dst) (dolist (r (collect-regs-in-list arg-specs)) (mark r))))
                   (:call-indirect
                    (setf has-r10-use t)
                    (let ((fptr (first args)) (arg-specs (second args)) (ret-cls (or (third args) :gp)))
                      (when (member ret-cls '(:f32 :f64) :test #'eq) (disq dst))
                      (dolist (aspec arg-specs)
                        (when (and (consp aspec) (member (second aspec) '(:f32 :f64) :test #'eq))
                          (disq (first aspec))))
                      (mark dst) (mark fptr) (dolist (r (collect-regs-in-list arg-specs)) (mark r))))
                   (otherwise
                    (mark dst) (dolist (r (collect-regs-in-list args)) (mark r))))))
              (sched-term
               (let ((tkind (second op)) (targs (cdddr op)))
                 (case tkind
                   (cfg-br (mark (first targs)))
                   (cfg-ret
                    (if (or (type-f32-p fn-ret-ty) (type-f64-p fn-ret-ty))
                        (disq (first targs))
                        (mark (first targs))))))))))))
    ;; Also ensure all non-disqualified params interfere with each other at entry
    (let* ((scratch-pool (append '(("%r9" . "%r9d"))
                                 (unless has-va-agg '(("%r8" . "%r8d")))
                                 (unless (or has-memops fn-sret-p) '(("%rsi" . "%esi") ("%rdi" . "%edi")))
                                 (unless has-r10-use '(("%r10" . "%r10d")))))
           (callee-pool *callee-saved-gprs*)
           (param-abi (make-hash-table :test #'equal))
           (gp-idx (if fn-sret-p 1 0))
           (entry-params '()))
      (loop for p in params
            for idx from 0
            for pty = (when (and fn-param-tys (< idx (length fn-param-tys))) (nth idx fn-param-tys))
            for vreg = (var-to-reg p)
            do (cond
                 ((or (type-f32-p pty) (type-f64-p pty)) nil)
                 ((or (type-aggregate-p pty) (type-f80-p pty))
                  (let ((classes (if (type-f80-p pty) '(:memory) nil)))
                    (unless (equal classes '(:memory))
                      (incf gp-idx 2))))
                 (t
                  (when (< gp-idx 6)
                    (let* ((areg (nth gp-idx *sysv-arg-regs*))
                           (pair (find areg scratch-pool :key #'car :test #'string=)))
                      (when pair (setf (gethash vreg param-abi) pair)))
                    (incf gp-idx))
                  (unless (gethash vreg disqual)
                    (push vreg entry-params)))))
      ;; Ensure live-at-entry params interfere with each other
      (loop for (p1 . rest) on entry-params
            do (dolist (p2 rest)
                 (unless (string= p1 p2)
                   (let ((h1 (or (gethash p1 interf) (setf (gethash p1 interf) (make-hash-table :test #'equal))))
                         (h2 (or (gethash p2 interf) (setf (gethash p2 interf) (make-hash-table :test #'equal)))))
                     (setf (gethash p2 h1) t (gethash p1 h2) t)))))
      ;; Sort eligible vregs by descending loop-weighted frequency
      (let ((cands '())
            (reg-map (make-hash-table :test #'equal))
            (used-callee-ht (make-hash-table :test #'equal))
            (used-scratch-ht (make-hash-table :test #'equal)))
        (maphash (lambda (v _) (declare (ignore _))
                   (let ((w (gethash v weights 0)))
                     (when (and (> w 0) (not (gethash v disqual)))
                       (push (cons v w) cands))))
                 all-vregs)
        (setf cands (sort cands (lambda (a b)
                                  (or (> (cdr a) (cdr b))
                                      (and (= (cdr a) (cdr b))
                                           (gethash (car a) live-across-call)
                                           (not (gethash (car b) live-across-call)))))))
        (dolist (c cands)
          (let* ((v (car c))
                 (xcall (gethash v live-across-call))
                 (pref-pool (if xcall callee-pool scratch-pool))
                 (full-pool (if xcall (append callee-pool scratch-pool) (append scratch-pool callee-pool)))
                 (nbrs (gethash v interf))
                 (blocked (make-hash-table :test #'equal))
                 (chosen nil))
            (when nbrs
              (maphash (lambda (u _) (declare (ignore _))
                         (let ((cg (gethash u reg-map)))
                           (when cg (setf (gethash (car cg) blocked) t))))
                       nbrs))
            ;; 1. Try coalescing with highest-weight colored affinity neighbor
            (let ((affs (sort (copy-list (gethash v affinities)) #'> :key #'cdr)))
              (dolist (af affs)
                (let ((cg (gethash (car af) reg-map)))
                  (when (and cg
                             (not (gethash (car cg) blocked))
                             (or (not xcall) (member (car cg) callee-pool :key #'car :test #'string=)))
                    (setf chosen cg)
                    (return)))))
            ;; 2. Try incoming SysV ABI register for non-xcall GP parameters
            (unless chosen
              (let ((abig (gethash v param-abi)))
                (when (and abig (not xcall) (not (gethash (car abig) blocked)))
                  (setf chosen abig))))
            ;; 3. First free register in preference order
            (unless chosen
              (setf chosen (find-if (lambda (g) (not (gethash (car g) blocked))) pref-pool)))
            (unless chosen
              (setf chosen (find-if (lambda (g) (not (gethash (car g) blocked))) full-pool)))
            (when chosen
              (setf (gethash v reg-map) chosen)
              (if (member (car chosen) callee-pool :key #'car :test #'string=)
                  (setf (gethash (car chosen) used-callee-ht) chosen)
                  (setf (gethash (car chosen) used-scratch-ht) chosen)))))
        (let ((used-callees '())
              (used-scratches '()))
          (dolist (g callee-pool)
            (when (gethash (car g) used-callee-ht)
              (push (list (car g) (car g) (cdr g)) used-callees)))
          (dolist (g scratch-pool)
            (when (gethash (car g) used-scratch-ht)
              (push (list (car g) (car g) (cdr g)) used-scratches)))
          (values reg-map (nreverse used-callees) (nreverse used-scratches)))))))

(defun allocate-xmm-regs-graph-coloring (stanzas params fn-param-tys fn-ret-ty reg-offs gpr-alloc
                                         weights interf affinities)
  "Graph-coloring XMM allocator (%xmm8..%xmm15) with loop weights and 2-op SSE2 coalescing.
Returns (values xmm-map used-xmm-regs)."
  (let ((disqual (make-hash-table :test #'equal))
        (fp-w    (make-hash-table :test #'equal)))
    (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k disqual) t)) reg-offs)
    (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k disqual) t)) gpr-alloc)
    (flet ((disq (x) (when (reg-operand-p x) (setf (gethash x disqual) t)))
           (mark-fp (x w)
             (when (reg-operand-p x)
               (let ((prev (gethash x fp-w)))
                 (cond
                   ((null prev) (setf (gethash x fp-w) w))
                   ((/= prev w) (setf (gethash x disqual) t)))))))
      (loop for p in params
            for idx from 0
            for pty = (when (and fn-param-tys (< idx (length fn-param-tys))) (nth idx fn-param-tys))
            do (cond
                 ((type-f32-p pty) (mark-fp (var-to-reg p) 4))
                 ((type-f64-p pty) (mark-fp (var-to-reg p) 8))
                 (t (disq (var-to-reg p)))))
      (dolist (stz stanzas)
        (dolist (ln (third stz))
          (dolist (op (cddr ln))
            (case (car op)
              (sched-op
               (let ((kind (second op)) (dst (third op)) (args (cdddr op)))
                 (case kind
                   ((:pad-alu :pad-mem-mid :pad-mem-rhyme :mov) nil)
                   ((:fadd :fsub :fmul :fdiv)
                    (let ((w (or (third args) 8)))
                      (mark-fp dst w) (mark-fp (first args) w) (mark-fp (second args) w)))
                   (:fneg
                    (let ((w (or (second args) 8)))
                      (mark-fp dst w) (mark-fp (first args) w)))
                   (:vbroadcast-f64
                    (mark-fp dst 16) (mark-fp (first args) 8))
                   ((:vadd-f64 :vsub-f64 :vmul-f64)
                    (mark-fp dst 16) (mark-fp (first args) 16) (mark-fp (second args) 16))
                   ((:vload-idx-f64 :vstore-idx-f64)
                    (mark-fp dst 16) (disq (first args)) (disq (second args)))
                   (:fcmp
                    (let ((w (or (fourth args) 8)))
                      (disq dst) (mark-fp (second args) w) (mark-fp (third args) w)))
                   (:fcvt
                    (let ((src (first args)) (ckind (second args)))
                      (case ckind
                        (:f32-to-f64 (mark-fp src 4) (mark-fp dst 8))
                        (:f64-to-f32 (mark-fp src 8) (mark-fp dst 4))
                        ((:i32-to-f32 :u32-to-f32 :i64-to-f32 :u64-to-f32) (disq src) (mark-fp dst 4))
                        ((:i32-to-f64 :u32-to-f64 :i64-to-f64 :u64-to-f64) (disq src) (mark-fp dst 8))
                        ((:f32-to-i32 :f32-to-u32 :f32-to-i64 :f32-to-u64) (mark-fp src 4) (disq dst))
                        ((:f64-to-i32 :f64-to-u32 :f64-to-i64 :f64-to-u64) (mark-fp src 8) (disq dst))
                        (otherwise (disq src) (disq dst)))))
                   ((:load-idx :store-idx :load-off :store-off :load-global :store-global)
                    (dolist (r (collect-regs-in-list args)) (disq r))
                    (let ((mw (case kind
                                ((:load-idx :store-idx :load-off :store-off) (third args))
                                ((:load-global :store-global) (second args)))))
                      (when (and (integerp mw) (not (member mw '(4 8)))) (disq dst))))
                   (:call
                    (let ((arg-specs (fourth args)) (ret-cls (or (fifth args) :gp)))
                      (cond ((eq ret-cls :f32) (mark-fp dst 4))
                            ((eq ret-cls :f64) (mark-fp dst 8))
                            (t (disq dst)))
                      (dolist (aspec arg-specs)
                        (if (consp aspec)
                            (cond ((eq (second aspec) :f32) (mark-fp (first aspec) 4))
                                  ((eq (second aspec) :f64) (mark-fp (first aspec) 8))
                                  (t (disq (first aspec))))
                            (disq aspec)))))
                   (:call-indirect
                    (let ((fptr (first args)) (arg-specs (second args)) (ret-cls (or (third args) :gp)))
                      (disq fptr)
                      (cond ((eq ret-cls :f32) (mark-fp dst 4))
                            ((eq ret-cls :f64) (mark-fp dst 8))
                            (t (disq dst)))
                      (dolist (aspec arg-specs)
                        (if (consp aspec)
                            (cond ((eq (second aspec) :f32) (mark-fp (first aspec) 4))
                                  ((eq (second aspec) :f64) (mark-fp (first aspec) 8))
                                  (t (disq (first aspec))))
                            (disq aspec)))))
                   (otherwise
                    (disq dst)
                    (dolist (r (collect-regs-in-list args)) (disq r))))))
              (sched-term
               (let ((tkind (second op)) (targs (cdddr op)))
                 (case tkind
                   (cfg-br (disq (first targs)))
                   (cfg-ret
                    (cond ((type-f32-p fn-ret-ty) (mark-fp (first targs) 4))
                          ((type-f64-p fn-ret-ty) (mark-fp (first targs) 8))
                          (t (disq (first targs))))))))))))
      ;; Propagate FP width through :mov
      (dotimes (round 3)
        (declare (ignore round))
        (dolist (stz stanzas)
          (dolist (ln (third stz))
            (dolist (op (cddr ln))
              (when (and (eq (car op) 'sched-op) (eq (second op) :mov))
                (let* ((dst (third op)) (src (fourth op))
                       (dw (gethash dst fp-w))
                       (sw (and (reg-operand-p src) (gethash src fp-w))))
                  (cond
                    ((and dw sw (/= dw sw)) (disq dst) (disq src))
                    ((and dw (reg-operand-p src) (not sw)) (mark-fp src dw))
                    ((and sw (not dw)) (mark-fp dst sw))
                    ((and dw (integerp src) (not (zerop src))) (disq dst)))))))))
      (let ((cands '())
            (xmm-map (make-hash-table :test #'equal))
            (used-xmm-w (make-hash-table :test #'equal)))
        (maphash (lambda (v fw)
                   (let ((w (gethash v weights 0)))
                     (when (and (> w 0) (not (gethash v disqual)))
                       (push (list v w fw) cands))))
                 fp-w)
        (setf cands (sort cands #'> :key #'second))
        (dolist (c cands)
          (let* ((v (first c))
                 (fw (third c))
                 (nbrs (gethash v interf))
                 (blocked (make-hash-table :test #'equal))
                 (chosen nil))
            (when nbrs
              (maphash (lambda (u _) (declare (ignore _))
                         (let ((cx (gethash u xmm-map)))
                           (when cx (setf (gethash (car cx) blocked) t))))
                       nbrs))
            ;; Coalesce with highest-weight affinity neighbor
            (let ((affs (sort (copy-list (gethash v affinities)) #'> :key #'cdr)))
              (dolist (af affs)
                (let ((cx (gethash (car af) xmm-map)))
                  (when (and cx (not (gethash (car cx) blocked)))
                    (setf chosen (car cx))
                    (return)))))
            (unless chosen
              (setf chosen (find-if (lambda (xr) (not (gethash xr blocked))) *alloc-xmm-regs*)))
            (when chosen
              (setf (gethash v xmm-map) (cons chosen fw))
              (setf (gethash chosen used-xmm-w) (max fw (gethash chosen used-xmm-w 0))))))
        (let ((used '()))
          (dolist (xr *alloc-xmm-regs*)
            (let ((mw (gethash xr used-xmm-w)))
              (when mw (push (list xr xr mw) used))))
          (values xmm-map (nreverse used)))))))

(defun x86-invert-jcc (mnem)
  "Return the exact inverse x86-64 conditional jump mnemonic, or NIL."
  (cdr (assoc mnem '(("je"  . "jne") ("jne" . "je")
                     ("jl"  . "jge") ("jge" . "jl")
                     ("jle" . "jg")  ("jg"  . "jle")
                     ("jb"  . "jae") ("jae" . "jb")
                     ("jbe" . "ja")  ("ja"  . "jbe")
                     ("js"  . "jns") ("jns" . "js"))
              :test #'string=)))

(defun peephole-optimize-x86-64 (asm-str)
  "Zero-risk local x86-64 assembly peephole pass (runs after Stage 1 & Stage 5 verification):
  1. Fallthrough jmp elision: delete 'jmp .L' immediately before '.L:'.
  2. Conditional branch inversion: 'jCC .L_t; jmp .L_f; .L_t:' -> 'j!CC .L_f; .L_t:'.
  3. Redundant move & store-to-load forwarding stall elimination (movq %rax, slot; movq/movl/movslq slot, ...)."
  (let* ((lines (coerce
                 (loop for start = 0 then (1+ nl)
                       for nl = (position #\Newline asm-str :start start)
                       collect (subseq asm-str start (or nl (length asm-str)))
                       while nl)
                 'vector))
         (n (length lines))
         (out '()))
    (labels ((trim-ws (s) (string-trim '(#\Space #\Tab #\Return) s))
             (meta-line-p (s)
               (let ((tr (trim-ws s)))
                 (or (zerop (length tr))
                     (char= (char tr 0) #\#)
                     (and (>= (length tr) 8) (string= tr ".p2align" :end1 8)))))
             (next-code-idx (idx)
               (loop while (and (< idx n) (meta-line-p (aref lines idx))) do (incf idx))
               (when (< idx n) idx))
             (label-def-p (s lbl)
               (let ((tr (trim-ws s))
                     (llen (length lbl)))
                 (and (= (length tr) (1+ llen))
                      (char= (char tr llen) #\:)
                      (string= tr lbl :end1 llen))))
             (parse-branch (s)
               (let* ((tr (trim-ws s))
                      (sp (position #\Space tr)))
                 (when sp
                   (let ((mn (subseq tr 0 sp))
                         (tgt (trim-ws (subseq tr (1+ sp)))))
                     (when (and (>= (length tgt) 3) (string= tgt ".L_" :end1 3))
                       (cons mn tgt))))))
             (parse-two-op (s)
               (let* ((tr (trim-ws s))
                      (sp (position #\Space tr)))
                 (when sp
                   (let* ((mn (subseq tr 0 sp))
                          (rest (trim-ws (subseq tr (1+ sp))))
                          (cm (position #\, rest)))
                     (when cm
                       (list mn
                             (trim-ws (subseq rest 0 cm))
                             (trim-ws (subseq rest (1+ cm))))))))))
      (let ((i 0))
        (loop while (< i n)
              do (let* ((cur (aref lines i))
                        (br1 (parse-branch cur))
                        (op1 (and (null br1) (parse-two-op cur))))
                   (cond
                     ;; Rule 0: drop self-move 'movq X, X'
                     ((and op1
                           (string= (first op1) "movq")
                           (string= (second op1) (third op1)))
                      (incf i))
                     ;; Rule 1: fallthrough 'jmp .L_x' -> '.L_x:'
                     ((and br1 (string= (car br1) "jmp")
                           (let ((ni (next-code-idx (1+ i))))
                             (and ni (label-def-p (aref lines ni) (cdr br1)))))
                      (incf i))
                     ;; Rule 2: 'jCC .L_t; jmp .L_f; [meta*] .L_t:' -> 'j!CC .L_f'
                     ((and br1
                           (x86-invert-jcc (car br1))
                           (< (1+ i) n)
                           (let ((br2 (parse-branch (aref lines (1+ i)))))
                             (and br2 (string= (car br2) "jmp")
                                  (let ((ni (next-code-idx (+ i 2))))
                                    (and ni (label-def-p (aref lines ni) (cdr br1)))))))
                      (let ((br2 (parse-branch (aref lines (1+ i)))))
                        (push (format nil "    ~A ~A" (x86-invert-jcc (car br1)) (cdr br2)) out)
                        (incf i 2)))
                     ;; Rule 3: 'movq %rax, SLOT; movq SLOT, %rax' -> keep only first
                     ((and op1
                           (string= (first op1) "movq")
                           (string= (second op1) "%rax")
                           (< (1+ i) n)
                           (let ((op2 (parse-two-op (aref lines (1+ i)))))
                             (and op2
                                  (string= (first op2) "movq")
                                  (string= (second op2) (third op1))
                                  (string= (third op2) "%rax"))))
                      (push cur out)
                      (incf i 2))
                     ;; Rule 4: 'movq %rax, -K(%rbp); movl -K(%rbp), %eax' -> break store-load stall
                     ((and op1
                           (string= (first op1) "movq")
                           (string= (second op1) "%rax")
                           (search "(%rbp)" (third op1))
                           (< (1+ i) n)
                           (let ((op2 (parse-two-op (aref lines (1+ i)))))
                             (and op2
                                  (string= (first op2) "movl")
                                  (string= (second op2) (third op1))
                                  (string= (third op2) "%eax"))))
                      (push cur out)
                      (push "    movl %eax, %eax" out)
                      (incf i 2))
                     ;; Rule 5: 'movq %rax, -K(%rbp); movslq -K(%rbp), %rcx' -> break store-load stall
                     ((and op1
                           (string= (first op1) "movq")
                           (string= (second op1) "%rax")
                           (search "(%rbp)" (third op1))
                           (< (1+ i) n)
                           (let ((op2 (parse-two-op (aref lines (1+ i)))))
                             (and op2
                                  (string= (first op2) "movslq")
                                  (string= (second op2) (third op1)))))
                      (let ((op2 (parse-two-op (aref lines (1+ i)))))
                        (push cur out)
                        (push (format nil "    movslq %eax, ~A" (third op2)) out)
                        (incf i 2)))
                     ;; Rule 6: 'movq $IMM, -K(%rbp); movq -K(%rbp), %rax' -> load %rax first, then store
                     ((and op1
                           (string= (first op1) "movq")
                           (> (length (second op1)) 1)
                           (char= (char (second op1) 0) #\$)
                           (search "(%rbp)" (third op1))
                           (< (1+ i) n)
                           (let ((op2 (parse-two-op (aref lines (1+ i)))))
                             (and op2
                                  (string= (first op2) "movq")
                                  (string= (second op2) (third op1))
                                  (string= (third op2) "%rax"))))
                      (push (format nil "    movq ~A, %rax" (second op1)) out)
                      (push (format nil "    movq %rax, ~A" (third op1)) out)
                      (incf i 2))
                     (t
                      (push cur out)
                      (incf i)))))))
    (with-output-to-string (s)
      (loop for tail on (nreverse out)
            do (write-string (car tail) s)
               (when (cdr tail) (write-char #\Newline s))))))

(defun emit-x86-64-module (sched-ast me)
  "Emit standalone PIE-safe SysV AMD64 AT&T x86-64 assembly with .rodata/.data/.bss and .p2align 6 stanzas."
  (peephole-optimize-x86-64
  ;; Pre-render .data globals into a buffer FIRST so any string literals inside
  ;; global initializers (e.g. char *sprnames[] = {\"TROO\", ...}) are interned
  ;; into (mod-env-strings me) BEFORE .rodata is emitted!
  (let* ((data-globals '())
         (bss-globals  '())
         (data-str
           (with-output-to-string (dout)
             (maphash (lambda (gname ginfo)
                        (unless (fifth ginfo) ; extern-p: declared external, do not define storage
                          (if (second ginfo)
                              (push (cons gname ginfo) data-globals)
                              (push (cons gname ginfo) bss-globals))))
                      (mod-env-globals me))
             (when data-globals
               (format dout ".data~%")
               (dolist (g (reverse data-globals))
                 (let* ((gname    (car g))
                        (gty      (second g))
                        (ginit    (third g))
                        (static-p (fifth g)))
                   (unless static-p
                     (format dout ".globl ~A~%" gname))
                   (format dout ".type ~A, @object~%.p2align 3~%~A:~%" gname gname)
                   (emit-global-data-item dout gty ginit me)
                   (format dout ".size ~A, .-~A~%" gname gname)))
               (terpri dout)))))
    (with-output-to-string (out)
      (format out "# CANTO Verified Rhyming x86-64 Assembly (PIE-Safe SysV AMD64 ABI)~%")
      ;; 1. .rodata string literals & IEEE-754 SSE2 sign/bias constants
      (let ((need-fpu-rodata
              (some (lambda (sfn)
                      (some (lambda (stz)
                              (some (lambda (ln)
                                      (some (lambda (op)
                                              (and (eq (car op) 'sched-op)
                                                   (member (second op) '(:fneg :fcvt) :test #'eq)))
                                            (cddr ln)))
                                    (third stz)))
                            (sixth sfn)))
                    (second sched-ast))))
        (when (or (mod-env-strings me) need-fpu-rodata)
          (format out ".section .rodata~%")
          (dolist (pair (reverse (mod-env-strings me)))
            (format out "~A:~%    .asciz " (car pair))
            (emit-escaped-asciz out (cdr pair))
            (terpri out))
          (when need-fpu-rodata
            (format out ".p2align 4~%.L_f32_sign:~%    .long 0x80000000~%    .long 0~%    .long 0~%    .long 0~%")
            (format out ".p2align 4~%.L_f64_sign:~%    .quad 0x8000000000000000~%    .quad 0~%")
            (format out ".p2align 4~%.L_f32_2p63:~%    .long 0x5F000000~%")
            (format out ".p2align 4~%.L_f64_2p63:~%    .quad 0x43E0000000000000~%"))
          (terpri out)))
      ;; 2. .data & .bss globals
      (when (> (length data-str) 0)
        (write-string data-str out))
      (when bss-globals
        (format out ".bss~%")
        (dolist (g (reverse bss-globals))
          (let* ((gname    (car g))
                 (gsz      (max 1 (fourth g)))
                 (static-p (fifth g)))
            (unless static-p
              (format out ".globl ~A~%" gname))
            (format out ".type ~A, @object~%.p2align 4~%~A:~%    .zero ~D~%.size ~A, ~D~%"
                    gname gname gsz gname gsz)))
        (terpri out))
      ;; 3. .text functions
      (format out ".text~%~%")
      (dolist (sfn (second sched-ast))
        (let* ((fn-name  (second sfn))
               (params   (third sfn))
               (locals   (fourth sfn))
               (regions  (fifth sfn))
               (stanzas  (sixth sfn))
               (static-p (seventh sfn))
               (slots    (make-hash-table :test #'equal))
               (reg-offs (make-hash-table :test #'equal))
               (next-off 0))
          ;; Assign inline stack regions for local structs & arrays (16-byte aligned)
          (dolist (reg-spec regions)
            (let* ((rname (car reg-spec))
                   (rsz   (align-up (cdr reg-spec) 8)))
              (setf next-off (align-up (+ next-off rsz) 16))
              (setf (gethash rname reg-offs) (- next-off))))
          (let* ((fn-sig      (gethash fn-name (mod-env-fns me)))
                 (fn-param-tys (when fn-sig (mapcar #'second (first fn-sig))))
                 (fn-ret-ty   (if fn-sig (second fn-sig) '(:i32)))
                 (fn-agg-ret-p (type-aggregate-p fn-ret-ty))
                 (fn-ret-classes (when fn-agg-ret-p (classify-sysv-aggregate fn-ret-ty (mod-env-structs me))))
                 (fn-sret-p   (and fn-agg-ret-p (equal fn-ret-classes '(:memory)))))
            (multiple-value-bind (weights interf live-across-call call-live-out affinities)
                (compute-fn-liveness stanzas fn-name)
              (multiple-value-bind (reg-alloc raw-callees raw-scratches)
                  (allocate-gprs-graph-coloring
                   stanzas params fn-param-tys fn-ret-ty reg-offs fn-sret-p fn-agg-ret-p
                   weights interf live-across-call affinities me)
              (multiple-value-bind (xmm-alloc raw-xmms)
                  (allocate-xmm-regs-graph-coloring
                   stanzas params fn-param-tys fn-ret-ty reg-offs reg-alloc
                   weights interf affinities)
              ;; Assign stack slots only to live, non-register-allocated vregs (16B for :v2f64)
              (let ((vec-vregs  (make-hash-table :test #'equal))
                    (used-vregs (make-hash-table :test #'equal))
                    (used-order '()))
                (labels ((add-used (r)
                           (when (and (reg-operand-p r)
                                      (not (gethash r used-vregs)))
                             (setf (gethash r used-vregs) t)
                             (push r used-order)))
                         (mark-used-rec (x)
                           (cond
                             ((reg-operand-p x) (add-used x))
                             ((consp x) (mark-used-rec (car x)) (mark-used-rec (cdr x))))))
                  (dolist (p params)
                    (add-used (var-to-reg p)))
                  (dolist (stz stanzas)
                    (dolist (ln (third stz))
                      (dolist (op (cddr ln))
                        (unless (pad-op-p op)
                          (if (and (eq (car op) 'sched-op) (eq (second op) :lea-local))
                              (add-used (third op))
                              (mark-used-rec op)))
                        (when (and (eq (car op) 'sched-op)
                                   (member (second op) '(:vbroadcast-f64 :vload-idx-f64 :vstore-idx-f64
                                                         :vadd-f64 :vsub-f64 :vmul-f64) :test #'eq))
                          (when (reg-operand-p (third op))
                            (setf (gethash (third op) vec-vregs) t)))))))
                ;; Graph-colored stack-slot sharing for non-interfering spilled scalar vregs
                (let ((param-set (make-hash-table :test #'equal))
                      (spill-pool '()))
                  (dolist (p params) (setf (gethash (var-to-reg p) param-set) t))
                  (dolist (loc (nreverse used-order))
                    (unless (or (gethash loc reg-alloc) (gethash loc xmm-alloc))
                      (cond
                        ((or (gethash loc vec-vregs)
                             (gethash loc reg-offs)
                             (gethash loc param-set))
                         (incf next-off (if (gethash loc vec-vregs) 16 8))
                         (setf (gethash loc slots) (- next-off)))
                        (t
                         (let ((blocked (make-hash-table :test #'eql))
                               (nbrs    (gethash loc interf)))
                           (when nbrs
                             (maphash (lambda (u _) (declare (ignore _))
                                        (let ((uoff (gethash u slots)))
                                          (when uoff (setf (gethash uoff blocked) t))))
                                      nbrs))
                           (let ((reused (find-if (lambda (off) (not (gethash off blocked))) spill-pool)))
                             (if reused
                                 (setf (gethash loc slots) reused)
                                 (progn
                                   (incf next-off 8)
                                   (let ((off (- next-off)))
                                     (push off spill-pool)
                                     (setf (gethash loc slots) off))))))))))))
              ;; Reserve save slots for allocated callee-saved GPRs and call-saved XMMs/scratch GPRs
              (let* ((used-callees
                       (loop for (v r64 r32) in raw-callees
                             do (incf next-off 8)
                             collect (list v r64 r32 (- next-off))))
                     (has-calls-p
                       (some (lambda (stz)
                               (some (lambda (ln)
                                       (some (lambda (op)
                                               (and (eq (car op) 'sched-op)
                                                    (member (second op) '(:call :call-indirect) :test #'eq)))
                                             (cddr ln)))
                                     (third stz)))
                             stanzas))
                     (used-scratch-gprs
                       (when has-calls-p
                         (loop for (v r64 r32) in raw-scratches
                               do (incf next-off 8)
                               collect (list v r64 r32 (- next-off)))))
                     (scratch-save-map
                       (let ((ht (make-hash-table :test #'equal)))
                         (dolist (sg used-scratch-gprs ht)
                           (setf (gethash (first sg) ht) (fourth sg)))))
                     (used-xmms
                       (when has-calls-p
                         (loop for (v xreg fw) in raw-xmms
                               do (incf next-off (if (= fw 16) 16 8))
                               collect (list v xreg fw (- next-off)))))
                     (uses-va-p
                       (some (lambda (stz)
                               (some (lambda (ln)
                                       (some (lambda (op)
                                               (and (eq (car op) 'sched-op)
                                                    (eq (second op) :va-start)))
                                             (cddr ln)))
                                     (third stz)))
                             stanzas))
                     (has-alloca-p
                       (some (lambda (stz)
                               (some (lambda (ln)
                                       (some (lambda (op)
                                               (and (eq (car op) 'sched-op)
                                                    (eq (second op) :alloca)))
                                             (cddr ln)))
                                     (third stz)))
                             stanzas))
                     (va-save-off
                       (when uses-va-p
                         (setf next-off (align-up (+ next-off 176) 16))
                         (- next-off)))
                     (va-lbl-idx 0)
                     (fcvt-lbl-idx 0)
                     (sret-off    (when fn-sret-p
                                    (incf next-off 8)
                                    (- next-off)))
                     (has-stack-params-p
                       (let ((gpi (if fn-sret-p 1 0)) (fpi 0) (has-sp nil))
                         (loop for p in params for idx from 0
                               for pty = (when (and fn-param-tys (< idx (length fn-param-tys)))
                                           (nth idx fn-param-tys))
                               do (cond
                                    ((or (type-aggregate-p pty) (type-f80-p pty)) (setf has-sp t))
                                    ((or (type-f32-p pty) (type-f64-p pty))
                                     (if (< fpi 8) (incf fpi) (setf has-sp t)))
                                    (t (if (< gpi 6) (incf gpi) (setf has-sp t)))))
                         has-sp))
                     (frameless-p (and (not has-calls-p) (null regions) (null used-callees)
                                       (not uses-va-p) (not has-alloca-p) (not fn-sret-p) (not has-stack-params-p)
                                       (zerop next-off)))
                     (frame-bytes (if frameless-p 0 (align-up (max 16 next-off) 16))))
                (labels ((pic-got-sym-p (gname)
                           (let ((ginfo (gethash gname (mod-env-globals me))))
                             (or (null ginfo)
                                 (fifth ginfo)
                                 (and *pic-mode* (not (fourth ginfo))))))
                         (pic-got-fn-p (fname)
                           (and *pic-mode*
                                (let ((finfo (gethash fname (mod-env-fns me))))
                                  (or (null finfo) (third finfo) (not (fifth finfo))))))
                         (same-gpr-p (x y)
                           (and (reg-operand-p x) (reg-operand-p y)
                                (let ((gx (gethash x reg-alloc))
                                      (gy (gethash y reg-alloc)))
                                  (and gx gy (string= (car gx) (car gy))))))
                         (same-xmm-p (x y)
                           (and (reg-operand-p x) (reg-operand-p y)
                                (let ((xx (gethash x xmm-alloc))
                                      (xy (gethash y xmm-alloc)))
                                  (and xx xy (string= (car xx) (car xy))))))
                         (call-arg-ref (reg)
                           (let* ((gpr  (gethash reg reg-alloc))
                                  (soff (and gpr (gethash (car gpr) scratch-save-map))))
                             (if soff
                                 (format nil "~D(%rbp)" soff)
                                 (slot-ref reg))))
                         (slot-ref (reg)
                           (let ((gpr (gethash reg reg-alloc))
                                 (xmm (gethash reg xmm-alloc)))
                             (cond
                               (gpr (car gpr))
                               (xmm (car xmm))
                               (t
                                (let ((off (gethash reg slots)))
                                  (unless off (error "Unallocated register slot: ~A" reg))
                                  (format nil "~D(%rbp)" off))))))
                         (slot-ref-32 (reg)
                           (let ((gpr (gethash reg reg-alloc)))
                             (if gpr
                                 (cdr gpr)
                                 (let ((off (gethash reg slots)))
                                   (unless off (error "Unallocated register slot: ~A" reg))
                                   (format nil "~D(%rbp)" off)))))
                         (gpr-sub8 (g64)
                           (cdr (assoc g64 '(("%rax" . "%al")  ("%rcx" . "%cl")  ("%rdx" . "%dl")  ("%rbx" . "%bl")
                                             ("%rsi" . "%sil") ("%rdi" . "%dil")
                                             ("%r8"  . "%r8b") ("%r9"  . "%r9b") ("%r10" . "%r10b") ("%r11" . "%r11b")
                                             ("%r12" . "%r12b") ("%r13" . "%r13b") ("%r14" . "%r14b") ("%r15" . "%r15b"))
                                       :test #'string=)))
                         (gpr-sub16 (g64)
                           (cdr (assoc g64 '(("%rax" . "%ax")  ("%rcx" . "%cx")  ("%rdx" . "%dx")  ("%rbx" . "%bx")
                                             ("%rsi" . "%si")  ("%rdi" . "%di")
                                             ("%r8"  . "%r8w") ("%r9"  . "%r9w") ("%r10" . "%r10w") ("%r11" . "%r11w")
                                             ("%r12" . "%r12w") ("%r13" . "%r13w") ("%r14" . "%r14w") ("%r15" . "%r15w"))
                                       :test #'string=)))
                         (slot-ref-8 (reg)
                           (let ((gpr (gethash reg reg-alloc)))
                             (if gpr (gpr-sub8 (car gpr)) (slot-ref reg))))
                         (slot-ref-16 (reg)
                           (let ((gpr (gethash reg reg-alloc)))
                             (if gpr (gpr-sub16 (car gpr)) (slot-ref reg))))
                         (emit-epilogue ()
                           (if frameless-p
                               (format out "    ret~%")
                               (progn
                                 (dolist (cs used-callees)
                                   (format out "    movq ~D(%rbp), ~A~%" (fourth cs) (second cs)))
                                 (format out "    leave~%    ret~%"))))
                         (emit-load-32 (operand reg32)
                           (if (integerp operand)
                               (format out "    movl $0x~X, ~A~%" (logand operand #xFFFFFFFF) reg32)
                               (format out "    movl ~A, ~A~%" (slot-ref-32 operand) reg32)))
                         (emit-load-64 (operand reg64)
                           (if (integerp operand)
                               (if (and (>= operand (- #x80000000)) (<= operand #x7FFFFFFF))
                                   (format out "    movq $~D, ~A~%" operand reg64)
                                   (format out "    movabsq $0x~X, ~A~%" (logand operand #xFFFFFFFFFFFFFFFF) reg64))
                               (format out "    movq ~A, ~A~%" (slot-ref operand) reg64)))
                         (imm32-p (x)
                           (and (integerp x) (>= x (- #x80000000)) (<= x #x7FFFFFFF)))
                         (emit-alu-binop (mnem32 mnem64 comm-p dst a b w)
                           (if (eql w 8)
                               (cond
                                 ((and (same-gpr-p dst a) (imm32-p b))
                                  (format out "    ~A $~D, ~A~%" mnem64 b (slot-ref dst)))
                                 ((and (same-gpr-p dst a) (reg-operand-p b))
                                  (format out "    ~A ~A, ~A~%" mnem64 (slot-ref b) (slot-ref dst)))
                                 ((and comm-p (same-gpr-p dst b) (imm32-p a))
                                  (format out "    ~A $~D, ~A~%" mnem64 a (slot-ref dst)))
                                 ((and comm-p (same-gpr-p dst b) (reg-operand-p a))
                                  (format out "    ~A ~A, ~A~%" mnem64 (slot-ref a) (slot-ref dst)))
                                 ((and (gethash dst reg-alloc) (not (same-gpr-p dst b)) (imm32-p b))
                                  (emit-load-64 a (slot-ref dst))
                                  (format out "    ~A $~D, ~A~%" mnem64 b (slot-ref dst)))
                                 ((and (gethash dst reg-alloc) (not (same-gpr-p dst b)) (reg-operand-p b))
                                  (emit-load-64 a (slot-ref dst))
                                  (format out "    ~A ~A, ~A~%" mnem64 (slot-ref b) (slot-ref dst)))
                                 ((and (string= mnem64 "subq") (same-gpr-p dst b) (reg-operand-p a))
                                  (format out "    subq ~A, ~A~%    negq ~A~%" (slot-ref a) (slot-ref dst) (slot-ref dst)))
                                 ((imm32-p b)
                                  (emit-load-64 a "%rax")
                                  (format out "    ~A $~D, %rax~%    movq %rax, ~A~%" mnem64 b (slot-ref dst)))
                                 ((reg-operand-p b)
                                  (emit-load-64 a "%rax")
                                  (format out "    ~A ~A, %rax~%    movq %rax, ~A~%" mnem64 (slot-ref b) (slot-ref dst)))
                                 (t
                                  (emit-load-64 a "%rax")
                                  (emit-load-64 b "%rcx")
                                  (format out "    ~A %rcx, %rax~%    movq %rax, ~A~%" mnem64 (slot-ref dst))))
                               (cond
                                 ((and (same-gpr-p dst a) (integerp b))
                                  (format out "    ~A $0x~X, ~A~%" mnem32 (logand b #xFFFFFFFF) (slot-ref-32 dst)))
                                 ((and (same-gpr-p dst a) (reg-operand-p b))
                                  (format out "    ~A ~A, ~A~%" mnem32 (slot-ref-32 b) (slot-ref-32 dst)))
                                 ((and comm-p (same-gpr-p dst b) (integerp a))
                                  (format out "    ~A $0x~X, ~A~%" mnem32 (logand a #xFFFFFFFF) (slot-ref-32 dst)))
                                 ((and comm-p (same-gpr-p dst b) (reg-operand-p a))
                                  (format out "    ~A ~A, ~A~%" mnem32 (slot-ref-32 a) (slot-ref-32 dst)))
                                 ((and (gethash dst reg-alloc) (not (same-gpr-p dst b)) (integerp b))
                                  (emit-load-32 a (slot-ref-32 dst))
                                  (format out "    ~A $0x~X, ~A~%" mnem32 (logand b #xFFFFFFFF) (slot-ref-32 dst)))
                                 ((and (gethash dst reg-alloc) (not (same-gpr-p dst b)) (reg-operand-p b))
                                  (emit-load-32 a (slot-ref-32 dst))
                                  (format out "    ~A ~A, ~A~%" mnem32 (slot-ref-32 b) (slot-ref-32 dst)))
                                 ((and (string= mnem32 "subl") (same-gpr-p dst b) (reg-operand-p a))
                                  (format out "    subl ~A, ~A~%    negl ~A~%" (slot-ref-32 a) (slot-ref-32 dst) (slot-ref-32 dst)))
                                 ((integerp b)
                                  (emit-load-32 a "%eax")
                                  (format out "    ~A $0x~X, %eax~%    movq %rax, ~A~%" mnem32 (logand b #xFFFFFFFF) (slot-ref dst)))
                                 ((reg-operand-p b)
                                  (emit-load-32 a "%eax")
                                  (format out "    ~A ~A, %eax~%    movq %rax, ~A~%" mnem32 (slot-ref-32 b) (slot-ref dst)))
                                 (t
                                  (emit-load-32 a "%eax")
                                  (emit-load-32 b "%ecx")
                                  (format out "    ~A %ecx, %eax~%    movq %rax, ~A~%" mnem32 (slot-ref dst))))))
                         (emit-mem-load (addr-expr w sgn dst)
                           (let ((gpr (gethash dst reg-alloc))
                                 (xmm (gethash dst xmm-alloc)))
                             (cond
                               (xmm
                                (format out "    ~A ~A, ~A~%"
                                        (if (= w 4) "movss" "movsd") addr-expr (car xmm)))
                               (gpr
                                 (ecase w
                                   (1 (if (= sgn 1)
                                          (format out "    movsbq ~A, ~A~%" addr-expr (car gpr))
                                          (format out "    movzbl ~A, ~A~%" addr-expr (cdr gpr))))
                                   (2 (if (= sgn 1)
                                          (format out "    movswq ~A, ~A~%" addr-expr (car gpr))
                                          (format out "    movzwl ~A, ~A~%" addr-expr (cdr gpr))))
                                   (4 (if (= sgn 1)
                                          (format out "    movslq ~A, ~A~%" addr-expr (car gpr))
                                          (format out "    movl ~A, ~A~%" addr-expr (cdr gpr))))
                                   (8 (format out "    movq ~A, ~A~%" addr-expr (car gpr)))))
                               (t
                                 (ecase w
                                   (1 (if (= sgn 1)
                                          (format out "    movsbq ~A, %rax~%    movq %rax, ~A~%" addr-expr (slot-ref dst))
                                          (format out "    movzbl ~A, %eax~%    movq %rax, ~A~%" addr-expr (slot-ref dst))))
                                   (2 (if (= sgn 1)
                                          (format out "    movswq ~A, %rax~%    movq %rax, ~A~%" addr-expr (slot-ref dst))
                                          (format out "    movzwl ~A, %eax~%    movq %rax, ~A~%" addr-expr (slot-ref dst))))
                                   (4 (if (= sgn 1)
                                          (format out "    movslq ~A, %rax~%    movq %rax, ~A~%" addr-expr (slot-ref dst))
                                          (format out "    movl ~A, %eax~%    movq %rax, ~A~%" addr-expr (slot-ref dst))))
                                   (8 (format out "    movq ~A, %rax~%    movq %rax, ~A~%"
                                              addr-expr (slot-ref dst))))))))
                         (emit-mem-store (val-reg addr-expr w)
                           (cond
                             ((integerp val-reg)
                              (ecase w
                                (1 (format out "    movb $0x~X, ~A~%" (logand val-reg #xFF) addr-expr))
                                (2 (format out "    movw $0x~X, ~A~%" (logand val-reg #xFFFF) addr-expr))
                                (4 (format out "    movl $0x~X, ~A~%" (logand val-reg #xFFFFFFFF) addr-expr))
                                (8 (if (imm32-p val-reg)
                                       (format out "    movq $~D, ~A~%" val-reg addr-expr)
                                       (format out "    movabsq $0x~X, %rdx~%    movq %rdx, ~A~%"
                                               (logand val-reg #xFFFFFFFFFFFFFFFF) addr-expr)))))
                             ((gethash val-reg xmm-alloc)
                              (format out "    ~A ~A, ~A~%"
                                      (if (= w 4) "movss" "movsd") (car (gethash val-reg xmm-alloc)) addr-expr))
                             ((and (gethash val-reg reg-alloc) (= w 4))
                              (format out "    movl ~A, ~A~%" (slot-ref-32 val-reg) addr-expr))
                             ((and (gethash val-reg reg-alloc) (= w 8))
                              (format out "    movq ~A, ~A~%" (slot-ref val-reg) addr-expr))
                             (t
                              (ecase w
                                (1 (format out "    movl ~A, %edx~%    movb %dl, ~A~%"
                                           (slot-ref-32 val-reg) addr-expr))
                                (2 (format out "    movl ~A, %edx~%    movw %dx, ~A~%"
                                           (slot-ref-32 val-reg) addr-expr))
                                (4 (format out "    movl ~A, %edx~%    movl %edx, ~A~%"
                                           (slot-ref-32 val-reg) addr-expr))
                                (8 (format out "    movq ~A, %rdx~%    movq %rdx, ~A~%"
                                           (slot-ref val-reg) addr-expr))))))
                         (emit-cmp-operands (lhs rhs w)
                           (if (= w 8)
                               (cond
                                 ((and (reg-operand-p lhs) (gethash lhs reg-alloc) (imm32-p rhs))
                                  (format out "    cmpq $~D, ~A~%" rhs (slot-ref lhs)))
                                 ((and (reg-operand-p lhs) (gethash lhs reg-alloc) (reg-operand-p rhs))
                                  (format out "    cmpq ~A, ~A~%" (slot-ref rhs) (slot-ref lhs)))
                                 ((imm32-p rhs)
                                  (emit-load-64 lhs "%rax")
                                  (format out "    cmpq $~D, %rax~%" rhs))
                                 ((reg-operand-p rhs)
                                  (emit-load-64 lhs "%rax")
                                  (format out "    cmpq ~A, %rax~%" (slot-ref rhs)))
                                 (t
                                  (emit-load-64 lhs "%rax")
                                  (emit-load-64 rhs "%rcx")
                                  (format out "    cmpq %rcx, %rax~%")))
                               (cond
                                 ((and (reg-operand-p lhs) (gethash lhs reg-alloc) (integerp rhs))
                                  (format out "    cmpl $0x~X, ~A~%" (logand rhs #xFFFFFFFF) (slot-ref-32 lhs)))
                                 ((and (reg-operand-p lhs) (gethash lhs reg-alloc) (reg-operand-p rhs))
                                  (format out "    cmpl ~A, ~A~%" (slot-ref-32 rhs) (slot-ref-32 lhs)))
                                 ((integerp rhs)
                                  (emit-load-32 lhs "%eax")
                                  (format out "    cmpl $0x~X, %eax~%" (logand rhs #xFFFFFFFF)))
                                 ((reg-operand-p rhs)
                                  (emit-load-32 lhs "%eax")
                                  (format out "    cmpl ~A, %eax~%" (slot-ref-32 rhs)))
                                 (t
                                  (emit-load-32 lhs "%eax")
                                  (emit-load-32 rhs "%ecx")
                                  (format out "    cmpl %ecx, %eax~%")))))
                         (emit-test-operands (lhs rhs w)
                           (when (and (integerp lhs) (reg-operand-p rhs))
                             (rotatef lhs rhs))
                           (if (= w 8)
                               (cond
                                 ((and (reg-operand-p lhs) (gethash lhs reg-alloc) (imm32-p rhs))
                                  (format out "    testq $~D, ~A~%" rhs (slot-ref lhs)))
                                 ((and (reg-operand-p lhs) (gethash lhs reg-alloc)
                                       (reg-operand-p rhs) (gethash rhs reg-alloc))
                                  (format out "    testq ~A, ~A~%" (slot-ref rhs) (slot-ref lhs)))
                                 ((imm32-p rhs)
                                  (emit-load-64 lhs "%rax")
                                  (format out "    testq $~D, %rax~%" rhs))
                                 ((and (reg-operand-p rhs) (gethash rhs reg-alloc))
                                  (emit-load-64 lhs "%rax")
                                  (format out "    testq ~A, %rax~%" (slot-ref rhs)))
                                 (t
                                  (emit-load-64 lhs "%rax")
                                  (emit-load-64 rhs "%rcx")
                                  (format out "    testq %rcx, %rax~%")))
                               (cond
                                 ((and (reg-operand-p lhs) (gethash lhs reg-alloc) (integerp rhs))
                                  (format out "    testl $0x~X, ~A~%" (logand rhs #xFFFFFFFF) (slot-ref-32 lhs)))
                                 ((and (reg-operand-p lhs) (gethash lhs reg-alloc)
                                       (reg-operand-p rhs) (gethash rhs reg-alloc))
                                  (format out "    testl ~A, ~A~%" (slot-ref-32 rhs) (slot-ref-32 lhs)))
                                 ((integerp rhs)
                                  (emit-load-32 lhs "%eax")
                                  (format out "    testl $0x~X, %eax~%" (logand rhs #xFFFFFFFF)))
                                 ((and (reg-operand-p rhs) (gethash rhs reg-alloc))
                                  (emit-load-32 lhs "%eax")
                                  (format out "    testl ~A, %eax~%" (slot-ref-32 rhs)))
                                 (t
                                  (emit-load-32 lhs "%eax")
                                  (emit-load-32 rhs "%ecx")
                                  (format out "    testl %ecx, %eax~%")))))
                         (resolve-sib-addr (base idx w idx-w idx-sgn)
                           (let ((base-reg (if (gethash base reg-alloc)
                                               (slot-ref base)
                                               (progn
                                                 (format out "    movq ~A, %rax~%" (slot-ref base))
                                                 "%rax"))))
                             (cond
                               ((and (integerp idx) (imm32-p (* idx w)))
                                (format nil "~D(~A)" (* idx w) base-reg))
                               ((and (= idx-w 8) (reg-operand-p idx) (gethash idx reg-alloc))
                                (format nil "(~A,~A,~D)" base-reg (slot-ref idx) w))
                               (t
                                (cond
                                  ((integerp idx)
                                   (emit-load-64 idx "%rcx"))
                                  ((= idx-w 8)
                                   (format out "    movq ~A, %rcx~%" (slot-ref idx)))
                                  ((= idx-sgn 0)
                                   (format out "    movl ~A, %ecx~%" (slot-ref-32 idx)))
                                  (t
                                   (format out "    movslq ~A, %rcx~%" (slot-ref-32 idx))))
                                (format nil "(~A,%rcx,~D)" base-reg w)))))
                     (emit-call-args-and-invoke (arg-specs invoke-fn &optional call-op extra-regs)
                       (let ((gp-loads '())
                             (xmm-loads '())
                             (stack-args '())
                             (gp-idx 0)
                             (xmm-idx 0)
                             (live-vregs (when call-op (gethash call-op call-live-out)))
                             (live-gprs  (make-hash-table :test #'equal))
                             (live-xmms  (make-hash-table :test #'equal))
                             (arg-gprs   (make-hash-table :test #'equal)))
                         (dolist (lv live-vregs)
                           (let ((g (gethash lv reg-alloc))
                                 (x (gethash lv xmm-alloc)))
                             (when g (setf (gethash (car g) live-gprs) t))
                             (when x (setf (gethash (car x) live-xmms) t))))
                         (dolist (er (append extra-regs (collect-regs-in-list arg-specs)))
                           (let ((g (gethash er reg-alloc)))
                             (when g (setf (gethash (car g) arg-gprs) t))))
                         (dolist (aspec arg-specs)
                           (let ((ar   (if (consp aspec) (first aspec) aspec))
                                 (acls (if (consp aspec) (second aspec) :gp)))
                             (cond
                               ((eq acls :agg)
                                (let* ((asz     (third aspec))
                                       (classes (fourth aspec))
                                       (arg-al  (or (fifth aspec) 8))
                                       (need-gp (count :integer classes))
                                       (need-fp (count :sse classes)))
                                  (if (or (equal classes '(:memory))
                                          (> (+ gp-idx need-gp) 6)
                                          (> (+ xmm-idx need-fp) 8))
                                      (let ((nwords (ceiling asz 8)))
                                        (when (and (>= arg-al 16) (oddp (length stack-args)))
                                          (push '(:pad) stack-args))
                                        (dotimes (wi nwords)
                                          (push (list :mem ar (* 8 wi)) stack-args)))
                                      (loop for cls in classes
                                            for wi from 0
                                            for boff = (* 8 wi)
                                            do (if (eq cls :sse)
                                                   (progn
                                                     (push (list :mem ar boff (nth xmm-idx *sysv-xmm-regs*)
                                                                 (<= (- asz boff) 4))
                                                           xmm-loads)
                                                     (incf xmm-idx))
                                                   (progn
                                                     (push (list :mem ar boff (nth gp-idx *sysv-arg-regs*)) gp-loads)
                                                     (incf gp-idx)))))))
                               ((member acls '(:f32 :f64) :test #'eq)
                                (if (< xmm-idx 8)
                                    (progn
                                      (push (list :slot ar acls (nth xmm-idx *sysv-xmm-regs*)) xmm-loads)
                                      (incf xmm-idx))
                                    (push (list :slot ar) stack-args)))
                               (t
                                (if (< gp-idx 6)
                                    (progn
                                      (push (list :slot ar (nth gp-idx *sysv-arg-regs*)) gp-loads)
                                      (incf gp-idx))
                                    (push (list :slot ar) stack-args))))))
                         (setf gp-loads (nreverse gp-loads)
                               xmm-loads (nreverse xmm-loads)
                               stack-args (nreverse stack-args))
                         (let* ((n-extra (length stack-args))
                                (pad-bytes (if (oddp n-extra) 8 0))
                                (total-stack (+ pad-bytes (* 8 n-extra)))
                                (parallel-gp-p
                                  (and call-op
                                       (null extra-regs)
                                       (every (lambda (gl) (eq (first gl) :slot)) gp-loads)))
                                (save-scratches
                                  (if call-op
                                      (remove-if-not
                                       (lambda (sg)
                                         (or (gethash (second sg) live-gprs)
                                             (and (not parallel-gp-p)
                                                  (gethash (second sg) arg-gprs))))
                                       used-scratch-gprs)
                                      used-scratch-gprs))
                                (restore-scratches
                                  (if call-op
                                      (remove-if-not
                                       (lambda (sg) (gethash (second sg) live-gprs))
                                       used-scratch-gprs)
                                      used-scratch-gprs))
                                (save-xmms
                                  (if call-op
                                      (remove-if-not
                                       (lambda (xm) (gethash (second xm) live-xmms))
                                       used-xmms)
                                      used-xmms)))
                           (dolist (sg save-scratches)
                             (format out "    movq ~A, ~D(%rbp)~%" (second sg) (fourth sg)))
                           (when (> pad-bytes 0)
                             (format out "    subq $8, %rsp~%"))
                           (dolist (sa (reverse stack-args))
                             (cond
                               ((eq (first sa) :pad)
                                (format out "    subq $8, %rsp~%"))
                               ((eq (first sa) :mem)
                                (format out "    movq ~A, %rax~%    pushq ~D(%rax)~%"
                                        (if parallel-gp-p (slot-ref (second sa)) (call-arg-ref (second sa)))
                                        (third sa)))
                               (t
                                (if (gethash (second sa) xmm-alloc)
                                    (format out "    movq ~A, %rax~%    pushq %rax~%" (slot-ref (second sa)))
                                    (format out "    pushq ~A~%"
                                            (if parallel-gp-p (slot-ref (second sa)) (call-arg-ref (second sa))))))))
                           (dolist (xl xmm-loads)
                             (if (eq (first xl) :mem)
                                 (format out "    movq ~A, %rax~%    ~A ~D(%rax), ~A~%"
                                         (if parallel-gp-p (slot-ref (second xl)) (call-arg-ref (second xl)))
                                         (if (fifth xl) "movss" "movsd")
                                         (third xl) (fourth xl))
                                 (format out "    ~A ~A, ~A~%"
                                         (if (eq (third xl) :f32) "movss" "movsd")
                                         (slot-ref (second xl)) (fourth xl))))
                           (if parallel-gp-p
                               (let ((pending
                                       (loop for gl in gp-loads
                                             for src = (slot-ref (second gl))
                                             for dst = (third gl)
                                             unless (string= src dst)
                                             collect (cons src dst))))
                                 (loop while pending
                                       do (let ((ready (find-if
                                                        (lambda (mv)
                                                          (not (some (lambda (other)
                                                                       (and (not (eq other mv))
                                                                            (string= (car other) (cdr mv))))
                                                                     pending)))
                                                        pending)))
                                            (if ready
                                                (progn
                                                  (format out "    movq ~A, ~A~%" (car ready) (cdr ready))
                                                  (setf pending (remove ready pending :test #'eq)))
                                                (let* ((cyc (first pending))
                                                       (old-src (car cyc)))
                                                  (format out "    movq ~A, %rax~%" old-src)
                                                  (setf (car cyc) "%rax"))))))
                               (dolist (gl gp-loads)
                                 (if (eq (first gl) :mem)
                                     (format out "    movq ~A, %rax~%    movq ~D(%rax), ~A~%"
                                             (call-arg-ref (second gl)) (third gl) (fourth gl))
                                     (let ((src-ref (call-arg-ref (second gl)))
                                           (dst-reg (third gl)))
                                       (unless (string= src-ref dst-reg)
                                         (format out "    movq ~A, ~A~%" src-ref dst-reg))))))
                           (dolist (xm save-xmms)
                             (format out "    ~A ~A, ~D(%rbp)~%"
                                     (if (= (third xm) 16) "movupd" "movsd") (second xm) (fourth xm)))
                           (funcall invoke-fn xmm-idx)
                           (dolist (xm save-xmms)
                             (format out "    ~A ~D(%rbp), ~A~%"
                                     (if (= (third xm) 16) "movupd" "movsd") (fourth xm) (second xm)))
                           (dolist (sg restore-scratches)
                             (format out "    movq ~D(%rbp), ~A~%" (fourth sg) (second sg)))
                           (when (> total-stack 0)
                             (format out "    addq $~D, %rsp~%" total-stack))))))
              ;; Function prologue (frameless for pure leaf functions with zero stack slots)
              (unless static-p
                (format out ".globl ~A~%" fn-name))
              (format out ".type ~A, @function~%" fn-name)
              (format out ".p2align 6~%")
              (format out "~A:~%" fn-name)
              (unless frameless-p
                (format out "    pushq %rbp~%")
                (format out "    movq %rsp, %rbp~%")
                (format out "    subq $~D, %rsp~%" frame-bytes))
              ;; Save allocated callee-saved GPRs
              (dolist (cs used-callees)
                (format out "    movq ~A, ~D(%rbp)~%" (second cs) (fourth cs)))
              ;; Save SysV AMD64 GP (%rdi..%r9) & XMM (%xmm0..%xmm7) arg regs into 176B reg_save_area
              (when va-save-off
                (loop for areg in *sysv-arg-regs*
                      for off from va-save-off by 8
                      do (format out "    movq ~A, ~D(%rbp)~%" areg off))
                (loop for xreg in *sysv-xmm-regs*
                      for off from (+ va-save-off 48) by 16
                      do (format out "    movaps ~A, ~D(%rbp)~%" xreg off)))
              ;; Save hidden sret pointer if returning >16B aggregate
              (when fn-sret-p
                (format out "    movq %rdi, ~D(%rbp)~%" sret-off))
              ;; Save GP register params (0..5), XMM register params (0..7), aggregate params, and stack params
              (let ((gp-idx (if fn-sret-p 1 0)) (xmm-idx 0) (stk-idx 0)
                    (gp-param-moves '()) (stk-gp-moves '()))
                (loop for p in params
                      for idx from 0
                      for pty = (when (and fn-param-tys (< idx (length fn-param-tys)))
                                  (nth idx fn-param-tys))
                      for vreg = (var-to-reg p)
                      for ps = (slot-ref vreg)
                      do (cond
                           ((or (type-aggregate-p pty) (type-f80-p pty))
                            (let* ((roff    (gethash vreg reg-offs))
                                   (psz     (max 1 (type-size pty (mod-env-structs me))))
                                   (pal     (type-align pty (mod-env-structs me)))
                                   (classes (if (type-f80-p pty) '(:memory)
                                                (classify-sysv-aggregate pty (mod-env-structs me))))
                                   (need-gp (count :integer classes))
                                   (need-fp (count :sse classes)))
                              ;; Initialize param slot with address of its local stack copy
                              (format out "    leaq ~D(%rbp), %rax~%    movq %rax, ~A~%" roff ps)
                              (if (or (equal classes '(:memory))
                                      (> (+ gp-idx need-gp) 6)
                                      (> (+ xmm-idx need-fp) 8))
                                  (let ((nwords (ceiling psz 8)))
                                    (when (and (>= pal 16) (oddp stk-idx)) (incf stk-idx))
                                    (dotimes (wi nwords)
                                      (format out "    movq ~D(%rbp), %rax~%    movq %rax, ~D(%rbp)~%"
                                              (+ 16 (* 8 (+ stk-idx wi))) (+ roff (* 8 wi))))
                                    (incf stk-idx nwords))
                                  (loop for cls in classes
                                        for wi from 0
                                        for boff = (* 8 wi)
                                        for dest-off = (+ roff boff)
                                        do (if (eq cls :sse)
                                               (progn
                                                 (format out "    ~A ~A, ~D(%rbp)~%"
                                                         (if (<= (- psz boff) 4) "movss" "movsd")
                                                         (nth xmm-idx *sysv-xmm-regs*) dest-off)
                                                 (incf xmm-idx))
                                               (progn
                                                 (format out "    movq ~A, ~D(%rbp)~%"
                                                         (nth gp-idx *sysv-arg-regs*) dest-off)
                                                 (incf gp-idx)))))))
                           ((type-f32-p pty)
                            (if (< xmm-idx 8)
                                (progn
                                  (format out "    movss ~A, ~A~%" (nth xmm-idx *sysv-xmm-regs*) ps)
                                  (incf xmm-idx))
                                (progn
                                  (format out "    movss ~D(%rbp), %xmm0~%    movss %xmm0, ~A~%"
                                          (+ 16 (* 8 stk-idx)) ps)
                                  (incf stk-idx))))
                           ((type-f64-p pty)
                            (if (< xmm-idx 8)
                                (progn
                                  (format out "    movsd ~A, ~A~%" (nth xmm-idx *sysv-xmm-regs*) ps)
                                  (incf xmm-idx))
                                (progn
                                  (format out "    movsd ~D(%rbp), %xmm0~%    movsd %xmm0, ~A~%"
                                          (+ 16 (* 8 stk-idx)) ps)
                                  (incf stk-idx))))
                           (t
                            (if (< gp-idx 6)
                                (let ((areg (nth gp-idx *sysv-arg-regs*)))
                                  (unless (string= areg ps)
                                    (push (cons areg ps) gp-param-moves))
                                  (incf gp-idx))
                                (progn
                                  (push (cons (+ 16 (* 8 stk-idx)) ps) stk-gp-moves)
                                  (incf stk-idx))))))
                ;; Parallel cycle-safe lowering of GP register parameter copies (%rax is free)
                (let ((pending (nreverse gp-param-moves)))
                  (loop while pending
                        do (let ((ready (find-if
                                         (lambda (mv)
                                           (not (some (lambda (other)
                                                        (and (not (eq other mv))
                                                             (string= (car other) (cdr mv))))
                                                      pending)))
                                         pending)))
                             (if ready
                                 (progn
                                   (format out "    movq ~A, ~A~%" (car ready) (cdr ready))
                                   (setf pending (remove ready pending :test #'eq)))
                                 ;; Break cycle via %rax
                                 (let* ((cyc (first pending))
                                        (old-src (car cyc)))
                                   (format out "    movq ~A, %rax~%" old-src)
                                   (setf (car cyc) "%rax"))))))
                (dolist (sm (nreverse stk-gp-moves))
                  (format out "    movq ~D(%rbp), %rax~%    movq %rax, ~A~%" (car sm) (cdr sm))))
              ;; Stanzas (with :soft meter pad elision & single-use cmp+br macro-fusion)
              (let ((reg-reads (count-fn-reg-reads stanzas))
                    (soft-p    (eq *meter-mode* :soft)))
                (dolist (stz stanzas)
                  (let* ((sname (second stz))
                         (lines (third stz))
                         (line-labels (fourth stz))
                         (flat  '())
                         (fused-br nil))
                    (loop for ln in lines
                          for l-idx from 0
                          do (let ((blbl (cdr (assoc l-idx line-labels))))
                               (when blbl
                                 (push (cons :label (asm-label fn-name blbl)) flat)))
                             (push (cons :rhyme (second ln)) flat)
                             (dolist (op (cddr ln))
                               (push (cons :op op) flat)))
                    (setf flat (nreverse flat))
                    (format out ".p2align 6~%")
                    (unless line-labels
                      (format out ".L_~A:~%" sname))
                    (loop for tail on flat
                          for item = (car tail)
                          do (cond
                               ((eq (car item) :label)
                                (format out "~A:~%" (cdr item)))
                               ((eq (car item) :rhyme)
                                (format out "    # rhyme: ~A~%" (cdr item)))
                               (t
                                (let ((op (cdr item)))
                                  (cond
                                    ((and soft-p (pad-op-p op)) nil)
                                    ((and fused-br (eq op fused-br))
                                     (setf fused-br nil))
                                    (t
                                     (ecase (car op)
                                       (sched-op
                                        (let ((kind (second op))
                                              (dst  (third op))
                                              (args (cdddr op)))
                                          (ecase kind
                                            (:pad-alu
                                             (format out "    xorl %r11d, %r11d~%"))
                                            ((:pad-mem-mid :pad-mem-rhyme)
                                             (format out "    imull $1, %r11d, %r11d~%"))
                               (:mov
                                (let ((src (first args))
                                      (dxmm (gethash dst xmm-alloc))
                                      (sxmm (and (reg-operand-p (first args)) (gethash (first args) xmm-alloc))))
                                  (cond
                                    (dxmm
                                     (cond
                                       ((integerp src)
                                        (cond
                                          ((zerop src)
                                           (format out "    xorpd ~A, ~A~%" (car dxmm) (car dxmm)))
                                          ((= (cdr dxmm) 4)
                                           (format out "    movl $0x~X, %eax~%    movd %eax, ~A~%"
                                                   (logand src #xFFFFFFFF) (car dxmm)))
                                          (t
                                           (emit-load-64 src "%rax")
                                           (format out "    movq %rax, ~A~%" (car dxmm)))))
                                       (sxmm
                                        (unless (string= (car sxmm) (car dxmm))
                                          (format out "    movsd ~A, ~A~%" (car sxmm) (car dxmm))))
                                       ((gethash src reg-alloc)
                                        (format out "    movq ~A, ~A~%" (slot-ref src) (car dxmm)))
                                       (t
                                        (format out "    ~A ~A, ~A~%"
                                                (if (= (cdr dxmm) 4) "movss" "movsd")
                                                (slot-ref src) (car dxmm)))))
                                    (sxmm
                                     (if (gethash dst reg-alloc)
                                         (format out "    movq ~A, ~A~%" (car sxmm) (slot-ref dst))
                                         (format out "    ~A ~A, ~A~%"
                                                 (if (= (cdr sxmm) 4) "movss" "movsd")
                                                 (car sxmm) (slot-ref dst))))
                                    ((integerp src)
                                     (if (and (>= src (- #x80000000)) (<= src #x7FFFFFFF))
                                         (format out "    movq $~D, ~A~%" src (slot-ref dst))
                                         (progn
                                           (format out "    movabsq $0x~X, %rax~%" (logand src #xFFFFFFFFFFFFFFFF))
                                           (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                                    (t
                                     (let ((sr (slot-ref src))
                                           (dr (slot-ref dst)))
                                       (cond
                                         ((string= sr dr) nil)
                                         ((or (gethash src reg-alloc) (gethash dst reg-alloc))
                                          (format out "    movq ~A, ~A~%" sr dr))
                                         (t
                                          (format out "    movq ~A, %rax~%" sr)
                                          (format out "    movq %rax, ~A~%" dr))))))))
                               (:select
                                (let ((cnd (first args))
                                      (tv  (second args))
                                      (fv  (third args)))
                                  (if (and (gethash dst reg-alloc)
                                           (not (same-gpr-p dst cnd))
                                           (not (same-gpr-p dst tv)))
                                      (let ((dreg (slot-ref dst))
                                            (treg (if (gethash tv reg-alloc)
                                                      (slot-ref tv)
                                                      (progn (emit-load-64 tv "%rcx") "%rcx"))))
                                        (unless (same-gpr-p dst fv)
                                          (emit-load-64 fv dreg))
                                        (if (gethash cnd reg-alloc)
                                            (format out "    testq ~A, ~A~%" (slot-ref cnd) (slot-ref cnd))
                                            (progn
                                              (emit-load-64 cnd "%rax")
                                              (format out "    testq %rax, %rax~%")))
                                        (format out "    cmovneq ~A, ~A~%" treg dreg))
                                      (progn
                                        (emit-load-64 fv "%rax")
                                        (emit-load-64 tv "%rcx")
                                        (emit-load-64 cnd "%rdx")
                                        (format out "    testq %rdx, %rdx~%    cmovneq %rcx, %rax~%    movq %rax, ~A~%"
                                                (slot-ref dst))))))
                               (:cast
                                (let ((src (first args))
                                      (sw  (second args))
                                      (ss  (third args))
                                      (dw  (fourth args))
                                      (ds  (fifth args)))
                                  (cond
                                    ((and (gethash dst reg-alloc) (= dw 1) (= ds 0))
                                     (format out "    movzbl ~A, ~A~%" (slot-ref-8 src) (slot-ref-32 dst)))
                                    ((and (gethash dst reg-alloc) (= dw 1) (= ds 1))
                                     (format out "    movsbq ~A, ~A~%" (slot-ref-8 src) (slot-ref dst)))
                                    ((and (gethash dst reg-alloc) (= dw 2) (= ds 0))
                                     (format out "    movzwl ~A, ~A~%" (slot-ref-16 src) (slot-ref-32 dst)))
                                    ((and (gethash dst reg-alloc) (= dw 2) (= ds 1))
                                     (format out "    movswq ~A, ~A~%" (slot-ref-16 src) (slot-ref dst)))
                                    ((and (gethash dst reg-alloc) (= dw 4) (= ds 0))
                                     (format out "    movl ~A, ~A~%" (slot-ref-32 src) (slot-ref-32 dst)))
                                    ((and (gethash dst reg-alloc) (= dw 4) (= ds 1))
                                     (format out "    movslq ~A, ~A~%" (slot-ref-32 src) (slot-ref dst)))
                                    ((and (gethash dst reg-alloc) (= dw 8) (= sw 1) (= ss 0))
                                     (format out "    movzbl ~A, ~A~%" (slot-ref-8 src) (slot-ref-32 dst)))
                                    ((and (gethash dst reg-alloc) (= dw 8) (= sw 1) (= ss 1))
                                     (format out "    movsbq ~A, ~A~%" (slot-ref-8 src) (slot-ref dst)))
                                    ((and (gethash dst reg-alloc) (= dw 8) (= sw 2) (= ss 0))
                                     (format out "    movzwl ~A, ~A~%" (slot-ref-16 src) (slot-ref-32 dst)))
                                    ((and (gethash dst reg-alloc) (= dw 8) (= sw 2) (= ss 1))
                                     (format out "    movswq ~A, ~A~%" (slot-ref-16 src) (slot-ref dst)))
                                    ((and (gethash dst reg-alloc) (= dw 8) (= sw 4) (= ss 1))
                                     (format out "    movslq ~A, ~A~%" (slot-ref-32 src) (slot-ref dst)))
                                    ((and (gethash dst reg-alloc) (= dw 8) (= sw 4) (= ss 0))
                                     (format out "    movl ~A, ~A~%" (slot-ref-32 src) (slot-ref-32 dst)))
                                    ((and (gethash dst reg-alloc) (= dw 8) (= sw 8))
                                     (unless (same-gpr-p dst src)
                                       (format out "    movq ~A, ~A~%" (slot-ref src) (slot-ref dst))))
                                    (t
                                     (format out "    movq ~A, %rax~%" (slot-ref src))
                                     (cond
                                       ((= dw 1)
                                        (format out "    ~A %al, %eax~%" (if (= ds 1) "movsbl" "movzbl"))
                                        (when (= ds 1) (format out "    movslq %eax, %rax~%")))
                                       ((= dw 2)
                                        (format out "    ~A %ax, %eax~%" (if (= ds 1) "movswl" "movzwl"))
                                        (when (= ds 1) (format out "    movslq %eax, %rax~%")))
                                       ((= dw 4)
                                        (if (= ds 1)
                                            (format out "    movslq %eax, %rax~%")
                                            (format out "    movl %eax, %eax~%")))
                                       ((= dw 8)
                                        (cond
                                          ((and (= sw 1) (= ss 1))
                                           (format out "    movsbq %al, %rax~%"))
                                          ((and (= sw 1) (= ss 0))
                                           (format out "    movzbq %al, %rax~%"))
                                          ((and (= sw 2) (= ss 1))
                                           (format out "    movswq %ax, %rax~%"))
                                          ((and (= sw 2) (= ss 0))
                                           (format out "    movzwq %ax, %rax~%"))
                                          ((and (= sw 4) (= ss 1))
                                           (format out "    movslq %eax, %rax~%"))
                                          ((and (= sw 4) (= ss 0))
                                           (format out "    movl %eax, %eax~%")))))
                                     (format out "    movq %rax, ~A~%" (slot-ref dst))))))
                               (:add-off
                                (if (and (gethash dst reg-alloc)
                                         (gethash (first args) reg-alloc)
                                         (imm32-p (second args)))
                                    (format out "    leaq ~D(~A), ~A~%"
                                            (second args) (slot-ref (first args)) (slot-ref dst))
                                    (format out "    movq ~A, %rax~%    addq $~D, %rax~%    movq %rax, ~A~%"
                                            (slot-ref (first args)) (second args) (slot-ref dst))))
                               (:lea-local
                                (let ((reg-off (or (gethash (first args) reg-offs)
                                                   (gethash (first args) slots))))
                                  (if (gethash dst reg-alloc)
                                      (format out "    leaq ~D(%rbp), ~A~%" reg-off (slot-ref dst))
                                      (progn
                                        (format out "    leaq ~D(%rbp), %rax~%" reg-off)
                                        (format out "    movq %rax, ~A~%" (slot-ref dst))))))
                               (:lea-global
                                (let ((dreg (if (gethash dst reg-alloc) (slot-ref dst) "%rax")))
                                  (if (pic-got-sym-p (first args))
                                      (format out "    movq ~A@GOTPCREL(%rip), ~A~%" (first args) dreg)
                                      (format out "    leaq ~A(%rip), ~A~%" (first args) dreg))
                                  (unless (gethash dst reg-alloc)
                                    (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                               (:lea-fn
                                (let ((dreg (if (gethash dst reg-alloc) (slot-ref dst) "%rax")))
                                  (if (pic-got-fn-p (first args))
                                      (format out "    movq ~A@GOTPCREL(%rip), ~A~%" (first args) dreg)
                                      (format out "    leaq ~A(%rip), ~A~%" (first args) dreg))
                                  (unless (gethash dst reg-alloc)
                                    (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                               (:lea-str
                                (if (gethash dst reg-alloc)
                                    (format out "    leaq ~A(%rip), ~A~%" (first args) (slot-ref dst))
                                    (progn
                                      (format out "    leaq ~A(%rip), %rax~%" (first args))
                                      (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                               (:neg
                                (if (gethash dst reg-alloc)
                                    (if (eql (second args) 8)
                                        (progn
                                          (unless (same-gpr-p dst (first args))
                                            (emit-load-64 (first args) (slot-ref dst)))
                                          (format out "    negq ~A~%" (slot-ref dst)))
                                        (progn
                                          (unless (same-gpr-p dst (first args))
                                            (emit-load-32 (first args) (slot-ref-32 dst)))
                                          (format out "    negl ~A~%" (slot-ref-32 dst))))
                                    (if (eql (second args) 8)
                                        (progn
                                          (emit-load-64 (first args) "%rax")
                                          (format out "    negq %rax~%    movq %rax, ~A~%" (slot-ref dst)))
                                        (progn
                                          (emit-load-32 (first args) "%eax")
                                          (format out "    negl %eax~%    movq %rax, ~A~%" (slot-ref dst))))))
                               (:bitnot
                                (if (gethash dst reg-alloc)
                                    (if (eql (second args) 8)
                                        (progn
                                          (unless (same-gpr-p dst (first args))
                                            (emit-load-64 (first args) (slot-ref dst)))
                                          (format out "    notq ~A~%" (slot-ref dst)))
                                        (progn
                                          (unless (same-gpr-p dst (first args))
                                            (emit-load-32 (first args) (slot-ref-32 dst)))
                                          (format out "    notl ~A~%" (slot-ref-32 dst))))
                                    (if (eql (second args) 8)
                                        (progn
                                          (emit-load-64 (first args) "%rax")
                                          (format out "    notq %rax~%    movq %rax, ~A~%" (slot-ref dst)))
                                        (progn
                                          (emit-load-32 (first args) "%eax")
                                          (format out "    notl %eax~%    movq %rax, ~A~%" (slot-ref dst))))))
                               (:bswap64
                                (emit-load-64 (first args) "%rax")
                                (format out "    bswapq %rax~%    movq %rax, ~A~%" (slot-ref dst)))
                               (:fneg
                                (let ((w (or (second args) 8)))
                                  (if (= w 4)
                                      (format out "    movss ~A, %xmm0~%    xorps .L_f32_sign(%rip), %xmm0~%    movss %xmm0, ~A~%"
                                              (slot-ref (first args)) (slot-ref dst))
                                      (format out "    movsd ~A, %xmm0~%    xorpd .L_f64_sign(%rip), %xmm0~%    movsd %xmm0, ~A~%"
                                              (slot-ref (first args)) (slot-ref dst)))))
                               ((:fadd :fsub :fmul :fdiv)
                                (let* ((a    (first args))
                                       (b    (second args))
                                       (w    (or (third args) 8))
                                       (sfx  (if (= w 4) "ss" "sd"))
                                       (mnem (ecase kind (:fadd "add") (:fsub "sub") (:fmul "mul") (:fdiv "div")))
                                       (dxmm (gethash dst xmm-alloc)))
                                  (cond
                                    ((and dxmm (same-xmm-p dst a))
                                     (format out "    ~A~A ~A, ~A~%" mnem sfx (slot-ref b) (car dxmm)))
                                    ((and dxmm (member kind '(:fadd :fmul) :test #'eq) (same-xmm-p dst b))
                                     (format out "    ~A~A ~A, ~A~%" mnem sfx (slot-ref a) (car dxmm)))
                                    ((and dxmm (not (same-xmm-p dst b)))
                                     (format out "    mov~A ~A, ~A~%    ~A~A ~A, ~A~%"
                                             sfx (slot-ref a) (car dxmm)
                                             mnem sfx (slot-ref b) (car dxmm)))
                                    (t
                                     (format out "    mov~A ~A, %xmm0~%    ~A~A ~A, %xmm0~%    mov~A %xmm0, ~A~%"
                                             sfx (slot-ref a)
                                             mnem sfx (slot-ref b)
                                             sfx (slot-ref dst))))))
                               (:vbroadcast-f64
                                (let* ((src  (first args))
                                       (dxmm (gethash dst xmm-alloc)))
                                  (if dxmm
                                      (progn
                                        (unless (same-xmm-p dst src)
                                          (format out "    movsd ~A, ~A~%" (slot-ref src) (car dxmm)))
                                        (format out "    unpcklpd ~A, ~A~%" (car dxmm) (car dxmm)))
                                      (format out "    movsd ~A, %xmm0~%    unpcklpd %xmm0, %xmm0~%    movupd %xmm0, ~A~%"
                                              (slot-ref src) (slot-ref dst)))))
                               ((:vadd-f64 :vsub-f64 :vmul-f64)
                                (let* ((a    (first args))
                                       (b    (second args))
                                       (mnem (ecase kind (:vadd-f64 "addpd") (:vsub-f64 "subpd") (:vmul-f64 "mulpd")))
                                       (dxmm (gethash dst xmm-alloc))
                                       (axmm (gethash a xmm-alloc))
                                       (bxmm (gethash b xmm-alloc))
                                       (aref (if axmm (car axmm) (slot-ref a)))
                                       (bref (if bxmm (car bxmm) (slot-ref b))))
                                  (cond
                                    ((and dxmm (same-xmm-p dst a) bxmm)
                                     (format out "    ~A ~A, ~A~%" mnem bref (car dxmm)))
                                    ((and dxmm (member kind '(:vadd-f64 :vmul-f64) :test #'eq) (same-xmm-p dst b) axmm)
                                     (format out "    ~A ~A, ~A~%" mnem aref (car dxmm)))
                                    ((and dxmm (not (same-xmm-p dst b)) bxmm)
                                     (format out "    ~A ~A, ~A~%    ~A ~A, ~A~%"
                                             (if axmm "movapd" "movupd") aref (car dxmm)
                                             mnem bref (car dxmm)))
                                    (t
                                     (format out "    ~A ~A, %xmm0~%    ~A ~A, %xmm1~%    ~A %xmm1, %xmm0~%    ~A %xmm0, ~A~%"
                                             (if axmm "movapd" "movupd") aref
                                             (if bxmm "movapd" "movupd") bref
                                             mnem
                                             (if dxmm "movapd" "movupd") (if dxmm (car dxmm) (slot-ref dst)))))))
                               (:vload-idx-f64
                                (let* ((base (first args)) (idx (second args))
                                       (idx-w (or (third args) 4))
                                       (idx-sgn (or (fourth args) 1))
                                       (addr-expr (resolve-sib-addr base idx 8 idx-w idx-sgn))
                                       (dxmm (gethash dst xmm-alloc)))
                                  (if dxmm
                                      (format out "    movupd ~A, ~A~%" addr-expr (car dxmm))
                                      (format out "    movupd ~A, %xmm0~%    movupd %xmm0, ~A~%"
                                              addr-expr (slot-ref dst)))))
                               (:vstore-idx-f64
                                (let* ((base (first args)) (idx (second args))
                                       (idx-w (or (third args) 4))
                                       (idx-sgn (or (fourth args) 1))
                                       (addr-expr (resolve-sib-addr base idx 8 idx-w idx-sgn))
                                       (vxmm (gethash dst xmm-alloc)))
                                  (if vxmm
                                      (format out "    movupd ~A, ~A~%" (car vxmm) addr-expr)
                                      (format out "    movupd ~A, %xmm0~%    movupd %xmm0, ~A~%"
                                              (slot-ref dst) addr-expr))))
                               (:fcmp
                                (let* ((pred (first args))
                                       (lhs  (second args))
                                       (rhs  (third args))
                                       (w    (or (fourth args) 8))
                                       (sfx  (if (= w 4) "ss" "sd")))
                                  (format out "    mov~A ~A, %xmm0~%    mov~A ~A, %xmm1~%"
                                          sfx (slot-ref lhs) sfx (slot-ref rhs))
                                  (ecase pred
                                    (:eq
                                     (format out "    ucomi~A %xmm1, %xmm0~%    sete %al~%    setnp %cl~%    andb %cl, %al~%    movzbl %al, %eax~%    movq %rax, ~A~%"
                                             sfx (slot-ref dst)))
                                    (:ne
                                     (format out "    ucomi~A %xmm1, %xmm0~%    setne %al~%    setp %cl~%    orb %cl, %al~%    movzbl %al, %eax~%    movq %rax, ~A~%"
                                             sfx (slot-ref dst)))
                                    (:gt
                                     (format out "    ucomi~A %xmm1, %xmm0~%    seta %al~%    movzbl %al, %eax~%    movq %rax, ~A~%"
                                             sfx (slot-ref dst)))
                                    (:ge
                                     (format out "    ucomi~A %xmm1, %xmm0~%    setae %al~%    movzbl %al, %eax~%    movq %rax, ~A~%"
                                             sfx (slot-ref dst)))
                                    (:lt
                                     (format out "    ucomi~A %xmm0, %xmm1~%    seta %al~%    movzbl %al, %eax~%    movq %rax, ~A~%"
                                             sfx (slot-ref dst)))
                                    (:le
                                     (format out "    ucomi~A %xmm0, %xmm1~%    setae %al~%    movzbl %al, %eax~%    movq %rax, ~A~%"
                                             sfx (slot-ref dst))))))
                               (:fcvt
                                (let ((src (first args))
                                      (ckind (second args)))
                                  (ecase ckind
                                    (:f32-to-f64
                                     (format out "    cvtss2sd ~A, %xmm0~%    movsd %xmm0, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:f64-to-f32
                                     (format out "    cvtsd2ss ~A, %xmm0~%    movss %xmm0, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:i32-to-f32
                                     (format out "    movl ~A, %eax~%    cvtsi2ssl %eax, %xmm0~%    movss %xmm0, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:i32-to-f64
                                     (format out "    movl ~A, %eax~%    cvtsi2sdl %eax, %xmm0~%    movsd %xmm0, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:u32-to-f32
                                     (format out "    movl ~A, %eax~%    cvtsi2ssq %rax, %xmm0~%    movss %xmm0, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:u32-to-f64
                                     (format out "    movl ~A, %eax~%    cvtsi2sdq %rax, %xmm0~%    movsd %xmm0, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:i64-to-f32
                                     (format out "    movq ~A, %rax~%    cvtsi2ssq %rax, %xmm0~%    movss %xmm0, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:i64-to-f64
                                     (format out "    movq ~A, %rax~%    cvtsi2sdq %rax, %xmm0~%    movsd %xmm0, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    ((:u64-to-f32 :u64-to-f64)
                                     (let ((id (incf fcvt-lbl-idx))
                                           (sfx (if (eq ckind :u64-to-f32) "ss" "sd")))
                                       (format out "    movq ~A, %rax~%    testq %rax, %rax~%    js .L_u2f_hi_~A_~D~%"
                                               (slot-ref src) fn-name id)
                                       (format out "    cvtsi2~Aq %rax, %xmm0~%    jmp .L_u2f_done_~A_~D~%"
                                               sfx fn-name id)
                                       (format out ".L_u2f_hi_~A_~D:~%    movq %rax, %rdx~%    shrq $1, %rax~%    andl $1, %edx~%    orq %rdx, %rax~%"
                                               fn-name id)
                                       (format out "    cvtsi2~Aq %rax, %xmm0~%    add~A %xmm0, %xmm0~%" sfx sfx)
                                       (format out ".L_u2f_done_~A_~D:~%    mov~A %xmm0, ~A~%"
                                               fn-name id sfx (slot-ref dst))))
                                    (:f32-to-i32
                                     (format out "    cvttss2sil ~A, %eax~%    movslq %eax, %rax~%    movq %rax, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:f64-to-i32
                                     (format out "    cvttsd2sil ~A, %eax~%    movslq %eax, %rax~%    movq %rax, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:f32-to-u32
                                     (format out "    cvttss2siq ~A, %rax~%    movl %eax, %eax~%    movq %rax, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:f64-to-u32
                                     (format out "    cvttsd2siq ~A, %rax~%    movl %eax, %eax~%    movq %rax, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:f32-to-i64
                                     (format out "    cvttss2siq ~A, %rax~%    movq %rax, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    (:f64-to-i64
                                     (format out "    cvttsd2siq ~A, %rax~%    movq %rax, ~A~%"
                                             (slot-ref src) (slot-ref dst)))
                                    ((:f32-to-u64 :f64-to-u64)
                                     (let ((id (incf fcvt-lbl-idx))
                                           (sfx (if (eq ckind :f32-to-u64) "ss" "sd"))
                                           (lbl (if (eq ckind :f32-to-u64) ".L_f32_2p63" ".L_f64_2p63")))
                                       (format out "    mov~A ~A, %xmm0~%    mov~A ~A(%rip), %xmm1~%    ucomi~A %xmm1, %xmm0~%    jae .L_f2u_hi_~A_~D~%"
                                               sfx (slot-ref src) sfx lbl sfx fn-name id)
                                       (format out "    cvtt~A2siq %xmm0, %rax~%    jmp .L_f2u_done_~A_~D~%"
                                               sfx fn-name id)
                                       (format out ".L_f2u_hi_~A_~D:~%    sub~A %xmm1, %xmm0~%    cvtt~A2siq %xmm0, %rax~%    movabsq $0x8000000000000000, %rcx~%    xorq %rcx, %rax~%"
                                               fn-name id sfx sfx)
                                       (format out ".L_f2u_done_~A_~D:~%    movq %rax, ~A~%"
                                               fn-name id (slot-ref dst)))))))
                               (:add
                                (let* ((a (first args))
                                       (b (second args))
                                       (w (or (third args) 4))
                                       (dst-gpr (gethash dst reg-alloc)))
                                  (cond
                                    ;; 3-operand leal/leaq for non-destructive GPR add (1 insn instead of mov+add)
                                    ((and dst-gpr
                                          (not (same-gpr-p dst a))
                                          (not (same-gpr-p dst b))
                                          (reg-operand-p a) (gethash a reg-alloc)
                                          (reg-operand-p b) (gethash b reg-alloc))
                                     (if (eql w 8)
                                         (format out "    leaq (~A,~A,1), ~A~%" (slot-ref a) (slot-ref b) (slot-ref dst))
                                         (format out "    leal (~A,~A,1), ~A~%" (slot-ref a) (slot-ref b) (slot-ref-32 dst))))
                                    ((and dst-gpr
                                          (not (same-gpr-p dst a))
                                          (reg-operand-p a) (gethash a reg-alloc)
                                          (integerp b)
                                          (imm32-p (if (eql w 8) b (opt-mask-s 4 b))))
                                     (if (eql w 8)
                                         (format out "    leaq ~D(~A), ~A~%" b (slot-ref a) (slot-ref dst))
                                         (format out "    leal ~D(~A), ~A~%" (opt-mask-s 4 b) (slot-ref a) (slot-ref-32 dst))))
                                    ((and dst-gpr
                                          (not (same-gpr-p dst b))
                                          (reg-operand-p b) (gethash b reg-alloc)
                                          (integerp a)
                                          (imm32-p (if (eql w 8) a (opt-mask-s 4 a))))
                                     (if (eql w 8)
                                         (format out "    leaq ~D(~A), ~A~%" a (slot-ref b) (slot-ref dst))
                                         (format out "    leal ~D(~A), ~A~%" (opt-mask-s 4 a) (slot-ref b) (slot-ref-32 dst))))
                                    (t
                                     (emit-alu-binop "addl" "addq" t dst a b w)))))
                               (:sub
                                (emit-alu-binop "subl" "subq" nil dst (first args) (second args) (third args)))
                               (:mul
                                (let ((a (first args)) (b (second args)) (w (third args)))
                                  (if (eql w 8)
                                      (cond
                                        ((and (gethash dst reg-alloc) (reg-operand-p a) (imm32-p b))
                                         (format out "    imulq $~D, ~A, ~A~%" b (slot-ref a) (slot-ref dst)))
                                        ((and (gethash dst reg-alloc) (reg-operand-p b) (imm32-p a))
                                         (format out "    imulq $~D, ~A, ~A~%" a (slot-ref b) (slot-ref dst)))
                                        ((and (same-gpr-p dst a) (reg-operand-p b))
                                         (format out "    imulq ~A, ~A~%" (slot-ref b) (slot-ref dst)))
                                        ((and (same-gpr-p dst b) (reg-operand-p a))
                                         (format out "    imulq ~A, ~A~%" (slot-ref a) (slot-ref dst)))
                                        ((and (gethash dst reg-alloc) (not (same-gpr-p dst b)) (reg-operand-p b))
                                         (emit-load-64 a (slot-ref dst))
                                         (format out "    imulq ~A, ~A~%" (slot-ref b) (slot-ref dst)))
                                        (t
                                         (emit-load-64 a "%rax")
                                         (emit-load-64 b "%rcx")
                                         (format out "    imulq %rcx, %rax~%    movq %rax, ~A~%" (slot-ref dst))))
                                      (cond
                                        ((and (gethash dst reg-alloc) (reg-operand-p a) (integerp b))
                                         (let* ((u (logand b #xFFFFFFFF))
                                                (sb (if (>= u #x80000000) (- u #x100000000) u)))
                                           (format out "    imull $~D, ~A, ~A~%" sb (slot-ref-32 a) (slot-ref-32 dst))))
                                        ((and (gethash dst reg-alloc) (reg-operand-p b) (integerp a))
                                         (let* ((u (logand a #xFFFFFFFF))
                                                (sa (if (>= u #x80000000) (- u #x100000000) u)))
                                           (format out "    imull $~D, ~A, ~A~%" sa (slot-ref-32 b) (slot-ref-32 dst))))
                                        ((and (same-gpr-p dst a) (reg-operand-p b))
                                         (format out "    imull ~A, ~A~%" (slot-ref-32 b) (slot-ref-32 dst)))
                                        ((and (same-gpr-p dst b) (reg-operand-p a))
                                         (format out "    imull ~A, ~A~%" (slot-ref-32 a) (slot-ref-32 dst)))
                                        ((and (gethash dst reg-alloc) (not (same-gpr-p dst b)) (reg-operand-p b))
                                         (emit-load-32 a (slot-ref-32 dst))
                                         (format out "    imull ~A, ~A~%" (slot-ref-32 b) (slot-ref-32 dst)))
                                        (t
                                         (emit-load-32 a "%eax")
                                         (emit-load-32 b "%ecx")
                                         (format out "    imull %ecx, %eax~%    movq %rax, ~A~%" (slot-ref dst)))))))
                               (:div
                                (let ((w   (or (third args) 4))
                                      (sgn (if (fourth args) (fourth args) 1)))
                                  (if (= w 8)
                                      (progn
                                        (emit-load-64 (first args) "%rax")
                                        (emit-load-64 (second args) "%rcx")
                                        (if (= sgn 1)
                                            (format out "    cqto~%    idivq %rcx~%")
                                            (format out "    xorq %rdx, %rdx~%    divq %rcx~%"))
                                        (format out "    movq %rax, ~A~%" (slot-ref dst)))
                                      (progn
                                        (emit-load-32 (first args) "%eax")
                                        (emit-load-32 (second args) "%ecx")
                                        (if (= sgn 1)
                                            (format out "    cltd~%    idivl %ecx~%")
                                            (format out "    xorl %edx, %edx~%    divl %ecx~%"))
                                        (format out "    movq %rax, ~A~%" (slot-ref dst))))))
                               (:mod
                                (let ((w   (or (third args) 4))
                                      (sgn (if (fourth args) (fourth args) 1)))
                                  (if (= w 8)
                                      (progn
                                        (emit-load-64 (first args) "%rax")
                                        (emit-load-64 (second args) "%rcx")
                                        (if (= sgn 1)
                                            (format out "    cqto~%    idivq %rcx~%")
                                            (format out "    xorq %rdx, %rdx~%    divq %rcx~%"))
                                        (format out "    movq %rdx, ~A~%" (slot-ref dst)))
                                      (progn
                                        (emit-load-32 (first args) "%eax")
                                        (emit-load-32 (second args) "%ecx")
                                        (if (= sgn 1)
                                            (format out "    cltd~%    idivl %ecx~%")
                                            (format out "    xorl %edx, %edx~%    divl %ecx~%"))
                                        (format out "    movq %rdx, ~A~%" (slot-ref dst))))))
                               (:and
                                (emit-alu-binop "andl" "andq" t dst (first args) (second args) (third args)))
                               (:or
                                (emit-alu-binop "orl" "orq" t dst (first args) (second args) (third args)))
                               (:xor
                                (emit-alu-binop "xorl" "xorq" t dst (first args) (second args) (third args)))
                               (:shl
                                (let ((a (first args)) (b (second args)) (w (or (third args) 4)))
                                  (if (= w 8)
                                      (if (integerp b)
                                          (let ((cnt (logand b 63)))
                                            (cond
                                              ((same-gpr-p dst a)
                                               (unless (zerop cnt) (format out "    shlq $~D, ~A~%" cnt (slot-ref dst))))
                                              ((gethash dst reg-alloc)
                                               (emit-load-64 a (slot-ref dst))
                                               (unless (zerop cnt) (format out "    shlq $~D, ~A~%" cnt (slot-ref dst))))
                                              (t
                                               (emit-load-64 a "%rax")
                                               (unless (zerop cnt) (format out "    shlq $~D, %rax~%" cnt))
                                               (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                                          (progn
                                            (emit-load-64 a "%rax")
                                            (emit-load-32 b "%ecx")
                                            (format out "    shlq %cl, %rax~%    movq %rax, ~A~%" (slot-ref dst))))
                                      (if (integerp b)
                                          (let ((cnt (logand b 31)))
                                            (cond
                                              ((and (same-gpr-p dst a) (> cnt 0))
                                               (format out "    shll $~D, ~A~%" cnt (slot-ref-32 dst)))
                                              ((gethash dst reg-alloc)
                                               (emit-load-32 a (slot-ref-32 dst))
                                               (unless (zerop cnt) (format out "    shll $~D, ~A~%" cnt (slot-ref-32 dst))))
                                              (t
                                               (emit-load-32 a "%eax")
                                               (unless (zerop cnt) (format out "    shll $~D, %eax~%" cnt))
                                               (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                                          (progn
                                            (emit-load-32 a "%eax")
                                            (emit-load-32 b "%ecx")
                                            (format out "    shll %cl, %eax~%    movq %rax, ~A~%" (slot-ref dst)))))))
                               (:shr
                                (let ((a (first args)) (b (second args))
                                      (w   (or (third args) 4))
                                      (sgn (if (fourth args) (fourth args) 0)))
                                  (if (= w 8)
                                      (let ((mnem (if (= sgn 1) "sarq" "shrq")))
                                        (if (integerp b)
                                            (let ((cnt (logand b 63)))
                                              (cond
                                                ((same-gpr-p dst a)
                                                 (unless (zerop cnt) (format out "    ~A $~D, ~A~%" mnem cnt (slot-ref dst))))
                                                ((gethash dst reg-alloc)
                                                 (emit-load-64 a (slot-ref dst))
                                                 (unless (zerop cnt) (format out "    ~A $~D, ~A~%" mnem cnt (slot-ref dst))))
                                                (t
                                                 (emit-load-64 a "%rax")
                                                 (unless (zerop cnt) (format out "    ~A $~D, %rax~%" mnem cnt))
                                                 (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                                            (progn
                                              (emit-load-64 a "%rax")
                                              (emit-load-32 b "%ecx")
                                              (format out "    ~A %cl, %rax~%    movq %rax, ~A~%" mnem (slot-ref dst)))))
                                      (let ((mnem (if (= sgn 1) "sarl" "shrl")))
                                        (if (integerp b)
                                            (let ((cnt (logand b 31)))
                                              (cond
                                                ((and (same-gpr-p dst a) (> cnt 0))
                                                 (format out "    ~A $~D, ~A~%" mnem cnt (slot-ref-32 dst)))
                                                ((gethash dst reg-alloc)
                                                 (emit-load-32 a (slot-ref-32 dst))
                                                 (unless (zerop cnt) (format out "    ~A $~D, ~A~%" mnem cnt (slot-ref-32 dst))))
                                                (t
                                                 (emit-load-32 a "%eax")
                                                 (unless (zerop cnt) (format out "    ~A $~D, %eax~%" mnem cnt))
                                                 (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                                            (progn
                                              (emit-load-32 a "%eax")
                                              (emit-load-32 b "%ecx")
                                              (format out "    ~A %cl, %eax~%    movq %rax, ~A~%" mnem (slot-ref dst))))))))
                               (:rol
                                (let ((a (first args)) (b (second args)) (w (or (third args) 4)))
                                  (if (= w 8)
                                      (if (integerp b)
                                          (let ((cnt (logand b 63)))
                                            (cond
                                              ((same-gpr-p dst a)
                                               (unless (zerop cnt) (format out "    rolq $~D, ~A~%" cnt (slot-ref dst))))
                                              ((gethash dst reg-alloc)
                                               (emit-load-64 a (slot-ref dst))
                                               (unless (zerop cnt) (format out "    rolq $~D, ~A~%" cnt (slot-ref dst))))
                                              (t
                                               (emit-load-64 a "%rax")
                                               (unless (zerop cnt) (format out "    rolq $~D, %rax~%" cnt))
                                               (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                                          (progn
                                            (emit-load-64 a "%rax")
                                            (emit-load-32 b "%ecx")
                                            (format out "    rolq %cl, %rax~%    movq %rax, ~A~%" (slot-ref dst))))
                                      (if (integerp b)
                                          (let ((cnt (logand b 31)))
                                            (cond
                                              ((and (same-gpr-p dst a) (> cnt 0))
                                               (format out "    roll $~D, ~A~%" cnt (slot-ref-32 dst)))
                                              ((gethash dst reg-alloc)
                                               (emit-load-32 a (slot-ref-32 dst))
                                               (unless (zerop cnt) (format out "    roll $~D, ~A~%" cnt (slot-ref-32 dst))))
                                              (t
                                               (emit-load-32 a "%eax")
                                               (unless (zerop cnt) (format out "    roll $~D, %eax~%" cnt))
                                               (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                                          (progn
                                            (emit-load-32 a "%eax")
                                            (emit-load-32 b "%ecx")
                                            (format out "    roll %cl, %eax~%    movq %rax, ~A~%" (slot-ref dst)))))))
                               (:cmp
                                (let* ((pred (first args))
                                       (w    (or (fourth args) 4))
                                       (sgn  (if (fifth args) (= (fifth args) 1) t))
                                       (next-real
                                         (loop for nitem in (cdr tail)
                                               when (eq (car nitem) :label)
                                                 return nil
                                               when (and (eq (car nitem) :op)
                                                         (not (and soft-p (pad-op-p (cdr nitem)))))
                                                 return (cdr nitem)))
                                       (fuse-p
                                         (and next-real
                                              (eq (car next-real) 'sched-term)
                                              (eq (second next-real) 'cfg-br)
                                              (equal (first (cdddr next-real)) dst)
                                              (= (gethash dst reg-reads 0) 1)))
                                       (fuse-sel-p
                                         (and (not fuse-p)
                                              next-real
                                              (eq (car next-real) 'sched-op)
                                              (eq (second next-real) :select)
                                              (equal (fourth next-real) dst)
                                              (= (gethash dst reg-reads 0) 1)
                                              (let ((sdst (third next-real))
                                                    (stv  (fifth next-real)))
                                                (and (gethash sdst reg-alloc)
                                                     (not (same-gpr-p sdst stv)))))))
                                  (cond
                                    (fuse-p
                                     (let ((targs (cdddr next-real)))
                                       (setf fused-br next-real)
                                       (emit-cmp-operands (second args) (third args) w)
                                       (format out "    ~A ~A~%    jmp ~A~%"
                                               (cmp-jcc pred sgn)
                                               (asm-label fn-name (second targs))
                                               (asm-label fn-name (third targs)))))
                                    (fuse-sel-p
                                     (let* ((sdst (third next-real))
                                            (stv  (fifth next-real))
                                            (sfv  (sixth next-real))
                                            (dreg (slot-ref sdst))
                                            (cmov (ecase pred
                                                    (:eq "cmoveq")
                                                    (:ne "cmovneq")
                                                    (:lt (if sgn "cmovlq" "cmovbq"))
                                                    (:le (if sgn "cmovleq" "cmovbeq"))
                                                    (:gt (if sgn "cmovgq" "cmovaq"))
                                                    (:ge (if sgn "cmovgeq" "cmovaeq")))))
                                       (setf fused-br next-real)
                                       (emit-cmp-operands (second args) (third args) w)
                                       (let ((treg (if (gethash stv reg-alloc)
                                                       (slot-ref stv)
                                                       (progn (emit-load-64 stv "%rdx") "%rdx"))))
                                         (unless (same-gpr-p sdst sfv)
                                           (emit-load-64 sfv dreg))
                                         (format out "    ~A ~A, ~A~%" cmov treg dreg))))
                                    (t
                                     (emit-cmp-operands (second args) (third args) w)
                                     (if (gethash dst reg-alloc)
                                         (let ((d8 (slot-ref-8 dst))
                                               (d32 (slot-ref-32 dst)))
                                           (format out "    ~A ~A~%    movzbl ~A, ~A~%"
                                                   (cmp-setcc pred sgn) d8 d8 d32))
                                         (format out "    ~A %al~%    movzbl %al, %eax~%    movq %rax, ~A~%"
                                                 (cmp-setcc pred sgn) (slot-ref dst)))))))
                               (:test
                                (let* ((pred (first args))
                                       (lhs  (second args))
                                       (rhs  (third args))
                                       (w    (or (fourth args) 4))
                                       (next-real
                                         (loop for nitem in (cdr tail)
                                               when (eq (car nitem) :label)
                                                 return nil
                                               when (and (eq (car nitem) :op)
                                                         (not (and soft-p (pad-op-p (cdr nitem)))))
                                                 return (cdr nitem)))
                                       (fuse-p
                                         (and next-real
                                              (eq (car next-real) 'sched-term)
                                              (eq (second next-real) 'cfg-br)
                                              (equal (first (cdddr next-real)) dst)
                                              (= (gethash dst reg-reads 0) 1)))
                                       (fuse-sel-p
                                         (and (not fuse-p)
                                              next-real
                                              (eq (car next-real) 'sched-op)
                                              (eq (second next-real) :select)
                                              (equal (fourth next-real) dst)
                                              (= (gethash dst reg-reads 0) 1)
                                              (let ((sdst (third next-real))
                                                    (stv  (fifth next-real)))
                                                (and (gethash sdst reg-alloc)
                                                     (not (same-gpr-p sdst stv)))))))
                                  (cond
                                    (fuse-p
                                     (let ((targs (cdddr next-real)))
                                       (setf fused-br next-real)
                                       (emit-test-operands lhs rhs w)
                                       (format out "    ~A ~A~%    jmp ~A~%"
                                               (if (eq pred :eq) "je" "jne")
                                               (asm-label fn-name (second targs))
                                               (asm-label fn-name (third targs)))))
                                    (fuse-sel-p
                                     (let* ((sdst (third next-real))
                                            (stv  (fifth next-real))
                                            (sfv  (sixth next-real))
                                            (dreg (slot-ref sdst))
                                            (cmov (if (eq pred :eq) "cmoveq" "cmovneq")))
                                       (setf fused-br next-real)
                                       (emit-test-operands lhs rhs w)
                                       (let ((treg (if (gethash stv reg-alloc)
                                                       (slot-ref stv)
                                                       (progn (emit-load-64 stv "%rdx") "%rdx"))))
                                         (unless (same-gpr-p sdst sfv)
                                           (emit-load-64 sfv dreg))
                                         (format out "    ~A ~A, ~A~%" cmov treg dreg))))
                                    (t
                                     (emit-test-operands lhs rhs w)
                                     (if (gethash dst reg-alloc)
                                         (let ((d8 (slot-ref-8 dst))
                                               (d32 (slot-ref-32 dst)))
                                           (format out "    ~A ~A~%    movzbl ~A, ~A~%"
                                                   (if (eq pred :eq) "sete" "setne") d8 d8 d32))
                                         (format out "    ~A %al~%    movzbl %al, %eax~%    movq %rax, ~A~%"
                                                 (if (eq pred :eq) "sete" "setne") (slot-ref dst)))))))
                               (:load-idx
                                (let* ((base (first args)) (idx (second args))
                                       (w (third args)) (sgn (fourth args))
                                       (idx-w (or (fifth args) 4))
                                       (idx-sgn (or (sixth args) 1))
                                       (addr-expr (resolve-sib-addr base idx w idx-w idx-sgn)))
                                  (emit-mem-load addr-expr w sgn dst)))
                               (:store-idx
                                (let* ((base (first args)) (idx (second args)) (w (third args))
                                       (idx-w (or (fourth args) 4))
                                       (idx-sgn (or (fifth args) 1))
                                       (addr-expr (resolve-sib-addr base idx w idx-w idx-sgn)))
                                  (emit-mem-store dst addr-expr w)))
                               (:load-off
                                (let ((base (first args)) (off (second args))
                                      (w (third args)) (sgn (fourth args)))
                                  (if (gethash base reg-alloc)
                                      (emit-mem-load (format nil "~D(~A)" off (slot-ref base)) w sgn dst)
                                      (progn
                                        (format out "    movq ~A, %rax~%" (slot-ref base))
                                        (emit-mem-load (format nil "~D(%rax)" off) w sgn dst)))))
                               (:store-off
                                (let ((base (first args)) (off (second args)) (w (third args)))
                                  (if (gethash base reg-alloc)
                                      (emit-mem-store dst (format nil "~D(~A)" off (slot-ref base)) w)
                                      (progn
                                        (format out "    movq ~A, %rax~%" (slot-ref base))
                                        (emit-mem-store dst (format nil "~D(%rax)" off) w)))))
                               (:load-global
                                (let ((gname (first args)) (w (second args)) (sgn (third args)))
                                  (if (pic-got-sym-p gname)
                                      (progn
                                        (format out "    movq ~A@GOTPCREL(%rip), %r10~%" gname)
                                        (emit-mem-load "0(%r10)" w sgn dst))
                                      (emit-mem-load (format nil "~A(%rip)" gname) w sgn dst))))
                               (:store-global
                                (let ((gname (first args)) (w (second args)))
                                  (if (pic-got-sym-p gname)
                                      (progn
                                        (format out "    movq ~A@GOTPCREL(%rip), %r10~%" gname)
                                        (emit-mem-store dst "0(%r10)" w))
                                      (emit-mem-store dst (format nil "~A(%rip)" gname) w))))
                               (:load-f80
                                (let ((src-ptr (first args)))
                                  (format out "    movq ~A, %rax~%    fldt 0(%rax)~%    fstpl -8(%rsp)~%    movq -8(%rsp), %rax~%    movq %rax, ~A~%"
                                          (slot-ref src-ptr) (slot-ref dst))))
                               (:store-f80
                                (let ((f64-val (first args)))
                                  (format out "    movq ~A, %rdx~%    movq %rdx, -8(%rsp)~%    fldl -8(%rsp)~%    movq ~A, %rax~%    fstpt 0(%rax)~%"
                                          (slot-ref f64-val) (slot-ref dst))))
                               (:memcpy
                                (let ((src-reg (first args)) (nbytes (second args)))
                                  (format out "    movq ~A, %rdi~%    movq ~A, %rsi~%    movq $~D, %rcx~%    rep movsb~%"
                                          (slot-ref dst) (slot-ref src-reg) nbytes)))
                               (:memzero
                                (let ((nbytes (first args)))
                                  (format out "    movq ~A, %rdi~%    xorl %eax, %eax~%    movq $~D, %rcx~%    rep stosb~%"
                                          (slot-ref dst) nbytes)))
                               (:call
                                (let ((callee    (first args))
                                      (ext-p     (second args))
                                      (var-p     (third args))
                                      (arg-specs (fourth args))
                                      (ret-cls   (or (fifth args) :gp)))
                                  (emit-call-args-and-invoke
                                   arg-specs
                                   (lambda (n-xmm)
                                     (when (or (= var-p 1) (> n-xmm 0))
                                       (if (zerop n-xmm)
                                           (format out "    xorl %eax, %eax~%")
                                           (format out "    movl $~D, %eax~%" n-xmm)))
                                     (format out "    call ~A~A~%" callee
                                             (if (or (= ext-p 1) (pic-got-fn-p callee)) "@PLT" "")))
                                   op)
                                  (cond
                                    ((eq ret-cls :sret)
                                     (format out "    movq %rax, ~A~%" (slot-ref dst)))
                                    ((and (consp ret-cls) (eq (car ret-cls) :agg-ret))
                                     (let ((rptr (second ret-cls))
                                           (rsz  (third ret-cls))
                                           (rcls (cdddr ret-cls))
                                           (rgp  0)
                                           (rxmm 0))
                                       (format out "    movq ~A, %r10~%" (slot-ref rptr))
                                       (loop for cls in rcls
                                             for wi from 0
                                             for off = (* 8 wi)
                                             do (if (eq cls :sse)
                                                    (progn
                                                      (format out "    ~A ~A, ~D(%r10)~%"
                                                              (if (<= (- rsz off) 4) "movss" "movsd")
                                                              (if (= rxmm 0) "%xmm0" "%xmm1") off)
                                                      (incf rxmm))
                                                    (progn
                                                      (format out "    movq ~A, ~D(%r10)~%"
                                                              (if (= rgp 0) "%rax" "%rdx") off)
                                                      (incf rgp))))
                                       (format out "    movq %r10, ~A~%" (slot-ref dst))))
                                    ((eq ret-cls :f32)
                                     (format out "    movss %xmm0, ~A~%" (slot-ref dst)))
                                    ((eq ret-cls :f64)
                                     (format out "    movsd %xmm0, ~A~%" (slot-ref dst)))
                                    (t
                                     (format out "    movq %rax, ~A~%" (slot-ref dst))))))
                               (:alloca
                                (emit-load-64 (first args) "%rax")
                                (format out "    addq $15, %rax~%")
                                (format out "    andq $-16, %rax~%")
                                (format out "    subq %rax, %rsp~%")
                                (format out "    movq %rsp, ~A~%" (slot-ref dst)))
                               (:va-start
                                (let* ((ap-reg   (first args))
                                       (ngp      (or (second args) 0))
                                       (nfp      (or (third args) 0))
                                       (nstk     (or (fourth args) 0))
                                       (gp-off   (min 48 (* 8 ngp)))
                                       (fp-off   (+ 48 (min 128 (* 16 nfp))))
                                       (ovf-off  (+ 16 (* 8 nstk))))
                                  (format out "    movq ~A, %rax~%" (slot-ref ap-reg))
                                  (format out "    movl $~D, 0(%rax)~%" gp-off)
                                  (format out "    movl $~D, 4(%rax)~%" fp-off)
                                  (format out "    leaq ~D(%rbp), %rdx~%" ovf-off)
                                  (format out "    movq %rdx, 8(%rax)~%")
                                  (format out "    leaq ~D(%rbp), %rdx~%" (or va-save-off -176))
                                  (format out "    movq %rdx, 16(%rax)~%")
                                  (format out "    movq $0, ~A~%" (slot-ref dst))))
                               (:va-arg
                                (let ((ap-reg (first args))
                                      (fp-p   (eql (second args) 1))
                                      (id     (incf va-lbl-idx)))
                                  (format out "    movq ~A, %rcx~%" (slot-ref ap-reg))
                                  (if fp-p
                                      (progn
                                        (format out "    movl 4(%rcx), %eax~%")
                                        (format out "    cmpl $176, %eax~%")
                                        (format out "    jae .L_va_ovf_~A_~D~%" fn-name id)
                                        (format out "    movq 16(%rcx), %rdx~%")
                                        (format out "    movl %eax, %eax~%")
                                        (format out "    addq %rax, %rdx~%")
                                        (format out "    movsd 0(%rdx), %xmm0~%")
                                        (format out "    addl $16, %eax~%")
                                        (format out "    movl %eax, 4(%rcx)~%")
                                        (format out "    jmp .L_va_done_~A_~D~%" fn-name id)
                                        (format out ".L_va_ovf_~A_~D:~%" fn-name id)
                                        (format out "    movq 8(%rcx), %rax~%")
                                        (format out "    movsd 0(%rax), %xmm0~%")
                                        (format out "    addq $8, %rax~%")
                                        (format out "    movq %rax, 8(%rcx)~%")
                                        (format out ".L_va_done_~A_~D:~%" fn-name id)
                                        (format out "    movsd %xmm0, ~A~%" (slot-ref dst)))
                                      (progn
                                        (format out "    movl 0(%rcx), %eax~%")
                                        (format out "    cmpl $48, %eax~%")
                                        (format out "    jae .L_va_ovf_~A_~D~%" fn-name id)
                                        (format out "    movq 16(%rcx), %rdx~%")
                                        (format out "    movl %eax, %eax~%")
                                        (format out "    addq %rax, %rdx~%")
                                        (format out "    movq 0(%rdx), %rdx~%")
                                        (format out "    addl $8, %eax~%")
                                        (format out "    movl %eax, 0(%rcx)~%")
                                        (format out "    jmp .L_va_done_~A_~D~%" fn-name id)
                                        (format out ".L_va_ovf_~A_~D:~%" fn-name id)
                                        (format out "    movq 8(%rcx), %rax~%")
                                        (format out "    movq 0(%rax), %rdx~%")
                                        (format out "    addq $8, %rax~%")
                                        (format out "    movq %rax, 8(%rcx)~%")
                                        (format out ".L_va_done_~A_~D:~%" fn-name id)
                                        (format out "    movq %rdx, ~A~%" (slot-ref dst))))))
                               (:va-arg-agg
                                (let* ((ap-reg   (first args))
                                       (sz       (second args))
                                       (classes  (third args))
                                       (align    (or (fourth args) 8))
                                       (aligned  (* 8 (ceiling sz 8)))
                                       (need-gp  (count :integer classes))
                                       (need-fp  (count :sse classes))
                                       (id       (incf va-lbl-idx)))
                                  (format out "    movq ~A, %rcx~%" (slot-ref ap-reg))
                                  (if (or (equal classes '(:memory)) (> sz 16))
                                      (progn
                                        (format out "    movq 8(%rcx), %rsi~%")
                                        (when (>= align 16)
                                          (format out "    addq $15, %rsi~%    andq $-16, %rsi~%"))
                                        (format out "    leaq ~D(%rsi), %rax~%" aligned)
                                        (format out "    movq %rax, 8(%rcx)~%")
                                        (format out "    movq ~A, %rdi~%" (slot-ref dst))
                                        (format out "    movq $~D, %rcx~%" sz)
                                        (format out "    rep movsb~%"))
                                      (progn
                                        (when (> need-gp 0)
                                          (format out "    cmpl $~D, 0(%rcx)~%" (- 48 (* 8 need-gp)))
                                          (format out "    ja .L_va_ovf_~A_~D~%" fn-name id))
                                        (when (> need-fp 0)
                                          (format out "    cmpl $~D, 4(%rcx)~%" (- 176 (* 16 need-fp)))
                                          (format out "    ja .L_va_ovf_~A_~D~%" fn-name id))
                                        (format out "    movq ~A, %r10~%" (slot-ref dst))
                                        (format out "    movq 16(%rcx), %r8~%")
                                        (loop for cls in classes
                                              for wi from 0
                                              for boff = (* 8 wi)
                                              do (if (eq cls :sse)
                                                     (progn
                                                       (format out "    movl 4(%rcx), %eax~%")
                                                       (format out "    ~A (%r8,%rax,1), %xmm0~%"
                                                               (if (<= (- sz boff) 4) "movss" "movsd"))
                                                       (format out "    ~A %xmm0, ~D(%r10)~%"
                                                               (if (<= (- sz boff) 4) "movss" "movsd") boff)
                                                       (format out "    addl $16, %eax~%")
                                                       (format out "    movl %eax, 4(%rcx)~%"))
                                                     (progn
                                                       (format out "    movl 0(%rcx), %eax~%")
                                                       (format out "    movq (%r8,%rax,1), %rdx~%")
                                                       (format out "    movq %rdx, ~D(%r10)~%" boff)
                                                       (format out "    addl $8, %eax~%")
                                                       (format out "    movl %eax, 0(%rcx)~%"))))
                                        (format out "    jmp .L_va_done_~A_~D~%" fn-name id)
                                        (format out ".L_va_ovf_~A_~D:~%" fn-name id)
                                        (format out "    movq 8(%rcx), %rsi~%")
                                        (format out "    leaq ~D(%rsi), %rax~%" aligned)
                                        (format out "    movq %rax, 8(%rcx)~%")
                                        (format out "    movq ~A, %rdi~%" (slot-ref dst))
                                        (format out "    movq $~D, %rcx~%" sz)
                                        (format out "    rep movsb~%")
                                        (format out ".L_va_done_~A_~D:~%" fn-name id)))))
                               (:call-indirect
                                (let ((fptr-reg  (first args))
                                      (arg-specs (second args))
                                      (ret-cls   (or (third args) :gp)))
                                  (emit-call-args-and-invoke
                                   arg-specs
                                   (lambda (n-xmm)
                                     (format out "    movq ~A, %r10~%" (call-arg-ref fptr-reg))
                                     (if (zerop n-xmm)
                                         (format out "    xorl %eax, %eax~%")
                                         (format out "    movl $~D, %eax~%" n-xmm))
                                     (format out "    call *%r10~%"))
                                   op
                                   (list fptr-reg))
                                  (cond
                                    ((eq ret-cls :sret)
                                     (format out "    movq %rax, ~A~%" (slot-ref dst)))
                                    ((and (consp ret-cls) (eq (car ret-cls) :agg-ret))
                                     (let ((rptr (second ret-cls))
                                           (rsz  (third ret-cls))
                                           (rcls (cdddr ret-cls))
                                           (rgp  0)
                                           (rxmm 0))
                                       (format out "    movq ~A, %r10~%" (slot-ref rptr))
                                       (loop for cls in rcls
                                             for wi from 0
                                             for off = (* 8 wi)
                                             do (if (eq cls :sse)
                                                    (progn
                                                      (format out "    ~A ~A, ~D(%r10)~%"
                                                              (if (<= (- rsz off) 4) "movss" "movsd")
                                                              (if (= rxmm 0) "%xmm0" "%xmm1") off)
                                                      (incf rxmm))
                                                    (progn
                                                      (format out "    movq ~A, ~D(%r10)~%"
                                                              (if (= rgp 0) "%rax" "%rdx") off)
                                                      (incf rgp))))
                                       (format out "    movq %r10, ~A~%" (slot-ref dst))))
                                    ((eq ret-cls :f32)
                                     (format out "    movss %xmm0, ~A~%" (slot-ref dst)))
                                    ((eq ret-cls :f64)
                                     (format out "    movsd %xmm0, ~A~%" (slot-ref dst)))
                                    (t
                                     (format out "    movq %rax, ~A~%" (slot-ref dst)))))))))
                          (sched-term
                           (let ((tkind (second op))
                                 (targs (cdddr op)))
                             (ecase tkind
                               (cfg-br
                                (if (and (reg-operand-p (first targs)) (gethash (first targs) reg-alloc))
                                    (format out "    testq ~A, ~A~%    jne ~A~%    jmp ~A~%"
                                            (slot-ref (first targs)) (slot-ref (first targs))
                                            (asm-label fn-name (second targs))
                                            (asm-label fn-name (third targs)))
                                    (progn
                                      (emit-load-64 (first targs) "%rax")
                                      (format out "    testq %rax, %rax~%    jne ~A~%    jmp ~A~%"
                                              (asm-label fn-name (second targs))
                                              (asm-label fn-name (third targs))))))
                               (cfg-jmp
                                (format out "    jmp ~A~%" (asm-label fn-name (first targs))))
                               (cfg-ret
                                (cond
                                  (fn-sret-p
                                   (let ((rsz (max 1 (type-size fn-ret-ty (mod-env-structs me)))))
                                     (format out "    movq ~D(%rbp), %rdi~%    movq ~A, %rsi~%    movq $~D, %rcx~%    rep movsb~%    movq ~D(%rbp), %rax~%"
                                             sret-off (slot-ref (first targs)) rsz sret-off)
                                     (emit-epilogue)))
                                  (fn-agg-ret-p
                                   (let ((rgp 0) (rxmm 0)
                                         (rsz (max 1 (type-size fn-ret-ty (mod-env-structs me)))))
                                     (format out "    movq ~A, %r10~%" (slot-ref (first targs)))
                                     (loop for cls in fn-ret-classes
                                           for wi from 0
                                           for off = (* 8 wi)
                                           do (if (eq cls :sse)
                                                  (progn
                                                    (format out "    ~A ~D(%r10), ~A~%"
                                                            (if (<= (- rsz off) 4) "movss" "movsd")
                                                            off (if (= rxmm 0) "%xmm0" "%xmm1"))
                                                    (incf rxmm))
                                                  (progn
                                                    (format out "    movq ~D(%r10), ~A~%"
                                                            off (if (= rgp 0) "%rax" "%rdx"))
                                                    (incf rgp))))
                                     (emit-epilogue)))
                                  ((type-f32-p fn-ret-ty)
                                   (format out "    movss ~A, %xmm0~%" (slot-ref (first targs)))
                                   (emit-epilogue))
                                  ((type-f64-p fn-ret-ty)
                                   (format out "    movsd ~A, %xmm0~%" (slot-ref (first targs)))
                                   (emit-epilogue))
                                  ((equal fn-ret-ty '(:void))
                                   (emit-epilogue))
                                  (t
                                   (emit-load-64 (first targs) "%rax")
                                   (emit-epilogue)))))))))))))))))
              (format out ".size ~A, .-~A~%~%" fn-name fn-name)))))))))
      (format out ".section .note.GNU-stack,\"\",@progbits~%")))))

;;; ===========================================================================
;;; 7. 6-Layer Canto-Mini Nanopass Tower (Registered in canto.stage4)
;;; ===========================================================================

(defparameter *last-sched-stats* nil)
(defparameter *last-mod-env* nil)

(defun rewrite-surface-expr (expr)
  (ecase (car expr)
    (mini-lit         (if (third expr)
                          `(t-lit ,(second expr) ,(third expr))
                          `(t-lit ,(second expr))))
    (mini-str         `(t-str ,(second expr)))
    (mini-fn-ref      `(t-fn-ref ,(second expr)))
    (mini-sizeof      `(t-sizeof ,(second expr)))
    (mini-sizeof-expr `(t-sizeof-expr ,(rewrite-surface-expr (second expr))))
    (mini-var         `(t-var ,(second expr)))
    (mini-cast        `(t-cast ,(second expr) ,(rewrite-surface-expr (third expr))))
    (mini-va-start    `(t-va-start ,(rewrite-surface-expr (second expr))))
    (mini-va-copy     `(t-va-copy ,(rewrite-surface-expr (second expr)) ,(rewrite-surface-expr (third expr))))
    (mini-va-arg      `(t-va-arg ,(second expr) ,(rewrite-surface-expr (third expr))))
    (mini-alloca      `(t-alloca ,(rewrite-surface-expr (second expr))))
    (mini-addr        `(t-addr ,(rewrite-surface-expr (second expr))))
    (mini-deref       `(t-deref ,(rewrite-surface-expr (second expr))))
    (mini-index       `(t-index ,(rewrite-surface-expr (second expr))
                                ,(rewrite-surface-expr (third expr))))
    (mini-field-ptr   `(t-field-ptr ,(rewrite-surface-expr (second expr)) ,(third expr)))
    (mini-field-val   `(t-field-val ,(rewrite-surface-expr (second expr)) ,(third expr)))
    (mini-call        `(t-call ,(second expr) ,(mapcar #'rewrite-surface-expr (third expr))))
    (mini-call-indirect `(t-call-indirect ,(rewrite-surface-expr (second expr))
                                          ,(mapcar #'rewrite-surface-expr (third expr))))
    (mini-land        `(t-land ,(rewrite-surface-expr (second expr))
                               ,(rewrite-surface-expr (third expr))))
    (mini-lor         `(t-lor  ,(rewrite-surface-expr (second expr))
                               ,(rewrite-surface-expr (third expr))))
    (mini-ternary     `(t-ternary ,(rewrite-surface-expr (second expr))
                                  ,(rewrite-surface-expr (third expr))
                                  ,(rewrite-surface-expr (fourth expr))))
    (mini-comma       `(t-comma ,(rewrite-surface-expr (second expr))
                                ,(rewrite-surface-expr (third expr))))
    (mini-unary       `(t-unary ,(second expr) ,(rewrite-surface-expr (third expr))))
    (mini-pre-inc     `(t-pre-inc ,(second expr) ,(rewrite-surface-expr (third expr))))
    (mini-post-inc    `(t-post-inc ,(second expr) ,(rewrite-surface-expr (third expr))))
    (mini-assign      `(t-assign ,(rewrite-surface-expr (second expr))
                                 ,(rewrite-surface-expr (third expr))))
    (mini-compound-assign `(t-compound-assign ,(second expr)
                                              ,(rewrite-surface-expr (third expr))
                                              ,(rewrite-surface-expr (fourth expr))))
    (mini-init-list   `(t-init-list ,(mapcar #'rewrite-surface-expr (second expr))))
    (mini-desig-field `(t-desig-field ,(second expr) ,(rewrite-surface-expr (third expr))))
    (mini-desig-idx   `(t-desig-idx ,(second expr) ,(rewrite-surface-expr (third expr))))
    (mini-desig-path  `(t-desig-path ,(second expr) ,(rewrite-surface-expr (third expr))))
    (mini-compound-lit `(t-compound-lit ,(second expr) ,(rewrite-surface-expr (third expr))))
    (mini-stmt-expr    `(t-stmt-expr ,(rewrite-surface-stmts (second expr))))
    (mini-binop       `(t-binop ,(second expr)
                                ,(rewrite-surface-expr (third expr))
                                ,(rewrite-surface-expr (fourth expr))))))

(defun rewrite-surface-stmts (stmts)
  (mapcar (lambda (st)
            (ecase (car st)
              (mini-let       `(t-let ,(second st) ,(third st)
                                      ,(when (fourth st) (rewrite-surface-expr (fourth st)))))
              (mini-set       `(t-set ,(rewrite-surface-expr (second st))
                                      ,(rewrite-surface-expr (third st))))
              (mini-expr-stmt `(t-expr-stmt ,(rewrite-surface-expr (second st))))
              (mini-block     `(t-block ,(rewrite-surface-stmts (second st))))
              (mini-if        `(t-if ,(rewrite-surface-expr (second st))
                                     ,(rewrite-surface-stmts (third st))
                                     ,(when (fourth st) (rewrite-surface-stmts (fourth st)))))
              (mini-while     `(t-while ,(rewrite-surface-expr (second st))
                                        ,(rewrite-surface-stmts (third st))
                                        ,@(when (fourth st) (list (fourth st)))))
              (mini-for       `(t-for ,(rewrite-surface-stmts (second st))
                                      ,(when (third st) (rewrite-surface-expr (third st)))
                                      ,(rewrite-surface-stmts (fourth st))
                                      ,(rewrite-surface-stmts (fifth st))
                                      ,@(when (sixth st) (list (sixth st)))))
              (mini-do-while  `(t-do-while ,(rewrite-surface-stmts (second st))
                                           ,(rewrite-surface-expr (third st))))
              (mini-switch    `(t-switch ,(rewrite-surface-expr (second st))
                                         ,(rewrite-surface-stmts (third st))))
              (mini-case      `(t-case ,(second st)))
              (mini-default   '(t-default))
              (mini-label     `(t-label ,(second st)))
              (mini-c-goto    `(t-c-goto ,(second st)))
              (mini-break     '(t-break))
              (mini-continue  '(t-continue))
              (mini-return    `(t-return ,(when (second st) (rewrite-surface-expr (second st)))))))
          stmts))

(defun check-scope-expr (expr scope globals fns fn-name errors)
  (case (car expr)
    (mini-var
     (unless (or (member (second expr) scope :test #'string=)
                 (member (second expr) globals :test #'string=)
                 (member (second expr) fns :test #'string=))
       (push (format nil "[ERROR] MiniSurface: undeclared variable '~A' in ~A."
                     (second expr) fn-name)
             errors)))
    (mini-call
     (unless (or (member (second expr) fns :test #'string=)
                 (member (second expr) scope :test #'string=)
                 (member (second expr) globals :test #'string=))
       (push (format nil "[ERROR] MiniSurface: call to undeclared function '~A' in ~A."
                     (second expr) fn-name)
             errors))
     (dolist (a (third expr))
       (setf errors (check-scope-expr a scope globals fns fn-name errors))))
    (mini-call-indirect
     (setf errors (check-scope-expr (second expr) scope globals fns fn-name errors))
     (dolist (a (third expr))
       (setf errors (check-scope-expr a scope globals fns fn-name errors))))
    ((mini-addr mini-deref mini-field-ptr mini-field-val mini-sizeof-expr mini-va-start mini-alloca)
     (setf errors (check-scope-expr (second expr) scope globals fns fn-name errors)))
    (mini-va-copy
     (setf errors (check-scope-expr (second expr) scope globals fns fn-name errors))
     (setf errors (check-scope-expr (third expr) scope globals fns fn-name errors)))
    (mini-va-arg
     (setf errors (check-scope-expr (third expr) scope globals fns fn-name errors)))
    ((mini-cast mini-unary mini-pre-inc mini-post-inc)
     (setf errors (check-scope-expr (third expr) scope globals fns fn-name errors)))
    ((mini-index mini-land mini-lor mini-comma mini-assign)
     (setf errors (check-scope-expr (second expr) scope globals fns fn-name errors))
     (setf errors (check-scope-expr (third expr) scope globals fns fn-name errors)))
    (mini-ternary
     (setf errors (check-scope-expr (second expr) scope globals fns fn-name errors))
     (setf errors (check-scope-expr (third expr) scope globals fns fn-name errors))
     (setf errors (check-scope-expr (fourth expr) scope globals fns fn-name errors)))
    ((mini-binop mini-compound-assign)
     (setf errors (check-scope-expr (third expr) scope globals fns fn-name errors))
     (setf errors (check-scope-expr (fourth expr) scope globals fns fn-name errors)))
    (mini-init-list
     (dolist (e (second expr))
       (setf errors (check-scope-expr e scope globals fns fn-name errors))))
    ((mini-desig-field mini-desig-idx mini-desig-path mini-compound-lit)
     (setf errors (check-scope-expr (third expr) scope globals fns fn-name errors)))
    (mini-stmt-expr
     (setf errors (check-scope-stmts (second expr) scope globals fns fn-name errors))))
  errors)

(defun check-scope-stmts (stmts scope globals fns fn-name errors)
  (let ((cur-scope (copy-list scope)))
    (dolist (st stmts)
      (case (car st)
        (mini-let
         (when (fourth st)
           (setf errors (check-scope-expr (fourth st) cur-scope globals fns fn-name errors)))
         (pushnew (second st) cur-scope :test #'string=))
        (mini-set
         (setf errors (check-scope-expr (second st) cur-scope globals fns fn-name errors))
         (setf errors (check-scope-expr (third st) cur-scope globals fns fn-name errors)))
        (mini-expr-stmt
         (setf errors (check-scope-expr (second st) cur-scope globals fns fn-name errors)))
        (mini-block
         (setf errors (check-scope-stmts (second st) cur-scope globals fns fn-name errors)))
        (mini-if
         (setf errors (check-scope-expr (second st) cur-scope globals fns fn-name errors))
         (setf errors (check-scope-stmts (third st) cur-scope globals fns fn-name errors))
         (when (fourth st)
           (setf errors (check-scope-stmts (fourth st) cur-scope globals fns fn-name errors))))
        (mini-while
         (setf errors (check-scope-expr (second st) cur-scope globals fns fn-name errors))
         (setf errors (check-scope-stmts (third st) cur-scope globals fns fn-name errors)))
        (mini-for
         (let ((for-scope (copy-list cur-scope)))
           (dolist (ist (second st))
             (when (eq (car ist) 'mini-let) (pushnew (second ist) for-scope :test #'string=)))
           (setf errors (check-scope-stmts (second st) for-scope globals fns fn-name errors))
           (when (third st)
             (setf errors (check-scope-expr (third st) for-scope globals fns fn-name errors)))
           (setf errors (check-scope-stmts (fourth st) for-scope globals fns fn-name errors))
           (setf errors (check-scope-stmts (fifth st) for-scope globals fns fn-name errors))))
        (mini-do-while
         (setf errors (check-scope-stmts (second st) cur-scope globals fns fn-name errors))
         (setf errors (check-scope-expr (third st) cur-scope globals fns fn-name errors)))
        (mini-switch
         (setf errors (check-scope-expr (second st) cur-scope globals fns fn-name errors))
         (setf errors (check-scope-stmts (third st) cur-scope globals fns fn-name errors)))
        ((mini-case mini-default) nil)
        (mini-c-goto
         (unless *allow-c-goto*
           (push (format nil "[ERROR] E0501 (TowerLeakage): Legacy C goto '~A' in ~A requires --allow-c-goto."
                         (second st) fn-name)
                 errors)))
        (mini-return
         (when (second st)
           (setf errors (check-scope-expr (second st) cur-scope globals fns fn-name errors)))))))
  errors)

;; Layer 1: MiniX86 (Native PIE-Safe SysV AMD64 Machine Code)
(canto.stage4::define-canto-layer MiniX86
  (:layer 1)
  (:extends nil)
  (:prosody :machine-code)
  (:syntax (+ x86-artifact))
  (:verify (ast ctx)
    (declare (ignore ctx))
    (let ((payload (second ast)))
      (unless (and (mini-payload-p payload)
                   (> (length (mini-payload-asm-text payload)) 0)
                   (or (null (second (mini-payload-sched-ast payload)))
                       (search ".p2align 6" (mini-payload-asm-text payload))))
        (list "[ERROR] MiniX86: empty or unaligned x86-64 assembly output.")))))

;; Layer 2: MiniPIR (Stage 1 Scansion/Rhyme/64B L1i + Stage 5 D12 Attestation)
(canto.stage4::define-canto-layer MiniPIR
  (:layer 2)
  (:extends MiniX86)
  (:prosody :heroic-couplets)
  (:syntax (+ pir-bundle))
  (:verify (ast ctx)
    (declare (ignore ctx))
    (let* ((payload (second ast))
           (pir (mini-payload-pir-text payload)))
      (multiple-value-bind (ok-p diags)
          (canto.stage1:verify-pir pir :isa :fixed32)
        (declare (ignore ok-p))
        (let* ((stanzas (canto.stage1::parse-pir pir))
               (errs (remove-if-not (lambda (d) (eq (canto.stage1::diagnostic-severity d) :error))
                                    diags)))
          (if errs
              (mapcar (lambda (d)
                        (format nil "[ERROR] ~A (~A) in ~A L~D: ~A"
                                (canto.stage1::diagnostic-code d)
                                (canto.stage1::diagnostic-name d)
                                (canto.stage1::diagnostic-stanza d)
                                (canto.stage1::diagnostic-line d)
                                (canto.stage1::diagnostic-message d)))
                      errs)
              (progn
                (setf (mini-payload-stanza-count payload) (length stanzas)
                      (mini-payload-d12-seals payload)
                      (mapcar (lambda (stz)
                                (multiple-value-bind (chords walk tonic final seal-str closed-p)
                                    (canto.stage5::build-stanza-chords stz diags)
                                  (declare (ignore chords walk tonic final closed-p))
                                  (cons (canto.stage1::pir-stanza-name stz) seal-str)))
                              stanzas))
                nil))))))
  (:lower-to MiniX86 (ast ctx)
    (declare (ignore ctx))
    (let ((payload (second ast)))
      (setf (mini-payload-asm-text payload)
            (emit-x86-64-module (mini-payload-sched-ast payload)
                                (mini-payload-mod-env payload)))
      `(x86-artifact ,payload))))

;; Layer 3: MiniScheduled (Prosodically Scheduled & Auto-Rhymed Quatrains/Couplets)
(canto.stage4::define-canto-layer MiniScheduled
  (:layer 3)
  (:extends MiniPIR)
  (:prosody :quatrain)
  (:syntax (+ sched-module sched-fn sched-stanza sched-line sched-op sched-term))
  (:verify (ast ctx)
    (declare (ignore ctx))
    (let ((errors '()))
      (dolist (sfn (second ast))
        (dolist (stz (sixth sfn))
          (let ((n (length (third stz))))
            (unless (member n '(2 4))
              (push (format nil "[ERROR] MiniScheduled: stanza ~A has ~D lines (expected 2 or 4)."
                            (second stz) n)
                    errors)))))
      (nreverse errors)))
  (:lower-to MiniPIR (ast ctx)
    (declare (ignore ctx))
    (let* ((pir-text (render-sched-to-pir ast))
           (stats    *last-sched-stats*)
           (payload  (make-mini-payload
                      :sched-ast ast
                      :mod-env *last-mod-env*
                      :pir-text pir-text
                      :real-ops (or (getf stats :real-ops) 0)
                      :dag-reordered (or (getf stats :dag-reordered) 0)
                      :pad-ops (or (getf stats :pad-ops) 0))))
      `(pir-bundle ,payload))))

(defun opt-mask-u (w v)
  (logand v (if (= w 8) #xFFFFFFFFFFFFFFFF #xFFFFFFFF)))

(defun opt-mask-s (w v)
  (let* ((u (opt-mask-u w v))
         (sign (ash 1 (1- (* 8 w)))))
    (if (>= u sign) (- u (ash 1 (* 8 w))) u)))

(defun temp-reg-p (r)
  (and (stringp r)
       (or (and (>= (length r) 2) (string= (subseq r 0 2) "%t"))
           (and (>= (length r) 6) (string= (subseq r 0 6) "%__ic_")))))

(defparameter *opt-tmp-counter* 0)

(defun opt-fresh-temp ()
  (format nil "%tdv_~D" (incf *opt-tmp-counter*)))

(defun compute-magic-div32 (d signed-p)
  "Compute exact Granlund-Montgomery 64-bit magic multiplier (values M shift) for
32-bit division by constant D >= 3 (not a power of 2).
For signed 32-bit dividends n in [-2^31, 2^31-1]: |n*M| < 2^63 and
floor((int64_t)n * M / 2^s) - (n >> 31) == trunc(n / d).
For unsigned 32-bit dividends n in [0, 2^32-1]: n*M < 2^64 and
floor((uint64_t)n * M / 2^s) == floor(n / d).
Returns NIL if no single-multiply 64-bit magic constant exists."
  (when (and (integerp d) (>= d 3)
             (/= 0 (logand d (1- d)))
             (< d (if signed-p #x80000000 #x100000000)))
    (let ((max-n (if signed-p #x7FFFFFFF #xFFFFFFFF)))
      (loop for s from 32 to 62
            for pow2 = (ash 1 s)
            for m = (floor (+ pow2 d -1) d)
            for err = (- (* m d) pow2)
            when (and (if signed-p
                          (< m #x100000000)
                          (< (* m max-n) (ash 1 64)))
                      (< (* err max-n) pow2))
              do (return (values m s))))))

(defun optimize-cfg-blocks (blocks regions)
  "MiniCFG optimization pass: unreachable block elimination, local constant folding,
algebraic identities, div/mod strength reduction, redundant cast elimination,
copy propagation, local CSE, and function-wide dead-temp elimination."
  (when (null blocks) (return-from optimize-cfg-blocks blocks))
  ;; 1. Unreachable block elimination (BFS from entry block)
  (let ((blk-map (make-hash-table :test #'equal))
        (visited (make-hash-table :test #'equal)))
    (dolist (b blocks) (setf (gethash (second b) blk-map) b))
    (let ((queue (list (second (first blocks)))))
      (setf (gethash (first queue) visited) t)
      (loop while queue
            do (let* ((lbl (pop queue))
                      (blk (gethash lbl blk-map))
                      (term (and blk (fourth blk))))
                 (when term
                   (case (car term)
                     (cfg-jmp
                      (let ((t1 (second term)))
                        (unless (gethash t1 visited)
                          (setf (gethash t1 visited) t)
                          (push t1 queue))))
                     (cfg-br
                      (dolist (tg (list (third term) (fourth term)))
                        (unless (gethash tg visited)
                          (setf (gethash tg visited) t)
                          (push tg queue)))))))))
    (setf blocks (remove-if-not (lambda (b) (gethash (second b) visited)) blocks)))
  ;; 2. Compute address-taken locals/regions
  (let ((addr-taken (make-hash-table :test #'equal)))
    (dolist (r regions) (setf (gethash (car r) addr-taken) t))
    (dolist (b blocks)
      (dolist (op (third b))
        (when (eq (second op) :lea-local)
          (setf (gethash (fourth op) addr-taken) t))))
    ;; 3. Per-block local constant folding, algebraic identities, rotate idiom, copy propagation
    (setf blocks
          (mapcar
           (lambda (blk)
             (let ((cenv (make-hash-table :test #'equal))
                   (kmap (make-hash-table :test #'equal))
                   (ubound (make-hash-table :test #'equal))
                   (shift-defs (make-hash-table :test #'equal))
                   (and-defs (make-hash-table :test #'equal))
                   (add-off-defs (make-hash-table :test #'equal))
                   (expr-table (make-hash-table :test #'equal))
                   (out-ops '()))
               (labels ((kill-reg (r)
                          (remhash r cenv)
                          (remhash r kmap)
                          (remhash r ubound)
                          (remhash r shift-defs)
                          (remhash r and-defs)
                          (remhash r add-off-defs)
                          (let ((stale '()))
                            (maphash (lambda (k v) (when (equal v r) (push k stale))) kmap)
                            (dolist (k stale) (remhash k kmap)))
                          (let ((stale-s '()))
                            (maphash (lambda (k v) (when (equal (second v) r) (push k stale-s))) shift-defs)
                            (dolist (k stale-s) (remhash k shift-defs)))
                          (let ((stale-a '()))
                            (maphash (lambda (k v)
                                       (when (or (equal (first v) r) (equal (second v) r))
                                         (push k stale-a)))
                                     and-defs)
                            (dolist (k stale-a) (remhash k and-defs)))
                          (let ((stale-o '()))
                            (maphash (lambda (k v)
                                       (when (equal (car v) r)
                                         (push k stale-o)))
                                     add-off-defs)
                            (dolist (k stale-o) (remhash k add-off-defs)))
                          (let ((stale-e '()))
                            (maphash (lambda (k v)
                                       (when (or (equal v r) (member r k :test #'equal))
                                         (push k stale-e)))
                                     expr-table)
                            (dolist (k stale-e) (remhash k expr-table))))
                        (cse-key (op)
                          (let ((k (second op))
                                (d (third op))
                                (as (cdddr op)))
                            (when (and (reg-operand-p d) (not (gethash d addr-taken)))
                              (case k
                                ((:add :mul :and :or :xor)
                                 (let ((a (first as)) (b (second as)) (w (or (third as) 4)))
                                   (unless (or (and (reg-operand-p a) (gethash a addr-taken))
                                               (and (reg-operand-p b) (gethash b addr-taken)))
                                     (if (string< (princ-to-string a) (princ-to-string b))
                                         (list k w a b)
                                         (list k w b a)))))
                                ((:sub :shl :rol)
                                 (let ((a (first as)) (b (second as)) (w (or (third as) 4)))
                                   (unless (or (and (reg-operand-p a) (gethash a addr-taken))
                                               (and (reg-operand-p b) (gethash b addr-taken)))
                                     (list k w a b))))
                                (:shr
                                 (let ((a (first as)) (b (second as)) (w (or (third as) 4)) (s (or (fourth as) 1)))
                                   (unless (or (and (reg-operand-p a) (gethash a addr-taken))
                                               (and (reg-operand-p b) (gethash b addr-taken)))
                                     (list k w s a b))))
                                (:cast
                                 (let ((s (first as)))
                                   (unless (and (reg-operand-p s) (gethash s addr-taken))
                                     (list* k s (cdr as)))))
                                ((:lea-global :lea-str :lea-fn :lea-local)
                                 (list k (first as)))
                                (:add-off
                                 (let ((base (first as)) (off (second as)))
                                   (unless (and (reg-operand-p base) (gethash base addr-taken))
                                     (list k base off))))))))
                        (match-rotate (a b w)
                          (when (and (member w '(4 8)) (reg-operand-p a) (reg-operand-p b))
                            (let ((da (gethash a shift-defs))
                                  (db (gethash b shift-defs))
                                  (bits (if (= w 8) 64 32)))
                              (when (and da db
                                         (equal (second da) (second db))
                                         (= (fourth da) w) (= (fourth db) w))
                                (cond
                                  ((and (eq (first da) :shl) (eq (first db) :shr)
                                        (zerop (fifth db))
                                        (> (third da) 0) (> (third db) 0)
                                        (= (+ (third da) (third db)) bits))
                                   (values (second da) (third da)))
                                  ((and (eq (first db) :shl) (eq (first da) :shr)
                                        (zerop (fifth da))
                                        (> (third db) 0) (> (third da) 0)
                                        (= (+ (third db) (third da)) bits))
                                   (values (second db) (third db))))))))
                        (sub-copy (x)
                          (if (reg-operand-p x) (or (gethash x kmap) x) x))
                        (sub-val (x)
                          (cond
                            ((integerp x) x)
                            ((reg-operand-p x)
                             (multiple-value-bind (cv ok) (gethash x cenv)
                               (if ok cv (or (gethash x kmap) x))))
                            (t x)))
                        (val-ubound (x)
                          (cond
                            ((and (integerp x) (>= x 0)) (integer-length x))
                            ((reg-operand-p x) (gethash x ubound))
                            (t nil)))
                        (emit-opt-op (eop)
                          (when eop
                            (let ((nk (second eop))
                                  (nd (third eop))
                                  (na (cdddr eop)))
                              (unless (member nk '(:store-idx :store-off :store-global :store-f80 :memcpy :memzero) :test #'eq)
                                (let ((src-u (when (and (eq nk :mov) (not (gethash nd addr-taken)))
                                               (val-ubound (first na))))
                                      (add-u (when (and (eq nk :add) (not (gethash nd addr-taken)))
                                               (let ((ua (val-ubound (first na)))
                                                     (ub (val-ubound (second na)))
                                                     (w  (or (third na) 4)))
                                                 (when (and ua ub (< (max ua ub) (1- (* 8 w))))
                                                   (1+ (max ua ub))))))
                                      (shl-u (when (and (eq nk :shl) (not (gethash nd addr-taken))
                                                        (integerp (second na)) (>= (second na) 0))
                                               (let ((ua (val-ubound (first na)))
                                                     (w  (or (third na) 4)))
                                                 (when (and ua (< (+ ua (second na)) (* 8 w)))
                                                   (+ ua (second na))))))
                                      (and-u (when (and (eq nk :and) (not (gethash nd addr-taken)))
                                               (let ((a (first na)) (b (second na)) (w (or (third na) 4)))
                                                 (cond
                                                   ((and (integerp b) (>= b 0)) (integer-length (opt-mask-u w b)))
                                                   ((and (integerp a) (>= a 0)) (integer-length (opt-mask-u w a)))
                                                   (t (let ((ua (val-ubound a)) (ub (val-ubound b)))
                                                        (cond ((and ua ub) (min ua ub))
                                                              (ua ua) (ub ub) (t nil))))))))
                                      (sel-u (when (and (eq nk :select) (not (gethash nd addr-taken)))
                                               (let ((ut (val-ubound (second na)))
                                                     (uf (val-ubound (third na))))
                                                 (when (and ut uf) (max ut uf))))))
                                  (kill-reg nd)
                                  (let ((ck (cse-key eop)))
                                    (when ck
                                      (setf (gethash ck expr-table) nd)))
                                  (cond
                                    ((and (eq nk :mov) (not (gethash nd addr-taken)))
                                     (let ((s (first na)))
                                       (cond
                                         ((integerp s) (setf (gethash nd cenv) s))
                                         ((and (reg-operand-p s) (not (gethash s addr-taken)) (not (string= nd s)))
                                          (setf (gethash nd kmap) s))))
                                     (when src-u (setf (gethash nd ubound) src-u)))
                                    ((and (eq nk :and)
                                          (not (gethash nd addr-taken))
                                          (not (and (reg-operand-p (first na)) (gethash (first na) addr-taken)))
                                          (not (and (reg-operand-p (second na)) (gethash (second na) addr-taken))))
                                     (setf (gethash nd and-defs) (list (first na) (second na) (or (third na) 4)))
                                     (when and-u (setf (gethash nd ubound) and-u)))
                                    ((and (eq nk :shl) (reg-operand-p (first na)) (integerp (second na))
                                          (not (gethash (first na) addr-taken)))
                                     (let* ((w (or (third na) 4))
                                            (cnt (logand (second na) (if (= w 8) 63 31))))
                                       (setf (gethash nd shift-defs) (list :shl (first na) cnt w 0)))
                                     (when shl-u (setf (gethash nd ubound) shl-u)))
                                    ((and (eq nk :shr) (reg-operand-p (first na)) (integerp (second na))
                                          (eql (or (fourth na) 1) 0)
                                          (not (gethash (first na) addr-taken)))
                                     (let* ((w (or (third na) 4))
                                            (cnt (logand (second na) (if (= w 8) 63 31))))
                                       (setf (gethash nd shift-defs) (list :shr (first na) cnt w 0))
                                       (when (> cnt 0)
                                         (setf (gethash nd ubound) (- (* 8 w) cnt)))))
                                    ((and (eq nk :add) add-u)
                                     (setf (gethash nd ubound) add-u))
                                    ((and (member nk '(:cmp :test) :test #'eq) (not (gethash nd addr-taken)))
                                     (setf (gethash nd ubound) 1))
                                    ((and (eq nk :cast) (not (gethash nd addr-taken)))
                                     (let ((sw (second na)) (ss (third na)) (dw (fourth na)) (ds (fifth na)))
                                       (cond
                                         ((and (integerp dw) (eql ds 0) (<= dw 4))
                                          (setf (gethash nd ubound) (* 8 dw)))
                                         ((and (integerp sw) (integerp dw) (eql ss 0) (< sw dw))
                                          (setf (gethash nd ubound) (* 8 sw))))))
                                    ((and (member nk '(:load-off :load-idx) :test #'eq) (not (gethash nd addr-taken)))
                                     (let ((sz (third na)) (sgn (fourth na)))
                                       (when (and (eql sgn 0) (integerp sz) (<= sz 4))
                                         (setf (gethash nd ubound) (* 8 sz)))))
                                    ((and (eq nk :load-global) (not (gethash nd addr-taken)))
                                     (let ((sz (second na)) (sgn (third na)))
                                       (when (and (eql sgn 0) (integerp sz) (<= sz 4))
                                         (setf (gethash nd ubound) (* 8 sz)))))
                                    ((and (eq nk :select) sel-u)
                                     (setf (gethash nd ubound) sel-u))
                                    ((and (eq nk :add-off) (not (gethash nd addr-taken))
                                          (reg-operand-p (first na)) (integerp (second na))
                                          (not (equal nd (first na)))
                                          (not (gethash (first na) addr-taken)))
                                     (setf (gethash nd add-off-defs) (cons (first na) (second na)))))))
                              (push eop out-ops)))))
                 (dolist (op (third blk))
                   (let* ((kind (second op))
                          (dst  (third op))
                          (args (cdddr op))
                          (extra-ops nil)
                          (new-op op))
                     (case kind
                       (:mov
                        (let ((s (sub-val (first args))))
                          (if (equal dst s)
                              (setf new-op nil)
                              (setf new-op `(cfg-op :mov ,dst ,s)))))
                       ((:add :sub :mul :and :or :xor)
                        (let* ((a (sub-val (first args)))
                               (b (sub-val (second args)))
                               (w (or (third args) 4)))
                          (cond
                            ((and (integerp a) (integerp b))
                             (let ((v (ecase kind
                                        (:add (+ a b))
                                        (:sub (- a b))
                                        (:mul (* a b))
                                        (:and (logand a b))
                                        (:or  (logior a b))
                                        (:xor (logxor a b)))))
                               (setf new-op `(cfg-op :mov ,dst ,(opt-mask-u w v)))))
                            ((and (eq kind :mul) (or (eql a 0) (eql b 0)))
                             (setf new-op `(cfg-op :mov ,dst 0)))
                            ((and (eq kind :and) (or (eql a 0) (eql b 0)))
                             (setf new-op `(cfg-op :mov ,dst 0)))
                            ((and (eq kind :mul) (integerp b) (> b 1) (zerop (logand b (1- b)))
                                  (< (1- (integer-length b)) (if (= w 8) 64 32)))
                             (setf new-op `(cfg-op :shl ,dst ,a ,(1- (integer-length b)) ,w)))
                            ((and (eq kind :mul) (integerp a) (> a 1) (zerop (logand a (1- a)))
                                  (< (1- (integer-length a)) (if (= w 8) 64 32)))
                             (setf new-op `(cfg-op :shl ,dst ,b ,(1- (integer-length a)) ,w)))
                            ((and (= w 8) (eq kind :add) (eql b 0))
                             (setf new-op (if (equal dst a) nil `(cfg-op :mov ,dst ,a))))
                            ((and (= w 8) (eq kind :add) (eql a 0))
                             (setf new-op (if (equal dst b) nil `(cfg-op :mov ,dst ,b))))
                            ((and (= w 8) (eq kind :sub) (eql b 0))
                             (setf new-op (if (equal dst a) nil `(cfg-op :mov ,dst ,a))))
                            ((and (= w 8) (eq kind :mul) (eql b 1))
                             (setf new-op (if (equal dst a) nil `(cfg-op :mov ,dst ,a))))
                            ((and (= w 8) (eq kind :mul) (eql a 1))
                             (setf new-op (if (equal dst b) nil `(cfg-op :mov ,dst ,b))))
                            ((and (= w 8) (member kind '(:or :xor) :test #'eq) (eql b 0))
                             (setf new-op (if (equal dst a) nil `(cfg-op :mov ,dst ,a))))
                            ((member kind '(:or :xor :add) :test #'eq)
                             (multiple-value-bind (rx rk) (match-rotate a b w)
                               (if rx
                                   (setf new-op `(cfg-op :rol ,dst ,rx ,rk ,w))
                                   (setf new-op `(cfg-op ,kind ,dst ,a ,b ,w)))))
                            (t
                             (setf new-op `(cfg-op ,kind ,dst ,a ,b ,w))))))
                       ((:div :mod)
                        (let* ((a   (sub-val (first args)))
                               (b   (sub-val (second args)))
                               (w   (or (third args) 4))
                               (sgn (if (fourth args) (fourth args) 1))
                               (bits (* 8 w)))
                          (cond
                            ;; Constant folding (guard div-by-0 and INT_MIN / -1)
                            ((and (integerp a) (integerp b) (/= (opt-mask-u w b) 0))
                             (if (= sgn 1)
                                 (let ((sa (opt-mask-s w a))
                                       (sb (opt-mask-s w b))
                                       (min-s (- (ash 1 (1- bits)))))
                                   (if (and (= sb -1) (= sa min-s))
                                       (setf new-op `(cfg-op ,kind ,dst ,a ,b ,w ,sgn))
                                       (let ((res (if (eq kind :div) (truncate sa sb) (rem sa sb))))
                                         (setf new-op `(cfg-op :mov ,dst ,(opt-mask-u w res))))))
                                 (let* ((ua (opt-mask-u w a))
                                        (ub (opt-mask-u w b))
                                        (res (if (eq kind :div) (truncate ua ub) (rem ua ub))))
                                   (setf new-op `(cfg-op :mov ,dst ,(opt-mask-u w res))))))
                            ;; Identity: x % 1 == 0, x / 1 == x (64-bit)
                            ((and (integerp b) (= (opt-mask-u w b) 1))
                             (cond
                               ((eq kind :mod) (setf new-op `(cfg-op :mov ,dst 0)))
                               ((= w 8)        (setf new-op (if (equal dst a) nil `(cfg-op :mov ,dst ,a))))
                               (t              (setf new-op `(cfg-op ,kind ,dst ,a ,b ,w ,sgn)))))
                            ;; Power-of-two divisor strength reduction
                            ((and (integerp b) (> b 1) (zerop (logand b (1- b)))
                                  (let ((k (1- (integer-length b))))
                                    (if (= sgn 1) (< k (1- bits)) (< k bits))))
                             (let* ((k (1- (integer-length b)))
                                    (ua (val-ubound a))
                                    (nonneg-p (or (= sgn 0) (and ua (<= ua (1- bits))))))
                               (cond
                                 ;; Unsigned or provably non-negative: 1-op shift/and
                                 (nonneg-p
                                  (if (eq kind :div)
                                      (setf new-op `(cfg-op :shr ,dst ,a ,k ,w 0))
                                      (setf new-op `(cfg-op :and ,dst ,a ,(1- b) ,w))))
                                 ;; General signed div/mod by 2^k (exact truncate-toward-zero)
                                 ((eq kind :div)
                                  (if (= k 1)
                                      (let ((t1 (opt-fresh-temp))
                                            (t2 (opt-fresh-temp)))
                                        (setf extra-ops (list `(cfg-op :shr ,t1 ,a ,(1- bits) ,w 0)
                                                              `(cfg-op :add ,t2 ,a ,t1 ,w))
                                              new-op `(cfg-op :shr ,dst ,t2 1 ,w 1)))
                                      (let ((t1 (opt-fresh-temp))
                                            (t2 (opt-fresh-temp))
                                            (t3 (opt-fresh-temp)))
                                        (setf extra-ops (list `(cfg-op :shr ,t1 ,a ,(1- bits) ,w 1)
                                                              `(cfg-op :shr ,t2 ,t1 ,(- bits k) ,w 0)
                                                              `(cfg-op :add ,t3 ,a ,t2 ,w))
                                              new-op `(cfg-op :shr ,dst ,t3 ,k ,w 1)))))
                                 (t ;; signed :mod by 2^k -> a - ((a / 2^k) << k)
                                  (let ((tq (opt-fresh-temp))
                                        (tm (opt-fresh-temp)))
                                    (if (= k 1)
                                        (let ((t1 (opt-fresh-temp))
                                              (t2 (opt-fresh-temp)))
                                          (setf extra-ops (list `(cfg-op :shr ,t1 ,a ,(1- bits) ,w 0)
                                                                `(cfg-op :add ,t2 ,a ,t1 ,w)
                                                                `(cfg-op :shr ,tq ,t2 1 ,w 1)
                                                                `(cfg-op :shl ,tm ,tq 1 ,w))
                                                new-op `(cfg-op :sub ,dst ,a ,tm ,w)))
                                        (let ((t1 (opt-fresh-temp))
                                              (t2 (opt-fresh-temp))
                                              (t3 (opt-fresh-temp)))
                                          (setf extra-ops (list `(cfg-op :shr ,t1 ,a ,(1- bits) ,w 1)
                                                                `(cfg-op :shr ,t2 ,t1 ,(- bits k) ,w 0)
                                                                `(cfg-op :add ,t3 ,a ,t2 ,w)
                                                                `(cfg-op :shr ,tq ,t3 ,k ,w 1)
                                                                `(cfg-op :shl ,tm ,tq ,k ,w))
                                                new-op `(cfg-op :sub ,dst ,a ,tm ,w)))))))))
                            ;; General 32-bit constant-divisor magic multiply (Granlund-Montgomery)
                            ((and (= w 4) (reg-operand-p a) (integerp b) (>= b 3)
                                  (multiple-value-bind (m sh) (compute-magic-div32 b (= sgn 1))
                                    (when m
                                      (if (= sgn 0)
                                          ;; Unsigned 32-bit: q = ((uint64_t)(uint32_t)a * M) >> sh
                                          (let ((t64 (opt-fresh-temp))
                                                (tp  (opt-fresh-temp)))
                                            (if (eq kind :div)
                                                (setf extra-ops (list `(cfg-op :cast ,t64 ,a 4 0 8 0)
                                                                      `(cfg-op :mul ,tp ,t64 ,m 8))
                                                      new-op `(cfg-op :shr ,dst ,tp ,sh 8 0))
                                                (let ((tq (opt-fresh-temp))
                                                      (tm (opt-fresh-temp)))
                                                  (setf extra-ops (list `(cfg-op :cast ,t64 ,a 4 0 8 0)
                                                                        `(cfg-op :mul ,tp ,t64 ,m 8)
                                                                        `(cfg-op :shr ,tq ,tp ,sh 8 0)
                                                                        `(cfg-op :mul ,tm ,tq ,b 4))
                                                        new-op `(cfg-op :sub ,dst ,a ,tm 4)))))
                                          ;; Signed 32-bit: q = ((int64_t)(int32_t)a * M >> sh) - (a >> 31)
                                          (let* ((ua (val-ubound a))
                                                 (nonneg-p (and ua (<= ua 31)))
                                                 (t64 (opt-fresh-temp))
                                                 (tp  (opt-fresh-temp)))
                                            (cond
                                              ((and nonneg-p (eq kind :div))
                                               (setf extra-ops (list `(cfg-op :cast ,t64 ,a 4 1 8 1)
                                                                     `(cfg-op :mul ,tp ,t64 ,m 8))
                                                     new-op `(cfg-op :shr ,dst ,tp ,sh 8 1)))
                                              (nonneg-p
                                               (let ((tq (opt-fresh-temp))
                                                     (tm (opt-fresh-temp)))
                                                 (setf extra-ops (list `(cfg-op :cast ,t64 ,a 4 1 8 1)
                                                                       `(cfg-op :mul ,tp ,t64 ,m 8)
                                                                       `(cfg-op :shr ,tq ,tp ,sh 8 1)
                                                                       `(cfg-op :mul ,tm ,tq ,b 4))
                                                       new-op `(cfg-op :sub ,dst ,a ,tm 4))))
                                              ((eq kind :div)
                                               (let ((tf (opt-fresh-temp))
                                                     (ts (opt-fresh-temp)))
                                                 (setf extra-ops (list `(cfg-op :cast ,t64 ,a 4 1 8 1)
                                                                       `(cfg-op :mul ,tp ,t64 ,m 8)
                                                                       `(cfg-op :shr ,tf ,tp ,sh 8 1)
                                                                       `(cfg-op :shr ,ts ,a 31 4 1))
                                                       new-op `(cfg-op :sub ,dst ,tf ,ts 4))))
                                              (t
                                               (let ((tf (opt-fresh-temp))
                                                     (ts (opt-fresh-temp))
                                                     (tq (opt-fresh-temp))
                                                     (tm (opt-fresh-temp)))
                                                 (setf extra-ops (list `(cfg-op :cast ,t64 ,a 4 1 8 1)
                                                                       `(cfg-op :mul ,tp ,t64 ,m 8)
                                                                       `(cfg-op :shr ,tf ,tp ,sh 8 1)
                                                                       `(cfg-op :shr ,ts ,a 31 4 1)
                                                                       `(cfg-op :sub ,tq ,tf ,ts 4)
                                                                       `(cfg-op :mul ,tm ,tq ,b 4))
                                                       new-op `(cfg-op :sub ,dst ,a ,tm 4)))))))
                                      t)))
                             nil)
                            (t
                             (setf new-op `(cfg-op ,kind ,dst ,a ,b ,w ,sgn))))))
                       (:shl
                        (let* ((a (sub-val (first args)))
                               (b (sub-val (second args)))
                               (w (or (third args) 4)))
                          (if (and (integerp a) (integerp b))
                              (let ((cnt (logand b (if (= w 8) 63 31))))
                                (setf new-op `(cfg-op :mov ,dst ,(opt-mask-u w (ash (opt-mask-u w a) cnt)))))
                              (setf new-op `(cfg-op :shl ,dst ,a ,b ,w)))))
                       (:shr
                        (let* ((a (sub-val (first args)))
                               (b (sub-val (second args)))
                               (w (or (third args) 4))
                               (sgn (or (fourth args) 1)))
                          (if (and (integerp a) (integerp b))
                              (let* ((cnt (logand b (if (= w 8) 63 31)))
                                     (res (if (= sgn 1)
                                              (opt-mask-u w (ash (opt-mask-s w a) (- cnt)))
                                              (ash (opt-mask-u w a) (- cnt)))))
                                (setf new-op `(cfg-op :mov ,dst ,res)))
                              (setf new-op `(cfg-op :shr ,dst ,a ,b ,w ,sgn)))))
                       (:cast
                        (let ((s  (sub-val (first args)))
                              (sw (second args))
                              (ss (third args))
                              (dw (fourth args))
                              (ds (fifth args)))
                          (cond
                            ((and (integerp s) (integerp sw) (integerp ss) (integerp dw) (integerp ds))
                             (let* ((w-eff (if (= dw 8) sw dw))
                                    (s-eff (if (= dw 8) ss ds))
                                    (bits  (* 8 w-eff))
                                    (mask  (1- (ash 1 bits)))
                                    (uval  (logand s mask))
                                    (val   (if (and (= s-eff 1) (< bits 64) (logbitp (1- bits) uval))
                                               (- uval (ash 1 bits))
                                               uval)))
                               (setf new-op `(cfg-op :mov ,dst ,val))))
                            ;; Eliminate redundant casts when value already fits in target width with zero upper bits
                            ((and (reg-operand-p s) (integerp sw) (integerp ss) (integerp dw) (integerp ds)
                                  (or (and (= sw 8) (= dw 8) (eql ss ds))
                                      (let ((us (val-ubound s)))
                                        (and us
                                             (if (= ss 0) (<= us (* 8 sw)) (< us (* 8 sw)))
                                             (if (= ds 0) (<= us (* 8 dw)) (< us (* 8 dw)))))))
                             (setf new-op (if (equal dst s) nil `(cfg-op :mov ,dst ,s))))
                            (t
                             (setf new-op `(cfg-op :cast ,dst ,s ,sw ,ss ,dw ,ds))))))
                       ((:neg :bitnot)
                        (let ((a (sub-val (first args)))
                              (w (or (second args) 4)))
                          (if (integerp a)
                              (setf new-op `(cfg-op :mov ,dst ,(opt-mask-u w (if (eq kind :neg) (- a) (lognot a)))))
                              (setf new-op `(cfg-op ,kind ,dst ,a ,w)))))
                       (:cmp
                        (let ((pred (first args))
                              (a (sub-val (second args)))
                              (b (sub-val (third args)))
                              (w (or (fourth args) 4))
                              (sgn (or (fifth args) 1)))
                          (let ((da (and (member pred '(:eq :ne) :test #'eq)
                                         (member w '(4 8))
                                         (eql b 0)
                                         (reg-operand-p a)
                                         (gethash a and-defs)))
                                (db (and (member pred '(:eq :ne) :test #'eq)
                                         (member w '(4 8))
                                         (eql a 0)
                                         (reg-operand-p b)
                                         (gethash b and-defs))))
                            (cond
                              ;; Prefer :test fusion for ((x & mask) ==/!= 0) so cmov/jcc fuses directly
                              ((and da (= (third da) w))
                               (setf new-op `(cfg-op :test ,dst ,pred ,(first da) ,(second da) ,w)))
                              ((and db (= (third db) w))
                               (setf new-op `(cfg-op :test ,dst ,pred ,(first db) ,(second db) ,w)))
                              ;; Eliminate redundant boolean normalization: (bool != 0) -> bool
                              ((and (eq pred :ne) (eql b 0) (reg-operand-p a)
                                    (let ((ua (val-ubound a))) (and ua (<= ua 1))))
                               (setf new-op (if (equal dst a) nil `(cfg-op :mov ,dst ,a))))
                              ((and (eq pred :ne) (eql a 0) (reg-operand-p b)
                                    (let ((ub (val-ubound b))) (and ub (<= ub 1))))
                               (setf new-op (if (equal dst b) nil `(cfg-op :mov ,dst ,b))))
                              (t
                               (setf new-op `(cfg-op :cmp ,dst ,pred ,a ,b ,w ,sgn)))))))
                       (:test
                        (setf new-op `(cfg-op :test ,dst ,(first args)
                                              ,(sub-val (second args)) ,(sub-val (third args))
                                              ,(or (fourth args) 4))))
                       (:select
                        (let ((c  (sub-copy (first args)))
                              (cv (sub-val (first args)))
                              (tv (sub-val (second args)))
                              (fv (sub-val (third args))))
                          (cond
                            ((integerp cv)
                             (let ((chosen (if (zerop cv) fv tv)))
                               (setf new-op (if (equal dst chosen) nil `(cfg-op :mov ,dst ,chosen)))))
                            ((equal tv fv)
                             (setf new-op (if (equal dst tv) nil `(cfg-op :mov ,dst ,tv))))
                            ;; Boolean select simplification: (c ? t_bool : 0) -> (c & t_bool)
                            ((and (eql fv 0)
                                  (let ((uc (val-ubound c)) (ut (val-ubound tv)))
                                    (and uc (<= uc 1) ut (<= ut 1))))
                             (setf new-op `(cfg-op :and ,dst ,c ,tv 4)))
                            ;; Boolean select simplification: (c ? 1 : f_bool) -> (c | f_bool)
                            ((and (eql tv 1)
                                  (let ((uc (val-ubound c)) (uf (val-ubound fv)))
                                    (and uc (<= uc 1) uf (<= uf 1))))
                             (setf new-op `(cfg-op :or ,dst ,c ,fv 4)))
                            (t
                             (setf new-op `(cfg-op :select ,dst ,c ,tv ,fv))))))
                       (:add-off
                        (let* ((base (sub-copy (first args)))
                               (off  (second args))
                               (prev (and (reg-operand-p base) (gethash base add-off-defs))))
                          (if (and prev (integerp off)
                                   (<= (- #x80000000) (+ (cdr prev) off) #x7FFFFFFF))
                              (setf new-op `(cfg-op :add-off ,dst ,(car prev) ,(+ (cdr prev) off)))
                              (setf new-op `(cfg-op :add-off ,dst ,base ,off)))))
                       (:load-off
                        (let* ((base (sub-copy (first args)))
                               (off  (second args))
                               (prev (and (reg-operand-p base) (gethash base add-off-defs))))
                          (if (and prev (integerp off)
                                   (<= (- #x80000000) (+ (cdr prev) off) #x7FFFFFFF))
                              (setf new-op `(cfg-op :load-off ,dst ,(car prev) ,(+ (cdr prev) off) ,@(cddr args)))
                              (setf new-op `(cfg-op :load-off ,dst ,base ,@(cdr args))))))
                       (:store-off
                        (let* ((val  (sub-val dst))
                               (base (sub-copy (first args)))
                               (off  (second args))
                               (prev (and (reg-operand-p base) (gethash base add-off-defs))))
                          (if (and prev (integerp off)
                                   (<= (- #x80000000) (+ (cdr prev) off) #x7FFFFFFF))
                              (setf new-op `(cfg-op :store-off ,val ,(car prev) ,(+ (cdr prev) off) ,@(cddr args)))
                              (setf new-op `(cfg-op :store-off ,val ,base ,@(cdr args))))))
                       (:load-idx
                        (setf new-op `(cfg-op :load-idx ,dst ,(sub-copy (first args)) ,(sub-val (second args)) ,@(cddr args))))
                       (:store-idx
                        (setf new-op `(cfg-op :store-idx ,(sub-val dst) ,(sub-copy (first args)) ,(sub-val (second args)) ,@(cddr args)))))
                     ;; Emit any multi-op expansion prefix (e.g. signed pow2 div/mod)
                     (dolist (eop extra-ops)
                       (emit-opt-op eop))
                     ;; Local CSE lookup before recording def
                     (when new-op
                       (let ((ck (cse-key new-op)))
                         (when ck
                           (let ((prev (gethash ck expr-table)))
                             (when prev
                               (setf new-op (if (equal (third new-op) prev)
                                                nil
                                                `(cfg-op :mov ,(third new-op) ,prev))))))))
                     ;; Update environments based on written register
                     (emit-opt-op new-op)))
                 (let* ((term (fourth blk))
                        (new-term
                          (case (car term)
                            (cfg-br  `(cfg-br ,(sub-copy (second term)) ,(third term) ,(fourth term)))
                            (cfg-ret `(cfg-ret ,(sub-copy (second term))))
                            (otherwise term))))
                   `(cfg-block ,(second blk) ,(nreverse out-ops) ,new-term)))))
           blocks))
    ;; 4. Function-wide dead-temp elimination (2 passes)
    (let ((pure-kinds '(:mov :lea-local :lea-global :lea-str :lea-fn :add-off :cast :fcvt
                        :neg :fneg :bitnot :bswap64 :add :sub :fadd :fsub :mul :fmul
                        :and :or :xor :shl :shr :rol :cmp :test :fcmp :select)))
      (dotimes (pass 2)
        (declare (ignore pass))
        (let ((uses (make-hash-table :test #'equal)))
          (dolist (b blocks)
            (dolist (op (third b))
              (dolist (r (cfg-op-reads op))
                (when (reg-operand-p r) (incf (gethash r uses 0)))))
            (let ((term (fourth b)))
              (case (car term)
                ((cfg-br cfg-ret)
                 (when (reg-operand-p (second term))
                   (incf (gethash (second term) uses 0)))))))
          (setf blocks
                (mapcar (lambda (b)
                          `(cfg-block ,(second b)
                                      ,(remove-if (lambda (op)
                                                    (let ((k (second op))
                                                          (d (third op)))
                                                      (and (member k pure-kinds :test #'eq)
                                                           (temp-reg-p d)
                                                           (not (gethash d addr-taken))
                                                           (zerop (gethash d uses 0)))))
                                                  (third b))
                                      ,(fourth b)))
                        blocks)))))
    ;; 5. Single-use temp-to-register destination coalescing
    (let ((coalesce-kinds '(:mov :lea-local :lea-global :lea-str :lea-fn :add-off :cast :fcvt
                            :neg :fneg :bitnot :bswap64 :add :sub :fadd :fsub :mul :fmul :div :mod :fdiv
                            :and :or :xor :shl :shr :rol :cmp :test :fcmp :select
                            :load-idx :load-off :load-global :load-f80))
          (defs (make-hash-table :test #'equal))
          (uses (make-hash-table :test #'equal)))
      (dolist (b blocks)
        (dolist (op (third b))
          (dolist (r (cfg-op-reads op))
            (when (reg-operand-p r) (incf (gethash r uses 0))))
          (let ((k (second op)) (d (third op)))
            (unless (member k '(:store-idx :store-off :store-global :store-f80 :memcpy :memzero :va-start :va-arg-agg) :test #'eq)
              (when (reg-operand-p d) (incf (gethash d defs 0))))))
        (let ((term (fourth b)))
          (case (car term)
            ((cfg-br cfg-ret)
             (when (reg-operand-p (second term))
               (incf (gethash (second term) uses 0)))))))
      (setf blocks
            (mapcar (lambda (b)
                      (let ((ops (third b))
                            (out '()))
                        (loop while ops
                              do (let ((op1 (pop ops)))
                                   (if (and ops
                                            (member (second op1) coalesce-kinds :test #'eq)
                                            (temp-reg-p (third op1))
                                            (not (gethash (third op1) addr-taken))
                                            (= (gethash (third op1) defs 0) 1)
                                            (= (gethash (third op1) uses 0) 1)
                                            (eq (second (first ops)) :mov)
                                            (equal (fourth (first ops)) (third op1))
                                            (reg-operand-p (third (first ops))))
                                       (let* ((op2 (pop ops))
                                              (new-dst (third op2)))
                                         (push `(cfg-op ,(second op1) ,new-dst ,@(cdddr op1)) out))
                                       (push op1 out))))
                        `(cfg-block ,(second b) ,(nreverse out) ,(fourth b))))
                    blocks)))
    ;; 5b. Empty-block trampoline elimination: redirect edges targeting empty (cfg-jmp T) blocks
    (let* ((entry-lbl (second (first blocks)))
           (tramp     (make-hash-table :test #'equal)))
      (dolist (b blocks)
        (let ((lbl (second b)) (ops (third b)) (term (fourth b)))
          (when (and (null ops)
                     (eq (car term) 'cfg-jmp)
                     (not (string= lbl entry-lbl))
                     (not (string= lbl (second term))))
            (setf (gethash lbl tramp) (second term)))))
      (when (> (hash-table-count tramp) 0)
        (labels ((resolve-target (lbl)
                   (let ((cur lbl) (seen '()))
                     (loop for next = (gethash cur tramp)
                           while (and next (not (member next seen :test #'string=)))
                           do (push cur seen)
                              (setf cur next))
                     cur)))
          (setf blocks
                (mapcar (lambda (b)
                          (let ((term (fourth b)))
                            (case (car term)
                              (cfg-jmp
                               `(cfg-block ,(second b) ,(third b)
                                           (cfg-jmp ,(resolve-target (second term)))))
                              (cfg-br
                               (let ((tl (resolve-target (third term)))
                                     (fl (resolve-target (fourth term))))
                                 `(cfg-block ,(second b) ,(third b)
                                             ,(if (string= tl fl)
                                                  `(cfg-jmp ,tl)
                                                  `(cfg-br ,(second term) ,tl ,fl)))))
                              (otherwise b))))
                        blocks))
          ;; Re-prune blocks made unreachable by trampoline redirection
          (let ((bmap2 (make-hash-table :test #'equal))
                (vis2  (make-hash-table :test #'equal)))
            (dolist (b blocks) (setf (gethash (second b) bmap2) b))
            (let ((q (list entry-lbl)))
              (setf (gethash entry-lbl vis2) t)
              (loop while q
                    do (let* ((l (pop q))
                              (bk (gethash l bmap2))
                              (tm (and bk (fourth bk))))
                         (when tm
                           (case (car tm)
                             (cfg-jmp
                              (let ((t1 (second tm)))
                                (unless (gethash t1 vis2)
                                  (setf (gethash t1 vis2) t)
                                  (push t1 q))))
                             (cfg-br
                              (dolist (tg (list (third tm) (fourth tm)))
                                (unless (gethash tg vis2)
                                  (setf (gethash tg vis2) t)
                                  (push tg q)))))))))
            (setf blocks (remove-if-not (lambda (b) (gethash (second b) vis2)) blocks))))))
    ;; 6. Single-predecessor fallthrough block merging (A --jmp--> B when pred-count(B) == 1)
    (let ((entry-lbl (second (first blocks))))
      (loop with merged = t
            while merged
            do (setf merged nil)
               (let ((preds (make-hash-table :test #'equal))
                     (bmap  (make-hash-table :test #'equal)))
                 (dolist (b blocks) (setf (gethash (second b) bmap) b))
                 (dolist (b blocks)
                   (let ((bl (second b)) (term (fourth b)))
                     (case (car term)
                       (cfg-jmp (pushnew bl (gethash (second term) preds) :test #'string=))
                       (cfg-br  (pushnew bl (gethash (third term) preds) :test #'string=)
                                (pushnew bl (gethash (fourth term) preds) :test #'string=)))))
                 (let ((victim nil) (merger nil))
                   (dolist (b blocks)
                     (let ((bl (second b)) (term (fourth b)))
                       (when (and (eq (car term) 'cfg-jmp)
                                  (not (string= (second term) bl))
                                  (not (string= (second term) entry-lbl))
                                  (gethash (second term) bmap)
                                  (equal (gethash (second term) preds) (list bl)))
                         (setf merger bl victim (second term))
                         (return))))
                   (when victim
                     (let ((vb (gethash victim bmap)))
                       (setf blocks
                             (loop for b in blocks
                                   unless (string= (second b) victim)
                                   collect (if (string= (second b) merger)
                                               `(cfg-block ,merger
                                                           ,(append (third b) (third vb))
                                                           ,(fourth vb))
                                               b)))
                       (setf merged t)))))))
    blocks))

(defun compute-cfg-dominators (blocks)
  "Compute immediate dominators via Cooper-Harvey-Kennedy iterative dataflow over RPO.
Returns (values idom-ht dom-children-ht) keyed by block label."
  (let* ((entry (second (first blocks)))
         (bmap  (make-hash-table :test #'equal))
         (preds (make-hash-table :test #'equal))
         (vis   (make-hash-table :test #'equal))
         (post  '()))
    (dolist (b blocks) (setf (gethash (second b) bmap) b))
    (dolist (b blocks)
      (let ((bl (second b)) (tm (fourth b)))
        (case (car tm)
          (cfg-jmp (pushnew bl (gethash (second tm) preds) :test #'string=))
          (cfg-br  (pushnew bl (gethash (third tm) preds) :test #'string=)
                   (pushnew bl (gethash (fourth tm) preds) :test #'string=)))))
    (labels ((dfs (lbl)
               (unless (gethash lbl vis)
                 (setf (gethash lbl vis) t)
                 (let* ((bk (gethash lbl bmap))
                        (tm (and bk (fourth bk))))
                   (when tm
                     (case (car tm)
                       (cfg-jmp (dfs (second tm)))
                       (cfg-br  (dfs (third tm)) (dfs (fourth tm))))))
                 (push lbl post))))
      (dfs entry))
    (let* ((rpo (copy-list post))
           (rpo-num (make-hash-table :test #'equal))
           (idom    (make-hash-table :test #'equal))
           (children (make-hash-table :test #'equal)))
      (loop for lbl in rpo for idx from 0 do (setf (gethash lbl rpo-num) idx))
      (setf (gethash entry idom) entry)
      (labels ((intersect (b1 b2)
                 (let ((f1 b1) (f2 b2))
                   (loop until (string= f1 f2)
                         do (loop while (> (gethash f1 rpo-num) (gethash f2 rpo-num))
                                  do (setf f1 (gethash f1 idom)))
                            (loop while (> (gethash f2 rpo-num) (gethash f1 rpo-num))
                                  do (setf f2 (gethash f2 idom))))
                   f1)))
        (loop with changed = t
              while changed
              do (setf changed nil)
                 (dolist (b (cdr rpo))
                   (let ((new-idom nil))
                     (dolist (p (gethash b preds))
                       (when (gethash p idom)
                         (setf new-idom (if new-idom (intersect p new-idom) p))))
                     (when (and new-idom (not (equal new-idom (gethash b idom))))
                       (setf (gethash b idom) new-idom
                             changed t))))))
      (dolist (b (cdr rpo))
        (let ((d (gethash b idom)))
          (when d (push b (gethash d children)))))
      (maphash (lambda (k v) (setf (gethash k children) (nreverse v))) children)
      (values idom children))))

(defun copy-ht (ht)
  "Shallow copy of an EQUAL hash table for scoped dominator-tree traversal."
  (let ((res (make-hash-table :test #'equal)))
    (maphash (lambda (k v) (setf (gethash k res) v)) ht)
    res))

(defun dominator-gvn-cfg (blocks regions &optional params)
  "Wave 6A MiniCFG pass: dominator-tree scoped value numbering, constant/copy propagation,
ubound bit-width propagation, nested :add-off folding, and constant-branch folding
for SSA-invariant (single-definition, non-address-taken) virtual registers."
  (when (< (length blocks) 2) (return-from dominator-gvn-cfg blocks))
  (let ((addr-taken (make-hash-table :test #'equal))
        (def-counts (make-hash-table :test #'equal))
        (bmap       (make-hash-table :test #'equal))
        (rewritten  (make-hash-table :test #'equal))
        (any-change nil))
    (dolist (p params) (incf (gethash (var-to-reg p) def-counts 0)))
    (dolist (r regions) (setf (gethash (car r) addr-taken) t))
    (dolist (b blocks)
      (setf (gethash (second b) bmap) b)
      (dolist (op (third b))
        (let ((k (second op)) (d (third op)))
          (when (eq k :lea-local)
            (setf (gethash (fourth op) addr-taken) t))
          (unless (member k '(:store-idx :store-off :store-global :store-f80
                              :vstore-idx-f64 :memcpy :memzero :va-start :va-arg-agg)
                          :test #'eq)
            (when (reg-operand-p d)
              (incf (gethash d def-counts 0)))))))
    (labels ((ssa-inv-p (v)
               (and (reg-operand-p v)
                    (not (gethash v addr-taken))
                    (= (gethash v def-counts 0) 1)))
             (all-operands-inv-p (xs)
               (every (lambda (x) (or (not (reg-operand-p x)) (ssa-inv-p x))) xs))
             (dom-cse-key (op)
               (let ((k (second op)) (as (cdddr op)))
                 (case k
                   ((:lea-global :lea-str :lea-fn :lea-local)
                    (list k (first as)))
                   (:add-off
                    (when (all-operands-inv-p (list (first as)))
                      (list k (first as) (second as))))
                   (:cast
                    (when (all-operands-inv-p (list (first as)))
                      (list* k (first as) (cdr as))))
                   ((:add :mul :and :or :xor)
                    (let ((a (first as)) (b (second as)) (w (or (third as) 4)))
                      (when (all-operands-inv-p (list a b))
                        (let ((ka (format nil "~S" a)) (kb (format nil "~S" b)))
                          (if (string<= ka kb)
                              (list k a b w)
                              (list k b a w))))))
                   ((:sub :shl :shr :rol :neg :bitnot)
                    (when (all-operands-inv-p as)
                      (cons k as)))
                   (otherwise nil)))))
      (multiple-value-bind (idom dom-children) (compute-cfg-dominators blocks)
        (declare (ignore idom))
        (labels ((walk (lbl cenv kmap ubound add-off-defs expr-table)
                   (let ((blk (gethash lbl bmap)))
                     (when blk
                       (let ((c2 (copy-ht cenv))
                             (k2 (copy-ht kmap))
                             (u2 (copy-ht ubound))
                             (o2 (copy-ht add-off-defs))
                             (e2 (copy-ht expr-table))
                             (out-ops '()))
                         (labels ((sub-copy (v)
                                    (let ((c (and (reg-operand-p v) (gethash v k2))))
                                      (if c c v)))
                                  (sub-val (v)
                                    (let* ((v1 (sub-copy v))
                                           (c  (and (reg-operand-p v1) (gethash v1 c2))))
                                      (if c c v1)))
                                  (val-ubound (v)
                                    (cond
                                      ((and (integerp v) (>= v 0)) (integer-length v))
                                      ((reg-operand-p v) (gethash v u2))
                                      (t nil))))
                           (dolist (op (third blk))
                             (let* ((k (second op))
                                    (d (third op))
                                    (as (cdddr op))
                                    (nop op))
                               ;; Apply inherited dominating facts (cross-block CSE, redundant cast,
                               ;; nested add-off, and SSA-invariant constant/copy substitution)
                               (case k
                                 (:cast
                                  (let ((s  (sub-val (first as)))
                                        (sw (second as)) (ss (third as))
                                        (dw (fourth as)) (ds (fifth as)))
                                    (cond
                                      ((and (reg-operand-p s) (integerp sw) (integerp ss)
                                            (integerp dw) (integerp ds)
                                            (let ((us (val-ubound s)))
                                              (and us
                                                   (if (= ss 0) (<= us (* 8 sw)) (< us (* 8 sw)))
                                                   (if (= ds 0) (<= us (* 8 dw)) (< us (* 8 dw))))))
                                       (setf nop (if (equal d s) nil `(cfg-op :mov ,d ,s))
                                             any-change t))
                                      ((not (equal s (first as)))
                                       (setf nop `(cfg-op :cast ,d ,s ,sw ,ss ,dw ,ds)
                                             any-change t)))))
                                 (:add-off
                                  (let* ((base (sub-copy (first as)))
                                         (off  (second as))
                                         (prev (and (reg-operand-p base) (gethash base o2))))
                                    (cond
                                      ((and prev (integerp off)
                                            (<= (- #x80000000) (+ (cdr prev) off) #x7FFFFFFF))
                                       (setf nop `(cfg-op :add-off ,d ,(car prev) ,(+ (cdr prev) off))
                                             any-change t))
                                      ((not (equal base (first as)))
                                       (setf nop `(cfg-op :add-off ,d ,base ,off)
                                             any-change t)))))
                                 (:load-off
                                  (let* ((base (sub-copy (first as)))
                                         (off  (second as))
                                         (prev (and (reg-operand-p base) (gethash base o2))))
                                    (cond
                                      ((and prev (integerp off)
                                            (<= (- #x80000000) (+ (cdr prev) off) #x7FFFFFFF))
                                       (setf nop `(cfg-op :load-off ,d ,(car prev) ,(+ (cdr prev) off) ,@(cddr as))
                                             any-change t))
                                      ((not (equal base (first as)))
                                       (setf nop `(cfg-op :load-off ,d ,base ,@(cdr as))
                                             any-change t)))))
                                 (:store-off
                                  (let* ((val  (sub-val d))
                                         (base (sub-copy (first as)))
                                         (off  (second as))
                                         (prev (and (reg-operand-p base) (gethash base o2))))
                                    (cond
                                      ((and prev (integerp off)
                                            (<= (- #x80000000) (+ (cdr prev) off) #x7FFFFFFF))
                                       (setf nop `(cfg-op :store-off ,val ,(car prev) ,(+ (cdr prev) off) ,@(cddr as))
                                             any-change t))
                                      ((or (not (equal val d)) (not (equal base (first as))))
                                       (setf nop `(cfg-op :store-off ,val ,base ,@(cdr as))
                                             any-change t)))))
                                 (:mov
                                  (let ((v (sub-val (first as))))
                                    (unless (equal v (first as))
                                      (setf nop (if (equal d v) nil `(cfg-op :mov ,d ,v))
                                            any-change t))))
                                 ((:add :sub :mul :and :or :xor :shl :shr :rol)
                                  (let ((a (sub-val (first as)))
                                        (b (sub-val (second as))))
                                    (when (or (not (equal a (first as))) (not (equal b (second as))))
                                      (setf nop `(cfg-op ,k ,d ,a ,b ,@(cddr as))
                                            any-change t))))
                                 (:cmp
                                  (let ((a (sub-val (second as)))
                                        (b (sub-val (third as))))
                                    (when (or (not (equal a (second as))) (not (equal b (third as))))
                                      (setf nop `(cfg-op :cmp ,d ,(first as) ,a ,b ,@(cdddr as))
                                            any-change t))))
                                 (:test
                                  (let ((a (sub-val (second as)))
                                        (b (sub-val (third as))))
                                    (when (or (not (equal a (second as))) (not (equal b (third as))))
                                      (setf nop `(cfg-op :test ,d ,(first as) ,a ,b ,@(cdddr as))
                                            any-change t))))
                                 (:load-idx
                                  (let ((base (sub-copy (first as)))
                                        (idx  (sub-val (second as))))
                                    (when (or (not (equal base (first as))) (not (equal idx (second as))))
                                      (setf nop `(cfg-op :load-idx ,d ,base ,idx ,@(cddr as))
                                            any-change t))))
                                 (:store-idx
                                  (let ((val  (sub-val d))
                                        (base (sub-copy (first as)))
                                        (idx  (sub-val (second as))))
                                    (when (or (not (equal val d))
                                              (not (equal base (first as)))
                                              (not (equal idx (second as))))
                                      (setf nop `(cfg-op :store-idx ,val ,base ,idx ,@(cddr as))
                                            any-change t)))))
                               ;; Cross-block CSE lookup in dominating expression table
                               (when nop
                                 (let ((ck (dom-cse-key nop)))
                                   (when ck
                                     (let ((prev (gethash ck e2)))
                                       (when prev
                                         (setf nop (if (equal (third nop) prev)
                                                       nil
                                                       `(cfg-op :mov ,(third nop) ,prev))
                                               any-change t))))))
                               ;; Record new SSA-invariant dominating facts
                               (when nop
                                 (push nop out-ops)
                                 (let ((nk (second nop)) (nd (third nop)) (na (cdddr nop)))
                                   (when (ssa-inv-p nd)
                                     (let ((ck (dom-cse-key nop)))
                                       (when (and ck (not (gethash ck e2)))
                                         (setf (gethash ck e2) nd)))
                                     (case nk
                                       (:mov
                                        (let ((src (first na)))
                                          (cond
                                            ((integerp src)
                                             (setf (gethash nd c2) src)
                                             (when (>= src 0)
                                               (setf (gethash nd u2) (integer-length src))))
                                            ((ssa-inv-p src)
                                             (setf (gethash nd k2) src)
                                             (let ((su (gethash src u2)))
                                               (when su (setf (gethash nd u2) su)))))))
                                       (:add-off
                                        (when (and (ssa-inv-p (first na)) (integerp (second na)))
                                          (setf (gethash nd o2) (cons (first na) (second na)))))
                                       ((:cmp :test :fcmp)
                                        (setf (gethash nd u2) 1))
                                       (:and
                                        (let ((a (first na)) (b (second na)) (w (or (third na) 4)))
                                          (let ((u (cond
                                                     ((and (integerp b) (>= b 0)) (integer-length (opt-mask-u w b)))
                                                     ((and (integerp a) (>= a 0)) (integer-length (opt-mask-u w a)))
                                                     (t (let ((ua (val-ubound a)) (ub (val-ubound b)))
                                                          (cond ((and ua ub) (min ua ub))
                                                                (ua ua) (ub ub) (t nil)))))))
                                            (when u (setf (gethash nd u2) u)))))
                                       (:shr
                                        (let ((b (second na)) (w (or (third na) 4)) (sgn (or (fourth na) 1)))
                                          (when (and (= sgn 0) (integerp b) (> b 0) (< b (* 8 w)))
                                            (setf (gethash nd u2) (- (* 8 w) b)))))
                                       (:cast
                                        (let ((dw (fourth na)) (ds (fifth na)))
                                          (when (and (eql ds 0) (integerp dw) (<= dw 4))
                                            (setf (gethash nd u2) (* 8 dw)))))
                                       ((:load-idx :load-off)
                                        (let ((sz (third na)) (sgn (fourth na)))
                                          (when (and (eql sgn 0) (integerp sz) (<= sz 4))
                                            (setf (gethash nd u2) (* 8 sz)))))
                                       (:load-global
                                        (let ((sz (second na)) (sgn (third na)))
                                          (when (and (eql sgn 0) (integerp sz) (<= sz 4))
                                            (setf (gethash nd u2) (* 8 sz)))))
                                       (:select
                                        (let ((ut (val-ubound (second na)))
                                              (uf (val-ubound (third na))))
                                          (when (and ut uf) (setf (gethash nd u2) (max ut uf)))))))))))
                           (let* ((term (fourth blk))
                                  (new-term
                                    (case (car term)
                                      (cfg-br
                                       (let ((cv (sub-val (second term))))
                                         (cond
                                           ((integerp cv)
                                            (setf any-change t)
                                            `(cfg-jmp ,(if (zerop cv) (fourth term) (third term))))
                                           ((not (equal cv (second term)))
                                            (setf any-change t)
                                            `(cfg-br ,cv ,(third term) ,(fourth term)))
                                           (t term))))
                                      (cfg-ret
                                       (let ((rv (sub-val (second term))))
                                         (if (not (equal rv (second term)))
                                             (progn (setf any-change t) `(cfg-ret ,rv))
                                             term)))
                                      (otherwise term))))
                             (setf (gethash lbl rewritten)
                                   `(cfg-block ,lbl ,(nreverse out-ops) ,new-term))))
                         (dolist (child (gethash lbl dom-children))
                           (walk child c2 k2 u2 o2 e2)))))))
          (walk (second (first blocks))
                (make-hash-table :test #'equal)
                (make-hash-table :test #'equal)
                (make-hash-table :test #'equal)
                (make-hash-table :test #'equal)
                (make-hash-table :test #'equal))))
      (if any-change
          (let ((new-blocks (mapcar (lambda (b) (or (gethash (second b) rewritten) b)) blocks)))
            (optimize-cfg-blocks new-blocks regions))
          blocks))))

(defun apply-self-tco (fname params regions blocks)
  "Convert self-tail-recursive calls in BLOCKS into parallel parameter copies + jump to entry block.
Returns (values new-blocks extra-locals)."
  (when (or (null blocks) regions)
    (return-from apply-self-tco (values blocks nil)))
  ;; Bail if function takes local addresses or uses varargs
  (dolist (b blocks)
    (dolist (op (third b))
      (when (member (second op) '(:lea-local :va-start :alloca) :test #'eq)
        (return-from apply-self-tco (values blocks nil)))))
  (let* ((fn-sig    (and *last-mod-env* (gethash fname (mod-env-fns *last-mod-env*))))
         (fn-void-p (and fn-sig (equal (second fn-sig) '(:void))))
         (blk-map   (make-hash-table :test #'equal))
         (entry-lbl (second (first blocks)))
         (param-regs (mapcar #'var-to-reg params))
         (tco-id 0)
         (extra-locals '()))
    (dolist (b blocks) (setf (gethash (second b) blk-map) b))
    (labels ((tail-ret-val (term &optional (depth 0))
               (cond
                 ((> depth 4) (values nil nil))
                 ((eq (car term) 'cfg-ret) (values t (second term)))
                 ((eq (car term) 'cfg-jmp)
                  (let ((tb (gethash (second term) blk-map)))
                    (if (and tb
                             (or (null (third tb))
                                 (and fn-void-p
                                      (every (lambda (op)
                                               (and (eq (second op) :mov)
                                                    (temp-reg-p (third op))))
                                             (third tb)))))
                        (tail-ret-val (fourth tb) (1+ depth))
                        (values nil nil))))
                 (t (values nil nil)))))
      (let ((new-blocks
              (mapcar
               (lambda (b)
                 (let* ((ops  (third b))
                        (term (fourth b))
                        (last-op (car (last ops))))
                   (if (and last-op (eq (second last-op) :call))
                       (let* ((dst       (third last-op))
                              (args      (cdddr last-op))
                              (callee    (first args))
                              (var-p     (third args))
                              (arg-specs (fourth args))
                              (ret-cls   (or (fifth args) :gp)))
                         (multiple-value-bind (is-ret rval) (tail-ret-val term)
                           (if (and is-ret
                                    (string= callee fname)
                                    (eql var-p 0)
                                    (= (length arg-specs) (length params))
                                    (not (eq ret-cls :sret))
                                    (not (and (consp ret-cls) (eq (car ret-cls) :agg-ret)))
                                    (notany (lambda (a) (and (consp a) (eq (second a) :agg))) arg-specs)
                                    (or (equal rval dst)
                                        fn-void-p))
                               (let* ((arg-vals (mapcar (lambda (a) (if (consp a) (first a) a)) arg-specs))
                                      (pairs (loop for pr in param-regs
                                                   for av in arg-vals
                                                   unless (equal pr av)
                                                   collect (cons pr av)))
                                      (copy-ops
                                        (cond
                                          ((null pairs) nil)
                                          ((= (length pairs) 1)
                                           (list `(cfg-op :mov ,(caar pairs) ,(cdar pairs))))
                                          (t
                                           (let ((cin '()) (cout '()))
                                             (dolist (p pairs)
                                               (let ((tmp (format nil "%t_tco_~D" (incf tco-id))))
                                                 (push tmp extra-locals)
                                                 (push `(cfg-op :mov ,tmp ,(cdr p)) cin)
                                                 (push `(cfg-op :mov ,(car p) ,tmp) cout)))
                                             (append (nreverse cin) (nreverse cout)))))))
                                 `(cfg-block ,(second b)
                                             ,(append (butlast ops) copy-ops)
                                             (cfg-jmp ,entry-lbl)))
                               b)))
                       b)))
               blocks)))
        (values new-blocks (nreverse extra-locals))))))

(defun apply-inner-licm (blocks regions)
  "Hoist pure, non-trapping, single-def loop-invariant ops out of single-entry natural loops
into a fresh preheader block."
  (when (< (length blocks) 3)
    (return-from apply-inner-licm blocks))
  (let ((hoist-kinds '(:add :sub :mul :and :or :xor :shl :shr :rol :neg :bitnot :cast
                       :add-off :lea-local :lea-global :lea-str :lea-fn :fadd :fsub :fmul :fneg))
        (addr-taken (make-hash-table :test #'equal))
        (fn-defs    (make-hash-table :test #'equal))
        (existing-lbls (make-hash-table :test #'equal)))
    (dolist (r regions) (setf (gethash (car r) addr-taken) t))
    (dolist (b blocks)
      (setf (gethash (second b) existing-lbls) t)
      (dolist (op (third b))
        (when (eq (second op) :lea-local)
          (setf (gethash (fourth op) addr-taken) t))
        (unless (member (second op) '(:store-idx :store-off :store-global :store-f80 :memcpy :memzero :va-start :va-arg-agg) :test #'eq)
          (when (reg-operand-p (third op))
            (incf (gethash (third op) fn-defs 0))))))
    ;; Compute block indices and predecessors
    (let ((blk-idx (make-hash-table :test #'equal))
          (preds   (make-hash-table :test #'equal))
          (blk-map (make-hash-table :test #'equal)))
      (loop for b in blocks for i from 0
            do (setf (gethash (second b) blk-idx) i
                     (gethash (second b) blk-map) b))
      (dolist (b blocks)
        (let ((lbl (second b)) (term (fourth b)))
          (case (car term)
            (cfg-jmp (pushnew lbl (gethash (second term) preds) :test #'string=))
            (cfg-br  (pushnew lbl (gethash (third term) preds) :test #'string=)
                     (pushnew lbl (gethash (fourth term) preds) :test #'string=)))))
      ;; Scan candidate headers from innermost (highest index) to outermost (index >= 1)
      (let ((headers (loop for b in (reverse (cdr blocks)) collect (second b))))
        (dolist (h-lbl headers)
          (let* ((hi (gethash h-lbl blk-idx -1))
                 (h-preds (gethash h-lbl preds))
                 (back-preds (remove-if-not (lambda (pl) (>= (gethash pl blk-idx -1) hi)) h-preds)))
            (when back-preds
              ;; Reverse BFS from back-preds stopping at h-lbl
              (let ((body-set (make-hash-table :test #'equal))
                    (queue (copy-list back-preds)))
                (setf (gethash h-lbl body-set) t)
                (dolist (p back-preds) (setf (gethash p body-set) t))
                (loop while queue
                      do (let ((cur (pop queue)))
                           (unless (string= cur h-lbl)
                             (dolist (pr (gethash cur preds))
                               (unless (gethash pr body-set)
                                 (setf (gethash pr body-set) t)
                                 (push pr queue))))))
                (let ((out-preds (remove-if (lambda (pl) (gethash pl body-set)) h-preds))
                      (single-entry (not (gethash (second (first blocks)) body-set))))
                  (when single-entry
                    (maphash (lambda (bl v)
                               (declare (ignore v))
                               (unless (string= bl h-lbl)
                                 (dolist (pr (gethash bl preds))
                                   (unless (gethash pr body-set)
                                     (setf single-entry nil)))))
                             body-set))
                  (when (and single-entry out-preds)
                    ;; Collect all registers written inside loop body
                    (let ((loop-mod (make-hash-table :test #'equal))
                          (hoisted '())
                          (hoisted-keys (make-hash-table :test #'equal))
                          (dedup-map (make-hash-table :test #'equal))
                          (removed (make-hash-table :test #'eq)))
                      (dolist (b blocks)
                        (when (gethash (second b) body-set)
                          (dolist (op (third b))
                            (unless (member (second op) '(:store-idx :store-off :store-global :store-f80 :memcpy :memzero :va-start :va-arg-agg) :test #'eq)
                              (when (reg-operand-p (third op))
                                (setf (gethash (third op) loop-mod) t))))))
                      ;; Up to 3 fixed-point rounds of hoisting (with hoisted-op deduplication)
                      (dotimes (round 3)
                        (declare (ignore round))
                        (let ((changed nil))
                          (dolist (b blocks)
                            (when (gethash (second b) body-set)
                              (dolist (op (third b))
                                (when (and (not (gethash op removed))
                                           (member (second op) hoist-kinds :test #'eq)
                                           (temp-reg-p (third op))
                                           (not (gethash (third op) addr-taken))
                                           (= (gethash (third op) fn-defs 0) 1)
                                           (every (lambda (r)
                                                    (and (not (gethash r loop-mod))
                                                         (not (gethash r addr-taken))))
                                                  (collect-regs-in-list (cdddr op))))
                                  (setf (gethash op removed) t)
                                  (remhash (third op) loop-mod)
                                  (let* ((remapped-args (mapcar (lambda (x) (if (reg-operand-p x) (or (gethash x dedup-map) x) x))
                                                                (cdddr op)))
                                         (hkey (cons (second op) remapped-args))
                                         (prev-dst (gethash hkey hoisted-keys)))
                                    (if prev-dst
                                        (setf (gethash (third op) dedup-map) prev-dst)
                                        (let ((nop `(cfg-op ,(second op) ,(third op) ,@remapped-args)))
                                          (setf (gethash hkey hoisted-keys) (third op))
                                          (push nop hoisted))))
                                  (setf changed t)))))
                          (unless changed (return))))
                      (when hoisted
                        ;; Apply dedup-map across blocks if any duplicate hoisted ops were merged
                        (when (> (hash-table-count dedup-map) 0)
                          (labels ((sub-dedup (x)
                                     (cond
                                       ((reg-operand-p x) (or (gethash x dedup-map) x))
                                       ((consp x) (cons (sub-dedup (car x)) (sub-dedup (cdr x))))
                                       (t x))))
                            (setf blocks
                                  (mapcar (lambda (b)
                                            `(cfg-block ,(second b)
                                                        ,(mapcar (lambda (op)
                                                                   (if (gethash op removed)
                                                                       op
                                                                       (let ((k (second op)) (d (third op)) (as (cdddr op)))
                                                                         (if (member k '(:store-idx :store-off :store-global :store-f80 :memcpy :memzero) :test #'eq)
                                                                             `(cfg-op ,k ,(sub-dedup d) ,@(sub-dedup as))
                                                                             `(cfg-op ,k ,d ,@(sub-dedup as))))))
                                                                 (third b))
                                                        ,(let ((tm (fourth b)))
                                                           (case (car tm)
                                                             (cfg-br  `(cfg-br ,(sub-dedup (second tm)) ,(third tm) ,(fourth tm)))
                                                             (cfg-ret `(cfg-ret ,(sub-dedup (second tm))))
                                                             (otherwise tm)))))
                                          blocks))))
                        ;; Build unique preheader label
                        (let ((pre-lbl (format nil "~A_pre" h-lbl)))
                          (loop while (gethash pre-lbl existing-lbls)
                                do (setf pre-lbl (format nil "~A_p" pre-lbl)))
                          (setf (gethash pre-lbl existing-lbls) t)
                          ;; Rewrite outside predecessors to jump to preheader, strip hoisted ops, insert preheader
                          (let ((out-set (make-hash-table :test #'equal))
                                (new-blocks '()))
                            (dolist (op-lbl out-preds) (setf (gethash op-lbl out-set) t))
                            (dolist (b blocks)
                              (let* ((bl (second b))
                                     (ops (if (gethash bl body-set)
                                              (remove-if (lambda (op) (gethash op removed)) (third b))
                                              (third b)))
                                     (term (fourth b))
                                     (new-term
                                       (if (gethash bl out-set)
                                           (case (car term)
                                             (cfg-jmp (if (string= (second term) h-lbl) `(cfg-jmp ,pre-lbl) term))
                                             (cfg-br  `(cfg-br ,(second term)
                                                               ,(if (string= (third term) h-lbl) pre-lbl (third term))
                                                               ,(if (string= (fourth term) h-lbl) pre-lbl (fourth term))))
                                             (otherwise term))
                                           term)))
                                (when (string= bl h-lbl)
                                  (push `(cfg-block ,pre-lbl ,(nreverse hoisted) (cfg-jmp ,h-lbl)) new-blocks))
                                (push `(cfg-block ,bl ,ops ,new-term) new-blocks)))
                            (setf blocks (nreverse new-blocks))
                            ;; Refresh indices & preds for any outer loop headers
                            (clrhash blk-idx) (clrhash preds) (clrhash blk-map)
                            (loop for b in blocks for i from 0
                                  do (setf (gethash (second b) blk-idx) i
                                           (gethash (second b) blk-map) b))
                            (dolist (b blocks)
                              (let ((lbl (second b)) (term (fourth b)))
                                (case (car term)
                                  (cfg-jmp (pushnew lbl (gethash (second term) preds) :test #'string=))
                                  (cfg-br  (pushnew lbl (gethash (third term) preds) :test #'string=)
                                           (pushnew lbl (gethash (fourth term) preds) :test #'string=))))))))))))))))
        blocks)))

(defun chord-offset-sig (off def-map)
  "Canonical structural signature for a loop-invariant offset operand (reg or integer)."
  (cond
    ((integerp off) (list :const off))
    ((reg-operand-p off)
     (let ((def (gethash off def-map)))
       (if (and def (member (second def) '(:mul :add :sub :shl :cast :mov) :test #'eq))
           (cons (second def) (cdddr def))
           (list :reg off))))
    (t (list :other off))))

(defun apply-chord-vectorization (blocks regions locals)
  "Phase A (Chords): 2-wide SSE2 double-precision SIMD vectorization of unit-stride
counted inner loops (`while` and `for`), triggered automatically when array bases are
provably disjoint (distinct malloc/calloc/local/global allocations) or explicitly via
`#pragma canto chord`. Emits overflow-safe vector loop + original scalar epilogue."
  (when (< (length blocks) 3)
    (return-from apply-chord-vectorization (values blocks locals)))
  (let ((addr-taken    (make-hash-table :test #'equal))
        (fn-def-cnt    (make-hash-table :test #'equal))
        (def-map       (make-hash-table :test #'equal))
        (existing-lbls (make-hash-table :test #'equal))
        (blk-map       (make-hash-table :test #'equal))
        (preds         (make-hash-table :test #'equal))
        (base-origins  (make-hash-table :test #'equal))
        (alloc-seq     0)
        (chord-seq     0)
        (extra-locals  '()))
    (dolist (r regions) (setf (gethash (car r) addr-taken) t))
    (dolist (b blocks)
      (let ((lbl (second b)) (term (fourth b)))
        (setf (gethash lbl existing-lbls) t
              (gethash lbl blk-map) b)
        (case (car term)
          (cfg-jmp (pushnew lbl (gethash (second term) preds) :test #'string=))
          (cfg-br  (pushnew lbl (gethash (third term) preds) :test #'string=)
                   (pushnew lbl (gethash (fourth term) preds) :test #'string=)))
        (dolist (op (third b))
          (when (eq (second op) :lea-local)
            (setf (gethash (fourth op) addr-taken) t))
          (unless (member (second op) '(:store-idx :vstore-idx-f64 :store-off :store-global :store-f80
                                        :memcpy :memzero :va-start :va-arg-agg) :test #'eq)
            (when (reg-operand-p (third op))
              (incf (gethash (third op) fn-def-cnt 0))
              (setf (gethash (third op) def-map) op))))))
    ;; Remove multi-def regs from def-map
    (maphash (lambda (r cnt) (when (> cnt 1) (remhash r def-map))) fn-def-cnt)
    ;; Compute provably disjoint allocation origins (malloc/calloc, lea-local, lea-global)
    (dolist (b blocks)
      (dolist (op (third b))
        (let ((kind (second op)) (dst (third op)) (args (cdddr op)))
          (when (and (reg-operand-p dst) (= (gethash dst fn-def-cnt 0) 1))
            (cond
              ((and (eq kind :call) (member (first args) '("malloc" "calloc") :test #'string=))
               (incf alloc-seq)
               (setf (gethash dst base-origins) (list :alloc alloc-seq)))
              ((eq kind :lea-local)
               (setf (gethash dst base-origins) (list :local (first args))))
              ((eq kind :lea-global)
               (setf (gethash dst base-origins) (list :global (first args)))))))))
    ;; Propagate origins through single-def :mov / :cast (3 rounds)
    (dotimes (round 3)
      (declare (ignore round))
      (dolist (b blocks)
        (dolist (op (third b))
          (let ((kind (second op)) (dst (third op)) (args (cdddr op)))
            (when (and (member kind '(:mov :cast) :test #'eq)
                       (reg-operand-p dst)
                       (= (gethash dst fn-def-cnt 0) 1)
                       (not (gethash dst base-origins))
                       (reg-operand-p (first args))
                       (gethash (first args) base-origins))
              (setf (gethash dst base-origins) (gethash (first args) base-origins)))))))
    (labels ((fresh-lbl (base)
               (let ((lbl base))
                 (loop while (gethash lbl existing-lbls)
                       do (setf lbl (format nil "~A_~D" base (incf chord-seq))))
                 (setf (gethash lbl existing-lbls) t)
                 lbl))
             (fresh-tmp (pfx)
               (let ((r (format nil "%t_ch~D_~A" (incf chord-seq) pfx)))
                 (push r extra-locals)
                 r)))
      (let ((transformed-headers (make-hash-table :test #'equal)))
        (dolist (h-blk (copy-list blocks))
          (let* ((h-lbl (second h-blk))
                 (h-ops (third h-blk))
                 (h-term (fourth h-blk)))
            (when (and (not (gethash h-lbl transformed-headers))
                       (= (length h-ops) 1)
                       (eq (second (first h-ops)) :cmp)
                       (eq (fourth (first h-ops)) :lt)
                       (eq (car h-term) 'cfg-br)
                       (equal (second h-term) (third (first h-ops))))
              (let* ((cmp-op   (first h-ops))
                     (iv       (fifth cmp-op))
                     (limit    (sixth cmp-op))
                     (cmp-w    (or (seventh cmp-op) 4))
                     (cmp-sgn  (if (eighth cmp-op) (eighth cmp-op) 1))
                     (b-lbl    (third h-term))
                     (b-blk    (gethash b-lbl blk-map)))
                (when (and b-blk
                           (reg-operand-p iv)
                           (not (gethash iv addr-taken))
                           (equal (gethash b-lbl preds) (list h-lbl)))
                  ;; Accept 2-block `while` (B -> H) or 3-block `for` (B -> S -> H)
                  (let* ((b-term (fourth b-blk))
                         (s-lbl  (when (and (eq (car b-term) 'cfg-jmp)
                                            (not (string= (second b-term) h-lbl)))
                                   (second b-term)))
                         (s-blk  (when s-lbl (gethash s-lbl blk-map)))
                         (valid-shape
                           (or (and (eq (car b-term) 'cfg-jmp) (string= (second b-term) h-lbl))
                               (and s-blk
                                    (equal (gethash s-lbl preds) (list b-lbl))
                                    (eq (car (fourth s-blk)) 'cfg-jmp)
                                    (string= (second (fourth s-blk)) h-lbl)))))
                    (when valid-shape
                      (let* ((loop-set (if s-lbl (list h-lbl b-lbl s-lbl) (list h-lbl b-lbl)))
                             (body-ops (if s-blk (append (third b-blk) (third s-blk)) (third b-blk)))
                             (body-defs (make-hash-table :test #'equal))
                             (outside-uses (make-hash-table :test #'equal)))
                        (dolist (op body-ops)
                          (unless (member (second op) '(:store-idx :vstore-idx-f64 :store-off :store-global :store-f80
                                                        :memcpy :memzero :va-start :va-arg-agg) :test #'eq)
                            (when (reg-operand-p (third op))
                              (setf (gethash (third op) body-defs) t))))
                        (dolist (ob blocks)
                          (unless (member (second ob) loop-set :test #'string=)
                            (dolist (op (third ob))
                              (dolist (r (collect-regs-in-list (cddr op)))
                                (setf (gethash r outside-uses) t)))
                            (dolist (r (collect-regs-in-list (cdr (fourth ob))))
                              (setf (gethash r outside-uses) t))))
                        (let ((inv-ok (lambda (x)
                                        (or (integerp x)
                                            (and (reg-operand-p x)
                                                 (not (equal x iv))
                                                 (not (gethash x body-defs))
                                                 (not (gethash x addr-taken))))))
                              (idx-map (make-hash-table :test #'equal))
                              (vec-regs (make-hash-table :test #'equal))
                              (broadcast-scalars '())
                              (load-sites '())
                              (store-sites '())
                              (arith-cnt 0)
                              (iv-step-op nil)
                              (iv-step-w cmp-w)
                              (ok t))
                          (when (or (not (funcall inv-ok limit))
                                    (not (reg-operand-p limit)))
                            ;; Allow integer limit too if >= 2, otherwise ok
                            (unless (and (integerp limit) (>= limit 2))
                              (unless (funcall inv-ok limit) (setf ok nil))))
                          ;; Validate every op in body-ops in order
                          (dolist (op body-ops)
                            (when ok
                              (let ((kind (second op)) (dst (third op)) (args (cdddr op)))
                                (cond
                                  ;; IV step: iv = iv + 1 (must be unique and last use of iv)
                                  ((and (eq kind :add)
                                        (equal dst iv)
                                        (null iv-step-op)
                                        (or (and (equal (first args) iv) (eql (second args) 1))
                                            (and (eql (first args) 1) (equal (second args) iv))))
                                   (setf iv-step-op op
                                         iv-step-w (or (third args) cmp-w)))
                                  ;; No ops may use iv after iv-step-op
                                  (iv-step-op (setf ok nil))
                                  ;; Index add: idx = off + iv | iv + off
                                  ((and (eq kind :add)
                                        (temp-reg-p dst)
                                        (not (gethash dst outside-uses))
                                        (or (and (equal (first args) iv) (funcall inv-ok (second args)))
                                            (and (equal (second args) iv) (funcall inv-ok (first args)))))
                                   (let ((off (if (equal (first args) iv) (second args) (first args))))
                                     (setf (gethash dst idx-map)
                                           (list off (or (third args) 4) (chord-offset-sig off def-map)))))
                                  ;; Double load: load-idx dst base idx 8 ...
                                  ((and (eq kind :load-idx)
                                        (temp-reg-p dst)
                                        (not (gethash dst outside-uses))
                                        (eql (third args) 8)
                                        (funcall inv-ok (first args))
                                        (or (equal (second args) iv) (gethash (second args) idx-map)))
                                   (let* ((base (first args))
                                          (idx  (second args))
                                          (osig (if (equal idx iv) '(:const 0) (third (gethash idx idx-map)))))
                                     (setf (gethash dst vec-regs) t)
                                     (push (cons base osig) load-sites)))
                                  ;; Double arithmetic: fadd/fsub/fmul width 8
                                  ((and (member kind '(:fadd :fsub :fmul) :test #'eq)
                                        (temp-reg-p dst)
                                        (not (gethash dst outside-uses))
                                        (eql (third args) 8)
                                        (or (gethash (first args) vec-regs) (funcall inv-ok (first args)))
                                        (or (gethash (second args) vec-regs) (funcall inv-ok (second args))))
                                   (unless (gethash (first args) vec-regs)
                                     (pushnew (first args) broadcast-scalars :test #'equal))
                                   (unless (gethash (second args) vec-regs)
                                     (pushnew (second args) broadcast-scalars :test #'equal))
                                   (setf (gethash dst vec-regs) t)
                                   (incf arith-cnt))
                                  ;; Double store: store-idx val base idx 8 ...
                                  ((and (eq kind :store-idx)
                                        (gethash dst vec-regs)
                                        (eql (third args) 8)
                                        (funcall inv-ok (first args))
                                        (or (equal (second args) iv) (gethash (second args) idx-map)))
                                   (let* ((base (first args))
                                          (idx  (second args))
                                          (osig (if (equal idx iv) '(:const 0) (third (gethash idx idx-map)))))
                                     (push (cons base osig) store-sites)))
                                  (t (setf ok nil))))))
                          ;; Require iv step, >= 1 store, >= 1 FP vector arith, and alias safety
                          (when (and ok iv-step-op store-sites (> arith-cnt 0))
                            (let ((hint-p (gethash h-lbl *chord-hint-loops*))
                                  (alias-safe t))
                              (unless hint-p
                                (dolist (ss store-sites)
                                  (dolist (ls load-sites)
                                    (let ((sb (car ss)) (so (cdr ss))
                                          (lb (car ls)) (lo (cdr ls)))
                                      (unless (or (and (equal sb lb) (equal so lo))
                                                  (let ((o1 (gethash sb base-origins))
                                                        (o2 (gethash lb base-origins)))
                                                    (and o1 o2 (not (equal o1 o2)))))
                                        (setf alias-safe nil)))))
                                ;; Multiple stores to same base must share same offset
                                (loop for (s1 . rest-s) on store-sites
                                      do (dolist (s2 rest-s)
                                           (when (and (equal (car s1) (car s2))
                                                      (not (equal (cdr s1) (cdr s2))))
                                             (setf alias-safe nil)))))
                              (when alias-safe
                                (setf (gethash h-lbl transformed-headers) t)
                                ;; Build overflow-safe 2x pointer-bumped vector loop (4 doubles/iter = 1 couplet/vec)
                                ;; falling into scalar H for remaining 0..3 elements.
                                (let* ((vchk-lbl (fresh-lbl (format nil "~A_vchk" h-lbl)))
                                       (vpre-lbl (fresh-lbl (format nil "~A_vpre" h-lbl)))
                                       (vhdr-lbl (fresh-lbl (format nil "~A_vec" h-lbl)))
                                       (vbody-lbl (fresh-lbl (format nil "~A_vbody" h-lbl)))
                                       (ok-reg   (fresh-tmp "ok"))
                                       (vlim-reg (fresh-tmp "lim"))
                                       (vcmp-reg (fresh-tmp "cmp"))
                                       (iv64-reg (if (= cmp-w 8) iv (fresh-tmp "iv64")))
                                       (bcast-map (make-hash-table :test #'equal))
                                       (row-ptr-map (make-hash-table :test #'equal))
                                       (bumped-ptrs '())
                                       (vpre-ops  (list `(cfg-op :sub ,vlim-reg ,limit 3 ,cmp-w)))
                                       (vbody-ops '()))
                                  (unless (= cmp-w 8)
                                    (push `(cfg-op :cast ,iv64-reg ,iv ,cmp-w ,cmp-sgn 8 1) vpre-ops))
                                  ;; Emit scalar->vector broadcasts in vpre-lbl
                                  (dolist (sc (reverse broadcast-scalars))
                                    (let ((vb (fresh-tmp "bc")))
                                      (setf (gethash sc bcast-map) vb)
                                      (push `(cfg-op :vbroadcast-f64 ,vb ,sc) vpre-ops)))
                                  ;; Hoist base + (off + iv)*8 row pointers into vpre-lbl (pointer-bumped Chords)
                                  (flet ((resolve-row-ptr (base idx)
                                           (let* ((key (if (equal idx iv)
                                                           (list base :direct)
                                                           (let ((info (gethash idx idx-map)))
                                                             (list base (second info) (third info))))))
                                             (or (gethash key row-ptr-map)
                                                 (let ((rptr (fresh-tmp "rptr")))
                                                   (if (equal idx iv)
                                                       (let ((boff (fresh-tmp "boff")))
                                                         (push `(cfg-op :shl ,boff ,iv64-reg 3 8) vpre-ops)
                                                         (push `(cfg-op :add ,rptr ,base ,boff 8) vpre-ops))
                                                       (let* ((info  (gethash idx idx-map))
                                                              (off   (first info))
                                                              (iw    (second info))
                                                              (off64 (if (= iw 8) off (fresh-tmp "o64")))
                                                              (sum64 (fresh-tmp "s64"))
                                                              (boff  (fresh-tmp "boff")))
                                                         (unless (= iw 8)
                                                           (push `(cfg-op :cast ,off64 ,off ,iw 1 8 1) vpre-ops))
                                                         (push `(cfg-op :add ,sum64 ,off64 ,iv64-reg 8) vpre-ops)
                                                         (push `(cfg-op :shl ,boff ,sum64 3 8) vpre-ops)
                                                         (push `(cfg-op :add ,rptr ,base ,boff 8) vpre-ops)))
                                                   (push rptr bumped-ptrs)
                                                   (setf (gethash key row-ptr-map) rptr))))))
                                    ;; Emit 2x unrolled vector body ops (0(%rptr) & 16(%rptr), zero movslq!)
                                    (dotimes (u 2)
                                      (let ((vreg-map (make-hash-table :test #'equal))
                                            (el-off (* 2 u)))
                                        (dolist (op body-ops)
                                          (let ((kind (second op)) (dst (third op)) (args (cdddr op)))
                                            (cond
                                              ((eq op iv-step-op) nil)
                                              ((and (eq kind :add) (gethash dst idx-map)) nil)
                                              ((eq kind :load-idx)
                                               (let* ((vd (fresh-tmp (format nil "ld~D" u)))
                                                      (rptr (resolve-row-ptr (first args) (second args))))
                                                 (setf (gethash dst vreg-map) vd)
                                                 (push `(cfg-op :vload-idx-f64 ,vd ,rptr ,el-off 8 1)
                                                       vbody-ops)))
                                              ((member kind '(:fadd :fsub :fmul) :test #'eq)
                                               (let* ((vd (fresh-tmp (format nil "op~D" u)))
                                                      (va (or (gethash (first args) vreg-map)
                                                              (gethash (first args) bcast-map)))
                                                      (vb (or (gethash (second args) vreg-map)
                                                              (gethash (second args) bcast-map)))
                                                      (vkind (ecase kind
                                                               (:fadd :vadd-f64)
                                                               (:fsub :vsub-f64)
                                                               (:fmul :vmul-f64))))
                                                 (setf (gethash dst vreg-map) vd)
                                                 (push `(cfg-op ,vkind ,vd ,va ,vb) vbody-ops)))
                                              ((eq kind :store-idx)
                                               (let* ((vs (gethash dst vreg-map))
                                                      (rptr (resolve-row-ptr (first args) (second args))))
                                                 (push `(cfg-op :vstore-idx-f64 ,vs ,rptr ,el-off 8 1)
                                                       vbody-ops))))))))
                                    ;; Bump each row pointer by 32 bytes (4 doubles) and IV by 4
                                    (dolist (rp (nreverse bumped-ptrs))
                                      (push `(cfg-op :add ,rp ,rp 32 8) vbody-ops))
                                    (push `(cfg-op :add ,iv ,iv 4 ,iv-step-w) vbody-ops))
                                  (setf vpre-ops (nreverse vpre-ops))
                                  (setf vbody-ops (nreverse vbody-ops))
                                  ;; Rewrite outside predecessors of h-lbl -> vchk-lbl and insert vector blocks
                                  (let ((new-blocks '()))
                                    (dolist (b blocks)
                                      (let* ((bl (second b))
                                             (term (fourth b))
                                             (out-p (not (member bl loop-set :test #'string=)))
                                             (new-term
                                               (if out-p
                                                   (case (car term)
                                                     (cfg-jmp (if (string= (second term) h-lbl) `(cfg-jmp ,vchk-lbl) term))
                                                     (cfg-br  `(cfg-br ,(second term)
                                                                       ,(if (string= (third term) h-lbl) vchk-lbl (third term))
                                                                       ,(if (string= (fourth term) h-lbl) vchk-lbl (fourth term))))
                                                     (otherwise term))
                                                   term)))
                                        (when (string= bl h-lbl)
                                          (push `(cfg-block ,vchk-lbl
                                                            ((cfg-op :cmp ,ok-reg :gt ,limit 3 ,cmp-w ,cmp-sgn))
                                                            (cfg-br ,ok-reg ,vpre-lbl ,h-lbl))
                                                new-blocks)
                                          (push `(cfg-block ,vpre-lbl ,vpre-ops (cfg-jmp ,vhdr-lbl)) new-blocks)
                                          (push `(cfg-block ,vhdr-lbl
                                                            ((cfg-op :cmp ,vcmp-reg :lt ,iv ,vlim-reg ,cmp-w ,cmp-sgn))
                                                            (cfg-br ,vcmp-reg ,vbody-lbl ,h-lbl))
                                                new-blocks)
                                          (push `(cfg-block ,vbody-lbl ,vbody-ops (cfg-jmp ,vhdr-lbl)) new-blocks))
                                        (push `(cfg-block ,bl ,(third b) ,new-term) new-blocks)))
                                    (setf blocks (nreverse new-blocks))))))))))))))))
        (values blocks (if extra-locals (append locals (nreverse extra-locals)) locals))))))

(defun unroll-prosodic-inner-loops (blocks regions locals)
  "Prosodic-Fit Inner-Loop Unrolling (Wave 2B):
Unrolls tiny 32-bit counted innermost loops (2-4 ops/iter) to fill 1 exact quatrain
(4x for 2-op loops, 2x for 3-4-op loops), using overflow-free signed 64-bit bound checks
and 64-bit IV promotion for index-only IVs (eliminating movslq inside hot loops)."
  (when (< (length blocks) 3)
    (return-from unroll-prosodic-inner-loops (values blocks locals)))
  (let ((addr-taken    (make-hash-table :test #'equal))
        (existing-lbls (make-hash-table :test #'equal))
        (blk-map       (make-hash-table :test #'equal))
        (preds         (make-hash-table :test #'equal))
        (unroll-seq    0)
        (extra-locals  '()))
    (dolist (r regions) (setf (gethash (car r) addr-taken) t))
    (dolist (b blocks)
      (setf (gethash (second b) existing-lbls) t
            (gethash (second b) blk-map) b)
      (dolist (op (third b))
        (when (eq (second op) :lea-local)
          (setf (gethash (fourth op) addr-taken) t))))
    (dolist (b blocks)
      (let ((bl (second b)) (term (fourth b)))
        (case (car term)
          (cfg-jmp (pushnew bl (gethash (second term) preds) :test #'string=))
          (cfg-br  (pushnew bl (gethash (third term) preds) :test #'string=)
                   (pushnew bl (gethash (fourth term) preds) :test #'string=)))))
    (labels ((fresh-lbl (base)
               (let ((lbl base))
                 (loop while (gethash lbl existing-lbls)
                       do (setf lbl (format nil "~A_~D" base (incf unroll-seq))))
                 (setf (gethash lbl existing-lbls) t)
                 lbl))
             (fresh-tmp (pfx)
               (let ((r (format nil "%t_pu~D_~A" (incf unroll-seq) pfx)))
                 (push r extra-locals)
                 r))
             (subst-tree (x map)
               (cond
                 ((consp x) (cons (subst-tree (car x) map) (subst-tree (cdr x) map)))
                 ((reg-operand-p x) (or (gethash x map) x))
                 (t x))))
      (let ((transformed (make-hash-table :test #'equal)))
        (dolist (h-blk (copy-list blocks))
          (let* ((h-lbl  (second h-blk))
                 (h-ops  (third h-blk))
                 (h-term (fourth h-blk)))
            (when (and (not (gethash h-lbl transformed))
                       (= (length h-ops) 1)
                       (eq (second (first h-ops)) :cmp)
                       (member (fourth (first h-ops)) '(:lt :le) :test #'eq)
                       (eql (or (seventh (first h-ops)) 4) 4)
                       (eq (car h-term) 'cfg-br)
                       (equal (second h-term) (third (first h-ops))))
              (let* ((cmp-op  (first h-ops))
                     (pred    (fourth cmp-op))
                     (iv      (fifth cmp-op))
                     (bound   (sixth cmp-op))
                     (cmp-sgn (if (eighth cmp-op) (eighth cmp-op) 1))
                     (b-lbl   (third h-term))
                     (b-blk   (gethash b-lbl blk-map)))
                (when (and b-blk
                           (reg-operand-p iv)
                           (not (gethash iv addr-taken))
                           (equal (gethash b-lbl preds) (list h-lbl))
                           (eq (car (fourth b-blk)) 'cfg-jmp)
                           (string= (second (fourth b-blk)) h-lbl))
                  (let* ((body-ops (third b-blk))
                         (n-ops    (length body-ops)))
                    (when (and (>= n-ops 2) (<= n-ops 4))
                      (let ((body-defs    (make-hash-table :test #'equal))
                            (outside-uses (make-hash-table :test #'equal))
                            (iv-step-op   nil)
                            (step-val     nil)
                            (ok           t)
                            (promote-iv64 t))
                        (dolist (op body-ops)
                          (let ((k (second op)) (d (third op)))
                            (when (member k '(:call :call-indirect :div :mod :fdiv
                                              :va-start :va-arg :va-arg-agg :alloca :memcpy :memzero
                                              :vload-idx-f64 :vstore-idx-f64
                                              :vadd-f64 :vsub-f64 :vmul-f64 :vbroadcast-f64) :test #'eq)
                              (setf ok nil))
                            (unless (member k '(:store-idx :store-off :store-global :store-f80) :test #'eq)
                              (when (reg-operand-p d) (setf (gethash d body-defs) t)))))
                        (dolist (ob blocks)
                          (unless (member (second ob) (list h-lbl b-lbl) :test #'string=)
                            (dolist (op (third ob))
                              (dolist (r (collect-regs-in-list (cddr op)))
                                (setf (gethash r outside-uses) t)))
                            (dolist (r (collect-regs-in-list (cdr (fourth ob))))
                              (setf (gethash r outside-uses) t))))
                        ;; Validate body ops, locate unique IV step, check bound/step invariance
                        (dolist (op body-ops)
                          (when ok
                            (let ((k (second op)) (d (third op)) (a (cdddr op)))
                              (cond
                                ((and (eq k :add) (equal d iv) (null iv-step-op)
                                      (eql (or (third a) 4) 4)
                                      (or (equal (first a) iv) (equal (second a) iv)))
                                 (setf iv-step-op op
                                       step-val (if (equal (first a) iv) (second a) (first a))))
                                (iv-step-op
                                 (when (member iv (collect-regs-in-list (cddr op)) :test #'equal)
                                   (setf ok nil)))
                                ((and (member k '(:load-idx :store-idx) :test #'eq)
                                      (equal (second a) iv))
                                 (when (or (equal (first a) iv)
                                           (and (eq k :store-idx) (equal d iv)))
                                   (setf promote-iv64 nil)))
                                (t
                                 (when (member iv (collect-regs-in-list (cddr op)) :test #'equal)
                                   (setf promote-iv64 nil))
                                 (when (equal d iv) (setf ok nil)))))))
                        (maphash (lambda (r _) (declare (ignore _))
                                   (when (and (temp-reg-p r) (gethash r outside-uses))
                                     (setf ok nil)))
                                 body-defs)
                        (flet ((inv-p (x)
                                 (or (integerp x)
                                     (and (reg-operand-p x)
                                          (not (equal x iv))
                                          (not (gethash x body-defs))
                                          (not (gethash x addr-taken))))))
                          (unless (and ok iv-step-op (inv-p bound) (inv-p step-val))
                            (setf ok nil))
                          (when (and ok (integerp step-val) (<= step-val 0))
                            (setf ok nil)))
                        (when ok
                          (setf (gethash h-lbl transformed) t)
                          (let* ((ufac     (if (<= n-ops 2) 4 2))
                                 (k-span   (if (eq pred :lt) ufac (1- ufac)))
                                 (step-reg-p (reg-operand-p step-val))
                                 (uchk-lbl (when step-reg-p (fresh-lbl (format nil "~A_uchk" h-lbl))))
                                 (upre-lbl (fresh-lbl (format nil "~A_upre" h-lbl)))
                                 (uhdr-lbl (fresh-lbl (format nil "~A_unr" h-lbl)))
                                 (ubody-lbl (fresh-lbl (format nil "~A_ubody" h-lbl)))
                                 (uexit-lbl (fresh-lbl (format nil "~A_uexit" h-lbl)))
                                 (entry-target (or uchk-lbl upre-lbl))
                                 (b64-reg  (if (integerp bound) bound (fresh-tmp "b64")))
                                 (s64-reg  (if (integerp step-val) step-val (fresh-tmp "s64")))
                                 (span-reg (if (integerp step-val) (* k-span step-val) (fresh-tmp "span")))
                                 (ulim-reg (fresh-tmp "ulim"))
                                 (iv64-reg (fresh-tmp "iv64"))
                                 (ucmp-reg (fresh-tmp "ucmp"))
                                 (upre-ops '())
                                 (ubody-ops '())
                                 (uexit-ops '()))
                            (unless (integerp bound)
                              (push `(cfg-op :cast ,b64-reg ,bound 4 ,cmp-sgn 8 ,cmp-sgn) upre-ops))
                            (unless (integerp step-val)
                              (push `(cfg-op :cast ,s64-reg ,step-val 4 1 8 1) upre-ops)
                              (push `(cfg-op :mul ,span-reg ,s64-reg ,k-span 8) upre-ops))
                            (push `(cfg-op :sub ,ulim-reg ,b64-reg ,span-reg 8) upre-ops)
                            (push `(cfg-op :cast ,iv64-reg ,iv 4 ,cmp-sgn 8 ,cmp-sgn) upre-ops)
                            (setf upre-ops (nreverse upre-ops))
                            (dotimes (u ufac)
                              (let ((tmap (make-hash-table :test #'equal)))
                                (maphash (lambda (r _) (declare (ignore _))
                                           (when (and (temp-reg-p r) (not (equal r iv)))
                                             (setf (gethash r tmap) (fresh-tmp (format nil "u~D" u)))))
                                         body-defs)
                                (dolist (op body-ops)
                                  (let* ((mop (subst-tree op tmap))
                                         (k (second mop)) (d (third mop)) (a (cdddr mop)))
                                    (cond
                                      ((eq op iv-step-op)
                                       (if promote-iv64
                                           (push `(cfg-op :add ,iv64-reg ,iv64-reg ,s64-reg 8) ubody-ops)
                                           (progn
                                             (push mop ubody-ops)
                                             (push `(cfg-op :add ,iv64-reg ,iv64-reg ,s64-reg 8) ubody-ops))))
                                      ((and promote-iv64 (eq k :load-idx) (equal (second a) iv))
                                       (push `(cfg-op :load-idx ,d ,(first a) ,iv64-reg ,(third a) ,(fourth a) 8 1)
                                             ubody-ops))
                                      ((and promote-iv64 (eq k :store-idx) (equal (second a) iv))
                                       (push `(cfg-op :store-idx ,d ,(first a) ,iv64-reg ,(third a) 8 1)
                                             ubody-ops))
                                      (t (push mop ubody-ops)))))))
                            (setf ubody-ops (nreverse ubody-ops))
                            (when promote-iv64
                              (push `(cfg-op :cast ,iv ,iv64-reg 8 1 4 ,cmp-sgn) uexit-ops))
                            (let ((new-blocks '()))
                              (dolist (b blocks)
                                (let* ((bl (second b))
                                       (term (fourth b))
                                       (out-p (not (member bl (list h-lbl b-lbl) :test #'string=)))
                                       (new-term
                                         (if out-p
                                             (case (car term)
                                               (cfg-jmp (if (string= (second term) h-lbl) `(cfg-jmp ,entry-target) term))
                                               (cfg-br  `(cfg-br ,(second term)
                                                                 ,(if (string= (third term) h-lbl) entry-target (third term))
                                                                 ,(if (string= (fourth term) h-lbl) entry-target (fourth term))))
                                               (otherwise term))
                                             term)))
                                  (when (string= bl h-lbl)
                                    (when uchk-lbl
                                      (let ((pos-reg (fresh-tmp "pos")))
                                        (push `(cfg-block ,uchk-lbl
                                                          ((cfg-op :cmp ,pos-reg :gt ,step-val 0 4 1))
                                                          (cfg-br ,pos-reg ,upre-lbl ,h-lbl))
                                              new-blocks)))
                                    (push `(cfg-block ,upre-lbl ,upre-ops (cfg-jmp ,uhdr-lbl)) new-blocks)
                                    (push `(cfg-block ,uhdr-lbl
                                                      ((cfg-op :cmp ,ucmp-reg :le ,iv64-reg ,ulim-reg 8 1))
                                                      (cfg-br ,ucmp-reg ,ubody-lbl ,uexit-lbl))
                                          new-blocks)
                                    (push `(cfg-block ,ubody-lbl ,ubody-ops (cfg-jmp ,uhdr-lbl)) new-blocks)
                                    (push `(cfg-block ,uexit-lbl ,uexit-ops (cfg-jmp ,h-lbl)) new-blocks))
                                  (push `(cfg-block ,bl ,(third b) ,new-term) new-blocks)))
                              (setf blocks (nreverse new-blocks)))))))))))))
        (values blocks (if extra-locals (append locals (nreverse extra-locals)) locals))))))

(defun rit-store-like-op-p (kind)
  (member kind '(:store-idx :store-off :store-global :store-f80
                 :memcpy :memzero :va-start :va-arg-agg)
          :test #'eq))

(defun rit-collect-block-temps (blk)
  "Return a list of all %t* temporary register names referenced in BLK."
  (let ((ht (make-hash-table :test #'equal))
        (res '()))
    (flet ((rec (x)
             (when (temp-reg-p x)
               (unless (gethash x ht)
                 (setf (gethash x ht) t)
                 (push x res)))))
      (dolist (op (third blk))
        (rec (third op))
        (dolist (r (collect-regs-in-list (cdddr op))) (rec r)))
      (let ((term (fourth blk)))
        (case (car term)
          ((cfg-br cfg-ret) (rec (second term))))))
    res))

(defun rit-alpha-canonicalize (ops term cross-block-temps addr-taken)
  "Compute an alpha-canonical key for (OPS . TERM) by renaming only strictly block-local,
non-address-taken %t* temporaries defined inside OPS. Cross-block temps, locals (%v_*),
and live-in temps retain their exact names."
  (let ((tmap (make-hash-table :test #'equal))
        (tidx 0))
    (labels ((local-temp-p (x)
               (and (temp-reg-p x)
                    (not (gethash x cross-block-temps))
                    (not (gethash x addr-taken))))
             (map-read (x)
               (if (local-temp-p x) (or (gethash x tmap) x) x))
             (map-def (x)
               (if (local-temp-p x)
                   (or (gethash x tmap)
                       (let ((sym (intern (format nil "RT~D" tidx) :keyword)))
                         (incf tidx)
                         (setf (gethash x tmap) sym)))
                   x))
             (map-tree (x)
               (if (consp x)
                   (cons (map-tree (car x)) (map-tree (cdr x)))
                   (map-read x))))
      (let ((c-ops
              (mapcar (lambda (op)
                        (let ((kind (second op))
                              (dst  (third op))
                              (args (cdddr op)))
                          (if (rit-store-like-op-p kind)
                              `(r-op ,kind ,(map-read dst) ,@(map-tree args))
                              (let ((margs (map-tree args))
                                    (mdst  (map-def dst)))
                                `(r-op ,kind ,mdst ,@margs)))))
                      ops))
            (c-term
              (case (car term)
                (cfg-ret `(r-ret ,(map-read (second term))))
                (cfg-jmp `(r-jmp ,(second term)))
                (cfg-br  `(r-br  ,(map-read (second term)) ,(third term) ,(fourth term)))
                (otherwise term))))
        (cons c-ops c-term)))))

(defun rit-rewrite-term-targets (term remap)
  (case (car term)
    (cfg-jmp `(cfg-jmp ,(or (gethash (second term) remap) (second term))))
    (cfg-br  `(cfg-br ,(second term)
                      ,(or (gethash (third term) remap) (third term))
                      ,(or (gethash (fourth term) remap) (fourth term))))
    (otherwise term)))

(defun ifconv-safe-op-p (op addr-taken fp-regs)
  "Return T if OP is a pure, non-trapping integer/pointer ALU op safe for speculative cmov if-conversion."
  (let ((kind (second op))
        (dst  (third op))
        (args (cdddr op)))
    (and (member kind '(:mov :add :sub :mul :and :or :xor :shl :shr :rol
                        :neg :bitnot :cast :cmp :test :add-off :lea-local :lea-global
                        :lea-str :lea-fn :bswap64) :test #'eq)
         (not (gethash dst addr-taken))
         (not (gethash dst fp-regs))
         (not (some (lambda (r) (gethash r fp-regs)) (collect-regs-in-list args))))))

(defun apply-if-conversion-cfg (blocks regions locals)
  "CFG If-Conversion pass: lowers small pure-ALU full/half diamonds (if (c) x=a; else x=b;)
into branchless (:select dst cond t-val f-val) -> x86-64 cmovneq, eliminating branch mispredictions
while preserving exact CFG semantics, Stage 1 meter/rhymes, and Stage 5 D12 attestation.
Returns (values new-blocks new-locals)."
  (when (< (length blocks) 3)
    (return-from apply-if-conversion-cfg (values blocks locals)))
  (let ((addr-taken (make-hash-table :test #'equal))
        (fp-regs    (make-hash-table :test #'equal))
        (extra-locals '())
        (ic-idx 0)
        (changed t))
    (dolist (r regions) (setf (gethash (car r) addr-taken) t))
    (dolist (b blocks)
      (dolist (op (third b))
        (let ((kind (second op))
              (dst  (third op))
              (args (cdddr op)))
          (when (eq kind :lea-local)
            (setf (gethash (first args) addr-taken) t))
          (when (member kind '(:fadd :fsub :fmul :fdiv :fneg :fcmp :fcvt
                               :vbroadcast-f64 :vadd-f64 :vsub-f64 :vmul-f64
                               :vload-idx-f64 :vstore-idx-f64 :load-f80 :store-f80) :test #'eq)
            (when (reg-operand-p dst) (setf (gethash dst fp-regs) t))
            (dolist (r (collect-regs-in-list args)) (setf (gethash r fp-regs) t))))))
    (labels ((sub-regs (x map)
               (cond
                 ((reg-operand-p x) (or (gethash x map) x))
                 ((consp x) (cons (sub-regs (car x) map) (sub-regs (cdr x) map)))
                 (t x)))
             (rewrite-arm (ops suffix)
               (let ((rmap (make-hash-table :test #'equal))
                     (out-ops '())
                     (order '()))
                 (dolist (op ops)
                   (let* ((kind (second op))
                          (dst  (third op))
                          (args (sub-regs (cdddr op) rmap))
                          (fresh (format nil "%__ic_~A_~D" suffix (incf ic-idx))))
                     (push fresh extra-locals)
                     (unless (gethash dst rmap) (push dst order))
                     (setf (gethash dst rmap) fresh)
                     (push `(cfg-op ,kind ,fresh ,@args) out-ops)))
                 (values (nreverse out-ops) rmap (nreverse order)))))
      (loop while changed
            do (setf changed nil)
               (let ((blk-map (make-hash-table :test #'equal))
                     (preds   (make-hash-table :test #'equal)))
                 (dolist (b blocks) (setf (gethash (second b) blk-map) b))
                 (dolist (b blocks)
                   (let ((lbl (second b)) (term (fourth b)))
                     (case (car term)
                       (cfg-jmp (pushnew lbl (gethash (second term) preds) :test #'string=))
                       (cfg-br  (pushnew lbl (gethash (third term) preds) :test #'string=)
                                (pushnew lbl (gethash (fourth term) preds) :test #'string=)))))
                 (block one-conv
                   (dolist (b blocks)
                     (let ((blbl (second b)) (bops (third b)) (bterm (fourth b)))
                       (when (eq (car bterm) 'cfg-br)
                         (let* ((cond-reg (second bterm))
                                (tlbl (third bterm))
                                (elbl (fourth bterm))
                                (tblk (gethash tlbl blk-map))
                                (eblk (gethash elbl blk-map)))
                           (when (and tblk eblk
                                      (not (string= tlbl elbl))
                                      (not (string= tlbl blbl))
                                      (not (string= elbl blbl))
                                      (not (gethash cond-reg fp-regs)))
                             (let* ((tpreds (gethash tlbl preds))
                                    (epreds (gethash elbl preds))
                                    (tterm  (fourth tblk))
                                    (eterm  (fourth eblk))
                                    (tops   (third tblk))
                                    (eops   (third eblk))
                                    ;; Full diamond: T -> M, E -> M
                                    (full-p (and (= (length tpreds) 1) (string= (first tpreds) blbl)
                                                 (= (length epreds) 1) (string= (first epreds) blbl)
                                                 (eq (car tterm) 'cfg-jmp)
                                                 (eq (car eterm) 'cfg-jmp)
                                                 (string= (second tterm) (second eterm))
                                                 (>= (length tops) 1) (<= (length tops) 4)
                                                 (>= (length eops) 1) (<= (length eops) 4)
                                                 (every (lambda (op) (ifconv-safe-op-p op addr-taken fp-regs)) tops)
                                                 (every (lambda (op) (ifconv-safe-op-p op addr-taken fp-regs)) eops)))
                                    ;; Half diamond: T -> E
                                    (half-p (and (not full-p)
                                                 (= (length tpreds) 1) (string= (first tpreds) blbl)
                                                 (eq (car tterm) 'cfg-jmp)
                                                 (string= (second tterm) elbl)
                                                 (>= (length tops) 1) (<= (length tops) 3)
                                                 (every (lambda (op) (ifconv-safe-op-p op addr-taken fp-regs)) tops))))
                               (when (or full-p half-p)
                                 (let ((mlbl (if full-p (second tterm) elbl))
                                       (drop-lbls (if full-p (list tlbl elbl) (list tlbl)))
                                       (ext-reads (make-hash-table :test #'equal)))
                                   (dolist (ob blocks)
                                     (unless (member (second ob) drop-lbls :test #'string=)
                                       (dolist (op (third ob))
                                         (dolist (r (collect-regs-in-list (cdddr op)))
                                           (setf (gethash r ext-reads) t)))
                                       (let ((ot (fourth ob)))
                                         (when (and (member (car ot) '(cfg-br cfg-ret) :test #'eq)
                                                    (reg-operand-p (second ot)))
                                           (setf (gethash (second ot) ext-reads) t)))))
                                   (multiple-value-bind (new-tops tmap tord) (rewrite-arm tops "t")
                                     (multiple-value-bind (new-eops emap eord)
                                         (if full-p (rewrite-arm eops "e") (values nil (make-hash-table :test #'equal) nil))
                                       (let ((live-outs '()))
                                         (dolist (v (append tord eord))
                                           (when (and (not (member v live-outs :test #'string=))
                                                      (or (not (temp-reg-p v)) (gethash v ext-reads)))
                                             (push v live-outs)))
                                         (setf live-outs (nreverse live-outs))
                                         (when (and (>= (length live-outs) 1) (<= (length live-outs) 2))
                                           (let* ((sel-ops
                                                    (mapcar (lambda (v)
                                                              `(cfg-op :select ,v ,cond-reg
                                                                       ,(or (gethash v tmap) v)
                                                                       ,(or (gethash v emap) v)))
                                                            live-outs))
                                                  (arm-ops (append new-tops new-eops))
                                                  (last-bop (and bops (car (last bops))))
                                                  ;; Sink a single-select :cmp past independent arm ops so :cmp sits
                                                  ;; directly before :select (enabling cmovcc fusion).
                                                  (sink-cmp-p
                                                    (and (= (length sel-ops) 1)
                                                         last-bop
                                                         (member (second last-bop) '(:cmp :test) :test #'eq)
                                                         (equal (third last-bop) cond-reg)
                                                         (not (some (lambda (op) (ops-conflict-p last-bop op))
                                                                    arm-ops))))
                                                  (merged-ops
                                                    (if sink-cmp-p
                                                        (append (butlast bops) arm-ops (list last-bop) sel-ops)
                                                        (append bops arm-ops sel-ops))))
                                             (setf blocks
                                                   (loop for ob in blocks
                                                         for olbl = (second ob)
                                                         unless (member olbl drop-lbls :test #'string=)
                                                           collect (if (string= olbl blbl)
                                                                       `(cfg-block ,blbl
                                                                                   ,merged-ops
                                                                                   (cfg-jmp ,mlbl))
                                                                       ob)))
                                             (setf changed t)
                                             (return-from one-conv)))))))))))))))))
      (values blocks (if extra-locals (append locals (nreverse extra-locals)) locals)))))

(defun apply-ritornello-cfg (blocks regions locals)
  "Baroque Ritornello CFG deduplication pass (zero hot-loop overhead):
  1A. Merge alpha-equivalent duplicate non-entry full blocks into a single ritornello_N block
      (zero extra jumps; redirects incoming cfg-jmp/cfg-br edges directly).
  1B. Factor identical alpha-equivalent cfg-ret suffixes (>= 1 op + cfg-ret) into ritornello_N.
  1C. When >= 3 distinct cfg-ret blocks remain, unify their epilogues via a single shared
      ritornello_epilogue block using synthetic return slot %__rit_ret.
Returns (values new-blocks new-locals)."
  (when (or (null blocks) (< (length blocks) 2))
    (return-from apply-ritornello-cfg (values blocks locals)))
  (let ((existing-lbls (make-hash-table :test #'equal))
        (addr-taken (make-hash-table :test #'equal))
        (rit-idx 0)
        (extra-locals '()))
    (dolist (b blocks) (setf (gethash (second b) existing-lbls) t))
    (dolist (r regions) (setf (gethash (car r) addr-taken) t))
    (dolist (b blocks)
      (dolist (op (third b))
        (when (eq (second op) :lea-local)
          (setf (gethash (fourth op) addr-taken) t))))
    (labels ((fresh-rit-label (base)
               (if (and base (not (gethash base existing-lbls)))
                   (progn (setf (gethash base existing-lbls) t) base)
                   (loop for lbl = (format nil "ritornello_~D" rit-idx)
                         do (incf rit-idx)
                         unless (gethash lbl existing-lbls)
                           do (setf (gethash lbl existing-lbls) t)
                              (return lbl))))
             (compute-cross-block-temps (blks)
               (let ((counts (make-hash-table :test #'equal))
                     (cross  (make-hash-table :test #'equal)))
                 (dolist (b blks)
                   (dolist (r (rit-collect-block-temps b))
                     (incf (gethash r counts 0))))
                 (maphash (lambda (r c) (when (> c 1) (setf (gethash r cross) t))) counts)
                 cross)))
      ;; --- Pass 1A: Alpha-equivalent duplicate non-entry full-block merging ---
      (let* ((cross (compute-cross-block-temps blocks))
             (entry-lbl (second (first blocks)))
             (groups (make-hash-table :test #'equal))
             (key-order '()))
        (dolist (b (cdr blocks))
          (let ((ops (third b))
                (term (fourth b)))
            ;; Only deduplicate meaningful blocks (cfg-ret or >= 1 op)
            (when (or (eq (car term) 'cfg-ret) (>= (length ops) 1))
              (let ((k (rit-alpha-canonicalize ops term cross addr-taken)))
                (unless (gethash k groups)
                  (push k key-order))
                (push b (gethash k groups nil))))))
        (let ((remap (make-hash-table :test #'equal))
              (drop  (make-hash-table :test #'equal))
              (rename-rep (make-hash-table :test #'equal)))
          (dolist (k (nreverse key-order))
            (let ((blks (nreverse (gethash k groups))))
              (when (>= (length blks) 2)
                (let* ((rep (first blks))
                       (rep-lbl (second rep))
                       (rit-lbl (fresh-rit-label nil)))
                  (setf (gethash rep-lbl rename-rep) rit-lbl
                        (gethash rep-lbl remap) rit-lbl)
                  (dolist (dup (cdr blks))
                    (let ((dlbl (second dup)))
                      (unless (string= dlbl entry-lbl)
                        (setf (gethash dlbl remap) rit-lbl
                              (gethash dlbl drop) t))))))))
          (when (> (hash-table-count remap) 0)
            (setf blocks
                  (loop for b in blocks
                        for lbl = (second b)
                        unless (gethash lbl drop)
                          collect `(cfg-block ,(or (gethash lbl rename-rep) lbl)
                                              ,(third b)
                                              ,(rit-rewrite-term-targets (fourth b) remap)))))))
      ;; --- Pass 1B: Alpha-equivalent cfg-ret tail-suffix merging ---
      (let* ((cross (compute-cross-block-temps blocks))
             (suffix-groups (make-hash-table :test #'equal))
             (suffix-order '()))
        ;; Collect self-contained 1-op and 2-op cfg-ret suffixes from non-ritornello blocks
        ;; that have at least 1 prefix op remaining.
        (dolist (b blocks)
          (let ((lbl (second b))
                (ops (third b))
                (term (fourth b)))
            (when (and (eq (car term) 'cfg-ret)
                       (not (ritornello-block-label-p lbl))
                       (>= (length ops) 2))
              (let ((suf-len (min 2 (1- (length ops)))))
                (loop for k from suf-len downto 1
                      for s-ops = (last ops k)
                      for p-ops = (butlast ops k)
                      do (let ((p-defs (make-hash-table :test #'equal))
                               (s-reads '()))
                           (dolist (op p-ops)
                             (unless (rit-store-like-op-p (second op))
                               (when (temp-reg-p (third op))
                                 (setf (gethash (third op) p-defs) t))))
                           (dolist (op s-ops)
                             (when (rit-store-like-op-p (second op))
                               (when (reg-operand-p (third op)) (push (third op) s-reads)))
                             (dolist (r (collect-regs-in-list (cdddr op))) (push r s-reads)))
                           (when (reg-operand-p (second term)) (push (second term) s-reads))
                           (unless (some (lambda (r) (gethash r p-defs)) s-reads)
                             (let ((key (cons k (rit-alpha-canonicalize s-ops term cross addr-taken))))
                               (unless (gethash key suffix-groups)
                                 (push key suffix-order))
                               (push (list b p-ops s-ops term) (gethash key suffix-groups nil)))
                             (return))))))))
        (let ((claimed (make-hash-table :test #'equal))
              (rewrites (make-hash-table :test #'equal))
              (new-rit-blocks '()))
          (dolist (key (nreverse suffix-order))
            (let ((items (remove-if (lambda (it) (gethash (second (first it)) claimed))
                                    (nreverse (gethash key suffix-groups)))))
              (when (>= (length items) 2)
                (let* ((rit-lbl (fresh-rit-label nil))
                       (rep (first items))
                       (rep-s-ops (third rep))
                       (rep-term  (fourth rep)))
                  (dolist (it items)
                    (let ((lbl (second (first it)))
                          (p-ops (second it)))
                      (setf (gethash lbl claimed) t
                            (gethash lbl rewrites) `(cfg-block ,lbl ,p-ops (cfg-jmp ,rit-lbl)))))
                  (push `(cfg-block ,rit-lbl ,rep-s-ops ,rep-term) new-rit-blocks)))))
          (when new-rit-blocks
            (setf blocks
                  (append (mapcar (lambda (b) (or (gethash (second b) rewrites) b)) blocks)
                          (nreverse new-rit-blocks))))))
      ;; --- Pass 1C: Shared epilogue Ritornello when >= 3 distinct cfg-ret blocks remain ---
      ;; In --meter=strict, skip Pass 1C for pure integer leaf functions to avoid the 3-pad
      ;; shared-epilogue tax on hot call-heavy switches; always enable in --meter=soft or when
      ;; the function has calls, FP/SIMD ops, or struct copies/regions.
      (let* ((ret-blks (remove-if-not (lambda (b) (eq (car (fourth b)) 'cfg-ret)) blocks))
             (non-trivial-epilogue-p
               (or (eq *meter-mode* :soft)
                   (not (null regions))
                   (some (lambda (b)
                           (some (lambda (op)
                                   (member (second op)
                                           '(:call :call-indirect :memcpy :va-start :alloca
                                             :fadd :fsub :fmul :fdiv :fneg :fcmp :fcvt)
                                           :test #'eq))
                                 (third b)))
                         blocks))))
        (when (and (>= (length ret-blks) 3) non-trivial-epilogue-p)
          (let* ((cross (compute-cross-block-temps blocks))
                 (ret-slot "%__rit_ret")
                 (ep-lbl (fresh-rit-label "ritornello_epilogue")))
            (unless (member ret-slot locals :test #'string=)
              (push ret-slot extra-locals))
            (setf blocks
                  (append
                   (mapcar
                    (lambda (b)
                      (let ((lbl  (second b))
                            (ops  (third b))
                            (term (fourth b)))
                        (if (not (eq (car term) 'cfg-ret))
                            b
                            (let* ((val (second term))
                                   (last-op (and ops (car (last ops))))
                                   (init-ops (and ops (butlast ops)))
                                   (can-coalesce
                                     (and last-op
                                          (temp-reg-p val)
                                          (not (gethash val cross))
                                          (not (gethash val addr-taken))
                                          (not (rit-store-like-op-p (second last-op)))
                                          (equal (third last-op) val)
                                          (not (some (lambda (op)
                                                       (or (equal (third op) val)
                                                           (member val (collect-regs-in-list (cdddr op))
                                                                   :test #'equal)))
                                                     init-ops)))))
                              (if can-coalesce
                                  `(cfg-block ,lbl
                                              ,(append init-ops
                                                       (list `(cfg-op ,(second last-op) ,ret-slot ,@(cdddr last-op))))
                                              (cfg-jmp ,ep-lbl))
                                  `(cfg-block ,lbl
                                              ,(append ops (list `(cfg-op :mov ,ret-slot ,val)))
                                              (cfg-jmp ,ep-lbl)))))))
                    blocks)
                   (list `(cfg-block ,ep-lbl nil (cfg-ret ,ret-slot))))))))
      (values blocks (if extra-locals (append locals (nreverse extra-locals)) locals)))))

(defparameter *inline-site-counter* 0)

(defun cfg-fn-op-count (blocks)
  (loop for b in blocks sum (length (third b))))

(defun collect-cfg-vregs-rec (x tbl)
  (cond
    ((reg-operand-p x) (setf (gethash x tbl) t))
    ((consp x)
     (collect-cfg-vregs-rec (car x) tbl)
     (collect-cfg-vregs-rec (cdr x) tbl))))

(defun remap-cfg-operand (x rmap)
  (if (reg-operand-p x)
      (or (gethash x rmap) x)
      x))

(defun remap-cfg-op (op rmap)
  (let ((kind (second op))
        (dst  (remap-cfg-operand (third op) rmap))
        (args (cdddr op)))
    (case kind
      (:call
       (let* ((cname     (first args))
              (ext-p     (second args))
              (var-p     (third args))
              (arg-specs (mapcar (lambda (as)
                                   (cons (remap-cfg-operand (first as) rmap) (cdr as)))
                                 (fourth args)))
              (ret-cls   (fifth args))
              (new-ret   (if (and (consp ret-cls) (eq (first ret-cls) :agg-ret))
                             (list* :agg-ret (remap-cfg-operand (second ret-cls) rmap) (cddr ret-cls))
                             ret-cls)))
         `(cfg-op :call ,dst ,cname ,ext-p ,var-p ,arg-specs ,new-ret)))
      (:call-indirect
       (let* ((fptr      (remap-cfg-operand (first args) rmap))
              (arg-specs (mapcar (lambda (as)
                                   (cons (remap-cfg-operand (first as) rmap) (cdr as)))
                                 (second args)))
              (ret-cls   (third args))
              (new-ret   (if (and (consp ret-cls) (eq (first ret-cls) :agg-ret))
                             (list* :agg-ret (remap-cfg-operand (second ret-cls) rmap) (cddr ret-cls))
                             ret-cls)))
         `(cfg-op :call-indirect ,dst ,fptr ,arg-specs ,new-ret)))
      (otherwise
       `(cfg-op ,kind ,dst ,@(mapcar (lambda (a) (remap-cfg-operand a rmap)) args))))))

(defun callee-inlineable-p (cfn me)
  (let* ((fname   (second cfn))
         (regions (fifth cfn))
         (blocks  (sixth cfn))
         (finfo   (and me (gethash fname (mod-env-fns me)))))
    (and finfo
         (not (string= fname "main"))
         (or (not *pic-mode*) (seventh cfn))  ; preserve ELF -fPIC interposition for non-static symbols
         (null regions)
         blocks
         (not (third finfo))   ; not extern
         (not (fourth finfo))  ; not varargs
         (every (lambda (ps)
                  (let ((pty (second ps)))
                    (not (or (type-aggregate-p pty) (type-f80-p pty)))))
                (first finfo))
         (let ((rty (second finfo)))
           (not (or (type-aggregate-p rty) (type-f80-p rty))))
         (<= (length blocks) 6)
         (<= (cfg-fn-op-count blocks) 50)
         (loop for b in blocks
               always (loop for op in (third b)
                            for k = (second op)
                            never (or (member k '(:alloca :va-start :va-arg :va-arg-agg
                                                  :lea-local :call-indirect) :test #'eq)
                                      (and (eq k :call)
                                           (string= (fourth op) fname))))))))

(defun inline-small-fns-cfg (cfns me)
  "Wave 4 MiniCFG pass: bounded small-function inlining (2 bottom-up rounds) with
alpha-renaming of vregs/labels, early-return rewriting, and Baroque .text growth caps."
  (when (null cfns) (return-from inline-small-fns-cfg cfns))
  ;; Pre-optimize each function so callee op counts reflect folded constants & clean casts
  (let ((cur-fns
          (mapcar (lambda (cfn)
                    (let* ((fname    (second cfn))
                           (params   (third cfn))
                           (locals   (fourth cfn))
                           (regions  (fifth cfn))
                           (blocks   (optimize-cfg-blocks (sixth cfn) regions))
                           (static-p (seventh cfn)))
                      `(cfg-fn ,fname ,params ,locals ,regions ,blocks ,static-p)))
                  cfns)))
    (dotimes (round 2)
      (declare (ignore round))
      (let ((callee-map (make-hash-table :test #'equal))
            (any-inlined nil))
        (dolist (cfn cur-fns)
          (when (callee-inlineable-p cfn me)
            (setf (gethash (second cfn) callee-map) cfn)))
        (when (zerop (hash-table-count callee-map))
          (return))
        (setf cur-fns
              (mapcar
               (lambda (cfn)
                 (let* ((fname    (second cfn))
                        (params   (third cfn))
                        (locals   (fourth cfn))
                        (regions  (fifth cfn))
                        (blocks   (sixth cfn))
                        (static-p (seventh cfn))
                        (added-ops 0)
                        (changed  nil)
                        (new-locals '())
                        (out-blocks '()))
                   (dolist (blk blocks)
                     (let ((cur-lbl  (second blk))
                           (cur-ops  (third blk))
                           (cur-term (fourth blk)))
                       (loop
                         (let ((split-idx nil)
                               (callee-hit nil))
                           (loop for op in cur-ops
                                 for i from 0
                                 when (and (eq (second op) :call)
                                           (eql (fifth op) 0)   ; not extern
                                           (eql (sixth op) 0)   ; not varargs
                                           (not (string= (fourth op) fname)))
                                 do (let* ((cname     (fourth op))
                                           (arg-specs (seventh op))
                                           (ret-cls   (eighth op))
                                           (callee    (gethash cname callee-map)))
                                      (when (and callee
                                                 (member ret-cls '(:gp :f32 :f64) :test #'eq)
                                                 (every (lambda (as)
                                                          (member (second as) '(:gp :f32 :f64) :test #'eq))
                                                        arg-specs)
                                                 (= (length arg-specs) (length (third callee))))
                                        (let* ((cop-cnt (cfg-fn-op-count (sixth callee)))
                                               (cap     (if (<= cop-cnt 12) 320 220)))
                                          (when (<= (+ added-ops cop-cnt) cap)
                                            (setf split-idx i
                                                  callee-hit callee)
                                            (return))))))
                           (if (null split-idx)
                               (progn
                                 (push `(cfg-block ,cur-lbl ,cur-ops ,cur-term) out-blocks)
                                 (return))
                               (let* ((pre-ops    (subseq cur-ops 0 split-idx))
                                      (call-op    (nth split-idx cur-ops))
                                      (post-ops   (subseq cur-ops (1+ split-idx)))
                                      (call-dst   (third call-op))
                                      (arg-specs  (seventh call-op))
                                      (c-params   (third callee-hit))
                                      (c-locals   (fourth callee-hit))
                                      (c-blocks   (sixth callee-hit))
                                      (inl-id     (incf *inline-site-counter*))
                                      (cont-lbl   (format nil "__inl_~D_cont" inl-id))
                                      (vreg-set   (make-hash-table :test #'equal))
                                      (rmap       (make-hash-table :test #'equal))
                                      (lmap       (make-hash-table :test #'equal)))
                                 (incf added-ops (cfg-fn-op-count c-blocks))
                                 (setf changed t
                                       any-inlined t)
                                 ;; Collect all vregs in callee and alpha-rename them
                                 (dolist (p c-params)
                                   (setf (gethash (var-to-reg p) vreg-set) t))
                                 (dolist (l c-locals)
                                   (when (reg-operand-p l) (setf (gethash l vreg-set) t)))
                                 (collect-cfg-vregs-rec c-blocks vreg-set)
                                 (maphash (lambda (r v)
                                            (declare (ignore v))
                                            (let ((nr (format nil "%ti~D_~A" inl-id (subseq r 1))))
                                              (setf (gethash r rmap) nr)
                                              (push nr new-locals)))
                                          vreg-set)
                                 (dolist (cb c-blocks)
                                   (setf (gethash (second cb) lmap)
                                         (format nil "__inl_~D_~A" inl-id (second cb))))
                                 ;; Bind formal params via parallel-safe fresh copies
                                 (let ((param-moves
                                         (loop for p in c-params
                                               for aspec in arg-specs
                                               for pr = (gethash (var-to-reg p) rmap)
                                               collect `(cfg-op :mov ,pr ,(first aspec)))))
                                   (push `(cfg-block ,cur-lbl
                                                     ,(append pre-ops param-moves)
                                                     (cfg-jmp ,(gethash (second (first c-blocks)) lmap)))
                                         out-blocks))
                                 ;; Splice alpha-renamed callee blocks, rewriting cfg-ret -> mov + jmp cont
                                 (dolist (cb c-blocks)
                                   (let* ((nlbl  (gethash (second cb) lmap))
                                          (nops  (mapcar (lambda (op) (remap-cfg-op op rmap)) (third cb)))
                                          (cterm (fourth cb)))
                                     (case (car cterm)
                                       (cfg-jmp
                                        (push `(cfg-block ,nlbl ,nops (cfg-jmp ,(gethash (second cterm) lmap)))
                                              out-blocks))
                                       (cfg-br
                                        (push `(cfg-block ,nlbl ,nops
                                                          (cfg-br ,(remap-cfg-operand (second cterm) rmap)
                                                                  ,(gethash (third cterm) lmap)
                                                                  ,(gethash (fourth cterm) lmap)))
                                              out-blocks))
                                       (cfg-ret
                                        (let* ((rv     (second cterm))
                                               (ret-mv (when (reg-operand-p call-dst)
                                                         (list (if rv
                                                                   `(cfg-op :mov ,call-dst ,(remap-cfg-operand rv rmap))
                                                                   `(cfg-op :mov ,call-dst 0))))))
                                          (push `(cfg-block ,nlbl ,(append nops ret-mv) (cfg-jmp ,cont-lbl))
                                                out-blocks)))
                                       (otherwise
                                        (push `(cfg-block ,nlbl ,nops ,cterm) out-blocks)))))
                                 ;; Continue scanning post-ops in continuation block
                                 (setf cur-lbl cont-lbl
                                       cur-ops post-ops)))))))
                   (if changed
                       (let* ((merged-blocks (optimize-cfg-blocks (nreverse out-blocks) regions))
                              (all-locals    (append locals (nreverse new-locals))))
                         `(cfg-fn ,fname ,params ,all-locals ,regions ,merged-blocks ,static-p))
                       cfn)))
               cur-fns))
        (unless any-inlined (return))))
    cur-fns))

;; Layer 4: MiniCFG (Structured Basic-Block CFG; Abolishes raw-goto)
(canto.stage4::define-canto-layer MiniCFG
  (:layer 4)
  (:extends MiniScheduled)
  (:prosody :blank-verse)
  (:syntax
    (+ cfg-module cfg-fn cfg-block cfg-op cfg-br cfg-jmp cfg-ret)
    (- raw-goto))
  (:verify (ast ctx)
    (declare (ignore ctx))
    (let ((errors '()))
      (dolist (cfn (second ast))
        (let ((labels (mapcar #'second (sixth cfn))))
          (dolist (blk (sixth cfn))
            (let ((term (fourth blk)))
              (case (car term)
                (cfg-jmp
                 (unless (member (second term) labels :test #'string=)
                   (push (format nil "[ERROR] MiniCFG: unknown jmp target ~A in ~A."
                                 (second term) (second cfn))
                         errors)))
                (cfg-br
                 (unless (and (member (third term) labels :test #'string=)
                              (member (fourth term) labels :test #'string=))
                   (push (format nil "[ERROR] MiniCFG: unknown br target in ~A." (second cfn))
                         errors))))))))
      (nreverse errors)))
  (:lower-to MiniScheduled (ast ctx)
    (declare (ignore ctx))
    (let ((stanza-counter (list 0))
          (total-real 0)
          (total-reord 0)
          (total-pad 0)
          (inlined-fns (inline-small-fns-cfg (second ast) *last-mod-env*)))
      (let ((sched-fns
              (loop for cfn in inlined-fns
                    for fname    = (second cfn)
                    for params   = (third cfn)
                    for locals   = (fourth cfn)
                    for regions  = (fifth cfn)
                    for blocks   = (multiple-value-bind (tco-blocks tco-locals)
                                       (apply-self-tco fname params regions (sixth cfn))
                                     (when tco-locals
                                       (setf locals (append locals tco-locals)))
                                     (let ((licm-blocks (apply-inner-licm
                                                         (dominator-gvn-cfg (optimize-cfg-blocks tco-blocks regions) regions params)
                                                         regions)))
                                       (multiple-value-bind (ch-blocks ch-locals)
                                           (apply-chord-vectorization licm-blocks regions locals)
                                         (setf locals ch-locals)
                                         (multiple-value-bind (ic-blocks ic-locals)
                                             (apply-if-conversion-cfg ch-blocks regions locals)
                                           (setf locals ic-locals)
                                           (let ((ic-opt (dominator-gvn-cfg (optimize-cfg-blocks ic-blocks regions) regions params)))
                                             (multiple-value-bind (unr-blocks unr-locals)
                                                 (unroll-prosodic-inner-loops ic-opt regions locals)
                                               (setf locals unr-locals)
                                               (let ((idx-blocks (promote-signed-index-vars-cfg unr-blocks regions params)))
                                                 (multiple-value-bind (rit-blocks rit-locals)
                                                     (apply-ritornello-cfg idx-blocks regions locals)
                                                   (setf locals rit-locals)
                                                   rit-blocks))))))))
                    for static-p = (seventh cfn)
                    collect
                    (multiple-value-bind (all-stanzas r d p)
                        (schedule-fn-blocks-to-stanzas fname blocks stanza-counter)
                      (incf total-real r)
                      (incf total-reord d)
                      (incf total-pad p)
                      `(sched-fn ,fname ,params ,locals ,regions ,all-stanzas ,static-p)))))
        (setf *last-sched-stats*
              (list :real-ops total-real :dag-reordered total-reord :pad-ops total-pad))
        `(sched-module ,sched-fns)))))

(defun promote-signed-index-vars-cfg (blocks regions params)
  "Wave 3 MiniCFG pass: promote non-address-taken signed 32-bit local index variables
(e.g. qsort_rec's i/j) that are only initialized from 32-bit values, stepped by small
signed constants (+/-1..16), and read as signed 32-bit array indices, signed 32-bit
comparisons, or 32-bit calls/copies, to sign-extended 64-bit values (eliminating per-access
movslq inside hot partition/scan loops)."
  (when (null blocks) (return-from promote-signed-index-vars-cfg blocks))
  (let ((addr-taken (make-hash-table :test #'equal))
        (param-regs (make-hash-table :test #'equal))
        (has-idx-use (make-hash-table :test #'equal))
        (disqualified (make-hash-table :test #'equal)))
    (dolist (r regions) (setf (gethash (car r) addr-taken) t))
    (dolist (p params) (setf (gethash (var-to-reg (if (consp p) (first p) p)) param-regs) t))
    (dolist (b blocks)
      (dolist (op (third b))
        (when (eq (second op) :lea-local)
          (setf (gethash (fourth op) addr-taken) t))))
    ;; Scan all ops and terminators to find eligible local vars
    (dolist (b blocks)
      (dolist (op (third b))
        (let ((k (second op))
              (d (third op))
              (as (cdddr op)))
          ;; Check writes
          (unless (member k '(:store-idx :vstore-idx-f64 :store-off :store-global :store-f80 :memcpy :memzero) :test #'eq)
            (when (local-var-reg-p d)
              (unless (or (eq k :mov)
                          (and (member k '(:add :sub) :test #'eq)
                               (equal (first as) d)
                               (integerp (second as))
                               (<= -16 (second as) 16)
                               (eql (or (third as) 4) 4)))
                (setf (gethash d disqualified) t))))
          ;; Check reads
          (let ((reads (collect-regs-in-list (if (member k '(:store-idx :vstore-idx-f64 :store-off :store-global :store-f80 :memcpy :memzero) :test #'eq)
                                                 (cons d as)
                                                 as))))
            (dolist (r reads)
              (when (local-var-reg-p r)
                (cond
                  ((and (eq k :load-idx)
                        (equal (second as) r)
                        (not (equal (first as) r))
                        (eql (or (fifth as) 4) 4)
                        (eql (or (sixth as) 1) 1))
                   (setf (gethash r has-idx-use) t))
                  ((and (eq k :store-idx)
                        (equal (second as) r)
                        (not (equal (first as) r))
                        (not (equal d r))
                        (eql (or (fourth as) 4) 4)
                        (eql (or (fifth as) 1) 1))
                   (setf (gethash r has-idx-use) t))
                  ((and (member k '(:add :sub) :test #'eq)
                        (equal d r)
                        (equal (first as) r)
                        (integerp (second as))
                        (<= -16 (second as) 16)
                        (eql (or (third as) 4) 4))
                   nil)
                  ((and (eq k :cmp)
                        (eql (or (fourth as) 4) 4)
                        (eql (or (fifth as) 1) 1))
                   nil)
                  ((and (eq k :mov) (equal (first as) r))
                   nil)
                  ((member k '(:call :call-indirect) :test #'eq)
                   nil)
                  (t
                   (setf (gethash r disqualified) t))))))))
      (let ((term (fourth b)))
        (when (and (member (car term) '(cfg-br cfg-ret) :test #'eq)
                   (local-var-reg-p (second term)))
          (setf (gethash (second term) disqualified) t))))
    (let ((promoted (make-hash-table :test #'equal)))
      (maphash (lambda (r v)
                 (declare (ignore v))
                 (when (and (not (gethash r addr-taken))
                            (not (gethash r param-regs))
                            (not (gethash r disqualified)))
                   (setf (gethash r promoted) t)))
               has-idx-use)
      (when (zerop (hash-table-count promoted))
        (return-from promote-signed-index-vars-cfg blocks))
      (mapcar
       (lambda (b)
         `(cfg-block ,(second b)
                     ,(mapcar
                       (lambda (op)
                         (let ((k (second op))
                               (d (third op))
                               (as (cdddr op)))
                           (cond
                             ;; Sign-extend initial 32-bit register assignment into promoted 64-bit var
                             ((and (eq k :mov) (gethash d promoted) (reg-operand-p (first as))
                                   (not (gethash (first as) promoted)))
                              `(cfg-op :cast ,d ,(first as) 4 1 8 1))
                             ;; Widen +/-small-const self-update from 32-bit to 64-bit
                             ((and (member k '(:add :sub) :test #'eq)
                                   (gethash d promoted)
                                   (equal (first as) d))
                              `(cfg-op ,k ,d ,d ,(second as) 8))
                             ;; Upgrade :load-idx / :store-idx index width from 4 to 8
                             ((and (eq k :load-idx)
                                   (gethash (second as) promoted))
                              `(cfg-op :load-idx ,d ,(first as) ,(second as) ,(third as) ,(fourth as) 8 1))
                             ((and (eq k :store-idx)
                                   (gethash (second as) promoted))
                              `(cfg-op :store-idx ,d ,(first as) ,(second as) ,(third as) 8 1))
                             (t op))))
                       (third b))
                     ,(fourth b)))
       blocks))))

;; Layer 5: MiniTyped (Types, C-ABI Struct/Union Layouts, Globals & Extern Signatures)
(canto.stage4::define-canto-layer MiniTyped
  (:layer 5)
  (:extends MiniCFG)
  (:prosody :syllabic-count)
  (:syntax (+ typed-mini-module typed-struct typed-union typed-extern typed-global typed-fn
              t-let t-set t-expr-stmt t-block t-if t-while t-for t-do-while t-switch t-case t-default
              t-label t-c-goto t-break t-continue t-return
              t-binop t-land t-lor t-ternary t-comma t-unary t-pre-inc t-post-inc
              t-assign t-compound-assign t-cast t-init-list
              t-desig-field t-desig-idx t-desig-path t-compound-lit t-stmt-expr
              t-index t-field-ptr t-field-val t-addr t-deref
              t-call t-call-indirect t-va-start t-va-copy t-va-arg t-alloca t-fn-ref t-sizeof t-sizeof-expr t-str t-var t-lit))
  (:verify (ast ctx)
    (declare (ignore ast ctx))
    nil)
  (:lower-to MiniCFG (ast ctx)
    (declare (ignore ctx))
    (let* ((structs (second ast))
           (externs (third ast))
           (globals (fourth ast))
           (fns     (fifth ast))
           (st-tbl  (compute-struct-layouts structs))
           (gl-tbl  (make-hash-table :test #'equal))
           (fn-tbl  (make-hash-table :test #'equal)))
      (dolist (g globals)
        (let* ((gname    (second g))
               (gty      (third g))
               (ginit    (fourth g))
               (static-p (fifth g))
               (extern-p (sixth g))
               (gsz      (type-size gty st-tbl)))
          (setf (gethash gname gl-tbl) (list gty ginit gsz static-p extern-p))))
      (dolist (ex externs)
        (setf (gethash (second ex) fn-tbl)
              (list (third ex) (fourth ex) t (fifth ex) nil)))
      (dolist (fn fns)
        (setf (gethash (second fn) fn-tbl)
              (list (third fn) (fourth fn) nil (seventh fn) (sixth fn))))
      (let ((me (make-mod-env :structs st-tbl :globals gl-tbl :fns fn-tbl)))
        (clrhash *chord-hint-loops*)
        (setf *last-mod-env* me)
        `(cfg-module ,(mapcar (lambda (f) (lower-fn-to-cfg f me)) fns))))))

;; Layer 6: MiniSurface (Canto-Mini & C89/C99 Surface AST)
(canto.stage4::define-canto-layer MiniSurface
  (:layer 6)
  (:extends MiniTyped)
  (:prosody :free-verse)
  (:syntax (+ mini-module mini-struct mini-union mini-extern mini-global mini-fn
              mini-let mini-set mini-expr-stmt mini-block mini-if mini-while mini-for
              mini-do-while mini-switch mini-case mini-default mini-label mini-c-goto mini-break mini-continue
              mini-return mini-binop mini-land mini-lor mini-ternary mini-comma mini-unary
              mini-pre-inc mini-post-inc mini-assign mini-compound-assign mini-cast mini-init-list
              mini-desig-field mini-desig-idx mini-desig-path mini-compound-lit mini-stmt-expr
              mini-index mini-field-ptr mini-field-val mini-addr mini-deref
              mini-call mini-call-indirect mini-va-start mini-va-copy mini-va-arg mini-alloca mini-fn-ref mini-sizeof mini-sizeof-expr
              mini-str mini-var mini-lit))
  (:verify (ast ctx)
    (declare (ignore ctx))
    (let* ((externs (third ast))
           (globals (fourth ast))
           (fns     (fifth ast))
           (global-names (mapcar #'second globals))
           (fn-names     (append (mapcar #'second externs) (mapcar #'second fns)))
           (errors '())
           (seen-fns '()))
      (dolist (fn fns)
        (let* ((fname  (second fn))
               (params (mapcar #'first (third fn)))
               (body   (fifth fn)))
          (when (member fname seen-fns :test #'string=)
            (push (format nil "[ERROR] MiniSurface: duplicate function '~A'." fname) errors))
          (push fname seen-fns)
          (when (/= (length params) (length (remove-duplicates params :test #'string=)))
            (push (format nil "[ERROR] MiniSurface: duplicate parameter in '~A'." fname) errors))
          (setf errors (check-scope-stmts body params global-names fn-names fname errors))))
      (nreverse errors)))
  (:lower-to MiniTyped (ast ctx)
    (declare (ignore ctx))
    `(typed-mini-module
      ,(mapcar (lambda (s)
                 (if (eq (car s) 'mini-union)
                     `(typed-union ,(second s) ,(third s) ,(fourth s))
                     `(typed-struct ,(second s) ,(third s) ,(fourth s))))
               (second ast))
      ,(mapcar (lambda (e) `(typed-extern ,(second e) ,(third e) ,(fourth e) ,(fifth e))) (third ast))
      ,(mapcar (lambda (g) `(typed-global ,(second g) ,(third g) ,(fourth g) ,(fifth g) ,(sixth g))) (fourth ast))
      ,(mapcar (lambda (f) `(typed-fn ,(second f) ,(third f) ,(fourth f)
                                      ,(rewrite-surface-stmts (fifth f))
                                      ,(sixth f)
                                      ,(seventh f)))
               (fifth ast)))))

;;; ===========================================================================
;;; 8. End-to-End Driver
;;; ===========================================================================

(defun compile-mini-ast (ast &key (trace nil))
  "Compile a Layer 6 MiniSurface AST through the 6-layer Nanopass tower.
Returns (values payload errors)."
  (multiple-value-bind (final-ast errors)
      (canto.stage4::compile-tower 'MiniSurface ast :arch :x86-64 :trace trace)
    (if errors
        (values nil errors)
        (values (second final-ast) nil))))

(defun compile-mini-source (src &key (trace nil))
  "Compile Canto-Mini source string through the 6-layer Nanopass tower.
Returns (values payload errors)."
  (compile-mini-ast (parse-mini-program src) :trace trace))

;;; ===========================================================================
;;; 9. Benchmark Suites: C-Callable Kernels + Full Standalone Linked ELF
;;; ===========================================================================

(defparameter *bench-programs-source*
  "// 1. Euclidean GCD with branch + while loop + modulo
fn gcd(a, b) {
    if (a < 0) {
        a = 0 - a;
    }
    if (b < 0) {
        b = 0 - b;
    }
    while (b != 0) {
        let r = a % b;
        a = b;
        b = r;
    }
    return a;
}

// 2. Indexed 32-bit array sum
fn array_sum(arr, n) {
    let i = 0;
    let total = 0;
    while (i < n) {
        total = total + arr[i];
        i = i + 1;
    }
    return total;
}

// 3. RFC 8439 ChaCha20 Quarter Round (32-bit add, xor, left-rotate <<<)
fn chacha20_qr(state, a, b, c, d) {
    let va = state[a];
    let vb = state[b];
    let vc = state[c];
    let vd = state[d];

    va = va + vb;
    vd = (vd ^ va) <<< 16;
    vc = vc + vd;
    vb = (vb ^ vc) <<< 12;

    va = va + vb;
    vd = (vd ^ va) <<< 8;
    vc = vc + vd;
    vb = (vb ^ vc) <<< 7;

    state[a] = va;
    state[b] = vb;
    state[c] = vc;
    state[d] = vd;
    return va;
}
")

(defparameter *standalone-sys-source*
  "// Standalone Canto-Mini v2 ELF Executable:
// Exercises structs (C-ABI layout + sizeof), .data/.bss globals, .rodata strings,
// break/continue/else-if/&&/||/!, internal calls, extern variadic printf, and
// full RFC 8439 Section 2.3.2 20-round ChaCha20 Block Function!

struct FrameHeader {
    tag: u8;
    len: u16;
    flags: i32;
    label: *u8;
}

extern fn printf(fmt: *u8, ...) -> i32;

global g_magic: i32 = 42;
global g_init: u32[16];
global g_work: u32[16];
global g_out:  u32[16];

fn chacha20_qr(st: *u32, a: i32, b: i32, c: i32, d: i32) -> u32 {
    let va: u32 = st[a];
    let vb: u32 = st[b];
    let vc: u32 = st[c];
    let vd: u32 = st[d];

    va = va + vb; vd = (vd ^ va) <<< 16;
    vc = vc + vd; vb = (vb ^ vc) <<< 12;
    va = va + vb; vd = (vd ^ va) <<< 8;
    vc = vc + vd; vb = (vb ^ vc) <<< 7;

    st[a] = va;
    st[b] = vb;
    st[c] = vc;
    st[d] = vd;
    return va;
}

fn chacha20_block(init: *u32, work: *u32, out: *u32) -> void {
    let i: i32 = 0;
    while (i < 16) {
        work[i] = init[i];
        i = i + 1;
    }
    let round: i32 = 0;
    while (round < 10) {
        chacha20_qr(work, 0, 4, 8, 12);
        chacha20_qr(work, 1, 5, 9, 13);
        chacha20_qr(work, 2, 6, 10, 14);
        chacha20_qr(work, 3, 7, 11, 15);
        chacha20_qr(work, 0, 5, 10, 15);
        chacha20_qr(work, 1, 6, 11, 12);
        chacha20_qr(work, 2, 7, 8, 13);
        chacha20_qr(work, 3, 4, 9, 14);
        round = round + 1;
    }
    let j: i32 = 0;
    while (j < 16) {
        out[j] = work[j] + init[j];
        j = j + 1;
    }
    return;
}

fn test_control_and_struct(hdr: *FrameHeader) -> i32 {
    hdr->tag = 7;
    hdr->len = 512;
    hdr->flags = g_magic;
    hdr->label = \"CANTO-v2\";

    let acc: i32 = 0;
    let k: i32 = 0;
    while (k < 20) {
        k = k + 1;
        if (k == 3 || k == 5) {
            continue;
        } else if (k > 6 && acc >= 10) {
            break;
        } else {
            acc = acc + k;
        }
    }
    // k=1(acc=1), k=2(acc=3), k=3(skip), k=4(acc=7), k=5(skip), k=6(acc=13), k=7(break)
    if (!acc || hdr->tag != 7 || hdr->len != 512 || hdr->flags != 42) {
        return 0;
    }
    return acc;
}

fn main() -> i32 {
    let hdr: FrameHeader;
    let sz: i64 = sizeof(FrameHeader);
    if (sz != 16) {
        printf(\"FAIL: sizeof(FrameHeader) = %ld (expected 16)\\n\", sz);
        return 1;
    }
    let acc: i32 = test_control_and_struct(&hdr);
    if (acc != 13) {
        printf(\"FAIL: control/struct acc = %d (expected 13)\\n\", acc);
        return 2;
    }

    // RFC 8439 Section 2.3.2 ChaCha20 Block Test Vector
    g_init[0]  = 0x61707865; g_init[1]  = 0x3320646e;
    g_init[2]  = 0x79622d32; g_init[3]  = 0x6b206574;
    g_init[4]  = 0x03020100; g_init[5]  = 0x07060504;
    g_init[6]  = 0x0b0a0908; g_init[7]  = 0x0f0e0d0c;
    g_init[8]  = 0x13121110; g_init[9]  = 0x17161514;
    g_init[10] = 0x1b1a1918; g_init[11] = 0x1f1e1d1c;
    g_init[12] = 0x00000001; g_init[13] = 0x09000000;
    g_init[14] = 0x4a000000; g_init[15] = 0x00000000;

    chacha20_block(g_init, g_work, g_out);

    if (g_out[0] != 0xe4e7f110 || g_out[1] != 0x15593bd1 ||
        g_out[14] != 0xe883d0cb || g_out[15] != 0x4e3c50a2) {
        printf(\"FAIL: ChaCha20 block mismatch: %08x %08x\\n\", g_out[0], g_out[15]);
        return 3;
    }

    printf(\"PASS: Standalone Canto-Mini ELF (%s, sizeof=%ld, acc=%d, ChaCha20=0x%08x..0x%08x)\\n\",
           hdr.label, sz, acc, g_out[0], g_out[15]);
    return 0;
}
")

(defparameter *leakage-source*
  "fn bad_fn(x) {
    raw_goto escape;
    return x;
}
")

(defun run-tests ()
  (let ((passed 0)
        (total 0))
    (flet ((check (label ok &optional detail)
             (incf total)
             (if ok
                 (progn (incf passed)
                        (format t "PASS: ~A~@[ (~A)~]~%" label detail))
                 (format t "FAIL: ~A~@[ (~A)~]~%" label detail))))
      ;; Test 1: Compile C-callable kernel benchmark
      (multiple-value-bind (payload errs)
          (compile-mini-source *bench-programs-source*)
        (check "Canto-Mini 6-layer tower compiled gcd, array_sum, chacha20_qr"
               (and (null errs) (mini-payload-p payload))
               (if errs (first errs)
                   (format nil "~D verified stanzas, ~D real ops, ~D DAG-reordered, ~D pad ops"
                           (mini-payload-stanza-count payload)
                           (mini-payload-real-ops payload)
                           (mini-payload-dag-reordered payload)
                           (mini-payload-pad-ops payload))))
        (when payload
          (multiple-value-bind (ok-p diags)
              (canto.stage1:verify-pir (mini-payload-pir-text payload) :isa :fixed32)
            (declare (ignore ok-p))
            (let ((stzs (canto.stage1::parse-pir (mini-payload-pir-text payload)))
                  (s1-errs (remove-if-not (lambda (d) (eq (canto.stage1::diagnostic-severity d) :error))
                                          diags)))
              (check "Stage 1 verified all emitted Canto-Mini kernel stanzas (meter, rhyme, 64B L1i)"
                     (and (null s1-errs) (> (length stzs) 0))
                     (format nil "~D stanzas, 0 errors" (length stzs)))))
          (check "Stage 5 computed D12 Tonnetz seals for all stanzas"
                 (= (length (mini-payload-d12-seals payload))
                    (mini-payload-stanza-count payload))
                 (format nil "first seal: ~A -> ~A"
                         (caar (mini-payload-d12-seals payload))
                         (cdar (mini-payload-d12-seals payload))))))
      ;; Test 2: Compile standalone systems program (structs, globals, strings, calls, extern printf, ChaCha20 block)
      (multiple-value-bind (payload errs)
          (compile-mini-source *standalone-sys-source*)
        (check "Canto-Mini v2 compiled standalone ELF program (structs, globals, strings, extern printf, ChaCha20 block)"
               (and (null errs) (mini-payload-p payload))
               (if errs (first errs)
                   (format nil "~D verified stanzas, ~D real ops, ~D DAG-reordered"
                           (mini-payload-stanza-count payload)
                           (mini-payload-real-ops payload)
                           (mini-payload-dag-reordered payload))))
        (when payload
          (let ((asm (mini-payload-asm-text payload)))
            (check "Standalone x86-64 assembly has .rodata, .data, .bss, call printf@PLT, .globl main"
                   (and (search ".section .rodata" asm)
                        (search ".data" asm)
                        (search ".bss" asm)
                        (search "call printf@PLT" asm)
                        (search ".globl main" asm))))))
      ;; Test 3: E0501 TowerLeakage blocks abolished raw_goto in Layer 6
      (multiple-value-bind (payload errs)
          (compile-mini-source *leakage-source*)
        (declare (ignore payload))
        (check "E0501 TowerLeakage blocked abolished raw_goto in MiniSurface"
               (and errs (some (lambda (e) (search "E0501" e)) errs))
               (first errs)))
      ;; Test 4: Undeclared variable caught at Layer 6
      (multiple-value-bind (payload errs)
          (compile-mini-source "fn broken(x) { return y; }")
        (declare (ignore payload))
        (check "MiniSurface rejected undeclared variable 'y'"
               (and errs (some (lambda (e) (search "undeclared" e)) errs))
               (first errs))))
    (format t "~%~D/~D Canto-Mini tests passed.~%" passed total)
    (= passed total)))

(defun read-file-all (path)
  (with-open-file (in path :direction :input :external-format :utf-8)
    (with-output-to-string (out)
      (loop for line = (read-line in nil nil)
            while line
            do (write-line line out)))))

(defun write-file-all (path text)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))

(defun cli-args ()
  #+sbcl (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun exit-code (code)
  #+sbcl (sb-ext:exit :code code)
  #+clisp (ext:exit code)
  #+ecl (ext:quit code)
  #-(or sbcl clisp ecl) code)

(defun emit-source-to-files (src asm-out pir-out midi-out label &key trace)
  (multiple-value-bind (payload errs)
      (compile-mini-source src :trace trace)
    (when errs
      (dolist (e errs) (format *error-output* "~A~%" e))
      (exit-code 1))
    (write-file-all asm-out (mini-payload-asm-text payload))
    (when pir-out
      (write-file-all pir-out (mini-payload-pir-text payload)))
    (when midi-out
      (canto.stage5:compile-pir-to-midi (mini-payload-pir-text payload) midi-out
                                        :isa :fixed32 :meter-mode *meter-mode*))
    (format t "Compiled ~A (~D verified stanzas) -> ~A~%"
            label (mini-payload-stanza-count payload) asm-out)
    (exit-code 0)))

(defun main ()
  (let* ((args (cli-args))
         (pir-out nil)
         (midi-out nil)
         (trace nil)
         (pos '()))
    (loop while args
          for a = (pop args)
          do (cond
               ((string= a "--test") (push :test pos))
               ((string= a "--emit-bench") (push :emit-bench pos))
               ((string= a "--emit-standalone") (push :emit-standalone pos))
               ((string= a "--trace") (setf trace t))
               ((string= a "--meter=strict") (setf *meter-mode* :strict))
               ((string= a "--meter=soft") (setf *meter-mode* :soft))
               ((string= a "--meter")
                (let ((m (pop args)))
                  (setf *meter-mode* (if (string-equal m "soft") :soft :strict))))
               ((string= a "--pir") (setf pir-out (pop args)))
               ((string= a "--midi") (setf midi-out (pop args)))
               (t (push a pos))))
    (setf pos (nreverse pos))
    (cond
      ((or (null pos) (eq (first pos) :test))
       (exit-code (if (run-tests) 0 1)))
      ((eq (first pos) :emit-bench)
       (unless (second pos)
         (format *error-output* "Usage: canto-mini.lisp --emit-bench <out.s> [--pir <out.pir>] [--midi <out.mid>]~%")
         (exit-code 2))
       (emit-source-to-files *bench-programs-source* (second pos) pir-out midi-out
                             "Canto-Mini benchmark" :trace trace))
      ((eq (first pos) :emit-standalone)
       (unless (second pos)
         (format *error-output* "Usage: canto-mini.lisp --emit-standalone <out.s> [--pir <out.pir>] [--midi <out.mid>]~%")
         (exit-code 2))
       (emit-source-to-files *standalone-sys-source* (second pos) pir-out midi-out
                             "Canto-Mini standalone ELF" :trace trace))
      (t
       (unless (and (first pos) (second pos))
         (format *error-output* "Usage: canto-mini.lisp <input.canto> <out.s> [--pir <out.pir>] [--midi <out.mid>]~%")
         (exit-code 2))
       (emit-source-to-files (read-file-all (first pos)) (second pos) pir-out midi-out
                             (first pos) :trace trace)))))

(unless *canto-mini-as-library*
  (main))
