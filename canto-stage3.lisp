;;;; canto-stage3.lisp — CANTO Stage 3: 2-Layer PEG Parser & Lowering PoC (SPEC-0001 Rev 3)
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).
;;;;
;;;; Usage:
;;;;   sbcl --script canto-stage3.lisp                                ; run built-in E2E PoC + tests
;;;;   sbcl --script canto-stage3.lisp --emit-pir                     ; print lowered P-IR
;;;;   sbcl --script canto-stage3.lisp --arch riscv64 in.canto -o out.s

;;; Load Stages 1 and 2 without triggering their CLI (main)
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
    (unless (find-package '#:canto.stage2) (load-without-main "canto-stage2.lisp"))))

(defpackage #:canto.stage3
  (:use #:cl)
  (:export #:parse-canto-dsl
           #:lower-class-to-pir
           #:compile-canto
           #:run-stage3-tests))

(in-package #:canto.stage3)

;;; ---------------------------------------------------------------------------
;;; 1. Minimal PEG Parser Combinator Engine
;;;    Every parser is (lambda (text pos) -> (values ok-p value next-pos)).
;;; ---------------------------------------------------------------------------

(defun ident-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_)))

(defun skip-ws-and-comments (text pos)
  "Advance POS past whitespace and // line comments."
  (let ((len (length text)))
    (loop
      (loop while (and (< pos len)
                       (member (char text pos) '(#\Space #\Tab #\Newline #\Return)))
            do (incf pos))
      (if (and (< (1+ pos) len)
               (char= (char text pos) #\/)
               (char= (char text (1+ pos)) #\/))
          (loop while (and (< pos len) (char/= (char text pos) #\Newline))
                do (incf pos))
          (return pos)))))

(defun peg-lit (str)
  "Match exact literal STR after skipping whitespace."
  (let ((slen (length str)))
    (lambda (text pos)
      (let ((p (skip-ws-and-comments text pos)))
        (if (and (<= (+ p slen) (length text))
                 (string= text str :start1 p :end1 (+ p slen)))
            (values t str (+ p slen))
            (values nil nil pos))))))

(defun peg-kw (kw)
  "Match keyword KW ensuring it is not a prefix of a longer identifier."
  (let ((klen (length kw)))
    (lambda (text pos)
      (let ((p (skip-ws-and-comments text pos)))
        (if (and (<= (+ p klen) (length text))
                 (string= text kw :start1 p :end1 (+ p klen))
                 (or (= (+ p klen) (length text))
                     (not (ident-char-p (char text (+ p klen))))))
            (values t kw (+ p klen))
            (values nil nil pos))))))

(defun peg-ident ()
  "Match [A-Za-z_][A-Za-z0-9_]*."
  (lambda (text pos)
    (let* ((p (skip-ws-and-comments text pos))
           (len (length text)))
      (if (and (< p len)
               (let ((c (char text p))) (or (alpha-char-p c) (char= c #\_))))
          (let ((end p))
            (loop while (and (< end len) (ident-char-p (char text end)))
                  do (incf end))
            (values t (subseq text p end) end))
          (values nil nil pos)))))

(defun peg-int ()
  "Match an unsigned decimal integer."
  (lambda (text pos)
    (let* ((p (skip-ws-and-comments text pos))
           (len (length text)))
      (if (and (< p len) (digit-char-p (char text p)))
          (let ((end p))
            (loop while (and (< end len) (digit-char-p (char text end)))
                  do (incf end))
            (values t (parse-integer text :start p :end end) end))
          (values nil nil pos)))))

(defun peg-seq (&rest parsers)
  "Match all PARSERS in order; backtrack on failure."
  (lambda (text pos)
    (let ((cur pos)
          (vals '()))
      (dolist (p parsers (values t (nreverse vals) cur))
        (multiple-value-bind (ok val next) (funcall p text cur)
          (unless ok (return (values nil nil pos)))
          (push val vals)
          (setf cur next))))))

(defun peg-choice (&rest parsers)
  "Ordered PEG choice (/): return first matching parser."
  (lambda (text pos)
    (dolist (p parsers (values nil nil pos))
      (multiple-value-bind (ok val next) (funcall p text pos)
        (when ok (return (values t val next)))))))

(defun peg-opt (parser)
  "Optional match (?): succeeds with NIL if PARSER fails."
  (lambda (text pos)
    (multiple-value-bind (ok val next) (funcall parser text pos)
      (if ok
          (values t val next)
          (values t nil pos)))))

(defun peg-many (parser)
  "Zero-or-more match (*)."
  (lambda (text pos)
    (let ((cur pos)
          (vals '()))
      (loop
        (multiple-value-bind (ok val next) (funcall parser text cur)
          (if (and ok (> next cur))
              (progn (push val vals) (setf cur next))
              (return (values t (nreverse vals) cur))))))))

(defun peg-map (parser fn)
  "Transform a matched value with FN."
  (lambda (text pos)
    (multiple-value-bind (ok val next) (funcall parser text pos)
      (if ok
          (values t (funcall fn val) next)
          (values nil nil pos)))))

;;; ---------------------------------------------------------------------------
;;; 2. Layer 2 DSL AST & Grammar (Class -> RuleBlock -> Cond / Handler / RawGoto)
;;; ---------------------------------------------------------------------------

(defstruct ast-class   name parent rules)
(defstruct ast-rule    name cond stmts)
(defstruct ast-cond    metric op limit unit)
(defstruct ast-handler action code)
(defstruct ast-goto    target)

(defun p-cond ()
  (peg-map
   (peg-seq (peg-ident)
            (peg-choice (peg-lit ">=") (peg-lit "<=") (peg-lit "==")
                        (peg-lit ">")  (peg-lit "<"))
            (peg-int)
            (peg-opt (peg-seq (peg-lit "/") (peg-ident))))
   (lambda (parts)
     (destructuring-bind (metric op limit unit-pair) parts
       (make-ast-cond :metric metric
                      :op op
                      :limit limit
                      :unit (second unit-pair))))))

(defun p-handler ()
  (peg-map
   (peg-seq (peg-kw "on_trip")
            (peg-lit "->")
            (peg-ident)
            (peg-opt (peg-seq (peg-kw "with") (peg-int)))
            (peg-lit ";"))
   (lambda (parts)
     (destructuring-bind (_1 _2 action with-pair _3) parts
       (declare (ignore _1 _2 _3))
       (make-ast-handler :action action
                         :code (or (second with-pair) 1))))))

(defun p-raw-goto ()
  "Parsed so lowering can catch abolished RawGoto usage as E0501: TowerLeakage."
  (peg-map
   (peg-seq (peg-kw "goto") (peg-ident) (peg-lit ";"))
   (lambda (parts)
     (make-ast-goto :target (second parts)))))

(defun p-stmt ()
  (peg-choice (p-handler) (p-raw-goto)))

(defun p-rule ()
  (peg-map
   (peg-seq (peg-kw "rule")
            (peg-ident)
            (peg-opt (peg-seq (peg-kw "when") (p-cond)))
            (peg-lit "{")
            (peg-many (p-stmt))
            (peg-lit "}"))
   (lambda (parts)
     (destructuring-bind (_1 name when-pair _2 stmts _3) parts
       (declare (ignore _1 _2 _3))
       (make-ast-rule :name name
                      :cond (second when-pair)
                      :stmts stmts)))))

(defun p-class ()
  (peg-map
   (peg-seq (peg-kw "class")
            (peg-ident)
            (peg-lit ":")
            (peg-kw "extends")
            (peg-ident)
            (peg-lit "{")
            (peg-many (p-rule))
            (peg-lit "}"))
   (lambda (parts)
     (destructuring-bind (_1 name _2 _3 parent _4 rules _5) parts
       (declare (ignore _1 _2 _3 _4 _5))
       (make-ast-class :name name :parent parent :rules rules)))))

(defun parse-canto-dsl (source)
  "Parse CANTO DSL source via PEG into an AST-CLASS struct (or signal an error)."
  (multiple-value-bind (ok ast next) (funcall (p-class) source 0)
    (let ((eof (skip-ws-and-comments source next)))
      (unless (and ok (= eof (length source)))
        (error "PEG syntax error near offset ~D: ~S"
               eof (subseq source eof (min (+ eof 40) (length source)))))
      ast)))

;;; ---------------------------------------------------------------------------
;;; 3. Lowering Pass: Layer 2 DSL AST -> Layer 1 Prosodic IR (P-IR)
;;; ---------------------------------------------------------------------------

;;; Verified ABAB rhyme-tail quadruples (A1 A2 B1 B2) backed by Stage 1's CMU map
(defparameter *rhyme-quartets*
  '(("rate" "gate" "cap"  "trap")
    ("line" "sign" "bit"  "hit")
    ("node" "code" "lock" "block")
    ("byte" "site" "end"  "send")))

(defun select-quartet (idx)
  (nth (mod idx (length *rhyme-quartets*)) *rhyme-quartets*))

(defun check-tower-leakage (cls)
  "Reject syntax abolished (-) by ControlFlow (RawGoto -> E0501: TowerLeakage)."
  (let ((errors '()))
    (dolist (rule (ast-class-rules cls))
      (dolist (stmt (ast-rule-stmts rule))
        (when (ast-goto-p stmt)
          (push (format nil "[ERROR] E0501 (TowerLeakage) in ~A::~A: Syntax RawGoto ('goto ~A;') was abolished by ControlFlow (Layer 4) and cannot be resurrected in ~A."
                        (ast-class-name cls) (ast-rule-name rule)
                        (ast-goto-target stmt) (ast-class-name cls))
                errors))))
    (nreverse errors)))

(defun lower-rule-to-pir (rule stanza-idx)
  "Lower a single AST-RULE into a 4-line Iambic Dimeter ABAB P-IR quatrain,
materializing the condition threshold and comparison direction."
  (let* ((rname (ast-rule-name rule))
         (cond-node (ast-rule-cond rule))
         (handler (find-if #'ast-handler-p (ast-rule-stmts rule)))
         (metric (if cond-node (ast-cond-metric cond-node) "req"))
         (op     (if cond-node (ast-cond-op cond-node) ">"))
         (raw-limit (if cond-node (ast-cond-limit cond-node) 0))
         (eff-limit (cond
                      ((string= op ">=") (1- raw-limit))
                      ((string= op "<=") (1+ raw-limit))
                      (t raw-limit)))
         (cmp-rhs-first (or (string= op "<") (string= op "<=")))
         (ptr-name (format nil "ptr_~A" (string-downcase metric)))
         (code-val (if handler (ast-handler-code handler) 1))
         (quartet (select-quartet stanza-idx)))
    (destructuring-bind (a1 a2 b1 b2) quartet
      (with-output-to-string (out)
        (format out "; Stanza ~D: ~A_Check (Iambic Dimeter | ABAB Cross-Rhyme | .p2align 6)~%"
                (1+ stanza-idx) rname)
        (format out "xor %z, %z, %z       | load %cur, [%~A] | add %lim, %z, ~D     | store %lim, [%~A]~%"
                ptr-name eff-limit a1)
        (format out "add %nxt, %cur, 1    | store %nxt, [%~A]| cmp %over, ~A, ~A | store %over, [%~A]~%"
                ptr-name (if cmp-rhs-first "%lim" "%nxt") (if cmp-rhs-first "%nxt" "%lim") b1)
        (format out "add %code, %z, ~D   | load %chk, [%~A]      | and %flg, %chk, 1    | store %code, [%~A]~%"
                code-val b1 a2)
        (format out "xor %zero, %z, %z    | load %val, [%~A]      | cmp %go, %val, %zero | br %go, label %~A~%~%"
                b1 b2)))))

(defun lower-class-to-pir (cls)
  "Lower an AST-CLASS to P-IR text. Returns (values pir-text leakage-errors)."
  (let ((leakage (check-tower-leakage cls)))
    (if leakage
        (values nil leakage)
        (values
         (with-output-to-string (out)
           (format out "; Lowered from CANTO class ~A : extends ~A~%~%"
                   (ast-class-name cls) (ast-class-parent cls))
           (loop for rule in (ast-class-rules cls)
                 for idx from 0
                 do (write-string (lower-rule-to-pir rule idx) out)))
         nil))))

;;; ---------------------------------------------------------------------------
;;; 4. End-to-End Driver: DSL -> PEG -> Lowering -> Stage 1 -> Stage 2
;;; ---------------------------------------------------------------------------

(defun compile-canto (source &key (arch :aarch64) (allow-slant-coercion nil))
  "Compile CANTO DSL source all the way to verified native ASM.
Returns (values asm-string pir-string diagnostics)."
  (let ((ast (parse-canto-dsl source)))
    (multiple-value-bind (pir leakage-errors) (lower-class-to-pir ast)
      (when leakage-errors
        (return-from compile-canto (values nil nil leakage-errors)))
      (multiple-value-bind (asm diags)
          (canto.stage2:compile-pir-to-asm pir
                                           :arch arch
                                           :allow-slant-coercion allow-slant-coercion)
        (values asm pir (mapcar #'canto.stage1::format-diagnostic diags))))))

;;; ---------------------------------------------------------------------------
;;; 5. Built-in Stage 3 Proof-of-Concept & Test Suite
;;; ---------------------------------------------------------------------------

(defparameter *spec-rate-limiter-dsl*
"class RateLimiter : extends QuotaVocab {
    rule BurstLimit when reqs > 100/s {
        on_trip -> reject with 429;
    }
}
")

(defparameter *tower-leakage-dsl*
"class BadLimiter : extends QuotaVocab {
    rule SneakyJump when reqs > 50/s {
        goto escape_hatch;
        on_trip -> reject with 429;
    }
}
")

(defun run-stage3-tests (&key (arch :aarch64) (emit-pir nil))
  ;; Test 1: Full SPEC-0001 Part III RateLimiter E2E compilation
  (multiple-value-bind (asm pir diags)
      (compile-canto *spec-rate-limiter-dsl* :arch arch)
    (assert (and asm pir (null diags)) ()
            "Expected RateLimiter to compile cleanly, got diags: ~A" diags)
    (format t "PASS: RateLimiter DSL -> PEG -> P-IR -> Stage 1 -> Stage 2 (~A)~%" arch)
    (when emit-pir
      (format t "~%--- Lowered P-IR ---~%~A" pir))
    (format t "~%--- Emitted ~A ASM ---~%~A" arch asm))
  ;; Test 2: Abolished syntax detection (E0501: TowerLeakage)
  (multiple-value-bind (asm pir diags)
      (compile-canto *tower-leakage-dsl* :arch arch)
    (declare (ignore pir))
    (assert (and (null asm)
                 (some (lambda (m) (search "E0501" m)) diags))
            () "Expected E0501 TowerLeakage, got: ~A" diags)
    (format t "PASS: E0501 TowerLeakage caught abolished RawGoto~%")
    (dolist (d diags) (format t "      ~A~%" d))))

;;; ---------------------------------------------------------------------------
;;; 6. CLI Entrypoint
;;; ---------------------------------------------------------------------------

(defun cli-args ()
  #+sbcl  (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl   (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun main ()
  (let ((arch :aarch64)
        (emit-pir nil)
        (allow-slant nil)
        (input-file nil)
        (output-file nil)
        (args (cli-args)))
    (loop while args
          for arg = (pop args)
          do (cond
               ((string= arg "--arch") (setf arch (canto.stage2::parse-arch (pop args))))
               ((string= arg "-o")     (setf output-file (pop args)))
               ((string= arg "--emit-pir") (setf emit-pir t))
               ((string= arg "--allow-slant-coercion") (setf allow-slant t))
               (t (setf input-file arg))))
    (if (null input-file)
        (run-stage3-tests :arch arch :emit-pir emit-pir)
        (let ((src (canto.stage1::read-file-string input-file)))
          (multiple-value-bind (asm pir diags)
              (compile-canto src :arch arch :allow-slant-coercion allow-slant)
            (dolist (d diags) (format *error-output* "~A~%" d))
            (unless asm
              #+sbcl (sb-ext:exit :code 1)
              #+clisp (ext:exit 1)
              #+ecl (ext:quit 1)
              (return-from main nil))
            (when emit-pir (format *error-output* "~A~%" pir))
            (if output-file
                (with-open-file (out output-file :direction :output :if-exists :supersede)
                  (write-string asm out))
                (write-string asm)))))))

(main)