;;;; canto-stage2.lisp — CANTO Stage 2: Direct Prosodic ASM Emitter (SPEC-0001 Rev 3)
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).
;;;;
;;;; Usage:
;;;;   sbcl --script canto-stage2.lisp                                   ; emit BurstLimit_Check (aarch64)
;;;;   sbcl --script canto-stage2.lisp --arch riscv64                    ; emit BurstLimit_Check (riscv64)
;;;;   sbcl --script canto-stage2.lisp --arch x86-64                     ; emit BurstLimit_Check (x86-64)
;;;;   sbcl --script canto-stage2.lisp --arch aarch64 in.pir -o out.s    ; verify & emit file

;;; Load Stage 1 without triggering its CLI (main)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package '#:canto.stage1)
    (let ((stage1 (merge-pathnames "canto-stage1.lisp"
                                   (or *load-truename* *default-pathname-defaults*))))
      (with-open-file (in stage1 :direction :input :external-format :utf-8)
        (let ((*package* (find-package '#:cl-user)))
          (loop for form = (read in nil :eof)
                until (eq form :eof)
                unless (and (consp form)
                            (symbolp (car form))
                            (string= (symbol-name (car form)) "MAIN")
                            (null (cdr form)))
                  do (eval form)))))))

(defpackage #:canto.stage2
  (:use #:cl)
  (:export #:compile-pir-to-asm
           #:emit-stanza-asm))

(in-package #:canto.stage2)

;;; ---------------------------------------------------------------------------
;;; 1. Target Register Banks & ABI Tables
;;; ---------------------------------------------------------------------------

(defparameter *aarch64-scalars*
  #("w0" "w1" "w2" "w3" "w4" "w5" "w6" "w7"
    "w8" "w9" "w10" "w11" "w12" "w13" "w14" "w15"))
(defparameter *aarch64-ptrs*
  #("x19" "x20" "x21" "x22" "x23" "x24" "x25" "x26" "x27" "x28"))

(defparameter *riscv64-scalars*
  #("t0" "t1" "t2" "t3" "t4" "t5" "t6"
    "a0" "a1" "a2" "a3" "a4" "a5" "a6" "a7" "s0"))
(defparameter *riscv64-ptrs*
  #("s1" "s2" "s3" "s4" "s5" "s6" "s7" "s8" "s9" "s10" "s11"))

(defparameter *x86-64-scalars*
  #("eax" "ecx" "edx" "esi" "edi"
    "r8d" "r9d" "r10d" "r11d" "r12d" "r13d" "r14d" "r15d"))
(defparameter *x86-64-ptrs*
  #("rbx" "rbp" "r12" "r13" "r14" "r15" "rdi" "rsi"))

(defstruct reg-alloc
  arch
  (scalar-map (make-hash-table :test #'equal))
  (ptr-map    (make-hash-table :test #'equal))
  (next-scalar 0)
  (next-ptr    0))

(defun clean-sym (tok)
  (string-downcase (string-trim '(#\[ #\] #\% #\, #\Space #\Tab) tok)))

(defun integer-literal-p (tok)
  (let ((s (string-trim '(#\, #\Space #\Tab) tok)))
    (and (> (length s) 0)
         (let ((start (if (member (char s 0) '(#\+ #\-)) 1 0)))
           (and (< start (length s))
                (every #'digit-char-p (subseq s start)))))))

(defun scalar-bank (arch)
  (ecase arch
    (:aarch64 *aarch64-scalars*)
    (:riscv64 *riscv64-scalars*)
    (:x86-64  *x86-64-scalars*)))

(defun ptr-bank (arch)
  (ecase arch
    (:aarch64 *aarch64-ptrs*)
    (:riscv64 *riscv64-ptrs*)
    (:x86-64  *x86-64-ptrs*)))

(defun alloc-scalar (ra tok)
  (let* ((name (clean-sym tok))
         (existing (gethash name (reg-alloc-scalar-map ra))))
    (or existing
        (let* ((bank (scalar-bank (reg-alloc-arch ra)))
               (idx (reg-alloc-next-scalar ra)))
          (when (>= idx (length bank))
            (error "Register pool exhausted for ~A (scalar ~A)" (reg-alloc-arch ra) name))
          (incf (reg-alloc-next-scalar ra))
          (setf (gethash name (reg-alloc-scalar-map ra)) (aref bank idx))))))

(defun alloc-ptr (ra tok)
  (let* ((name (clean-sym tok))
         (existing (gethash name (reg-alloc-ptr-map ra))))
    (or existing
        (let* ((bank (ptr-bank (reg-alloc-arch ra)))
               (idx (reg-alloc-next-ptr ra)))
          (when (>= idx (length bank))
            (error "Pointer register pool exhausted for ~A (ptr ~A)" (reg-alloc-arch ra) name))
          (incf (reg-alloc-next-ptr ra))
          (setf (gethash name (reg-alloc-ptr-map ra)) (aref bank idx))))))

(defun alloc-fp (ra tok)
  "Map scalar index to FP register (sN / fN / xmmN) for fadd."
  (let ((reg (alloc-scalar ra tok))
        (idx (position (alloc-scalar ra tok) (scalar-bank (reg-alloc-arch ra)) :test #'string=)))
    (declare (ignore reg))
    (ecase (reg-alloc-arch ra)
      (:aarch64 (format nil "s~D" idx))
      (:riscv64 (format nil "f~D" idx))
      (:x86-64  (format nil "xmm~D" idx)))))

;;; ---------------------------------------------------------------------------
;;; 2. 1-to-1 Target Instruction Emitters (Zero Reordering)
;;; ---------------------------------------------------------------------------

(defun emit-op-aarch64 (op ra)
  (let* ((mnem (string-downcase (canto.stage1::pir-op-opcode op)))
         (toks (canto.stage1::pir-op-tokens op))
         (a1 (second toks))
         (a2 (third toks))
         (a3 (fourth toks)))
    (cond
      ((string= mnem "xor")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "eor  ~A, ~A, #~A" d s1 a3)
             (format nil "eor  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "add")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "add  ~A, ~A, #~A" d s1 a3)
             (format nil "add  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "sub")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "sub  ~A, ~A, #~A" d s1 a3)
             (format nil "sub  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "and")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "and  ~A, ~A, #~A" d s1 a3)
             (format nil "and  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "shl")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "lsl  ~A, ~A, #~A" d s1 a3)
             (format nil "lsl  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "cmp")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "subs ~A, ~A, #~A" d s1 a3)
             (format nil "subs ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "load")
       (format nil "ldr  ~A, [~A]" (alloc-scalar ra a1) (alloc-ptr ra a2)))
      ((string= mnem "store")
       (format nil "str  ~A, [~A]" (alloc-scalar ra a1) (alloc-ptr ra a2)))
      ((string= mnem "mul")
       (format nil "mul  ~A, ~A, ~A"
               (alloc-scalar ra a1) (alloc-scalar ra a2) (alloc-scalar ra a3)))
      ((string= mnem "div")
       (format nil "sdiv ~A, ~A, ~A"
               (alloc-scalar ra a1) (alloc-scalar ra a2) (alloc-scalar ra a3)))
      ((string= mnem "fadd")
       (format nil "fadd ~A, ~A, ~A"
               (alloc-fp ra a1) (alloc-fp ra a2) (alloc-fp ra a3)))
      ((string= mnem "br")
       (format nil "cbnz ~A, ~A" (alloc-scalar ra a1) (clean-sym (car (last toks)))))
      ((string= mnem "call")
       (format nil "bl   ~A" (clean-sym (car (last toks)))))
      (t (error "Unsupported AArch64 opcode: ~A" mnem)))))

(defun emit-op-riscv64 (op ra)
  (let* ((mnem (string-downcase (canto.stage1::pir-op-opcode op)))
         (toks (canto.stage1::pir-op-tokens op))
         (a1 (second toks))
         (a2 (third toks))
         (a3 (fourth toks)))
    (cond
      ((string= mnem "xor")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "xori ~A, ~A, ~A" d s1 a3)
             (format nil "xor  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "add")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "addi ~A, ~A, ~A" d s1 a3)
             (format nil "add  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "sub")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "addi ~A, ~A, -~A" d s1 a3)
             (format nil "sub  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "and")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "andi ~A, ~A, ~A" d s1 a3)
             (format nil "and  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "shl")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "slli ~A, ~A, ~A" d s1 a3)
             (format nil "sll  ~A, ~A, ~A" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "cmp")
       ;; slt d, rhs, lhs computes (lhs > rhs) in 1 single 32-bit RV64I op
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "slti ~A, ~A, ~A" d s1 a3)
             (format nil "slt  ~A, ~A, ~A" d (alloc-scalar ra a3) s1))))
      ((string= mnem "load")
       (format nil "lw   ~A, 0(~A)" (alloc-scalar ra a1) (alloc-ptr ra a2)))
      ((string= mnem "store")
       (format nil "sw   ~A, 0(~A)" (alloc-scalar ra a1) (alloc-ptr ra a2)))
      ((string= mnem "mul")
       (format nil "mul  ~A, ~A, ~A"
               (alloc-scalar ra a1) (alloc-scalar ra a2) (alloc-scalar ra a3)))
      ((string= mnem "div")
       (format nil "div  ~A, ~A, ~A"
               (alloc-scalar ra a1) (alloc-scalar ra a2) (alloc-scalar ra a3)))
      ((string= mnem "fadd")
       (format nil "fadd.s ~A, ~A, ~A"
               (alloc-fp ra a1) (alloc-fp ra a2) (alloc-fp ra a3)))
      ((string= mnem "br")
       (format nil "bne  ~A, zero, ~A" (alloc-scalar ra a1) (clean-sym (car (last toks)))))
      ((string= mnem "call")
       (format nil "jal  ra, ~A" (clean-sym (car (last toks)))))
      (t (error "Unsupported RISC-V opcode: ~A" mnem)))))

(defun emit-op-x86-64 (op ra)
  "Emit compact Intel-syntax x86-64 instructions guarded by the 64B assembler assertion."
  (let* ((mnem (string-downcase (canto.stage1::pir-op-opcode op)))
         (toks (canto.stage1::pir-op-tokens op))
         (a1 (second toks))
         (a2 (third toks))
         (a3 (fourth toks)))
    (cond
      ((string= mnem "xor")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (cond
           ((and (not (integer-literal-p a3)) (string= s1 (alloc-scalar ra a3)))
            (format nil "xor  ~A, ~A" d d))
           ((string= d s1)
            (format nil "xor  ~A, ~A" d (if (integer-literal-p a3) a3 (alloc-scalar ra a3))))
           (t
            (format nil "mov  ~A, ~A; xor ~A, ~A"
                    d s1 d (if (integer-literal-p a3) a3 (alloc-scalar ra a3)))))))
      ((string= mnem "add")
       ;; 3-operand add via single-instruction LEA keeps x86-64 blocks compact (<= 64B)
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (format nil "lea  ~A, [~A + ~A]" d s1 a3)
             (format nil "lea  ~A, [~A + ~A]" d s1 (alloc-scalar ra a3)))))
      ((string= mnem "sub")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2))
             (rhs (if (integer-literal-p a3) a3 (alloc-scalar ra a3))))
         (if (string= d s1)
             (format nil "sub  ~A, ~A" d rhs)
             (format nil "mov  ~A, ~A; sub ~A, ~A" d s1 d rhs))))
      ((string= mnem "and")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2))
             (rhs (if (integer-literal-p a3) a3 (alloc-scalar ra a3))))
         (if (string= d s1)
             (format nil "and  ~A, ~A" d rhs)
             (format nil "mov  ~A, ~A; and ~A, ~A" d s1 d rhs))))
      ((string= mnem "shl")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)))
         (if (integer-literal-p a3)
             (if (string= d s1)
                 (format nil "shl  ~A, ~A" d a3)
                 (format nil "mov  ~A, ~A; shl ~A, ~A" d s1 d a3))
             (format nil "mov  ~A, ~A; shl ~A, cl" d s1 d))))
      ((string= mnem "cmp")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2))
             (rhs (if (integer-literal-p a3) a3 (alloc-scalar ra a3))))
         (format nil "mov  ~A, ~A; sub ~A, ~A" d s1 d rhs)))
      ((string= mnem "load")
       (format nil "mov  ~A, DWORD PTR [~A]" (alloc-scalar ra a1) (alloc-ptr ra a2)))
      ((string= mnem "store")
       (format nil "mov  DWORD PTR [~A], ~A" (alloc-ptr ra a2) (alloc-scalar ra a1)))
      ((string= mnem "mul")
       (let ((d (alloc-scalar ra a1)) (s1 (alloc-scalar ra a2)) (s2 (alloc-scalar ra a3)))
         (if (string= d s1)
             (format nil "imul ~A, ~A" d s2)
             (format nil "mov  ~A, ~A; imul ~A, ~A" d s1 d s2))))
      ((string= mnem "div")
       (format nil "cdq; idiv ~A" (alloc-scalar ra a3)))
      ((string= mnem "fadd")
       (let ((d (alloc-fp ra a1)) (s1 (alloc-fp ra a2)) (s2 (alloc-fp ra a3)))
         (if (string= d s1)
             (format nil "addss ~A, ~A" d s2)
             (format nil "movss ~A, ~A; addss ~A, ~A" d s1 d s2))))
      ((string= mnem "br")
       (format nil "test ~A, ~A; jnz ~A"
               (alloc-scalar ra a1) (alloc-scalar ra a1) (clean-sym (car (last toks)))))
      ((string= mnem "call")
       (format nil "call ~A" (clean-sym (car (last toks)))))
      (t (error "Unsupported x86-64 opcode: ~A" mnem)))))

(defun emit-op (arch op ra)
  (ecase arch
    (:aarch64 (emit-op-aarch64 op ra))
    (:riscv64 (emit-op-riscv64 op ra))
    (:x86-64  (emit-op-x86-64  op ra))))

;;; ---------------------------------------------------------------------------
;;; 3. Stanza & Module Emitter (.p2align 6 + 64B Size Assertions)
;;; ---------------------------------------------------------------------------

(defun emit-stanza-asm (stanza &key (arch :aarch64) (stream t))
  "Emit a single verified P-IR stanza as cache-aligned native assembly."
  (let* ((name (canto.stage1::pir-stanza-name stanza))
         (lines (canto.stage1::pir-stanza-lines stanza))
         (ra (make-reg-alloc :arch arch))
         (start-lbl (format nil ".L_stanza_start_~A" name)))
    (format stream ".global ~A~%" name)
    (format stream ".p2align 6                       // 64-byte L1i cache-line alignment~%")
    (format stream "~A:~%" name)
    (format stream "~A:~%" start-lbl)
    (loop for ln in lines
          for line-idx from 1
          do (format stream "    // Line ~D~%" line-idx)
             (dolist (op (canto.stage1::pir-line-ops ln))
               (let* ((stress (canto.stage1::opcode-stress (canto.stage1::pir-op-opcode op)))
                      (tag (if (= stress 0) "da " "DUM"))
                      (asm (emit-op arch op ra)))
                 (format stream "    ~32A // ~A | ~A~%"
                         asm tag (canto.stage1::pir-op-raw op)))))
    ;; Assembler-time 64-byte L1i cache-line residency assertion
    (format stream ".if (. - ~A) > 64~%" start-lbl)
    (format stream "    .error \"E0404: StanzaCacheSpill — ~A exceeds 64B L1i cache line\"~%" name)
    (format stream ".endif~%~%")))

(defun compile-pir-to-asm (pir-text &key (arch :aarch64) (allow-slant-coercion nil))
  "Verify PIR-TEXT with Stage 1, then emit target assembly string (or NIL on errors)."
  (multiple-value-bind (ok diags)
      (canto.stage1:verify-pir pir-text :allow-slant-coercion allow-slant-coercion)
    (if (not ok)
        (values nil diags)
        (let ((stanzas (canto.stage1:parse-pir pir-text)))
          (values
           (with-output-to-string (out)
             (format out "// Generated by CANTO Stage 2 (Target: ~A)~%" arch)
             (ecase arch
               (:aarch64 (format out ".text~%~%"))
               (:riscv64 (format out ".option norvc~%.text~%~%"))
               (:x86-64  (format out ".intel_syntax noprefix~%.text~%~%")))
             (dolist (s stanzas)
               (emit-stanza-asm s :arch arch :stream out)))
           diags)))))

;;; ---------------------------------------------------------------------------
;;; 4. CLI Entrypoint
;;; ---------------------------------------------------------------------------

(defun parse-arch (str)
  (let ((s (string-downcase str)))
    (cond
      ((member s '("aarch64" "arm64") :test #'string=) :aarch64)
      ((member s '("riscv" "riscv64" "rv64") :test #'string=) :riscv64)
      ((member s '("x86-64" "x86_64" "amd64") :test #'string=) :x86-64)
      (t (error "Unknown target architecture: ~A (expected aarch64, riscv64, or x86-64)" str)))))

(defun cli-args ()
  #+sbcl  (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl   (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun main ()
  (let ((arch :aarch64)
        (allow-slant nil)
        (input-file nil)
        (output-file nil)
        (args (cli-args)))
    (loop while args
          for arg = (pop args)
          do (cond
               ((string= arg "--arch")
                (setf arch (parse-arch (pop args))))
               ((string= arg "-o")
                (setf output-file (pop args)))
               ((string= arg "--allow-slant-coercion")
                (setf allow-slant t))
               (t
                (setf input-file arg))))
    (let ((pir-text (if input-file
                        (canto.stage1::read-file-string input-file)
                        canto.stage1::*spec-burst-limit-pir*)))
      (multiple-value-bind (asm diags)
          (compile-pir-to-asm pir-text :arch arch :allow-slant-coercion allow-slant)
        (dolist (d diags)
          (format *error-output* "~A~%" (canto.stage1::format-diagnostic d)))
        (unless asm
          (format *error-output* "Compilation aborted due to Stage 1 prosodic errors.~%")
          #+sbcl (sb-ext:exit :code 1)
          (return-from main nil))
        (if output-file
            (with-open-file (out output-file :direction :output :if-exists :supersede)
              (write-string asm out))
            (write-string asm))))))

(main)