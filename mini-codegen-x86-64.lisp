;;;; mini-codegen-x86-64.lisp — P-IR Rendering, Peephole Optimizer & PIE-Safe SysV AMD64 Codegen
;;;; Part of canto-mini.lisp (loaded in fixed order; zero external dependencies).

(in-package #:canto.mini)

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
         (:cast          (format nil "cast ~A, ~A, ~D, ~D, ~D, ~D"
                                 dst (first args)
                                 (or (second args) 8) (or (third args) 1)
                                 (or (fourth args) 8) (or (fifth args) 1)))
         (:fcvt          (format nil "fcvt ~A, ~A, ~A" dst (first args)
                                 (string-downcase (symbol-name (second args)))))
         (:add-off       (format nil "add ~A, ~A, ~D" dst (first args) (second args)))
         (:lea-local     (format nil "lea ~A, ~A" dst (first args)))
         (:lea-global    (format nil "lea ~A, %g_~A" dst (first args)))
         (:lea-fn        (format nil "lea ~A, %fn_~A" dst (first args)))
         (:lea-str       (format nil "lea ~A, %str_~A" dst (string-trim '(#\.) (princ-to-string (first args)))))
         (:neg           (format nil "neg ~A, ~A" dst (first args)))
         (:fneg          (format nil "fneg ~A, ~A" dst (first args)))
         (:bitnot        (format nil "not ~A, ~A" dst (first args)))
         (:bswap64       (format nil "bswap ~A, ~A" dst (first args)))
         ((:cmp :fcmp)   (format nil "cmp ~A, ~A~A, ~A, ~A" dst
                                 (string-downcase (symbol-name (first args)))
                                 (if (and (eq kind :cmp) (eql (fifth args) 0)) "u" "")
                                 (second args) (third args)))
         (:test          (format nil "test ~A, ~A, ~A, ~A" dst
                                 (string-downcase (symbol-name (first args)))
                                 (second args) (third args)))
         (:load-idx      (format nil "load ~A, [~A], ~A, ~D" dst (first args) (second args) (or (third args) 8)))
         (:vload-idx-f64 (format nil "vload ~A, [~A], ~A" dst (first args) (second args)))
         ((:load-off :vload-off) (format nil "load ~A, [~A], ~D, ~D" dst (first args) (second args) (or (third args) 8)))
         (:load-global   (format nil "load ~A, [%g_~A], ~D, ~D" dst (first args) (or (second args) 8) (or (third args) 1)))
         (:load-f80      (format nil "f80load ~A, [~A]" dst (first args)))
         (:f80-cvt-to    (format nil "f80cvt to_~A, ~A, [~A]"
                                 (string-downcase (symbol-name (or (second args) :f64))) dst (first args)))
         (:f80-cmp       (format nil "cmp ~A, ~A, ~A, ~A" dst
                                 (string-downcase (symbol-name (first args)))
                                 (second args) (third args)))
         (:store-idx     (format nil "store ~A, [~A], ~A, ~D" dst (first args) (second args) (or (third args) 8)))
         (:vstore-idx-f64 (format nil "vstore ~A, [~A], ~A" dst (first args) (second args)))
         (:vbroadcast-f64 (format nil "vmov ~A, ~A" dst (first args)))
         ((:store-off :vstore-off) (format nil "store ~A, [~A], ~D, ~D" dst (first args) (second args) (or (third args) 8)))
         (:store-global  (format nil "store ~A, [%g_~A], ~D" dst (first args) (or (second args) 8)))
         (:store-f80     (format nil "f80store ~A, [~A]" dst (first args)))
         (:mov-f80       (format nil "f80mov ~A, 0x~16,'0X, 0x~4,'0X" dst (or (first args) 0) (or (second args) 0)))
         (:f80-binop     (format nil "f80op ~A, ~A, [~A], [~A]"
                                 (string-downcase (symbol-name (or (first args) :add)))
                                 dst (second args) (third args)))
         (:f80-neg       (format nil "f80neg ~A, [~A]" dst (first args)))
         (:f80-cvt-from  (format nil "f80cvt from_~A, ~A, [~A]"
                                 (string-downcase (symbol-name (or (second args) :f64))) dst (first args)))
         (:memcpy        (format nil "memcpy ~A, [~A], ~D" dst (first args) (or (second args) 0)))
         (:memzero       (format nil "memzero ~A, ~D" dst (or (first args) 0)))
         (:call          (let ((cargs (mapcar (lambda (a) (if (consp a) (first a) a)) (fourth args))))
                           (if cargs
                               (format nil "call ~A, ~A~{, ~A~}" dst (first args) cargs)
                               (format nil "call ~A, ~A" dst (first args)))))
         (:call-indirect (let ((cargs (mapcar (lambda (a) (if (consp a) (first a) a)) (second args))))
                           (if cargs
                               (format nil "call ~A, ~A~{, ~A~}" dst (first args) cargs)
                               (format nil "call ~A, ~A" dst (first args)))))
         (:va-start      (format nil "vastart ~A, [~A]" dst (first args)))
         (:va-arg        (format nil "vaarg ~A, [~A]" dst (first args)))
         (:va-arg-agg    (format nil "vaarg agg, ~A, [~A]" dst (first args)))
         (:alloca        (format nil "alloca ~A, ~A" dst (first args)))
         (:stacksave     (format nil "stacksave ~A" dst))
         (:stackrestore  (format nil "stackrestore ~A" dst))
         (otherwise      (format nil "~A ~A, ~A, ~A"
                                 (op-pir-mnemonic kind) dst (first args) (second args))))))
    (sched-term
     (let ((tkind (second op))
           (rword (third op))
           (targs (cdddr op)))
       (ecase tkind
         (cfg-br  (format nil "br ~A, ~A, ~A, label %~A" (first targs) (second targs) (third targs) rword))
         (cfg-jmp (format nil "jmp ~A, label %~A" (first targs) rword))
         (cfg-ret (format nil "ret ~A, %~A" (or (first targs) "void") rword)))))))

(defun render-sched-to-pir (sched-ast &optional stanza-meta)
  (with-output-to-string (out)
    (dolist (sfn (second sched-ast))
      (dolist (stz (sixth sfn))
        (format out "; Stanza ~A:~%" (second stz))
        (let ((meta (and stanza-meta (gethash (second stz) stanza-meta))))
          (when meta
            (format out "; @meta fn=~A depth=~D role=~A calls=~D~@[ poly=~A~]~%"
                    (getf meta :fn)
                    (or (getf meta :depth) 0)
                    (or (getf meta :role) "body")
                    (or (getf meta :calls) 0)
                    (getf meta :poly))))
        (dolist (ln (third stz))
          (let ((ops (cddr ln)))
            (format out "  ~{~A~^ | ~}~%" (mapcar #'format-pir-op ops))))
        (terpri out)))))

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
               (when (member kind '(:store-idx :store-off :vstore-off :store-global :memcpy :memzero) :test #'eq)
                 (when (reg-operand-p dst)
                   (incf (gethash dst counts 0))))))
            ((eq (car op) 'sched-term)
             (dolist (r (collect-regs-in-list (cdddr op)))
               (incf (gethash r counts 0))))))))))

(defun asm-label (fn-name block-label)
  (format nil ".L_~A_~A" fn-name block-label))

(defun asm-sym (name me)
  "Resolve external assembler symbol name (honoring declaration-level __asm__(\"sym\") redirects)."
  (or (and me (mod-env-asm-aliases me) (gethash name (mod-env-asm-aliases me))) name))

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
       (format out "    .quad ~A~%" (asm-sym (second init) me)))
      ;; Symbol + constant byte offset
      ((and (consp init) (eq (car init) :sym-off))
       (format out "    .quad ~A+~D~%" (asm-sym (second init) me) (third init)))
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
                     ;; Rule 3: 'movq %rax, -K(%rbp); movq -K(%rbp), %rax' -> keep only first
                     ((and op1
                           (string= (first op1) "movq")
                           (string= (second op1) "%rax")
                           (search "(%rbp)" (third op1))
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

(defun emit-x86-64-module (sched-ast me &optional stanza-meta)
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
                        (gsym     (asm-sym gname me))
                        (gty      (second g))
                        (ginit    (third g))
                        (static-p (fifth g))
                        (galign   (max (or (seventh g) 1) 8)))
                   (unless static-p
                     (format dout ".globl ~A~%" gsym))
                   (format dout ".type ~A, @object~%.balign ~D~%~A:~%" gsym galign gsym)
                   (emit-global-data-item dout gty ginit me)
                   (format dout ".size ~A, .-~A~%" gsym gsym)))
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
                 (gsym     (asm-sym gname me))
                 (gsz      (max 1 (fourth g)))
                 (static-p (fifth g))
                 (galign   (max (or (seventh g) 1) 16)))
            (unless static-p
              (format out ".globl ~A~%" gsym))
            (format out ".type ~A, @object~%.balign ~D~%~A:~%    .zero ~D~%.size ~A, ~D~%"
                    gsym galign gsym gsz gsym gsz)))
        (terpri out))
      ;; 3. .text functions
      (format out ".text~%~%")
      (dolist (sfn (second sched-ast))
        (let* ((fn-name  (second sfn))
               (params   (third sfn))
               (regions  (fifth sfn))
               (stanzas  (sixth sfn))
               (static-p (seventh sfn))
               (slots      (make-hash-table :test #'equal))
               (reg-offs   (make-hash-table :test #'equal))
               (reg-aligns (make-hash-table :test #'equal))
               (next-off 0))
          ;; Assign inline stack regions for local structs, arrays & aligned/volatile scalars
          (dolist (reg-spec regions)
            (let* ((rname  (car reg-spec))
                   (rspec  (cdr reg-spec))
                   (raw-sz (if (consp rspec) (car rspec) rspec))
                   (ralign (if (consp rspec) (cdr rspec) 16))
                   (rsz    (align-up raw-sz 8)))
              (if (> ralign 16)
                  (progn
                    (setf next-off (align-up (+ next-off rsz ralign) 16))
                    (setf (gethash rname reg-offs) (- next-off)
                          (gethash rname reg-aligns) ralign))
                  (progn
                    (setf next-off (align-up (+ next-off rsz) 16))
                    (setf (gethash rname reg-offs) (- next-off))))))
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
              (let ((vec-vregs        (make-hash-table :test #'equal))
                    (addr-taken-vregs (make-hash-table :test #'equal))
                    (used-vregs       (make-hash-table :test #'equal))
                    (used-order       '()))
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
                              (progn
                                (add-used (third op))
                                (let ((src (fourth op)))
                                  (when (reg-operand-p src)
                                    (setf (gethash src addr-taken-vregs) t)
                                    (unless (gethash src reg-offs)
                                      (add-used src)))))
                              (mark-used-rec op)))
                        (when (and (eq (car op) 'sched-op)
                                   (member (second op) '(:vbroadcast-f64 :vload-idx-f64 :vstore-idx-f64
                                                         :vadd-f64 :vsub-f64 :vmul-f64) :test #'eq))
                          (when (reg-operand-p (third op))
                            (setf (gethash (third op) vec-vregs) t)))))))
                ;; Graph-colored stack-slot sharing for non-interfering spilled scalar vregs
                ;; (address-taken scalars MUST keep a dedicated unshared slot while pointers exist)
                (let ((param-set (make-hash-table :test #'equal))
                      (spill-pool '()))
                  (dolist (p params) (setf (gethash (var-to-reg p) param-set) t))
                  (dolist (loc (nreverse used-order))
                    (unless (or (gethash loc reg-alloc) (gethash loc xmm-alloc))
                      (cond
                        ((or (gethash loc vec-vregs)
                             (gethash loc reg-offs)
                             (gethash loc addr-taken-vregs)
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
                                                    (member (second op) '(:alloca :stacksave :stackrestore) :test #'eq)))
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
              (let ((fn-sym (asm-sym fn-name me)))
                (unless static-p
                  (format out ".globl ~A~%" fn-sym))
                (format out ".type ~A, @function~%" fn-sym)
                (format out ".p2align 6~%")
                (format out "~A:~%" fn-sym))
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
              ;; Stanzas (with :soft meter pad elision, poetic hierarchy .p2align 6, & cmp+br macro-fusion)
              (let ((reg-reads (count-fn-reg-reads stanzas))
                    (soft-p    (eq *meter-mode* :soft))
                    (prev-depth 0)
                    (stz-idx 0))
                (dolist (stz stanzas)
                  (let* ((sname (second stz))
                         (lines (third stz))
                         (line-labels (fourth stz))
                         (stz-meta (and stanza-meta (gethash sname stanza-meta)))
                         (cur-depth (if stz-meta (or (getf stz-meta :depth) 0) 0))
                         (align-stanza-p (and (> stz-idx 0) (> cur-depth prev-depth)))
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
                    (when align-stanza-p
                      (format out ".p2align 6~%"))
                    (unless line-labels
                      (format out ".L_~A:~%" sname))
                    (setf prev-depth cur-depth)
                    (incf stz-idx)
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
                                                   (gethash (first args) slots)))
                                      (ralign  (gethash (first args) reg-aligns)))
                                  (if (and ralign (> ralign 16))
                                      (progn
                                        (format out "    leaq ~D(%rbp), %rax~%    addq $~D, %rax~%    andq $-~D, %rax~%"
                                                reg-off (1- ralign) ralign)
                                        (format out "    movq %rax, ~A~%" (slot-ref dst)))
                                      (if (gethash dst reg-alloc)
                                          (format out "    leaq ~D(%rbp), ~A~%" reg-off (slot-ref dst))
                                          (progn
                                            (format out "    leaq ~D(%rbp), %rax~%" reg-off)
                                            (format out "    movq %rax, ~A~%" (slot-ref dst)))))))
                               (:lea-global
                                (let ((dreg (if (gethash dst reg-alloc) (slot-ref dst) "%rax"))
                                      (gsym (asm-sym (first args) me)))
                                  (if (pic-got-sym-p (first args))
                                      (format out "    movq ~A@GOTPCREL(%rip), ~A~%" gsym dreg)
                                      (format out "    leaq ~A(%rip), ~A~%" gsym dreg))
                                  (unless (gethash dst reg-alloc)
                                    (format out "    movq %rax, ~A~%" (slot-ref dst)))))
                               (:lea-fn
                                (let ((dreg (if (gethash dst reg-alloc) (slot-ref dst) "%rax"))
                                      (fsym (asm-sym (first args) me)))
                                  (if (pic-got-fn-p (first args))
                                      (format out "    movq ~A@GOTPCREL(%rip), ~A~%" fsym dreg)
                                      (format out "    leaq ~A(%rip), ~A~%" fsym dreg))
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
                               ((:load-off :vload-off)
                                (let ((base (first args)) (off (second args))
                                      (w (third args)) (sgn (fourth args)))
                                  (if (gethash base reg-alloc)
                                      (emit-mem-load (format nil "~D(~A)" off (slot-ref base)) w sgn dst)
                                      (progn
                                        (format out "    movq ~A, %rax~%" (slot-ref base))
                                        (emit-mem-load (format nil "~D(%rax)" off) w sgn dst)))))
                               ((:store-off :vstore-off)
                                (let ((base (first args)) (off (second args)) (w (third args)))
                                  (if (gethash base reg-alloc)
                                      (emit-mem-store dst (format nil "~D(~A)" off (slot-ref base)) w)
                                      (progn
                                        (format out "    movq ~A, %rax~%" (slot-ref base))
                                        (emit-mem-store dst (format nil "~D(%rax)" off) w)))))
                               (:load-global
                                (let ((gname (first args))
                                      (gsym  (asm-sym (first args) me))
                                      (w (second args)) (sgn (third args)))
                                  (if (pic-got-sym-p gname)
                                      (progn
                                        (format out "    movq ~A@GOTPCREL(%rip), %r10~%" gsym)
                                        (emit-mem-load "0(%r10)" w sgn dst))
                                      (emit-mem-load (format nil "~A(%rip)" gsym) w sgn dst))))
                               (:store-global
                                (let ((gname (first args))
                                      (gsym  (asm-sym (first args) me))
                                      (w (second args)))
                                  (if (pic-got-sym-p gname)
                                      (progn
                                        (format out "    movq ~A@GOTPCREL(%rip), %r10~%" gsym)
                                        (emit-mem-store dst "0(%r10)" w))
                                      (emit-mem-store dst (format nil "~A(%rip)" gsym) w))))
                               (:load-f80
                                (let ((src-ptr (first args)))
                                  (format out "    movq ~A, %rax~%    fldt 0(%rax)~%    fstpl -8(%rsp)~%    movq -8(%rsp), %rax~%    movq %rax, ~A~%"
                                          (slot-ref src-ptr) (slot-ref dst))))
                               (:store-f80
                                (let ((f64-val (first args)))
                                  (format out "    movq ~A, %rdx~%    movq %rdx, -8(%rsp)~%    fldl -8(%rsp)~%    movq ~A, %rax~%    fstpt 0(%rax)~%"
                                          (slot-ref f64-val) (slot-ref dst))))
                               (:mov-f80
                                (let ((sig80    (first args))
                                      (sign-exp (second args)))
                                  (format out "    movq ~A, %rax~%    movabsq $0x~16,'0X, %rdx~%    movq %rdx, 0(%rax)~%    movw $0x~4,'0X, 8(%rax)~%"
                                          (slot-ref dst) sig80 sign-exp)))
                               (:f80-binop
                                (let ((bop     (first args))
                                      (lhs-ptr (second args))
                                      (rhs-ptr (third args)))
                                  (format out "    movq ~A, %rax~%    fldt 0(%rax)~%    movq ~A, %rax~%    fldt 0(%rax)~%    ~A~%    movq ~A, %rax~%    fstpt 0(%rax)~%"
                                          (slot-ref lhs-ptr) (slot-ref rhs-ptr)
                                          (ecase bop
                                            (:add "faddp %st, %st(1)")
                                            (:sub "fsubrp %st, %st(1)")
                                            (:mul "fmulp %st, %st(1)")
                                            (:div "fdivrp %st, %st(1)"))
                                          (slot-ref dst))))
                               (:f80-neg
                                (let ((src-ptr (first args)))
                                  (format out "    movq ~A, %rax~%    fldt 0(%rax)~%    fchs~%    movq ~A, %rax~%    fstpt 0(%rax)~%"
                                          (slot-ref src-ptr) (slot-ref dst))))
                               (:f80-cmp
                                (let ((pred    (first args))
                                      (lhs-ptr (second args))
                                      (rhs-ptr (third args)))
                                  (format out "    movq ~A, %rax~%    fldt 0(%rax)~%    movq ~A, %rax~%    fldt 0(%rax)~%    fucomip %st(1), %st~%    fstp %st(0)~%"
                                          (slot-ref rhs-ptr) (slot-ref lhs-ptr))
                                  (ecase pred
                                    (:eq (format out "    sete %al~%    setnp %dl~%    andb %dl, %al~%    movzbl %al, %eax~%"))
                                    (:ne (format out "    setne %al~%    setp %dl~%    orb %dl, %al~%    movzbl %al, %eax~%"))
                                    (:gt (format out "    seta %al~%    movzbl %al, %eax~%"))
                                    (:ge (format out "    setae %al~%    movzbl %al, %eax~%"))
                                    (:lt (format out "    setb %al~%    setnp %dl~%    andb %dl, %al~%    movzbl %al, %eax~%"))
                                    (:le (format out "    setbe %al~%    setnp %dl~%    andb %dl, %al~%    movzbl %al, %eax~%")))
                                  (format out "    movq %rax, ~A~%" (slot-ref dst))))
                               (:f80-cvt-from
                                (let ((src-val (first args))
                                      (ckind   (second args)))
                                  (ecase ckind
                                    (:f64
                                     (emit-load-64 src-val "%rdx")
                                     (format out "    movq %rdx, -8(%rsp)~%    fldl -8(%rsp)~%"))
                                    (:f32
                                     (emit-load-32 src-val "%edx")
                                     (format out "    movl %edx, -8(%rsp)~%    flds -8(%rsp)~%"))
                                    (:i32
                                     (emit-load-32 src-val "%edx")
                                     (format out "    movl %edx, -8(%rsp)~%    fildl -8(%rsp)~%"))
                                    (:u32
                                     (emit-load-32 src-val "%edx")
                                     (format out "    movq %rdx, -8(%rsp)~%    fildq -8(%rsp)~%"))
                                    (:i64
                                     (emit-load-64 src-val "%rdx")
                                     (format out "    movq %rdx, -8(%rsp)~%    fildq -8(%rsp)~%"))
                                    (:u64
                                     (emit-load-64 src-val "%rdx")
                                     (format out "    movq %rdx, -8(%rsp)~%    fildq -8(%rsp)~%    testq %rdx, %rdx~%    jns 1f~%    movl $0x5f800000, -8(%rsp)~%    fadds -8(%rsp)~%1:~%")))
                                  (format out "    movq ~A, %rax~%    fstpt 0(%rax)~%" (slot-ref dst))))
                               (:f80-cvt-to
                                (let ((src-ptr (first args))
                                      (ckind   (second args)))
                                  (format out "    movq ~A, %rax~%    fldt 0(%rax)~%" (slot-ref src-ptr))
                                  (ecase ckind
                                    (:f64
                                     (format out "    fstpl -8(%rsp)~%    movq -8(%rsp), %rax~%    movq %rax, ~A~%"
                                             (slot-ref dst)))
                                    (:f32
                                     (format out "    fstps -8(%rsp)~%    movl -8(%rsp), %eax~%    movq %rax, ~A~%"
                                             (slot-ref dst)))
                                    (:bool
                                     (format out "    fldz~%    fxch %st(1)~%    fucomip %st(1), %st~%    fstp %st(0)~%    setne %al~%    setp %dl~%    orb %dl, %al~%    movzbl %al, %eax~%    movq %rax, ~A~%"
                                             (slot-ref dst)))
                                    (:i32
                                     (format out "    fnstcw -10(%rsp)~%    movzwl -10(%rsp), %eax~%    orb $12, %ah~%    movw %ax, -12(%rsp)~%    fldcw -12(%rsp)~%    fistpl -16(%rsp)~%    fldcw -10(%rsp)~%    movslq -16(%rsp), %rax~%    movq %rax, ~A~%"
                                             (slot-ref dst)))
                                    (:u32
                                     (format out "    fnstcw -10(%rsp)~%    movzwl -10(%rsp), %eax~%    orb $12, %ah~%    movw %ax, -12(%rsp)~%    fldcw -12(%rsp)~%    fistpq -24(%rsp)~%    fldcw -10(%rsp)~%    movl -24(%rsp), %eax~%    movq %rax, ~A~%"
                                             (slot-ref dst)))
                                    (:i64
                                     (format out "    fnstcw -10(%rsp)~%    movzwl -10(%rsp), %eax~%    orb $12, %ah~%    movw %ax, -12(%rsp)~%    fldcw -12(%rsp)~%    fistpq -24(%rsp)~%    fldcw -10(%rsp)~%    movq -24(%rsp), %rax~%    movq %rax, ~A~%"
                                             (slot-ref dst)))
                                    (:u64
                                     (format out "    movl $0x5f000000, -8(%rsp)~%    flds -8(%rsp)~%    fucomip %st(1), %st~%    jbe 1f~%    fnstcw -10(%rsp)~%    movzwl -10(%rsp), %eax~%    orb $12, %ah~%    movw %ax, -12(%rsp)~%    fldcw -12(%rsp)~%    fistpq -24(%rsp)~%    fldcw -10(%rsp)~%    movq -24(%rsp), %rax~%    jmp 2f~%1:~%    fsubs -8(%rsp)~%    fnstcw -10(%rsp)~%    movzwl -10(%rsp), %eax~%    orb $12, %ah~%    movw %ax, -12(%rsp)~%    fldcw -12(%rsp)~%    fistpq -24(%rsp)~%    fldcw -10(%rsp)~%    movq -24(%rsp), %rax~%    movabsq $0x8000000000000000, %rdx~%    xorq %rdx, %rax~%2:~%    movq %rax, ~A~%"
                                             (slot-ref dst))))))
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
                                     (format out "    call ~A~A~%" (asm-sym callee me)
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
                                    ((and (consp ret-cls) (eq (car ret-cls) :f80-ret))
                                     (let ((rptr (second ret-cls)))
                                       (format out "    movq ~A, %rax~%    fstpt 0(%rax)~%    movq %rax, ~A~%"
                                               (slot-ref rptr) (slot-ref dst))))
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
                               (:stacksave
                                (format out "    movq %rsp, ~A~%" (slot-ref dst)))
                               (:stackrestore
                                (emit-load-64 dst "%rsp"))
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
                                    ((and (consp ret-cls) (eq (car ret-cls) :f80-ret))
                                     (let ((rptr (second ret-cls)))
                                       (format out "    movq ~A, %rax~%    fstpt 0(%rax)~%    movq %rax, ~A~%"
                                               (slot-ref rptr) (slot-ref dst))))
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
                                  ((type-f80-p fn-ret-ty)
                                   (format out "    movq ~A, %rax~%    fldt 0(%rax)~%" (slot-ref (first targs)))
                                   (emit-epilogue))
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
              (let ((fn-sym (asm-sym fn-name me)))
                (format out ".size ~A, .-~A~%~%" fn-sym fn-sym))))))))))
      (format out ".section .note.GNU-stack,\"\",@progbits~%")))))

