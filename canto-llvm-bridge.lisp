;;;; canto-llvm-bridge.lisp — LLVM IR (.ll) -> Legalized P-IR -> Stage 1 Verify -> Stage 5 MIDI
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).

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
    (unless (find-package '#:canto.stage5) (load-without-main "canto-stage5.lisp"))))

(defpackage #:canto.llvm
  (:use #:cl)
  (:export #:llvm-to-pir #:compile-llvm-to-midi))

(in-package #:canto.llvm)

;;; Verified ABAB rhyme quartets from Stage 1's CMU dictionary
(defparameter *rhyme-quartets*
  '(("rate" "gate" "cap"  "trap")
    ("line" "sign" "bit"  "hit")
    ("node" "code" "lock" "block")
    ("byte" "site" "end"  "send")
    ("sum"  "num"  "run"  "done")
    ("flow" "low"  "slot" "hot")
    ("loop" "dupe" "jump" "bump")))

(defun sanitize-name (str)
  (let ((out (with-output-to-string (s)
               (loop for ch across str
                     do (write-char (if (or (alphanumericp ch) (char= ch #\_)) ch #\_) s)))))
    (if (zerop (length out)) "anon" out)))

(defparameter *llvm-prefix-mods*
  '("tail" "musttail" "notail" "fast" "nnan" "ninf" "nsz" "arcp"
    "contract" "afn" "reassoc" "nsw" "nuw" "exact" "inbounds" "volatile" "atomic"))

(defun map-llvm-op (tok)
  "Map an LLVM IR opcode to a CANTO P-IR opcode (preserving stress class: da=0, DUM=1)."
  (let ((op (string-downcase tok)))
    (cond
      ((member op '("add" "sub" "xor" "and" "shl") :test #'string=) op)
      ((member op '("or" "lshr" "ashr" "zext" "sext" "trunc" "bitcast" "phi" "select"
                    "getelementptr" "alloca" "sitofp" "fptosi" "uitofp" "fptoui"
                    "fpext" "fptrunc" "ptrtoint" "inttoptr" "addrspacecast" "freeze"
                    "extractelement" "insertelement" "shufflevector"
                    "extractvalue" "insertvalue" "va_arg")
               :test #'string=) "add")
      ((string= op "fneg") "sub")
      ((member op '("icmp" "fcmp") :test #'string=) "cmp")
      ((member op '("load" "store" "mul" "fadd" "br" "call") :test #'string=) op)
      ((member op '("sdiv" "udiv" "fdiv" "srem" "urem" "frem") :test #'string=) "div")
      ((member op '("fmul" "fsub") :test #'string=) "fadd")
      ((member op '("ret" "switch" "indirectbr" "unreachable" "resume"
                    "catchswitch" "catchret" "cleanupret")
               :test #'string=) "br")
      ((member op '("invoke" "callbr" "landingpad" "catchpad" "cleanuppad")
               :test #'string=) "call")
      ((member op '("atomicrmw" "cmpxchg" "fence") :test #'string=) "store")
      (t nil))))

(defun fnv1a-alpha-tag (str)
  "Compute a purely alphabetic non-numeric P-IR register tag from STR's FNV-1a digest.
Preserves LLVM operand/constant/predicate changes in P-IR without violating Stage 1's E0402."
  (let ((h 2166136261))
    (loop for ch across str
          do (setf h (logand #xFFFFFFFF (* (logxor h (char-code ch)) 16777619))))
    (with-output-to-string (out)
      (write-char #\v out)
      (dotimes (i 4)
        (declare (ignore i))
        (write-char (code-char (+ (char-code #\a) (mod h 26))) out)
        (setf h (truncate h 26))))))

(defun extract-llvm-op-entry (line)
  "Extract (canto-opcode . operand-tag) strictly from the primary LLVM instruction opcode."
  (let ((trimmed (canto.stage1::strip-comment line)))
    (when (> (length trimmed) 0)
      (let* ((eq-pos (and (char= (char trimmed 0) #\%) (position #\= trimmed)))
             (rhs (if eq-pos (canto.stage1::trim-ws (subseq trimmed (1+ eq-pos))) trimmed))
             (toks (canto.stage1::tokenize-op rhs))
             (primary (find-if-not (lambda (tok)
                                     (member (string-downcase tok) *llvm-prefix-mods* :test #'string=))
                                   toks))
             (mapped (and primary (map-llvm-op primary))))
        (when mapped
          (cons mapped (fnv1a-alpha-tag rhs)))))))

(defun parse-llvm-functions (ll-text)
  "Parse LLVM IR text into an alist of (fn-name . list-of-(opcode . operand-tag))."
  (let ((funcs '())
        (cur-name nil)
        (cur-ops '()))
    (dolist (raw (canto.stage1::split-char ll-text #\Newline))
      (let ((line (canto.stage1::trim-ws raw)))
        (cond
          ((and (>= (length line) 7) (string= line "define " :end1 7))
           (let* ((at (position #\@ line))
                  (lp (and at (position #\( line :start at))))
             (setf cur-name (if (and at lp)
                                (sanitize-name (subseq line (1+ at) lp))
                                "fn")
                   cur-ops '())))
          ((and cur-name (string= line "}"))
           (when cur-ops
             (push (cons cur-name (nreverse cur-ops)) funcs))
           (setf cur-name nil cur-ops '()))
          (cur-name
           (unless (or (zerop (length line))
                       (char= (char line 0) #\;)
                       (char= (char line (1- (length line))) #\:))
             (let ((entry (extract-llvm-op-entry line)))
               (when entry (push entry cur-ops))))))))
    (nreverse funcs)))

(defun op-entry-mnem (entry)
  (if (consp entry) (car entry) entry))

(defun op-entry-tag (entry)
  (if (consp entry) (cdr entry) "r"))

(defun format-pir-op (entry terminal-word)
  "Format a single P-IR op, embedding its operand fingerprint tag and rhyming TERMINAL-WORD."
  (let ((mnem (op-entry-mnem entry))
        (tag  (op-entry-tag entry))
        (tail (or terminal-word "z")))
    (cond
      ((member mnem '("load" "store") :test #'string=)
       (format nil "~A %~A, [%~A]" mnem tag tail))
      ((string= mnem "br")
       (format nil "br %~A, label %~A" tag tail))
      ((string= mnem "call")
       (format nil "call %~A, %~A" tag tail))
      (t
       (format nil "~A %~A, %z, %~A" mnem tag tail)))))

(defparameter *meter-table*
  '((:iambic    . (0 1 0 1))
    (:trochaic  . (1 0 1 0))
    (:choriamb  . (1 0 0 1))
    (:anapestic . (0 0 1 0 0 1))
    (:dactylic  . (1 0 0 1 0 0))))

(defun simulate-meter (pattern queue)
  "Simulate filling PATTERN from QUEUE.
Uses side-effect-free ALU/mul NOPs (xor for da=0, mul for DUM=1 — never speculative loads).
Returns (values filled-ops remaining-queue real-consumed nops-inserted)."
  (let ((q queue) (out '()) (real 0) (nops 0))
    (dolist (need pattern)
      (let* ((next-entry (car q))
             (next-stress (and next-entry (canto.stage1::opcode-stress (op-entry-mnem next-entry)))))
        (cond
          ((eql next-stress need) (push (pop q) out) (incf real))
          (t (push (cons (if (= need 0) "xor" "mul") "nop") out) (incf nops)))))
    (values (nreverse out) q real nops)))

(defun choose-optimal-meter (queue)
  "Pick the meter from *METER-TABLE* that minimizes NOPs per real instruction consumed.
When QUEUE is empty (tail padding of a final quatrain), fall back to the shortest valid meter."
  (when (null queue)
    (let ((default-entry (first *meter-table*)))
      (multiple-value-bind (ops rem real nops) (simulate-meter (cdr default-entry) nil)
        (declare (ignore real))
        (return-from choose-optimal-meter
          (values (car default-entry) ops rem nops)))))
  (let ((best-name nil) (best-ops nil) (best-rem nil)
        (best-nops most-positive-fixnum)
        (best-score most-positive-single-float))
    (dolist (entry *meter-table*)
      (multiple-value-bind (ops rem real nops) (simulate-meter (cdr entry) queue)
        (let ((score (if (zerop real)
                         (float (+ 1000 nops))
                         (/ (float nops) (float real)))))
          (when (or (null best-name)
                    (< score best-score)
                    (and (= score best-score) (< nops best-nops)))
            (setf best-name (car entry) best-ops ops best-rem rem
                  best-nops nops best-score score)))))
    (values best-name best-ops best-rem best-nops)))

(defun line-byte-width (line-ops &key (isa :fixed32))
  (loop for op in line-ops sum (canto.stage1:op-byte-width (op-entry-mnem op) :isa isa)))

(defun choose-optimal-meter-budgeted (queue max-bytes &key (isa :fixed32))
  "Pick the optimal meter from *METER-TABLE* whose encoded size fits within MAX-BYTES."
  (let ((allowed (remove-if (lambda (entry)
                              (> (loop for s in (cdr entry)
                                       sum (ecase isa
                                             (:fixed32 4)
                                             (:vr4300  4)
                                             (:sh4     2)
                                             (:rvc     (if (= s 0) 2 4))))
                                 max-bytes))
                            *meter-table*)))
    (let ((*meter-table* (or allowed (list (first *meter-table*)))))
      (choose-optimal-meter queue))))

(defun legalize-function-lossless (fn-name ops start-stanza-idx &key (isa :fixed32))
  "Encode 100% of OPS into cache-line-bounded stanzas (4-line ABAB quatrains or 2-line AA couplets)
so total stanza bytes never exceed the ISA L1i cache-line budget."
  (let ((q ops) (s-idx start-stanza-idx) (total-real (length ops)) (total-nops 0)
        (budget (canto.stage1:isa-cache-line-bytes isa))
        (min-line-bytes (ecase isa (:fixed32 16) (:vr4300 16) (:sh4 8) (:rvc 12))))
    (values
     (with-output-to-string (out)
       (loop while q
             for chunk-no from 0
             for quartet = (nth (mod s-idx (length *rhyme-quartets*)) *rhyme-quartets*)
             do (destructuring-bind (a1 a2 b1 b2) quartet
                  ;; First emit 2 lines (minimum valid AA couplet)
                  (let ((raw-lines '()) (meters '()) (used-bytes 0))
                    (dotimes (i 2)
                      (declare (ignore i))
                      (multiple-value-bind (m-name line-ops rem nops)
                          (choose-optimal-meter-budgeted q (max min-line-bytes (- budget used-bytes)) :isa isa)
                        (setf q rem)
                        (incf total-nops nops)
                        (incf used-bytes (line-byte-width line-ops :isa isa))
                        (push m-name meters)
                        (push line-ops raw-lines)))
                    ;; Expand to a 4-line ABAB quatrain iff 2 more lines fit inside the L1i byte budget
                    (let ((is-quatrain (and (>= (- budget used-bytes) (* 2 min-line-bytes)))))
                      (when is-quatrain
                        (dotimes (i 2)
                          (let* ((lines-left (- 2 i))
                                 (rem-budget (- budget used-bytes (* (1- lines-left) min-line-bytes))))
                            (multiple-value-bind (m-name line-ops rem nops)
                                (choose-optimal-meter-budgeted q (max min-line-bytes rem-budget) :isa isa)
                              (setf q rem)
                              (incf total-nops nops)
                              (incf used-bytes (line-byte-width line-ops :isa isa))
                              (push m-name meters)
                              (push line-ops raw-lines)))))
                      (let* ((ordered-lines (nreverse raw-lines))
                             (terminals (if is-quatrain (list a1 b1 a2 b2) (list a1 a2)))
                             (scheme (if is-quatrain "ABAB" "AA")))
                        (format out "; Stanza: ~A_s~D (Meters: ~{~A~^, ~} | ~A | ~DB/~DB ~A)~%"
                                fn-name chunk-no (nreverse meters) scheme used-bytes budget isa)
                        (loop for line-ops in ordered-lines
                              for term in terminals
                              for n = (length line-ops)
                              do (format out "~{~A~^ | ~}~%"
                                         (loop for op in line-ops for i from 0
                                               collect (format-pir-op op (when (= i (1- n)) term)))))
                        (format out "~%")
                        (incf s-idx)))))))
     s-idx total-real total-nops)))

(defun llvm-to-pir (ll-text &key (isa :fixed32))
  "Losslessly lower every function in LL-TEXT into metrically optimized P-IR."
  (let ((funcs (parse-llvm-functions ll-text)) (s-idx 0) (all-real 0) (all-nops 0))
    (let ((pir (with-output-to-string (out)
                 (dolist (fn funcs)
                   (multiple-value-bind (text next-idx real nops)
                       (legalize-function-lossless (car fn) (cdr fn) s-idx :isa isa)
                     (write-string text out)
                     (setf s-idx next-idx)
                     (incf all-real real)
                     (incf all-nops nops))))))
      (format t "[canto-opt] Lossless Prosodic Legalizer: ~D real ops, ~D NOPs (~,1F% code density, ~D quatrains)~%"
              all-real all-nops
              (if (zerop (+ all-real all-nops)) 100.0
                  (* 100.0 (/ (float all-real) (+ all-real all-nops))))
              s-idx)
      pir)))

(defun compile-llvm-to-midi (ll-path midi-path &key pir-path pir-only (bpm 112) (isa :fixed32))
  (let* ((ll-text (canto.stage1::read-file-string ll-path))
         (pir-text (llvm-to-pir ll-text :isa isa)))
    (when (zerop (length (canto.stage1::trim-ws pir-text)))
      (format t "[canto-cc] ~A: no functions to harmonize (skipping MIDI).~%" ll-path)
      (return-from compile-llvm-to-midi t))
    (when pir-path
      (with-open-file (out pir-path :direction :output :if-exists :supersede)
        (write-string pir-text out)))
    (when pir-only
      (multiple-value-bind (ok diags) (canto.stage1:verify-pir pir-text :isa isa)
        (unless ok
          (dolist (d diags)
            (format *error-output* "~A~%" (canto.stage1::format-diagnostic d)))
          (format *error-output* "[canto-cc] FATAL: Prosodic verification failed for ~A~%" ll-path)
          #+sbcl (sb-ext:exit :code 1)
          #+clisp (ext:exit 1)
          #+ecl (ext:quit 1)
          (return-from compile-llvm-to-midi nil)))
      (return-from compile-llvm-to-midi t))
    (multiple-value-bind (res diags)
        (canto.stage5:compile-pir-to-midi pir-text midi-path :bpm bpm :isa isa)
      (declare (ignore diags))
      (unless res
        (format *error-output* "[canto-cc] FATAL: Prosodic verification failed for ~A~%" ll-path)
        #+sbcl (sb-ext:exit :code 1)
        #+clisp (ext:exit 1)
        #+ecl (ext:quit 1)
        (return-from compile-llvm-to-midi nil))
      t)))

(defun run-bridge-tests ()
  "Verify operand fingerprinting, strict primary opcode parsing, extended opcodes, and safe mul NOPs."
  (let* ((ll-a "define i32 @check_limit(i32 %x) {
entry:
  %slot = alloca i32, align 4
  %cmp = icmp sgt i32 %x, 429
  %f = sitofp i32 %x to float
  %old = atomicrmw add ptr %slot, i32 1 seq_cst
  %r = tail call i32 @load_cfg(i32 %old)
  ret i32 %r
}
")
         (ll-b "define i32 @check_limit(i32 %x) {
entry:
  %slot = alloca i32, align 4
  %cmp = icmp sgt i32 %x, 200
  %f = sitofp i32 %x to float
  %old = atomicrmw add ptr %slot, i32 1 seq_cst
  %r = tail call i32 @load_cfg(i32 %old)
  ret i32 %r
}
")
         (funcs-a (parse-llvm-functions ll-a))
         (ops-a (mapcar #'car (cdr (first funcs-a))))
         (pir-a (llvm-to-pir ll-a :isa :fixed32))
         (pir-b (llvm-to-pir ll-b :isa :fixed32)))
    ;; 1. Verify all 6 LLVM ops parsed accurately (alloca, icmp, sitofp, atomicrmw, tail call, ret)
    (assert (equal ops-a '("add" "cmp" "add" "store" "call" "br")) ()
            "Expected (add cmp add store call br), got ~A" ops-a)
    (format t "PASS: Strict primary LLVM opcode parser & extended opcodes (alloca/sitofp/atomicrmw/tail call)~%")
    ;; 2. Verify constant change (429 -> 200) alters P-IR operand tags
    (assert (not (string= pir-a pir-b)) ()
            "Expected constant change 429 -> 200 to produce distinct P-IR")
    (format t "PASS: LLVM constant change (429 -> 200) propagates into P-IR operand tags~%")
    ;; 3. Verify zero speculative 'load %nop' padding
    (assert (null (search "load %nop" pir-a)) ()
            "Expected no speculative load NOP padding, got: ~A" pir-a)
    (format t "PASS: Side-effect-free mul/xor NOP padding (zero speculative load NOPs)~%")
    ;; 4. Verify Stage 1 & Stage 5 accept emitted P-IR across both :fixed32 and :rvc
    (dolist (isa '(:fixed32 :rvc))
      (let ((pir (llvm-to-pir ll-a :isa isa)))
        (multiple-value-bind (ok diags) (canto.stage1:verify-pir pir :isa isa)
          (assert ok () "Stage 1 failed for ~A: ~A" isa diags))
        (multiple-value-bind (res _d _s)
            (canto.stage5:compile-pir-to-midi pir "/tmp/canto-bridge-test.mid" :isa isa)
          (declare (ignore _d _s))
          (assert res () "Stage 5 failed for ~A" isa))))
    (format t "PASS: LLVM bridge -> Stage 1 -> Stage 5 verified for :fixed32 and :rvc~%")))

(defun cli-args ()
  #+sbcl  (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl   (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun main ()
  (let ((args (cli-args))
        (in-ll nil)
        (out-mid "out.mid")
        (out-pir nil)
        (pir-only nil)
        (test-mode nil)
        (isa :fixed32)
        (bpm 112))
    (loop while args
          for a = (pop args)
          do (cond
               ((string= a "-o")         (setf out-mid (pop args)))
               ((string= a "--pir")      (setf out-pir (pop args)))
               ((string= a "--pir-only") (setf pir-only t))
               ((string= a "--test")     (setf test-mode t))
               ((string= a "--isa")      (setf isa (canto.stage1::parse-isa (pop args))))
               ((string= a "--bpm")      (setf bpm (parse-integer (pop args))))
               (t                        (setf in-ll a))))
    (when test-mode
      (run-bridge-tests)
      (return-from main t))
    (unless in-ll
      (format *error-output* "Usage: sbcl --script canto-llvm-bridge.lisp input.ll -o out.mid [--pir out.pir] [--pir-only] [--isa fixed32|rvc|sh4|vr4300] [--test]~%")
      #+sbcl (sb-ext:exit :code 1)
      #+clisp (ext:exit 1)
      #+ecl (ext:quit 1))
    (compile-llvm-to-midi in-ll out-mid :pir-path out-pir :pir-only pir-only :bpm bpm :isa isa)))

(main)