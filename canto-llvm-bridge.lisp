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

(defun map-llvm-op (tok)
  "Map an LLVM IR opcode to a CANTO P-IR opcode (preserving stress class: da=0, DUM=1)."
  (let ((op (string-downcase tok)))
    (cond
      ((member op '("add" "sub" "xor" "and" "shl") :test #'string=) op)
      ((member op '("or" "lshr" "ashr" "zext" "sext" "trunc" "bitcast" "phi" "select" "getelementptr") :test #'string=) "add")
      ((member op '("icmp" "fcmp") :test #'string=) "cmp")
      ((member op '("load" "store" "mul" "fadd" "br" "call") :test #'string=) op)
      ((member op '("sdiv" "udiv" "fdiv" "srem" "urem") :test #'string=) "div")
      ((member op '("fmul" "fsub") :test #'string=) "fadd")
      ((member op '("ret" "switch" "indirectbr" "unreachable") :test #'string=) "br")
      (t nil))))

(defun extract-llvm-opcode (line)
  "Extract the primary LLVM opcode from a trimmed IR instruction line."
  (let ((trimmed (canto.stage1::strip-comment line)))
    (when (> (length trimmed) 0)
      (let* ((eq-pos (and (char= (char trimmed 0) #\%) (position #\= trimmed)))
             (rhs (if eq-pos (canto.stage1::trim-ws (subseq trimmed (1+ eq-pos))) trimmed))
             (toks (canto.stage1::tokenize-op rhs)))
        (loop for tok in toks
              for mapped = (map-llvm-op tok)
              when mapped return mapped)))))

(defun parse-llvm-functions (ll-text)
  "Parse LLVM IR text into an alist of (fn-name . list-of-canto-opcodes)."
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
             (let ((op (extract-llvm-opcode line)))
               (when op (push op cur-ops))))))))
    (nreverse funcs)))

(defun format-pir-op (mnem terminal-word)
  "Format a single P-IR op, placing TERMINAL-WORD as the rhyming final operand if non-NIL."
  (let ((tail (or terminal-word "z")))
    (cond
      ((member mnem '("load" "store") :test #'string=)
       (format nil "~A %r, [%~A]" mnem tail))
      ((string= mnem "br")
       (format nil "br %go, label %~A" tail))
      ((string= mnem "call")
       (format nil "call %~A" tail))
      (t
       (format nil "~A %r, %z, %~A" mnem tail)))))

(defun legalize-ops-to-quatrain (ops stanza-name quartet)
  "Legalize a slice of opcodes into a 4-line Iambic Dimeter [0 1 0 1] ABAB quatrain."
  (destructuring-bind (a1 a2 b1 b2) quartet
    (let ((terminals (list a1 b1 a2 b2))
          (queue (copy-list ops))
          (lines '()))
      (dotimes (l-idx 4)
        (let ((line-ops '())
              (term (nth l-idx terminals)))
          (dolist (need '(0 1 0 1))
            (let* ((next-op (car queue))
                   (next-stress (and next-op (canto.stage1::opcode-stress next-op)))
                   (chosen (cond
                             ((eql next-stress need) (pop queue))
                             ((= need 0) "xor")   ; break spondee / pad unstressed da
                             (t          "load")))) ; pad stressed DUM
              (push chosen line-ops)))
          (setf line-ops (nreverse line-ops))
          (push (format nil "~A | ~A | ~A | ~A"
                        (format-pir-op (first line-ops) nil)
                        (format-pir-op (second line-ops) nil)
                        (format-pir-op (third line-ops) nil)
                        (format-pir-op (fourth line-ops) term))
                lines)))
      (with-output-to-string (out)
        (format out "; Stanza: ~A (Legalized LLVM -> Iambic Dimeter | ABAB)~%" stanza-name)
        (dolist (ln (nreverse lines))
          (format out "~A~%" ln))
        (format out "~%")))))

(defun llvm-to-pir (ll-text &key (max-stanzas 8))
  "Lower LLVM IR text into verified-ready P-IR stanzas (capped at MAX-STANZAS per TU for musicality)."
  (let ((funcs (parse-llvm-functions ll-text))
        (stanza-idx 0))
    (with-output-to-string (out)
      (dolist (fn funcs)
        (when (< stanza-idx max-stanzas)
          (let* ((name (car fn))
                 (ops (cdr fn))
                 (quartet (nth (mod stanza-idx (length *rhyme-quartets*)) *rhyme-quartets*)))
            (write-string (legalize-ops-to-quatrain ops name quartet) out)
            (incf stanza-idx)))))))

(defun compile-llvm-to-midi (ll-path midi-path &key pir-path (bpm 112))
  (let* ((ll-text (canto.stage1::read-file-string ll-path))
         (pir-text (llvm-to-pir ll-text)))
    (when (zerop (length (canto.stage1::trim-ws pir-text)))
      (format t "[canto-cc] ~A: no functions to harmonize (skipping MIDI).~%" ll-path)
      (return-from compile-llvm-to-midi t))
    (when pir-path
      (with-open-file (out pir-path :direction :output :if-exists :supersede)
        (write-string pir-text out)))
    (multiple-value-bind (res diags)
        (canto.stage5:compile-pir-to-midi pir-text midi-path :bpm bpm)
      (declare (ignore diags))
      (unless res
        (format *error-output* "[canto-cc] FATAL: Prosodic verification failed for ~A~%" ll-path)
        #+sbcl (sb-ext:exit :code 1)
        (return-from compile-llvm-to-midi nil))
      t)))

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
        (bpm 112))
    (loop while args
          for a = (pop args)
          do (cond
               ((string= a "-o")    (setf out-mid (pop args)))
               ((string= a "--pir") (setf out-pir (pop args)))
               ((string= a "--bpm") (setf bpm (parse-integer (pop args))))
               (t                   (setf in-ll a))))
    (unless in-ll
      (format *error-output* "Usage: sbcl --script canto-llvm-bridge.lisp input.ll -o out.mid [--pir out.pir]~%")
      #+sbcl (sb-ext:exit :code 1))
    (compile-llvm-to-midi in-ll out-mid :pir-path out-pir :bpm bpm)))

(main)