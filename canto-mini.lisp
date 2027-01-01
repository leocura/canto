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


(defparameter *last-sched-stats* nil)
(defparameter *last-mod-env* nil)
(defparameter *last-stanza-meta* nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((base (or *load-truename* *default-pathname-defaults*)))
    (dolist (module '("mini-ast.lisp"
                      "mini-cfg-lower.lisp"
                      "mini-cfg-opt.lisp"
                      "mini-regalloc.lisp"
                      "mini-codegen-x86-64.lisp"
                      "mini-driver.lisp"))
      (load (merge-pathnames module base)))))

(unless *canto-mini-as-library*
  (main))
