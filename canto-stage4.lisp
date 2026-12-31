;;;; canto-stage4.lisp — CANTO Stage 4: 6-Layer Nanopass Compiler Tower (SPEC-0001 Rev 3)
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).
;;;;
;;;; Usage:
;;;;   sbcl --script canto-stage4.lisp                              ; run 6-layer E2E + negative tests
;;;;   sbcl --script canto-stage4.lisp --trace                      ; print AST at every layer (L6 -> L1)
;;;;   sbcl --script canto-stage4.lisp --arch riscv64 --trace
;;;;   sbcl --script canto-stage4.lisp --arch aarch64 in.canto -o out.s

;;; Load Stages 1, 2, and 3 without triggering their CLI (main)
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
    (unless (find-package '#:canto.stage2) (load-without-main "canto-stage2.lisp"))
    (unless (find-package '#:canto.stage3) (load-without-main "canto-stage3.lisp"))))

(defpackage #:canto.stage4
  (:use #:cl)
  (:export #:define-canto-layer
           #:compile-tower
           #:compile-dsl-through-tower
           #:fold-tower-grammar
           #:dsl-to-layer6-ast
           #:run-stage4-tests))

(in-package #:canto.stage4)

;;; ---------------------------------------------------------------------------
;;; 1. Nanopass Tower Infrastructure (Grammar Deltas +/- & Lowering Registry)
;;; ---------------------------------------------------------------------------

(defstruct canto-layer
  name          ; symbol, e.g. 'ControlFlow
  level         ; integer 1..6
  parent        ; symbol or NIL (Layer 1 root)
  prosody       ; keyword (:free-verse :syllabic-count :blank-verse :quatrain :heroic-couplets :machine-code)
  added-forms   ; list of symbol names added (+)
  banned-forms  ; list of symbol names abolished (-)
  verify-fn     ; (lambda (ast ctx) -> list of error strings)
  lower-fn)     ; (lambda (ast ctx) -> next-layer-ast)

(defparameter *layers* (make-hash-table :test #'equal))

(defun find-layer (name)
  (or (gethash (string-upcase (string name)) *layers*)
      (error "Unknown CANTO layer: ~A" name)))

(defmacro define-canto-layer (name &body clauses)
  "Define a CANTO class-as-language layer with +/- grammar deltas, prosody verifier, and lower_to pass."
  (let* ((level   (second (assoc :layer clauses)))
         (parent  (second (assoc :extends clauses)))
         (prosody (second (assoc :prosody clauses)))
         (syntax  (cdr (assoc :syntax clauses)))
         (added   (loop for s in syntax when (eq (car s) '+) append (mapcar (lambda (x) (string-upcase (string x))) (cdr s))))
         (banned  (loop for s in syntax when (eq (car s) '-) append (mapcar (lambda (x) (string-upcase (string x))) (cdr s))))
         (ver-cl  (assoc :verify clauses))
         (low-cl  (assoc :lower-to clauses)))
    `(setf (gethash ,(string-upcase (string name)) *layers*)
           (make-canto-layer
            :name ',name
            :level ,level
            :parent ',parent
            :prosody ,prosody
            :added-forms ',added
            :banned-forms ',banned
            :verify-fn ,(if ver-cl
                            `(lambda ,(second ver-cl) ,@(cddr ver-cl))
                            `(lambda (ast ctx) (declare (ignore ast ctx)) nil))
            :lower-fn ,(if low-cl
                           `(lambda ,(third low-cl) ,@(cdddr low-cl))
                           `(lambda (ast ctx) (declare (ignore ctx)) ast))))))

(defun resolve-inheritance-chain (start-layer-name)
  "Walk :extends from START-LAYER-NAME down to Layer 1. Returns (L_N ... L_1)."
  (loop with cur = (find-layer start-layer-name)
        while cur
        collect cur
        do (setf cur (when (canto-layer-parent cur)
                       (find-layer (canto-layer-parent cur))))))

(defun fold-tower-grammar (chain)
  "Fold +/- syntax deltas from L1 up to L_N.
Returns (values active-set abolished-map leakage-errors)."
  (let ((active    (make-hash-table :test #'equal))
        (abolished (make-hash-table :test #'equal))
        (errors    '()))
    (dolist (layer (reverse chain))
      ;; Process abolitions (-)
      (dolist (form (canto-layer-banned-forms layer))
        (remhash form active)
        (setf (gethash form abolished) layer))
      ;; Process additions (+), blocking resurrection of abolished syntax (E0501)
      (dolist (form (canto-layer-added-forms layer))
        (let ((banner (gethash form abolished)))
          (if banner
              (push (format nil "[ERROR] E0501 (TowerLeakage): Syntax ~A was abolished by ~A (Layer ~D) and cannot be resurrected in ~A (Layer ~D)."
                            form (canto-layer-name banner) (canto-layer-level banner)
                            (canto-layer-name layer) (canto-layer-level layer))
                    errors)
              (setf (gethash form active) t)))))
    (values active abolished (nreverse errors))))

(defun walk-ast-tags (node fn)
  "Visit every S-expression head tag symbol in NODE."
  (when (consp node)
    (cond
      ((and (symbolp (car node)) (not (keywordp (car node))))
       (funcall fn (car node))
       (dolist (child (cdr node))
         (walk-ast-tags child fn)))
      (t
       (walk-ast-tags (car node) fn)
       (walk-ast-tags (cdr node) fn)))))

(defun validate-ast-grammar (ast layer active abolished)
  "Verify every AST form at LAYER belongs to LAYER's own active syntax and is not abolished (E0501: TowerLeakage).
Prevents both abolished syntax resurrection and lower-layer IR leakage (e.g. pir-op in Layer 6)."
  (let ((errors '())
        (own-forms (canto-layer-added-forms layer)))
    (walk-ast-tags
     ast
     (lambda (tag)
       (let* ((key (string-upcase (string tag)))
              (banner (gethash key abolished)))
         (cond
           (banner
            (push (format nil "[ERROR] E0501 (TowerLeakage): Syntax ~A was abolished by ~A (Layer ~D) and cannot be used in ~A (Layer ~D)."
                          tag (canto-layer-name banner) (canto-layer-level banner)
                          (canto-layer-name layer) (canto-layer-level layer))
                  errors))
           ((not (gethash key active))
            (push (format nil "[ERROR] E0501 (TowerLeakage): Form ~A is not in the folded grammar of ~A (Layer ~D)."
                          tag (canto-layer-name layer) (canto-layer-level layer))
                  errors))
           ((not (member key own-forms :test #'string=))
            (push (format nil "[ERROR] E0501 (TowerLeakage): Lower-layer form ~A leaked into ~A (Layer ~D); only ~A forms are legal here."
                          tag (canto-layer-name layer) (canto-layer-level layer)
                          (canto-layer-name layer))
                  errors))))))
    (nreverse errors)))

;;; ---------------------------------------------------------------------------
;;; 2. The 6-Layer Dual-Axis Compiler Tower (L1 -> L6)
;;; ---------------------------------------------------------------------------

;;; Layer 1: TargetLowering (Machine Code — Direct ASM, No Reordering)
(define-canto-layer TargetLowering
  (:layer 1)
  (:extends nil)
  (:prosody :machine-code)
  (:syntax
    (+ asm-module asm-stanza raw-ptr raw-goto))
  (:verify (ast ctx)
    (declare (ignore ast ctx))
    nil)
  (:lower-to nil (ast ctx)
    (declare (ignore ctx))
    ast))

;;; Layer 2: LinearIR (P-IR — Heroic Couplets: Strict Meter + AABB/ABAB)
(defun pir-sexp-to-text (pir-ast)
  "Serialize (pir-module ((pir-stanza name ((pir-line (pir-op ...) ...) ...)) ...)) to P-IR text."
  (with-output-to-string (out)
    (loop for stanza in (second pir-ast)
          for idx from 1
          for name = (second stanza)
          for lines = (third stanza)
          do (format out "; Stanza ~D: ~A (Iambic Dimeter | ABAB Cross-Rhyme | .p2align 6)~%" idx name)
             (dolist (ln lines)
               (let ((op-strs (mapcar (lambda (op)
                                        (let ((mnem (second op))
                                              (args (cddr op)))
                                          (format nil "~A ~{~A~^, ~}" mnem args)))
                                      (cdr ln))))
                 (format out "~{~A~^ | ~}~%" op-strs)))
             (format out "~%"))))

(define-canto-layer LinearIR
  (:layer 2)
  (:extends TargetLowering)
  (:prosody :heroic-couplets)
  (:syntax
    (+ pir-module pir-stanza pir-line pir-op))
  (:verify (ast ctx)
    (let ((pir-text (pir-sexp-to-text ast))
          (allow-slant (getf ctx :allow-slant-coercion)))
      (multiple-value-bind (ok diags)
          (canto.stage1:verify-pir pir-text :allow-slant-coercion allow-slant)
        (if ok
            nil
            (mapcar #'canto.stage1::format-diagnostic diags)))))
  (:lower-to TargetLowering (ast ctx)
    (let ((pir-text (pir-sexp-to-text ast))
          (arch (or (getf ctx :arch) :aarch64))
          (allow-slant (getf ctx :allow-slant-coercion)))
      (multiple-value-bind (asm diags)
          (canto.stage2:compile-pir-to-asm pir-text
                                           :arch arch
                                           :allow-slant-coercion allow-slant)
        (declare (ignore diags))
        `(asm-module ,arch ,pir-text ,asm)))))

;;; Layer 3: TypedOps (Blank Verse + 4-Line Quatrains / 64B L1i Cache-Line Cap)
(defun typed-op-stress (tag)
  (let* ((name (string-downcase (string tag)))
         (mnem (if (and (> (length name) 2) (string= name "t-" :end1 2))
                   (subseq name 2)
                   name)))
    (canto.stage1::opcode-stress mnem)))

(define-canto-layer TypedOps
  (:layer 3)
  (:extends LinearIR)
  (:prosody :quatrain)
  (:syntax
    (+ typed-module typed-quatrain typed-line
       t-xor t-load t-add t-sub t-store t-cmp t-mul t-and t-shl t-div t-fadd t-br t-call)
    (- raw-ptr))
  (:verify (ast ctx)
    (let ((errors '()))
      (dolist (q (second ast))
        (let ((name (second q))
              (lines (third q)))
          ;; Enforce 4-line & L1i byte-budget cap at Layer 3
          (let* ((isa (or (getf ctx :isa) :fixed32))
                 (budget (canto.stage1:isa-cache-line-bytes isa))
                 (total-bytes
                   (loop for ln in lines
                         sum (loop for op in (cdr ln)
                                   for mnem = (let ((s (string-downcase (string (car op)))))
                                                (if (and (> (length s) 2) (string= s "t-" :end1 2))
                                                    (subseq s 2) s))
                                   sum (canto.stage1:op-byte-width mnem :isa isa)))))
            (when (or (> (length lines) 4) (> total-bytes budget))
              (push (format nil "[ERROR] E0404 (StanzaCacheSpill) in ~A: TypedOps stanza has ~D lines (~DB > ~DB ~A budget)."
                            name (length lines) total-bytes budget isa)
                    errors)))
          ;; Enforce any spondee-free meter in Stage 1 *valid-meters*
          (loop for ln in lines
                for idx from 0
                for stresses = (mapcar (lambda (op) (typed-op-stress (car op))) (cdr ln))
                do (loop for (s1 s2) on stresses while s2
                         when (and (eql s1 1) (eql s2 1))
                           do (push (format nil "[ERROR] E0401 (IllegalSpondee) in ~A line ~D: adjacent DUM ops ~A."
                                            name (1+ idx) stresses)
                                    errors))
                   (unless (member stresses canto.stage1:*valid-meters* :test #'equal)
                     (push (format nil "[ERROR] E0401 (MetricalMismatch) in ~A line ~D: expected one of ~A, got ~A."
                                   name (1+ idx) canto.stage1:*valid-meters* stresses)
                           errors)))))
      (nreverse errors)))
  (:lower-to LinearIR (ast ctx)
    (declare (ignore ctx))
    `(pir-module
      ,(loop for q in (second ast)
             for name = (second q)
             for lines = (third q)
             collect `(pir-stanza ,name
                        ,(loop for ln in lines
                               collect `(pir-line
                                         ,@(loop for op in (cdr ln)
                                                 for mnem = (subseq (string-downcase (string (car op))) 2)
                                                 ;; strip type annotation keyword (second op)
                                                 for operands = (cddr op)
                                                 collect `(pir-op ,mnem ,@operands)))))))))

;;; Layer 4: ControlFlow (Structured Blocks; Abolishes RawGoto; Blank Verse)
(define-canto-layer ControlFlow
  (:layer 4)
  (:extends TypedOps)
  (:prosody :blank-verse)
  (:syntax
    (+ cf-module branch-block when-gt when-ge when-lt when-le when-eq trip-handler)
    (- raw-goto))
  (:verify (ast ctx)
    (declare (ignore ctx))
    (let ((errors '()))
      (dolist (blk (second ast))
        (unless (eq (car blk) 'branch-block)
          (push (format nil "[ERROR] ControlFlow expected branch-block, got ~A." (car blk)) errors)))
      (nreverse errors)))
  (:lower-to TypedOps (ast ctx)
    (declare (ignore ctx))
    ;; Lower each structured branch-block into a metrically balanced 4-line TypedOps quatrain,
    ;; materializing the rule's threshold limit and comparison direction.
    `(typed-module
      ,(loop for blk in (second ast)
             for idx from 0
             for name = (second blk)
             for cond-form = (third blk)
             for handler-form = (fourth blk)
             for cmp-tag = (first cond-form)
             for metric = (second cond-form)
             for raw-limit = (third cond-form)
             for eff-limit = (case cmp-tag
                               (when-ge (1- raw-limit))
                               (when-le (1+ raw-limit))
                               (otherwise raw-limit))
             for lim-lit = (format nil "~D" eff-limit)
             for cmp-lhs = (if (member cmp-tag '(when-lt when-le)) "%lim" "%nxt")
             for cmp-rhs = (if (member cmp-tag '(when-lt when-le)) "%nxt" "%lim")
             for ptr-op = (format nil "[%ptr_~A]" (string-downcase metric))
             for code-lit = (format nil "~D" (third handler-form))
             for quartet = (canto.stage3::select-quartet idx)
             collect
             (destructuring-bind (a1 a2 b1 b2) quartet
               (let ((p-a1 (format nil "[%~A]" a1))
                     (p-a2 (format nil "[%~A]" a2))
                     (p-b1 (format nil "[%~A]" b1))
                     (lbl  (format nil "label %~A" b2)))
                 `(typed-quatrain ,(format nil "~A_Check" name)
                    ((typed-line
                      (t-xor   :i32 "%z"   "%z"   "%z")
                      (t-load  :i32 "%cur" ,ptr-op)
                      (t-add   :i32 "%lim" "%z"   ,lim-lit)
                      (t-store :i32 "%lim" ,p-a1))
                     (typed-line
                      (t-add   :i32 "%nxt"  "%cur"   "1")
                      (t-store :i32 "%nxt"  ,ptr-op)
                      (t-cmp   :i32 "%over" ,cmp-lhs ,cmp-rhs)
                      (t-store :i32 "%over" ,p-b1))
                     (typed-line
                      (t-add   :i32 "%code" "%z"    ,code-lit)
                      (t-load  :i32 "%chk"  ,p-b1)
                      (t-and   :i32 "%flg"  "%chk"  "1")
                      (t-store :i32 "%code" ,p-a2))
                     (typed-line
                      (t-xor   :i32 "%zero" "%z"   "%z")
                      (t-load  :i32 "%val"  ,p-b1)
                      (t-cmp   :i32 "%go"   "%val" "%zero")
                      (t-br    :i1  "%go"   ,lbl))))))))))

;;; Layer 5: QuotaVocab (Domain Vocabulary — Syllabic Count: <= 4 ops/line expansion)
(define-canto-layer QuotaVocab
  (:layer 5)
  (:extends ControlFlow)
  (:prosody :syllabic-count)
  (:syntax
    (+ quota-module quota-check rate-lit reject-action))
  (:verify (ast ctx)
    (declare (ignore ctx))
    (let ((errors '()))
      (dolist (qc (second ast))
        (let ((rate-form (third qc)))
          (when (> (length rate-form) 4)
            (push (format nil "[ERROR] QuotaVocab syllabic width exceeded (> 4) in ~A." (second qc))
                  errors))
          (when (string= (third rate-form) "==")
            (push (format nil "[ERROR] E0405 (UnsupportedOperator) in ~A: Equality '==' has no beq branch op in P-IR; use >, >=, <, or <=."
                          (second qc))
                  errors))))
      (nreverse errors)))
  (:lower-to ControlFlow (ast ctx)
    (declare (ignore ctx))
    `(cf-module
      ,(loop for qc in (second ast)
             for name = (second qc)
             for rate-form = (third qc)     ; (rate-lit metric op value unit)
             for action-form = (fourth qc)  ; (reject-action action code)
             for metric = (second rate-form)
             for op     = (third rate-form)
             for limit  = (fourth rate-form)
             for cmp-tag = (cond
                             ((string= op "<")  'when-lt)
                             ((string= op "<=") 'when-le)
                             ((string= op ">=") 'when-ge)
                             ((string= op "==") 'when-eq)
                             (t                 'when-gt))
             collect `(branch-block ,name
                        (,cmp-tag ,metric ,limit)
                        (trip-handler ,(second action-form) ,(third action-form)))))))

;;; Layer 6: RateLimiter (Application Leaf — Free Verse)
(define-canto-layer RateLimiter
  (:layer 6)
  (:extends QuotaVocab)
  (:prosody :free-verse)
  (:syntax
    (+ rate-limiter rule-block rate-cond on-trip))
  (:verify (ast ctx)
    (declare (ignore ast ctx))
    nil)
  (:lower-to QuotaVocab (ast ctx)
    (declare (ignore ctx))
    `(quota-module
      ,(loop for rule in (third ast)
             for rname = (second rule)
             for rcond = (third rule)       ; (rate-cond metric op limit unit)
             for stmts = (fourth rule)
             for trip  = (or (find 'on-trip stmts :key #'car) '(on-trip "reject" 1))
             collect `(quota-check ,rname
                        (rate-lit ,(second rcond) ,(third rcond) ,(fourth rcond))
                        (reject-action ,(second trip) ,(third trip)))))))

;;; ---------------------------------------------------------------------------
;;; 3. Recursive 6-Layer Compiler-Tower Driver
;;; ---------------------------------------------------------------------------

(defun compile-tower (start-layer-name ast &key (arch :aarch64) (allow-slant-coercion nil) (trace nil))
  "Recursively lower AST from START-LAYER-NAME (e.g. 'RateLimiter) down to TargetLowering (L1).
Validates folded +/- grammar deltas and runs each layer's prosodic verifier sequentially.
Returns (values final-l1-ast errors)."
  (let ((chain (resolve-inheritance-chain start-layer-name))
        (ctx (list :arch arch :allow-slant-coercion allow-slant-coercion))
        (cur-ast ast))
    ;; 1. Verify inheritance grammar fold up front (catches illegal syntax resurrection)
    (multiple-value-bind (top-active top-abolished fold-errors) (fold-tower-grammar chain)
      (declare (ignore top-active top-abolished))
      (when fold-errors
        (return-from compile-tower (values nil fold-errors))))
    ;; 2. Recursive multi-stage lowering L_N -> L_(N-1) -> ... -> L_1
    (loop for subchain on chain
          for layer = (car subchain)
          do (when trace
               (format t "~%=== Layer ~D: ~A (Prosody: ~A) ===~%~S~%"
                       (canto-layer-level layer)
                       (canto-layer-name layer)
                       (canto-layer-prosody layer)
                       cur-ast))
             ;; Validate AST against this layer's folded grammar
             (multiple-value-bind (active abolished fold-errs) (fold-tower-grammar subchain)
               (let ((gram-errs (append fold-errs
                                        (validate-ast-grammar cur-ast layer active abolished))))
                 (when gram-errs
                   (return-from compile-tower (values nil gram-errs)))))
             ;; Run this layer's prosodic verifier
             (let ((ver-errs (funcall (canto-layer-verify-fn layer) cur-ast ctx)))
               (when ver-errs
                 (return-from compile-tower (values nil ver-errs))))
             ;; Lower AST_N -> AST_(N-1)
             (when (cdr subchain)
               (setf cur-ast (funcall (canto-layer-lower-fn layer) cur-ast ctx))))
    (values cur-ast nil)))

;;; Bridge from Stage 3 PEG AST -> Layer 6 S-expression AST
(defun dsl-to-layer6-ast (dsl-source)
  (let ((cls (canto.stage3:parse-canto-dsl dsl-source)))
    `(rate-limiter
      ,(canto.stage3::ast-class-name cls)
      ,(loop for rule in (canto.stage3::ast-class-rules cls)
             for c = (canto.stage3::ast-rule-cond rule)
             collect `(rule-block
                       ,(canto.stage3::ast-rule-name rule)
                       ,(if c
                            `(rate-cond ,(canto.stage3::ast-cond-metric c)
                                        ,(canto.stage3::ast-cond-op c)
                                        ,(canto.stage3::ast-cond-limit c)
                                        ,(or (canto.stage3::ast-cond-unit c) "s"))
                            `(rate-cond "reqs" ">" 0 "s"))
                       ,(loop for st in (canto.stage3::ast-rule-stmts rule)
                              collect (cond
                                        ((canto.stage3::ast-handler-p st)
                                         `(on-trip ,(canto.stage3::ast-handler-action st)
                                                   ,(canto.stage3::ast-handler-code st)))
                                        ((canto.stage3::ast-goto-p st)
                                         `(raw-goto ,(canto.stage3::ast-goto-target st)))
                                        (t (error "Unknown statement node: ~S" st)))))))))

(defun compile-dsl-through-tower (dsl-source &key (arch :aarch64) (allow-slant-coercion nil) (trace nil))
  "Full 6-layer compilation from CANTO DSL source -> PEG -> L6..L1 -> Verified Native ASM."
  (let* ((cls (canto.stage3:parse-canto-dsl dsl-source))
         (parent-name (canto.stage3::ast-class-parent cls))
         (l6-ast (dsl-to-layer6-ast dsl-source)))
    ;; Validate that the declared : extends parent layer exists in the tower
    (unless (gethash (string-upcase parent-name) *layers*)
      (return-from compile-dsl-through-tower
        (values nil nil
                (list (format nil "[ERROR] E0501 (UnknownParentLayer): Class ~A extends unknown layer ~A."
                              (canto.stage3::ast-class-name cls) parent-name)))))
    (multiple-value-bind (l1-ast errors)
        (compile-tower 'RateLimiter l6-ast
                       :arch arch
                       :allow-slant-coercion allow-slant-coercion
                       :trace trace)
      (if errors
          (values nil nil errors)
          ;; l1-ast is (asm-module arch pir-text asm-text)
          (values (fourth l1-ast) (third l1-ast) nil)))))

;;; ---------------------------------------------------------------------------
;;; 4. Built-in 6-Layer Verification Suite
;;; ---------------------------------------------------------------------------

(defparameter *multi-rule-dsl*
"class RateLimiter : extends QuotaVocab {
    rule BurstLimit when reqs > 100/s {
        on_trip -> reject with 429;
    }
    rule SustainedLimit when bytes > 5000/s {
        on_trip -> throttle with 503;
    }
}
")

(defun run-stage4-tests (&key (arch :aarch64) (trace nil))
  ;; Test 1: Single-rule Part III RateLimiter through all 6 layers
  (multiple-value-bind (asm pir errs)
      (compile-dsl-through-tower canto.stage3::*spec-rate-limiter-dsl* :arch arch :trace trace)
    (declare (ignore pir))
    (assert (and asm (null errs)) () "Test 1 failed: ~A" errs)
    (format t "PASS: 6-Layer Tower E2E (RateLimiter -> ~A ASM)~%" arch)
    (format t "~%~A" asm))

  ;; Test 2: Multi-rule RateLimiter (2 independent 64B ABAB quatrains)
  (multiple-value-bind (asm pir errs)
      (compile-dsl-through-tower *multi-rule-dsl* :arch arch)
    (declare (ignore pir))
    (assert (and asm (null errs)
                 (search "BurstLimit_Check:" asm)
                 (search "SustainedLimit_Check:" asm))
            () "Test 2 failed: ~A" errs)
    (format t "PASS: 6-Layer Tower Multi-Rule (2 verified 64B quatrains)~%"))

  ;; Test 3: E0501 TowerLeakage (abolished raw-goto used in L6)
  (multiple-value-bind (asm pir errs)
      (compile-dsl-through-tower canto.stage3::*tower-leakage-dsl* :arch arch)
    (declare (ignore pir))
    (assert (and (null asm) (some (lambda (e) (search "E0501" e)) errs))
            () "Test 3 failed: expected E0501, got ~A" errs)
    (format t "PASS: E0501 TowerLeakage blocked abolished raw-goto at Layer 6~%")
    (dolist (e errs) (format t "      ~A~%" e)))

  ;; Test 4: E0501 TowerLeakage (subclass attempting to resurrect + raw-goto)
  (define-canto-layer RogueChild
    (:layer 6)
    (:extends QuotaVocab)
    (:prosody :free-verse)
    (:syntax (+ raw-goto)))
  (multiple-value-bind (active abolished fold-errs)
      (fold-tower-grammar (resolve-inheritance-chain 'RogueChild))
    (declare (ignore active abolished))
    (assert (some (lambda (e) (search "E0501" e)) fold-errs)
            () "Test 4 failed: expected E0501 on syntax resurrection")
    (format t "PASS: E0501 TowerLeakage blocked grammar resurrection (+ raw-goto)~%")
    (dolist (e fold-errs) (format t "      ~A~%" e)))

  ;; Test 5: Layer 3 Quatrain Cap (E0404 caught at L3 before L2)
  (let ((bad-l3 '(typed-module
                  ((typed-quatrain "TooLong"
                     ((typed-line (t-xor :i32 "%z" "%z" "%z") (t-load :i32 "%a" "[%p]")
                                  (t-add :i32 "%b" "%z" "1")  (t-store :i32 "%b" "[%rate]"))
                      (typed-line (t-xor :i32 "%z" "%z" "%z") (t-load :i32 "%a" "[%p]")
                                  (t-add :i32 "%b" "%z" "1")  (t-store :i32 "%b" "[%gate]"))
                      (typed-line (t-xor :i32 "%z" "%z" "%z") (t-load :i32 "%a" "[%p]")
                                  (t-add :i32 "%b" "%z" "1")  (t-store :i32 "%b" "[%cap]"))
                      (typed-line (t-xor :i32 "%z" "%z" "%z") (t-load :i32 "%a" "[%p]")
                                  (t-add :i32 "%b" "%z" "1")  (t-store :i32 "%b" "[%trap]"))
                      (typed-line (t-xor :i32 "%z" "%z" "%z") (t-load :i32 "%a" "[%p]")
                                  (t-add :i32 "%b" "%z" "1")  (t-store :i32 "%b" "[%slot]"))))))))
    (multiple-value-bind (res errs) (compile-tower 'TypedOps bad-l3 :arch arch)
      (assert (and (null res) (some (lambda (e) (search "E0404" e)) errs))
              () "Test 5 failed: expected E0404 at L3, got ~A" errs)
      (format t "PASS: Layer 3 TypedOps caught E0404 StanzaCacheSpill~%")
      (dolist (e errs) (format t "      ~A~%" e))))

  ;; Test 6: Verify DSL limit & comparison operator (<) actually lower into P-IR
  (let ((lt-dsl "class MinFloor : extends QuotaVocab {
    rule FloorCheck when reqs < 10/s {
        on_trip -> reject with 400;
    }
}
"))
    (multiple-value-bind (asm pir errs)
        (compile-dsl-through-tower lt-dsl :arch arch)
      (assert (and asm (null errs)
                   (search "add %lim, %z, 10" pir)
                   (search "cmp %over, %lim, %nxt" pir))
              () "Test 6 failed: expected limit=10 & reversed cmp in P-IR, got: ~A (errs=~A)" pir errs)
      (format t "PASS: Layer 4 ControlFlow materialized limit (10) & reversed cmp for '<'~%")))

  ;; Test 7: Strict layer isolation blocks lower-layer pir-op leakage into Layer 6
  (let ((leaky-l6 '(rate-limiter "Leaky"
                    ((rule-block "Bad"
                       (rate-cond "reqs" ">" 10 "s")
                       ((pir-op "xor" "%z" "%z" "%z")))))))
    (multiple-value-bind (res errs) (compile-tower 'RateLimiter leaky-l6 :arch arch)
      (assert (and (null res) (some (lambda (e) (search "E0501" e)) errs))
              () "Test 7 failed: expected E0501 on lower-layer pir-op in L6, got ~A" errs)
      (format t "PASS: E0501 TowerLeakage blocked lower-layer pir-op inside Layer 6~%"))))

;;; ---------------------------------------------------------------------------
;;; 5. CLI Entrypoint
;;; ---------------------------------------------------------------------------

(defun cli-args ()
  #+sbcl  (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl   (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun main ()
  (let ((arch :aarch64)
        (trace nil)
        (allow-slant nil)
        (input-file nil)
        (output-file nil)
        (args (cli-args)))
    (loop while args
          for arg = (pop args)
          do (cond
               ((string= arg "--arch") (setf arch (canto.stage2::parse-arch (pop args))))
               ((string= arg "-o")     (setf output-file (pop args)))
               ((string= arg "--trace") (setf trace t))
               ((string= arg "--allow-slant-coercion") (setf allow-slant t))
               (t (setf input-file arg))))
    (if (null input-file)
        (run-stage4-tests :arch arch :trace trace)
        (let ((src (canto.stage1::read-file-string input-file)))
          (multiple-value-bind (asm pir errs)
              (compile-dsl-through-tower src
                                         :arch arch
                                         :allow-slant-coercion allow-slant
                                         :trace trace)
            (declare (ignore pir))
            (when errs
              (dolist (e errs) (format *error-output* "~A~%" e))
              #+sbcl (sb-ext:exit :code 1)
              #+clisp (ext:exit 1)
              #+ecl (ext:quit 1)
              (return-from main nil))
            (if output-file
                (with-open-file (out output-file :direction :output :if-exists :supersede)
                  (write-string asm out))
                (write-string asm)))))))

(main)