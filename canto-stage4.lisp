;;;; canto-stage4.lisp — CANTO Stage 4: Nanopass Compiler Tower Engine
;;;; Pure ANSI Common Lisp (zero external dependencies; SBCL / CLISP / ECL).
;;;;
;;;; Provides `define-canto-layer`, +/- grammar inheritance folding, E0501
;;;; TowerLeakage enforcement, and `compile-tower` recursive lowering.
;;;;
;;;; Usage:
;;;;   sbcl --script canto-stage4.lisp           ; run tower engine self-tests
;;;;   sbcl --script canto-stage4.lisp --trace   ; run self-tests with AST trace

(defpackage #:canto.stage4
  (:use #:cl)
  (:export #:define-canto-layer
           #:compile-tower
           #:fold-tower-grammar
           #:resolve-inheritance-chain
           #:validate-ast-grammar
           #:run-stage4-tests))

(in-package #:canto.stage4)

;;; ---------------------------------------------------------------------------
;;; 1. Nanopass Tower Infrastructure (Grammar Deltas +/- & Lowering Registry)
;;; ---------------------------------------------------------------------------

(defstruct canto-layer
  name          ; symbol, e.g. 'MiniCFG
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
  "Define a CANTO class-as-language layer with +/- grammar deltas, prosody verifier, and lower-to pass."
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
      ((and (symbolp (car node)) (not (null (car node))) (not (keywordp (car node))))
       (funcall fn (car node))
       (dolist (child (cdr node))
         (walk-ast-tags child fn)))
      (t
       (walk-ast-tags (car node) fn)
       (walk-ast-tags (cdr node) fn)))))

(defun validate-ast-grammar (ast layer active abolished)
  "Verify every AST form at LAYER belongs to LAYER's own active syntax and is not abolished (E0501: TowerLeakage).
Prevents both abolished syntax resurrection and lower-layer IR leakage."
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
;;; 2. Recursive Multi-Layer Compiler-Tower Driver
;;; ---------------------------------------------------------------------------

(defun compile-tower (start-layer-name ast &key (arch :x86-64) (allow-slant-coercion nil) (trace nil))
  "Recursively lower AST from START-LAYER-NAME down to Layer 1.
Validates folded +/- grammar deltas and runs each layer's verifier sequentially.
Returns (values final-l1-ast errors)."
  (let ((chain (resolve-inheritance-chain start-layer-name))
        (ctx (list :arch arch :allow-slant-coercion allow-slant-coercion
                   :state (make-hash-table :test #'eq)))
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

;;; ---------------------------------------------------------------------------
;;; 3. Built-in Tower Engine Verification Suite
;;; ---------------------------------------------------------------------------

(defun run-stage4-tests (&key (trace nil))
  (let ((*layers* (make-hash-table :test #'equal)))
    (define-canto-layer TestL1
      (:layer 1)
      (:extends nil)
      (:prosody :machine-code)
      (:syntax (+ l1-out raw-goto))
      (:verify (ast ctx) (declare (ignore ast ctx)) nil))
    (define-canto-layer TestL2
      (:layer 2)
      (:extends TestL1)
      (:prosody :blank-verse)
      (:syntax (+ l2-node) (- raw-goto))
      (:verify (ast ctx) (declare (ignore ast ctx)) nil)
      (:lower-to TestL1 (ast ctx) (declare (ignore ctx)) `(l1-out ,(second ast))))
    (define-canto-layer TestL3
      (:layer 3)
      (:extends TestL2)
      (:prosody :free-verse)
      (:syntax (+ l3-root l3-val))
      (:verify (ast ctx) (declare (ignore ast ctx)) nil)
      (:lower-to TestL2 (ast ctx) (declare (ignore ctx)) `(l2-node ,(second (second ast)))))
    (define-canto-layer TestRogue
      (:layer 3)
      (:extends TestL2)
      (:prosody :free-verse)
      (:syntax (+ raw-goto)))

    ;; Test 1: Clean 3-layer lowering
    (multiple-value-bind (res errs) (compile-tower 'TestL3 '(l3-root (l3-val 42)) :trace trace)
      (assert (and (null errs) (equal res '(l1-out 42))) () "Test 1 failed: ~S ~S" res errs)
      (format t "PASS: Nanopass tower lowered L3 -> L2 -> L1 cleanly~%"))

    ;; Test 2: E0501 TowerLeakage blocks abolished raw-goto in higher layer
    (multiple-value-bind (res errs) (compile-tower 'TestL3 '(l3-root (raw-goto "oops")))
      (assert (and (null res) (some (lambda (e) (search "E0501" e)) errs))
              () "Test 2 failed: expected E0501, got ~S" errs)
      (format t "PASS: E0501 TowerLeakage blocked abolished raw-goto at higher layer~%"))

    ;; Test 3: E0501 TowerLeakage blocks grammar resurrection (+ raw-goto)
    (multiple-value-bind (active abolished fold-errs)
        (fold-tower-grammar (resolve-inheritance-chain 'TestRogue))
      (declare (ignore active abolished))
      (assert (some (lambda (e) (search "E0501" e)) fold-errs)
              () "Test 3 failed: expected E0501 on resurrection")
      (format t "PASS: E0501 TowerLeakage blocked grammar resurrection (+ raw-goto)~%"))

    ;; Test 4: Strict layer isolation blocks lower-layer form leakage into higher layer
    (multiple-value-bind (res errs) (compile-tower 'TestL3 '(l3-root (l2-node 7)))
      (assert (and (null res) (some (lambda (e) (search "E0501" e)) errs))
              () "Test 4 failed: expected E0501 on lower-layer leakage, got ~S" errs)
      (format t "PASS: E0501 TowerLeakage blocked lower-layer form leakage~%"))))

;;; ---------------------------------------------------------------------------
;;; 4. CLI Entrypoint
;;; ---------------------------------------------------------------------------

(defun cli-args ()
  #+sbcl  (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl   (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun main ()
  (let ((trace (member "--trace" (cli-args) :test #'string=)))
    (run-stage4-tests :trace trace)))

(defvar cl-user::*canto-no-main* nil)
(unless cl-user::*canto-no-main*
  (main))