;;;; mini-driver.lisp — 6-Layer Nanopass Tower, End-to-End Driver & Self-Tests
;;;; Part of canto-mini.lisp (loaded in fixed order; zero external dependencies).

(in-package #:canto.mini)

(declaim (ftype function rewrite-surface-stmts check-scope-stmts))

;;; ===========================================================================
;;; 7. 6-Layer Canto-Mini Nanopass Tower (Registered in canto.stage4)
;;; ===========================================================================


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
    (mini-stacksave   '(t-stacksave))
    (mini-addr        `(t-addr ,(rewrite-surface-expr (second expr))))
    (mini-deref       `(t-deref ,(rewrite-surface-expr (second expr))))
    (mini-volatile    `(t-volatile ,(rewrite-surface-expr (second expr))))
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
                                      ,(when (fourth st) (rewrite-surface-expr (fourth st)))
                                      ,@(when (nthcdr 4 st) (nthcdr 4 st))))
              (mini-set       `(t-set ,(rewrite-surface-expr (second st))
                                      ,(rewrite-surface-expr (third st))))
              (mini-expr-stmt `(t-expr-stmt ,(rewrite-surface-expr (second st))))
              (mini-stackrestore `(t-stackrestore ,(rewrite-surface-expr (second st))))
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
    ((mini-addr mini-deref mini-volatile mini-field-ptr mini-field-val mini-sizeof-expr mini-va-start mini-alloca)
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
        (mini-stackrestore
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
    (let ((payload (second ast))
          (st (getf ctx :state)))
      (setf (mini-payload-asm-text payload)
            (emit-x86-64-module (mini-payload-sched-ast payload)
                                (mini-payload-mod-env payload)
                                (and st (gethash :stanza-meta st))))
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
    (let* ((st       (getf ctx :state))
           (pir-text (render-sched-to-pir ast (and st (gethash :stanza-meta st))))
           (stats    (and st (gethash :sched-stats st)))
           (payload  (make-mini-payload
                      :sched-ast ast
                      :mod-env (and st (gethash :mod-env st))
                      :pir-text pir-text
                      :real-ops (or (getf stats :real-ops) 0)
                      :dag-reordered (or (getf stats :dag-reordered) 0)
                      :pad-ops (or (getf stats :pad-ops) 0))))
      `(pir-bundle ,payload))))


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
    (let* ((st (getf ctx :state))
           (me (and st (gethash :mod-env st)))
           (chord-hints (and st (gethash :chord-hint-loops st)))
           (stanza-counter (list 0))
           (stanza-meta (make-hash-table :test #'equal))
           (total-real 0)
           (total-reord 0)
           (total-pad 0)
           (inlined-fns (inline-small-fns-cfg (second ast) me)))
      (flet ((fn-poly-meta-tag (fn)
               (cond
                 ((and (>= (length fn) 14) (string= (subseq fn 0 14) "__canto_canon_")) "canon")
                 ((and (>= (length fn) 14) (string= (subseq fn 0 14) "__canto_fugue_")) "fugue")
                 ((and (>= (length fn) 16) (string= (subseq fn 0 16) "__canto_dswp_ps_"))
                  (if (and (>= (length fn) 3) (string= (subseq fn (- (length fn) 3)) "_v0"))
                      "dswp-prod" "ps-dswp-cons"))
                 ((and (>= (length fn) 16) (string= (subseq fn 0 16) "__canto_dswp_2s_"))
                  (if (and (>= (length fn) 3) (string= (subseq fn (- (length fn) 3)) "_v0"))
                      "dswp-prod" "dswp-2stage-cons"))
                 ((and (>= (length fn) 13) (string= (subseq fn 0 13) "__canto_dswp_")) "fugue")
                 (t nil)))
             (solo-block-label (fn sname)
               (let* ((pref (concatenate 'string fn "_"))
                      (rest (if (and (> (length sname) (length pref))
                                     (string= (subseq sname 0 (length pref)) pref))
                                (subseq sname (length pref))
                                sname))
                      (spos (search "_s" rest :from-end t)))
                 (if (and spos
                          (> (- (length rest) (+ spos 2)) 0)
                          (every #'digit-char-p (subseq rest (+ spos 2))))
                     (subseq rest 0 spos)
                     rest))))
      (let ((sched-fns
              (loop for cfn in inlined-fns
                    for fname    = (second cfn)
                    for params   = (third cfn)
                    for locals   = (fourth cfn)
                    for regions  = (fifth cfn)
                    for blocks   = (multiple-value-bind (tco-blocks tco-locals)
                                       (apply-self-tco fname params regions (sixth cfn) me)
                                     (when tco-locals
                                       (setf locals (append locals tco-locals)))
                                     (let ((licm-blocks (apply-inner-licm
                                                         (dominator-gvn-cfg (optimize-cfg-blocks tco-blocks regions) regions params)
                                                         regions)))
                                       (multiple-value-bind (ch-blocks ch-locals)
                                           (apply-chord-vectorization licm-blocks regions locals chord-hints)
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
                    (let ((loop-depths (compute-cfg-loop-depths blocks))
                          (call-cnt (loop for b in blocks
                                          sum (count-if (lambda (op)
                                                          (member (second op) '(:call :call-indirect) :test #'eq))
                                                        (third b))))
                          (poly-tag (fn-poly-meta-tag fname)))
                      (multiple-value-bind (all-stanzas r d p)
                          (schedule-fn-blocks-to-stanzas fname blocks stanza-counter :loop-depths loop-depths)
                        (loop for stz in all-stanzas
                              for stz-idx from 0
                              for sname = (second stz)
                              for blk-lbls = (if (fourth stz)
                                                 (mapcar #'cdr (fourth stz))
                                                 (list (solo-block-label fname sname)))
                              for max-depth = (loop for bl in blk-lbls
                                                    maximize (gethash bl loop-depths 0))
                              for is-rit = (some #'ritornello-block-label-p blk-lbls)
                              for has-ret = (some (lambda (ln)
                                                    (some (lambda (op)
                                                            (and (eq (car op) 'sched-term)
                                                                 (eq (second op) 'cfg-ret)))
                                                          (cddr ln)))
                                                  (third stz))
                              for role = (cond
                                           (is-rit "ritornello")
                                           ((>= max-depth 1) "loop")
                                           (has-ret "epilogue")
                                           ((zerop stz-idx) "entry")
                                           (t "body"))
                              do (setf (gethash sname stanza-meta)
                                       (list :fn fname :depth max-depth :role role
                                             :calls call-cnt :poly poly-tag)))
                        (incf total-real r)
                        (incf total-reord d)
                        (incf total-pad p)
                        `(sched-fn ,fname ,params ,locals ,regions ,all-stanzas ,static-p))))))
        (when st
          (setf (gethash :sched-stats st)
                (list :real-ops total-real :dag-reordered total-reord :pad-ops total-pad)
                (gethash :stanza-meta st) stanza-meta))
        `(sched-module ,sched-fns))))))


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
              t-index t-field-ptr t-field-val t-addr t-deref t-volatile
              t-call t-call-indirect t-va-start t-va-copy t-va-arg t-alloca t-stacksave t-stackrestore t-fn-ref t-sizeof t-sizeof-expr t-str t-var t-lit))
  (:verify (ast ctx)
    (declare (ignore ast ctx))
    nil)
  (:lower-to MiniCFG (ast ctx)
    (let* ((structs (second ast))
           (externs (third ast))
           (globals (fourth ast))
           (fns     (fifth ast))
           (asm-al  (sixth ast))
           (st-tbl  (compute-struct-layouts structs))
           (gl-tbl  (make-hash-table :test #'equal))
           (fn-tbl  (make-hash-table :test #'equal)))
      (dolist (g globals)
        (let* ((gname    (second g))
               (gty      (third g))
               (ginit    (fourth g))
               (static-p (fifth g))
               (extern-p (sixth g))
               (galign   (seventh g))
               (gsz      (type-size gty st-tbl)))
          (setf (gethash gname gl-tbl) (list gty ginit gsz static-p extern-p galign))))
      (dolist (ex externs)
        (setf (gethash (second ex) fn-tbl)
              (list (third ex) (fourth ex) t (fifth ex) nil)))
      (dolist (fn fns)
        (setf (gethash (second fn) fn-tbl)
              (list (third fn) (fourth fn) nil (seventh fn) (sixth fn))))
      (let ((me (make-mod-env :structs st-tbl :globals gl-tbl :fns fn-tbl :asm-aliases asm-al))
            (chord-hints (make-hash-table :test #'equal))
            (st (getf ctx :state)))
        (when st
          (setf (gethash :mod-env st) me
                (gethash :chord-hint-loops st) chord-hints))
        `(cfg-module ,(mapcar (lambda (f) (lower-fn-to-cfg f me chord-hints)) fns))))))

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
              mini-index mini-field-ptr mini-field-val mini-addr mini-deref mini-volatile
              mini-call mini-call-indirect mini-va-start mini-va-copy mini-va-arg mini-alloca mini-stacksave mini-stackrestore mini-fn-ref mini-sizeof mini-sizeof-expr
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
      ,(mapcar (lambda (g) `(typed-global ,(second g) ,(third g) ,(fourth g) ,(fifth g) ,(sixth g) ,(seventh g))) (fourth ast))
      ,(mapcar (lambda (f) `(typed-fn ,(second f) ,(third f) ,(fourth f)
                                      ,(rewrite-surface-stmts (fifth f))
                                      ,(sixth f)
                                      ,(seventh f)))
               (fifth ast))
      ,(sixth ast))))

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

