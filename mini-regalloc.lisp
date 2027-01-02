;;;; mini-regalloc.lisp — GPR & XMM Graph-Coloring Register Allocators
;;;; Part of canto-mini.lisp (loaded in fixed order; zero external dependencies).

(in-package #:canto.mini)

(defparameter *sysv-arg-regs* '("%rdi" "%rsi" "%rdx" "%rcx" "%r8" "%r9"))
(defparameter *sysv-xmm-regs* '("%xmm0" "%xmm1" "%xmm2" "%xmm3" "%xmm4" "%xmm5" "%xmm6" "%xmm7"))

(defun pad-op-p (op)
  (and (eq (car op) 'sched-op)
       (member (second op) '(:pad-alu :pad-mem-mid :pad-mem-rhyme) :test #'eq)))

(defparameter *callee-saved-gprs*
  '(("%rbx" . "%ebx") ("%r12" . "%r12d") ("%r13" . "%r13d") ("%r14" . "%r14d") ("%r15" . "%r15d"))
  "SysV AMD64 callee-saved GPRs available for function-local register allocation.")

(defparameter *alloc-xmm-regs*
  '("%xmm8" "%xmm9" "%xmm10" "%xmm11" "%xmm12" "%xmm13" "%xmm14" "%xmm15")
  "XMM registers reserved for scalar float/double local & temp allocation (saved around calls).")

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
                        ((:store-idx :vstore-idx-f64 :store-off :vstore-off :store-global :store-f80
                          :mov-f80 :f80-binop :f80-neg :f80-cvt-from :stackrestore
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
                  (let ((classes (cond
                                   ((type-f80-p pty) '(:memory))
                                   (me (classify-sysv-aggregate pty (mod-env-structs me)))
                                   (t '(:integer :integer)))))
                    (unless (equal classes '(:memory))
                      (incf gp-idx (count :integer classes)))))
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
                   ((:load-idx :store-idx :load-off :store-off :vload-off :vstore-off :load-global :store-global)
                    (dolist (r (collect-regs-in-list args)) (disq r))
                    (let ((mw (case kind
                                ((:load-idx :store-idx :load-off :store-off :vload-off :vstore-off) (third args))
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
        (declare (ignorable round))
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

