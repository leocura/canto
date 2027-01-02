;;;; canto-c-frontend.lisp — Pure Common Lisp C89/C99 Frontend for CANTO
;;;; Lowers Vacietis-parsed C89/C99 translation units directly into CANTO's
;;;; 6-layer Nanopass tower (canto-mini.lisp MiniSurface -> Stage 1 -> Stage 5 -> x86-64).
;;;;
;;;; Usage:
;;;;   sbcl --script canto-c-frontend.lisp <in.i|in.c> -o <out.s> [--pir <out.pir>] [--midi <out.mid>] [--allow-c-goto]
;;;;   sbcl --script canto-c-frontend.lisp --test

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar cl-user::*canto-no-main* nil)
  (let ((base (or *load-truename* *default-pathname-defaults*))
        (cl-user::*canto-no-main* t))
    (unless (find-package '#:canto.mini)
      (load (merge-pathnames "canto-mini.lisp" base) :verbose nil :print nil))
    (unless (find-package '#:vacietis)
      (load (merge-pathnames "vendor/vacietis/ansi-c/state.lisp" base) :verbose nil :print nil)
      (load (merge-pathnames "vendor/vacietis/ansi-c/type.lisp" base) :verbose nil :print nil)
      (load (merge-pathnames "vendor/vacietis/ansi-c/reader.lisp" base) :verbose nil :print nil))))

(defpackage #:canto.cfrontend
  (:use #:cl)
  (:export #:lower-c-unit-to-mini
           #:compile-c-string
           #:compile-c-file
           #:run-torture-tests
           #:main))

(in-package #:canto.cfrontend)

;;; ===========================================================================
;;; 1. Global Initializer Constant Lowering
;;; ===========================================================================

(defvar *extra-globals* nil
  "Anonymous static globals synthesized during lowering (e.g., file-scope compound literals, wide strings).")
(defvar *extra-global-idx* 0)
(defvar *extra-structs* nil
  "Synthetic mini-struct definitions emitted during lowering (e.g., polyphony closure environments).")
(defvar *extra-fns* nil
  "Synthetic static mini-fn definitions emitted during lowering (e.g., canon/fugue worker voices).")
(defvar *extra-externs* nil
  "Synthetic mini-extern prototypes emitted during lowering (e.g., __canto_canon_run, __canto_fugue_run).")
(defvar *extra-extern-names* nil
  "Hash table deduplicating synthetic mini-extern prototypes within a translation unit.")
(defvar *polyphony-idx* 0
  "Monotonic counter for synthetic polyphony env structs and worker function names.")
(defvar *cur-fn-name* nil
  "Name of the C function currently being lowered.")
(defvar *cur-fn-ret-ty* nil
  "MiniSurface return type of the C function currently being lowered.")
(defvar *vla-env-stack* nil
  "Lexical stack of hash tables mapping raw C variable names -> (:vla final-name elem-mty elem-sz dim-vars bytes-vars) or :non-vla.")
(defvar *vla-scope-stack* nil
  "Active VLA scope stack (innermost first): (:block sp-var label-ht), (:loop), or (:switch).")
(defvar *fn-var-types* nil
  "Per-function map of alpha-renamed local/parameter variable names -> MiniSurface types.")
(defvar *fn-used-names* nil
  "Per-function alpha-renaming set so GNU statement expressions inside expressions rename locals cleanly.")
(defvar *auto-dswp-enabled*
  (not (equal #+sbcl (sb-ext:posix-getenv "CANTO_AUTO_DSWP")
              #+ecl (ext:getenv "CANTO_AUTO_DSWP")
              #+clisp (ext:getenv "CANTO_AUTO_DSWP")
              #-(or sbcl ecl clisp) nil
              "0"))
  "When non-NIL, automatically apply PDG/Tarjan-SCC Decoupled Software Pipelining (DSWP/PS-DSWP) to profitable loops.")
(defvar *auto-dswp-aggressive*
  (let ((v #+sbcl (sb-ext:posix-getenv "CANTO_AUTO_DSWP")
           #+ecl (ext:getenv "CANTO_AUTO_DSWP")
           #+clisp (ext:getenv "CANTO_AUTO_DSWP")
           #-(or sbcl ecl clisp) nil))
    (and v (string-equal v "aggressive")))
  "When non-NIL (CANTO_AUTO_DSWP=aggressive), allow PS-DSWP parallel Consumer writes to p->field assuming acyclic node uniqueness.")
(defvar *dswp-struct-layouts* nil
  "Struct/union C-ABI field layout table (byte offsets & bitfield storage-unit sizes) for sound DSWP alias checking.")
(defvar *c-local-ctypes* nil
  "Lexical stack of hash tables mapping raw C local/parameter names -> Vacietis c-type (for volatile & 128-bit checks).")
(defvar *in-unevaluated-expr* nil
  "Non-NIL while lowering unevaluated operand of sizeof(expr) so 128-bit checks do not reject sizeof(x).")

(defun mini-type-128-kind (mty)
  "Return :i128, :u128, or :f128 if MTY directly uses a 128-bit scalar/array type, else NIL."
  (cond
    ((not (consp mty)) nil)
    ((member (car mty) '(:i128 :u128 :f128) :test #'eq) (car mty))
    ((eq (car mty) :array) (mini-type-128-kind (second mty)))
    (t nil)))

(defun check-no-128-mini-type (mty &optional context)
  "Signal a loud compile-time error if MTY uses an unsupported 128-bit type (:i128/:u128/:f128)."
  (let ((k (mini-type-128-kind mty)))
    (when k
      (error "CANTO: 128-bit type ~A is not supported~@[ (~A)~]"
             (case k
               (:i128 "__int128")
               (:u128 "unsigned __int128")
               (:f128 "_Float128")
               (otherwise k))
             context))))

(defun lookup-local-ctype (raw-name)
  "Look up RAW-NAME in the lexical *c-local-ctypes* stack."
  (dolist (frame *c-local-ctypes* nil)
    (multiple-value-bind (val found) (gethash raw-name frame)
      (when found (return val)))))

(defun c-expr-ctype (expr env-stack cstate)
  "Resolve the Vacietis c-type of a C AST expression EXPR (best-effort for volatile & 128-bit checks)."
  (when (consp expr)
    (case (car expr)
      (:var
       (let ((raw (second expr)))
         (or (lookup-local-ctype raw)
             (let ((renamed (lookup-rename raw env-stack)))
               (or (gethash renamed (vacietis:compiler-state-var-types cstate))
                   (gethash raw (vacietis:compiler-state-var-types cstate)))))))
      (:cast (second expr))
      (:va-arg (second expr))
      (:compound-lit (second expr))
      (:deref
       (let ((pt (c-expr-ctype (second expr) env-stack cstate)))
         (cond
           ((vacietis:pointer-to-p pt) (vacietis:pointer-to-type pt))
           ((vacietis:array-type-p pt) (vacietis:array-type-element-type pt))
           (t nil))))
      (:index
       (let ((bt (c-expr-ctype (second expr) env-stack cstate)))
         (cond
           ((vacietis:pointer-to-p bt) (vacietis:pointer-to-type bt))
           ((vacietis:array-type-p bt) (vacietis:array-type-element-type bt))
           (t
            (let ((it (c-expr-ctype (third expr) env-stack cstate)))
              (cond
                ((vacietis:pointer-to-p it) (vacietis:pointer-to-type it))
                ((vacietis:array-type-p it) (vacietis:array-type-element-type it))
                (t nil)))))))
      (:field-val
       (let ((st (c-expr-ctype (second expr) env-stack cstate)))
         (when (or (vacietis:struct-type-p st) (vacietis:union-type-p st))
           (multiple-value-bind (off fty)
               (vacietis::struct-member-offset-and-type st (third expr))
             (declare (ignore off))
             (if (and fty (vacietis:c-type-volatile-p st) (not (vacietis:c-type-volatile-p fty)))
                 (let ((copy (copy-structure fty)))
                   (setf (vacietis:c-type-volatile-p copy) t)
                   copy)
                 fty)))))
      (:field-ptr
       (let* ((pt (c-expr-ctype (second expr) env-stack cstate))
              (st (when (vacietis:pointer-to-p pt) (vacietis:pointer-to-type pt))))
         (when (or (vacietis:struct-type-p st) (vacietis:union-type-p st))
           (multiple-value-bind (off fty)
               (vacietis::struct-member-offset-and-type st (third expr))
             (declare (ignore off))
             (if (and fty (vacietis:c-type-volatile-p st) (not (vacietis:c-type-volatile-p fty)))
                 (let ((copy (copy-structure fty)))
                   (setf (vacietis:c-type-volatile-p copy) t)
                   copy)
                 fty)))))
      (:call
       (let ((callee (second expr)))
         (when (and (consp callee) (eq (car callee) :var))
           (let ((sig (gethash (second callee) (vacietis:compiler-state-fn-sigs cstate))))
             (when sig (car sig))))))
      (otherwise nil))))

(defun maybe-wrap-volatile (lowered expr env-stack cstate)
  "Wrap LOWERED lvalue expression in mini-volatile if its C type is volatile-qualified;
also reject evaluated uses of 128-bit types."
  (let ((cty (c-expr-ctype expr env-stack cstate)))
    (when (and cty (not *in-unevaluated-expr*)
               (vacietis:prim-type-p cty)
               (member (vacietis:prim-type-kind cty) '(:i128 :u128 :f128) :test #'eq))
      (check-no-128-mini-type (list (vacietis:prim-type-kind cty)) "in expression"))
    (if (and cty (vacietis:c-type-volatile-p cty))
        `(canto.mini::mini-volatile ,lowered)
        lowered)))

(defun emit-anon-static-global (prefix mty minit)
  "Emit a fresh anonymous static mini-global and return its symbol name."
  (let ((gname (format nil "__~A_~D" prefix (incf *extra-global-idx*))))
    (push `(canto.mini::mini-global ,gname ,mty ,minit t nil) *extra-globals*)
    gname))

(defun wstr-to-codepoints (text)
  "Convert Lisp Unicode string TEXT into a NUL-terminated list of 32-bit wchar_t codepoints."
  (append (loop for ch across text collect (char-code ch)) (list 0)))

(defun consume-global-init-items (items ty cstate &key (already-braced nil))
  "C99 §6.7.9 brace-elision consumer for global aggregate initializers.
When ALREADY-BRACED is true, ITEMS are the elements inside an already-unwrapped `{ ... }`
for TY itself (so a leading `:init-list` belongs to TY's first child, not TY itself).
Returns (values lowered-val remaining-items)."
  (let ((rty (vacietis::resolve-named-aggregate ty)))
    (cond
      ((null items) (values :zero nil))
      ;; Braced sub-initializer or compound literal for a child aggregate consumes 1 item directly
      ((and (not already-braced)
            (consp (car items))
            (or (eq (caar items) :init-list)
                (and (eq (caar items) :compound-lit)
                     (or (vacietis:struct-type-p rty)
                         (vacietis:union-type-p rty)
                         (vacietis:array-type-p rty)))))
       (values (lower-global-init (car items) rty cstate) (cdr items)))
      ;; String / wide-string literal initializing an array consumes 1 item
      ((and (not already-braced)
            (vacietis:array-type-p rty)
            (consp (car items))
            (member (caar items) '(:str :wstr)))
       (values (lower-global-init (car items) rty cstate) (cdr items)))
      ;; Struct: consume each non-zero-width, non-unnamed-bitfield slot in order
      ((vacietis:struct-type-p rty)
       (let ((slots (remove-if (lambda (sl) (eql (vacietis::slot-bit-width sl) 0))
                               (vacietis:struct-type-slots rty)))
             (rem items)
             (vals '()))
         (dolist (sl slots)
           (if (and (null (vacietis::slot-name sl)) (vacietis::slot-bit-width sl))
               (push :zero vals)
               (if rem
                   (multiple-value-bind (v next-rem)
                       (consume-global-init-items rem (vacietis::slot-type sl) cstate)
                     (push v vals)
                     (setf rem next-rem))
                   (push :zero vals))))
         (values `(:init-list ,(nreverse vals)) rem)))
      ;; Union: consume for first slot
      ((vacietis:union-type-p rty)
       (let ((sl0 (first (remove-if (lambda (sl) (eql (vacietis::slot-bit-width sl) 0))
                                    (vacietis:union-type-slots rty)))))
         (if sl0
             (multiple-value-bind (v next-rem)
                 (consume-global-init-items items (vacietis::slot-type sl0) cstate)
               (values `(:union-init ,(vacietis::slot-name sl0) ,v) next-rem))
             (values (lower-global-init (car items) nil cstate) (cdr items)))))
      ;; Array: consume N elements (or until items exhausted if unsized)
      ((vacietis:array-type-p rty)
       (let* ((dims (vacietis:array-type-dimensions rty))
              (cap  (first dims))
              (ety  (if (cdr dims)
                        (vacietis:make-array-type :element-type (vacietis:array-type-element-type rty)
                                                  :dimensions (cdr dims))
                        (vacietis:array-type-element-type rty)))
              (rem  items)
              (vals '()))
         (if cap
             (dotimes (_ cap)
               (if rem
                   (multiple-value-bind (v next-rem)
                       (consume-global-init-items rem ety cstate)
                     (push v vals)
                     (setf rem next-rem))
                   (push :zero vals)))
             (loop while rem
                   do (multiple-value-bind (v next-rem)
                          (consume-global-init-items rem ety cstate)
                        (push v vals)
                        (setf rem next-rem))))
         (values `(:init-list ,(nreverse vals)) rem)))
      ;; Scalar / pointer / enum
      (t
       (values (lower-global-init (car items) rty cstate) (cdr items))))))

(defun lower-global-addr-offset (inner cstate)
  "Resolve constant address expressions (&var, &arr[i], &s.field, &arr[i].field) to
(values sym-name byte-offset c-type) or (values nil 0 nil)."
  (cond
    ((not (consp inner)) (values nil 0 nil))
    ((eq (car inner) :var)
     (let* ((gname (second inner))
            (gty   (gethash gname (vacietis:compiler-state-var-types cstate))))
       (values gname 0 gty)))
    ((eq (car inner) :index)
     (multiple-value-bind (gname base-off bty)
         (lower-global-addr-offset (second inner) cstate)
       (if gname
           (let* ((ety (cond
                         ((vacietis:array-type-p bty) (vacietis:array-type-element-type bty))
                         ((vacietis:pointer-to-p bty) (vacietis:pointer-to-type bty))
                         (t nil)))
                  (stride (if ety (vacietis:type-size ety) 1))
                  (idx    (vacietis::eval-const-expr nil (third inner))))
             (values gname (+ base-off (* idx stride)) ety))
           (values nil 0 nil))))
    ((eq (car inner) :field-val)
     (multiple-value-bind (gname base-off bty)
         (lower-global-addr-offset (second inner) cstate)
       (if gname
           (multiple-value-bind (foff fty)
               (vacietis::struct-member-offset-and-type bty (third inner))
             (if foff
                 (values gname (+ base-off foff) fty)
                 (values nil 0 nil)))
           (values nil 0 nil))))
    (t (values nil 0 nil))))

(defun lower-global-init (init ty cstate)
  "Lower a Vacietis C initializer into CANTO MiniSurface global initializer data:
integer | (:str text) | (:sym name) | (:sym-off name bytes) | (:init-list (...)) | (:union-init fname val) | nil."
  (let ((vacietis:*compiler-state* cstate))
    (cond
      ((null init) nil)
      ((realp init) init)
      ((not (consp init)) nil)
      (t
       (case (car init)
         (:lit (second init))
         (:str `(:str ,(second init)))
         (:wstr
          (let ((rty (vacietis::resolve-named-aggregate ty))
                (cps (wstr-to-codepoints (second init))))
            (if (vacietis:array-type-p rty)
                `(:init-list ,cps)
                (let ((gname (emit-anon-static-global "wstr"
                                                      `(:array (:i32) ,(length cps))
                                                      `(:init-list ,cps))))
                  `(:sym ,gname)))))
         (:var
          (let* ((name (second init))
                 (ev   (gethash name (vacietis:compiler-state-enums cstate))))
            (if ev ev `(:sym ,name))))
         (:addr
          (let ((inner (second init)))
            (if (and (consp inner) (eq (car inner) :compound-lit))
                ;; File-scope &(T){ ... }: materialize an anonymous static global
                (let* ((cl-ty   (second inner))
                       (cl-init (third inner))
                       (cl-mty  (vacietis:c-type-to-mini-type cl-ty))
                       (cl-minit (lower-global-init cl-init cl-ty cstate))
                       (gname   (emit-anon-static-global "clit" cl-mty cl-minit)))
                  `(:sym ,gname))
                (multiple-value-bind (gname off _gty)
                    (lower-global-addr-offset inner cstate)
                  (declare (ignore _gty))
                  (cond
                    ((and gname (zerop off)) `(:sym ,gname))
                    (gname `(:sym-off ,gname ,off))
                    (t (lower-global-init inner ty cstate)))))))
         (:cast
          (lower-global-init (third init) (second init) cstate))
         (:compound-lit
          (lower-global-init (third init) (second init) cstate))
         (:init-list
          (labels ((apply-desig-path (cur-val cur-ty path raw-val)
                     (let ((rty (vacietis::resolve-named-aggregate cur-ty)))
                       (if (null path)
                           (lower-global-init raw-val rty cstate)
                           (let ((step (first path))
                                 (rest (rest path)))
                             (cond
                               ((and (eq (first step) :field) (vacietis:struct-type-p rty))
                                (let* ((slots (remove-if (lambda (sl) (eql (vacietis::slot-bit-width sl) 0))
                                                         (vacietis:struct-type-slots rty)))
                                       (n (length slots))
                                       (vec (if (and (consp cur-val) (eq (car cur-val) :init-list))
                                                (coerce (second cur-val) 'vector)
                                                (make-array n :initial-element :zero)))
                                       (idx (position (second step) slots :key #'vacietis::slot-name :test #'equal)))
                                  (when idx
                                    (setf (aref vec idx)
                                          (apply-desig-path (aref vec idx)
                                                            (vacietis::slot-type (nth idx slots))
                                                            rest raw-val)))
                                  `(:init-list ,(coerce vec 'list))))
                               ((and (eq (first step) :idx) (vacietis:array-type-p rty))
                                (let* ((ety (vacietis:array-type-element-type rty))
                                       (cap (or (first (vacietis:array-type-dimensions rty)) (1+ (second step))))
                                       (vec (if (and (consp cur-val) (eq (car cur-val) :init-list))
                                                (coerce (second cur-val) 'vector)
                                                (make-array cap :initial-element :zero)))
                                       (idx (second step)))
                                  (when (and (>= idx 0) (< idx (length vec)))
                                    (setf (aref vec idx)
                                          (apply-desig-path (aref vec idx) ety rest raw-val)))
                                  `(:init-list ,(coerce vec 'list))))
                               (t (lower-global-init raw-val rty cstate))))))))
            (let* ((raw-items (second init))
                   (resolved-ty (vacietis::resolve-named-aggregate ty))
                   (has-desig (some (lambda (it)
                                      (and (consp it)
                                           (member (car it) '(:desig-field :desig-idx :desig-path))))
                                    raw-items)))
              (cond
                ;; Pure positional aggregate initializer: use C99 §6.7.9 brace-elision consumer
                ((and (not has-desig)
                      (or (vacietis:struct-type-p resolved-ty)
                          (vacietis:union-type-p resolved-ty)
                          (vacietis:array-type-p resolved-ty)))
                 (multiple-value-bind (val _rem)
                     (consume-global-init-items raw-items resolved-ty cstate :already-braced t)
                   (declare (ignore _rem))
                   val))
                ;; Designated or positional struct initializer
                ((vacietis:struct-type-p resolved-ty)
                 (let* ((slots (remove-if (lambda (sl) (eql (vacietis::slot-bit-width sl) 0))
                                          (vacietis:struct-type-slots resolved-ty)))
                        (n     (length slots))
                        (vec   (make-array n :initial-element :zero))
                        (pos   0))
                   (dolist (it raw-items)
                     (cond
                       ((and (consp it) (eq (car it) :desig-field))
                        (let ((idx (position (second it) slots :key #'vacietis::slot-name :test #'equal)))
                          (when idx
                            (setf (aref vec idx)
                                  (lower-global-init (third it) (vacietis::slot-type (nth idx slots)) cstate))
                            (setf pos (1+ idx)))))
                       ((and (consp it) (eq (car it) :desig-path))
                        (let* ((step0 (first (second it)))
                               (idx (when (eq (first step0) :field)
                                      (position (second step0) slots :key #'vacietis::slot-name :test #'equal))))
                          (when idx
                            (setf (aref vec idx)
                                  (apply-desig-path (aref vec idx)
                                                    (vacietis::slot-type (nth idx slots))
                                                    (rest (second it)) (third it)))
                            (setf pos (1+ idx)))))
                       (t
                        ;; Skip unnamed bitfields in positional initialization (keep unnamed nested aggregates)
                        (loop while (and (< pos n)
                                         (null (vacietis::slot-name (nth pos slots)))
                                         (vacietis::slot-bit-width (nth pos slots)))
                              do (incf pos))
                        (when (< pos n)
                          (setf (aref vec pos)
                                (lower-global-init it (vacietis::slot-type (nth pos slots)) cstate))
                          (incf pos)))))
                   `(:init-list ,(coerce vec 'list))))
                ;; Designated or positional union initializer
                ((vacietis:union-type-p resolved-ty)
                 (let* ((slots (remove-if (lambda (sl) (eql (vacietis::slot-bit-width sl) 0))
                                          (vacietis:union-type-slots resolved-ty)))
                        (chosen-name nil)
                        (chosen-val  :zero))
                   (dolist (it raw-items)
                     (cond
                       ((and (consp it) (eq (car it) :desig-field))
                        (let* ((fn (second it))
                               (sl (find fn slots :key #'vacietis::slot-name :test #'equal)))
                          (if sl
                              (setf chosen-name fn
                                    chosen-val (lower-global-init (third it) (vacietis::slot-type sl) cstate))
                              ;; Check anonymous nested struct/union member of the union
                              (let ((anon-sl
                                      (find-if (lambda (s)
                                                 (and (null (vacietis::slot-name s))
                                                      (let ((st (vacietis::resolve-named-aggregate (vacietis::slot-type s))))
                                                        (and (vacietis:struct-type-p st)
                                                             (find fn (vacietis:struct-type-slots st)
                                                                   :key #'vacietis::slot-name :test #'equal)))))
                                               slots)))
                                (when anon-sl
                                  (setf chosen-name ""
                                        chosen-val (apply-desig-path
                                                    (if (equal chosen-name "") chosen-val :zero)
                                                    (vacietis::slot-type anon-sl)
                                                    (list (list :field fn))
                                                    (third it))))))))
                       ((and (consp it) (eq (car it) :desig-path))
                        (let* ((step0 (first (second it)))
                               (fn (when (eq (first step0) :field) (second step0)))
                               (sl (when fn (find fn slots :key #'vacietis::slot-name :test #'equal))))
                          (when fn
                            (setf chosen-name fn
                                  chosen-val (apply-desig-path :zero
                                                               (when sl (vacietis::slot-type sl))
                                                               (rest (second it))
                                                               (third it))))))
                       (t
                        (let ((sl0 (first slots)))
                          (setf chosen-name (when sl0 (vacietis::slot-name sl0))
                                chosen-val (lower-global-init it
                                                              (when sl0 (vacietis::slot-type sl0))
                                                              cstate))))))
                   (if chosen-name
                       `(:union-init ,chosen-name ,chosen-val)
                       `(:init-list (,chosen-val)))))
                ;; Designated or positional array initializer
                ((vacietis:array-type-p resolved-ty)
                 (let* ((ety (vacietis:array-type-element-type resolved-ty))
                        (cap (or (first (vacietis:array-type-dimensions resolved-ty))
                                 (length raw-items)))
                        (vec (make-array (max cap (length raw-items)) :initial-element :zero))
                        (pos 0))
                   (dolist (it raw-items)
                     (cond
                       ((and (consp it) (eq (car it) :desig-idx))
                        (let ((idx (second it)))
                          (when (and (>= idx 0) (< idx (length vec)))
                            (setf (aref vec idx) (lower-global-init (third it) ety cstate))
                            (setf pos (1+ idx)))))
                       ((and (consp it) (eq (car it) :desig-path))
                        (let* ((step0 (first (second it)))
                               (idx (when (eq (first step0) :idx) (second step0))))
                          (when (and idx (>= idx 0) (< idx (length vec)))
                            (setf (aref vec idx)
                                  (apply-desig-path (aref vec idx) ety (rest (second it)) (third it)))
                            (setf pos (1+ idx)))))
                       ((< pos (length vec))
                        (setf (aref vec pos) (lower-global-init it ety cstate))
                        (incf pos))))
                   `(:init-list ,(coerce vec 'list))))
                (t
                 (if (and (= (length raw-items) 1)
                          (not (or (vacietis:struct-type-p resolved-ty)
                                   (vacietis:union-type-p resolved-ty)
                                   (vacietis:array-type-p resolved-ty))))
                     ;; Superfluous braces around scalar initializer: e.g. { (1) }
                     (lower-global-init (first raw-items) resolved-ty cstate)
                     `(:init-list ,(mapcar (lambda (el) (or (lower-global-init el nil cstate) :zero))
                                           raw-items))))))))
         ((:unary :binop :ternary :land :lor :sizeof-type :sizeof-expr)
          (vacietis::eval-const-expr nil init))
         (otherwise nil))))))

;;; ===========================================================================
;;; 2. Expression & Statement Lowering (Vacietis C AST -> CANTO MiniSurface)
;;; ===========================================================================

(defparameter *compound-op-map*
  '(("+=" . :add) ("-=" . :sub) ("*=" . :mul) ("/=" . :div) ("%=" . :mod)
    ("<<=" . :shl) (">>=" . :shr) ("&=" . :and) ("^=" . :xor) ("|=" . :or)))

(defun lookup-rename (name env-stack)
  (dolist (frame env-stack name)
    (let ((hit (gethash name frame)))
      (when hit (return hit)))))

(defun alloc-fresh-local-name (base used-names)
  (if (gethash base used-names)
      (loop for k from 1
            for cand = (format nil "~A__~D" base k)
            unless (gethash cand used-names)
              do (setf (gethash cand used-names) t)
                 (return cand))
      (progn
        (setf (gethash base used-names) t)
        base)))

(defun lookup-vla-info (raw-name)
  (dolist (frame *vla-env-stack* nil)
    (multiple-value-bind (val present-p) (gethash raw-name frame)
      (when present-p
        (return (if (and (consp val) (eq (car val) :vla)) val nil))))))

(defun unwind-index-chain (expr)
  "Unwind nested (:index (:index base i0) i1) into (values base (list i0 i1))."
  (let ((idxs '())
        (cur expr))
    (loop while (and (consp cur) (eq (car cur) :index))
          do (push (third cur) idxs)
             (setf cur (second cur)))
    (values cur idxs)))

(defun collect-labels-in-stmts (stmts)
  "Collect all (:label name) strings defined anywhere inside STMTS into a hash table."
  (let ((ht (make-hash-table :test #'equal)))
    (labels ((walk (ss)
               (dolist (st ss)
                 (when (consp st)
                   (case (car st)
                     (:label (setf (gethash (second st) ht) t))
                     (:block (walk (second st)))
                     (:if (walk (third st))
                          (when (fourth st) (walk (fourth st))))
                     (:while (walk (third st)))
                     (:do-while (walk (second st)))
                     (:for (walk (second st)) (walk (fifth st)))
                     (:switch (walk (third st)))
                     (:canto-voice
                      (let ((inner (second st)))
                        (if (and (consp inner) (eq (car inner) :block))
                            (walk (second inner))
                            (walk (list inner))))))))))
      (walk stmts))
    ht))

(defun vla-outermost-sp-for-exit (exit-kind &optional goto-target)
  "Return the saved-%rsp variable name of the outermost VLA scope exited by EXIT-KIND
(:break, :continue, :goto, or :return), or NIL if no VLA scope is exited."
  (let ((outermost nil))
    (dolist (entry *vla-scope-stack* outermost)
      (ecase exit-kind
        (:break
         (when (member (car entry) '(:loop :switch) :test #'eq)
           (return outermost))
         (when (eq (car entry) :block)
           (setf outermost (second entry))))
        (:continue
         (when (eq (car entry) :loop)
           (return outermost))
         (when (eq (car entry) :block)
           (setf outermost (second entry))))
        (:goto
         (when (eq (car entry) :block)
           (if (and goto-target (gethash goto-target (third entry)))
               (return outermost)
               (setf outermost (second entry)))))
        (:return
         (when (eq (car entry) :block)
           (setf outermost (second entry))))))))

(defun lower-c-expr (expr env-stack cstate)
  "Lower a Vacietis C expression into a CANTO MiniSurface expression."
  (cond
    ((null expr) '(canto.mini::mini-lit 0))
    ((realp expr) `(canto.mini::mini-lit ,expr))
    ((not (consp expr)) '(canto.mini::mini-lit 0))
    (t
     (ecase (car expr)
       (:lit (if (third expr)
                 `(canto.mini::mini-lit ,(second expr) (,(third expr)))
                 `(canto.mini::mini-lit ,(second expr))))
       (:str `(canto.mini::mini-str ,(second expr)))
       (:wstr
        (let* ((cps (wstr-to-codepoints (second expr)))
               (gname (emit-anon-static-global "wstr"
                                               `(:array (:i32) ,(length cps))
                                               `(:init-list ,cps))))
          `(canto.mini::mini-var ,gname)))
       (:var
        (let ((rname (lookup-rename (second expr) env-stack)))
          (maybe-wrap-volatile `(canto.mini::mini-var ,rname) expr env-stack cstate)))
       (:cast
        (let ((mty (vacietis:c-type-to-mini-type (second expr))))
          (unless *in-unevaluated-expr*
            (check-no-128-mini-type mty "in cast"))
          `(canto.mini::mini-cast ,mty
                                  ,(lower-c-expr (third expr) env-stack cstate))))
       (:va-arg
        (let ((mty (vacietis:c-type-to-mini-type (second expr))))
          (unless *in-unevaluated-expr*
            (check-no-128-mini-type mty "in va_arg"))
          `(canto.mini::mini-va-arg ,mty
                                    ,(lower-c-expr (third expr) env-stack cstate))))
       (:sizeof-type
        `(canto.mini::mini-sizeof ,(vacietis:c-type-to-mini-type (second expr))))
       (:sizeof-expr
        (let ((*in-unevaluated-expr* t))
          (multiple-value-bind (base idx-exprs) (unwind-index-chain (second expr))
            (let ((vla (when (and (consp base) (eq (car base) :var))
                         (lookup-vla-info (second base)))))
              (if vla
                  (let* ((elem-sz    (fourth vla))
                         (bytes-vars (sixth vla))
                         (k          (length idx-exprs)))
                    (cond
                      ((< k (length bytes-vars))
                       `(canto.mini::mini-var ,(nth k bytes-vars)))
                      ((= k (length bytes-vars))
                       `(canto.mini::mini-lit ,elem-sz (:u64)))
                      (t
                       `(canto.mini::mini-sizeof-expr ,(lower-c-expr (second expr) env-stack cstate)))))
                  `(canto.mini::mini-sizeof-expr ,(lower-c-expr (second expr) env-stack cstate)))))))
       (:addr
        `(canto.mini::mini-addr ,(lower-c-expr (second expr) env-stack cstate)))
       (:deref
        (maybe-wrap-volatile
         `(canto.mini::mini-deref ,(lower-c-expr (second expr) env-stack cstate))
         expr env-stack cstate))
       (:index
        (maybe-wrap-volatile
         (multiple-value-bind (base idx-exprs) (unwind-index-chain expr)
           (let ((vla (when (and (consp base) (eq (car base) :var))
                        (lookup-vla-info (second base)))))
             (if vla
                 (let* ((final-name (second vla))
                        (dim-vars   (fifth vla))
                        (rank       (length dim-vars))
                        (k          (length idx-exprs))
                        (m          (min k rank))
                        (lidxs      (loop for ix in (subseq idx-exprs 0 m)
                                          collect `(canto.mini::mini-cast (:i64)
                                                                          ,(lower-c-expr ix env-stack cstate))))
                        (flat       (first lidxs)))
                   (loop for j from 1 below rank do
                     (setf flat `(canto.mini::mini-binop :mul ,flat
                                   (canto.mini::mini-cast (:i64) (canto.mini::mini-var ,(nth j dim-vars)))))
                     (when (< j m)
                       (setf flat `(canto.mini::mini-binop :add ,flat ,(nth j lidxs)))))
                   (cond
                     ((< k rank)
                      ;; Partial indexing of multidimensional VLA decays to pointer to row
                      `(canto.mini::mini-binop :add (canto.mini::mini-var ,final-name) ,flat))
                     ((= k rank)
                      `(canto.mini::mini-index (canto.mini::mini-var ,final-name) ,flat))
                     (t
                      (let ((res `(canto.mini::mini-index (canto.mini::mini-var ,final-name) ,flat)))
                        (dolist (extra (subseq idx-exprs rank) res)
                          (setf res `(canto.mini::mini-index ,res ,(lower-c-expr extra env-stack cstate))))))))
                 `(canto.mini::mini-index ,(lower-c-expr (second expr) env-stack cstate)
                                          ,(lower-c-expr (third expr) env-stack cstate)))))
         expr env-stack cstate))
       (:field-ptr
        (maybe-wrap-volatile
         `(canto.mini::mini-field-ptr ,(lower-c-expr (second expr) env-stack cstate)
                                      ,(third expr))
         expr env-stack cstate))
       (:field-val
        (maybe-wrap-volatile
         `(canto.mini::mini-field-val ,(lower-c-expr (second expr) env-stack cstate)
                                      ,(third expr))
         expr env-stack cstate))
       (:call
        (let ((callee (second expr))
              (args   (mapcar (lambda (a) (lower-c-expr a env-stack cstate)) (third expr))))
          (if (and (consp callee) (eq (car callee) :var))
              (let ((raw-fn (second callee)))
                (cond
                  ((string= raw-fn "__builtin_bswap16")
                   (let ((x (first args)))
                     `(canto.mini::mini-binop :or
                       (canto.mini::mini-binop :shl (canto.mini::mini-binop :and ,x (canto.mini::mini-lit 255)) (canto.mini::mini-lit 8))
                       (canto.mini::mini-binop :and (canto.mini::mini-binop :shr ,x (canto.mini::mini-lit 8)) (canto.mini::mini-lit 255)))))
                  ((string= raw-fn "__builtin_bswap32")
                   (let ((x (first args)))
                     `(canto.mini::mini-binop :or
                       (canto.mini::mini-binop :or
                        (canto.mini::mini-binop :shl (canto.mini::mini-binop :and ,x (canto.mini::mini-lit 255)) (canto.mini::mini-lit 24))
                        (canto.mini::mini-binop :shl (canto.mini::mini-binop :and ,x (canto.mini::mini-lit 65280)) (canto.mini::mini-lit 8)))
                       (canto.mini::mini-binop :or
                        (canto.mini::mini-binop :and (canto.mini::mini-binop :shr ,x (canto.mini::mini-lit 8)) (canto.mini::mini-lit 65280))
                        (canto.mini::mini-binop :and (canto.mini::mini-binop :shr ,x (canto.mini::mini-lit 24)) (canto.mini::mini-lit 255))))))
                  ((string= raw-fn "__builtin_bswap64")
                   `(canto.mini::mini-unary :bswap64 ,(first args)))
                  ((string= raw-fn "__builtin_va_start")
                   `(canto.mini::mini-va-start ,(first args)))
                  ((string= raw-fn "__builtin_va_copy")
                   `(canto.mini::mini-va-copy ,(first args) ,(second args)))
                  ((or (string= raw-fn "__builtin_huge_val")
                       (string= raw-fn "__builtin_inf"))
                   '(canto.mini::mini-binop :div (canto.mini::mini-lit 1.0d0) (canto.mini::mini-lit 0.0d0)))
                  ((or (string= raw-fn "__builtin_huge_valf")
                       (string= raw-fn "__builtin_inff"))
                   '(canto.mini::mini-binop :div (canto.mini::mini-lit 1.0f0) (canto.mini::mini-lit 0.0f0)))
                  ((string= raw-fn "__builtin_nan")
                   '(canto.mini::mini-binop :div (canto.mini::mini-lit 0.0d0) (canto.mini::mini-lit 0.0d0)))
                  ((string= raw-fn "__builtin_nanf")
                   '(canto.mini::mini-binop :div (canto.mini::mini-lit 0.0f0) (canto.mini::mini-lit 0.0f0)))
                  ((string= raw-fn "__builtin_va_end")
                   '(canto.mini::mini-lit 0))
                  ((string= raw-fn "__builtin_expect")
                   (or (first args) '(canto.mini::mini-lit 0)))
                  ((string= raw-fn "__builtin_unreachable")
                   '(canto.mini::mini-call "abort" ()))
                  ((or (string= raw-fn "__builtin_alloca") (string= raw-fn "alloca"))
                   `(canto.mini::mini-alloca ,(or (first args) '(canto.mini::mini-lit 0 (:i64)))))
                  ((and (> (length raw-fn) 10) (string= (subseq raw-fn 0 10) "__builtin_"))
                   (let ((libc-fn (subseq raw-fn 10)))
                     (if (member libc-fn
                                 '("memcpy" "memmove" "memset" "memcmp" "memchr"
                                   "strlen" "strnlen" "strcpy" "strncpy" "strcat" "strncat"
                                   "strcmp" "strncmp" "strchr" "strrchr" "strstr" "strspn" "strcspn"
                                   "strdup" "strndup"
                                   "printf" "fprintf" "sprintf" "snprintf" "vprintf" "vfprintf" "vsprintf" "vsnprintf"
                                   "puts" "putchar" "fputs" "fputc" "fwrite" "abort" "exit" "alloca"
                                   "abs" "labs" "llabs" "fabs" "fabsf" "sqrt" "sqrtf"
                                   "sin" "sinf" "cos" "cosf" "tan" "tanf" "asin" "asinf" "acos" "acosf"
                                   "atan" "atanf" "atan2" "atan2f" "exp" "expf" "log" "logf" "log10" "log10f"
                                   "pow" "powf" "floor" "floorf" "ceil" "ceilf" "round" "roundf"
                                   "trunc" "truncf" "fmod" "fmodf" "ldexp" "ldexpf" "frexp" "frexpf"
                                   "copysign" "copysignf" "isnan" "isinf" "isfinite" "signbit")
                                 :test #'string=)
                         `(canto.mini::mini-call ,libc-fn ,args)
                         (error "CANTO C frontend: unsupported compiler builtin '~A'" raw-fn))))
                  (t
                   (let ((rname (lookup-rename raw-fn env-stack)))
                     `(canto.mini::mini-call ,rname ,args)))))
              `(canto.mini::mini-call-indirect ,(lower-c-expr callee env-stack cstate) ,args))))
       (:land
        `(canto.mini::mini-land ,(lower-c-expr (second expr) env-stack cstate)
                                ,(lower-c-expr (third expr) env-stack cstate)))
       (:lor
        `(canto.mini::mini-lor ,(lower-c-expr (second expr) env-stack cstate)
                               ,(lower-c-expr (third expr) env-stack cstate)))
       (:ternary
        `(canto.mini::mini-ternary ,(lower-c-expr (second expr) env-stack cstate)
                                   ,(lower-c-expr (third expr) env-stack cstate)
                                   ,(lower-c-expr (fourth expr) env-stack cstate)))
       (:comma
        `(canto.mini::mini-comma ,(lower-c-expr (second expr) env-stack cstate)
                                 ,(lower-c-expr (third expr) env-stack cstate)))
       (:unary
        `(canto.mini::mini-unary ,(second expr)
                                 ,(lower-c-expr (third expr) env-stack cstate)))
       (:pre-inc
        `(canto.mini::mini-pre-inc ,(second expr)
                                   ,(lower-c-expr (third expr) env-stack cstate)))
       (:post-inc
        `(canto.mini::mini-post-inc ,(second expr)
                                    ,(lower-c-expr (third expr) env-stack cstate)))
       (:assign
        `(canto.mini::mini-assign ,(lower-c-expr (second expr) env-stack cstate)
                                  ,(lower-c-expr (third expr) env-stack cstate)))
       (:compound-assign
        (let ((bop (or (cdr (assoc (second expr) *compound-op-map* :test #'string=)) :add)))
          `(canto.mini::mini-compound-assign ,bop
                                             ,(lower-c-expr (third expr) env-stack cstate)
                                             ,(lower-c-expr (fourth expr) env-stack cstate))))
       (:binop
        `(canto.mini::mini-binop ,(second expr)
                                 ,(lower-c-expr (third expr) env-stack cstate)
                                 ,(lower-c-expr (fourth expr) env-stack cstate)))
       (:init-list
        `(canto.mini::mini-init-list
          ,(mapcar (lambda (el)
                     (cond
                       ((and (consp el) (eq (car el) :desig-field))
                        `(canto.mini::mini-desig-field ,(second el) ,(lower-c-expr (third el) env-stack cstate)))
                       ((and (consp el) (eq (car el) :desig-idx))
                        `(canto.mini::mini-desig-idx ,(second el) ,(lower-c-expr (third el) env-stack cstate)))
                       ((and (consp el) (eq (car el) :desig-path))
                        `(canto.mini::mini-desig-path ,(second el) ,(lower-c-expr (third el) env-stack cstate)))
                       (t (lower-c-expr el env-stack cstate))))
                   (second expr))))
       (:compound-lit
        (let ((mty (vacietis:c-type-to-mini-type (second expr))))
          (unless *in-unevaluated-expr*
            (check-no-128-mini-type mty "in compound literal"))
          `(canto.mini::mini-compound-lit ,mty
                                          ,(lower-c-expr (third expr) env-stack cstate))))
       (:stmt-expr
        `(canto.mini::mini-stmt-expr
          ,(lower-c-stmts (second expr) env-stack
                          (or *fn-used-names* (make-hash-table :test #'equal))
                          cstate)))))))

(defun lower-c-stmts (stmts env-stack used-names cstate)
  "Lower a list of Vacietis C statements into CANTO MiniSurface statements,
alpha-renaming shadowed block-local variables so flat function slots never collide."
  (let* ((cur-frame       (make-hash-table :test #'equal))
         (cur-ctype-frame (make-hash-table :test #'equal))
         (cur-vla-frame   (make-hash-table :test #'equal))
         (*c-local-ctypes* (cons cur-ctype-frame *c-local-ctypes*))
         (*vla-env-stack* (cons cur-vla-frame *vla-env-stack*))
         (saved-vla-scopes *vla-scope-stack*)
         (block-sp-var    nil)
         (out             '()))
    (push cur-frame env-stack)
    (unwind-protect
      (progn
        (dolist (st stmts)
          (when (consp st)
            (ecase (car st)
              (:static-alias
               ;; Map local static variable name to its file-scope mangled global name
               (setf (gethash (second st) cur-frame) (third st))
               (setf (gethash (second st) cur-vla-frame) :non-vla))
              (:let
               (let* ((raw-name  (second st))
                      (cty       (third st))
                      (init      (fourth st))
                      (align-req (fifth st))
                      (vol-p     (and (vacietis:c-type-p cty) (vacietis:c-type-volatile-p cty)))
                      (vla-p     (and (vacietis:array-type-p cty)
                                      (some (lambda (d) (and (consp d) (eq (car d) :vla-dim)))
                                            (vacietis:array-type-dimensions cty)))))
                 (if vla-p
                     (let* ((elem-cty (vacietis:array-type-element-type cty))
                            (elem-mty (vacietis:c-type-to-mini-type elem-cty))
                            (elem-sz  (max 1 (vacietis:type-size elem-cty)))
                            (mty      `(:ptr ,elem-mty))
                            (dims     (vacietis:array-type-dimensions cty))
                            (dim-vars '()))
                       (check-no-128-mini-type elem-mty (format nil "VLA ~A" raw-name))
                       ;; Save %rsp before the first VLA in this block
                       (unless block-sp-var
                         (setf block-sp-var (alloc-fresh-local-name "__vla_sp" used-names))
                         (when *fn-var-types*
                           (setf (gethash block-sp-var *fn-var-types*) '(:ptr (:void))))
                         (push `(canto.mini::mini-let ,block-sp-var (:ptr (:void)) (canto.mini::mini-stacksave)) out)
                         (push (list :block block-sp-var (collect-labels-in-stmts stmts)) *vla-scope-stack*))
                       ;; Evaluate each dimension expression once into a :u64 temp
                       (dolist (d dims)
                         (let* ((dv (alloc-fresh-local-name "__vla_dim" used-names))
                                (dexpr (cond
                                         ((and (consp d) (eq (car d) :vla-dim))
                                          `(canto.mini::mini-cast (:u64)
                                                                  ,(lower-c-expr (second d) env-stack cstate)))
                                         ((integerp d)
                                          `(canto.mini::mini-lit ,d (:u64)))
                                         (t
                                          '(canto.mini::mini-lit 1 (:u64))))))
                           (when *fn-var-types* (setf (gethash dv *fn-var-types*) '(:u64)))
                           (push `(canto.mini::mini-let ,dv (:u64) ,dexpr) out)
                           (push dv dim-vars)))
                       (setf dim-vars (nreverse dim-vars))
                       ;; Compute trailing byte-size temps from innermost to outermost
                       (let* ((rank (length dim-vars))
                              (bytes-arr (make-array rank :initial-element nil)))
                         (loop for idx from (1- rank) downto 0 do
                           (let* ((bv (alloc-fresh-local-name "__vla_sz" used-names))
                                  (rhs (if (= idx (1- rank))
                                           `(canto.mini::mini-binop :mul
                                              (canto.mini::mini-var ,(nth idx dim-vars))
                                              (canto.mini::mini-lit ,elem-sz (:u64)))
                                           `(canto.mini::mini-binop :mul
                                              (canto.mini::mini-var ,(nth idx dim-vars))
                                              (canto.mini::mini-var ,(aref bytes-arr (1+ idx)))))))
                             (when *fn-var-types* (setf (gethash bv *fn-var-types*) '(:u64)))
                             (push `(canto.mini::mini-let ,bv (:u64) ,rhs) out)
                             (setf (aref bytes-arr idx) bv)))
                         (let* ((bytes-vars (coerce bytes-arr 'list))
                                (final-name (alloc-fresh-local-name raw-name used-names))
                                (minit `(canto.mini::mini-cast ,mty
                                          (canto.mini::mini-alloca
                                            (canto.mini::mini-var ,(first bytes-vars))))))
                           (setf (gethash raw-name cur-frame) final-name)
                           (setf (gethash raw-name cur-ctype-frame) cty)
                           (setf (gethash raw-name cur-vla-frame)
                                 (list :vla final-name elem-mty elem-sz dim-vars bytes-vars))
                           (when *fn-var-types*
                             (setf (gethash final-name *fn-var-types*) mty))
                           (push `(canto.mini::mini-let ,final-name ,mty ,minit) out))))
                     (let* ((mty   (vacietis:c-type-to-mini-type cty))
                            ;; Lower initializer BEFORE binding the new variable in cur-frame
                            ;; (handles `int x = x + 1;` shadowing cleanly!)
                            (minit (progn
                                     (check-no-128-mini-type mty (format nil "local variable ~A" raw-name))
                                     (cond
                                       ((null init) nil)
                                       ((and (consp init) (eq (car init) :wstr) (vacietis:array-type-p cty))
                                        `(canto.mini::mini-init-list
                                          ,(mapcar (lambda (cp) `(canto.mini::mini-lit ,cp (:i32)))
                                                   (wstr-to-codepoints (second init)))))
                                       (t (lower-c-expr init env-stack cstate)))))
                            (final-name (alloc-fresh-local-name raw-name used-names)))
                       (setf (gethash raw-name cur-frame) final-name)
                       (setf (gethash raw-name cur-ctype-frame) cty)
                       (setf (gethash raw-name cur-vla-frame) :non-vla)
                       (when *fn-var-types*
                         (setf (gethash final-name *fn-var-types*) mty))
                       (push (if (or align-req vol-p)
                                 `(canto.mini::mini-let ,final-name ,mty ,minit ,align-req ,vol-p)
                                 `(canto.mini::mini-let ,final-name ,mty ,minit))
                             out)))))
              (:block
               (push `(canto.mini::mini-block
                       ,(lower-c-stmts (second st) env-stack used-names cstate))
                     out))
              (:expr-stmt
               (push `(canto.mini::mini-expr-stmt ,(lower-c-expr (second st) env-stack cstate)) out))
              (:if
               (push `(canto.mini::mini-if
                       ,(lower-c-expr (second st) env-stack cstate)
                       ,(lower-c-stmts (third st) env-stack used-names cstate)
                       ,(when (fourth st)
                          (lower-c-stmts (fourth st) env-stack used-names cstate)))
                     out))
              (:while
               (let* ((mcond (lower-c-expr (second st) env-stack cstate))
                      (mbody (let ((*vla-scope-stack* (cons '(:loop) *vla-scope-stack*)))
                               (lower-c-stmts (third st) env-stack used-names cstate)))
                      (hint  (fourth st))
                      (dswp  (when (and *auto-dswp-enabled* (null hint))
                               (outline-auto-dswp nil mcond nil mbody))))
                 (if dswp
                     (push dswp out)
                     (push `(canto.mini::mini-while ,mcond ,mbody
                                                    ,@(when hint (list hint)))
                           out))))
              (:do-while
               (let ((mbody (let ((*vla-scope-stack* (cons '(:loop) *vla-scope-stack*)))
                              (lower-c-stmts (second st) env-stack used-names cstate))))
                 (push `(canto.mini::mini-do-while
                         ,mbody
                         ,(lower-c-expr (third st) env-stack cstate))
                       out)))
              (:for
               ;; Keep for-init declarations in scope across cond, step, and body
               (let ((for-frame (make-hash-table :test #'equal))
                     (for-ctype-frame (make-hash-table :test #'equal))
                     (for-vla-frame (make-hash-table :test #'equal)))
                 (push for-frame env-stack)
                 (let ((*c-local-ctypes* (cons for-ctype-frame *c-local-ctypes*))
                       (*vla-env-stack* (cons for-vla-frame *vla-env-stack*))
                       (init-out '()))
                   (dolist (ist (second st))
                     (if (and (consp ist) (eq (car ist) :let))
                         (let* ((raw-name (second ist))
                                (cty (third ist))
                                (mty (vacietis:c-type-to-mini-type cty))
                                (align-req (fifth ist))
                                (vol-p (and (vacietis:c-type-p cty) (vacietis:c-type-volatile-p cty)))
                                (minit (progn
                                         (check-no-128-mini-type mty (format nil "for-init variable ~A" raw-name))
                                         (when (fourth ist) (lower-c-expr (fourth ist) env-stack cstate))))
                                (final-name (alloc-fresh-local-name raw-name used-names)))
                           (setf (gethash raw-name for-frame) final-name)
                           (setf (gethash raw-name for-ctype-frame) cty)
                           (setf (gethash raw-name for-vla-frame) :non-vla)
                           (when *fn-var-types*
                             (setf (gethash final-name *fn-var-types*) mty))
                           (push (if (or align-req vol-p)
                                     `(canto.mini::mini-let ,final-name ,mty ,minit ,align-req ,vol-p)
                                     `(canto.mini::mini-let ,final-name ,mty ,minit))
                                 init-out))
                         (dolist (s (lower-c-stmts (list ist) env-stack used-names cstate))
                           (push s init-out))))
                   (let* ((hints (nthcdr 5 st))
                          (canon-p (member :canon hints :test #'eq))
                          (chord-p (member :chord hints :test #'eq))
                          (mcond (when (third st) (lower-c-expr (third st) env-stack cstate)))
                          (mstep (lower-c-stmts (fourth st) env-stack used-names cstate))
                          (mbody (let ((*auto-dswp-enabled* (and *auto-dswp-enabled* (not canon-p)))
                                       (*vla-scope-stack* (cons '(:loop) *vla-scope-stack*)))
                                   (lower-c-stmts (fifth st) env-stack used-names cstate)))
                          (init-rev (nreverse init-out)))
                     (pop env-stack)
                     (multiple-value-bind (canon-outlined canon-reason)
                         (when canon-p
                           (outline-canto-canon init-rev mcond mstep mbody))
                       (let ((outlined (or canon-outlined
                                           (when (and *auto-dswp-enabled* (not chord-p))
                                             (outline-auto-dswp init-rev mcond mstep mbody)))))
                         (if outlined
                             (push outlined out)
                             (progn
                               (when canon-p
                                 (format *error-output*
                                         "[WARN] #pragma canto canon in ~A: falling back to sequential (~A)~%"
                                         (or *cur-fn-name* "<unknown>")
                                         (or canon-reason "unsupported loop form")))
                               (push `(canto.mini::mini-for ,init-rev ,mcond ,mstep ,mbody
                                                            ,@(when chord-p (list :chord)))
                                     out)))))))))
              (:canto-fugue
               (let ((*auto-dswp-enabled* nil))
                 (push (outline-canto-fugue (second st) env-stack used-names cstate) out)))
              (:canto-voice
               (let ((inner (second st)))
                 (dolist (s (lower-c-stmts (if (and (consp inner) (eq (car inner) :block))
                                               (second inner)
                                               (list inner))
                                           env-stack used-names cstate))
                   (push s out))))
              (:switch
               (let ((sbody (let ((*vla-scope-stack* (cons '(:switch) *vla-scope-stack*)))
                              (lower-c-stmts (third st) env-stack used-names cstate))))
                 (push `(canto.mini::mini-switch
                         ,(lower-c-expr (second st) env-stack cstate)
                         ,sbody)
                       out)))
              (:case     (push `(canto.mini::mini-case ,(second st)) out))
              (:default  (push '(canto.mini::mini-default) out))
              (:break
               (let ((sp (vla-outermost-sp-for-exit :break)))
                 (when sp
                   (push `(canto.mini::mini-stackrestore (canto.mini::mini-var ,sp)) out)))
               (push '(canto.mini::mini-break) out))
              (:continue
               (let ((sp (vla-outermost-sp-for-exit :continue)))
                 (when sp
                   (push `(canto.mini::mini-stackrestore (canto.mini::mini-var ,sp)) out)))
               (push '(canto.mini::mini-continue) out))
              (:label    (push `(canto.mini::mini-label ,(second st)) out))
              (:goto
               (let ((sp (vla-outermost-sp-for-exit :goto (second st))))
                 (when sp
                   (push `(canto.mini::mini-stackrestore (canto.mini::mini-var ,sp)) out)))
               (push `(canto.mini::mini-c-goto ,(second st)) out))
              (:return
               (let ((sp  (vla-outermost-sp-for-exit :return))
                     (rex (second st)))
                 (cond
                   ((and sp (null rex))
                    (push `(canto.mini::mini-stackrestore (canto.mini::mini-var ,sp)) out)
                    (push '(canto.mini::mini-return nil) out))
                   ((and sp rex *cur-fn-ret-ty*
                         (not (equal *cur-fn-ret-ty* '(:void)))
                         (not (canto.mini::type-aggregate-p *cur-fn-ret-ty*))
                         (not (canto.mini::type-f80-p *cur-fn-ret-ty*)))
                    (let ((rtmp (alloc-fresh-local-name "__vla_ret" used-names)))
                      (when *fn-var-types*
                        (setf (gethash rtmp *fn-var-types*) *cur-fn-ret-ty*))
                      (push `(canto.mini::mini-let ,rtmp ,*cur-fn-ret-ty*
                               ,(lower-c-expr rex env-stack cstate))
                            out)
                      (push `(canto.mini::mini-stackrestore (canto.mini::mini-var ,sp)) out)
                      (push `(canto.mini::mini-return (canto.mini::mini-var ,rtmp)) out)))
                   (t
                    (push `(canto.mini::mini-return
                            ,(when rex (lower-c-expr rex env-stack cstate)))
                          out))))))))
        ;; Restore %rsp on normal fallthrough out of a VLA block
        (when block-sp-var
          (unless (and out (member (caar out)
                                   '(canto.mini::mini-return canto.mini::mini-break
                                     canto.mini::mini-continue canto.mini::mini-c-goto)
                                   :test #'eq))
            (push `(canto.mini::mini-stackrestore (canto.mini::mini-var ,block-sp-var)) out)))
        (nreverse out))
      (setf *vla-scope-stack* saved-vla-scopes))))

;;; ===========================================================================
;;; 2b. Phase B Multi-Core Polyphony Outlining (#pragma canto canon / fugue)
;;; ===========================================================================

(defun ensure-polyphony-extern (name)
  "Emit a deduplicated synthetic mini-extern for the CANTO polyphony runtime."
  (unless (and *extra-extern-names* (gethash name *extra-extern-names*))
    (when *extra-extern-names*
      (setf (gethash name *extra-extern-names*) t))
    (cond
      ((string= name "__canto_canon_run")
       (push `(canto.mini::mini-extern "__canto_canon_run"
                (("fn" (:ptr (:void)))
                 ("env" (:ptr (:void)))
                 ("total" (:i64))
                 ("min_grain" (:i64)))
                (:void) nil)
             *extra-externs*))
      ((string= name "__canto_fugue_run")
       (push `(canto.mini::mini-extern "__canto_fugue_run"
                (("fns" (:ptr (:ptr (:void))))
                 ("env" (:ptr (:void)))
                 ("count" (:i64)))
                (:void) nil)
             *extra-externs*))
      ((string= name "__canto_dswp_push")
       (push `(canto.mini::mini-extern "__canto_dswp_push"
                (("q" (:ptr (:void)))
                 ("item" (:ptr (:void))))
                (:void) nil)
             *extra-externs*))
      ((string= name "__canto_dswp_run")
       (push `(canto.mini::mini-extern "__canto_dswp_run"
                (("prod_fn" (:ptr (:void)))
                 ("cons_fn" (:ptr (:void)))
                 ("env" (:ptr (:void)))
                 ("item_size" (:i64))
                 ("parallel_consumer" (:i64)))
                (:void) nil)
             *extra-externs*)))))

(defun mini-collect-inner-defs (form defs-ht)
  "Collect all alpha-renamed variable names declared by mini-let inside FORM."
  (when (consp form)
    (if (eq (car form) 'canto.mini::mini-let)
        (progn
          (setf (gethash (second form) defs-ht) t)
          (mini-collect-inner-defs (fourth form) defs-ht))
        (dolist (el form)
          (mini-collect-inner-defs el defs-ht)))))

(defun mini-lvalue-root-var (lhs)
  "Return the root variable name if LHS directly mutates a local variable or its struct fields."
  (cond
    ((not (consp lhs)) nil)
    ((eq (car lhs) 'canto.mini::mini-volatile) (mini-lvalue-root-var (second lhs)))
    ((eq (car lhs) 'canto.mini::mini-var) (second lhs))
    ((eq (car lhs) 'canto.mini::mini-field-val) (mini-lvalue-root-var (second lhs)))
    (t nil)))

(defun mini-collect-free-uses (form defs-ht refs-ht writes-ht addrs-ht)
  "Walk lowered MiniSurface FORM, populating REFS-HT, WRITES-HT, ADDRS-HT for outer locals.
Returns T if FORM contains a non-local control transfer (return or goto) that blocks outlining."
  (let ((has-escape nil))
    (labels ((walk (node)
               (when (consp node)
                 (case (car node)
                   ((canto.mini::mini-return canto.mini::mini-c-goto)
                    (setf has-escape t)
                    (dolist (el (cdr node)) (walk el)))
                   (canto.mini::mini-var
                    (let ((nm (second node)))
                      (when (and *fn-var-types*
                                 (gethash nm *fn-var-types*)
                                 (not (gethash nm defs-ht)))
                        (setf (gethash nm refs-ht) t))))
                   (canto.mini::mini-addr
                    (let ((rv (mini-lvalue-root-var (second node))))
                      (when (and rv *fn-var-types*
                                 (gethash rv *fn-var-types*)
                                 (not (gethash rv defs-ht)))
                        (setf (gethash rv refs-ht) t
                              (gethash rv writes-ht) t
                              (gethash rv addrs-ht) t)))
                    (walk (second node)))
                   ((canto.mini::mini-assign canto.mini::mini-compound-assign)
                    (let* ((lhs (if (eq (car node) 'canto.mini::mini-assign) (second node) (third node)))
                           (rv  (mini-lvalue-root-var lhs)))
                      (when (and rv *fn-var-types*
                                 (gethash rv *fn-var-types*)
                                 (not (gethash rv defs-ht)))
                        (setf (gethash rv refs-ht) t
                              (gethash rv writes-ht) t)))
                    (dolist (el (cdr node)) (walk el)))
                   ((canto.mini::mini-pre-inc canto.mini::mini-post-inc)
                    (let ((rv (mini-lvalue-root-var (third node))))
                      (when (and rv *fn-var-types*
                                 (gethash rv *fn-var-types*)
                                 (not (gethash rv defs-ht)))
                        (setf (gethash rv refs-ht) t
                              (gethash rv writes-ht) t)))
                    (walk (third node)))
                   (otherwise
                    (dolist (el node) (walk el)))))))
      (walk form)
      has-escape)))

(defun mini-rewrite-ptr-vars (form ptr-map)
  "Rewrite references to by-pointer captured locals in FORM using PTR-MAP (var -> ptr-var)."
  (cond
    ((not (consp form)) form)
    ((and (eq (car form) 'canto.mini::mini-addr)
          (consp (second form))
          (eq (car (second form)) 'canto.mini::mini-var)
          (gethash (second (second form)) ptr-map))
     `(canto.mini::mini-var ,(gethash (second (second form)) ptr-map)))
    ((and (eq (car form) 'canto.mini::mini-var)
          (gethash (second form) ptr-map))
     `(canto.mini::mini-deref (canto.mini::mini-var ,(gethash (second form) ptr-map))))
    (t
     (mapcar (lambda (el) (mini-rewrite-ptr-vars el ptr-map)) form))))

(defun mini-lit-val-p (expr val)
  (and (consp expr)
       (eq (car expr) 'canto.mini::mini-lit)
       (eql (second expr) val)))

(defun mini-unit-inc-step-p (mstep iv)
  "Return T if MSTEP is a single-statement +1 increment of induction variable IV."
  (when (and (= (length mstep) 1)
             (consp (first mstep))
             (eq (caar mstep) 'canto.mini::mini-expr-stmt))
    (let ((ex (second (first mstep))))
      (and (consp ex)
           (or (and (member (car ex) '(canto.mini::mini-post-inc canto.mini::mini-pre-inc))
                    (eq (second ex) :inc)
                    (consp (third ex))
                    (eq (car (third ex)) 'canto.mini::mini-var)
                    (string= (second (third ex)) iv))
               (and (eq (car ex) 'canto.mini::mini-compound-assign)
                    (eq (second ex) :add)
                    (consp (third ex))
                    (eq (car (third ex)) 'canto.mini::mini-var)
                    (string= (second (third ex)) iv)
                    (mini-lit-val-p (fourth ex) 1))
               (and (eq (car ex) 'canto.mini::mini-assign)
                    (consp (second ex))
                    (eq (car (second ex)) 'canto.mini::mini-var)
                    (string= (second (second ex)) iv)
                    (consp (third ex))
                    (eq (car (third ex)) 'canto.mini::mini-binop)
                    (eq (second (third ex)) :add)
                    (consp (third (third ex)))
                    (eq (car (third (third ex))) 'canto.mini::mini-var)
                    (string= (second (third (third ex))) iv)
                    (mini-lit-val-p (fourth (third ex)) 1)))))))

(defun outline-canto-canon (init-out mcond mstep mbody)
  "Outline a canonical `#pragma canto canon` 0..bound unit-step loop into a static worker
function + closure env struct dispatched through `__canto_canon_run`.
Returns a replacement MiniSurface statement, or NIL to fall back to sequential execution."
  (let ((iv nil) (iv-ty nil) (iv-is-outer nil) (init-expr nil))
    (cond
      ((and (= (length init-out) 1)
            (consp (first init-out))
            (eq (caar init-out) 'canto.mini::mini-let))
       (setf iv (second (first init-out))
             iv-ty (third (first init-out))
             init-expr (fourth (first init-out))
             iv-is-outer nil))
      ((and (= (length init-out) 1)
            (consp (first init-out))
            (eq (caar init-out) 'canto.mini::mini-expr-stmt)
            (consp (second (first init-out)))
            (eq (car (second (first init-out))) 'canto.mini::mini-assign)
            (consp (second (second (first init-out))))
            (eq (car (second (second (first init-out)))) 'canto.mini::mini-var))
       (setf iv (second (second (second (first init-out))))
             iv-ty (and *fn-var-types* (gethash iv *fn-var-types*))
             init-expr (third (second (first init-out)))
             iv-is-outer t)))
    (unless (and iv iv-ty (mini-lit-val-p init-expr 0))
      (return-from outline-canto-canon
        (values nil "loop init must start at 0")))
    (unless (and (consp mcond)
                 (eq (car mcond) 'canto.mini::mini-binop)
                 (member (second mcond) '(:lt :le))
                 (consp (third mcond))
                 (eq (car (third mcond)) 'canto.mini::mini-var)
                 (string= (second (third mcond)) iv))
      (return-from outline-canto-canon
        (values nil "loop condition must be iv < bound or iv <= bound")))
    (unless (mini-unit-inc-step-p mstep iv)
      (return-from outline-canto-canon
        (values nil "loop step must be unit increment")))
    (let* ((cmp-op (second mcond))
           (bound-expr (fourth mcond))
           (defs-ht (make-hash-table :test #'equal))
           (refs-ht (make-hash-table :test #'equal))
           (writes-ht (make-hash-table :test #'equal))
           (addrs-ht (make-hash-table :test #'equal)))
      (mini-collect-inner-defs mbody defs-ht)
      (let ((has-escape (mini-collect-free-uses mbody defs-ht refs-ht writes-ht addrs-ht))
            (has-top-break
              (labels ((top-break-p (node)
                         (when (consp node)
                           (case (car node)
                             (canto.mini::mini-break t)
                             ((canto.mini::mini-for canto.mini::mini-while
                               canto.mini::mini-do-while canto.mini::mini-switch)
                              nil)
                             (otherwise (some #'top-break-p node))))))
                (top-break-p mbody)))
            (reasons '()))
        (when has-escape (push "control-flow escape in loop body" reasons))
        (when (> (hash-table-count writes-ht) 0) (push "writes outer variable" reasons))
        (when (> (hash-table-count addrs-ht) 0) (push "takes address of outer variable" reasons))
        (when has-top-break (push "contains break" reasons))
        (when reasons
          (return-from outline-canto-canon
            (values nil (format nil "~{~A~^, ~}" (nreverse reasons))))))
      (let* ((cap-names '()))
        (maphash (lambda (nm _)
                   (declare (ignore _))
                   (unless (string= nm iv)
                     (push nm cap-names)))
                 refs-ht)
        (setf cap-names (sort cap-names #'string<))
        (let* ((id (incf *polyphony-idx*))
               (env-struct-name (format nil "__canto_env_~D" id))
               (worker-name (format nil "__canto_canon_~A_~D" (or *cur-fn-name* "fn") id))
               (parent-env-var (format nil "__canto_env_v_~D" id))
               (parent-tot-var (format nil "__canto_tot_~D" id))
               (fields
                 (if cap-names
                     (mapcar (lambda (nm)
                               (let ((mty (gethash nm *fn-var-types*)))
                                 (if (and (consp mty) (eq (car mty) :array))
                                     (list nm `(:ptr ,(second mty)))
                                     (list nm mty))))
                             cap-names)
                     (list (list "_dummy" '(:i32)))))
               (unpack-stmts
                 (mapcar (lambda (f)
                           (let ((nm (first f)) (fty (second f)))
                             `(canto.mini::mini-let ,nm ,fty
                                (canto.mini::mini-field-ptr (canto.mini::mini-var "__env") ,nm))))
                         (if cap-names fields nil)))
               (worker-body
                 `((canto.mini::mini-let "__env" (:ptr (:struct ,env-struct-name))
                     (canto.mini::mini-cast (:ptr (:struct ,env-struct-name))
                                            (canto.mini::mini-var "__env_raw")))
                   ,@unpack-stmts
                   (canto.mini::mini-for
                     ((canto.mini::mini-let ,iv ,iv-ty
                        (canto.mini::mini-cast ,iv-ty (canto.mini::mini-var "__lo"))))
                     (canto.mini::mini-binop :lt
                       (canto.mini::mini-var ,iv)
                       (canto.mini::mini-cast ,iv-ty (canto.mini::mini-var "__hi")))
                     ((canto.mini::mini-expr-stmt
                        (canto.mini::mini-post-inc :inc (canto.mini::mini-var ,iv))))
                     ,mbody)))
               (pack-stmts
                 (mapcar (lambda (nm)
                           `(canto.mini::mini-expr-stmt
                              (canto.mini::mini-assign
                                (canto.mini::mini-field-val (canto.mini::mini-var ,parent-env-var) ,nm)
                                (canto.mini::mini-var ,nm))))
                         cap-names))
               (total-expr
                 (if (eq cmp-op :le)
                     `(canto.mini::mini-binop :add
                        (canto.mini::mini-cast (:i64) ,bound-expr)
                        (canto.mini::mini-lit 1 (:i64)))
                     `(canto.mini::mini-cast (:i64) ,bound-expr))))
          (push `(canto.mini::mini-struct ,env-struct-name ,fields nil) *extra-structs*)
          (push `(canto.mini::mini-fn ,worker-name
                   (("__env_raw" (:ptr (:void))) ("__lo" (:i64)) ("__hi" (:i64)))
                   (:void)
                   ,worker-body
                   t nil)
                *extra-fns*)
          (ensure-polyphony-extern "__canto_canon_run")
          `(canto.mini::mini-block
            ((canto.mini::mini-let ,parent-env-var (:struct ,env-struct-name) nil)
             ,@pack-stmts
             (canto.mini::mini-let ,parent-tot-var (:i64) ,total-expr)
             (canto.mini::mini-expr-stmt
               (canto.mini::mini-call "__canto_canon_run"
                 ((canto.mini::mini-cast (:ptr (:void)) (canto.mini::mini-var ,worker-name))
                  (canto.mini::mini-cast (:ptr (:void))
                                         (canto.mini::mini-addr (canto.mini::mini-var ,parent-env-var)))
                  (canto.mini::mini-var ,parent-tot-var)
                  (canto.mini::mini-lit 2 (:i64)))))
             ,@(when iv-is-outer
                 `((canto.mini::mini-if
                     (canto.mini::mini-binop :gt (canto.mini::mini-var ,parent-tot-var)
                                                 (canto.mini::mini-lit 0 (:i64)))
                     ((canto.mini::mini-expr-stmt
                        (canto.mini::mini-assign (canto.mini::mini-var ,iv)
                                                 (canto.mini::mini-cast ,iv-ty
                                                                        (canto.mini::mini-var ,parent-tot-var)))))
                     ((canto.mini::mini-expr-stmt
                        (canto.mini::mini-assign (canto.mini::mini-var ,iv)
                                                 (canto.mini::mini-lit 0))))))))))))))

(defun outline-canto-fugue (raw-stmts env-stack used-names cstate)
  "Outline a `#pragma canto fugue { #pragma canto voice { ... } ... }` block into parallel
static voice functions dispatched through `__canto_fugue_run`."
  (let ((non-empty (remove-if #'null raw-stmts)))
    (unless (and (>= (length non-empty) 2)
                 (every (lambda (s) (and (consp s) (eq (car s) :canto-voice))) non-empty))
      (return-from outline-canto-fugue
        `(canto.mini::mini-block ,(lower-c-stmts raw-stmts env-stack used-names cstate))))
    (let* ((lowered-voices
             (mapcar (lambda (vs)
                       (let ((inner (second vs)))
                         (lower-c-stmts (if (and (consp inner) (eq (car inner) :block))
                                            (second inner)
                                            (list inner))
                                        env-stack used-names cstate)))
                     non-empty))
           (all-refs (make-hash-table :test #'equal))
           (all-writes (make-hash-table :test #'equal))
           (voice-refs-list '())
           (any-escape nil))
      (dolist (vb lowered-voices)
        (let ((defs-ht (make-hash-table :test #'equal))
              (refs-ht (make-hash-table :test #'equal))
              (writes-ht (make-hash-table :test #'equal))
              (addrs-ht (make-hash-table :test #'equal)))
          (mini-collect-inner-defs vb defs-ht)
          (when (mini-collect-free-uses vb defs-ht refs-ht writes-ht addrs-ht)
            (setf any-escape t))
          (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k all-refs) t)) refs-ht)
          (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k all-writes) t)) writes-ht)
          (maphash (lambda (k v) (declare (ignore v)) (setf (gethash k all-writes) t)) addrs-ht)
          (push refs-ht voice-refs-list)))
      (setf voice-refs-list (nreverse voice-refs-list))
      (when any-escape
        (return-from outline-canto-fugue
          `(canto.mini::mini-block
            ,(mapcar (lambda (vb) `(canto.mini::mini-block ,vb)) lowered-voices))))
      (let* ((cap-names '()))
        (maphash (lambda (nm _) (declare (ignore _)) (push nm cap-names)) all-refs)
        (setf cap-names (sort cap-names #'string<))
        (let* ((id (incf *polyphony-idx*))
               (env-struct-name (format nil "__canto_env_~D" id))
               (parent-env-var (format nil "__canto_env_v_~D" id))
               (parent-fns-var (format nil "__canto_fns_~D" id))
               (nvoices (length lowered-voices))
               (cap-info
                 (mapcar (lambda (nm)
                           (let ((mty (gethash nm *fn-var-types*)))
                             (cond
                               ((and (consp mty) (eq (car mty) :array))
                                (list nm :array `(:ptr ,(second mty))))
                               ((gethash nm all-writes)
                                (list nm :by-ptr `(:ptr ,mty)))
                               (t
                                (list nm :by-val mty)))))
                         cap-names))
               (fields
                 (if cap-info
                     (mapcar (lambda (ci) (list (first ci) (third ci))) cap-info)
                     (list (list "_dummy" '(:i32)))))
               (voice-fn-names '()))
          (push `(canto.mini::mini-struct ,env-struct-name ,fields nil) *extra-structs*)
          (loop for vb in lowered-voices
                for vrefs in voice-refs-list
                for k from 0
                for vfn-name = (format nil "__canto_fugue_~A_~D_v~D" (or *cur-fn-name* "fn") id k)
                do (push vfn-name voice-fn-names)
                   (let ((ptr-map (make-hash-table :test #'equal))
                         (unpack-stmts '()))
                     (dolist (ci cap-info)
                       (destructuring-bind (nm mode fty) ci
                         (when (gethash nm vrefs)
                           (if (eq mode :by-ptr)
                               (let ((pnm (format nil "__ptr_~A" nm)))
                                 (setf (gethash nm ptr-map) pnm)
                                 (push `(canto.mini::mini-let ,pnm ,fty
                                          (canto.mini::mini-field-ptr (canto.mini::mini-var "__env") ,nm))
                                       unpack-stmts))
                               (push `(canto.mini::mini-let ,nm ,fty
                                        (canto.mini::mini-field-ptr (canto.mini::mini-var "__env") ,nm))
                                     unpack-stmts)))))
                     (let* ((rewritten (if (> (hash-table-count ptr-map) 0)
                                           (mini-rewrite-ptr-vars vb ptr-map)
                                           vb))
                            (vbody
                              `((canto.mini::mini-let "__env" (:ptr (:struct ,env-struct-name))
                                  (canto.mini::mini-cast (:ptr (:struct ,env-struct-name))
                                                         (canto.mini::mini-var "__env_raw")))
                                ,@(nreverse unpack-stmts)
                                ,@rewritten)))
                       (push `(canto.mini::mini-fn ,vfn-name
                                (("__env_raw" (:ptr (:void))))
                                (:void)
                                ,vbody
                                t nil)
                             *extra-fns*))))
          (setf voice-fn-names (nreverse voice-fn-names))
          (ensure-polyphony-extern "__canto_fugue_run")
          (let ((pack-stmts
                  (mapcar (lambda (ci)
                            (destructuring-bind (nm mode fty) ci
                              (declare (ignore fty))
                              `(canto.mini::mini-expr-stmt
                                 (canto.mini::mini-assign
                                   (canto.mini::mini-field-val (canto.mini::mini-var ,parent-env-var) ,nm)
                                   ,(if (eq mode :by-ptr)
                                        `(canto.mini::mini-addr (canto.mini::mini-var ,nm))
                                        `(canto.mini::mini-var ,nm))))))
                          cap-info))
                (fn-init-stmts
                  (loop for vfn in voice-fn-names
                        for k from 0
                        collect `(canto.mini::mini-expr-stmt
                                   (canto.mini::mini-assign
                                     (canto.mini::mini-index (canto.mini::mini-var ,parent-fns-var)
                                                             (canto.mini::mini-lit ,k))
                                     (canto.mini::mini-cast (:ptr (:void))
                                                            (canto.mini::mini-var ,vfn)))))))
            `(canto.mini::mini-block
              ((canto.mini::mini-let ,parent-env-var (:struct ,env-struct-name) nil)
               ,@pack-stmts
               (canto.mini::mini-let ,parent-fns-var (:array (:ptr (:void)) ,nvoices) nil)
               ,@fn-init-stmts
               (canto.mini::mini-expr-stmt
                 (canto.mini::mini-call "__canto_fugue_run"
                   ((canto.mini::mini-var ,parent-fns-var)
                    (canto.mini::mini-cast (:ptr (:void))
                                           (canto.mini::mini-addr (canto.mini::mini-var ,parent-env-var)))
                    (canto.mini::mini-lit ,nvoices (:i64)))))))))))))

;;; ===========================================================================
;;; 2c. 100% Automatic Decoupled Software Pipelining (DSWP / PS-DSWP)
;;;     PDG Construction -> Tarjan SCC -> Topological Stage Partition -> Outlining
;;; ===========================================================================

(defstruct dswp-sinfo
  stmt
  (reads '())
  (writes '())
  (let-defs '())
  (addrs '())
  (mem-reads '())    ; list of (:field ptr field) | (:mem root) | (:global name) | (:any)
  (mem-writes '())
  (has-break nil)
  (has-continue nil)
  (has-escape nil)
  (has-call nil)
  (has-global-write nil)
  (has-loop nil)
  (ast-weight 0)
  (red-cand nil))    ; nil or (var-name bop rhs-expr) for associative integer reduction

(defun dswp-scalar-type-p (mty)
  "True if MTY is a scalar or pointer type safe to pass in a DSWP payload struct."
  (and (consp mty)
       (member (car mty) '(:i8 :u8 :i16 :u16 :i32 :u32 :i64 :u64 :f32 :f64 :ptr :bool) :test #'eq)))

(defun dswp-int-type-p (mty)
  "True if MTY is an integer type supporting exact associative reductions."
  (and (consp mty)
       (member (car mty) '(:i8 :u8 :i16 :u16 :i32 :u32 :i64 :u64) :test #'eq)))

(defun dswp-struct-ptr-type-p (mty)
  "True if MTY is (:ptr (:struct <name>)) (disjoint fields, never a union)."
  (and (consp mty) (eq (car mty) :ptr)
       (consp (second mty)) (eq (car (second mty)) :struct)))

(defun dswp-reduction-identity (bop)
  (case bop
    ((:add :xor :or) 0)
    (:mul 1)
    (:and -1)
    (otherwise 0)))

(defun dswp-mem-tag (lhs)
  "Classify a memory lvalue/rvalue expression for field-sensitive alias checking."
  (cond
    ((not (consp lhs)) nil)
    ((eq (car lhs) 'canto.mini::mini-field-ptr)
     (let ((base (second lhs))
           (fld  (third lhs)))
       (if (and (consp base) (eq (car base) 'canto.mini::mini-var))
           (list :field (second base) fld)
           '(:any))))
    ((eq (car lhs) 'canto.mini::mini-index)
     (let ((base (second lhs)))
       (if (and (consp base) (eq (car base) 'canto.mini::mini-var))
           (list :mem (second base))
           '(:any))))
    ((eq (car lhs) 'canto.mini::mini-deref)
     (let ((base (second lhs)))
       (if (and (consp base) (eq (car base) 'canto.mini::mini-var))
           (list :mem (second base))
           '(:any))))
    ((eq (car lhs) 'canto.mini::mini-volatile)
     (dswp-mem-tag (second lhs)))
    ((eq (car lhs) 'canto.mini::mini-field-val)
     (dswp-mem-tag (second lhs)))
    (t nil)))

(defun dswp-analyze-stmt (stmt loop-defs)
  "Analyze a single top-level loop statement (or condition expression) into a DSWP-SINFO."
  (let ((info (make-dswp-sinfo :stmt stmt))
        (inner-defs (make-hash-table :test #'equal)))
    (labels ((add-u (val lst) (if (member val lst :test #'equal) lst (cons val lst)))
             (walk (node in-loop)
               (when (consp node)
                 (unless (symbolp (car node))
                   (dolist (el node) (walk el in-loop))
                   (return-from walk nil))
                 (incf (dswp-sinfo-ast-weight info))
                 (case (car node)
                   ((canto.mini::mini-return canto.mini::mini-c-goto canto.mini::mini-label
                     canto.mini::mini-va-start canto.mini::mini-va-copy canto.mini::mini-va-arg
                     canto.mini::mini-alloca canto.mini::mini-stacksave canto.mini::mini-stackrestore
                     canto.mini::mini-volatile)
                    (setf (dswp-sinfo-has-escape info) t)
                    (dolist (el (cdr node)) (walk el in-loop)))
                   ((canto.mini::mini-call canto.mini::mini-call-indirect)
                    (setf (dswp-sinfo-has-call info) t)
                    (dolist (el (cdr node)) (walk el in-loop)))
                   (canto.mini::mini-break
                    (unless in-loop (setf (dswp-sinfo-has-break info) t)))
                   (canto.mini::mini-continue
                    (unless in-loop (setf (dswp-sinfo-has-continue info) t)))
                   ((canto.mini::mini-for canto.mini::mini-while canto.mini::mini-do-while)
                    (setf (dswp-sinfo-has-loop info) t)
                    (dolist (el (cdr node)) (walk el t)))
                   (canto.mini::mini-switch
                    (dolist (el (cdr node)) (walk el t)))
                   (canto.mini::mini-let
                    (let ((nm (second node)))
                      (if in-loop
                          (setf (gethash nm inner-defs) t)
                          (progn
                            (setf (dswp-sinfo-let-defs info) (add-u nm (dswp-sinfo-let-defs info)))
                            (setf (dswp-sinfo-writes info) (add-u nm (dswp-sinfo-writes info)))))
                      (walk (fourth node) in-loop)))
                   (canto.mini::mini-var
                    (let ((nm (second node)))
                      (unless (gethash nm inner-defs)
                        (if (and *fn-var-types* (gethash nm *fn-var-types*))
                            (setf (dswp-sinfo-reads info) (add-u nm (dswp-sinfo-reads info)))
                            (setf (dswp-sinfo-mem-reads info)
                                  (add-u (list :global nm) (dswp-sinfo-mem-reads info)))))))
                   (canto.mini::mini-addr
                    (let ((rv (mini-lvalue-root-var (second node))))
                      (when (and rv (not (gethash rv inner-defs)))
                        (if (and *fn-var-types* (gethash rv *fn-var-types*))
                            (progn
                              (setf (dswp-sinfo-addrs info) (add-u rv (dswp-sinfo-addrs info)))
                              (setf (dswp-sinfo-writes info) (add-u rv (dswp-sinfo-writes info))))
                            (setf (dswp-sinfo-has-global-write info) t))))
                    (walk (second node) in-loop))
                   ((canto.mini::mini-assign canto.mini::mini-compound-assign)
                    (let* ((is-comp (eq (car node) 'canto.mini::mini-compound-assign))
                           (lhs (if is-comp (third node) (second node)))
                           (rhs (if is-comp (fourth node) (third node)))
                           (rv  (mini-lvalue-root-var lhs))
                           (mtag (dswp-mem-tag lhs)))
                      (cond
                        (rv
                         (unless (gethash rv inner-defs)
                           (if (and *fn-var-types* (gethash rv *fn-var-types*))
                               (progn
                                 (setf (dswp-sinfo-writes info) (add-u rv (dswp-sinfo-writes info)))
                                 (when is-comp
                                   (setf (dswp-sinfo-reads info) (add-u rv (dswp-sinfo-reads info)))))
                               (setf (dswp-sinfo-has-global-write info) t))))
                        (mtag
                         (setf (dswp-sinfo-mem-writes info) (add-u mtag (dswp-sinfo-mem-writes info)))
                         (when is-comp
                           (setf (dswp-sinfo-mem-reads info) (add-u mtag (dswp-sinfo-mem-reads info))))
                         (case (car lhs)
                           (canto.mini::mini-field-ptr (walk (second lhs) in-loop))
                           (canto.mini::mini-index (walk (second lhs) in-loop) (walk (third lhs) in-loop))
                           (canto.mini::mini-deref (walk (second lhs) in-loop))
                           (otherwise (walk lhs in-loop))))
                        (t
                         (setf (dswp-sinfo-mem-writes info) (add-u '(:any) (dswp-sinfo-mem-writes info)))
                         (walk lhs in-loop)))
                      (walk rhs in-loop)))
                   ((canto.mini::mini-pre-inc canto.mini::mini-post-inc)
                    (let* ((lhs (third node))
                           (rv  (mini-lvalue-root-var lhs))
                           (mtag (dswp-mem-tag lhs)))
                      (cond
                        (rv
                         (unless (gethash rv inner-defs)
                           (if (and *fn-var-types* (gethash rv *fn-var-types*))
                               (progn
                                 (setf (dswp-sinfo-writes info) (add-u rv (dswp-sinfo-writes info)))
                                 (setf (dswp-sinfo-reads info) (add-u rv (dswp-sinfo-reads info))))
                               (setf (dswp-sinfo-has-global-write info) t))))
                        (mtag
                         (setf (dswp-sinfo-mem-writes info) (add-u mtag (dswp-sinfo-mem-writes info)))
                         (setf (dswp-sinfo-mem-reads info) (add-u mtag (dswp-sinfo-mem-reads info)))
                         (walk lhs in-loop))
                        (t
                         (setf (dswp-sinfo-mem-writes info) (add-u '(:any) (dswp-sinfo-mem-writes info)))
                         (walk lhs in-loop)))))
                   (canto.mini::mini-field-ptr
                    (let ((mtag (dswp-mem-tag node)))
                      (when mtag
                        (setf (dswp-sinfo-mem-reads info) (add-u mtag (dswp-sinfo-mem-reads info)))))
                    (walk (second node) in-loop))
                   ((canto.mini::mini-index canto.mini::mini-deref)
                    (let ((mtag (dswp-mem-tag node)))
                      (when mtag
                        (setf (dswp-sinfo-mem-reads info) (add-u mtag (dswp-sinfo-mem-reads info)))))
                    (dolist (el (cdr node)) (walk el in-loop)))
                   (otherwise
                    (dolist (el (cdr node)) (walk el in-loop)))))))
      (walk stmt nil)
      ;; Detect standalone associative integer reduction: `outer <op>= rhs;`
      (when (and (consp stmt)
                 (eq (car stmt) 'canto.mini::mini-expr-stmt)
                 (consp (second stmt))
                 (eq (car (second stmt)) 'canto.mini::mini-compound-assign))
        (let* ((ca  (second stmt))
               (bop (second ca))
               (lhs (third ca))
               (rhs (fourth ca)))
          (when (and (member bop '(:add :mul :and :or :xor) :test #'eq)
                     (consp lhs)
                     (eq (car lhs) 'canto.mini::mini-var))
            (let* ((vnm (second lhs))
                   (vty (and *fn-var-types* (gethash vnm *fn-var-types*))))
              (when (and vty
                         (dswp-int-type-p vty)
                         (not (gethash vnm loop-defs))
                         (let ((rhs-reads-v nil))
                           (labels ((chk (n)
                                      (when (consp n)
                                        (cond
                                          ((not (symbolp (car n)))
                                           (dolist (e n) (chk e)))
                                          ((and (eq (car n) 'canto.mini::mini-var)
                                                (string= (second n) vnm))
                                           (setf rhs-reads-v t))
                                          (t (dolist (e (cdr n)) (chk e)))))))
                             (chk rhs)
                             (not rhs-reads-v))))
                (setf (dswp-sinfo-red-cand info) (list vnm bop rhs)))))))
      info)))

(defun dswp-struct-fields-overlap-p (sname f1 f2 layouts)
  "Return T if fields F1 and F2 of struct SNAME overlap in byte or bitfield storage-unit range
(catching anonymous unions and adjacent bitfields sharing a storage unit), or if layout is unknown."
  (let ((e1 (and layouts (canto.mini::find-struct-field sname f1 layouts)))
        (e2 (and layouts (canto.mini::find-struct-field sname f2 layouts))))
    (if (and e1 e2)
        (let ((o1 (third e1))  (sz1 (fourth e1))
              (o2 (third e2))  (sz2 (fourth e2)))
          (if (and (integerp o1) (integerp sz1) (> sz1 0)
                   (integerp o2) (integerp sz2) (> sz2 0))
              (and (< o1 (+ o2 sz2))
                   (< o2 (+ o1 sz1)))
              t))
        t)))

(defun dswp-mem-tags-conflict-p (t1 t2)
  "Layout-verified, anonymous-union & bitfield-storage-unit safe alias check between two memory access tags."
  (cond
    ((or (eq (car t1) :any) (eq (car t2) :any)) t)
    ((and (eq (car t1) :global) (eq (car t2) :global))
     (string= (second t1) (second t2)))
    ((and (eq (car t1) :field) (eq (car t2) :field))
     (let ((p1 (second t1)) (f1 (third t1))
           (p2 (second t2)) (f2 (third t2)))
       (if (and (string= p1 p2)
                (not (string= f1 f2))
                *fn-var-types*
                *dswp-struct-layouts*)
           (let ((mty (gethash p1 *fn-var-types*)))
             (if (dswp-struct-ptr-type-p mty)
                 (dswp-struct-fields-overlap-p (second (second mty)) f1 f2 *dswp-struct-layouts*)
                 t))
           t)))
    (t t)))

(defun dswp-stmts-mem-conflict-p (s1 s2)
  "Return T if S1 and S2 have a potential RAW, WAR, or WAW memory dependence."
  (or (some (lambda (w) (some (lambda (r) (dswp-mem-tags-conflict-p w r)) (dswp-sinfo-mem-reads s2)))
            (dswp-sinfo-mem-writes s1))
      (some (lambda (w) (some (lambda (r) (dswp-mem-tags-conflict-p w r)) (dswp-sinfo-mem-reads s1)))
            (dswp-sinfo-mem-writes s2))
      (some (lambda (w1) (some (lambda (w2) (dswp-mem-tags-conflict-p w1 w2)) (dswp-sinfo-mem-writes s2)))
            (dswp-sinfo-mem-writes s1))))

(defun dswp-tarjan-scc (n adj)
  "Tarjan's Strongly Connected Components over vertices 0..N-1.
Returns (values scc-id-vec num-sccs) where SCCs are numbered in reverse topological order."
  (let ((index-vec (make-array n :initial-element -1))
        (low-vec   (make-array n :initial-element 0))
        (on-stk    (make-array n :initial-element nil))
        (scc-id    (make-array n :initial-element -1))
        (cur-idx   0)
        (cur-scc   0)
        (stk       '()))
    (labels ((strongconnect (v)
               (setf (aref index-vec v) cur-idx
                     (aref low-vec v) cur-idx
                     (aref on-stk v) t)
               (incf cur-idx)
               (push v stk)
               (dolist (w (aref adj v))
                 (cond
                   ((= (aref index-vec w) -1)
                    (strongconnect w)
                    (setf (aref low-vec v) (min (aref low-vec v) (aref low-vec w))))
                   ((aref on-stk w)
                    (setf (aref low-vec v) (min (aref low-vec v) (aref index-vec w))))))
               (when (= (aref low-vec v) (aref index-vec v))
                 (loop for w = (pop stk)
                       do (setf (aref on-stk w) nil
                                (aref scc-id w) cur-scc)
                       until (= w v))
                 (incf cur-scc))))
      (dotimes (v n)
        (when (= (aref index-vec v) -1)
          (strongconnect v))))
    (values scc-id cur-scc)))

(defun dswp-unwrap-body (stmts)
  "Unwrap a single top-level mini-block wrapper around a loop body."
  (if (and (= (length stmts) 1)
           (consp (first stmts))
           (eq (caar stmts) 'canto.mini::mini-block))
      (second (first stmts))
      stmts))

(defun outline-auto-dswp (init-out mcond mstep mbody)
  "100% Automatic Decoupled Software Pipelining (DSWP / PS-DSWP) pass on MiniSurface loops.
Builds a field-sensitive Program Dependence Graph (PDG), runs Tarjan's SCC algorithm,
partitions the Producer spine SCC closure from downstream Consumer SCCs, verifies
soundness & profitability, and outlines Producer + Consumer workers dispatched through
the batched ring-buffer runtime `__canto_dswp_run`."
  (when (or (null mcond) (null *fn-var-types*))
    (return-from outline-auto-dswp nil))
  (let* ((unwrapped (dswp-unwrap-body mbody))
         (body-stmts (append unwrapped mstep))
         (m (length body-stmts)))
    (when (< m 2)
      (return-from outline-auto-dswp nil))
    (let ((loop-defs (make-hash-table :test #'equal)))
      (dolist (st body-stmts)
        (when (and (consp st) (eq (car st) 'canto.mini::mini-let))
          (setf (gethash (second st) loop-defs) t)))
      (let* ((n (1+ m))
             (infos (make-array n))
             (cond-idx m))
        (dotimes (i m)
          (setf (aref infos i) (dswp-analyze-stmt (nth i body-stmts) loop-defs)))
        (setf (aref infos cond-idx) (dswp-analyze-stmt mcond loop-defs))
        ;; Quick bailout on calls, non-local escapes, top-level continues, or global writes
        (dotimes (i n)
          (let ((inf (aref infos i)))
            (when (or (dswp-sinfo-has-escape inf)
                      (dswp-sinfo-has-call inf)
                      (dswp-sinfo-has-continue inf)
                      (dswp-sinfo-has-global-write inf))
              (return-from outline-auto-dswp nil))))
        ;; Validate pure associative reductions
        (let ((red-map (make-hash-table :test #'equal)))
          (dotimes (i m)
            (let ((rc (dswp-sinfo-red-cand (aref infos i))))
              (when rc
                (let* ((vnm (first rc))
                       (valid t))
                  (dotimes (j n)
                    (unless (= j i)
                      (let ((inf (aref infos j)))
                        (when (or (member vnm (dswp-sinfo-reads inf) :test #'string=)
                                  (member vnm (dswp-sinfo-writes inf) :test #'string=)
                                  (member vnm (dswp-sinfo-addrs inf) :test #'string=))
                          (setf valid nil)))))
                  (when (and valid (not (member vnm (dswp-sinfo-addrs (aref infos i)) :test #'string=)))
                    (setf (gethash vnm red-map) (list i (second rc) (third rc))))))))
          ;; Build PDG adjacency list (u -> v means v depends on u)
          (let ((adj (make-array n :initial-element nil)))
            (flet ((add-edge (u v)
                     (unless (or (= u v) (member v (aref adj u)))
                       (push v (aref adj u)))))
              ;; 1. Control dependences
              (dotimes (i m)
                (add-edge cond-idx i)
                (when (dswp-sinfo-has-break (aref infos i))
                  (add-edge i cond-idx)
                  (dotimes (j m)
                    (cond
                      ((< j i) (add-edge j i))
                      ((> j i) (add-edge i j))))))
              ;; 2. Data dependences (RAW / WAR / WAW) & memory dependences
              (dotimes (i n)
                (let ((si (aref infos i)))
                  (dotimes (j n)
                    (unless (= i j)
                      (let ((sj (aref infos j)))
                        (dolist (w (dswp-sinfo-writes si))
                          (unless (gethash w red-map)
                            (let ((is-loop-local (gethash w loop-defs)))
                              (when (member w (dswp-sinfo-reads sj) :test #'string=)
                                (when (or (not is-loop-local) (< i j))
                                  (add-edge i j)))
                              (when (and (not is-loop-local)
                                         (member w (dswp-sinfo-writes sj) :test #'string=))
                                (add-edge i j)
                                (add-edge j i))
                              (when (and is-loop-local (< j i)
                                         (member w (dswp-sinfo-reads sj) :test #'string=))
                                (add-edge j i)))))
                        (dolist (av (dswp-sinfo-addrs si))
                          (when (or (member av (dswp-sinfo-reads sj) :test #'string=)
                                    (member av (dswp-sinfo-writes sj) :test #'string=)
                                    (member av (dswp-sinfo-addrs sj) :test #'string=))
                            (add-edge i j)
                            (add-edge j i)))
                        (when (dswp-stmts-mem-conflict-p si sj)
                          (add-edge i j)
                          (add-edge j i)))))))
              ;; 3. Run Tarjan's SCC & compute Producer = backward closure of COND's SCC
              (multiple-value-bind (scc-id num-sccs) (dswp-tarjan-scc n adj)
                (let ((rev-scc-adj (make-array num-sccs :initial-element nil))
                      (prod-scc    (make-array num-sccs :initial-element nil)))
                  (dotimes (u n)
                    (let ((su (aref scc-id u)))
                      (dolist (v (aref adj u))
                        (let ((sv (aref scc-id v)))
                          (unless (= su sv)
                            (pushnew su (aref rev-scc-adj sv)))))))
                  (let ((q (list (aref scc-id cond-idx))))
                    (setf (aref prod-scc (aref scc-id cond-idx)) t)
                    (loop while q
                          do (let ((cur (pop q)))
                               (dolist (pr (aref rev-scc-adj cur))
                                 (unless (aref prod-scc pr)
                                   (setf (aref prod-scc pr) t)
                                   (push pr q))))))
                  (let ((prod-idxs '())
                        (cons-idxs '()))
                    (dotimes (i m)
                      (if (aref prod-scc (aref scc-id i))
                          (push i prod-idxs)
                          (push i cons-idxs)))
                    (setf prod-idxs (nreverse prod-idxs)
                          cons-idxs (nreverse cons-idxs))
                    (when (or (null prod-idxs) (null cons-idxs))
                      (return-from outline-auto-dswp nil))
                    ;; Profitability gate: Consumer must contain an inner loop or >= 96 AST nodes
                    (let ((cons-has-loop (some (lambda (i) (dswp-sinfo-has-loop (aref infos i))) cons-idxs))
                          (cons-weight   (loop for i in cons-idxs sum (dswp-sinfo-ast-weight (aref infos i)))))
                      (unless (or cons-has-loop (>= cons-weight 96))
                        (return-from outline-auto-dswp nil)))
                    (let ((first-cons (first cons-idxs))
                          (prod-pre '())
                          (prod-post '()))
                      (dolist (pidx prod-idxs)
                        (if (< pidx first-cons)
                            (push pidx prod-pre)
                            (push pidx prod-post)))
                      (setf prod-pre (nreverse prod-pre)
                            prod-post (nreverse prod-post))
                      ;; Guard against interleaved Producer write -> later Consumer read
                      (dolist (pidx prod-post)
                        (dolist (ci cons-idxs)
                          (when (< pidx ci)
                            (dolist (w (dswp-sinfo-writes (aref infos pidx)))
                              (when (member w (dswp-sinfo-reads (aref infos ci)) :test #'string=)
                                (return-from outline-auto-dswp nil))))))
                      (let ((prod-writes (make-hash-table :test #'equal))
                            (prod-reads  (make-hash-table :test #'equal))
                            (prod-let-defs (make-hash-table :test #'equal))
                            (cons-writes (make-hash-table :test #'equal))
                            (cons-reads  (make-hash-table :test #'equal))
                            (cons-let-defs (make-hash-table :test #'equal))
                            (crossing-vars '())
                            (cons-red-vars '())
                            (cons-outer-writes '())
                            (cons-mem-writes '()))
                        (dolist (pidx (cons cond-idx prod-idxs))
                          (dolist (d (dswp-sinfo-let-defs (aref infos pidx))) (setf (gethash d prod-let-defs) t))
                          (dolist (w (dswp-sinfo-writes (aref infos pidx))) (setf (gethash w prod-writes) t))
                          (dolist (r (dswp-sinfo-reads  (aref infos pidx))) (setf (gethash r prod-reads) t)))
                        (dolist (ci cons-idxs)
                          (dolist (d (dswp-sinfo-let-defs (aref infos ci))) (setf (gethash d cons-let-defs) t))
                          (dolist (w (dswp-sinfo-writes (aref infos ci))) (setf (gethash w cons-writes) t))
                          (dolist (r (dswp-sinfo-reads  (aref infos ci))) (setf (gethash r cons-reads) t))
                          (dolist (mw (dswp-sinfo-mem-writes (aref infos ci))) (pushnew mw cons-mem-writes :test #'equal)))
                        (maphash (lambda (v _)
                                   (declare (ignore _))
                                   (when (and (not (gethash v cons-let-defs))
                                              (gethash v prod-writes))
                                     (push v crossing-vars)))
                                 cons-reads)
                        (setf crossing-vars (sort crossing-vars #'string<))
                        (when (null crossing-vars)
                          (return-from outline-auto-dswp nil))
                        (dolist (cv crossing-vars)
                          (unless (dswp-scalar-type-p (gethash cv *fn-var-types*))
                            (return-from outline-auto-dswp nil)))
                        (maphash (lambda (v _)
                                   (declare (ignore _))
                                   (unless (gethash v cons-let-defs)
                                     (let ((rm (gethash v red-map)))
                                       (if rm
                                           (push (list v (second rm) (gethash v *fn-var-types*)) cons-red-vars)
                                           (push v cons-outer-writes)))))
                                 cons-writes)
                        (setf cons-red-vars (sort cons-red-vars #'string< :key #'first)
                              cons-outer-writes (sort cons-outer-writes #'string<))
                        (let ((ps-dswp-p
                                (and (null cons-outer-writes)
                                     (if *auto-dswp-aggressive*
                                         (every (lambda (mw)
                                                  (and (eq (car mw) :field)
                                                       (member (second mw) crossing-vars :test #'string=)
                                                       (dswp-struct-ptr-type-p (gethash (second mw) *fn-var-types*))))
                                                cons-mem-writes)
                                         ;; Sound default (Option A): automatic PS-DSWP only when Consumer has
                                         ;; zero memory writes (read-only + associative scalar reductions are
                                         ;; race-free even on circular ring buffers and shared-node DAGs).
                                         ;; Loops with p->field writes safely lower to 2-stage FIFO DSWP.
                                         (null cons-mem-writes)))))
                          ;; 2-stage FIFO DSWP is only profitable when the Producer performs memory/pointer chasing
                          (unless (or ps-dswp-p
                                      (some (lambda (pidx) (dswp-sinfo-mem-reads (aref infos pidx)))
                                            (cons cond-idx prod-idxs)))
                            (return-from outline-auto-dswp nil))
                          (let ((outer-by-ptr (make-hash-table :test #'equal))
                                (outer-by-val (make-hash-table :test #'equal))
                                (red-name-set (make-hash-table :test #'equal)))
                            (dolist (rv cons-red-vars) (setf (gethash (first rv) red-name-set) t))
                            (maphash (lambda (v _)
                                       (declare (ignore _))
                                       (when (and (not (gethash v loop-defs))
                                                  (not (gethash v prod-let-defs))
                                                  (not (gethash v cons-let-defs))
                                                  (not (gethash v red-name-set)))
                                         (setf (gethash v outer-by-ptr) t)))
                                     prod-writes)
                            (dolist (v cons-outer-writes)
                              (setf (gethash v outer-by-ptr) t))
                            (dolist (ht (list prod-reads cons-reads))
                              (maphash (lambda (v _)
                                         (declare (ignore _))
                                         (when (and (not (gethash v loop-defs))
                                                    (not (gethash v prod-let-defs))
                                                    (not (gethash v cons-let-defs))
                                                    (not (gethash v outer-by-ptr))
                                                    (not (gethash v red-name-set)))
                                           (setf (gethash v outer-by-val) t)))
                                       ht))
                            (let* ((id (incf *polyphony-idx*))
                                   (dswp-tag         (if ps-dswp-p "ps" "2s"))
                                   (item-struct-name (format nil "__canto_dswp_item_~D" id))
                                   (env-struct-name  (format nil "__canto_dswp_env_~D" id))
                                   (prod-fn-name     (format nil "__canto_dswp_~A_~A_~D_v0" dswp-tag (or *cur-fn-name* "fn") id))
                                   (cons-fn-name     (format nil "__canto_dswp_~A_~A_~D_v1" dswp-tag (or *cur-fn-name* "fn") id))
                                   (parent-env-var   (format nil "__canto_denv_~D" id))
                                   (item-fields      (mapcar (lambda (cv) (list cv (gethash cv *fn-var-types*))) crossing-vars))
                                   (by-ptr-names     (sort (loop for k being the hash-keys of outer-by-ptr collect k) #'string<))
                                   (by-val-names     (sort (loop for k being the hash-keys of outer-by-val collect k) #'string<))
                                   (env-fields
                                     (append
                                      (mapcar (lambda (nm)
                                                (let ((mty (gethash nm *fn-var-types*)))
                                                  (if (and (consp mty) (eq (car mty) :array))
                                                      (list nm `(:ptr ,(second mty)))
                                                      (list nm `(:ptr ,mty)))))
                                              by-ptr-names)
                                      (mapcar (lambda (nm)
                                                (let ((mty (gethash nm *fn-var-types*)))
                                                  (if (and (consp mty) (eq (car mty) :array))
                                                      (list nm `(:ptr ,(second mty)))
                                                      (list nm mty))))
                                              by-val-names)
                                      (mapcar (lambda (rv)
                                                (list (format nil "__red_~A" (first rv))
                                                      `(:array ,(third rv) 64)))
                                              cons-red-vars)))
                                   (env-fields-nonempty (or env-fields (list (list "_dummy" '(:i32))))))
                              (push `(canto.mini::mini-struct ,item-struct-name ,item-fields nil) *extra-structs*)
                              (push `(canto.mini::mini-struct ,env-struct-name ,env-fields-nonempty nil) *extra-structs*)
                              ;; --- Build Producer Worker ---
                              (let* ((prod-ptr-vars (remove-if-not (lambda (nm)
                                                                     (or (gethash nm prod-reads) (gethash nm prod-writes)))
                                                                   by-ptr-names))
                                     (prod-val-vars (remove-if-not (lambda (nm) (gethash nm prod-reads)) by-val-names))
                                     (prod-unpack
                                       (append
                                        (mapcar (lambda (nm)
                                                  (let ((mty (gethash nm *fn-var-types*)))
                                                    `(canto.mini::mini-let ,nm ,mty
                                                       (canto.mini::mini-deref
                                                         (canto.mini::mini-field-ptr (canto.mini::mini-var "__env") ,nm)))))
                                                prod-ptr-vars)
                                        (mapcar (lambda (nm)
                                                  (let* ((mty (gethash nm *fn-var-types*))
                                                         (fty (if (and (consp mty) (eq (car mty) :array))
                                                                  `(:ptr ,(second mty))
                                                                  mty)))
                                                    `(canto.mini::mini-let ,nm ,fty
                                                       (canto.mini::mini-field-ptr (canto.mini::mini-var "__env") ,nm))))
                                                prod-val-vars)))
                                     (prod-writeback
                                       (mapcar (lambda (nm)
                                                 `(canto.mini::mini-expr-stmt
                                                    (canto.mini::mini-assign
                                                      (canto.mini::mini-deref
                                                        (canto.mini::mini-field-ptr (canto.mini::mini-var "__env") ,nm))
                                                      (canto.mini::mini-var ,nm))))
                                               prod-ptr-vars))
                                     (push-stmts
                                       `((canto.mini::mini-let "__item" (:struct ,item-struct-name) nil)
                                         ,@(mapcar (lambda (cv)
                                                     `(canto.mini::mini-expr-stmt
                                                        (canto.mini::mini-assign
                                                          (canto.mini::mini-field-val (canto.mini::mini-var "__item") ,cv)
                                                          (canto.mini::mini-var ,cv))))
                                                   crossing-vars)
                                         (canto.mini::mini-expr-stmt
                                           (canto.mini::mini-call "__canto_dswp_push"
                                             ((canto.mini::mini-var "__q")
                                              (canto.mini::mini-cast (:ptr (:void))
                                                                     (canto.mini::mini-addr (canto.mini::mini-var "__item"))))))))
                                     (prod-loop-body
                                       (append
                                        (mapcar (lambda (i) (nth i body-stmts)) prod-pre)
                                        push-stmts
                                        (mapcar (lambda (i) (nth i body-stmts)) prod-post)))
                                     (prod-body
                                       `((canto.mini::mini-let "__env" (:ptr (:struct ,env-struct-name))
                                           (canto.mini::mini-cast (:ptr (:struct ,env-struct-name))
                                                                  (canto.mini::mini-var "__env_raw")))
                                         ,@prod-unpack
                                         (canto.mini::mini-while ,mcond ,prod-loop-body)
                                         ,@prod-writeback)))
                                (push `(canto.mini::mini-fn ,prod-fn-name
                                         (("__env_raw" (:ptr (:void))) ("__q" (:ptr (:void))))
                                         (:void)
                                         ,prod-body
                                         t nil)
                                      *extra-fns*))
                              ;; --- Build Consumer Worker ---
                              (let* ((cons-val-vars (remove-if-not (lambda (nm)
                                                                     (and (gethash nm cons-reads)
                                                                          (not (member nm crossing-vars :test #'string=))))
                                                                   by-val-names))
                                     (cons-ptr-map (make-hash-table :test #'equal))
                                     (cons-ptr-unpack
                                       (mapcar (lambda (nm)
                                                 (let* ((mty (gethash nm *fn-var-types*))
                                                        (pnm (format nil "__ptr_~A" nm)))
                                                   (setf (gethash nm cons-ptr-map) pnm)
                                                   `(canto.mini::mini-let ,pnm (:ptr ,mty)
                                                      (canto.mini::mini-field-ptr (canto.mini::mini-var "__env") ,nm))))
                                               cons-outer-writes))
                                     (cons-val-unpack
                                       (mapcar (lambda (nm)
                                                 (let* ((mty (gethash nm *fn-var-types*))
                                                        (fty (if (and (consp mty) (eq (car mty) :array))
                                                                 `(:ptr ,(second mty))
                                                                 mty)))
                                                   `(canto.mini::mini-let ,nm ,fty
                                                      (canto.mini::mini-field-ptr (canto.mini::mini-var "__env") ,nm))))
                                               cons-val-vars))
                                     (cons-red-load
                                       (mapcar (lambda (rv)
                                                 (destructuring-bind (nm bop mty) rv
                                                   (declare (ignore bop))
                                                   `(canto.mini::mini-let ,nm ,mty
                                                      (canto.mini::mini-index
                                                        (canto.mini::mini-field-ptr (canto.mini::mini-var "__env")
                                                                                    ,(format nil "__red_~A" nm))
                                                        (canto.mini::mini-var "__vid")))))
                                               cons-red-vars))
                                     (cons-red-store
                                       (mapcar (lambda (rv)
                                                 (let ((nm (first rv)))
                                                   `(canto.mini::mini-expr-stmt
                                                      (canto.mini::mini-assign
                                                        (canto.mini::mini-index
                                                          (canto.mini::mini-field-ptr (canto.mini::mini-var "__env")
                                                                                      ,(format nil "__red_~A" nm))
                                                          (canto.mini::mini-var "__vid"))
                                                        (canto.mini::mini-var ,nm)))))
                                               cons-red-vars))
                                     (cons-item-unpack
                                       (mapcar (lambda (cv)
                                                 `(canto.mini::mini-let ,cv ,(gethash cv *fn-var-types*)
                                                    (canto.mini::mini-field-ptr (canto.mini::mini-var "__cur") ,cv)))
                                               crossing-vars))
                                     (raw-cons-stmts (mapcar (lambda (i) (nth i body-stmts)) cons-idxs))
                                     (rewritten-cons (if (> (hash-table-count cons-ptr-map) 0)
                                                         (mini-rewrite-ptr-vars raw-cons-stmts cons-ptr-map)
                                                         raw-cons-stmts))
                                     (cons-body
                                       `((canto.mini::mini-let "__env" (:ptr (:struct ,env-struct-name))
                                           (canto.mini::mini-cast (:ptr (:struct ,env-struct-name))
                                                                  (canto.mini::mini-var "__env_raw")))
                                         (canto.mini::mini-let "__items" (:ptr (:struct ,item-struct-name))
                                           (canto.mini::mini-cast (:ptr (:struct ,item-struct-name))
                                                                  (canto.mini::mini-var "__items_raw")))
                                         ,@cons-ptr-unpack
                                         ,@cons-val-unpack
                                         ,@cons-red-load
                                         (canto.mini::mini-for
                                           ((canto.mini::mini-let "__bi" (:i64) (canto.mini::mini-lit 0 (:i64))))
                                           (canto.mini::mini-binop :lt (canto.mini::mini-var "__bi") (canto.mini::mini-var "__count"))
                                           ((canto.mini::mini-expr-stmt (canto.mini::mini-post-inc :inc (canto.mini::mini-var "__bi"))))
                                           ((canto.mini::mini-let "__cur" (:ptr (:struct ,item-struct-name))
                                              (canto.mini::mini-addr
                                                (canto.mini::mini-index (canto.mini::mini-var "__items")
                                                                        (canto.mini::mini-var "__bi"))))
                                            ,@cons-item-unpack
                                            ,@rewritten-cons))
                                         ,@cons-red-store)))
                                (push `(canto.mini::mini-fn ,cons-fn-name
                                         (("__env_raw" (:ptr (:void)))
                                          ("__items_raw" (:ptr (:void)))
                                          ("__count" (:i64))
                                          ("__vid" (:i64)))
                                         (:void)
                                         ,cons-body
                                         t nil)
                                      *extra-fns*))
                              ;; --- Build Parent Dispatch Block ---
                              (ensure-polyphony-extern "__canto_dswp_push")
                              (ensure-polyphony-extern "__canto_dswp_run")
                              (let ((pack-stmts
                                      (append
                                       (mapcar (lambda (nm)
                                                 `(canto.mini::mini-expr-stmt
                                                    (canto.mini::mini-assign
                                                      (canto.mini::mini-field-val (canto.mini::mini-var ,parent-env-var) ,nm)
                                                      (canto.mini::mini-addr (canto.mini::mini-var ,nm)))))
                                               by-ptr-names)
                                       (mapcar (lambda (nm)
                                                 `(canto.mini::mini-expr-stmt
                                                    (canto.mini::mini-assign
                                                      (canto.mini::mini-field-val (canto.mini::mini-var ,parent-env-var) ,nm)
                                                      (canto.mini::mini-var ,nm))))
                                               by-val-names)
                                       (when cons-red-vars
                                         `((canto.mini::mini-for
                                             ((canto.mini::mini-let ,(format nil "__rk_~D" id) (:i64) (canto.mini::mini-lit 0 (:i64))))
                                             (canto.mini::mini-binop :lt (canto.mini::mini-var ,(format nil "__rk_~D" id)) (canto.mini::mini-lit 64 (:i64)))
                                             ((canto.mini::mini-expr-stmt (canto.mini::mini-post-inc :inc (canto.mini::mini-var ,(format nil "__rk_~D" id)))))
                                             ,(mapcar (lambda (rv)
                                                        (destructuring-bind (nm bop mty) rv
                                                          `(canto.mini::mini-expr-stmt
                                                             (canto.mini::mini-assign
                                                               (canto.mini::mini-index
                                                                 (canto.mini::mini-field-val (canto.mini::mini-var ,parent-env-var)
                                                                                             ,(format nil "__red_~A" nm))
                                                                 (canto.mini::mini-var ,(format nil "__rk_~D" id)))
                                                               (canto.mini::mini-cast ,mty
                                                                 (canto.mini::mini-lit ,(dswp-reduction-identity bop) (:i64)))))))
                                                      cons-red-vars))))))
                                    (reduce-stmts
                                      (when cons-red-vars
                                        `((canto.mini::mini-for
                                            ((canto.mini::mini-let ,(format nil "__rc_~D" id) (:i64) (canto.mini::mini-lit 0 (:i64))))
                                            (canto.mini::mini-binop :lt (canto.mini::mini-var ,(format nil "__rc_~D" id)) (canto.mini::mini-lit 64 (:i64)))
                                            ((canto.mini::mini-expr-stmt (canto.mini::mini-post-inc :inc (canto.mini::mini-var ,(format nil "__rc_~D" id)))))
                                            ,(mapcar (lambda (rv)
                                                       (destructuring-bind (nm bop mty) rv
                                                         (declare (ignore mty))
                                                         `(canto.mini::mini-expr-stmt
                                                            (canto.mini::mini-compound-assign ,bop
                                                              (canto.mini::mini-var ,nm)
                                                              (canto.mini::mini-index
                                                                (canto.mini::mini-field-val (canto.mini::mini-var ,parent-env-var)
                                                                                            ,(format nil "__red_~A" nm))
                                                                (canto.mini::mini-var ,(format nil "__rc_~D" id)))))))
                                                     cons-red-vars))))))
                                `(canto.mini::mini-block
                                  (,@init-out
                                   (canto.mini::mini-let ,parent-env-var (:struct ,env-struct-name) nil)
                                   ,@pack-stmts
                                   (canto.mini::mini-expr-stmt
                                     (canto.mini::mini-call "__canto_dswp_run"
                                       ((canto.mini::mini-cast (:ptr (:void)) (canto.mini::mini-var ,prod-fn-name))
                                        (canto.mini::mini-cast (:ptr (:void)) (canto.mini::mini-var ,cons-fn-name))
                                        (canto.mini::mini-cast (:ptr (:void))
                                                               (canto.mini::mini-addr (canto.mini::mini-var ,parent-env-var)))
                                        (canto.mini::mini-sizeof (:struct ,item-struct-name))
                                        (canto.mini::mini-lit ,(if ps-dswp-p 1 0) (:i64)))))
                                   ,@reduce-stmts))))))))))))))))))

;;; ===========================================================================
;;; 3. Translation Unit Lowering (Vacietis Unit -> CANTO MiniSurface Module)
;;; ===========================================================================

(defun lower-c-unit-to-mini (unit)
  "Lower a parsed Vacietis C translation unit plist into a CANTO Layer-6 mini-module AST."
  (let* ((*extra-globals* '())
         (*extra-global-idx* 0)
         (*extra-structs* '())
         (*extra-fns* '())
         (*extra-externs* '())
         (*extra-extern-names* (make-hash-table :test #'equal))
         (*polyphony-idx* 0)
         (cstate  (getf unit :state))
         (structs '())
         (externs '())
         (globals '())
         (fns     '())
         (defined-fns (make-hash-table :test #'equal))
         (seen-externs (make-hash-table :test #'equal))
         (global-map (make-hash-table :test #'equal))
         (global-order '()))
    ;; 1. Structs & Unions
    (dolist (sd (getf unit :structs))
      (let* ((kind     (first sd))
             (name     (second sd))
             (slots    (third sd))
             (packed-p (fourth sd))
             (mfields  (mapcar (lambda (sl)
                                 (let ((fname (vacietis::slot-name sl))
                                       (fty   (vacietis:c-type-to-mini-type (vacietis::slot-type sl)))
                                       (bw    (vacietis::slot-bit-width sl))
                                       (al    (vacietis::slot-align sl)))
                                   (append (list (or fname "") fty)
                                           (when bw (list :bf bw))
                                           (when al (list :align al)))))
                               slots)))
        (push (if (eq kind :union)
                  `(canto.mini::mini-union ,name ,mfields ,packed-p)
                  `(canto.mini::mini-struct ,name ,mfields ,packed-p))
              structs)))
    ;; 2. Collect defined function names first
    (dolist (fn (getf unit :fns))
      (setf (gethash (second fn) defined-fns) t))
    ;; 3. Extern prototypes (deduplicated; omit ones defined in this TU)
    (dolist (ex (getf unit :externs))
      (let ((ename (second ex)))
        (unless (or (gethash ename defined-fns) (gethash ename seen-externs))
          (setf (gethash ename seen-externs) t)
          (let ((mparams (mapcar (lambda (p) (list (car p) (vacietis:c-type-to-mini-type (cdr p))))
                                 (third ex)))
                (mret    (vacietis:c-type-to-mini-type (fourth ex)))
                (var-p   (fifth ex)))
            (push `(canto.mini::mini-extern ,ename ,mparams ,mret ,var-p) externs)))))
    ;; 4. Globals (merge tentative definitions / extern declarations cleanly)
    (dolist (g (getf unit :globals))
      (let* ((kind     (first g))
             (gname    (second g))
             (gty      (third g))
             (is-ext   (eq kind :extern-var))
             (raw-init (unless is-ext (fourth g)))
             (static-p (unless is-ext (fifth g)))
             (galign   (unless is-ext (sixth g)))
             (minit    (when raw-init (lower-global-init raw-init gty cstate)))
             (mty      (vacietis:c-type-to-mini-type gty))
             (prev     (gethash gname global-map)))
        (unless is-ext
          (check-no-128-mini-type mty (format nil "global variable ~A" gname)))
        (cond
          ((null prev)
           (push gname global-order)
           (setf (gethash gname global-map) (list gname mty minit static-p is-ext galign)))
          ;; Real definition overrides earlier `extern` declaration
          ((and (fifth prev) (not is-ext))
           (setf (gethash gname global-map) (list gname mty minit static-p nil galign)))
          ;; Initialized definition overrides earlier tentative definition
          ((and (not is-ext) minit)
           (let ((eff-al (cond ((and galign (sixth prev)) (max galign (sixth prev)))
                               (t (or galign (sixth prev))))))
             (setf (gethash gname global-map) (list gname mty minit (or static-p (fourth prev)) nil eff-al))))
          ;; Merge _Alignas across tentative definitions
          ((and (not is-ext) galign)
           (let ((eff-al (if (sixth prev) (max galign (sixth prev)) galign)))
             (setf (gethash gname global-map)
                   (list gname (second prev) (third prev) (or static-p (fourth prev)) (fifth prev) eff-al)))))))
    (dolist (gname (nreverse global-order))
      (destructuring-bind (nm mty minit static-p is-ext galign) (gethash gname global-map)
        (push (if galign
                  `(canto.mini::mini-global ,nm ,mty ,minit ,static-p ,is-ext ,galign)
                  `(canto.mini::mini-global ,nm ,mty ,minit ,static-p ,is-ext))
              globals)))
    ;; 5. Function definitions (bind computed struct/union C-ABI layouts for sound DSWP alias checks)
    (let ((*dswp-struct-layouts* (canto.mini::compute-struct-layouts (reverse structs))))
      (dolist (fn (getf unit :fns))
        (let* ((fname    (second fn))
               (params   (third fn))
               (ret-ty   (vacietis:c-type-to-mini-type (fourth fn)))
               (body     (fifth fn))
               (static-p (sixth fn))
               (var-p    (seventh fn))
               (used     (make-hash-table :test #'equal))
               (vtypes   (make-hash-table :test #'equal))
               (param-ctype-frame (make-hash-table :test #'equal))
               (vol-param-lets '())
               (mparams  '()))
          (check-no-128-mini-type ret-ty (format nil "return type of function ~A" fname))
          (dolist (p params)
            (let* ((pname (car p))
                   (pcty  (cdr p))
                   (pmty  (vacietis:c-type-to-mini-type pcty))
                   (vol-scalar-p (and (vacietis:c-type-p pcty)
                                      (vacietis:c-type-volatile-p pcty)
                                      (not (and (consp pmty)
                                                (member (car pmty) '(:struct :union :array :f80) :test #'eq))))))
              (check-no-128-mini-type pmty (format nil "parameter ~A of function ~A" pname fname))
              (setf (gethash pname param-ctype-frame) pcty)
              (if vol-scalar-p
                  (let ((raw-pname (format nil "__vp_raw_~A" pname)))
                    (push (list raw-pname pmty) mparams)
                    (setf (gethash raw-pname used) t)
                    (setf (gethash raw-pname vtypes) pmty)
                    (setf (gethash pname used) t)
                    (setf (gethash pname vtypes) pmty)
                    (push `(canto.mini::mini-let ,pname ,pmty (canto.mini::mini-var ,raw-pname) nil t)
                          vol-param-lets))
                  (progn
                    (push (list pname pmty) mparams)
                    (setf (gethash pname used) t)
                    (setf (gethash pname vtypes) pmty)))))
          (setf mparams (nreverse mparams))
          (setf vol-param-lets (nreverse vol-param-lets))
          (let ((*fn-used-names* used)
                (*fn-var-types* vtypes)
                (*c-local-ctypes* (list param-ctype-frame))
                (*cur-fn-name* fname)
                (*cur-fn-ret-ty* ret-ty)
                (*vla-env-stack* nil)
                (*vla-scope-stack* nil))
            (push `(canto.mini::mini-fn ,fname ,mparams ,ret-ty
                                        ,(append vol-param-lets (lower-c-stmts body nil used cstate))
                                        ,static-p ,var-p)
                  fns)))))
    `(canto.mini::mini-module
      ,(append (nreverse structs) (nreverse *extra-structs*))
      ,(append (nreverse externs) (nreverse *extra-externs*))
      ,(append (nreverse *extra-globals*) (nreverse globals))
      ,(append (nreverse fns) (nreverse *extra-fns*))
      ,(vacietis:compiler-state-asm-aliases cstate))))

;;; ===========================================================================
;;; 4. End-to-End C -> CANTO 6-Layer Tower Compilation Drivers
;;; ===========================================================================

(defun compile-c-string (source &key filename (allow-c-goto nil) (trace nil))
  "Parse C89/C99 SOURCE via remodeled Vacietis frontend and compile through CANTO's 6-layer tower."
  (let* ((canto.mini:*allow-c-goto* allow-c-goto)
         (unit (vacietis:read-c-unit-from-string source filename))
         (ast  (lower-c-unit-to-mini unit)))
    (canto.mini:compile-mini-ast ast :trace trace)))

(defun compile-c-file (path &key (allow-c-goto nil) (trace nil))
  (let* ((canto.mini:*allow-c-goto* allow-c-goto)
         (unit (vacietis:read-c-unit-from-file path))
         (ast  (lower-c-unit-to-mini unit)))
    (canto.mini:compile-mini-ast ast :trace trace)))

;;; ===========================================================================
;;; 5. Gate 1: C89/C99 Torture Suite (Built-in Self-Test)
;;; ===========================================================================

(defparameter *c89-torture-source*
  "
typedef signed char int8_t;
typedef unsigned char uint8_t;
typedef short int16_t;
typedef unsigned short uint16_t;
typedef int int32_t;
typedef unsigned int uint32_t;
typedef long int64_t;
typedef unsigned long uint64_t;
typedef int32_t fixed_t;

extern int printf(const char *fmt, ...);

enum {
    ST_IDLE = 0,
    ST_RUN  = 1 + 2,
    ST_DONE = (1 << 3)
};

typedef struct {
    uint8_t  tag;
    uint16_t len;
    int32_t  val;
} hdr_t;

typedef union {
    uint32_t u32;
    uint8_t  bytes[4];
} word_u;

typedef int (*binop_fn_t)(int, int);

static int g_static_counter = 100;
static const char *sprnames[] = { \"TROO\", \"SHTG\", \"PUNG\" };
static hdr_t g_hdrs[2] = {
    { 1, 256, -42 },
    { 2, 512, 99 }
};

static int add_fn(int a, int b) { return a + b; }
static int mul_fn(int a, int b) { return a * b; }

/* >6 SysV AMD64 arguments (regs + stack) */
int sum8(int a1, int a2, int a3, int a4, int a5, int a6, int a7, int a8) {
    return a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8;
}

/* Doom-style fixed-point multiply using 64-bit signed arithmetic right shift */
fixed_t fixed_mul(fixed_t a, fixed_t b) {
    return (fixed_t)(((int64_t)a * (int64_t)b) >> 16);
}

uint32_t udiv_runtime(uint32_t a, uint32_t b) {
    return a / b;
}

int32_t sar_runtime(int32_t a, int32_t s) {
    return a >> s;
}

uint32_t shr_runtime(uint32_t a, int32_t s) {
    return a >> s;
}

int test_unsigned_vs_signed(void) {
    int32_t neg = -16;
    uint32_t uneg = (uint32_t)neg;
    int32_t sar_res = neg >> 2;         /* -4 (const-folded arithmetic shift) */
    uint32_t shr_res = uneg >> 2;       /* 0x3FFFFFFC (const-folded logical shift) */
    int32_t sar_rt  = sar_runtime(neg, 2);  /* -4 (runtime sarl) */
    uint32_t shr_rt = shr_runtime(uneg, 2); /* 0x3FFFFFFC (runtime shrl) */
    uint32_t udiv_res = uneg / 2u;      /* 0x7FFFFFF8 (const-folded unsigned div) */
    uint32_t udiv_rt  = udiv_runtime(uneg, 2u); /* 0x7FFFFFF8 (runtime divl) */
    int cmp_signed = (neg < 0) ? 1 : 0; /* 1 */
    int cmp_unsigned = (uneg > 100u) ? 1 : 0; /* 1 */
    if (sar_res != -4 || sar_rt != -4) return 1;
    if (shr_res != 0x3FFFFFFCu || shr_rt != 0x3FFFFFFCu) return 2;
    if (udiv_res != 0x7FFFFFF8u || udiv_rt != 0x7FFFFFF8u) return 3;
    if (!cmp_signed || !cmp_unsigned) return 4;
    return 0;
}

int test_ptr_scaling_and_union(void) {
    int arr[4] = { 10, 20, 30, 40 };
    int *p = arr;
    int *q = p + 3;
    int64_t diff = q - p;
    if (*q != 40 || diff != 3) return 1;

    word_u u;
    u.u32 = 0x11223344u;
    if (sizeof(word_u) != 4) return 2;
    if (sizeof(u) != 4) return 3;
    if (u.bytes[0] != 0x44 || u.bytes[3] != 0x11) return 4;
    return 0;
}

int test_control_flow(void) {
    int acc = 0;
    for (int i = 0; i < 6; i++) {
        switch (i) {
            case 0:
            case 1:
                acc += 1;
                break;
            case 2:
                acc += 10;
                /* intentional fallthrough */
            case 3:
                acc += 5;
                break;
            default:
                acc += i;
                break;
        }
    }
    /* i=0:+1, i=1:+1, i=2:+15, i=3:+5, i=4:+4, i=5:+5 => 31 */
    int d = 0;
    do {
        d++;
    } while (d < 4);
    int c = (d += 2, d * 3); /* d=6, c=18 */
    return (acc == 31 && c == 18) ? 0 : 1;
}

typedef struct {
    uint32_t gp_offset;
    uint32_t fp_offset;
    void *overflow_arg_area;
    void *reg_save_area;
} test_va_list[1];

int sum_va_copy(int n, ...) {
    test_va_list ap1, ap2;
    __builtin_va_start(ap1, n);
    __builtin_va_copy(ap2, ap1);
    int s1 = 0, s2 = 0;
    for (int i = 0; i < n; i++) s1 += __builtin_va_arg(ap1, int);
    for (int i = 0; i < n; i++) s2 += __builtin_va_arg(ap2, int);
    __builtin_va_end(ap1);
    __builtin_va_end(ap2);
    return (s1 == s2) ? s1 : -1;
}

int test_builtins(void) {
    uint64_t x = 0x0102030405060708ul;
    uint64_t y = __builtin_bswap64(x);
    if (y != 0x0807060504030201ul) return 1;
    if (sum_va_copy(4, 10, 20, 30, 40) != 100) return 2;
    return 0;
}

int main(void) {
    if (test_builtins() != 0) return 5;
    if (test_unsigned_vs_signed() != 0) return 10;
    if (test_ptr_scaling_and_union() != 0) return 20;
    if (test_control_flow() != 0) return 30;

    /* Function pointers */
    binop_fn_t ops[2];
    ops[0] = add_fn;
    ops[1] = mul_fn;
    int r1 = ops[0](7, 5);
    int r2 = ops[1](7, 5);
    if (r1 != 12 || r2 != 35) return 40;

    /* >6 args */
    if (sum8(1, 2, 3, 4, 5, 6, 7, 8) != 36) return 50;

    /* Fixed-point signed math (-2.5 * 3.0 = -7.5) */
    fixed_t fm = fixed_mul(-163840, 196608);
    if (fm != -491520) return 60;

    /* Global struct & string tables + static local */
    if (g_hdrs[0].val != -42 || g_hdrs[1].len != 512) return 70;
    if (sprnames[1][0] != 'S' || sprnames[2][3] != 'G') return 71;
    if (ST_RUN != 3 || ST_DONE != 8) return 72;

    printf(\"PASS: CANTO C89 Torture Suite (r1=%d, r2=%d, sum8=%d, fm=%d, spr=%s, g=%d)\\n\",
           r1, r2, sum8(1,2,3,4,5,6,7,8), fm, sprnames[0], g_static_counter);
    return 0;
}
")


(defparameter *fpu-torture-source*
  "
typedef unsigned int uint32_t;
typedef long int64_t;
typedef unsigned long uint64_t;

extern int printf(const char *fmt, ...);
extern int snprintf(char *buf, unsigned long n, const char *fmt, ...);
extern double sin(double x);
extern double cos(double x);
extern double sqrt(double x);
extern double atan2(double y, double x);

static double g_pi = 3.141592653589793;
static float  g_half = 0.5f;
static double g_arr[3] = { 1.25, 2.5, 0x1.8p+1 }; /* 1.25, 2.5, 3.0 */

typedef struct {
    uint32_t gp_offset;
    uint32_t fp_offset;
    void *overflow_arg_area;
    void *reg_save_area;
} fpu_va_list[1];

/* >8 FP arguments (8 in %xmm0..%xmm7 + 2 on stack) + mixed GP arg */
double sum10_fp(int scale,
                double a1, double a2, double a3, double a4,
                double a5, double a6, double a7, double a8,
                double a9, double a10) {
    double s = a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10;
    return s * (double)scale;
}

float add_f32(float a, float b) {
    return a + b;
}

/* Variadic double sum including overflow past 8 XMM registers */
double sum_va_double(int n, ...) {
    fpu_va_list ap;
    __builtin_va_start(ap, n);
    double total = 0.0;
    for (int i = 0; i < n; i++) {
        total += __builtin_va_arg(ap, double);
    }
    __builtin_va_end(ap);
    return total;
}

static int approx_eq(double a, double b, double eps) {
    double d = a - b;
    if (d < 0.0) d = -d;
    return d < eps;
}

int test_fpu_arith_and_casts(void) {
    double a = 1.5e1;       /* 15.0 */
    double b = 0x1.8p+1;    /* 3.0 */
    double c = (a + b) / 2.0 - 1.5; /* 7.5 */
    if (!approx_eq(c, 7.5, 1e-12)) return 1;

    float f1 = add_f32(g_half, 1.25f); /* 1.75f */
    if (!approx_eq((double)f1, 1.75, 1e-6)) return 2;

    /* Mixed-width casts: i32/i64/u32/u64 <-> f32/f64 */
    int i_neg = -42;
    double d_neg = (double)i_neg;
    if ((int)d_neg != -42) return 3;

    uint64_t big_u64 = 0x9000000000000000ul; /* > 2^63 */
    double d_big = (double)big_u64;
    uint64_t back_u64 = (uint64_t)d_big;
    if (back_u64 != big_u64) return 4;

    uint32_t big_u32 = 0xF0000000u;
    double d_u32 = (double)big_u32;
    if ((uint32_t)d_u32 != big_u32) return 5;

    /* Global array & float increment */
    double gs = g_arr[0] + g_arr[1] + g_arr[2]; /* 6.75 */
    gs++;
    if (!approx_eq(gs, 7.75, 1e-12)) return 6;
    return 0;
}

int test_ieee754_specials(void) {
    double z = 0.0;
    double nz = -z;
    double inf = 1.0 / z;
    double ninf = -1.0 / z;
    double nan = z / z;

    /* -0.0 == +0.0, 1.0/-0.0 == -Inf */
    if (!(nz == 0.0)) return 1;
    if (nz != 0.0) return 2;
    if (!(1.0 / nz < 0.0)) return 3;

    /* Inf ordering */
    if (!(inf > 1e300 && ninf < -1e300 && inf > ninf)) return 4;

    /* NaN unordered semantics: != is true, ==/<=/</>=/> are all false */
    if (nan == nan) return 5;
    if (!(nan != nan)) return 6;
    if (nan < 0.0 || nan <= 0.0 || nan > 0.0 || nan >= 0.0) return 7;
    if (0.0 < nan || 0.0 <= nan || 0.0 > nan || 0.0 >= nan) return 8;

    /* Float-to-bool truthiness */
    if (nz) return 9;
    if (!nan) return 10;
    if (!(!nz)) return 11;
    return 0;
}

int test_abi_libm_and_varargs(void) {
    /* 10 FP args (stack spill for args 9 & 10) */
    double s10 = sum10_fp(2, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0);
    if (!approx_eq(s10, 110.0, 1e-12)) return 1;

    /* libm interop */
    double pyth = sin(g_pi / 6.0) * sin(g_pi / 6.0) + cos(g_pi / 6.0) * cos(g_pi / 6.0);
    if (!approx_eq(pyth, 1.0, 1e-12)) return 2;
    if (!approx_eq(sqrt(2.0) * sqrt(2.0), 2.0, 1e-12)) return 3;
    if (!approx_eq(atan2(1.0, 1.0) * 4.0, g_pi, 1e-12)) return 4;

    /* Variadic va_arg(ap, double) including float->double default promotion & >8 spill */
    double vs = sum_va_double(10, 1.0f, 2.0, 3.0f, 4.0, 5.0, 6.0, 7.0, 8.0, 9.5, 10.5);
    if (!approx_eq(vs, 56.0, 1e-12)) return 5;

    /* snprintf / printf with %f (tests %al = n_xmm and float->double promotion) */
    char buf[64];
    float fval = 2.5f;
    snprintf(buf, 64, \"%.2f/%.1f\", g_pi, fval);
    if (buf[0] != '3' || buf[1] != '.' || buf[2] != '1' || buf[3] != '4' ||
        buf[4] != '/' || buf[5] != '2' || buf[6] != '.' || buf[7] != '5') return 6;

    printf(\"PASS: CANTO FPU Torture (s10=%.1f, pyth=%.6f, vs=%.1f, fmt=%s)\\n\",
           s10, pyth, vs, buf);
    return 0;
}

int main(void) {
    int r = test_fpu_arith_and_casts();
    if (r != 0) return 10 + r;
    r = test_ieee754_specials();
    if (r != 0) return 20 + r;
    r = test_abi_libm_and_varargs();
    if (r != 0) return 30 + r;
    return 0;
}
")


(defparameter *c99-torture-source*
  "
extern int printf(const char *fmt, ...);

struct BF {
    unsigned int a : 3;
    int b : 5;
    unsigned int : 0;
    unsigned int c : 6;
    int d : 10;
};

struct Small2 {
    int x;
    int y;
};

struct Vec2D {
    double x;
    double y;
};

struct Mixed16 {
    long tag;
    double val;
};

struct Big24 {
    long a;
    double b;
    long c;
};

struct Nested {
    int head;
    struct Small2 pair[2];
    struct BF bf;
};

static const double G_FOLD_D = (1.5 + 2.5) * 3.0 - 0.5;
static const int G_FOLD_I = (int)(3.75 * 4.0);
static struct BF G_BF = { .a = 5, .b = -7, .c = 42, .d = -123 };
static struct Nested G_NEST = {
    .head = 9,
    .pair[1].x = 11,
    .pair[1].y = 22,
    .bf.a = 6,
    .bf.c = 17
};

static inline int add_inline(int a, int b) {
    return a + b;
}

struct Small2 make_small(int x, int y) {
    struct Small2 s = { x, y };
    return s;
}

int sum_small(struct Small2 s) {
    return s.x + s.y;
}

struct Vec2D add_vec(struct Vec2D a, struct Vec2D b) {
    return (struct Vec2D){ .x = a.x + b.x, .y = a.y + b.y };
}

struct Mixed16 bump_mixed(struct Mixed16 m, long dt, double dv) {
    struct Mixed16 out = m;
    out.tag += dt;
    out.val += dv;
    return out;
}

struct Big24 make_big(long a, double b, long c) {
    struct Big24 r = { a, b, c };
    return r;
}

double fold_big(struct Big24 x) {
    return (double)(x.a + x.c) + x.b;
}

int switch64_check(long v) {
    switch (v) {
        case 10000000001L: return 11;
        case 20000000002L: return 22;
        default: return -1;
    }
}

int main(void) {
    /* 1. Bitfields: packing, :0 boundary, signed/unsigned, RMW, inc/dec, global init */
    if (sizeof(struct BF) != 8) return 1;
    if (G_BF.a != 5 || G_BF.b != -7 || G_BF.c != 42 || G_BF.d != -123) return 2;
    struct BF bf = G_BF;
    bf.a += 2;          /* 5 + 2 = 7 */
    bf.b += 10;         /* -7 + 10 = 3 */
    unsigned int old_c = bf.c++;
    int new_d = --bf.d;
    if (bf.a != 7 || bf.b != 3 || old_c != 42 || bf.c != 43 || new_d != -124 || bf.d != -124) return 3;

    /* 2. Struct-by-value <= 16B (INTEGER, SSE+SSE, INTEGER+SSE) + compound literals */
    struct Small2 s = make_small(13, 29);
    if (sum_small(s) != 42) return 4;
    struct Vec2D v = add_vec((struct Vec2D){ 1.5, 2.5 }, (struct Vec2D){ 3.5, 4.5 });
    if (v.x != 5.0 || v.y != 7.0) return 5;
    struct Mixed16 m = bump_mixed((struct Mixed16){ .tag = 100, .val = 1.25 }, 23, 2.75);
    if (m.tag != 123 || m.val != 4.0) return 6;

    /* 3. Struct-by-value > 16B (stack pass + hidden sret return) */
    struct Big24 big = make_big(10, 2.5, 30);
    struct Big24 copy = big;
    if (fold_big(copy) != 42.5) return 7;

    /* 4. Nested designated initializers + offsetof + FP constant folding */
    if (G_FOLD_D != 11.5 || G_FOLD_I != 15) return 8;
    if (G_NEST.head != 9 || G_NEST.pair[1].x != 11 || G_NEST.pair[1].y != 22 ||
        G_NEST.bf.a != 6 || G_NEST.bf.c != 17) return 9;
    if (__builtin_offsetof(struct Nested, pair[1].y) != 16) return 10;

    /* 5. static inline, sizeof complex expr, 64-bit switch */
    if (add_inline(19, 23) != 42) return 11;
    if (sizeof(G_NEST.pair) != 16 || sizeof((long)G_NEST.pair[0].x + 1) != 8) return 12;
    if (switch64_check(10000000001L) != 11 || switch64_check(20000000002L) != 22 ||
        switch64_check(42L) != -1) return 13;

    printf(\"PASS: C99 torture (bitfields, SysV struct-by-value/sret, compound lit, offsetof, 64b switch)\\n\");
    return 0;
}
")

(defun run-torture-tests ()
  (let ((passed 0)
        (total 0))
    (flet ((check (label ok &optional detail)
             (incf total)
             (if ok
                 (progn (incf passed)
                        (format t "PASS: ~A~@[ (~A)~]~%" label detail))
                 (format t "FAIL: ~A~@[ (~A)~]~%" label detail))))
      ;; 1. Compile full C89 torture suite through CANTO 6-layer tower
      (multiple-value-bind (payload errs)
          (compile-c-string *c89-torture-source* :filename "torture.c")
        (check "Vacietis -> CANTO compiled C89 torture suite"
               (and (null errs) (canto.mini:mini-payload-p payload))
               (if errs (first errs)
                   (format nil "~D verified stanzas, ~D real ops, ~D DAG-reordered"
                           (canto.mini:mini-payload-stanza-count payload)
                           (canto.mini:mini-payload-real-ops payload)
                           (canto.mini:mini-payload-dag-reordered payload))))
        (when payload
          (check "Stage 5 computed D12 Tonnetz seals for all C89 stanzas"
                 (= (length (canto.mini:mini-payload-d12-seals payload))
                    (canto.mini:mini-payload-stanza-count payload)))
          (let ((asm (canto.mini:mini-payload-asm-text payload)))
            (check "Emitted x86-64 has sarl/shrl/divl/call *%r10/static linkage"
                   (and (search "sarl" asm)
                        (search "shrl" asm)
                        (search "divl" asm)
                        (search "call *%r10" asm)
                        (not (search ".globl add_fn" asm))
                        (search ".globl sum8" asm))))))
      ;; 2. Verify C goto is blocked by default (E0501) and allowed with --allow-c-goto
      (let ((goto-src "int f(int x) { if (x > 0) goto done; x = 42; done: return x; }"))
        (multiple-value-bind (p1 e1) (compile-c-string goto-src :allow-c-goto nil)
          (declare (ignore p1))
          (check "Legacy C goto blocked by default (E0501 TowerLeakage)"
                 (and e1 (some (lambda (e) (search "E0501" e)) e1))
                 (first e1)))
        (multiple-value-bind (p2 e2) (compile-c-string goto-src :allow-c-goto t)
          (check "Legacy C goto lowered cleanly with --allow-c-goto"
                 (and (null e2) (canto.mini:mini-payload-p p2))
                 (if e2 (first e2)
                     (format nil "~D verified stanzas" (canto.mini:mini-payload-stanza-count p2))))))
      ;; 3. Compile IEEE-754 SSE2 FPU & SysV XMM ABI torture suite
      (multiple-value-bind (fp fe)
          (compile-c-string *fpu-torture-source* :filename "fpu_torture.c")
        (check "Vacietis -> CANTO compiled IEEE-754 SSE2 FPU torture suite"
               (and (null fe) (canto.mini:mini-payload-p fp))
               (if fe (first fe)
                   (format nil "~D verified stanzas, ~D real ops"
                           (canto.mini:mini-payload-stanza-count fp)
                           (canto.mini:mini-payload-real-ops fp))))
        (when fp
          (let ((asm (canto.mini:mini-payload-asm-text fp)))
            (check "Emitted x86-64 has SSE2 addsd/mulsd/ucomisd/cvtsi2sd/movaps"
                   (and (search "addsd" asm)
                        (search "mulsd" asm)
                        (search "ucomisd" asm)
                        (search "cvtsi2sd" asm)
                        (search "movaps" asm))))))
      ;; C99 bitfields, struct-by-value, compound literals, offsetof torture
      (multiple-value-bind (c99p c99e)
          (compile-c-string *c99-torture-source* :filename "c99_torture.c")
        (check "Compile C99 torture (bitfields + SysV struct-by-value/sret + offsetof)"
               (and c99p (null c99e))
               (if c99e (format nil "~S" c99e)
                   (format nil "~D verified stanzas, ~D real ops"
                           (canto.mini:mini-payload-stanza-count c99p)
                           (canto.mini:mini-payload-real-ops c99p))))))
    (format t "~%~D/~D C89 Frontend tests passed.~%" passed total)
    (= passed total)))

;;; ===========================================================================
;;; 6. CLI Entrypoint
;;; ===========================================================================

(defun write-text-file (path text)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))

(defun cli-args ()
  #+sbcl (cdr sb-ext:*posix-argv*)
  #+clisp ext:*args*
  #+ecl (cdr (ext:command-args))
  #-(or sbcl clisp ecl) nil)

(defun exit-with (code)
  #+sbcl (sb-ext:exit :code code)
  #+clisp (ext:exit code)
  #+ecl (ext:quit code)
  #-(or sbcl clisp ecl) code)

(defun emit-midi-outputs (pir-text midi-out midi-strict-out midi-honest-out)
  (when midi-out
    (canto.stage5:compile-pir-to-midi pir-text midi-out
                                      :isa :fixed32
                                      :meter-mode canto.mini:*meter-mode*
                                      :quiet t))
  (when midi-strict-out
    (canto.stage5:compile-pir-to-midi pir-text midi-strict-out
                                      :isa :fixed32
                                      :meter-mode :strict
                                      :quiet t))
  (when midi-honest-out
    (canto.stage5:compile-pir-to-midi pir-text midi-honest-out
                                      :isa :fixed32
                                      :meter-mode :soft
                                      :quiet t)))

(defun main ()
  (let ((args (cli-args))
        (in-file nil)
        (out-s nil)
        (pir-out nil)
        (midi-out nil)
        (midi-strict-out nil)
        (midi-honest-out nil)
        (allow-goto nil)
        (trace nil)
        (mode :compile))
    (loop while args
          for a = (pop args)
          do (cond
               ((string= a "--test") (setf mode :test))
               ((string= a "--emit-torture") (setf mode :emit-torture))
               ((string= a "--emit-fpu-torture") (setf mode :emit-fpu-torture))
               ((string= a "--emit-c99-torture") (setf mode :emit-c99-torture))
               ((string= a "--allow-c-goto") (setf allow-goto t))
               ((or (string= a "--fpic") (string= a "-fPIC") (string= a "-fpic"))
                (setf canto.mini:*pic-mode* t))
               ((string= a "--trace") (setf trace t))
               ((string= a "--meter=strict") (setf canto.mini:*meter-mode* :strict))
               ((string= a "--meter=soft") (setf canto.mini:*meter-mode* :soft))
               ((string= a "--meter")
                (let ((m (pop args)))
                  (setf canto.mini:*meter-mode* (if (string-equal m "soft") :soft :strict))))
               ((string= a "-o") (setf out-s (pop args)))
               ((string= a "--pir") (setf pir-out (pop args)))
               ((string= a "--midi") (setf midi-out (pop args)))
               ((string= a "--midi-strict") (setf midi-strict-out (pop args)))
               ((string= a "--midi-honest") (setf midi-honest-out (pop args)))
               ((null in-file) (setf in-file a))
               ((null out-s) (setf out-s a))))
    (ecase mode
      (:test
       (exit-with (if (run-torture-tests) 0 1)))
      (:emit-torture
       (unless out-s
         (setf out-s in-file))
       (unless out-s
         (format *error-output* "Usage: canto-c-frontend.lisp --emit-torture -o <out.s>~%")
         (exit-with 2))
       (multiple-value-bind (payload errs)
           (compile-c-string *c89-torture-source* :filename "torture.c" :trace trace)
         (when errs
           (dolist (e errs) (format *error-output* "~A~%" e))
           (exit-with 1))
         (write-text-file out-s (canto.mini:mini-payload-asm-text payload))
         (when pir-out (write-text-file pir-out (canto.mini:mini-payload-pir-text payload)))
         (emit-midi-outputs (canto.mini:mini-payload-pir-text payload) midi-out midi-strict-out midi-honest-out)
         (format t "Compiled C89 Torture Suite (~D verified stanzas) -> ~A~%"
                 (canto.mini:mini-payload-stanza-count payload) out-s)
         (exit-with 0)))
      (:emit-fpu-torture
       (unless out-s
         (setf out-s in-file))
       (unless out-s
         (format *error-output* "Usage: canto-c-frontend.lisp --emit-fpu-torture -o <out.s>~%")
         (exit-with 2))
       (multiple-value-bind (payload errs)
           (compile-c-string *fpu-torture-source* :filename "fpu_torture.c" :trace trace)
         (when errs
           (dolist (e errs) (format *error-output* "~A~%" e))
           (exit-with 1))
         (write-text-file out-s (canto.mini:mini-payload-asm-text payload))
         (when pir-out (write-text-file pir-out (canto.mini:mini-payload-pir-text payload)))
         (emit-midi-outputs (canto.mini:mini-payload-pir-text payload) midi-out midi-strict-out midi-honest-out)
         (format t "Compiled FPU Torture Suite (~D verified stanzas) -> ~A~%"
                 (canto.mini:mini-payload-stanza-count payload) out-s)
         (exit-with 0)))
      (:emit-c99-torture
       (unless out-s
         (setf out-s in-file))
       (unless out-s
         (format *error-output* "Usage: canto-c-frontend.lisp --emit-c99-torture -o <out.s>~%")
         (exit-with 2))
       (multiple-value-bind (payload errs)
           (compile-c-string *c99-torture-source* :filename "c99_torture.c" :trace trace)
         (when errs
           (dolist (e errs) (format *error-output* "~A~%" e))
           (exit-with 1))
         (write-text-file out-s (canto.mini:mini-payload-asm-text payload))
         (when pir-out (write-text-file pir-out (canto.mini:mini-payload-pir-text payload)))
         (emit-midi-outputs (canto.mini:mini-payload-pir-text payload) midi-out midi-strict-out midi-honest-out)
         (format t "Compiled C99 Torture Suite (~D verified stanzas) -> ~A~%"
                 (canto.mini:mini-payload-stanza-count payload) out-s)
         (exit-with 0)))
      (:compile
       (unless (and in-file out-s)
         (format *error-output* "Usage: canto-c-frontend.lisp <input.i|input.c> -o <out.s> [--pir <out.pir>] [--midi <out.mid>] [--midi-strict <s.mid>] [--midi-honest <h.mid>] [--allow-c-goto]~%")
         (exit-with 2))
       (multiple-value-bind (payload errs)
           (compile-c-file in-file :allow-c-goto allow-goto :trace trace)
         (when errs
           (dolist (e errs) (format *error-output* "~A~%" e))
           (exit-with 1))
         (write-text-file out-s (canto.mini:mini-payload-asm-text payload))
         (when pir-out (write-text-file pir-out (canto.mini:mini-payload-pir-text payload)))
         (emit-midi-outputs (canto.mini:mini-payload-pir-text payload) midi-out midi-strict-out midi-honest-out)
         (format t "Compiled ~A (~D verified stanzas) -> ~A~%"
                 in-file (canto.mini:mini-payload-stanza-count payload) out-s)
         (exit-with 0))))))

(unless cl-user::*canto-no-main*
  (main))
