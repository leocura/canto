;;;; vendor/vacietis/type.lisp
;;;; Vendored & remodeled from vsedach/Vacietis (compiler/type.lisp)
;;;; Original copyright (C) 2010, 2011, 2012 Vladimir Sedach <vsedach@gmail.com>
;;;; Licensed under the LLGPL (see vendor/vacietis/LICENSE).
;;;;
;;;; Replaces Vacietis's Zeta-C 1-word object model with real System V AMD64 C-ABI
;;;; sizes, alignments, signedness, union-type, and fn-ptr-type.

(in-package #:vacietis)

(defparameter *basic-c-type-names*
  '("void" "char" "short" "int" "long" "float" "double" "_Bool" "bool"
    "_Float32" "_Float64" "_Float128" "_Float32x" "_Float64x"
    "__builtin_va_list" "__int128"))

(defparameter *type-qualifier-names*
  '("static" "const" "signed" "unsigned" "extern" "auto" "register" "volatile"
    "inline" "__inline" "__inline__" "restrict" "__restrict" "__restrict__"
    "__extension__" "_Noreturn" "__const" "__volatile__" "__signed__"))

(defstruct c-type
  (const-p nil))

(defstruct (prim-type (:include c-type))
  kind      ; :void :i8 :u8 :i16 :u16 :i32 :u32 :i64 :u64 :f32 :f64
  size      ; byte size (0, 1, 2, 4, 8)
  signed-p  ; boolean
  (c-rank nil)) ; optional C rank qualifier (:char :schar :uchar :long :llong) for _Generic

(defstruct (pointer-to (:include c-type))
  type)

(defstruct (enum-type (:include c-type))
  name
  (signed-p t))

(defstruct (struct-type (:include c-type))
  name
  slots     ; list of (slot-name-string . c-type)
  packed-p)

(defstruct (union-type (:include c-type))
  name
  slots     ; list of (slot-name-string . c-type)
  packed-p)

(defstruct (array-type (:include c-type))
  element-type
  dimensions) ; list of integers (or NIL for unsized/flexible array)

(defstruct (fn-ptr-type (:include c-type))
  ret-type
  param-types ; list of c-type
  variadic-p)

(defun make-c-prim (kind)
  (ecase kind
    (:void (make-prim-type :kind :void :size 0 :signed-p nil))
    (:bool (make-prim-type :kind :bool :size 1 :signed-p nil))
    (:i8   (make-prim-type :kind :i8   :size 1 :signed-p t))
    (:u8   (make-prim-type :kind :u8   :size 1 :signed-p nil))
    (:i16  (make-prim-type :kind :i16  :size 2 :signed-p t))
    (:u16  (make-prim-type :kind :u16  :size 2 :signed-p nil))
    (:i32  (make-prim-type :kind :i32  :size 4 :signed-p t))
    (:u32  (make-prim-type :kind :u32  :size 4 :signed-p nil))
    (:i64  (make-prim-type :kind :i64  :size 8 :signed-p t))
    (:u64  (make-prim-type :kind :u64  :size 8 :signed-p nil))
    (:f32  (make-prim-type :kind :f32  :size 4 :signed-p t))
    (:f64  (make-prim-type :kind :f64  :size 8 :signed-p t))
    (:f80  (make-prim-type :kind :f80  :size 16 :signed-p t))))

(defun align-up-bytes (n align)
  (if (<= align 1)
      n
      (* align (ceiling n align))))

(defun resolve-named-aggregate (type)
  (cond
    ((and (struct-type-p type) (null (struct-type-slots type)) (struct-type-name type) *compiler-state*)
     (or (gethash (struct-type-name type) (compiler-state-structs *compiler-state*)) type))
    ((and (union-type-p type) (null (union-type-slots type)) (union-type-name type) *compiler-state*)
     (or (gethash (union-type-name type) (compiler-state-unions *compiler-state*)) type))
    (t type)))

(defun type-signed-p (type)
  (cond
    ((prim-type-p type)   (prim-type-signed-p type))
    ((enum-type-p type)   (enum-type-signed-p type))
    ((pointer-to-p type)  nil)
    ((fn-ptr-type-p type) nil)
    (t nil)))

(defun slot-name (slot)
  (car slot))

(defun slot-type (slot)
  "Extract the c-type from either (name . c-type) or (name c-type . bit-width)."
  (if (consp (cdr slot)) (cadr slot) (cdr slot)))

(defun slot-bit-width (slot)
  "Return integer bit-width if SLOT is a bitfield, or NIL."
  (if (consp (cdr slot)) (cddr slot) nil))

(defun type-align (type)
  (let ((ty (resolve-named-aggregate type)))
    (cond
      ((null ty)            4)
      ((prim-type-p ty)     (max 1 (prim-type-size ty)))
      ((enum-type-p ty)     4)
      ((pointer-to-p ty)    8)
      ((fn-ptr-type-p ty)   8)
      ((array-type-p ty)    (type-align (array-type-element-type ty)))
      ((struct-type-p ty)
       (if (struct-type-packed-p ty)
           1
           (let ((max-al 1))
             (dolist (slot (struct-type-slots ty) max-al)
               (let ((bw (slot-bit-width slot))
                     (nm (slot-name slot)))
                 ;; Unnamed bitfields do not affect struct alignment in SysV AMD64
                 (unless (and bw (null nm))
                   (setf max-al (max max-al (type-align (slot-type slot))))))))))
      ((union-type-p ty)
       (if (union-type-packed-p ty)
           1
           (let ((max-al 1))
             (dolist (slot (union-type-slots ty) max-al)
               (let ((bw (slot-bit-width slot))
                     (nm (slot-name slot)))
                 (unless (and bw (null nm))
                   (setf max-al (max max-al (type-align (slot-type slot))))))))))
      (t 8))))

(defun type-size (type)
  "Compute real System V AMD64 C-ABI byte size (including SysV bitfield packing)."
  (let ((ty (resolve-named-aggregate type)))
    (cond
      ((null ty)            0)
      ((prim-type-p ty)     (prim-type-size ty))
      ((enum-type-p ty)     4)
      ((pointer-to-p ty)    8)
      ((fn-ptr-type-p ty)   8)
      ((array-type-p ty)
       (let ((elem-sz (type-size (array-type-element-type ty)))
             (dims    (array-type-dimensions ty)))
         (if (and dims (every #'integerp dims))
             (apply #'* elem-sz dims)
             8)))
      ((struct-type-p ty)
       (let ((bit-off 0)
             (max-al 1)
             (packed (struct-type-packed-p ty)))
         (dolist (slot (struct-type-slots ty))
           (let* ((nm  (slot-name slot))
                  (sty (slot-type slot))
                  (bw  (slot-bit-width slot))
                  (al  (if packed 1 (type-align sty)))
                  (sz  (type-size sty)))
             (cond
               ((null bw)
                (setf bit-off (align-up-bytes bit-off (* 8 al)))
                (when (> al max-al) (setf max-al al))
                (incf bit-off (* 8 sz)))
               ((= bw 0)
                ;; Zero-width bitfield aligns to next storage unit boundary
                (let ((ubits (max 8 (* 8 (max 1 sz)))))
                  (setf bit-off (align-up-bytes bit-off ubits))))
               (t
                (when (and nm (> al max-al)) (setf max-al al))
                (let ((ubits (max 8 (* 8 (max 1 sz)))))
                  (unless packed
                    (let ((unit-start (* ubits (floor bit-off ubits))))
                      (when (> (+ (- bit-off unit-start) bw) ubits)
                        (setf bit-off (+ unit-start ubits)))))
                  (incf bit-off bw))))))
         (if (null (struct-type-slots ty))
             0
             (max 1 (align-up-bytes (ceiling bit-off 8) (if packed 1 max-al))))))
      ((union-type-p ty)
       ;; All union members start at offset 0; size is aligned max member size
       (let ((max-sz 0)
             (max-al 1)
             (packed (union-type-packed-p ty)))
         (dolist (slot (union-type-slots ty))
           (let* ((nm  (slot-name slot))
                  (sty (slot-type slot))
                  (bw  (slot-bit-width slot))
                  (al  (if packed 1 (type-align sty)))
                  (sz  (type-size sty)))
             (unless (and bw (null nm))
               (when (> al max-al) (setf max-al al)))
             (when (> sz max-sz) (setf max-sz sz))))
         (max 1 (align-up-bytes max-sz (if packed 1 max-al)))))
      (t 4))))


(defun struct-member-offset-and-type (type field-name)
  "Compute SysV AMD64 byte offset and c-type of FIELD-NAME inside struct/union TYPE.
Returns (values byte-offset field-c-type) or (values nil nil) if not found."
  (let ((ty (resolve-named-aggregate type)))
    (cond
      ((struct-type-p ty)
       (let ((bit-off 0)
             (packed (struct-type-packed-p ty)))
         (dolist (slot (struct-type-slots ty) (values nil nil))
           (let* ((nm  (slot-name slot))
                  (sty (slot-type slot))
                  (bw  (slot-bit-width slot))
                  (al  (if packed 1 (type-align sty)))
                  (sz  (type-size sty)))
             (cond
               ((null bw)
                (setf bit-off (align-up-bytes bit-off (* 8 al)))
                (when (and nm (equal nm field-name))
                  (return (values (floor bit-off 8) sty)))
                (when (and (null nm) (or (struct-type-p (resolve-named-aggregate sty))
                                         (union-type-p (resolve-named-aggregate sty))))
                  (multiple-value-bind (sub-off sub-ty)
                      (struct-member-offset-and-type sty field-name)
                    (when sub-off
                      (return (values (+ (floor bit-off 8) sub-off) sub-ty)))))
                (incf bit-off (* 8 sz)))
               ((= bw 0)
                (let ((ubits (max 8 (* 8 (max 1 sz)))))
                  (setf bit-off (align-up-bytes bit-off ubits))))
               (t
                (let ((ubits (max 8 (* 8 (max 1 sz)))))
                  (unless packed
                    (let ((unit-start (* ubits (floor bit-off ubits))))
                      (when (> (+ (- bit-off unit-start) bw) ubits)
                        (setf bit-off (+ unit-start ubits)))))
                  (when (and nm (equal nm field-name))
                    (return (values (floor bit-off 8) sty)))
                  (incf bit-off bw))))))))
      ((union-type-p ty)
       (dolist (slot (union-type-slots ty) (values nil nil))
         (let ((nm  (slot-name slot))
               (sty (slot-type slot)))
           (when (and nm (equal nm field-name))
             (return (values 0 sty)))
           (when (and (null nm) (or (struct-type-p (resolve-named-aggregate sty))
                                    (union-type-p (resolve-named-aggregate sty))))
             (multiple-value-bind (sub-off sub-ty)
                 (struct-member-offset-and-type sty field-name)
               (when sub-off
                 (return (values sub-off sub-ty))))))))
      (t (values nil nil)))))

(defun c-type-to-mini-type (type)
  "Convert a Vacietis SysV AMD64 C-ABI type into a CANTO MiniSurface type form."
  (cond
    ((null type) '(:i32))
    ((prim-type-p type)
     (case (prim-type-kind type)
       (:void '(:void))
       (:bool '(:bool))
       (:i8   '(:i8))
       (:u8   '(:u8))
       (:i16  '(:i16))
       (:u16  '(:u16))
       (:i32  '(:i32))
       (:u32  '(:u32))
       (:i64  '(:i64))
       (:u64  '(:u64))
       (:f32  '(:f32))
       (:f64  '(:f64))
       (:f80  '(:f80))
       (otherwise '(:i32))))
    ((enum-type-p type) (if (enum-type-signed-p type) '(:i32) '(:u32)))
    ((pointer-to-p type)
     `(:ptr ,(c-type-to-mini-type (pointer-to-type type))))
    ((fn-ptr-type-p type)
     `(:fn-ptr ,(c-type-to-mini-type (fn-ptr-type-ret-type type))
               (:params ,@(mapcar #'c-type-to-mini-type (fn-ptr-type-param-types type)))
               ,(if (fn-ptr-type-variadic-p type) :variadic :fixed)))
    ((struct-type-p type)
     `(:struct ,(struct-type-name type)))
    ((union-type-p type)
     `(:union ,(union-type-name type)))
    ((array-type-p type)
     (let ((elem (c-type-to-mini-type (array-type-element-type type)))
           (dims (array-type-dimensions type)))
       (if dims
           (reduce (lambda (inner dim) `(:array ,inner ,(if (integerp dim) dim 0)))
                   (reverse dims)
                   :initial-value elem)
           `(:array ,elem 0))))
    (t '(:i32))))
