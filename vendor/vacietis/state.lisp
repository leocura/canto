;;;; vendor/vacietis/state.lisp
;;;; Vendored & decoupled from vsedach/Vacietis (compiler/state.lisp)
;;;; Original copyright (C) 2010, 2011, 2012 Vladimir Sedach <vsedach@gmail.com>
;;;; Licensed under the LLGPL (see vendor/vacietis/LICENSE).
;;;;
;;;; Pure ANSI Common Lisp — zero Quicklisp / named-readtables / anaphora dependencies.

(defpackage #:vacietis.c
  (:use)
  (:export
   #:void #:char #:short #:int #:long #:float #:double #| _Bool |#
   #:signed #:unsigned #:const #:volatile #:static #:extern #:auto #:register
   #:inline #:restrict
   #:struct #:union #:enum #:typedef #:sizeof
   #:if #:else #:while #:for #:do #:switch #:case #:default
   #:break #:continue #:return #:goto
   #:define #:undef #:include #:ifdef #:ifndef #:elif #:endif #:pragma #:line))

(defpackage #:vacietis
  (:use #:cl)
  (:export
   #:*compiler-state*
   #:compiler-state
   #:make-compiler-state
   #:compiler-state-pp
   #:compiler-state-typedefs
   #:compiler-state-structs
   #:compiler-state-unions
   #:compiler-state-accessors
   #:compiler-state-enums
   #:compiler-state-enum-types
   #:compiler-state-var-types
   #:compiler-state-fn-sigs
   #:compiler-state-include-paths
   ;; C-ABI Types
   #:c-type #:c-type-p
   #:prim-type #:make-prim-type #:prim-type-p #:prim-type-kind #:prim-type-size #:prim-type-signed-p
   #:pointer-to #:make-pointer-to #:pointer-to-p #:pointer-to-type
   #:enum-type #:make-enum-type #:enum-type-p #:enum-type-name #:enum-type-signed-p
   #:struct-type #:make-struct-type #:struct-type-p #:struct-type-name #:struct-type-slots #:struct-type-packed-p
   #:union-type #:make-union-type #:union-type-p #:union-type-name #:union-type-slots #:union-type-packed-p
   #:array-type #:make-array-type #:array-type-p #:array-type-element-type #:array-type-dimensions
   #:fn-ptr-type #:make-fn-ptr-type #:fn-ptr-type-p #:fn-ptr-type-ret-type #:fn-ptr-type-param-types #:fn-ptr-type-variadic-p
   #:type-size #:type-align #:type-signed-p #:c-type-to-mini-type
   ;; Reader entrypoints
   #:*c-readtable*
   #:c-reader-error
   #:read-c-unit-from-string
   #:read-c-unit-from-file))

(in-package #:vacietis)

;;; Minimal ANSI CL anaphoric macros (replacing external anaphora dependency)
(defmacro aif (test then &optional else)
  `(let ((it ,test))
     (if it ,then ,else)))

(defmacro awhen (test &body body)
  `(let ((it ,test))
     (when it ,@body)))

(defmacro acase (keyform &body cases)
  `(let ((it ,keyform))
     (case it ,@cases)))

(defmacro acond (&rest clauses)
  (if (null clauses)
      nil
      (let ((cl1 (car clauses)))
        (if (member (car cl1) '(t otherwise))
            `(progn ,@(cdr cl1))
            `(let ((it ,(car cl1)))
               (if it
                   (progn ,@(cdr cl1))
                   (acond ,@(cdr clauses))))))))

(defvar *compiler-state* nil)

(defstruct compiler-state
  (pp            (make-hash-table :test #'equal))
  (typedefs      (make-hash-table :test #'equal))
  (structs       (make-hash-table :test #'equal))
  (unions        (make-hash-table :test #'equal))
  (accessors     (make-hash-table :test #'equal))
  (enums         (make-hash-table :test #'equal))
  (enum-types    (make-hash-table :test #'equal))
  (var-types     (make-hash-table :test #'equal))
  (fn-sigs       (make-hash-table :test #'equal))
  (include-paths '())
  (anon-counter  0))
