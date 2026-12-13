#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Declaraciones de clase y de método de SIMPLE-OBJECTS: el TAD
;;;;; `part`, la construcción de objetos como lista de partes, el
;;;;; ambiente global de clases y los selectores sobre class-decl,
;;;;; method-decl y part.
;;;;;
;;;;; Un objeto es una LISTA de partes, desde la clase real hasta
;;;;; `object`, que se representa por la lista vacía. Cada parte tiene
;;;;; la forma (a-part class-name lista-de-referencias).
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 9.3 (Inheritance Using Lists of
;;;;; Parts), Figuras 9.5 y 9.6.
;***********************************************************************************************************************

(require "sintaxis.rkt")
(require "ambiente.rkt")
(require "almacen.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;********************************    TAD `part` y construcción de objetos    ******************************************
;***********************************************************************************************************************

;; Una PARTE corresponde a una clase de la cadena de herencia. Almacena
;; el nombre de la clase y las referencias de sus campos. Un OBJETO es una
;; LISTA de partes, desde la clase real hasta `object`. La lista vacía
;; representa `object`.

(define-datatype part part?
  (a-part
    (class-name symbol?)
    (fields (list-of reference?))))

;new-object: <symbol> -> <object>
; Construye recursivamente la cadena de partes desde `class-name`
; hacia su super-clase, deteniéndose en `object`. Cada parte arranca
; con su vector de campos sin inicializar (`make-vector` los pone en
; cero por defecto).
(define new-object
  (lambda (class-name)
    (if (eqv? class-name 'object)
      '()
      (let ((c-decl (lookup-class class-name)))
        (cons
          (make-first-part c-decl)
          (new-object (class-decl->super-name c-decl)))))))

(define make-first-part
  (lambda (c-decl)
    (a-part
      (class-decl->class-name c-decl)
      (map (lambda (id) (newref 'campo-sin-inicializar))
           (class-decl->field-ids c-decl)))))

;view-object-as: <object> <symbol> -> <object>
; Recorta la lista de partes hasta dejar como cabeza la parte de la
; clase `class-name`. Sirve para que apply-method "vea" el objeto desde
; el punto de vista de la clase donde se encontró el método.
(define view-object-as
  (lambda (parts class-name)
    (if (eqv? (part->class-name (car parts)) class-name)
      parts
      (view-object-as (cdr parts) class-name))))

;build-field-env: construye un ambiente donde cada campo es accesible
; por su nombre, pero los valores de cada parte se comparten POR
; REFERENCIA a través de extend-env-refs. Mutar un campo en el cuerpo
; del método cambia el vector de la parte correspondiente del objeto.
(define build-field-env
  (lambda (parts)
    (if (null? parts)
      (empty-env)
      (extend-env-refs
        (part->field-ids (car parts))
        (part->fields    (car parts))
        (build-field-env (cdr parts))))))

;lookup-method-decl: busca un método dentro de la lista de método-decls
; de una sola clase (no recorre la jerarquía). Retorna #f si no aparece.
(define lookup-method-decl
  (lambda (m-name m-decls)
    (cond
      ((null? m-decls) #f)
      ((eqv? m-name (method-decl->method-name (car m-decls)))
       (car m-decls))
      (else (lookup-method-decl m-name (cdr m-decls))))))

;***********************************************************************************************************************
;***********************************************************************************************************************


;***********************************************************************************************************************
;****************************   Ambiente de clases y selectores    *****************************************************
;***********************************************************************************************************************

;; The class env es la lista de declaraciones de clase recibidas en el
;; programa. `elaborate-class-decls!` simplemente la guarda; en la
;; representación SIMPLE no hace falta ningún preprocesamiento extra
;; (a diferencia de la representación PLANA, que precalcula offsets).

(define the-class-env '())

(define elaborate-class-decls!
  (lambda (c-decls)
    (set! the-class-env c-decls)))

(define lookup-class
  (lambda (name)
    (let loop ((env the-class-env))
      (cond
        ((null? env)
         (eopl:error 'lookup-class
           "Unknown class ~s" name))
        ((eqv? (class-decl->class-name (car env)) name) (car env))
        (else (loop (cdr env)))))))

;; --- Selectores sobre class-decl, method-decl, part ------------------

(define class-decl->class-name
  (lambda (c-decl)
    (cases class-decl c-decl
      (a-class-decl (class-name super-name field-ids m-decls)
        class-name))))

(define class-decl->super-name
  (lambda (c-decl)
    (cases class-decl c-decl
      (a-class-decl (class-name super-name field-ids m-decls)
        super-name))))

(define class-decl->field-ids
  (lambda (c-decl)
    (cases class-decl c-decl
      (a-class-decl (class-name super-name field-ids m-decls)
        field-ids))))

(define class-decl->method-decls
  (lambda (c-decl)
    (cases class-decl c-decl
      (a-class-decl (class-name super-name field-ids m-decls)
        m-decls))))

(define method-decl->method-name
  (lambda (md)
    (cases method-decl md
      (a-method-decl (method-name ids body) method-name))))

(define method-decl->ids
  (lambda (md)
    (cases method-decl md
      (a-method-decl (method-name ids body) ids))))

(define method-decl->body
  (lambda (md)
    (cases method-decl md
      (a-method-decl (method-name ids body) body))))

(define method-decls->method-names
  (lambda (mds)
    (map method-decl->method-name mds)))

(define part->class-name
  (lambda (prt)
    (cases part prt
      (a-part (class-name fields)
        class-name))))

(define part->fields
  (lambda (prt)
    (cases part prt
      (a-part (class-name fields)
        fields))))

(define part->field-ids
  (lambda (part)
    (class-decl->field-ids (part->class-decl part))))

(define part->class-decl
  (lambda (part)
    (lookup-class (part->class-name part))))

(define part->method-decls
  (lambda (part)
    (class-decl->method-decls (part->class-decl part))))

(define part->super-name
  (lambda (part)
    (class-decl->super-name (part->class-decl part))))

(define class-name->method-decls
  (lambda (class-name)
    (class-decl->method-decls (lookup-class class-name))))

(define class-name->super-name
  (lambda (class-name)
    (class-decl->super-name (lookup-class class-name))))

(define object->class-name
  (lambda (parts)
    (part->class-name (car parts))))

;***********************************************************************************************************************
;***********************************************************************************************************************
