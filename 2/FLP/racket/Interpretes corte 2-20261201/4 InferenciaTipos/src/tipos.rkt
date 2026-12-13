#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; TAD `type` de INFERRED y TAD ambiente de tipos.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 7.3 y Figura 7.6.
;;;;;
;;;;; Trae el datatype `type` con sus tres variantes, las constantes
;;;;; int-type y bool-type, la generación de variables de tipo frescas,
;;;;; los selectores y predicados sobre el TAD, la expansión de
;;;;; expresiones de tipo (concretas y opcionales), la representación
;;;;; externa legible y el ambiente de tipos con su búsqueda.
;;;;;
;;;;; Las reglas de tipado y el unificador no viven aquí: están en
;;;;; chequeador.rkt.
;***********************************************************************************************************************

(require "sintaxis.rkt")
(require "ambiente.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;************************************    TAD `type`    *****************************************************************
;***********************************************************************************************************************

;; TAD `type` extendido con `tvar-type` (Figura 7.6, EOPL):
;;   - atomic-type: tipos base (int, bool).
;;   - proc-type:   tipos de procedimientos.
;;   - tvar-type:   variable de tipo de asignación única, representada
;;                  por un par (número-serial, contenedor). El
;;                  contenedor es un vector de tamaño 1 que arranca con
;;                  '(), y se llena (a lo sumo una vez) cuando la
;;                  unificación deduce su valor.

(define-datatype type type?
  (atomic-type (name symbol?))
  (proc-type
    (arg-types (list-of type?))
    (result-type type?))
  (tvar-type
    (serial-number integer?)
    (container vector?)))

;***********************************************************************************************************************
;****************************************************  Tipos  **********************************************************
;***********************************************************************************************************************

;; Constantes de tipos atómicos.
(define int-type
  (atomic-type 'int))
(define bool-type
  (atomic-type 'bool))

; expand-type-expression: <type-exp> -> <type>
; Convierte una expresión de tipo concreta (sin huecos) en un tipo.
(define expand-type-expression
  (lambda (texp)
    (cases type-exp texp
      (int-type-exp () int-type)
      (bool-type-exp () bool-type)
      (proc-type-exp (arg-texps result-texp)
                     (proc-type
                      (expand-type-expressions arg-texps)
                      (expand-type-expression result-texp))))))

(define expand-type-expressions
  (lambda (texps)
    (map expand-type-expression texps)))


;fresh-tvar: -> <type>
; Genera una nueva variable de tipo. El número serial es local al
; closure y se incrementa con cada llamado, por lo cual cada tvar es
; única en toda la sesión. El contenedor arranca con '() (vacío).
(define fresh-tvar
  (let ((serial-number 0))
    (lambda ()
      (set! serial-number (+ 1 serial-number))
      (tvar-type serial-number (vector '())))))

;tvar-non-empty?: <type> -> <boolean>
; Verdadero si el contenedor de la tvar guarda un tipo (es decir, si
; la unificación ya la asignó); falso si sigue con '().
(define tvar-non-empty?
  (lambda (ty)
    (not (null? (vector-ref (tvar-type->container ty) 0)))))

;expand-optional-type-expressions: (list-of <optional-type-exp>) <tenv>
;                                   -> (list-of <type>)
; Mapea expand-optional-type-expression sobre la lista.
(define expand-optional-type-expressions
  (lambda (otexps tenv)
    (map
      (lambda (otexp)
        (expand-optional-type-expression otexp tenv))
      otexps)))

; expand-optional-type-expression: <optional-type-exp> <tenv> -> <type>
; Si el programador escribió `?`, emite una tvar fresca; si escribió
; un tipo concreto, delega en expand-type-expression.
(define expand-optional-type-expression
  (lambda (otexp tenv)
    (cases optional-type-exp otexp
      (no-type-exp () (fresh-tvar))
      (a-type-exp (texp) (expand-type-expression texp)))))


;; --- Selectores y predicados sobre el TAD `type` ---------------------

;tvar->contents: <tvar-type> -> <type>
; Lectura del contenedor (presupone tvar llena).
(define tvar->contents
  (lambda (ty)
    (vector-ref (tvar-type->container ty) 0)))

;tvar-set-contents!: <tvar-type> <type> -> <void>
; Escritura única del contenedor. La encapsulación de set! aquí es
; la que materializa la asignación única durante la unificación.
(define tvar-set-contents!
  (lambda (ty val)
    (vector-set! (tvar-type->container ty) 0 val)))

;atomic-type?: <type> -> <boolean>
(define atomic-type?
  (lambda (ty)
    (cases type ty
      (atomic-type (name) #t)
      (else #f))))

;proc-type?: <type> -> <boolean>
(define proc-type?
  (lambda (ty)
    (cases type ty
      (proc-type (arg-types result-type) #t)
      (else #f))))

;tvar-type?: <type> -> <boolean>
(define tvar-type?
  (lambda (ty)
    (cases type ty
      (tvar-type (sn cont) #t)
      (else #f))))

;atomic-type->name: <atomic-type> -> <symbol>
(define atomic-type->name
  (lambda (ty)
    (cases type ty
      (atomic-type (name) name)
      (else (eopl:error 'atomic-type->name
              "Not an atomic type: ~s" ty)))))

;proc-type->arg-types: <proc-type> -> (list-of <type>)
(define proc-type->arg-types
  (lambda (ty)
    (cases type ty
      (proc-type (arg-types result-type) arg-types)
      (else (eopl:error 'proc-type->arg-types
              "Not a proc type: ~s" ty)))))

;proc-type->result-type: <proc-type> -> <type>
(define proc-type->result-type
  (lambda (ty)
    (cases type ty
      (proc-type (arg-types result-type) result-type)
      (else (eopl:error 'proc-type->arg-types
              "Not a proc type: ~s" ty)))))

;tvar-type->serial-number: <tvar-type> -> <integer>
(define tvar-type->serial-number
  (lambda (ty)
    (cases type ty
      (tvar-type (sn c) sn)
      (else (eopl:error 'tvar-type->serial-number
              "Not a tvar-type: ~s" ty)))))

;tvar-type->container: <tvar-type> -> <vector>
(define tvar-type->container
  (lambda (ty)
    (cases type ty
      (tvar-type (sn vec) vec)
      (else (eopl:error 'tvar-type->container
              "Not a tvar-type: ~s" ty)))))

;; --- Representación externa de tipos ---------------------------------

;type-to-external-form: <type> -> <symbol> | (list-of <symbol>)
; Devuelve una representación legible. Para tvar-type:
;   - llena: se imprime el contenido (zonking).
;   - vacía: se imprime como `tvarN` con N el número serial.
(define type-to-external-form
  (lambda (ty)
    (cases type ty
      (atomic-type (name) name)
      (proc-type (arg-types result-type)
                 (append
                  (arg-types-to-external-form arg-types)
                  '(->)
                  (list (type-to-external-form result-type))))
      (tvar-type (serial-number container)
        (if (tvar-non-empty? ty)
          (type-to-external-form (tvar->contents ty))
          (string->symbol
            (string-append
              "tvar"
              (number->string serial-number))))))))

(define arg-types-to-external-form
  (lambda (types)
    (if (null? types)
        '()
        (if (null? (cdr types))
            (list (type-to-external-form (car types)))
            (cons
             (type-to-external-form (car types))
             (cons '*
                   (arg-types-to-external-form (cdr types))))))))

;***********************************************************************************************************************
;********************************************    Ambientes de tipos    *************************************************
;***********************************************************************************************************************

;; TAD ambiente de tipos: igual estructura que el ambiente de valores
;; pero con valores de tipo `type`. No requiere variante recursiva
;; porque la regla del letrec arma el ambiente en un único paso con
;; todos los nombres antes de tipar los cuerpos.

(define-datatype type-environment type-environment?
  (empty-tenv-record)
  (extended-tenv-record
    (syms (list-of symbol?))
    (vals (list-of type?))
    (tenv type-environment?)))

(define empty-tenv empty-tenv-record)
(define extend-tenv extended-tenv-record)

(define apply-tenv
  (lambda (tenv sym)
    (cases type-environment tenv
      (empty-tenv-record ()
        (eopl:error 'apply-tenv "Unbound variable ~s" sym))
      (extended-tenv-record (syms vals env)
        (let ((pos (list-find-position sym syms)))
          (if (number? pos)
            (list-ref vals pos)
            (apply-tenv env sym)))))))

;***********************************************************************************************************************
;***********************************************************************************************************************
