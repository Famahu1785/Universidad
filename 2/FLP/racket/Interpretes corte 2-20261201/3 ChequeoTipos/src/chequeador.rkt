#lang eopl

;Autores: Carlos Andrés Delgado S

;***********************************************************************************************************************
;;;;; Chequeador estático de tipos: las reglas de tipamiento de CHECKED, una
;;;;; por forma de expresión, y el cálculo del tipo de un programa completo.
;;;;;
;;;;; Referencia: Friedman & Wand, EOPL 3rd ed., Sección 7.1, Figuras 7.4 y 7.5.

(require "sintaxis.rkt"
         "tipos.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;*************************************************   Type Checker     **************************************************
;***********************************************************************************************************************

;type-of-program: <program> -> <type>
; Calcula el tipo de un programa CHECKED, usando el ambiente de tipos
; vacío como base (Figura 7.5, EOPL). Lanza eopl:error si el programa
; viola alguna regla de tipamiento de la Figura 7.4.
(define type-of-program
  (lambda (pgm)
    (cases program pgm
      (a-program (exp) (type-of-expression exp (empty-tenv))))))

;type-of-expression: <expression> <type-environment> -> <type>
; Implementa una a una las reglas de tipamiento de la Figura 7.4 de
; EOPL. La cláusula if-exp es el correlato estático de la regla
; obligatoria del curso para if-exp: exige test booleano y ramas del
; mismo tipo, abortando con eopl:error vía check-equal-type!.
(define type-of-expression
  (lambda (exp tenv)
    (cases expression exp
      (lit-exp (number)
               int-type)
      (true-exp ()
                bool-type)
      (false-exp ()
                 bool-type)
      (var-exp (id)
               (apply-tenv tenv id))
      (if-exp (test-exp true-exp false-exp)
              (let ((test-type (type-of-expression test-exp tenv))
                    (false-type (type-of-expression false-exp tenv))
                    (true-type (type-of-expression true-exp tenv)))
                (check-equal-type! test-type bool-type test-exp)
                (check-equal-type! true-type false-type exp)
                true-type))
      (proc-exp (texps ids body)
                (type-of-proc-exp texps ids body tenv))
      (primapp-exp (prim rands)
                   (type-of-application
                    (type-of-primitive prim)
                    (types-of-expressions rands tenv)
                    prim rands exp))
      (app-exp (rator rands)
               (type-of-application
                (type-of-expression rator tenv)
                (types-of-expressions rands tenv)
                rator rands exp))
      (let-exp (ids rands body)
               (type-of-let-exp ids rands body tenv))
      (letrec-exp (result-texps proc-names texpss idss bodies letrec-body)
                  (type-of-letrec-exp result-texps proc-names texpss idss bodies
                                      letrec-body tenv)))))

;check-equal-type!: <type> <type> <expression> -> #t
; Verifica que t1 y t2 sean iguales; aborta con eopl:error si no lo son.
(define check-equal-type!
  (lambda (t1 t2 exp)
    (if (not (equal? t1 t2))
        (eopl:error 'check-equal-type!
                    "Types didn’t match: ~s != ~s in~%~s"
                    (type-to-external-form t1)
                    (type-to-external-form t2)
                    exp)
        #t)))

;type-to-external-form: <type> -> <symbol> | (list-of <symbol>)
; Convierte un tipo en una representación legible (lista o símbolo).
(define type-to-external-form
  (lambda (ty)
    (cases type ty
      (atomic-type (name) name)
      (proc-type (arg-types result-type)
                 (append
                  (arg-types-to-external-form arg-types)
                  '(->)
                  (list (type-to-external-form result-type)))))))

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

;type-of-proc-exp: (list-of <type-exp>) (list-of <symbol>) <expression> <tenv> -> <type>
; Calcula el tipo de una expresión proc-exp anotada.
(define type-of-proc-exp
  (lambda (texps ids body tenv)
    (let ((arg-types (expand-type-expressions texps)))
      (let ((result-type
             (type-of-expression body
                                 (extend-tenv ids arg-types tenv))))
        (proc-type arg-types result-type)))))

;type-of-application: <type> (list-of <type>) <expression> (list-of <expression>) <expression> -> <type>
; Calcula el tipo de una aplicación, verificando aridad y compatibilidad de tipos.
(define type-of-application
  (lambda (rator-type rand-types rator rands exp)
    (cases type rator-type
      (proc-type (arg-types result-type)
                 (if (= (length arg-types) (length rand-types))
                     (begin
                       (for-each
                        check-equal-type!
                        rand-types arg-types rands)
                       result-type)
                     (eopl:error 'type-of-expression
                                 (string-append
                                  "Wrong number of arguments in expression ~s:"
                                  "~%expected ~s~%got ~s")
                                 exp
                                 (map type-to-external-form arg-types)
                                 (map type-to-external-form rand-types))))
      (else
       (eopl:error 'type-of-expression
                   "Rator not a proc type:~%~s~%had rator type ~s"
                   rator (type-to-external-form rator-type))))))

;type-of-primitive: <primitive> -> <type>
; Asigna a cada primitiva su tipo procedimiento.
(define type-of-primitive
  (lambda (prim)
    (cases primitive prim
      (add-prim ()
                (proc-type (list int-type int-type) int-type))
      (substract-prim ()
                      (proc-type (list int-type int-type) int-type))
      (mult-prim ()
                 (proc-type (list int-type int-type) int-type))
      (incr-prim ()
                 (proc-type (list int-type) int-type))
      (decr-prim ()
                 (proc-type (list int-type) int-type))
      (menor-prim ()
                  (proc-type (list int-type int-type) bool-type))
      (mayor-prim ()
                  (proc-type (list int-type int-type) bool-type))
      (and-prim () (proc-type (list bool-type bool-type) bool-type))
      (zero-test-prim ()
                      (proc-type (list int-type) bool-type)))))

;types-of-expressions: (list-of <expression>) <tenv> -> (list-of <type>)
; Aplica type-of-expression a cada expresión de la lista.
(define types-of-expressions
  (lambda (rands tenv)
    (map (lambda (exp) (type-of-expression exp tenv)) rands)))

;type-of-let-exp: (list-of <symbol>) (list-of <expression>) <expression> <tenv> -> <type>
; Calcula el tipo de una expresión let-exp.
(define type-of-let-exp
  (lambda (ids rands body tenv)
    (let ((tenv-for-body
           (extend-tenv
            ids
            (types-of-expressions rands tenv)
            tenv)))
      (type-of-expression body tenv-for-body))))

;type-of-letrec-exp: (list-of <type-exp>) (list-of <symbol>)
;                     (list-of (list-of <type-exp>)) (list-of (list-of <symbol>))
;                     (list-of <expression>) <expression> <tenv> -> <type>
; Calcula el tipo de una expresión letrec-exp con anotaciones.
(define type-of-letrec-exp
  (lambda (result-texps proc-names texpss idss bodies letrec-body tenv)
    (let ((arg-typess (map (lambda (texps)
                             (expand-type-expressions texps))
                           texpss))
          (result-types (expand-type-expressions result-texps)))
      (let ((the-proc-types
             (map proc-type arg-typess result-types)))
        (let ((tenv-for-body
               (extend-tenv proc-names the-proc-types tenv)))
          (for-each
           (lambda (ids arg-types body result-type)
             (check-equal-type!
              (type-of-expression
               body
               (extend-tenv ids arg-types tenv-for-body))
              result-type
              body))
           idss arg-typess bodies result-types)
          (type-of-expression letrec-body tenv-for-body))))))
