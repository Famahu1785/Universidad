#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Primitivas de SIMPLE-OBJECTS: aritmética, prueba de cero y
;;;;; operaciones de lista, despachadas sobre el datatype `primitive`
;;;;; que genera la gramática.
;;;;;
;;;;; Convención de booleanos del lenguaje: 1 = verdadero, 0 = falso.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 3.2.
;***********************************************************************************************************************

(require "sintaxis.rkt")

(provide (all-defined-out))

;apply-primitive: <primitive> (list-of <expressed-value>) -> <expressed-value>
; Despacha una primitiva sobre los argumentos ya evaluados. Las
; primitivas relacionales retornan 1/0 siguiendo la convención
; legacy de booleanos. + y * son n-arias, siguiendo la convención de
; EOPL §9 que aparece en los ejemplos del capítulo.
(define apply-primitive
  (lambda (prim args)
    (cases primitive prim
      (add-prim  () (apply + args))
      (subtract-prim () (- (car args) (cadr args)))
      (mult-prim  () (apply * args))
      (incr-prim  () (+ (car args) 1))
      (decr-prim  () (- (car args) 1))
      (zero-test-prim () (if (zero? (car args)) 1 0))
      (list-prim () args)               ;already a list
      (nil-prim () '())
      (car-prim () (car (car args)))
      (cdr-prim () (cdr (car args)))
      (cons-prim () (cons (car args) (cadr args)))
      (null?-prim () (if (null? (car args)) 1 0))
      )))

;true-value?: <expressed-value> -> <boolean>
; LEGACY: helper estilo C ("cero es falso, todo lo demás verdadero").
; La cláusula if-exp de eval-expression NO usa este helper; aplica el
; chequeo explícito a 0/1 según la regla del curso. Se conserva por
; compatibilidad con material previo.
(define true-value?
  (lambda (x)
    (not (zero? x))))

;***********************************************************************************************************************
;***********************************************************************************************************************
