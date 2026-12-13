#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Primitivas de INFERRED: aritmética (+, -, *, add1, sub1) y
;;;;; comparaciones (<, >, zero?), despachadas sobre los argumentos ya
;;;;; evaluados por el intérprete.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 3.2.
;;;;;
;;;;; El tipo de cada primitiva no vive aquí sino en las reglas de
;;;;; tipado (type-of-primitive, en chequeador.rkt).
;***********************************************************************************************************************

(require "sintaxis.rkt")

(provide (all-defined-out))

;apply-primitive: <primitive> (list-of <expressed-value>) -> <expressed-value>
; Despacha una primitiva sobre los argumentos ya evaluados.
(define apply-primitive
  (lambda (prim args)
    (cases primitive prim
      (add-prim () (+ (car args) (cadr args)))
      (substract-prim () (- (car args) (cadr args)))
      (mult-prim () (* (car args) (cadr args)))
      (incr-prim () (+ (car args) 1))
      (decr-prim () (- (car args) 1))
      (zero-test-prim () (zero? (car args)))
      (menor-prim () (< (car args) (cadr args)))
      (mayor-prim () (> (car args) (cadr args))))))

;***********************************************************************************************************************
;***********************************************************************************************************************
