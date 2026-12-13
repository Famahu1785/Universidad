#lang eopl

;Autores: Carlos Andrés Delgado S

;***********************************************************************************************************************
;;;;; Primitivas del lenguaje CHECKED: despacho de cada operador sobre los
;;;;; argumentos ya evaluados.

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
      (menor-prim () (< (car args) (cadr args)))
      (mayor-prim () (> (car args) (cadr args)))
      (and-prim () (and (car args) (cadr args)))
      (zero-test-prim () (zero? (car args))))))

;true-value?: <expressed-value> -> <boolean>
; LEGACY: helper estilo C ("cero es falso, todo lo demás verdadero").
; CHECKED es estrictamente booleano: la cláusula if-exp de
; eval-expression usa boolean? + el test directo. Este helper se
; conserva por compatibilidad con material previo y NO se invoca
; desde el intérprete actual.
(define true-value?
  (lambda (x)
    (not (zero? x))))
