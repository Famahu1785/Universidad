#lang eopl

;; Primitivas del lenguaje: operadores aritméticos n-arios y comparaciones.

(require "sintaxis.rkt")

(provide (all-defined-out))


;; =============================================================================
;;  PRIMITIVAS
;;  (utilitario: operadores binarios/n-arios y comparaciones)
;; =============================================================================

(define evaluar-primitiva
  (lambda (prim lval)
    (cases primitiva prim
      (sum-prim        () (operacion-prim lval + 0))
      (minus-prim      () (operacion-prim lval - 0))
      (mult-prim       () (operacion-prim lval * 1))
      (div-prim        () (operacion-prim lval / 1))
      (add-prim        () (+ (car lval) 1))
      (sub-prim        () (- (car lval) 1))
      (mayor-prim      () (>  (car lval) (cadr lval)))
      (mayorigual-prim () (>= (car lval) (cadr lval)))
      (menor-prim      () (<  (car lval) (cadr lval)))
      (menorigual-prim () (<= (car lval) (cadr lval)))
      (igual-prim      () (=  (car lval) (cadr lval))))))

;; Plegado n-ario para operaciones asociativas.
(define operacion-prim
  (lambda (lval op term)
    (cond
      [(null? lval) term]
      [else (op (car lval) (operacion-prim (cdr lval) op term))])))
