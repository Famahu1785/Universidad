#lang eopl

;; ============================================================================
;; PRIMITIVAS: aritmética y comparación
;; ============================================================================
;; Trae evaluar-primitiva, que despacha sobre el datatype primitiva, y el
;; auxiliar operacion-prim para las primitivas n-arias.

(require "sintaxis.rkt")

(provide (all-defined-out))

;; ============================================================================
;; 6. PRIMITIVAS ARITMÉTICAS Y DE COMPARACIÓN
;; ============================================================================
;; (Sin cambios respecto al intérprete de condicionales y ligaduras)

;; evaluar-primitiva : Primitiva x Lista(Valor) -> Valor expresado
(define evaluar-primitiva
  (lambda (prim lval)
    (cases primitiva prim
      ;; Primitivas aritméticas
      (sum-prim () (operacion-prim lval + 0))
      (minus-prim () (- (car lval) (operacion-prim (cdr lval) + 0)))
      (mult-prim () (operacion-prim lval * 1))
      (div-prim () (/ (car lval) (operacion-prim (cdr lval) * 1)))
      (add-prim () (+ (car lval) 1))
      (sub-prim () (- (car lval) 1))

      ;; Primitivas de comparación
      (mayor-prim () (> (car lval) (cadr lval)))
      (mayorigual-prim () (>= (car lval) (cadr lval)))
      (menor-prim () (< (car lval) (cadr lval)))
      (menorigual-prim () (<= (car lval) (cadr lval)))
      (igual-prim () (= (car lval) (cadr lval)))
      )
    )
  )

;; operacion-prim : Lista(Valor) x Operación x ValorIdentidad -> Número
;; Fold-right auxiliar para primitivas n-arias.
(define operacion-prim
  (lambda (lval op term)
    (cond
      [(null? lval) term]
      [else
       (op
        (car lval)
        (operacion-prim (cdr lval) op term))
       ]
      )
    )
  )
