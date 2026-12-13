#lang eopl

;; ============================================================================
;; PRIMITIVAS: operaciones aritméticas y de comparación
;; ============================================================================
;; Aplicación de cada primitiva del lenguaje sobre la lista de valores ya
;; evaluados, más el auxiliar n-ario que las sostiene.

(require "sintaxis.rkt")

(provide (all-defined-out))


;; ============================================================================
;; 6. PRIMITIVAS ARITMÉTICAS Y DE COMPARACIÓN
;; ============================================================================
;; Se extienden las primitivas con operaciones de comparación que
;; retornan booleanos (#true o #false).
;; Estas son necesarias para construir las condiciones del if-then-else.

;; evaluar-primitiva : Primitiva x Lista(Valor) -> Valor expresado
(define evaluar-primitiva
  (lambda (prim lval)
    (cases primitiva prim
      ;; ---- Primitivas aritméticas (heredadas) ----
      (sum-prim () (operacion-prim lval + 0))
      (minus-prim () (- (car lval) (operacion-prim (cdr lval) + 0)))
      (mult-prim () (operacion-prim lval * 1))
      (div-prim () (/ (car lval) (operacion-prim lval * 1)))
      (add-prim () (+ (car lval) 1))
      (sub-prim () (- (car lval) 1))

      ;; ---- NUEVO: Primitivas de comparación (binarias) ----
      ;; Toman exactamente 2 argumentos y retornan un booleano.
      ;; Ejemplo: >(5, 3) => #true,  <(5, 3) => #false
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
