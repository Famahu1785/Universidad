#lang eopl

;; ============================================================================
;; PRIMITIVAS
;; ============================================================================
;; Aplicación de las operaciones aritméticas del lenguaje sobre listas de
;; valores ya evaluados, con su auxiliar de plegado.
;; ============================================================================

(require "sintaxis.rkt")
(provide (all-defined-out))


;; ============================================================================
;; 6. PRIMITIVAS ARITMÉTICAS
;; ============================================================================
;; Implementación de las operaciones del lenguaje definido.
;; Cada primitiva recibe una lista de valores ya evaluados y retorna
;; un valor expresado (número).
;;
;; Las primitivas n-arias (+, -, *, /) se implementan usando
;; operacion-prim como función auxiliar de plegado (fold-right).

;; evaluar-primitiva : Primitiva x Lista(Valor) -> Valor expresado
(define evaluar-primitiva
  (lambda (prim lval)
    (cases primitiva prim
      ;; Suma n-aria: +(a,b,c) = a + b + c  (identidad: 0)
      (sum-prim () (operacion-prim lval + 0))

      ;; Resta n-aria: -(a,b,c) = a - (b + c)
      ;; El primer operando es el minuendo; los demás se suman y se restan
      (minus-prim () (- (car lval) (operacion-prim (cdr lval) + 0)))

      ;; Multiplicación n-aria: *(a,b,c) = a * b * c  (identidad: 1)
      (mult-prim () (operacion-prim lval * 1))

      ;; División n-aria: /(a,b,c) = a / (b * c)
      ;; El primer operando es el dividendo; los demás se multiplican y dividen
      (div-prim () (/ (car lval) (operacion-prim (cdr lval) * 1)))

      ;; Sucesor: add1(a) = a + 1
      (add-prim () (+ (car lval) 1))

      ;; Predecesor: sub1(a) = a - 1
      (sub-prim () (- (car lval) 1))
      )
    )
  )

;; operacion-prim : Lista(Valor) x Operación x ValorIdentidad -> Número
;; Función auxiliar: realiza un fold-right sobre la lista de valores
;; aplicando la operación binaria dada.
;; El término 'term' es el elemento identidad de la operación:
;;   - 0 para la suma  (a + 0 = a)
;;   - 1 para el producto (a * 1 = a)
;;
;; Ejemplo: (operacion-prim '(2 3 4) + 0) => 2 + (3 + (4 + 0)) = 9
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

