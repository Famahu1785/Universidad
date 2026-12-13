#lang eopl

;; ============================================================================
;; INTÉRPRETE
;; ============================================================================
;; Punto de entrada evaluar-programa y el recorrido recursivo del AST que
;; realiza evaluar-expresion.
;; ============================================================================

(require "sintaxis.rkt")
(require "ambiente.rkt")
(require "primitivas.rkt")
(provide (all-defined-out))


;; ============================================================================
;; 5. EVALUADOR (Núcleo del intérprete)
;; ============================================================================
;; EOPL §3.2 - El evaluador es el corazón del intérprete.
;; Toma un AST y un ambiente, y produce un valor expresado.
;;
;; La función principal es evaluar-expresion, que realiza un recorrido
;; recursivo del AST usando pattern matching (cases) sobre la estructura
;; del árbol.

;; evaluar-programa : Programa -> Valor expresado
;; Punto de entrada del intérprete.
;; Extrae la expresión del programa y la evalúa en el ambiente inicial.
(define evaluar-programa
  (lambda (pgm)
    (cases programa pgm
      (a-program (exp) (evaluar-expresion exp ambiente-inicial))
      ))
  )

;; evaluar-expresion : Expresión x Ambiente -> Valor expresado
;; EOPL §3.2 - Evalúa una expresión en el contexto de un ambiente dado.
;; Cada variante del AST se procesa de forma diferente:
;;
;;   (lit-exp n)         => n                         (constante)
;;   (var-exp x)         => (apply-env amb x)         (buscar en ambiente)
;;   (prim-exp op args)  => aplicar op a los valores  (operación primitiva)
(define evaluar-expresion
  (lambda (exp amb)
    (cases expresion exp
      ;; Literal numérico: el valor de un número es el número mismo
      (lit-exp (dato) dato)

      ;; Variable: buscar su valor denotado en el ambiente actual
      (var-exp (id) (apply-env amb id))

      ;; Primitiva: evaluar todos los argumentos (de izquierda a derecha)
      ;; y luego aplicar la operación primitiva a los resultados.
      ;; Nótese el uso de map para evaluar recursivamente cada argumento.
      (prim-exp (prim args)
                (let
                    (
                     ;; Evaluar cada subexpresión en el mismo ambiente
                     (lista-numeros (map (lambda (x) (evaluar-expresion x amb)) args))
                     )
                  ;; Aplicar la primitiva a la lista de valores obtenidos
                  (evaluar-primitiva prim lista-numeros)
                  )
                )
      )
    )
  )

