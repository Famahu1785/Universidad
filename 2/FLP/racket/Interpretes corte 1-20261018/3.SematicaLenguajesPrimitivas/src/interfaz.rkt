#lang eopl

;; ============================================================================
;; INTERFAZ
;; ============================================================================
;; Punto de entrada interactivo: el ciclo lectura-evaluación-impresión que
;; SLLGEN arma con la especificación del lenguaje y el evaluador.
;; ============================================================================

(require "sintaxis.rkt")
(require "interprete.rkt")
(provide (all-defined-out))


;; ============================================================================
;; 7. READ-EVAL-PRINT LOOP (REPL)
;; ============================================================================
;; EOPL §3.1 - El REPL permite la interacción con el intérprete.
;; SLLGEN genera automáticamente el ciclo:
;;   1. Lee (Read):    lee código fuente del usuario
;;   2. Evalúa (Eval): scanner + parser + evaluador
;;   3. Imprime (Print): muestra el resultado
;;   4. Repite (Loop):  vuelve al paso 1
;;
;; El prompt "-->" indica que el intérprete espera una expresión.
;;
;; Ejemplos de uso:
;;   --> 42
;;   42
;;   --> +(2, 3)
;;   5
;;   --> *(x, +(y, z))     % con ambiente-inicial: x=1, y=2, z=3
;;   5
;;   --> add1(10)
;;   11

(define interpretador
  (sllgen:make-rep-loop "-->" evaluar-programa
                        (sllgen:make-stream-parser
                         especificacion-lexica especificacion-gramatical)))

