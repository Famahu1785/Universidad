#lang eopl

;; ============================================================================
;; INTERFAZ: punto de entrada y REPL
;; ============================================================================
;; Arma el lazo read-eval-print sobre el scanner, la gramática y el evaluador.

(require "sintaxis.rkt")
(require "interprete.rkt")

(provide (all-defined-out))


;; ============================================================================
;; 7. READ-EVAL-PRINT LOOP (REPL)
;; ============================================================================
;; Ejemplos de uso con las nuevas características:
;;
;;   --> true
;;   #true
;;
;;   --> >(5, 3)
;;   #true
;;
;;   --> if >(x, y) then x else y
;;   4
;;
;;   --> let a = 10 b = 20 in +(a, b)
;;   30
;;
;;   --> let m = *(x, y) in if >(m, 5) then m else 0
;;   8

(define interpretador
  (sllgen:make-rep-loop "-->" evaluar-programa
                        (sllgen:make-stream-parser
                         especificacion-lexica especificacion-gramatical)))
