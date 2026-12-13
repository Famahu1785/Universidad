#lang eopl

;; ============================================================================
;; INTERFAZ: punto de entrada y ciclo de lectura, evaluación e impresión
;; ============================================================================
;; Trae el REPL del lenguaje, armado con el parser de flujo de SLLGEN sobre
;; la especificación léxica y gramatical.

(require "sintaxis.rkt")
(require "interprete.rkt")
(provide (all-defined-out))

;; ============================================================================
;; 8. READ-EVAL-PRINT LOOP (REPL)
;; ============================================================================
;; Ejemplos de uso con letrec:
;;
;;   --> letrec fact(n) = if ==(n,0) then 1 else *(n, (fact sub1(n)))
;;       in (fact 5)
;;   120
;;
;;   --> letrec fib(n) = if <(n, 2) then n
;;                       else +(( fib sub1(n)), (fib -(n, 2)))
;;       in (fib 10)
;;   55
;;
;;   --> letrec
;;         par?(n) = if ==(n,0) then true else (impar? sub1(n))
;;         impar?(n) = if ==(n,0) then false else (par? sub1(n))
;;       in (par? 10)
;;   #true
;;
;;   --> letrec
;;         par?(n) = if ==(n,0) then true else (impar? sub1(n))
;;         impar?(n) = if ==(n,0) then false else (par? sub1(n))
;;       in (impar? 7)
;;   #true

(define interpretador
  (sllgen:make-rep-loop "-->" evaluar-programa
                        (sllgen:make-stream-parser
                         especificacion-lexica especificacion-gramatical)))
