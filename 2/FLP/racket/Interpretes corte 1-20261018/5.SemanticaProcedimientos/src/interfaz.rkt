#lang eopl

;; ============================================================================
;; INTERFAZ: punto de entrada y REPL
;; ============================================================================
;; Trae el lazo leer-evaluar-imprimir construido con SLLGEN sobre la
;; especificación del lenguaje y evaluar-programa.

(require "sintaxis.rkt")
(require "interprete.rkt")

(provide (all-defined-out))

;; ============================================================================
;; 8. READ-EVAL-PRINT LOOP (REPL)
;; ============================================================================
;; Ejemplos de uso con procedimientos:
;;
;;   --> proc(x) add1(x)
;;   (closure ...)
;;
;;   --> let inc = proc(x) add1(x) in (inc 5)
;;   6
;;
;;   --> let suma = proc(x, y) +(x, y) in (suma 3 4)
;;   7
;;
;;   --> let doble = proc(f, x) (f (f x))
;;       in let inc = proc(x) add1(x)
;;          in (doble inc 5)
;;   7
;;
;;   --> let x = 10
;;       in let f = proc(y) +(x, y)
;;          in let x = 20
;;             in (f 5)
;;   15    % alcance léxico: f usa x=10 (capturado), no x=20

(define interpretador
  (sllgen:make-rep-loop "-->" evaluar-programa
                        (sllgen:make-stream-parser
                         especificacion-lexica especificacion-gramatical)))
