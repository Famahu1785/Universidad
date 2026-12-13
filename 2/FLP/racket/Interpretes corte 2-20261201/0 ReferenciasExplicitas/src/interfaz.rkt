#lang eopl

;; Punto de entrada: el ciclo de lectura, evaluación e impresión que ofrece
;; el lenguaje desde DrRacket (EOPL §2.5, sllgen:make-rep-loop).

(require "sintaxis.rkt")
(require "interprete.rkt")

(provide (all-defined-out))

(define interpretador
  (sllgen:make-rep-loop "-->" evaluar-programa
                        (sllgen:make-stream-parser
                         especificacion-lexica especificacion-gramatical)))
