#lang eopl

;Autores: Carlos Andrés Delgado S

;***********************************************************************************************************************
;;;;; Punto de entrada: los dos REPL del lenguaje CHECKED, el que sólo evalúa
;;;;; y el que chequea tipos antes de evaluar.

(require "sintaxis.rkt"
         "interprete.rkt"
         "chequeador.rkt"
         "tipos.rkt")

(provide (all-defined-out))

;REPL del intérprete sin chequeo de tipos: frontend + evaluación.

(define interpretador
  (sllgen:make-rep-loop  "--> "
    (lambda (pgm) (eval-program  pgm))
    (sllgen:make-stream-parser
      scanner-spec-simple-interpreter
      grammar-simple-interpreter)))

;REPL del intérprete con chequeo de tipos: frontend + checker + evaluación.

(define interpretador-tipos
  (sllgen:make-rep-loop  "--> "
    (lambda (pgm) (aux-interpretador  pgm)) 
    (sllgen:make-stream-parser 
      scanner-spec-simple-interpreter
      grammar-simple-interpreter)))

(define aux-interpretador
  (lambda (x)
    (if (type? (type-of-program x)) (eval-program  x) 'error)))
