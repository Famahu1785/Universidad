#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Punto de entrada de SIMPLE-OBJECTS: el REPL que lee, parsea y
;;;;; evalúa un programa por turno, y el atajo `run` para evaluar un
;;;;; programa desde una cadena.
;***********************************************************************************************************************

(require "sintaxis.rkt")
(require "interprete.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;***********************************************    Interfaz    ********************************************************
;***********************************************************************************************************************

;; REPL del intérprete OO con representación SIMPLE. El cuerpo va
;; envuelto en lambda para diferir el lookup de eval-program hasta el
;; primer turno del REPL.
(define read-eval-print
  (sllgen:make-rep-loop  "-->"
    (lambda (pgm) (eval-program pgm))
    (sllgen:make-stream-parser
              the-lexical-spec
              the-grammar)))

;; Atajo programático para evaluar un programa OO desde un string.
(define run
  (lambda (string)
    (eval-program (scan&parse string))))

;***********************************************************************************************************************
;***********************************************************************************************************************
