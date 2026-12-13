#lang eopl

;Autores: Carlos Andrés Delgado S

;***********************************************************************************************************************
;;;;; Valores expresados del lenguaje CHECKED: enteros, booleanos y procval.
;;;;; El procval es la clausura de EOPL (Sección 3.3): parámetros, cuerpo y
;;;;; ambiente de definición.
;;;;;
;;;;; El campo env de la clausura se declara con scheme-value?: el TAD ambiente
;;;;; guarda clausuras y la clausura guarda un ambiente, así que uno de los dos
;;;;; módulos lleva el predicado débil y el otro conserva el suyo.

(require "sintaxis.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;*********************************************     Procedimientos     **************************************************
;***********************************************************************************************************************

(define scheme-value? (lambda (v) #t))

(define-datatype procval procval?
  (closure
   (ids (list-of symbol?))
   (body expression?)
   (env scheme-value?)))
