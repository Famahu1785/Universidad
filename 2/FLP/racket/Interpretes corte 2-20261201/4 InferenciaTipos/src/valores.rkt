#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Valores expresados de INFERRED: los enteros y booleanos son valores
;;;;; de Scheme, y los procedimientos se representan con el TAD procval
;;;;; (Figura 3.10, EOPL).
;;;;;
;;;;; El campo `env` de closure se declara con scheme-value? porque el
;;;;; TAD ambiente construye clausuras en apply-env: la dirección de la
;;;;; dependencia va de ambiente.rkt hacia este módulo y no al revés.
;;;;; El ambiente conserva environment? en sus propios campos.
;***********************************************************************************************************************

(require "sintaxis.rkt")

(provide (all-defined-out))

(define scheme-value? (lambda (v) #t))

;; TAD procedimiento: closure (Figura 3.10, EOPL). El intérprete usa el
;; mismo `procval` del lenguaje LETREC; la inferencia opera solo a
;; nivel estático y no afecta esta representación.
(define-datatype procval procval?
  (closure
   (ids (list-of symbol?))
   (body expression?)
   (env scheme-value?)))

;***********************************************************************************************************************
;***********************************************************************************************************************
