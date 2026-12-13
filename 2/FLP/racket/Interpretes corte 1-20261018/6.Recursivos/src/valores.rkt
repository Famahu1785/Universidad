#lang eopl

;; ============================================================================
;; VALORES EXPRESADOS: procedimientos como valores (procval / closure)
;; ============================================================================
;; Trae el datatype procval con su única variante closure.
;;
;; El campo amb-creation guarda el ambiente de creación de la clausura. Se
;; declara con un predicado que acepta cualquier valor porque el ambiente
;; necesita construir clausuras en apply-env: la dependencia va de ambiente
;; hacia valores y en ese sentido únicamente.

(require "sintaxis.rkt")
(provide (all-defined-out))

;; ambiente-de-creacion? : SchemeVal -> Bool
(define ambiente-de-creacion?
  (lambda (v)
    #true))

;; ============================================================================
;; 7. PROCEDIMIENTOS COMO VALORES (procval / closure)
;; ============================================================================
;; EOPL §3.4 - Misma representación que el intérprete de procedimientos.
;; La clausura empaqueta: parámetros, cuerpo, ambiente de creación.
;;
;; Nota importante para letrec:
;;   El ambiente de creación (amb-creation) de una clausura generada por
;;   apply-env en un ambiente-extendido-recursivo es el PROPIO ambiente
;;   recursivo. Esto crea una referencia circular conceptual que permite
;;   la recursión:
;;
;;     clausura.amb-creation = amb_rec
;;     amb_rec contiene los "ingredientes" para regenerar la clausura
;;
;;   No hay referencia circular real en memoria (las clausuras se generan
;;   bajo demanda), pero el efecto es equivalente.

(define-datatype procval procval?
  (closure (lid (list-of symbol?))
           (body expresion?)
           (amb-creation ambiente-de-creacion?)))
