#lang eopl

;; ============================================================================
;; VALORES: procedimientos como valores expresados
;; ============================================================================
;; Trae el datatype procval con su única variante, la clausura, que empaqueta
;; parámetros formales, cuerpo y ambiente de creación.

(require "sintaxis.rkt")
(require "ambiente.rkt")

(provide (all-defined-out))

;; ============================================================================
;; 7. PROCEDIMIENTOS COMO VALORES (procval / closure)
;; ============================================================================
;; EOPL §3.4 - Los procedimientos se representan como clausuras (closures).
;;
;; Una clausura es un valor que empaqueta tres cosas:
;;   1. lid:          parámetros formales del procedimiento
;;   2. body:         cuerpo del procedimiento (AST, no evaluado aún)
;;   3. amb-creation: ambiente de CREACIÓN (captura del entorno léxico)
;;
;; ¿Por qué clausura y no solo (parámetros, cuerpo)?
;;   Porque el cuerpo puede contener variables libres que deben
;;   resolverse en el ambiente donde el proc fue DEFINIDO, no donde
;;   fue LLAMADO. Esto garantiza el alcance léxico (EOPL §3.4).
;;
;; Ejemplo:
;;   let x = 10
;;   in let f = proc(y) +(x, y)
;;      in (f 5)
;;
;;   La clausura de f es:
;;     (closure (y) +(x,y) [x=10] ──▶ [a=4,...] ──▶ ∅)
;;                          └── x es variable libre en el cuerpo,
;;                              resuelta por el ambiente capturado
;;
;;   Al aplicar (f 5):
;;     [y=5] ──▶ [x=10] ──▶ [a=4,...] ──▶ ∅
;;     (nuevo)    (capturado en la clausura)
;;     eval +(x,y) => +(10, 5) => 15

(define-datatype procval procval?
  (closure (lid (list-of symbol?))
           (body expresion?)
           (amb-creation ambiente?)))
