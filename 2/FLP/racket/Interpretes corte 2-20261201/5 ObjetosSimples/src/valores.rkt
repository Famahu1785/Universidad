#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Valores expresados de SIMPLE-OBJECTS que necesitan un TAD propio:
;;;;; el procedimiento (closure), que captura parámetros formales,
;;;;; cuerpo y ambiente de definición, junto con la extensión recursiva
;;;;; del ambiente que letrec usa para construir clausuras con
;;;;; backpointer.
;;;;;
;;;;; Los demás valores expresados del lenguaje son los de Scheme
;;;;; (números, listas) y el objeto, que es una lista de partes
;;;;; definida en clases.rkt.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Figura 3.10 y Sección 3.4.
;***********************************************************************************************************************

(require "sintaxis.rkt")
(require "ambiente.rkt")
(require "almacen.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;*********************************************    Procedimientos    ****************************************************
;***********************************************************************************************************************

;; TAD procedimiento: closure (Figura 3.10, EOPL).
(define-datatype procval procval?
  (closure
    (ids (list-of symbol?))
    (body expression?)
    (env environment?)))

;extend-env-recursively: para letrec. Construye los closures con un
; backpointer al ambiente recién extendido para soportar recursión
; (incluso mutua).
(define extend-env-recursively
  (lambda (proc-names idss bodies old-env)
    (let ((refs (map (lambda (nombre) (newref 'sin-inicializar)) proc-names)))
      (let ((env (extend-env-refs proc-names refs old-env)))
        (for-each
          (lambda (ref ids body)
            (setref! ref (closure ids body env)))
          refs idss bodies)
        env))))

;***********************************************************************************************************************
;***********************************************************************************************************************
