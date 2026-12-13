#lang eopl

;; Valores procedurales: la clausura que representa un procedimiento
;; (EOPL §3.3).
;;
;; El campo del ambiente de creación se declara con un predicado que acepta
;; cualquier valor: el ambiente construye clausuras cuando resuelve un nombre
;; de letrec, así que la dependencia va del ambiente hacia este módulo y en
;; ese sentido únicamente.

(require "sintaxis.rkt")

(provide (all-defined-out))

(define ambiente-de-creacion?
  (lambda (v) #true))

(define-datatype procval procval?
  (closure (lid (list-of symbol?))
           (body expresion?)
           (amb-creation ambiente-de-creacion?)))
