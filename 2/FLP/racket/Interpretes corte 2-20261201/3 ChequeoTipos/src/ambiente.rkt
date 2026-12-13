#lang eopl

;Autores: Carlos Andrés Delgado S

;***********************************************************************************************************************
;;;;; TAD ambiente: representación basada en listas, con registros para el
;;;;; ambiente vacío, el extendido y el extendido recursivamente (letrec).
;;;;; Incluye la búsqueda lineal de símbolos que también usa el ambiente de
;;;;; tipos.
;;;;;
;;;;; Referencia: Friedman & Wand, EOPL 3rd ed., Secciones 2.3 y 3.4.

(require "sintaxis.rkt"
         "valores.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;***********************************************     Ambientes     *****************************************************
;***********************************************************************************************************************

;TAD ambiente: vacío, extendido o extendido recursivamente.
(define-datatype environment environment?
  (empty-env-record)
  (extended-env-record (syms (list-of symbol?))
                       (vals (list-of scheme-value?))
                       (env environment?))
  (recursively-extended-env-record (proc-names (list-of symbol?))
                                   (idss (list-of (list-of symbol?)))
                                   (bodies (list-of expression?))
                                   (env environment?)))

;empty-env: -> <environment>
; Construye el ambiente vacío.
(define empty-env
  (lambda ()
    (empty-env-record)))


;extend-env: (list-of <symbol>) (list-of <expressed-value>) <environment> -> <environment>
; Extiende el ambiente con nuevas ligaduras símbolo-valor.
(define extend-env
  (lambda (syms vals env)
    (extended-env-record syms vals env)))

;extend-env-recursively: (list-of <symbol>) (list-of (list-of <symbol>))
;                         (list-of <expression>) <environment> -> <environment>
; Extiende el ambiente con un grupo de procedimientos mutuamente recursivos.
(define extend-env-recursively
  (lambda (proc-names idss bodies old-env)
    (recursively-extended-env-record
     proc-names idss bodies old-env)))

;apply-env: <environment> <symbol> -> <expressed-value>
; Busca un símbolo en el ambiente y retorna su valor; aborta si no está ligado.
(define apply-env
  (lambda (env sym)
    (cases environment env
      (empty-env-record ()
                        (eopl:error 'empty-env "No binding for ~s" sym))
      (extended-env-record (syms vals old-env)
                           (let ((pos (list-find-position sym syms)))
                             (if (number? pos)
                                 (list-ref vals pos)
                                 (apply-env old-env sym))))
      (recursively-extended-env-record (proc-names idss bodies old-env)
                                       (let ((pos (list-find-position sym proc-names)))
                                         (if (number? pos)
                                             (closure (list-ref idss pos)
                                                      (list-ref bodies pos)
                                                      env)
                                             (apply-env old-env sym)))))))

;***********************************************************************************************************************
;************************************************    Funciones Auxiliares    *******************************************
;***********************************************************************************************************************

; Búsqueda lineal de un símbolo en la lista de símbolos de un ambiente.

(define list-find-position
  (lambda (sym los)
    (list-index (lambda (sym1) (eqv? sym1 sym)) los)))

(define list-index
  (lambda (pred ls)
    (cond
      ((null? ls) #f)
      ((pred (car ls)) 0)
      (else (let ((list-index-r (list-index pred (cdr ls))))
              (if (number? list-index-r)
                (+ list-index-r 1)
                #f))))))
