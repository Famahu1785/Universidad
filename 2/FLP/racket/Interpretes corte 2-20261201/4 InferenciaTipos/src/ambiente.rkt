#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; TAD ambiente de INFERRED: representación basada en listas con tres
;;;;; variantes (vacío, extendido y extendido recursivamente), junto con
;;;;; la búsqueda de ligaduras.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 3.2 y Figura 3.10.
;;;;;
;;;;; Aquí viven también list-find-position y list-index, que buscan un
;;;;; símbolo en la lista de nombres de un frame; el ambiente de tipos
;;;;; los reutiliza para su propia búsqueda.
;***********************************************************************************************************************

(require "sintaxis.rkt")
(require "valores.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;**********************************************    8. Ambientes    *****************************************************
;***********************************************************************************************************************

;; TAD ambiente: representación basada en listas con tres variantes.
;; La variante recursively-extended-env-record difiere la creación de
;; los closures hasta el primer apply-env, lo cual permite la
;; recursión mutua sin auto-referencia explícita.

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
; Constructor del ambiente vacío.
(define empty-env
  (lambda ()
    (empty-env-record)))

;extend-env: (list-of <symbol>) (list-of <scheme-value>) <environment> -> <environment>
; Extiende `env` con un frame de ligaduras (syms -> vals).
(define extend-env
  (lambda (syms vals env)
    (extended-env-record syms vals env)))

;extend-env-recursively: (list-of <symbol>) (list-of (list-of <symbol>))
;                         (list-of <expression>) <environment> -> <environment>
; Extensión perezosa para procedimientos mutuamente recursivos.
(define extend-env-recursively
  (lambda (proc-names idss bodies old-env)
    (recursively-extended-env-record
     proc-names idss bodies old-env)))

;apply-env: <environment> <symbol> -> <scheme-value>
; Busca la primera ligadura de `sym` en la cadena de ambientes. Para
; ambientes recursivos se construye el closure correspondiente al
; vuelo, capturando el ambiente actual completo (autoreferencia).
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
;***********************************************    9. Funciones Auxiliares    *****************************************
;***********************************************************************************************************************

; Localiza la posición de un símbolo en una lista de símbolos. Retorna
; el índice (entero) si lo encuentra o #f si no está.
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

;***********************************************************************************************************************
;***********************************************************************************************************************
