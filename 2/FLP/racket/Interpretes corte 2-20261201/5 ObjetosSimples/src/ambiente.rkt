#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; TAD ambiente de SIMPLE-OBJECTS.
;;;;;
;;;;; El ambiente liga cada nombre a una referencia del almacén, como en el
;;;;; lenguaje con asignación: apply-env-ref entrega la referencia y
;;;;; apply-env entrega lo que hay en la celda. Los campos de un objeto son
;;;;; referencias, así que el marco de un método se arma con las celdas del
;;;;; objeto y una asignación dentro del método cambia el objeto.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Secciones 4.3 y 9.4.
;***********************************************************************************************************************

(require "almacen.rkt")
(provide (all-defined-out))

(define-datatype environment environment?
  (empty-env-record)
  (extended-env-record
    (syms (list-of symbol?))
    (refs (list-of reference?))
    (env environment?)))

(define empty-env
  (lambda ()
    (empty-env-record)))

;; extend-env : Listof(Sym) x Listof(ExpVal) x Env -> Env
;; Reserva una celda por valor, como el let del lenguaje con asignación.
(define extend-env
  (lambda (syms vals env)
    (extended-env-record syms (map newref vals) env)))

;; extend-env-refs : Listof(Sym) x Listof(Ref) x Env -> Env
;; Extiende con celdas que ya existen. Es lo que usa el marco de los campos
;; de un objeto: el eslabón no copia los valores, nombra las celdas del
;; objeto, y por eso un set dentro de un método se ve desde afuera.
(define extend-env-refs
  (lambda (syms refs env)
    (extended-env-record syms refs env)))

;; apply-env-ref : Env x Sym -> Ref
(define apply-env-ref
  (lambda (env sym)
    (cases environment env
      (empty-env-record ()
        (eopl:error 'apply-env-ref "No binding for ~s" sym))
      (extended-env-record (syms refs old-env)
        (let ((pos (rib-find-position sym syms)))
          (if (number? pos)
              (list-ref refs pos)
              (apply-env-ref old-env sym)))))))

;; apply-env : Env x Sym -> ExpVal
(define apply-env
  (lambda (env sym)
    (deref (apply-env-ref env sym))))

;rib-find-position: en SIMPLE-OBJECTS cada parte del objeto es un eslabón
; aparte, así que dentro de un eslabón los nombres no se repiten y basta la
; primera posición. El campo del hijo tapa al del padre porque su eslabón
; está más cerca en la cadena.
(define rib-find-position
  (lambda (name symbols)
    (list-find-position name symbols)))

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

(define iota
  (lambda (end)
    (let loop ((next 0))
      (if (>= next end) '()
        (cons next (loop (+ 1 next)))))))

(define difference
  (lambda (set1 set2)
    (cond
      ((null? set1) '())
      ((memv (car set1) set2)
       (difference (cdr set1) set2))
      (else (cons (car set1) (difference (cdr set1) set2))))))

(define list-find-last-position
  (lambda (sym los)
    (let loop
      ((los los) (curpos 0) (lastpos #f))
      (cond
        ((null? los) lastpos)
        ((eqv? sym (car los))
         (loop (cdr los) (+ curpos 1) curpos))
        (else (loop (cdr los) (+ curpos 1) lastpos))))))
