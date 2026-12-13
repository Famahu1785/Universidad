#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; TAD almacén de los lenguajes con estado.
;;;;;
;;;;; El almacén es una lista de celdas y una referencia es un número: la
;;;;; posición de la celda. Es el mismo almacén de los lenguajes de
;;;;; referencias explícitas, asignación y paso por referencia, de modo que
;;;;; una referencia significa lo mismo en todo el corte.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Secciones 4.1 y 4.2.
;***********************************************************************************************************************

(provide (all-defined-out))

(define-datatype reference reference?
  (a-ref (pos integer?)))

(define the-store 'sin-inicializar)

(define empty-store
  (lambda () '()))

(define initialize-store!
  (lambda ()
    (set! the-store (empty-store))))

;; newref : ExpVal -> Ref
;; La celda nueva va al final, así que su posición es el tamaño que tenía el
;; almacén antes de crecer.
(define newref
  (lambda (val)
    (let ((siguiente (length the-store)))
      (set! the-store (append the-store (list val)))
      (a-ref siguiente))))

;; deref : Ref -> ExpVal
(define deref
  (lambda (ref)
    (cases reference ref
      (a-ref (pos)
        (if (< pos (length the-store))
            (list-ref the-store pos)
            (eopl:error 'deref "La referencia ~s no apunta a ninguna celda del almacén" pos))))))

;; setref! : Ref x ExpVal -> 1
;; Entrega 1 porque `set` y la asignación de un campo se usan por su efecto.
(define setref!
  (lambda (ref val)
    (cases reference ref
      (a-ref (pos)
        (set! the-store (reemplazar-celda the-store pos val))))
    1))

;; reemplazar-celda : Listof(ExpVal) x Int x ExpVal -> Listof(ExpVal)
(define reemplazar-celda
  (lambda (celdas pos val)
    (cond
      [(null? celdas)
       (eopl:error 'setref! "La referencia no apunta a ninguna celda del almacén")]
      [(= pos 0) (cons val (cdr celdas))]
      [else (cons (car celdas) (reemplazar-celda (cdr celdas) (- pos 1) val))])))

;; almacen->lista : () -> Listof(List(Int, ExpVal))
;; El almacén con la posición de cada celda, para mirarlo desde el REPL.
(define almacen->lista
  (lambda ()
    (letrec
        ((numerar
          (lambda (celdas pos)
            (if (null? celdas)
                '()
                (cons (list pos (car celdas))
                      (numerar (cdr celdas) (+ pos 1)))))))
      (numerar the-store 0))))
