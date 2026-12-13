#lang eopl

;; Arreglar el cliente

#|
1. es-uno?, que comparaba contra la lista
El cliente original era (define (es-uno? n) (equal? n '(#t))), escrito para la representación unaria. Con la representación de abajo responde #f a todo.
Reescríbalo con la interfaz: uno es el natural que no es cero y cuyo predecesor sí lo es.

zero              = ⌈0⌉
(is-zero? ⌈n⌉)    = #t si n = 0, #f en otro caso
(succ ⌈n⌉)        = ⌈n+1⌉
(pred ⌈n+1⌉)      = ⌈n⌉
Debe cumplir:
(es-uno? (succ zero)) → #t
(es-uno? zero) → #f
(es-uno? (succ (succ zero))) → #f
|#
;; Representación anidada: ⌈0⌉ = () y ⌈n+1⌉ = (list ⌈n⌉).
(define zero '())

(define (is-zero? n)
  (null? n))

(define (succ n)
  (list n))

(define (pred n)
  (car n))

(define (es-uno? n)
  (and (not (is-zero? n))
       (is-zero? (pred n))))
#|
Pasa las 3 pruebas. El cliente arreglado no sabe si ⌈1⌉ es (#t), 1 o (()). Pregunta lo único que la interfaz garantiza, y por eso pasa en esta representación y en cualquier otra.
|#

#|
2. Pasar a un número de Racket
Escriba natural->numero, que convierte un ⌈n⌉ en el entero n de Racket usando solo la interfaz. Es el puente que hace falta cuando un cliente necesita imprimir o comparar con aritmética: en lugar de mirar el dato, lo cuenta.

zero              = ⌈0⌉
(is-zero? ⌈n⌉)    = #t si n = 0, #f en otro caso
(succ ⌈n⌉)        = ⌈n+1⌉
(pred ⌈n+1⌉)      = ⌈n⌉
Debe cumplir:
(natural->numero zero) → 0
(natural->numero (succ zero)) → 1
(natural->numero (succ (succ (succ zero)))) → 3

|#
;; Representación anidada: ⌈0⌉ = () y ⌈n+1⌉ = (list ⌈n⌉).

(define zero '())

(define (is-zero? n)
  (null? n))

(define (succ n)
  (list n))

(define (pred n)
  (car n))

(define (natural->numero n)
  (if (is-zero? n)
      0
      (+ 1 (natural->numero (pred n)))))

#|
Pasa las 3 pruebas. Contar con pred hasta llegar a cero es la única forma de saber cuánto vale un natural sin conocer su forma.
Cuesta n pasos, y ese costo es el precio de la independencia.
|#

#|
3. doble, que multiplicaba por dos
El original era (define (doble n) (* 2 n)), para los números de Racket. Aquí * recibe una lista y revienta. Reescríbalo con la interfaz:
el doble de cero es cero, y el doble de n+1 es el doble de n más dos.

zero              = ⌈0⌉
(is-zero? ⌈n⌉)    = #t si n = 0, #f en otro caso
(succ ⌈n⌉)        = ⌈n+1⌉
(pred ⌈n+1⌉)      = ⌈n⌉
Debe cumplir:
(doble zero) → ()
(doble (succ zero)) → ((()))
(doble (succ (succ zero))) → ((((()))))

|#
;; Representación anidada: ⌈0⌉ = () y ⌈n+1⌉ = (list ⌈n⌉).
(define zero '())

(define (is-zero? n)
  (null? n))

(define (succ n)
  (list n))

(define (pred n)
  (car n))

(define (doble n)
  (if (is-zero? n)
      zero
      (succ (succ (doble (pred n))))))

#|
Pasa las 3 pruebas. El resultado se ve raro, ((((())))) para ⌈4⌉, y eso es lo de menos: el cliente no lo escribió ni lo leyó.
Lo construyó con succ y salió en la forma que la representación usa.
|#

#|
4. mayor?, que comparaba longitudes
El original era (define (mayor? a b) (> (length a) (length b))). Con esta representación todo natural es una lista de un elemento, así que responde #f siempre.
Reescríbalo bajando los dos al tiempo con pred hasta que uno se agote.

zero              = ⌈0⌉
(is-zero? ⌈n⌉)    = #t si n = 0, #f en otro caso
(succ ⌈n⌉)        = ⌈n+1⌉
(pred ⌈n+1⌉)      = ⌈n⌉
Debe cumplir:
(mayor? (succ (succ zero)) (succ zero)) → #t
(mayor? (succ zero) (succ (succ zero))) → #f
(mayor? (succ zero) (succ zero)) → #f
(mayor? zero zero) → #f
(mayor? (succ zero) zero) → #t
|#
;; Representación anidada: ⌈0⌉ = () y ⌈n+1⌉ = (list ⌈n⌉).
(define zero '())

(define (is-zero? n)
  (null? n))

(define (succ n)
  (list n))

(define (pred n)
  (car n))

(define (mayor? a b)
  (cond
    ((is-zero? b)
     (not (is-zero? a)))
    ((is-zero? a)
     #f)
    (else
     (mayor? (pred a) (pred b)))))
#|
Pasa las 5 pruebas. Cuatro clientes que dependían de la forma del dato, reescritos para depender solo de la interfaz. Ninguno de los originales pasa estas pruebas,
y ninguno de los nuevos dejaría de pasarlas si la representación vuelve a cambiar.
|#


#|
(define zero '())
(define (succ n) (list n))

(succ (succ (succ zero)))

(((())))
|#