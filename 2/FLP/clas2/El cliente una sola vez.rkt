#lang eopl

;; El cliente una sola vez

#|
1. Cuántos elementos tiene la cola
Escriba largo usando solamente las cinco operaciones de la interfaz. La representación está a la vista, y esa es la tentación: length funcionaría.
No lo use. Un cliente que mira la lista deja de ser un cliente del TAD.

(empty-queue)          la cola sin elementos
(empty-queue? q)       #t si no tiene elementos
(enqueue q v)          la cola con v agregado al final
(front q)              el elemento del frente, q no vacía
(dequeue q)            la cola sin su frente, q no vacía
Debe cumplir:
(largo (empty-queue)) → 0
(largo (enqueue (enqueue (empty-queue) 'a) 'b)) → 2
(largo (dequeue (enqueue (enqueue (enqueue (empty-queue) 1) 2) 3))) → 2
|#
;; Representación A: la cola es la lista de sus elementos, el frente adelante.
(define (empty-queue)
  '())

(define (empty-queue? q)
  (null? q))

(define (enqueue q v)
  (append q (list v)))

(define (front q)
  (car q))

(define (dequeue q)
  (cdr q))

;; El cliente
(define (largo q)
  (if (empty-queue? q)
      0
      (+ 1 (largo (dequeue q)))))

#|
Pasa las 3 pruebas. Recorrer una cola por la interfaz es preguntar si está vacía y, si no, quitar el frente y seguir. Es la misma recursión sobre listas, con dequeue en lugar de cdr.
|#

#|
2. Los elementos, del frente al final
Escriba cola->lista, que devuelve los elementos en el orden en que saldrían. Con esta representación el resultado coincide con el dato,
y devolver q tal cual pasaría las pruebas. Escríbalo con la interfaz de todos modos: el reto que sigue va a explicar por qué.

(empty-queue)          la cola sin elementos
(empty-queue? q)       #t si no tiene elementos
(enqueue q v)          la cola con v agregado al final
(front q)              el elemento del frente, q no vacía
(dequeue q)            la cola sin su frente, q no vacía
Debe cumplir:
(cola->lista (empty-queue)) → ()
(cola->lista (enqueue (enqueue (enqueue (empty-queue) 1) 2) 3)) → (1 2 3)
(cola->lista (dequeue (enqueue (enqueue (empty-queue) 'x) 'y))) → (y)
(cola->lista (enqueue (dequeue (enqueue (enqueue (empty-queue) 'a) 'b)) 'c)) → (b c)

|#
;; Representación A: la cola es la lista de sus elementos, el frente adelante.
(define (empty-queue)
  '())

(define (empty-queue? q)
  (null? q))

(define (enqueue q v)
  (append q (list v)))

(define (front q)
  (car q))

(define (dequeue q)
  (cdr q))

(define (cola->lista q)
  (if (empty-queue? q)
      '()
      (cons (front q)
            (cola->lista (dequeue q)))))
#|
Pasa las 4 pruebas. Pasa igual que devolviendo q, y eso es lo que hace peligrosa a esta representación: no delata al cliente que hace trampa. La siguiente sí lo hará.
|#

#|
3. El último de la cola
Escriba ultimo, que devuelve el elemento del final. La interfaz solo da acceso al frente, así que hay que avanzar hasta que quitar el frente deje la cola vacía:
en ese momento, el frente es el último. Supone una cola con al menos un elemento.

(empty-queue)          la cola sin elementos
(empty-queue? q)       #t si no tiene elementos
(enqueue q v)          la cola con v agregado al final
(front q)              el elemento del frente, q no vacía
(dequeue q)            la cola sin su frente, q no vacía
Debe cumplir:
(ultimo (enqueue (empty-queue) 'solo)) → solo
(ultimo (enqueue (enqueue (enqueue (empty-queue) 1) 2) 3)) → 3
(ultimo (dequeue (enqueue (enqueue (empty-queue) 'p) 'q))) → q
|#
;; Representación A: la cola es la lista de sus elementos, el frente adelante.
(define (empty-queue)
  '())

(define (empty-queue? q)
  (null? q))

(define (enqueue q v)
  (append q (list v)))

(define (front q)
  (car q))

(define (dequeue q)
  (cdr q))

(define (ultimo q)
  (if (empty-queue? (dequeue q))
      (front q)
      (ultimo (dequeue q))))
#|
Pasa las 3 pruebas. La interfaz no ofrece el último, y el cliente lo consigue combinando lo que sí ofrece.
Cuesta un recorrido completo, y ese costo es visible: es el precio de no saber cómo está guardada la cola.
|#

#|
4. La misma cola, con dos listas
Otra representación: la cola son dos listas, la del frente y la del final al revés. Agregar es un cons en la segunda,
y cuando la primera se agota se voltea la segunda para reponerla. Pegue el mismo largo que escribió en el primer reto. Si pasa sin cambios, el cliente no conocía la representación.

(empty-queue)          la cola sin elementos
(empty-queue? q)       #t si no tiene elementos
(enqueue q v)          la cola con v agregado al final
(front q)              el elemento del frente, q no vacía
(dequeue q)            la cola sin su frente, q no vacía
Debe cumplir:
(largo (empty-queue)) → 0
(largo (enqueue (enqueue (empty-queue) 'a) 'b)) → 2
(largo (dequeue (enqueue (enqueue (enqueue (empty-queue) 1) 2) 3))) → 2

|#
;; Representación B: dos listas, la del frente y la del final al revés.
;; Agregar es cons en la segunda; sacar del frente vacía la primera y,
;; cuando se acaba, voltea la segunda para reponerla.
(define (empty-queue)
  (list '() '()))

(define (empty-queue? q)
  (and (null? (car q))
       (null? (cadr q))))

(define (enqueue q v)
  (list (car q)
        (cons v (cadr q))))

(define (normaliza q)
  (if (null? (car q))
      (list (reverse (cadr q)) '())
      q))

(define (front q)
  (car (car (normaliza q))))

(define (dequeue q)
  (let ([n (normaliza q)])
    (list (cdr (car n))
          (cadr n))))

;; El cliente NO cambia
(define (largo q)
  (if (empty-queue? q)
      0
      (+ 1 (largo (dequeue q)))))

#|
Pasa las 3 pruebas. Ni una letra distinta. La representación cambió de forma, de costo y de tamaño, y el cliente no se enteró: solo habló con la interfaz.
|#

#|
5. Ahora el dato ya no es la respuesta
Pegue el mismo cola->lista del segundo reto. Con esta representación, devolver q deja de funcionar: el dato es un par de listas, no la secuencia de elementos.
Si en el segundo reto lo escribió por la interfaz, aquí pasa igual.

(empty-queue)          la cola sin elementos
(empty-queue? q)       #t si no tiene elementos
(enqueue q v)          la cola con v agregado al final
(front q)              el elemento del frente, q no vacía
(dequeue q)            la cola sin su frente, q no vacía
Debe cumplir:
(cola->lista (empty-queue)) → ()
(cola->lista (enqueue (enqueue (enqueue (empty-queue) 1) 2) 3)) → (1 2 3)
(cola->lista (dequeue (enqueue (enqueue (empty-queue) 'x) 'y))) → (y)
(cola->lista (enqueue (dequeue (enqueue (enqueue (empty-queue) 'a) 'b)) 'c)) → (b c)
|#
;; Representación B: dos listas, la del frente y la del final al revés.
;; Agregar es cons en la segunda; sacar del frente vacía la primera y,
;; cuando se acaba, voltea la segunda para reponerla.

(define (empty-queue)
  (list '() '()))

(define (empty-queue? q)
  (and (null? (car q))
       (null? (cadr q))))

(define (enqueue q v)
  (list (car q)
        (cons v (cadr q))))

(define (normaliza q)
  (if (null? (car q))
      (list (reverse (cadr q)) '())
      q))

(define (front q)
  (car (car (normaliza q))))

(define (dequeue q)
  (let ([n (normaliza q)])
    (list (cdr (car n))
          (cadr n))))

;; El cliente
(define (cola->lista q)
  (if (empty-queue? q)
      '()
      (cons (front q)
            (cola->lista (dequeue q)))))
#|
Pasa las 4 pruebas. Este es el reto que el segundo no podía dar: la representación que coincidía con la respuesta escondía a los clientes que miraban el dato.
Con dos listas, solo sobrevive el que pasó por la interfaz.
|#

#|
6. El último, otra vez
Pegue el mismo ultimo del tercer reto. Aquí el último está al alcance de la mano —es el primero de la segunda lista— y aun así el cliente no puede tomarlo:
no sabe que esa lista existe. Recorre por la interfaz, como antes.

(empty-queue)          la cola sin elementos
(empty-queue? q)       #t si no tiene elementos
(enqueue q v)          la cola con v agregado al final
(front q)              el elemento del frente, q no vacía
(dequeue q)            la cola sin su frente, q no vacía
Debe cumplir:
(ultimo (enqueue (empty-queue) 'solo)) → solo
(ultimo (enqueue (enqueue (enqueue (empty-queue) 1) 2) 3)) → 3
(ultimo (dequeue (enqueue (enqueue (empty-queue) 'p) 'q))) → q

|#
;; Representación B: dos listas, la del frente y la del final al revés.
;; Agregar es cons en la segunda; sacar del frente vacía la primera y,
;; cuando se acaba, voltea la segunda para reponerla.
(define (empty-queue)
  (list '() '()))

(define (empty-queue? q)
  (and (null? (car q))
       (null? (cadr q))))

(define (enqueue q v)
  (list (car q)
        (cons v (cadr q))))

(define (normaliza q)
  (if (null? (car q))
      (list (reverse (cadr q)) '())
      q))

(define (front q)
  (car (car (normaliza q))))

(define (dequeue q)
  (let ([n (normaliza q)])
    (list (cdr (car n))
          (cadr n))))

(define (ultimo q)
  (if (empty-queue? (dequeue q))
      (front q)
      (ultimo (dequeue q))))
#|
Pasa las 3 pruebas. Tres clientes, dos representaciones, seis pruebas verdes y ningún cliente reescrito.
Cuando la representación cambie de nuevo, el trabajo será cambiar cinco procedimientos de la interfaz, no cada programa que use colas.
|#

#|
(define (empty-queue) (list '() '()))
(define (enqueue q v) (list (car q) (cons v (cadr q))))

(enqueue (enqueue (empty-queue) 'a) 'b)

(() (b a))
|#