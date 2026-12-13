#lang eopl

;;Gramáticas BNF


#|
1. Cero o más, uno o más
La gramática tiene dos operaciones y se diferencian en cuántos argumentos admiten: la estrella significa cero o más,
 y la cruz, uno o más. Escriba es-exp?, que decide si un valor pertenece al conjunto. todas-exp? es el procedimiento que revisa una tira de argumentos,
 y es donde se traduce la cerradura.

<exp> ::= <número>
      ::= (suma {<exp>}*)
      ::= (mayor {<exp>}+)
Debe cumplir:
(es-exp? 5) → #t
(es-exp? '(suma)) → #t
(es-exp? '(mayor)) → #f
(es-exp? '(suma 1 (mayor 2 3))) → #t
(es-exp? '(resta 1 2)) → #f
(es-exp? '(suma 1 x)) → #f
|#
;; Comprueba si todos los elementos de una lista
;; son expresiones válidas.

(define (todas-exp? lst)
  (cond
    ((null? lst) #t)
    ((es-exp? (car lst))
     (todas-exp? (cdr lst)))
    (else #f)))


;; Comprueba si e pertenece al conjunto de expresiones.

(define (es-exp? e)
  (cond
    ;; <exp> ::= <número>
    ((number? e) #t)

    ;; Si no es una lista, no puede ser una expresión compuesta.
    ((not (pair? e)) #f)

    ;; <exp> ::= (suma {<exp>}*)
    ((eq? (car e) 'suma)
     (todas-exp? (cdr e)))

    ;; <exp> ::= (mayor {<exp>}+)
    ((eq? (car e) 'mayor)
     (and
      ;; Debe existir al menos una expresión
      (not (null? (cdr e)))
      ;; Todas las expresiones deben ser válidas
      (todas-exp? (cdr e))))

    ;; Cualquier otra forma no pertenece a la gramática.
    (else #f)))

#|
Pasa las 6 pruebas. Las abreviaturas de la notación se vuelven condiciones concretas:
la estrella no agrega ninguna, la cruz agrega la de no estar vacía. Todo lo demás lo decide la recursión sobre los argumentos.
|#

#|
2. Darle valor a la expresión
Escriba evalua, que calcula el número que representa una expresión. Un número vale por sí mismo;
una suma vale la suma de sus argumentos y una suma vacía vale cero; un mayor vale el mayor de los suyos, y por eso pide al menos uno.
Los dos procedimientos auxiliares recorren la tira de argumentos.

<exp> ::= <número>
      ::= (suma {<exp>}*)
      ::= (mayor {<exp>}+)
Debe cumplir:
(evalua 7) → 7
(evalua '(suma)) → 0
(evalua '(suma 1 2 3)) → 6
(evalua '(mayor 3)) → 3
(evalua '(suma 1 (mayor 2 5) 3)) → 9
(evalua '(mayor (suma 1 1) 5)) → 5

|#
(define (evalua e)
  (cond
    ;; Un número vale por sí mismo
    ((number? e) e)

    ;; (suma ...)
    ((eq? (car e) 'suma)
     (suma-de (cdr e)))

    ;; (mayor ...)
    (else
     (mayor-de (cdr e)))))


;; Evalúa todos los argumentos de suma
(define (suma-de lst)
  (if (null? lst)
      0
      (+ (evalua (car lst))
         (suma-de (cdr lst)))))


;; Evalúa todos los argumentos de mayor
(define (mayor-de lst)
  (if (null? (cdr lst))
      (evalua (car lst))
      (max (evalua (car lst))
           (mayor-de (cdr lst)))))

#|
Pasa las 6 pruebas. Esto ya es un intérprete, aunque de un lenguaje diminuto: hay una sintaxis definida por una gramática,
un recorrido por casos sobre esa sintaxis, y un valor por cada forma. Lo que falta para el del curso son variables y un ambiente donde buscarlas.
|#

#|
3. Contar las operaciones
Escriba cuenta-operaciones, que dice cuántos nodos de operación tiene la expresión. Un número no es una operación;
una suma o un mayor cuentan como una, más las que traigan sus argumentos. Una suma vacía cuenta como una operación aunque no tenga adentro nada que contar.

<exp> ::= <número>
      ::= (suma {<exp>}*)
      ::= (mayor {<exp>}+)
Debe cumplir:
(cuenta-operaciones 5) → 0
(cuenta-operaciones '(suma)) → 1
(cuenta-operaciones '(suma 1 (mayor 2 3))) → 2
(cuenta-operaciones '(mayor (suma 1) (suma 2))) → 3

|#
(define (cuenta-operaciones e)
  (if (number? e)
      0
      (+ 1 (cuenta-en-lista (cdr e)))))


(define (cuenta-en-lista lst)
  (if (null? lst)
      0
      (+ (cuenta-operaciones (car lst))
         (cuenta-en-lista (cdr lst)))))
#|
Pasa las 4 pruebas. El uno que se suma antes de recorrer los argumentos es el nodo actual.
Es el mismo esquema de contar nodos en un árbol, con la diferencia de que aquí la cantidad de hijos no está fija.
|#

#|
4. Qué tan hondo llega
Escriba profundidad, que mide cuántos niveles de operación tiene la expresión. Un número está a profundidad cero.
Una operación es uno más la mayor profundidad de sus argumentos, y si no tiene argumentos esa mayor profundidad es cero.

<exp> ::= <número>
      ::= (suma {<exp>}*)
      ::= (mayor {<exp>}+)
Debe cumplir:
(profundidad 5) → 0
(profundidad '(suma)) → 1
(profundidad '(suma 1 2)) → 1
(profundidad '(suma 1 (mayor 2 (suma 3)))) → 3
(profundidad '(mayor (suma 1) 9)) → 2
|#
(define (profundidad e)
  (if (number? e)
      0
      (+ 1 (mayor-profundidad (cdr e)))))

(define (mayor-profundidad lst)
  (if (null? lst)
      0
      (max (profundidad (car lst))
           (mayor-profundidad (cdr lst)))))
#|
Pasa las 5 pruebas. Comparar en vez de sumar es lo que distingue la altura de la cantidad,
y es la misma decisión que en cualquier árbol. Lo que cambia con la cerradura es que el número de ramas no se sabe de antemano.
|#

#|
5. Los números que aparecen
Escriba hojas, que devuelve la lista de los números que aparecen en la expresión, en el orden en que se leen y sin quitar repetidos.
Un número solo es una lista de un elemento; una operación es lo que traigan sus argumentos, uno tras otro.

<exp> ::= <número>
      ::= (suma {<exp>}*)
      ::= (mayor {<exp>}+)
Debe cumplir:
(hojas 5) → (5)
(hojas '(suma)) → ()
(hojas '(suma 1 (mayor 2 3))) → (1 2 3)
(hojas '(mayor (suma 4 4) 9)) → (4 4 9)
|#
(define (hojas e)
  (if (number? e)
      (list e)
      (hojas-de (cdr e))))

(define (hojas-de lst)
  (if (null? lst)
      '()
      (append (hojas (car lst))
              (hojas-de (cdr lst)))))
#|
Pasa las 4 pruebas. Devolver una lista de un elemento en el caso base es lo que permite que todos los niveles se junten con la misma operación.
Si el caso base devolviera el número pelado, cada nivel tendría que preguntar qué le llegó.
|#


#|
(define e '(suma 1 (mayor 2 5) 3))

(list (car e) (cdr e) (length (cdr e)))

(suma (1 (mayor 2 5) 3) 3)
|#