#lang eopl

;;Recorrer siguiendo la gramática

#|
1. El elemento en la posición n
Escriba nth-element, que devuelve el elemento que ocupa la posición n contando desde cero. Si la lista se acaba antes de llegar,
devuelve #f. Son dos cosas las que bajan al mismo tiempo: la lista por el cdr y el número hacia el cero.

<lista> ::= ()
        ::= (<valor> . <lista>)
Debe cumplir:
(nth-element '(a b c d) 0) → a
(nth-element '(a b c d) 2) → c
(nth-element '(a b c d) 3) → d
(nth-element '(a b) 5) → #f
(nth-element '() 0) → #f
(nth-element '((1 2) (3 4)) 1) → (3 4)
|#
(define (nth-element lst n)
  (cond
    ((null? lst) #f)
    ((zero? n) (car lst))
    (else (nth-element (cdr lst) (- n 1)))))
#|
Pasa las 6 pruebas. Dos argumentos que descienden a la vez, y el orden de las cláusulas decide qué pasa cuando los dos podrían aplicar.
Preguntar primero por la lista vacía es lo que hace que la posición inalcanzable tenga respuesta en vez de error.
|#

#|
2. Reemplazar en cualquier nivel
Escriba subst, que reemplaza en una s-list todas las apariciones de un símbolo por otro, incluidas las que estén dentro de sublistas.
La gramática nombra dos conjuntos, y de ahí salen dos procedimientos que se llaman entre sí: el esqueleto trae los dos y cada uno decide sobre el conjunto que le toca.

<s-list> ::= ()
          ::= (<s-exp> . <s-list>)
<s-exp>  ::= <símbolo>
          ::= <s-list>
Debe cumplir:
(subst 'a 'b '()) → ()
(subst 'a 'b '(b c b)) → (a c a)
(subst 'a 'b '(c d)) → (c d)
(subst 'a 'b '((b c) (b () d))) → ((a c) (a () d))
(subst 'a 'b '(x (y (b)))) → (x (y (a)))
|#
(define (subst nuevo viejo slist)
  (if (null? slist)
      '()
      (cons (subst-en-s-exp nuevo viejo (car slist))
            (subst nuevo viejo (cdr slist)))))

(define (subst-en-s-exp nuevo viejo sexp)
  (if (symbol? sexp)
      (if (eqv? sexp viejo)
          nuevo
          sexp)
      (subst nuevo viejo sexp)))
#|
Pasa las 5 pruebas. Dos conjuntos que se nombran mutuamente dan dos procedimientos que se llaman mutuamente, y ninguno de los dos necesita saber qué tan hondo va:
cada uno resuelve un nivel y le pasa el resto al otro.
Esa forma es la que sostiene los recorridos sobre árboles de sintaxis abstracta, donde los conjuntos que se nombran entre sí son varios.
|#

#|
3. La profundidad de un árbol
Sobre la misma gramática de árboles binarios, escriba profundidad. Una hoja, que es un entero, tiene profundidad cero;
un nodo tiene uno más que la mayor de las profundidades de sus dos hijos.

<b-tree> ::= <int>
          ::= (<símbolo> <b-tree> <b-tree>)
Debe cumplir:
(profundidad 5) → 0
(profundidad '(f 1 2)) → 1
(profundidad '(f (k 2 3) 4)) → 2
(profundidad '(f (k 2 3) (l (s 2 4) 3))) → 3
(profundidad '(a (b (c 1 2) 3) 4)) → 3
|#
(define (profundidad t)
  (if (number? t)
      0
      (+ 1
         (max (profundidad (cadr t))
              (profundidad (caddr t))))))
#|
Pasa las 5 pruebas. Las dos llamadas recursivas no se suman ni se encadenan: se comparan. La regla nombra dos veces el conjunto, así que hay dos llamadas,
y qué se hace con esos dos resultados lo decide la especificación de la función, no la gramática.
|#

#|
4. Cuántas veces ocurre libre
Ya se decidió si una variable ocurre libre. Ahora escriba cuantas-libres, que dice cuántas veces ocurre libre en la expresión.
Las tres cláusulas son las mismas y cambia lo que devuelve cada una: donde antes se combinaba con or, ahora se suma.

<lc-exp> ::= <identificador>
          ::= (lambda (<identificador>) <lc-exp>)
          ::= (<lc-exp> <lc-exp>)
Debe cumplir:
(cuantas-libres 'x 'x) → 1
(cuantas-libres 'y 'x) → 0
(cuantas-libres '(lambda (x) (x x)) 'x) → 0
(cuantas-libres '(x (lambda (x) x)) 'x) → 1
(cuantas-libres '((x y) (lambda (y) (x y))) 'x) → 2
(cuantas-libres '(lambda (y) (lambda (z) (x x))) 'x) → 2
|#
(define (cuantas-libres exp var)
  (cond
    ((symbol? exp)
     (if (eq? exp var)
         1
         0))

    ((eq? (car exp) 'lambda)
     (if (eq? (caadr exp) var)
         0
         (cuantas-libres (caddr exp) var)))

    (else
     (+ (cuantas-libres (car exp) var)
        (cuantas-libres (cadr exp) var)))))
#|
Pasa las 6 pruebas. El recorrido no cambió: cambió el valor que devuelve cada cláusula y el operador que junta las partes.
Booleanos con or, cuentas con una suma, y la lista de resultados con append. Una vez leído el recorrido de la gramática, sirve para todas las preguntas que se hagan sobre ese conjunto.
5. El camino hasta un número

|#

#|
5. El camino hasta un número
Un árbol binario de búsqueda guarda en cada nodo un entero, a la izquierda los menores y a la derecha los mayores. Escriba camino, que recibe un número presente en el árbol y devuelve la lista de giros que llevan hasta él: izq y der. Si el número está en la raíz, el camino es vacío.

<bst> ::= ()
       ::= (<int> <bst> <bst>)
Debe cumplir:
(camino 14 '(14 () ())) → ()
(camino 12 '(14 (7 () (12 () ())) (26 () ()))) → (izq der)
(camino 7 '(14 (7 () (12 () ())) (26 () ()))) → (izq)
(camino 17 '(14 (7 () (12 () ())) (26 (20 (17 () ()) ()) (31 () ())))) → (der izq izq)
(camino 31 '(14 (7 () (12 () ())) (26 (20 (17 () ()) ()) (31 () ())))) → (der der)
|#
(define (camino n bst)
  (cond
    ((= n (car bst))
     '())
    ((< n (car bst))
     (cons 'izq
           (camino n (cadr bst))))
    (else
     (cons 'der
           (camino n (caddr bst))))))
#|
Pasa las 5 pruebas. El árbol está ordenado y por eso la recursión no explora: escoge. Cada nodo descarta media estructura con una comparación, y el camino se arma al volver,
poniendo el giro de este nivel delante del resto. Un recorrido que decide por dónde bajar es lo que separa buscar de revisar todo.
|#

#|
(define (largo lst)
  (if (null? lst)
      0
      (+ 1 (largo (cdr lst)))))

(largo '(a (b c) d))

3
|#