#lang eopl

;; Ligaduras locales al recorrer la gramática

#|
1. Una llamada, dos usos
Escriba rango, que devuelve una lista con el menor y el mayor de una lista de números, en ese orden. La llamada recursiva entrega los dos valores del resto y hacen falta los dos,
así que conviene ligarla a un nombre en vez de escribirla dos veces: escribirla dos veces la evalúa dos veces, y el trabajo se duplica en cada nivel.

<lista-no-vacía> ::= (<número>)
                 ::= (<número> . <lista-no-vacía>)
Debe cumplir:
(rango '(7)) → (7 7)
(rango '(3 1 4)) → (1 4)
(rango '(5 5)) → (5 5)
(rango '(-2 0 9)) → (-2 9)
(rango '(2 8 1 6)) → (1 8)
|#
(define (rango lst)
  (if (null? (cdr lst))
      (list (car lst) (car lst))
      (let ([resto (rango (cdr lst))])
        (list
         (min (car lst) (car resto))
         (max (car lst) (cadr resto))))))
#|
asa las 5 pruebas. Sin la ligadura, cada nivel dispararía dos recorridos del resto y el costo se duplicaría en cada paso. Ligar el resultado una vez lo deja en un solo recorrido.
|#

#|
2. Devolver dos cosas de un mismo recorrido
Escriba quita-y-cuenta, que devuelve una lista de dos elementos: la lista sin las apariciones del símbolo dado, y cuántas quitó. Un solo recorrido produce las dos respuestas,
y para eso hay que ligar el resultado de la llamada y usar sus dos partes.

<lista-de-símbolos> ::= ()
                    ::= (<símbolo> . <lista-de-símbolos>)
Debe cumplir:
(quita-y-cuenta 'a '(a b a c)) → ((b c) 2)
(quita-y-cuenta 'a '()) → (() 0)
(quita-y-cuenta 'z '(a b)) → ((a b) 0)
(quita-y-cuenta 'a '(a a a)) → (() 3)

|#
(define (quita-y-cuenta s lst)
  (cond
    ((null? lst)
     (list '() 0))

    ((eq? (car lst) s)
     (let ([resto (quita-y-cuenta s (cdr lst))])
       (list
        (car resto)
        (+ 1 (cadr resto)))))

    (else
     (let ([resto (quita-y-cuenta s (cdr lst))])
       (list
        (cons (car lst) (car resto))
        (cadr resto))))))
#|
Pasa las 4 pruebas. Un procedimiento que devuelve varias respuestas las empaqueta en una lista, y quien lo llama las separa con <code>car</code> y <code>cadr</code>.
Es la manera de recorrer una sola vez cuando dos preguntas se responden con el mismo recorrido.
|#

#|
3. Un resultado que se arma por etapas
Escriba resumen, que devuelve la cantidad de nodos de un árbol binario y su altura, en ese orden. Los dos números salen de los resúmenes de las dos ramas,
y esos resúmenes se calculan primero. Con let* cada ligadura ve las anteriores, así que las dos ramas se ligan antes y los dos números se calculan con ellas.

<b-tree> ::= ()
         ::= (<número> <b-tree> <b-tree>)
Debe cumplir:
(resumen '()) → (0 0)
(resumen '(5 () ())) → (1 1)
(resumen '(5 (3 () ()) (8 () ()))) → (3 2)
(resumen '(1 (2 (3 () ()) ()) ())) → (3 3)

|#
(define (resumen arbol)
  (if (null? arbol)
      (list 0 0)
      (let* ([izq (resumen (cadr arbol))]
             [der (resumen (caddr arbol))]
             [nodos (+ 1 (car izq) (car der))]
             [alto (+ 1 (max (cadr izq) (cadr der)))])
        (list nodos alto))))
#|
Pasa las 4 pruebas. El recorrido es el mismo de cualquier árbol binario y las cuatro ligaduras son las cuatro etapas del cálculo escritas en orden.
Sin ellas, cada rama se recorrería dos veces, una por cada número.

|#

#|
4. Un contador que no aparece en la interfaz
Escriba con-posicion, que empareja cada elemento con su posición contando desde cero. Quien lo usa pasa la lista y nada más: el contador es un asunto interno.
letrec permite definir adentro el procedimiento de dos argumentos que sí lo lleva.

<lista> ::= ()
        ::= (<valor> . <lista>)
Debe cumplir:
(con-posicion '()) → ()
(con-posicion '(x)) → ((x 0))
(con-posicion '(a b c)) → ((a 0) (b 1) (c 2))
(con-posicion '((p q) r)) → (((p q) 0) (r 1))
|#
(define (con-posicion lst)
  (letrec ([numerar
            (lambda (l i)
              (if (null? l)
                  '()
                  (cons (list (car l) i)
                        (numerar (cdr l) (+ i 1)))))])
    (numerar lst 0)))
#|
Pasa las 4 pruebas. La ligadura local separa lo que el procedimiento hace de cómo lo logra.
Un argumento de más en la interfaz obligaría a quien lo llama a saber que existe un contador,
y a arrancarlo bien.
|#

#|
5. Dos conjuntos, dos procedimientos ligados a la vez
Escriba cuenta-simbolos, que cuenta cuántos símbolos hay en una s-list, a cualquier profundidad.
La gramática nombra dos conjuntos y por eso salen dos procedimientos que se llaman entre sí: uno recorre la lista y otro decide qué hacer con cada elemento.
Un solo letrec liga los dos antes de construir cualquiera de ellos, que es lo que permite que se nombren mutuamente.

<s-list> ::= ()
         ::= (<s-exp> . <s-list>)
<s-exp>  ::= <símbolo> | <s-list>
Debe cumplir:
(cuenta-simbolos '()) → 0
(cuenta-simbolos '(a b)) → 2
(cuenta-simbolos '(a (b c) d)) → 4
(cuenta-simbolos '((()) ())) → 0
(cuenta-simbolos '(a (b (c d)) e)) → 5
|#
(define (cuenta-simbolos slist)
  (letrec ([en-lista
            (lambda (l)
              (if (null? l)
                  0
                  (+ (en-exp (car l))
                     (en-lista (cdr l)))))]

           [en-exp
            (lambda (x)
              (if (symbol? x)
                  1
                  (en-lista x)))])
    
    (en-lista slist)))
#|
Pasa las 5 pruebas. La forma del procedimiento vuelve a salir de la forma de la gramática: dos conjuntos que se nombran mutuamente dan dos procedimientos que se llaman entre sí,
y la ligadura que los sostiene es la única que liga antes de construir.
|#

#|
(define (par lst)
  (list (car lst) (cadr lst)))

(let ((p (par '(1 2 3))))
  (list (cadr p) (car p)))

(2 1)
|#