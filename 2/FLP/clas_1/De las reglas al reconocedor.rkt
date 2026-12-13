#lang eopl

;;De las reglas al reconocedor

#|1. Las potencias de dos
El conjunto B se define con dos reglas: el 1 está en B, y si n está en B, entonces 2n también. Escriba in-B?, que decide si un entero pertenece.
La regla multiplica al construir, así que el reconocedor divide al devolverse.

1 ∈ B
n ∈ B  ⟹  2n ∈ B
Debe cumplir:
(in-B? 1) → #t
(in-B? 8) → #t
(in-B? 1024) → #t
(in-B? 6) → #f
(in-B? 12) → #f
(in-B? 0) → #f |#

(define (in-B? n)
  (cond ((= n 1) #t)
        ((or (<= n 0) (odd? n)) #f)
        (else (in-B? (/ n 2)))))
#|
Pasa las 6 pruebas. El reconocedor recorre la construcción al revés. La regla dice cómo se fabrica un elemento a partir de otro más pequeño,
 y el procedimiento deshace ese paso hasta caer en el caso base o en un valor que ninguna regla pudo haber producido.
|#

#|
2. Un conjunto de parejas
Ahora los elementos son parejas de enteros, escritas como listas de dos: (n k). La pareja (0 1) está en S,
y de cada pareja que esté sale otra sumando uno al primer componente y siete al segundo. Escriba in-S?.

(0, 1) ∈ S
(n, k) ∈ S  ⟹  (n+1, k+7) ∈ S
Debe cumplir:
(in-S? '(0 1)) → #t
(in-S? '(1 8)) → #t
(in-S? '(3 22)) → #t
(in-S? '(2 9)) → #f
(in-S? '(0 5)) → #f
(in-S? '(4 29)) → #t
|#

(define (in-S? p)
  (cond ((equal? p '(0 1)) #t)
        ((<= (car p) 0) #f)
        (else (in-S? (list (- (car p) 1)
                           (- (cadr p) 7))))))

#|
Pasa las 6 pruebas. Que el elemento sea una pareja no cambia nada del método.
El caso base es la pareja que la primera regla entrega y el paso de vuelta deshace la segunda regla completa,
componente por componente. Con dos condiciones que moverse al tiempo, verificar una sola deja entrar valores ajenos.
|#

#|
3. Cuatro conjuntos, un solo reconocedor
Una lista de tuplas (a b) donde a es múltiplo de cinco y b es impar. Son cuatro conjuntos encadenados y cada uno pide su procedimiento.
Escriba in-L? y los auxiliares que necesite; el esqueleto trae el último y usted define los otros arriba.

5 ∈ M      n ∈ M  ⟹  n+5 ∈ M
1 ∈ I      n ∈ I  ⟹  n+2 ∈ I
a ∈ M ∧ b ∈ I  ⟹  (a b) ∈ Tu
() ∈ L     t ∈ Tu ∧ l ∈ L  ⟹  (t . l) ∈ L

Debe cumplir:
(in-L? '()) → #t
(in-L? '((5 1) (10 7))) → #t
(in-L? '((15 3) (5 9) (100 101))) → #t
(in-L? '((5 1) (12 7))) → #f
(in-L? '((5 4))) → #f
(in-L? '((0 1))) → #f
(in-L? '((5 1) 10)) → #f
|#

;; ---------------------------------------------------------
;; Reconocedor del conjunto M
;; M = {5, 10, 15, 20, ...}
;; ---------------------------------------------------------

(define (in-M? n)
  (cond
    ((not (number? n)) #f)
    ((= n 5) #t)
    ((< n 5) #f)
    (else (in-M? (- n 5)))))


;; ---------------------------------------------------------
;; Reconocedor del conjunto I
;; I = {1, 3, 5, 7, 9, ...}
;; ---------------------------------------------------------

(define (in-I? n)
  (cond
    ((not (number? n)) #f)
    ((= n 1) #t)
    ((< n 1) #f)
    (else (in-I? (- n 2)))))


;; ---------------------------------------------------------
;; Reconocedor del conjunto Tu
;; Tu = pares (a b), donde:
;;      a pertenece a M
;;      b pertenece a I
;; ---------------------------------------------------------

(define (in-Tu? t)
  (cond
    ((not (pair? t)) #f)
    ((not (pair? (cdr t))) #f)
    ((not (null? (cddr t))) #f)
    (else
     (and (in-M? (car t))
          (in-I? (car (cdr t)))))))


;; ---------------------------------------------------------
;; Reconocedor del conjunto L
;; L = listas de elementos pertenecientes a Tu
;; ---------------------------------------------------------

(define (in-L? l)
  (cond
    ((null? l) #t)
    ((pair? l)
     (and (in-Tu? (car l))
          (in-L? (cdr l))))
    (else #f)))

#|
Pasa las 7 pruebas. Cuatro conjuntos encadenados dan cuatro procedimientos,
y cada uno solo sabe de lo suyo: in-L? no pregunta por múltiplos de cinco, le pregunta a in-Tu?, que a su vez le pregunta a in-M?.
Cuando la definición se parte en conjuntos pequeños, el código se parte igual.
|#


#|
4. ¿Pertenece a la gramática?
Esta es la gramática de las expresiones lambda. Escriba in-lc-exp?, que decide si un valor pertenece.
Es el mismo juicio que se hace a ojo mirando paréntesis, ahora escrito como procedimiento: cada producción de la gramática se vuelve una cláusula y cada no terminal,
una llamada recursiva.

<lc-exp> ::= <identificador>
          ::= (lambda (<identificador>) <lc-exp>)
          ::= (<lc-exp> <lc-exp>)
Debe cumplir:
(in-lc-exp? 'x) → #t
(in-lc-exp? '(a b)) → #t
(in-lc-exp? '(lambda (x) (x y))) → #t
(in-lc-exp? '((lambda (y) (z y)) x)) → #t
(in-lc-exp? '(lambda x x)) → #f
(in-lc-exp? '(lambda (x) (y z w))) → #f
(in-lc-exp? '(lambda (x) 5)) → #f
|#
(define (in-lc-exp? e)
  (cond
    ;; Producción 1:
    ;; <lc-exp> ::= <identificador>
    ((symbol? e) #t)

    ;; Si no es símbolo ni par, no puede ser expresión lambda
    ((not (pair? e)) #f)

    ;; Producción 2:
    ;; <lc-exp> ::= (lambda (<identificador>) <lc-exp>)
    ((eq? (car e) 'lambda)
     (and
      ;; Debe tener exactamente 3 elementos:
      ;; lambda, (identificador), cuerpo
      (= (length e) 3)

      ;; El segundo elemento debe ser una lista
      ;; que contenga exactamente un identificador
      (pair? (cadr e))
      (= (length (cadr e)) 1)
      (symbol? (car (cadr e)))

      ;; El tercer elemento debe ser una expresión lambda válida
      (in-lc-exp? (caddr e))))

    ;; Producción 3:
    ;; <lc-exp> ::= (<lc-exp> <lc-exp>)
    (else
     (and
      ;; Debe tener exactamente dos elementos
      (= (length e) 2)

      ;; Ambos deben ser expresiones lambda
      (in-lc-exp? (car e))
      (in-lc-exp? (cadr e))))))

#|
Pasa las 7 pruebas. Un reconocedor escrito sobre la gramática es lo que hace un analizador sintáctico antes de construir nada: recorre el valor preguntando por cuál producción entra cada parte,
y rechaza en el punto donde ninguna aplica.
Lo que sigue es quedarse con esa respuesta en vez de botarla, y eso ya es un árbol de sintaxis abstracta.
|#

#|
5. Árboles binarios
Un árbol binario es un entero, o una lista de tres: un símbolo en la raíz y dos árboles binarios. Escriba in-b-tree?.
Fíjese en el orden de las preguntas dentro del and: pedir el tercer elemento de una lista que solo tiene dos no da falso, da error.

<b-tree> ::= <int>
          ::= (<símbolo> <b-tree> <b-tree>)
Debe cumplir:
(in-b-tree? 5) → #t
(in-b-tree? '(f 1 2)) → #t
(in-b-tree? '(f (k 2 3) (l (s 2 4) 3))) → #t
(in-b-tree? '()) → #f
(in-b-tree? '(f 1)) → #f
(in-b-tree? '(3 1 2)) → #f
(in-b-tree? '(f a 2)) → #f
|#
(define (in-b-tree? t)
  (cond
    ;; <b-tree> ::= <int>
    ((number? t) #t)

    ;; Si no es número ni lista, no es árbol
    ((not (pair? t)) #f)

    ;; <b-tree> ::= (<símbolo> <b-tree> <b-tree>)
    (else
     (and
      ;; Primero comprobamos que tenga exactamente 3 elementos
      (= (length t) 3)

      ;; La raíz debe ser un símbolo
      (symbol? (car t))

      ;; El hijo izquierdo debe ser un árbol
      (in-b-tree? (cadr t))

      ;; El hijo derecho debe ser un árbol
      (in-b-tree? (caddr t))))))

#|
Pasa las 7 pruebas. El árbol se reconoce con la misma forma de siempre,
y aparecen dos llamadas recursivas porque la producción nombra dos veces el conjunto. Cuántas llamadas van no es algo que se decida: está escrito en la regla.
|#


#|
(define (in-P? n)
  (cond ((= n 2) #t)
        ((< n 2) #f)
        (else (in-P? (- n 2)))))

(in-P? 10)

#t
|#


