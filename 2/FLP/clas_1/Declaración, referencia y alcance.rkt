#lang eopl

;;Declaración, referencia y alcance

#|
1. Las apariciones que declaran
Escriba declaradas, que devuelve los identificadores que las lambdas declaran, de afuera hacia adentro y de izquierda a derecha.
Un identificador suelto no declara nada: es una referencia. En (lambda (x) ...) la x que va entre paréntesis después de lambda es la declaración.

<lc-exp> ::= <identificador>
         ::= (lambda (<identificador>) <lc-exp>)
         ::= (<lc-exp> <lc-exp>)
Debe cumplir:
(declaradas 'x) → ()
(declaradas '(x y)) → ()
(declaradas '(lambda (x) (lambda (y) (x y)))) → (x y)
(declaradas '((lambda (a) a) (lambda (b) b))) → (a b)
(declaradas '(lambda (x) x)) → (x)
|#

(define (declaradas e)
  (cond
    ((symbol? e)
     '())

    ((eq? (car e) 'lambda)
     (cons (caadr e)
           (declaradas (caddr e))))

    (else
     (append (declaradas (car e))
             (declaradas (cadr e))))))
#|
Pasa las 5 pruebas. Declaración y referencia son apariciones distintas del mismo nombre,
y la gramática dice cuál es cuál por la posición: entre paréntesis tras <code>lambda</code>, declara; en cualquier otro lugar, refiere.
|#

#|
2. Las apariciones que usan
Ahora al revés: referencias devuelve los identificadores que se usan, en orden de lectura y con sus repeticiones, porque cada aparición cuenta por separado.
El identificador que la lambda declara no entra en la cuenta: declararlo no es usarlo.

<lc-exp> ::= <identificador>
         ::= (lambda (<identificador>) <lc-exp>)
         ::= (<lc-exp> <lc-exp>)
Debe cumplir:
(referencias 'x) → (x)
(referencias '(lambda (x) x)) → (x)
(referencias '(lambda (x) (x (y x)))) → (x y x)
(referencias '(lambda (z) (lambda (w) z))) → (z)
(referencias '(a b)) → (a b)
|#

(define (referencias e)
  (cond
    ((symbol? e)
     (list e))

    ((eq? (car e) 'lambda)
     (referencias (caddr e)))

    (else
     (append (referencias (car e))
             (referencias (cadr e))))))
#|
Pasa las 5 pruebas. Con los dos procedimientos escritos, la pregunta del ejemplo de clase queda partida en dos listas:
la de las apariciones que introducen un nombre y la de las que lo usan. Falta emparejarlas, y eso es lo que hace el alcance.
|#

#|
3. Las que no encuentran su declaración
Escriba libres, que devuelve los identificadores con referencias que ninguna lambda de la expresión declara. Sin repetidos.
Una lambda quita de las libres de su cuerpo el nombre que declara, y una aplicación junta las de sus dos partes. quita y une vienen resueltos.

<lc-exp> ::= <identificador>
         ::= (lambda (<identificador>) <lc-exp>)
         ::= (<lc-exp> <lc-exp>)
Debe cumplir:
(libres 'x) → (x)
(libres '(lambda (x) x)) → ()
(libres '(lambda (x) (x y))) → (y)
(libres '(a b)) → (a b)
(libres '((lambda (x) (x y)) x)) → (y x)
(libres '(lambda (x) (lambda (y) (x y)))) → ()
|#
(define (esta? v lst)
  (cond
    ((null? lst) #f)
    ((eq? v (car lst)) #t)
    (else (esta? v (cdr lst)))))

(define (quita v lst)
  (cond
    ((null? lst) '())
    ((eq? v (car lst))
     (quita v (cdr lst)))
    (else
     (cons (car lst)
           (quita v (cdr lst))))))

(define (une a b)
  (cond
    ((null? a) b)
    ((esta? (car a) b)
     (une (cdr a) b))
    (else
     (cons (car a)
           (une (cdr a) b)))))

(define (libres e)
  (cond
    ((symbol? e)
     (list e))

    ((eq? (car e) 'lambda)
     (quita (caadr e)
            (libres (caddr e))))

    (else
     (une (libres (car e))
          (libres (cadr e))))))
#|
Pasa las 6 pruebas. Una expresión sin variables libres se puede evaluar sin saber nada del contexto.
Las libres son justamente lo que habrá que buscar en un ambiente, y por eso este procedimiento reaparece cuando se construyen clausuras.
|#

#|
4. Un nombre que tapa a otro
Escriba sombra?, que responde si alguna lambda declara un nombre que ya había sido declarado por otra que la contiene.El procedimiento interno lleva la lista de los nombres declarados hasta el momento,
que es la parte que no se ve desde afuera. Dos lambdas hermanas con el mismo nombre no se tapan: ninguna está dentro de la otra.

<lc-exp> ::= <identificador>
         ::= (lambda (<identificador>) <lc-exp>)
         ::= (<lc-exp> <lc-exp>)
Debe cumplir:
(sombra? 'x) → #f
(sombra? '(lambda (x) (lambda (y) x))) → #f
(sombra? '(lambda (x) (lambda (x) x))) → #t
(sombra? '((lambda (x) x) (lambda (x) x))) → #f
(sombra? '(lambda (a) ((lambda (b) b) (lambda (a) a)))) → #t
|#

(define (esta? v lst)
  (cond
    ((null? lst) #f)
    ((eq? v (car lst)) #t)
    (else (esta? v (cdr lst)))))

(define (sombra? e)
  (mirar e '()))

(define (mirar e vistas)
  (cond
    ((symbol? e)
     #f)

    ((eq? (car e) 'lambda)
     (if (esta? (caadr e) vistas)
         #t
         (mirar (caddr e)
                (cons (caadr e) vistas))))

    (else
     (or (mirar (car e) vistas)
         (mirar (cadr e) vistas)))))
#|
Pasa las 5 pruebas. La lista de nombres vistos crece al bajar y nunca se comparte entre ramas hermanas, que es exactamente cómo se comporta el alcance léxico.
Ese acumulador es un ambiente en miniatura: guarda qué nombres están declarados en el punto donde uno va leyendo.
|#

#|
5. Cambiar el nombre sin cambiar el significado
Escriba renombra, que reemplaza por otro las referencias libres de un identificador. Las que están bajo una lambda que declara ese mismo nombre no se tocan:
pertenecen a otra declaración y cambiarlas cambiaría el significado. Cuando la lambda declara justamente el nombre buscado, la expresión se devuelve tal como está.

<lc-exp> ::= <identificador>
         ::= (lambda (<identificador>) <lc-exp>)
         ::= (<lc-exp> <lc-exp>)
Debe cumplir:
(renombra 'x 'z 'x) → z
(renombra 'x 'z 'y) → y
(renombra 'x 'z '(lambda (x) x)) → (lambda (x) x)
(renombra 'x 'z '(lambda (y) x)) → (lambda (y) z)
(renombra 'x 'z '(x (lambda (x) x))) → (z (lambda (x) x))
(renombra 'x 'z '((lambda (y) x) x)) → ((lambda (y) z) z)
|#

(define (renombra viejo nuevo e)
  (cond
    ((symbol? e)
     (if (eq? e viejo)
         nuevo
         e))

    ((eq? (car e) 'lambda)
     (if (eq? (car (cadr e)) viejo)
         e
         (list 'lambda
               (cadr e)
               (renombra viejo nuevo (caddr e)))))

    (else
     (list
      (renombra viejo nuevo (car e))
      (renombra viejo nuevo (cadr e))))))
#|
Pasa las 6 pruebas. Lo que detiene el cambio es la declaración, no la profundidad ni la posición. Este procedimiento es la parte fácil de la sustitución que usan los lenguajes funcionales;
la difícil aparece cuando lo que se mete adentro trae sus propias variables libres.
|#

#|
(define e '(lambda (x) (lambda (x) (x y))))

(list (cadr e) (caddr e))

((x) (lambda (x) (x y)))
|#