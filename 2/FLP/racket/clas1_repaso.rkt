#lang eopl

#|(define (signo n)
  (cond
    ((> n 0) 'positivo)
    ((< n 0) 'negativo)
    (else 'cero)))

(display (signo -12))
(display (signo 6))|#


;ejemplos

; 1
; (display (+(* 5 (+ 2 3 )) (- 2 (* 4 (sqrt 3)))))


; 2

#|(define (funcion x y)
                 (* x y ))|#

;3 lambda (funciones anonimas), dentro del curso se utiliza las funciones es con lambda nada mas

#|(define funcion3
  (lambda (x y) (- y x)))|#

#| 4
(if <pregunta> <respuesta_true> <respuesta_false>
|#
#|(define funcion4
  (lambda (a b c)
    (if (> a b)
        ' verdadero
        'falso)))|#

;5 Funciones y condicionales

; newline: espacio de linea para esta parte ya que no se tiene todo el lenguaje liberado
; lenguaje liberado displayln

#|(define agente_discoteca
  (lambda (edad)
    (cond
      [(and (> edad 0)(< edad 18)) "No puede entrar entra"]
      [(and (>= edad 18) (< edad 30)) "Vaya a la seccion de jovenes"]
      [(and (>=  edad 30) (< edad 50)) "Vaya a la seccion adulto"]
      [(>= edad 50) "Vaya a la viejoteca"]
      [else "Edad no valida"])))

     ; esto es para mostrar el numero "edad"
     ;[else (string-append "Edad no valida" (number-> string edad))]
(display  (agente_discoteca -8))(newline)
(display  (agente_discoteca 14))(newline)
(display  (agente_discoteca 30))(newline)
(display  (agente_discoteca 58))(newline)
(display  (agente_discoteca 19))(newline)|#


; 6
;Funciones como ciudadano de primera clase

#|(define operacion
  (lambda (a b f)
    (f a b)))
; aqui la funcion esta entrando como parametro (como un valor , ya sea 5, 4, string , etc..)

(display (operacion 4 5 (lambda (x y) (expt x y)))) (newline)
; expt : elevar "potencia"
; ej: (expt 3 5) en este caso el 3 es elevado a la 5 3*3*3*3*3

(display (operacion 1 2 (lambda (z w) (> z w)))) (newline)
; #t -> verdadero  #f-> falso "boolean"|#

; 7

#|(define funcionMisterio
  (lambda (a b f)
    (cond
      [(f a) "F es cierto en a"]
      [(f b) "F es cierto en b"]
      [else "F nunca es cierto"])))
(newline)
(display (funcionMisterio 4 5 (lambda (x) (> x 5 )))) (newline)
(display (funcionMisterio 6 7 (lambda (x) (> x 5 )))) (newline) ; aqui si las dos cumplen devuelve la primera respuesta que se encuentre |#

; 8

#|
Ejemplo de como se hace en pyton
a2 = lambda x,y: x+y
b2 = lambda a,b: a*b
c2 = lambda p, o , r:  r (p,o)
d2 = lambda a,b: lambda c,d: a + b + c + d

print(a(2,3))
print(b(2,3))
print(c(4,3,a))
print(c(8,9, lambda m,n: m**n))
print(d(1,2))
print(d(1,2)(1,3))|#

#|
; Lambda como parametro

(define a2(lambda (x y) (+ x y)))
(define b2(lambda (a b) (* a b)))
(define c2(lambda (p o r) (r p o)))
(define d2(lambda (a b)(lambda (c d) (+ a b c d))))

(display(a2 2 3))(newline)
(display(b2 2 3))(newline)
(display(c2 4 3 a2))(newline)
(display(c2 8 9  (lambda (m n)  (expt m n) )))(newline)
(display(d2 1 2))(newline)
(display((d2 1 2) 1 3))(newline)|#

;Listas anteriormente
#|
Lo siguiente es lo mismo
(cons 1 (cons 2 ( cons 3 empty)))
list 1 2 3
|#

; Listas simbolicas

; estas dos son lo mismo
;(list 'a 'b 'c)
;'(a b c)
; con esto es mucho mas facil hacer lista de listas

#|
Car de una lista = devuelve el primer elemento de la lista
Cdr de una lista = da el resto de la lista despues del primer elemento
para acceder por ejemplo al segundo elemento seria (car(cdr))-> el primer elemento del resto y asi sucesivamente
(car (cdr)) = cadr
quiero acceder al tercer elemento seria (car (cdr (cdr ))) = caddr 4-> cadddr.....canr n=d-> "posicion del elemento a buscar"
el maximo elemento que puede devolver es el cuarto
|#

#|(define l1 '(1 2 (2 3 5 (c d)) v f 4 (3 5 7 8) 12 34 (3 5 (3 4 8))))
(define l2
  (list 1 2 (list 2 3 5 (list 'c 'd)) 'v 'f 4 (list 3 5 7 8) 12 34 (list 3 5 (list 3 4 8))))|#

; Ejemplo arbol
; '(k (p () ()) (u (w () (x))))
;(define arbol1'(k (p () ()) (u (w () (x)))))

#|(define l3 '(1 2 3 4 5))
(define sumar_lista
  (lambda (lst)
    (cond
      [(null? lst) 0]
      [else
       (+ (car lst) (sumar_lista (cdr lst)))])))|#





