#lang eopl
;;1
;;<lista-S> ::= '()
;;          ::= <lst><list-S>

;;<lst>  ::= <simbolo>
;;       ::= <simbolo><lst>

;;Ejemplo
(define lista-S1 '())
(define lista-S2 '(x))
(define lista-S3 '(x (s k) (s k t) y))
(define lista-S4 '(x (s k) (3 k t) y))

(define in-lst?
  (lambda (l)
    (cond     
      [(symbol? l) #T]
       [(null? (cdr l)) (symbol? (car l))]
      [else
       (and
        (symbol? (car l))
        (in-lst? (cdr l)))])))

(define in-S?
  (lambda (l)
    (cond
      [(null? l) #T]
      [else
       (and
        (in-lst? (car l))
        (in-S? (cdr l)))])))
(display "1a\n")
(display (in-S? lista-S1))
(display (in-S? lista-S2))
(display (in-S? lista-S3))
(display (in-S? lista-S4))


(define buscar-simbolo
  (lambda (l s)
    (cond
      [(null? l) #F]
      [(buscar-simbolo-lst (car l) s) #T]
      [else
       (buscar-simbolo (cdr l) s)])
     ))

(define buscar-simbolo-lst
  (lambda (x s)
    (cond
      [(symbol? x) (eqv? x s)]
      [(null? (cdr x)) (eqv? (car x) s)]
      [(eqv? (car x) s) #T]
      [else
       (buscar-simbolo-lst (cdr x) s)])))

(display "\n1b\n")
(display (buscar-simbolo lista-S1 'x))
(display (buscar-simbolo lista-S2 'x))
(display (buscar-simbolo lista-S3 't))

(define simbolo-mayor
  (lambda (l)
    (letrec
        (
         (aux (lambda (l1 acc)
                (cond
                  [(null? l1) acc]
                  [(string>?
                    (symbol->string (simbolo-mayor-lst (car l1)))
                             (symbol->string acc))
                   (aux (cdr l1) (simbolo-mayor-lst (car l1)))
                   ]
                  [else  (aux (cdr l1) acc)])
                )
              )
         )
      (aux l '| |)
      )))

(define simbolo-mayor-lst
  (lambda (l)
    (letrec
        (
         (compare
          (lambda (s1 s2)
            (if
              (string>? (symbol->string s1)
                         (symbol->string s2))
              s1
              s2)))
         
         (aux-lst
          (lambda (l1 acc)
            (cond
              [(symbol? l1) (compare l1 acc)]
              [(null? (cdr l1)) (compare (car l1) acc)]
              [else (aux-lst (cdr l1) (compare (car l1) acc))]
              ))))
      (aux-lst l '| |)
      )
   
    )
  )

(display "\n1c\n")
(display (simbolo-mayor lista-S1))
(display (simbolo-mayor lista-S2))
(display (simbolo-mayor lista-S3))
      
;;Punto 2 arboles
;;<arbol-t> ::= '()
;;          ::= <int>
;;          ::=< symbol> <arbol-t> <arbol-t> <arbol-t>

(define arbol-t1 '())
(define arbol-t2 2)
(define arbol-t3 '(x (y () () (s 1 4 ()))
                     (s (x 1 2 3) (y 2 3 4) (z () () 3))
                     ()))

(define buscar-simbolo-arb
  (lambda (arb s)
    (cond
      [(or (null? arb) (number? arb)) #F]
      [(eqv? (car arb) s) #T]
      [else
       (or
        (buscar-simbolo-arb (cadr arb) s)
        (buscar-simbolo-arb (caddr arb) s)
        (buscar-simbolo-arb (cadddr arb) s))])))


(display "\n2a\n")
(display (buscar-simbolo-arb arbol-t1 'x))
(display (buscar-simbolo-arb arbol-t2 'x))
(display (buscar-simbolo-arb arbol-t3 'x))


(define arbol-lista
  (lambda (arb)
    (cond
      [(null? arb) '()]
      [(number? arb) (list arb)]
      [else
       (append
        (list (car arb))
        (arbol-lista (cadr arb))
        (arbol-lista (caddr arb))
        (arbol-lista (cadddr arb)))])))


(display "\n2b\n")
(display (arbol-lista arbol-t1))
(display (arbol-lista arbol-t2))
(display (arbol-lista arbol-t3))

(define suma-elemento
  (lambda (arb)
    (cond
      [(null? arb) 0]
      [(number? arb) arb]
      [else
       (+
        (suma-elemento (cadr arb))
        (suma-elemento (caddr arb))
        (suma-elemento (cadddr arb)))])))
(display "\n2c\n")
(display (suma-elemento arbol-t1))
(display (suma-elemento arbol-t2))
(display (suma-elemento arbol-t3))


;;Vamos a usar valores por defecto aqui, es equivalente a la solución con letrec
(define mayor-elemento
  (lambda (arb [acc 0])
    (cond
      ;;Casos base
      [(null? arb) acc]
      [(number? arb) (if (> arb acc) arb acc)]
      [else
       (let
           (
            ;;Caso recursivo
            (h1 (mayor-elemento (cadr arb) acc))
            (h2 (mayor-elemento (caddr arb) acc))            
            (h3 (mayor-elemento (cadddr arb) acc))
            )
         (if (and (> h1 h2) (> h1 h3))
             h1
             (if (> h2 h3)
                 h2
                 h3)))])))
     
(display "\n2d\n")
(display (mayor-elemento arbol-t1))
(display (mayor-elemento arbol-t2))
(display (mayor-elemento arbol-t3))

;;3a)
;;(0,1)->(1,8)->(2,15)->(3,22)->....

;;3b)
;;(0,1)->(1,2)->(2,4)->(3,8)->(4,16)->...

;;3c)
;;(0,0,1)->(1,0,1)->(2,0,1)->(3,0,1)->(4,0,1)->(5,0,1)

;;3b
;;(0,1,0)->(1,2,1)->(2,4,3)->(3,6,7)->(4,8,13)