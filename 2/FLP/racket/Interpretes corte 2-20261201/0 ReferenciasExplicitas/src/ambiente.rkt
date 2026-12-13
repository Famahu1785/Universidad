#lang eopl

;; TAD ambiente del lenguaje con referencias explícitas. Es el mismo del
;; lenguaje con letrec: los identificadores se ligan a valores expresados, y
;; una referencia es uno de esos valores (EOPL §4.2).

(require "sintaxis.rkt")
(require "valores.rkt")

(provide (all-defined-out))


;; =============================================================================
;;  Valores expresados = Número + Booleano + ProcVal + Ref
;;  Valores denotados  = Valores expresados
;;
;;  El ambiente no cambia respecto al de letrec. La memoria mutable está en
;;  el almacén, y al ambiente solo llega una referencia cuando el programa la
;;  liga con let o la pasa como argumento:
;;
;;    let c = newref(0) in ...     liga c a una referencia, no a una celda
;; =============================================================================

(define-datatype ambiente ambiente?
  (ambiente-vacio)
  (ambiente-extendido
   (lids (list-of symbol?))
   (lvalue (list-of valor-denotado?))
   (old-env ambiente?))
  ;; El marco de letrec guarda los nombres, los parámetros y los cuerpos, y
  ;; la clausura nace en apply-env, cada vez que se busca el nombre.
  (ambiente-extendido-recursivo
   (procnames (list-of symbol?))
   (idss (list-of (list-of symbol?)))
   (cuerpos (list-of expresion?))
   (old-env ambiente?)))

(define valor-denotado?
  (lambda (v) #true))

;; apply-env : Ambiente x Símbolo -> ValorDenotado
(define apply-env
  (lambda (env var)
    (cases ambiente env
      (ambiente-vacio ()
        (eopl:error 'apply-env "No se encuentra la variable ~s" var))
      (ambiente-extendido (lid lval old-env)
        (letrec
            ((buscar-variable
              (lambda (lid lval)
                (cond
                  [(null? lid) (apply-env old-env var)]
                  [(equal? (car lid) var) (car lval)]
                  [else (buscar-variable (cdr lid) (cdr lval))]))))
          (buscar-variable lid lval)))
      (ambiente-extendido-recursivo (procnames idss cuerpos old-env)
        (letrec
            ((buscar-variable
              (lambda (procnames idss cuerpos)
                (cond
                  [(null? procnames) (apply-env old-env var)]
                  [(equal? (car procnames) var)
                   (closure (car idss) (car cuerpos) env)]
                  [else (buscar-variable (cdr procnames) (cdr idss) (cdr cuerpos))]))))
          (buscar-variable procnames idss cuerpos))))))

;; ambiente-inicial : () -> Ambiente
;;   [x=4, y=2, z=5] --> [a=4, b=5, c=6] --> ambiente vacío
;; Es un procedimiento, igual que en los otros dos intérpretes de este tema:
;; allá cada programa reserva celdas nuevas para estas seis variables.
(define ambiente-inicial
  (lambda ()
    (ambiente-extendido '(x y z) '(4 2 5)
      (ambiente-extendido '(a b c) '(4 5 6)
        (ambiente-vacio)))))
