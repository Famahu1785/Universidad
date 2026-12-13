#lang eopl

;; TAD ambiente del lenguaje con paso por referencia. Es el mismo del lenguaje
;; con asignación: cada identificador se liga a una referencia del almacén
;; (EOPL §4.3 y §4.5.1).

(require "sintaxis.rkt")
(require "almacen.rkt")
(require "valores.rkt")

(provide (all-defined-out))


;; =============================================================================
;;  Valores expresados = Número + Booleano + ProcVal
;;  Valores denotados  = Ref(Valor expresado)
;;
;;  Es el cambio de todo el tema. El ambiente ya no guarda el valor de x:
;;  guarda la referencia de la celda donde está el valor. Leer x es buscar su
;;  referencia y hacer deref; asignar x es buscar la misma referencia y hacer
;;  setref!. Dos partes del programa que vean el mismo eslabón ven la misma
;;  celda, y por eso una asignación hecha en una se ve en la otra.
;;
;;    ambiente                          almacén
;;    [m -> (a-ref 6)] --> ...          0: 4   1: 2   ...   6: 3
;; =============================================================================

(define-datatype ambiente ambiente?
  (ambiente-vacio)
  (ambiente-extendido
   (lids (list-of symbol?))
   (lrefs (list-of referencia?))
   (old-env ambiente?))
  ;; El marco de letrec es el del lenguaje con letrec: nombres, parámetros y
  ;; cuerpos. Lo nuevo está en apply-env.
  (ambiente-extendido-recursivo
   (procnames (list-of symbol?))
   (idss (list-of (list-of symbol?)))
   (cuerpos (list-of expresion?))
   (old-env ambiente?)))

;; apply-env : Ambiente x Símbolo -> Ref
;; Devuelve la referencia, no el valor. Quien necesita el valor hace deref.
;;
;; En el marco recursivo, buscar un nombre fabrica la clausura, como en el
;; lenguaje con letrec, y además reserva una celda para ella: el ambiente
;; tiene que devolver una referencia. Cada búsqueda reserva una celda nueva
;; (EOPL §4.3).
(define apply-env
  (lambda (env var)
    (cases ambiente env
      (ambiente-vacio ()
        (eopl:error 'apply-env "No se encuentra la variable ~s" var))
      (ambiente-extendido (lid lref old-env)
        (letrec
            ((buscar-variable
              (lambda (lid lref)
                (cond
                  [(null? lid) (apply-env old-env var)]
                  [(equal? (car lid) var) (car lref)]
                  [else (buscar-variable (cdr lid) (cdr lref))]))))
          (buscar-variable lid lref)))
      (ambiente-extendido-recursivo (procnames idss cuerpos old-env)
        (letrec
            ((buscar-variable
              (lambda (procnames idss cuerpos)
                (cond
                  [(null? procnames) (apply-env old-env var)]
                  [(equal? (car procnames) var)
                   (newref (closure (car idss) (car cuerpos) env))]
                  [else (buscar-variable (cdr procnames) (cdr idss) (cdr cuerpos))]))))
          (buscar-variable procnames idss cuerpos))))))

;; ambiente-inicial : () -> Ambiente
;;   [x=4, y=2, z=5] --> [a=4, b=5, c=6] --> ambiente vacío
;; Reserva seis celdas, en ese orden: x, y, z en las posiciones 0, 1 y 2, y
;; a, b, c en la 3, la 4 y la 5. Por eso es un procedimiento: cada programa
;; arranca con el almacén vacío y necesita sus propias celdas.
(define ambiente-inicial
  (lambda ()
    (ambiente-extendido '(x y z) (list (newref 4) (newref 2) (newref 5))
      (ambiente-extendido '(a b c) (list (newref 4) (newref 5) (newref 6))
        (ambiente-vacio)))))
