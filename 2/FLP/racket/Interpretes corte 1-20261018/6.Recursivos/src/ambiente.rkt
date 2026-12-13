#lang eopl

;; ============================================================================
;; AMBIENTE: el TAD de ambientes y su búsqueda
;; ============================================================================
;; Trae el datatype ambiente con sus tres variantes —vacío, extendido y
;; extendido recursivo—, el predicado de valores denotados, la operación
;; apply-env y el ambiente inicial de prueba.

(require "sintaxis.rkt")
(require "valores.rkt")
(provide (all-defined-out))

;; ============================================================================
;; 4. AMBIENTES (Environments)
;; ============================================================================
;; EOPL §2.2, §3.2, §3.4 - Se agrega una nueva variante de ambiente:
;; ambiente-extendido-recursivo, diseñada para soportar procedimientos
;; que se refieran a sí mismos.
;;
;; Interfaz del ambiente:
;;   (ambiente-vacio)                                          => ∅
;;   (ambiente-extendido vars vals env)                        => marco simple
;;   (ambiente-extendido-recursivo names paramss bodies env)   => marco recursivo
;;   (apply-env env var)                                       => búsqueda
;;
;; ¿Por qué se necesita un ambiente especial para letrec?
;;
;;   Con let + proc:
;;     let f = proc(n) ... (f ...) ... in ...
;;     Al crear la clausura de f, el ambiente aún NO contiene a f.
;;     => La clausura captura un ambiente sin f => ERROR al llamar (f ...)
;;
;;   Con letrec:
;;     El ambiente-extendido-recursivo NO almacena clausuras directamente.
;;     En su lugar, almacena los nombres, parámetros y cuerpos de los procs.
;;     Cuando apply-env busca uno de estos nombres, GENERA la clausura
;;     en ese momento, pasando como ambiente de captura el propio ambiente
;;     recursivo (env, no old-env). Así la clausura "se ve a sí misma".
;;
;; Diagrama del ambiente con letrec:
;;
;;   letrec fact(n) = ... in ...
;;
;;   ┌─────────────────────────────────────────────┐
;;   │ ambiente-extendido-recursivo                │
;;   │   nombres:  (fact)                          │
;;   │   params:   ((n))                           │
;;   │   cuerpos:  (<body-fact>)                   │◄──┐
;;   │   old-env ──▶ [x=4,...] ──▶ ... ──▶ ∅      │   │
;;   └─────────────────────────────────────────────┘   │
;;       │                                             │
;;       │ apply-env(env, 'fact) genera:               │
;;       ▼                                             │
;;   (closure (n) <body-fact> env) ─────────────────────┘
;;                                  ↑ apunta al propio ambiente recursivo
;;                                    (esto permite la autoreferencia)

(define-datatype ambiente ambiente?
  ;; Ambiente vacío: final de la cadena de marcos
  (ambiente-vacio)

  ;; Ambiente extendido simple: un marco con ligaduras {var_i = val_i}
  (ambiente-extendido
   (lids (list-of symbol?))
   (lvalue (list-of value?))
   (old-env ambiente?))

  ;; NUEVO: Ambiente extendido recursivo (EOPL §3.4)
  ;; No almacena clausuras, sino los "ingredientes" para generarlas:
  ;;   - nombre-procedimientos: nombres de los procs definidos
  ;;   - argumentos-proc:       lista de listas de parámetros formales
  ;;   - cuerpos-proc:          lista de cuerpos (expresiones AST)
  ;;   - old-env:               ambiente encerrado
  (ambiente-extendido-recursivo
   (nombre-procedimientos (list-of symbol?))
   (argumentos-proc (list-of (list-of symbol?)))
   (cuerpos-proc (list-of expresion?))
   (old-env ambiente?))
  )

;; value? : SchemeVal -> Bool
(define value?
  (lambda (v)
    #true))

;; apply-env : Ambiente x Símbolo -> Valor denotado
;; Busca la variable var recorriendo la cadena de marcos.
;;
;; Caso especial para ambiente-extendido-recursivo:
;;   Si la variable coincide con un nombre de procedimiento recursivo,
;;   se GENERA una clausura cuyo ambiente de captura es el propio
;;   ambiente recursivo (env), no el old-env. Esto permite que el
;;   procedimiento se llame a sí mismo recursivamente.
(define apply-env
  (lambda (env var)
    (cases ambiente env
      ;; Caso base: variable libre => error
      (ambiente-vacio () (eopl:error "No se encuentra la variable " var))

      ;; Marco simple: búsqueda lineal en listas paralelas
      (ambiente-extendido (lid lval old-env)
                          (letrec
                              (
                               (buscar-variable (lambda (lid lval old-env)
                                                  (cond
                                                    [(null? lid) (apply-env old-env var)]
                                                    [(equal? (car lid) var) (car lval)]
                                                    [else
                                                     (buscar-variable (cdr lid) (cdr lval) old-env)]
                                                    )
                                                  )
                                                )
                               )
                            (buscar-variable lid lval old-env)
                            )
                          
                          )

      ;; NUEVO: Marco recursivo (EOPL §3.4)
      ;; Al encontrar el nombre del procedimiento, genera la clausura
      ;; con env (el ambiente recursivo completo) como ambiente de captura.
      ;; Esto es lo que hace posible la recursión: la clausura generada
      ;; "ve" al propio marco recursivo que la contiene.
      (ambiente-extendido-recursivo (procnames lidss cuerpos old-env)
                          (letrec
                              (
                               (buscar-variable (lambda (procnames lidss cuerpos old-env)
                                                  (cond
                                                    ;; No está en este marco => buscar en old-env
                                                    [(null? procnames) (apply-env old-env var)]
                                                    ;; Encontrado: generar clausura con env (¡no old-env!)
                                                    [(equal? (car procnames) var)
                                                     (closure
                                                      (car lidss)
                                                      (car cuerpos)
                                                      env)
                                                     ]
                                                    ;; No coincide: seguir buscando en el marco
                                                    [else
                                                     (buscar-variable (cdr procnames) (cdr lidss) (cdr cuerpos) old-env)]
                                                    )
                                                  )
                                                )
                               )
                            (buscar-variable procnames lidss cuerpos old-env)
                            )
                          )
      
      )
    )
  )

;; Ambiente inicial de prueba:
;;   [x=4, y=2, z=5] ──▶ [a=4, b=5, c=6] ──▶ ∅ (vacío)
(define ambiente-inicial
  (ambiente-extendido '(x y z) '(4 2 5)
                      (ambiente-extendido '(a b c) '(4 5 6)
                                          (ambiente-vacio))))
