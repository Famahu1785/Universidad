#lang eopl

;; ============================================================================
;; AMBIENTE: TAD de ambientes
;; ============================================================================
;; Representación basada en listas de la cadena de marcos, la búsqueda de
;; variables con alcance léxico y el ambiente inicial de prueba.

(provide (all-defined-out))


;; ============================================================================
;; 4. AMBIENTES (Environments)
;; ============================================================================
;; EOPL §2.2 y §3.2 - Misma interfaz que el intérprete simple.
;; El let es el primer mecanismo que introduce NUEVAS ligaduras
;; durante la evaluación, extendiendo dinámicamente el ambiente.
;;
;; Ejemplo de cómo let modifica el ambiente:
;;
;;   Ambiente actual:  [x=4, y=2, z=5] ──▶ [a=4, b=5, c=6] ──▶ ∅
;;
;;   Al evaluar: let w = 10 in +(w, x)
;;
;;   Ambiente del cuerpo: [w=10] ──▶ [x=4, y=2, z=5] ──▶ [a=4, b=5, c=6] ──▶ ∅
;;                        (nuevo)     (ambiente anterior se preserva)

(define-datatype ambiente ambiente?
  ;; Ambiente vacío: final de la cadena de marcos
  (ambiente-vacio)

  ;; Ambiente extendido: un marco con ligaduras {var_i = val_i}
  (ambiente-extendido
   (lids (list-of symbol?))
   (lvalue (list-of value?))
   (old-env ambiente?)))

;; value? : SchemeVal -> Bool
;; Todo valor de Scheme es válido (números y booleanos en este intérprete)
(define value?
  (lambda (v)
    #true))

;; apply-env : Ambiente x Símbolo -> Valor denotado
;; Busca la variable var recorriendo la cadena de marcos.
;; La búsqueda respeta el alcance léxico: los marcos más recientes
;; (más internos) tienen prioridad sobre los más antiguos.
(define apply-env
  (lambda (env var)
    (cases ambiente env
      ;; Caso base: variable libre => error
      (ambiente-vacio () (eopl:error "No se encuentra la variable " var))

      ;; Caso recursivo: buscar en el marco actual, luego en el encerrado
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
      )
    )
  )

;; Ambiente inicial de prueba:
;;   [x=4, y=2, z=5] ──▶ [a=4, b=5, c=6] ──▶ ∅ (vacío)
(define ambiente-inicial
  (ambiente-extendido '(x y z) '(4 2 5)
                      (ambiente-extendido '(a b c) '(4 5 6)
                                          (ambiente-vacio))))
