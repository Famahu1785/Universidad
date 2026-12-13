#lang eopl

;; ============================================================================
;; AMBIENTE: TAD de ambientes y búsqueda de variables
;; ============================================================================
;; Trae el datatype ambiente (vacío y extendido), el predicado de valor
;; denotado, apply-env y el ambiente inicial de prueba.

(provide (all-defined-out))

;; ============================================================================
;; 4. AMBIENTES (Environments)
;; ============================================================================
;; EOPL §2.2 y §3.2 - Misma interfaz que intérpretes anteriores.
;;
;; En este intérprete los ambientes son fundamentales para implementar
;; el alcance léxico (lexical scoping) de los procedimientos:
;;
;;   - Cuando se CREA un proc, se captura el ambiente actual en la clausura.
;;   - Cuando se APLICA un proc, se extiende el ambiente CAPTURADO
;;     (no el ambiente de la llamada) con las ligaduras de los parámetros.
;;
;; Ejemplo de alcance léxico:
;;
;;   let x = 10
;;   in let f = proc(y) +(x, y)       % f captura x=10
;;      in let x = 20
;;         in (f 5)                    % resultado: 15 (no 25)
;;
;;   Porque f usa x=10 del ambiente capturado, no x=20 del ambiente de llamada.

(define-datatype ambiente ambiente?
  ;; Ambiente vacío: final de la cadena de marcos
  (ambiente-vacio)

  ;; Ambiente extendido: un marco con ligaduras {var_i = val_i}
  (ambiente-extendido
   (lids (list-of symbol?))
   (lvalue (list-of value?))
   (old-env ambiente?)))

;; value? : SchemeVal -> Bool
;; Ahora los valores incluyen números, booleanos y procvals.
(define value?
  (lambda (v)
    #true))

;; apply-env : Ambiente x Símbolo -> Valor denotado
;; Busca la variable var recorriendo la cadena de marcos.
(define apply-env
  (lambda (env var)
    (cases ambiente env
      (ambiente-vacio () (eopl:error "No se encuentra la variable " var))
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
