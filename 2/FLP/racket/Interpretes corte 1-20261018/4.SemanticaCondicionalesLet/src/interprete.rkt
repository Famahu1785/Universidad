#lang eopl

;; ============================================================================
;; INTÉRPRETE: evaluar-programa y evaluación de expresiones
;; ============================================================================
;; Núcleo del intérprete: recorre el AST por casos y produce el valor
;; expresado de cada expresión en un ambiente dado.

(require "sintaxis.rkt")
(require "ambiente.rkt")
(require "primitivas.rkt")

(provide (all-defined-out))


;; ============================================================================
;; 5. EVALUADOR (Núcleo del intérprete)
;; ============================================================================
;; EOPL §3.2 - §3.3
;; Se extiende el evaluador con tres nuevas cláusulas:
;;   - true-exp / false-exp: retornan booleanos de Scheme
;;   - if-exp: evaluación condicional
;;   - let-exp: extensión del ambiente con ligaduras locales

;; evaluar-programa : Programa -> Valor expresado
(define evaluar-programa
  (lambda (pgm)
    (cases programa pgm
      (a-program (exp) (evaluar-expresion exp ambiente-inicial))
      ))
  )

;; evaluar-expresion : Expresión x Ambiente -> Valor expresado
;; Especificación por casos (EOPL §3.3):
;;
;;   (lit-exp n)                       => n
;;   (var-exp x)                       => (apply-env amb x)
;;   (true-exp)                        => #true
;;   (false-exp)                       => #false
;;   (if-exp cond cons alt)            => si (eval cond) entonces (eval cons)
;;                                        sino (eval alt)
;;   (let-exp ids rands body)          => evaluar body en amb extendido
;;                                        con ids = (eval rands)
;;   (prim-exp op args)                => aplicar op a (eval* args)
(define evaluar-expresion
  (lambda (exp amb)
    (cases expresion exp
      ;; Literal numérico: retorna el número
      (lit-exp (dato) dato)

      ;; Variable: busca su valor denotado en el ambiente
      (var-exp (id) (apply-env amb id))

      ;; ---- NUEVO: Literales booleanos ----
      ;; true y false se mapean directamente a #true y #false de Scheme
      (true-exp () #true)
      (false-exp () #false)

      ;; Aplicación de primitiva: evalúa argumentos y aplica operación
      (prim-exp (prim args)
                (let
                    (
                     (lista-numeros (map (lambda (x) (evaluar-expresion x amb)) args))
                     )
                  (evaluar-primitiva prim lista-numeros)
                  )
                )

      ;; ---- NUEVO: Condicional if-then-else (EOPL §3.3) ----
      ;; 1. Evalúa la condición en el ambiente actual
      ;; 2. Si el resultado es #true, evalúa el consecuente
      ;; 3. Si el resultado es #false, evalúa la alternativa
      ;; Nota: solo se evalúa UNA de las dos ramas (evaluación perezosa
      ;; de las ramas, aunque la condición se evalúa estrictamente).
      ;;
      ;; Ejemplo: if >(x, y) then x else y
      ;;   con amb = [x=4, y=2, ...]:
      ;;   1. eval >(x,y) => >(4,2) => #true
      ;;   2. como es #true, eval x => 4
      (if-exp (condicion hace-verdadero hace-falso)
              (let
                  (
                   (test-value (evaluar-expresion condicion amb))
                   )
                (if (boolean? test-value)
                    (if
                     test-value
                     (evaluar-expresion hace-verdadero amb)
                     (evaluar-expresion hace-falso amb)
                     )

                    (eopl:error "El test-exp debe ser un booleano " condicion)
                    )
                )
              )

      ;; ---- NUEVO: Ligaduras locales let (EOPL §3.3.2) ----
      ;; Semántica:
      ;;   1. Evalúa TODAS las expresiones rands en el ambiente actual (amb)
      ;;   2. Extiende amb con un nuevo marco: ids = valores evaluados
      ;;   3. Evalúa el cuerpo body en el ambiente extendido
      ;;
      ;; Esto implementa la regla:
      ;;   (value-of (let-exp vars exps body) ρ)
      ;;     = (value-of body [vars = (value-of* exps ρ)] ρ)
      ;;
      ;; Ejemplo: let a = 10 b = 20 in +(a, b)
      ;;   1. eval 10 => 10, eval 20 => 20
      ;;   2. nuevo ambiente: [a=10, b=20] ──▶ amb
      ;;   3. eval +(a, b) en [a=10, b=20] ──▶ amb => 30
      ;;
      ;; Nota: al evaluar rands en amb (no en el extendido),
      ;; las ligaduras del let NO son visibles entre sí.
      ;; Es decir: let x = 1 y = x in ... => ERROR si x no estaba en amb
      (let-exp (ids rands body)
               (let
                   (
                    (lvalues (map (lambda (x) (evaluar-expresion x amb)) rands))
                    )
                 (evaluar-expresion body (ambiente-extendido ids lvalues amb))
                 )
               )
      )

    
    )
  )
