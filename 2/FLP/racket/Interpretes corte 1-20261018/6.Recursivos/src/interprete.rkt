#lang eopl

;; ============================================================================
;; INTÉRPRETE: evaluación de programas y expresiones
;; ============================================================================
;; Trae evaluar-programa y la evaluación por casos de cada forma del
;; lenguaje, incluida la cláusula letrec que construye el ambiente
;; extendido recursivo.

(require "sintaxis.rkt")
(require "valores.rkt")
(require "ambiente.rkt")
(require "primitivas.rkt")
(provide (all-defined-out))

;; ============================================================================
;; 5. EVALUADOR (Núcleo del intérprete)
;; ============================================================================
;; EOPL §3.4 - Se extiende con una nueva cláusula:
;;   - letrec-exp: crea un ambiente-extendido-recursivo y evalúa el cuerpo

;; evaluar-programa : Programa -> Valor expresado
(define evaluar-programa
  (lambda (pgm)
    (cases programa pgm
      (a-program (exp) (evaluar-expresion exp ambiente-inicial))
      ))
  )

;; evaluar-expresion : Expresión x Ambiente -> Valor expresado
;; Especificación por casos (EOPL §3.4):
;;
;; Cláusulas heredadas:
;;   (lit-exp n)                       => n
;;   (var-exp x)                       => (apply-env amb x)
;;   (true-exp)                        => #true
;;   (false-exp)                       => #false
;;   (if-exp cond cons alt)            => si (eval cond) es booleano:
;;                                          #true  => (eval cons)
;;                                          #false => (eval alt)
;;                                          otro   => error
;;   (let-exp ids rands body)          => eval body en amb extendido
;;   (proc-exp ids body)               => (closure ids body amb)
;;   (app-exp rator rands)             => aplicar clausura
;;
;; Nueva cláusula:
;;   (letrec-exp names paramss bodies body)
;;     => eval body en (ambiente-extendido-recursivo names paramss bodies amb)
(define evaluar-expresion
  (lambda (exp amb)
    (cases expresion exp
      ;; Literal numérico
      (lit-exp (dato) dato)

      ;; Variable: buscar en el ambiente
      (var-exp (id) (apply-env amb id))

      ;; Literales booleanos
      (true-exp () #true)
      (false-exp () #false)

      ;; Aplicación de primitiva
      (prim-exp (prim args)
                (let
                    (
                     (lista-numeros (map (lambda (x) (evaluar-expresion x amb)) args))
                     )
                  (evaluar-primitiva prim lista-numeros)
                  )
                )

      ;; Condicional if-then-else (con verificación de tipo booleano)
      ;; Se evalúa la condición, se verifica que sea booleano con boolean?,
      ;; y solo entonces se elige la rama. Si no es booleano => error.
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

      ;; Ligaduras locales let
      (let-exp (ids rands body)
               (let
                   (
                    (lvalues (map (lambda (x) (evaluar-expresion x amb)) rands))
                    )
                 (evaluar-expresion body (ambiente-extendido ids lvalues amb))
                 )
               )

      ;; Creación de procedimiento: captura el ambiente actual
      (proc-exp (ids body)
                (closure ids body amb))

      ;; Aplicación de procedimiento (con verificaciones de tipo y aridad)
      (app-exp (rator rands)
               (let
                   (
                    (lrands (map (lambda (x) (evaluar-expresion x amb)) rands))
                    (procV (evaluar-expresion rator amb))
                    )
                 (if
                  (procval? procV)
                  (cases procval procV
                    (closure (lid body old-env)
                             (if (= (length lid) (length lrands))
                                 (evaluar-expresion body
                                                (ambiente-extendido lid lrands old-env))
                                 (eopl:error "El número de argumentos no es correcto, debe enviar" (length lid)  " y usted ha enviado" (length lrands))
                                 )
                             ))
                  (eopl:error "No puede evaluarse algo que no sea un procedimiento" procV) 
                  )
                 )
               )

      ;; ---- NUEVO: Procedimientos recursivos letrec (EOPL §3.4) ----
      ;; Semántica:
      ;;   1. Crea un ambiente-extendido-recursivo que almacena los nombres,
      ;;      parámetros y cuerpos de los procedimientos (sin crear clausuras aún)
      ;;   2. Evalúa cuerpo-letrec en ese ambiente recursivo
      ;;
      ;; Cuando durante la evaluación del cuerpo se busque uno de los nombres
      ;; del letrec (vía apply-env), se generará una clausura cuyo ambiente
      ;; de captura es el propio ambiente recursivo => permite autoreferencia.
      ;;
      ;; Regla formal:
      ;;   (value-of (letrec-exp names paramss bodies body) ρ)
      ;;     = (value-of body ρ')
      ;;       donde ρ' = (ambiente-extendido-recursivo names paramss bodies ρ)
      ;;
      ;; Traza de ejemplo: (fact 3)
      ;;   letrec fact(n) = if ==(n,0) then 1 else *(n, (fact sub1(n)))
      ;;   in (fact 3)
      ;;
      ;;   1. Crea amb_rec = {fact -> genera clausura bajo demanda} ──▶ amb
      ;;   2. eval (fact 3) en amb_rec:
      ;;      a. apply-env(amb_rec, 'fact) => (closure (n) <body> amb_rec)
      ;;      b. eval 3 => 3
      ;;      c. Extiende: [n=3] ──▶ amb_rec
      ;;      d. eval body: ==(3,0) => #false => eval *(3, (fact sub1(3)))
      ;;      e. (fact 2): apply-env genera nueva clausura con amb_rec
      ;;      f. ... recursión hasta n=0 => 1
      ;;      g. Resultado: 3 * 2 * 1 * 1 = 6
      (letrec-exp (procnames idss cuerpos cuerpo-letrec)
                  (evaluar-expresion cuerpo-letrec
                                     (ambiente-extendido-recursivo procnames idss cuerpos amb)))
      )

    )
  )
