#lang eopl

;; ============================================================================
;; INTÉRPRETE: evaluar-programa y evaluación de expresiones
;; ============================================================================
;; Trae el núcleo del intérprete: la evaluación del programa sobre el ambiente
;; inicial y la evaluación por casos de cada forma de expresión, incluidas la
;; creación de clausuras y la aplicación de procedimientos.

(require "sintaxis.rkt")
(require "ambiente.rkt")
(require "valores.rkt")
(require "primitivas.rkt")

(provide (all-defined-out))

;; ============================================================================
;; 5. EVALUADOR (Núcleo del intérprete)
;; ============================================================================
;; EOPL §3.4 - Se extiende con dos cláusulas nuevas:
;;   - proc-exp: crea una clausura (closure)
;;   - app-exp:  aplica una clausura a sus argumentos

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
;;   (proc-exp ids body)   => (closure ids body amb)
;;                            Crea una clausura que captura el ambiente actual.
;;
;;   (app-exp rator rands)  => Evalúa rator para obtener un procval,
;;                             evalúa los rands para obtener los argumentos,
;;                             extiende el ambiente CAPTURADO de la clausura
;;                             con las ligaduras parámetros=argumentos,
;;                             y evalúa el cuerpo en ese ambiente extendido.
;;
;; Regla formal (EOPL §3.4):
;;   (value-of (proc-exp vars body) ρ) = (closure vars body ρ)
;;
;;   (value-of (app-exp rator rands) ρ)
;;     = let proc = (value-of rator ρ)
;;           args = (value-of* rands ρ)
;;       in (value-of body [vars=args] ρ_clausura)
;;         donde (closure vars body ρ_clausura) = proc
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

      ;; Condicional if-then-else (con verificación de tipo)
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

      ;; ---- NUEVO: Creación de procedimiento (EOPL §3.4) ----
      ;; proc(x, y) <body>  =>  clausura que captura el ambiente actual.
      ;;
      ;; Una clausura (closure) consta de tres componentes:
      ;;   1. ids:  lista de parámetros formales
      ;;   2. body: expresión del cuerpo (AST)
      ;;   3. amb:  ambiente de CREACIÓN (capturado para alcance léxico)
      ;;
      ;; Ejemplo: let x = 10 in proc(y) +(x, y)
      ;;   Crea: (closure (y) (prim-exp +...) [x=10]──▶[a=4,...]──▶∅)
      ;;   El ambiente [x=10, ...] queda capturado dentro de la clausura.
      (proc-exp (ids body)
                (closure ids body amb))

      ;; ---- NUEVO: Aplicación de procedimiento (EOPL §3.4) ----
      ;; (<rator> <rand1> <rand2> ...)
      ;;
      ;; Pasos de evaluación:
      ;;   1. Evaluar el operador (rator) => debe producir un procval
      ;;   2. Evaluar los operandos (rands) => lista de argumentos
      ;;   3. Verificar que rator sea un procval (error si no lo es)
      ;;   4. Verificar aridad: #parámetros == #argumentos
      ;;   5. Extraer de la clausura: parámetros, cuerpo, ambiente capturado
      ;;   6. Extender el ambiente CAPTURADO (no amb) con parámetros=argumentos
      ;;   7. Evaluar el cuerpo en el ambiente extendido
      ;;
      ;; Ejemplo: let f = proc(x, y) +(x, y) in (f 3 4)
      ;;   1. eval f => (closure (x y) +(x,y) amb_capturado)
      ;;   2. eval 3 => 3, eval 4 => 4
      ;;   3. Es procval? sí
      ;;   4. 2 parámetros == 2 argumentos ✓
      ;;   5. Extraer: ids=(x y), body=+(x,y), old-env=amb_capturado
      ;;   6. Nuevo ambiente: [x=3, y=4] ──▶ amb_capturado ──▶ ...
      ;;   7. eval +(x,y) en ese ambiente => 7
      ;;
      ;; NOTA IMPORTANTE (alcance léxico vs dinámico):
      ;;   Se extiende old-env (ambiente de CREACIÓN), no amb (ambiente de LLAMADA).
      ;;   Esto implementa el alcance léxico (lexical/static scoping) de EOPL §3.4.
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
      )

    )
  )
