#lang eopl

;; ============================================================================
;; AMBIENTE
;; ============================================================================
;; TAD ambiente: el datatype de ambientes, el predicado de valores denotados,
;; la búsqueda apply-env y el ambiente inicial de prueba.
;; ============================================================================

(provide (all-defined-out))


;; ============================================================================
;; 4. AMBIENTES (Environments)
;; ============================================================================
;; EOPL §2.2 y §3.2 - Un ambiente es una función de variables a valores
;; denotados. Representa las ligaduras (bindings) activas en un punto
;; de la ejecución.
;;
;; Interfaz del ambiente:
;;   (ambiente-vacio)                          => env vacío
;;   (ambiente-extendido vars vals env)        => extiende env con nuevas ligaduras
;;   (apply-env env var)                       => busca var en env
;;
;; Representación: lista enlazada de marcos (ribcage representation).
;; Cada marco contiene una lista de variables y sus valores asociados.
;;
;; Ejemplo del ambiente-inicial:
;;
;;   [x=1, y=2, z=3] ──▶ [a=4, b=5, c=6] ──▶ ∅ (vacío)
;;     (marco 1)            (marco 2)
;;
;;   (apply-env ambiente-inicial 'y) => 2    (encontrado en primer marco)
;;   (apply-env ambiente-inicial 'b) => 5    (encontrado en segundo marco)

(define-datatype ambiente ambiente?
  ;; Ambiente vacío: no contiene ligaduras.
  ;; Representa el final de la cadena de ambientes.
  (ambiente-vacio)

  ;; Ambiente extendido: agrega un nuevo marco de ligaduras.
  ;; - lids:    lista de identificadores (variables ligadas)
  ;; - lvalue:  lista de valores (correspondientes a cada variable)
  ;; - old-env: ambiente encerrado (enclosed environment)
  (ambiente-extendido
   (lids (list-of symbol?))
   (lvalue (list-of value?))
   (old-env ambiente?)))

;; value? : SchemeVal -> Bool
;; En este intérprete todo valor de Scheme es un valor válido.
;; (En capítulos posteriores de EOPL se restringe esto.)
(define value?
  (lambda (v)
    #true))

;; apply-env : Ambiente x Símbolo -> Valor denotado
;; Busca la variable var en el ambiente env.
;; Recorre la cadena de marcos de derecha a izquierda (del más reciente
;; al más antiguo), respetando el alcance léxico (lexical scoping).
;; Si la variable no se encuentra en ningún marco, se reporta un error.
;; EOPL §2.2: "apply-env searches through the environment for the variable"
(define apply-env
  (lambda (env var)
    (cases ambiente env
      ;; Caso base: ambiente vacío => variable libre (error)
      (ambiente-vacio () (eopl:error "No se encuentra la variable " var))

      ;; Caso recursivo: buscar en el marco actual
      (ambiente-extendido (lid lval old-env)
                          (letrec
                              (
                               ;; buscar-variable: recorre las listas paralelas
                               ;; de identificadores y valores del marco actual
                               (buscar-variable (lambda (lid lval old-env)
                                                  (cond
                                                    ;; Si se agotó el marco actual,
                                                    ;; buscar en el ambiente encerrado
                                                    [(null? lid) (apply-env old-env var)]
                                                    ;; Si la variable coincide, retornar su valor
                                                    [(equal? (car lid) var) (car lval)]
                                                    ;; Si no coincide, seguir buscando en el marco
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
;; Simula un ambiente con variables predefinidas para probar el intérprete.
;;
;;   [x=1, y=2, z=3] ──▶ [a=4, b=5, c=6] ──▶ ∅ (vacío)
;;     (marco 1)            (marco 2)
;;
;; Nota: en un lenguaje real, el ambiente inicial podría estar vacío
;; o contener solo variables del sistema.
(define ambiente-inicial
  (ambiente-extendido '(x y z) '(1 2 3)
                      (ambiente-extendido '(a b c) '(4 5 6)
                                          (ambiente-vacio))))

