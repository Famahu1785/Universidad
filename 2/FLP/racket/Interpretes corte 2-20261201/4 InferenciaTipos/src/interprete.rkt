#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Intérprete de INFERRED: eval-program, eval-expression y la
;;;;; aplicación de procedimientos.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Secciones 3.2 a 3.4.
;;;;;
;;;;; Regla obligatoria del curso para if-exp:
;;;;;   La cláusula if-exp en eval-expression DEBE evaluar la prueba,
;;;;;   verificar boolean? y abortar con eopl:error si falla. Nunca
;;;;;   delegar al `if` de Racket sobre el resultado de eval-expression
;;;;;   sin verificar el tipo. La regla aplica también aquí, aunque la
;;;;;   inferencia ya garantice que en programas bien tipados la prueba
;;;;;   será booleana: protege la ejecución contra programas que
;;;;;   evitaron el chequeador.
;***********************************************************************************************************************

(require "sintaxis.rkt")
(require "valores.rkt")
(require "ambiente.rkt")
(require "primitivas.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;************************************************    5. El Intérprete    ***********************************************
;***********************************************************************************************************************

;eval-program: <program> -> <expressed-value>
; Evalúa un programa INFERRED. El valor expresado puede ser un entero,
; un booleano o un procval (closure). El ambiente inicial es el vacío,
; sincronizado con empty-tenv para preservar el invariante: todo
; programa que pasa la inferencia no produce errores de tipo en
; ejecución.
(define eval-program
  (lambda (pgm)
    (cases program pgm
      (a-program (body)
                 (eval-expression body (init-env))))))

;init-env: -> <environment>
; Ambiente inicial sincronizado con empty-tenv: vacío. Toda variable
; debe ligarse explícitamente con let, letrec o proc.
(define init-env
  (lambda ()
    (empty-env)))

;; Ambientes iniciales legacy (no usados; se conservan como referencia
;; para tests no tipados que existían en versiones anteriores).
;(define init-env-legacy-1
;  (lambda ()
;    (extend-env '(x y z) '(4 2 5) (empty-env))))
;
;(define init-env-legacy-2
;  (lambda ()
;    (extend-env
;     '(x y z f)
;     (list 4 2 5
;           (closure '(y)
;                    (primapp-exp (mult-prim)
;                                 (cons (var-exp 'y)
;                                       (cons (primapp-exp (decr-prim)
;                                                          (cons (var-exp 'y) '()))
;                                             '())))
;                    (empty-env)))
;     (empty-env))))

;eval-expression: <expression> <environment> -> <expressed-value>
; Evalúa la expresión en el ambiente recibido.
(define eval-expression
  (lambda (exp env)
    (cases expression exp
      (lit-exp (datum) datum)
      (var-exp (id) (apply-env env id))
      (primapp-exp (prim rands)
                   (let ((args (eval-rands rands env)))
                     (apply-primitive prim args)))
      ;; Regla obligatoria del curso para if-exp:
      ;; evaluamos la prueba, exigimos un booleano explícito y
      ;; abortamos con eopl:error si no lo es. Nunca delegamos al
      ;; if de Racket sin verificar el tipo del test-value. La regla
      ;; se mantiene aun cuando la inferencia haya garantizado el
      ;; tipo: programas que evitan el inferidor deben fallar aquí.
      (if-exp (test-exp true-exp false-exp)
              (let ((test-value (eval-expression test-exp env)))
                (if (boolean? test-value)
                    (if test-value
                        (eval-expression true-exp env)
                        (eval-expression false-exp env))
                    (eopl:error 'eval-expression
                                "if-exp: la prueba no es booleana: ~s" test-value))))
      (let-exp (ids rands body)
               (let ((args (eval-rands rands env)))
                 (eval-expression body
                                  (extend-env ids args env))))
      (proc-exp (args-texps ids body)
                (closure ids body env))
      (app-exp (rator rands)
               (let ((proc (eval-expression rator env))
                     (args (eval-rands rands env)))
                 (if (procval? proc)
                     (apply-procedure proc args)
                     (eopl:error 'eval-expression
                                 "Attempt to apply non-procedure ~s" proc))))
      (letrec-exp (result-texps proc-names arg-texpss idss bodies letrec-body)
                  (eval-expression letrec-body
                                   (extend-env-recursively proc-names idss bodies env)))
      (true-exp ()
                #t)
      (false-exp ()
                 #f))))

; Aplica eval-expression a cada operando de una lista.
(define eval-rands
  (lambda (rands env)
    (map (lambda (x) (eval-rand x env)) rands)))

(define eval-rand
  (lambda (rand env)
    (eval-expression rand env)))

;true-value?: <expressed-value> -> <boolean>
; LEGACY: helper estilo C ("cero es falso, todo lo demás verdadero").
; INFERRED es estrictamente booleano: la cláusula if-exp de
; eval-expression usa boolean? + el test directo. Este helper se
; conserva por compatibilidad con material previo y NO se invoca
; desde el intérprete actual.
(define true-value?
  (lambda (x)
    (not (zero? x))))

;apply-procedure: <procval> (list-of <expressed-value>) -> <expressed-value>
; Evalúa el cuerpo de un procedimiento en el ambiente extendido con
; las ligaduras de los parámetros formales a los argumentos actuales.
(define apply-procedure
  (lambda (proc args)
    (cases procval proc
      (closure (ids body env)
               (eval-expression body (extend-env ids args env))))))

;***********************************************************************************************************************
;***********************************************************************************************************************
