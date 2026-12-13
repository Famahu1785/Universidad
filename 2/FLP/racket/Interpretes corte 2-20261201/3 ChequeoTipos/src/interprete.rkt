#lang eopl

;Autores: Carlos Andrés Delgado S

;***********************************************************************************************************************
;;;;; Intérprete de CHECKED: evaluación de un programa y de cada forma de
;;;;; expresión, más la aplicación de procedimientos.
;;;;;
;;;;; Referencia: Friedman & Wand, EOPL 3rd ed., Secciones 3.2 a 3.4.
;;;;;
;;;;; Regla obligatoria del curso para if-exp:
;;;;;   La cláusula if-exp en eval-expression DEBE evaluar la prueba,
;;;;;   verificar boolean? y abortar con eopl:error si falla. Nunca
;;;;;   delegar al `if` de Racket sobre el resultado de eval-expression
;;;;;   sin verificar el tipo.

(require "sintaxis.rkt"
         "valores.rkt"
         "ambiente.rkt"
         "primitivas.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;************************************************    El Interprete      ************************************************
;***********************************************************************************************************************

;eval-program: <program> -> <expressed-value>
; Evalúa un programa CHECKED. El valor expresado puede ser un entero,
; un booleano o un procval (closure). Comienza con un ambiente vacío
; para mantener el invariante: todo programa que pasa el chequeo de
; tipos no produce errores de tipo en ejecución (init-env y
; empty-tenv deben ser consistentes; ver type-of-program más abajo).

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

;; Ambientes iniciales legacy (no usados; sólo para tests no tipados):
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
      ;; if de Racket sin verificar el tipo del test-value.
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

;apply-procedure: <procval> (list-of <expressed-value>) -> <expressed-value>
; Evalúa el cuerpo del procedimiento en el ambiente extendido con sus parámetros.
(define apply-procedure
  (lambda (proc args)
    (cases procval proc
      (closure (ids body env)
               (eval-expression body (extend-env ids args env))))))
