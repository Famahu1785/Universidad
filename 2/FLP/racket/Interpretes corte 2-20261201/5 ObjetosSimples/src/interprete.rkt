#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Intérprete de SIMPLE-OBJECTS: eval-program, la evaluación de
;;;;; expresiones, la aplicación de procedimientos y el despacho de
;;;;; métodos (find-method-and-apply / apply-method), que necesitan
;;;;; evaluar cuerpos y por eso viven junto al evaluador.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Secciones 3.2 a 3.7 y 9.3, Figura 9.5.
;***********************************************************************************************************************

(require "sintaxis.rkt")
(require "almacen.rkt")
(require "ambiente.rkt")
(require "valores.rkt")
(require "primitivas.rkt")
(require "clases.rkt")

(provide (all-defined-out))

;***********************************************************************************************************************
;************************************************    El Intérprete    **************************************************
;***********************************************************************************************************************

;eval-program: <program> -> <expressed-value>
; Toma las declaraciones de clase, las elabora en the-class-env, y
; evalúa la expresión principal en el ambiente vacío.
(define eval-program
  (lambda (pgm)
    (initialize-store!)
    (cases program pgm
      (a-program (c-decls exp)
        (elaborate-class-decls! c-decls)
        (eval-expression exp (init-env))))))

;init-env: -> <environment>
; Ambiente inicial vacío. El programa principal solo accede a las
; ligaduras introducidas explícitamente por let, letrec o proc.
(define init-env
  (lambda ()
    (empty-env)))

;eval-expression: <expression> <environment> -> <expressed-value>
; Evalúa la expresión en el ambiente recibido.
(define eval-expression
  (lambda (exp env)
    (cases expression exp
      (mostrar-exp () the-class-env)
      (lit-exp (datum) datum)
      (var-exp (id) (apply-env env id))
      (primapp-exp (prim rands)
        (let ((args (eval-rands rands env)))
          (apply-primitive prim args)))
      ;; Regla obligatoria del curso para if-exp, adaptada a la
      ;; convención de booleanos del lenguaje (1 = verdadero, 0 = falso):
      ;;   evaluamos la prueba, exigimos un 0 o un 1 explícitos y
      ;;   abortamos con eopl:error si no lo es. Nunca delegamos al
      ;;   `if` de Racket sin validar el dominio del test-value.
      (if-exp (test-exp true-exp false-exp)
        (let ((test-value (eval-expression test-exp env)))
          (cond
            ((eqv? test-value 1) (eval-expression true-exp env))
            ((eqv? test-value 0) (eval-expression false-exp env))
            (else (eopl:error 'eval-expression
                              "if-exp: la prueba no es booleana (0 o 1): ~s" test-value)))))
      (let-exp (ids rands body)
        (let ((args (eval-rands rands env)))
          (eval-expression body (extend-env ids args env))))
      (proc-exp (ids body)
        (closure ids body env))
      (app-exp (rator rands)
        (let ((proc (eval-expression rator env))
              (args (eval-rands      rands env)))
          (if (procval? proc)
            (apply-procval proc args)
            (eopl:error 'eval-expression
              "Attempt to apply non-procedure ~s" proc))))
      (letrec-exp (proc-names idss bodies letrec-body)
        (eval-expression letrec-body
          (extend-env-recursively proc-names idss bodies env)))
      (varassign-exp (id rhs-exp)
        (setref!
          (apply-env-ref env id)
          (eval-expression rhs-exp env))
        1)
      (begin-exp (exp1 exps)
        (let loop ((acc (eval-expression exp1 env))
                   (exps exps))
          (if (null? exps) acc
            (loop (eval-expression (car exps) env) (cdr exps)))))

      ;; --- Cláusulas nuevas para POO (EOPL Fig. 9.5) ------------------

      ;; new construye el objeto vacío (lista de partes con campos en
      ;; cero) y dispara `initialize` sobre la clase real.
      (new-object-exp (class-name rands)
        (let ((args (eval-rands rands env))
              (obj (new-object class-name)))
          (find-method-and-apply
            'initialize class-name obj args)
          obj))

      ;; send busca el método empezando en la clase REAL del objeto.
      (method-app-exp (obj-exp method-name rands)
        (let ((args (eval-rands rands env))
              (obj (eval-expression obj-exp env)))
          (find-method-and-apply
            method-name (object->class-name obj) obj args)))

      ;; super busca el método empezando en la clase padre del método
      ;; donde aparece la llamada. Mantiene `self` igual.
      (super-call-exp (method-name rands)
        (let ((args (eval-rands rands env))
              (obj (apply-env env 'self)))
          (find-method-and-apply
            method-name (apply-env env '%super) obj args)))
      )))


(define eval-rands
  (lambda (exps env)
    (map
      (lambda (exp) (eval-expression exp env))
      exps)))

;***********************************************************************************************************************
;***********************************************************************************************************************


;***********************************************************************************************************************
;*****************************************    Aplicación de procedimientos    ******************************************
;***********************************************************************************************************************

;apply-procval: <procval> (list-of <expressed-value>) -> <expressed-value>
; Evalúa el cuerpo de un procedimiento en el ambiente extendido con
; las ligaduras de los parámetros formales a los argumentos actuales.
(define apply-procval
  (lambda (proc args)
    (cases procval proc
      (closure (ids body env)
        (eval-expression body (extend-env ids args env))))))

;***********************************************************************************************************************
;***********************************************************************************************************************


;***********************************************************************************************************************
;*********************************************    Despacho de métodos    ***********************************************
;***********************************************************************************************************************

;find-method-and-apply: <symbol> <symbol> <object> (list-of <value>) -> <value>
; Busca el método `m-name` empezando en `host-name` y subiendo en la
; jerarquía hasta encontrarlo o llegar a `object`. Si no aparece,
; aborta con error.
(define find-method-and-apply
  (lambda (m-name host-name self args)
    (if (eqv? host-name 'object)
      (eopl:error 'find-method-and-apply
        "No method for name ~s" m-name)
      (let ((m-decl (lookup-method-decl m-name
                      (class-name->method-decls host-name))))
        (if (method-decl? m-decl)
          (apply-method m-decl host-name self args)
          (find-method-and-apply m-name
            (class-name->super-name host-name)
            self args))))))

;apply-method: ejecuta el cuerpo del método con un ambiente que liga
; %super (la clase padre del método encontrado), self (la instancia
; receptora), los parámetros formales a los argumentos actuales y los
; campos VISIBLES del objeto desde la clase host hacia abajo.
(define apply-method
  (lambda (m-decl host-name self args)
    (let ((ids (method-decl->ids m-decl))
          (body (method-decl->body m-decl))
          (super-name (class-name->super-name host-name)))
      (eval-expression body
        (extend-env
          (cons '%super (cons 'self ids))
          (cons super-name (cons self args))
          (build-field-env
            (view-object-as self host-name)))))))

;***********************************************************************************************************************
;***********************************************************************************************************************
