#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Inferencia de tipos de INFERRED: las reglas de tipado y el
;;;;; unificador a la Robinson con detección de ocurrencia.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 7.3 (Inferring Types), Sección
;;;;; 7.4 (Type-Variable Substitution), Figuras 7.7 a 7.10.
;;;;;
;;;;; Trae type-of-program y type-of-expression, el unificador
;;;;; (prune-type, check-equal-type!, check-tvar-equal-type!,
;;;;; check-no-occurrence!), sus reportes de error y las reglas
;;;;; dependientes de la sintaxis (proc, aplicación, primitivas, let y
;;;;; letrec).
;***********************************************************************************************************************

(require "sintaxis.rkt")
(require "tipos.rkt")

(provide (all-defined-out))

;type-of-program: <program> -> <type>
; Calcula el tipo de un programa INFERRED partiendo del ambiente de
; tipos vacío (Figura 7.7, EOPL). Aborta con eopl:error si la
; inferencia detecta una contradicción.
(define type-of-program
  (lambda (pgm)
    (cases program pgm
      (a-program (exp) (type-of-expression exp (empty-tenv))))))

;type-of-expression: <expression> <type-environment> -> <type>
; Implementa una a una las reglas de la Figura 7.7 de EOPL. La
; cláusula if-exp es el correlato estático de la regla obligatoria
; del curso para if-exp: exige test booleano (vía check-equal-type!
; contra bool-type) y ramas con tipos unificables.
(define type-of-expression
  (lambda (exp tenv)
    (cases expression exp
      (lit-exp (number)
               int-type)
      (true-exp ()
                bool-type)
      (false-exp ()
                 bool-type)
      (var-exp (id)
               (apply-tenv tenv id))
      (if-exp (test-exp true-exp false-exp)
              (let ((test-type (type-of-expression test-exp tenv))
                    (false-type (type-of-expression false-exp tenv))
                    (true-type (type-of-expression true-exp tenv)))
                (check-equal-type! test-type bool-type test-exp)
                (check-equal-type! true-type false-type exp)
                true-type))
      (proc-exp (texps ids body)
                (type-of-proc-exp texps ids body tenv))
      (primapp-exp (prim rands)
                   (type-of-application
                    (type-of-primitive prim)
                    (types-of-expressions rands tenv)
                    prim rands exp))
      (app-exp (rator rands)
               (type-of-application
                (type-of-expression rator tenv)
                (types-of-expressions rands tenv)
                rator rands exp))
      (let-exp (ids rands body)
               (type-of-let-exp ids rands body tenv))
      (letrec-exp (result-texps proc-names texpss idss bodies letrec-body)
                  (type-of-letrec-exp result-texps proc-names texpss idss bodies
                                      letrec-body tenv)))))

;; --- Unificador (Figura 7.9, EOPL) -----------------------------------

;prune-type: <type> -> <type>
; Sigue la cadena de tvar llenas hasta encontrar la "raíz": un
; atomic-type, un proc-type, o una tvar vacía. Es la operación clásica
; "find" / "zonk" de los unificadores con asignación destructiva.
; Sin esta pasada el chequeo de ocurrencia produce falsos positivos
; cuando una tvar ya estaba reenviada a otra (situación que ocurre
; cuando el mismo identificador se aplica a más de un argumento).
(define prune-type
  (lambda (ty)
    (if (and (tvar-type? ty) (tvar-non-empty? ty))
        (prune-type (tvar->contents ty))
        ty)))

;check-equal-type!: <type> <type> <expression> -> #t
; Unificador de Robinson sobre el TAD `type`. Cinco casos por análisis
; sintáctico:
;   1. Si t1 y t2 son el mismo valor en Scheme, éxito sin asignación.
;   2. Si t1 (o t2) es tvar-type, delega en check-tvar-equal-type!.
;   3. Si ambos son atómicos, los nombres deben coincidir.
;   4. Si ambos son proc-type, deben tener la misma aridad y unificar
;      argumentos y resultado componente a componente.
;   5. Cualquier otro caso se reporta como error de tipo.
; A diferencia del unificador del checker, este puede MODIFICAR el
; contenedor de variables de tipo (vía check-tvar-equal-type!). Antes
; de ramificar se aplica prune-type a ambos lados para resolver
; cadenas de reenvío de tvar.
(define check-equal-type!
  (lambda (t1 t2 exp)
    (let ((t1 (prune-type t1))
          (t2 (prune-type t2)))
      (cond
        ((eqv? t1 t2))
        ((tvar-type? t1) (check-tvar-equal-type! t1 t2 exp))
        ((tvar-type? t2) (check-tvar-equal-type! t2 t1 exp))
        ((and (atomic-type? t1) (atomic-type? t2))
         (if (not
               (eqv?
                 (atomic-type->name t1)
                 (atomic-type->name t2)))
           (raise-type-error t1 t2 exp)
           #t))
        ((and (proc-type? t1) (proc-type? t2))
         (let ((arg-types1 (proc-type->arg-types t1))
               (arg-types2 (proc-type->arg-types t2))
               (result-type1 (proc-type->result-type t1))
               (result-type2 (proc-type->result-type t2)))
           (if (not
                 (= (length arg-types1) (length arg-types2)))
             (raise-wrong-number-of-arguments t1 t2 exp)
             (begin
               (for-each
                 (lambda (t1 t2)
                   (check-equal-type! t1 t2 exp))
                 arg-types1 arg-types2)
               (check-equal-type!
                 result-type1 result-type2 exp)))))
        (else (raise-type-error t1 t2 exp))))))

;check-tvar-equal-type!: <tvar-type> <type> <expression> -> #t
; Casos sobre el contenedor de la tvar:
;   - llena: el contenido ya fija el tipo, se delega en
;     check-equal-type! con dicho contenido.
;   - vacía: se intenta llenar con `ty`. Antes se ejecuta el chequeo
;     de ocurrencia para evitar tipos cíclicos del estilo tx = (tx -> t).
(define check-tvar-equal-type!
  (lambda (tvar ty exp)
    (if (tvar-non-empty? tvar)
      (check-equal-type! (tvar->contents tvar) ty exp)
      (begin
        (check-no-occurrence! tvar ty exp)
        (tvar-set-contents! tvar ty)))))

;check-no-occurrence!: <tvar-type> <type> <expression> -> #t
; Recorre `ty` recursivamente buscando si la variable `tvar` aparece
; dentro. Si la encuentra, aborta con error de ocurrencia. Las tvar
; llenas se siguen por su contenido (zonking implícito).
(define check-no-occurrence!
  (lambda (tvar ty exp)
    (letrec
      ((loop
         (lambda (ty1)
           (cases type ty1
             (atomic-type (name) #t)
             (proc-type (arg-types result-type)
               (begin
                 (for-each loop arg-types)
                 (loop result-type)))
             (tvar-type (num vec)
               (if (tvar-non-empty? ty1)
                 (loop (tvar->contents ty1))
                 (if (eqv? tvar ty1)
                     (raise-occurrence-check tvar ty exp)
                     #t)))))))
      (loop ty))))

;; --- Reportes de error del unificador --------------------------------

(define raise-type-error
  (lambda (t1 t2 exp)
    (eopl:error 'check-equal-type!
      "Type mismatch: ~s doesn't match ~s in ~s~%"
      (type-to-external-form t1)
      (type-to-external-form t2)
      exp)))

(define raise-wrong-number-of-arguments
  (lambda (t1 t2 exp)
    (eopl:error 'check-equal-type!
      "Different numbers of arguments ~s and ~s in ~s~%"
      (type-to-external-form t1)
      (type-to-external-form t2)
      exp)))

(define raise-occurrence-check
  (lambda (tvnum t2 exp)
    (eopl:error 'check-equal-type!
      "Can't unify: ~s occurs in type ~s in expression ~s~%"
      (type-to-external-form tvnum)
      (type-to-external-form t2)
      exp)))

;; --- Reglas dependientes de la sintaxis ------------------------------

;type-of-proc-exp: (list-of <optional-type-exp>) (list-of <symbol>) <expression> <tenv> -> <type>
; Calcula el tipo de proc-exp. Cada texp se expande con
; expand-optional-type-expression: si el programador escribió un tipo
; concreto se usa tal cual; si escribió `?`, se emite una variable de
; tipo fresca. Luego se tipa el cuerpo en el ambiente extendido.
(define type-of-proc-exp
  (lambda (texps ids body tenv)
    (let ((arg-types (expand-optional-type-expressions texps tenv)))
      (let ((result-type
             (type-of-expression body
                                 (extend-tenv ids arg-types tenv))))
        (proc-type arg-types result-type)))))

;type-of-application: <type> (list-of <type>) <expression> (list-of <expression>) <expression> -> <type>
; Calcula el tipo de una aplicación. La técnica clásica de inferencia
; (Figura 7.10, EOPL): se introduce una tvar fresca para el resultado
; y se UNIFICA el tipo del operador contra (proc-type actual-types
; result-type). La unificación propaga las restricciones a todas las
; subexpresiones por efectos sobre los contenedores de las tvar.
(define type-of-application
  (lambda (rator-type actual-types rator rands exp)
    (let ((result-type (fresh-tvar)))
      (check-equal-type!
        rator-type
        (proc-type actual-types result-type)
        exp)
      result-type)))

;type-of-primitive: <primitive> -> <type>
; Asigna a cada primitiva su tipo procedimiento.
(define type-of-primitive
  (lambda (prim)
    (cases primitive prim
      (add-prim ()
                (proc-type (list int-type int-type) int-type))
      (substract-prim ()
                      (proc-type (list int-type int-type) int-type))
      (mult-prim ()
                 (proc-type (list int-type int-type) int-type))
      (incr-prim ()
                 (proc-type (list int-type) int-type))
      (decr-prim ()
                 (proc-type (list int-type) int-type))
      (zero-test-prim ()
                      (proc-type (list int-type) bool-type))
      (menor-prim () (proc-type (list int-type int-type) bool-type))
      (mayor-prim () (proc-type (list int-type int-type) bool-type)))))

;types-of-expressions: (list-of <expression>) <tenv> -> (list-of <type>)
; Aplica type-of-expression a cada expresión de la lista.
(define types-of-expressions
  (lambda (rands tenv)
    (map (lambda (exp) (type-of-expression exp tenv)) rands)))

;type-of-let-exp: (list-of <symbol>) (list-of <expression>) <expression> <tenv> -> <type>
; Calcula el tipo de una expresión let-exp: tipa cada inicializador,
; extiende el ambiente, y tipa el cuerpo.
(define type-of-let-exp
  (lambda (ids rands body tenv)
    (let ((tenv-for-body
           (extend-tenv
            ids
            (types-of-expressions rands tenv)
            tenv)))
      (type-of-expression body tenv-for-body))))

;type-of-letrec-exp: ... -> <type>
; Calcula el tipo de letrec-exp con anotaciones opcionales. Como en
; CHECKED, cada nombre `p_i` recibe un tipo procedimiento construido
; con sus tipos opcionales expandidos. Cada cuerpo se tipa en el
; ambiente extendido con todos los `p_i` y sus parámetros, y su tipo
; se UNIFICA contra el tipo resultado declarado.
(define type-of-letrec-exp
  (lambda (result-texps proc-names arg-optional-texpss idss bodies letrec-body tenv)
    (let ((arg-typess (map (lambda (texps)
                             (expand-optional-type-expressions texps tenv))
                           arg-optional-texpss))
          (result-types (expand-optional-type-expressions result-texps tenv)))
      (let ((the-proc-types
             (map proc-type arg-typess result-types)))
        (let ((tenv-for-body
               (extend-tenv proc-names the-proc-types tenv)))
          (for-each
           (lambda (ids arg-types body result-type)
             (check-equal-type!
              (type-of-expression
               body
               (extend-tenv ids arg-types tenv-for-body))
              result-type
              body))
           idss arg-typess bodies result-types)
          (type-of-expression letrec-body tenv-for-body))))))

;***********************************************************************************************************************
;***********************************************************************************************************************
