#lang eopl

;; Evaluación del lenguaje con referencias explícitas: evaluar-programa y una
;; cláusula por cada forma de expresión (EOPL §3.2-§3.4 y §4.2).

(require "sintaxis.rkt")
(require "almacen.rkt")
(require "valores.rkt")
(require "ambiente.rkt")
(require "primitivas.rkt")

(provide (all-defined-out))


;; evaluar-programa : Programa -> ExpVal
;; Cada programa arranca con el almacén vacío.
(define evaluar-programa
  (lambda (pgm)
    (initialize-store!)
    (cases programa pgm
      (a-program (exp) (evaluar-expresion exp (ambiente-inicial))))))

;; evaluar-expresion : Expresion x Ambiente -> ExpVal
(define evaluar-expresion
  (lambda (exp amb)
    (cases expresion exp

      (lit-exp (dato) dato)
      (var-exp (id) (apply-env amb id))
      (true-exp () #true)
      (false-exp () #false)

      (prim-exp (prim args)
        (evaluar-primitiva prim (map (lambda (x) (evaluar-expresion x amb)) args)))

      ;; La prueba se evalúa, se verifica que sea booleana y solo entonces se
      ;; escoge la rama.
      (if-exp (condicion hace-verdadero hace-falso)
        (let ((test-value (evaluar-expresion condicion amb)))
          (if (boolean? test-value)
              (if test-value
                  (evaluar-expresion hace-verdadero amb)
                  (evaluar-expresion hace-falso amb))
              (eopl:error 'if-exp
                "La condición de un if debe evaluarse a un booleano, se obtuvo: ~s"
                test-value))))

      (let-exp (ids rands body)
        (let ((lvalues (map (lambda (x) (evaluar-expresion x amb)) rands)))
          (evaluar-expresion body (ambiente-extendido ids lvalues amb))))

      (proc-exp (ids body)
        (closure ids body amb))

      ;; Primero los operandos y después el operador.
      (app-exp (rator rands)
        (let ((lrands (map (lambda (x) (evaluar-expresion x amb)) rands))
              (procV (evaluar-expresion rator amb)))
          (aplicar-procedimiento procV lrands)))

      (letrec-exp (procnames idss cuerpos cuerpo-letrec)
        (evaluar-expresion cuerpo-letrec
                           (ambiente-extendido-recursivo procnames idss cuerpos amb)))

      ;; --- Referencias explícitas (EOPL §4.2) -------------------------------

      ;; newref(e): evalúa e, reserva una celda con ese valor al final del
      ;; almacén y devuelve la referencia a esa celda.
      (newref-exp (e)
        (newref (evaluar-expresion e amb)))

      ;; deref(e): e tiene que evaluar a una referencia; se devuelve lo que
      ;; hay en su celda.
      (deref-exp (e)
        (deref (como-referencia (evaluar-expresion e amb) 'deref)))

      ;; setref(e1, e2): primero e1 y después e2. Escribe en la celda y
      ;; devuelve 1; la expresión se usa por su efecto, no por su valor.
      (setref-exp (e1 e2)
        (let* ((ref (como-referencia (evaluar-expresion e1 amb) 'setref))
               (val (evaluar-expresion e2 amb)))
          (begin
            (setref! ref val)
            1)))

      ;; begin e1; ...; en end: evalúa en orden y devuelve el valor de en.
      (begin-exp (exp lexp)
        (evaluar-secuencia exp lexp amb))
      )))

;; aplicar-procedimiento : ExpVal x Listof(ExpVal) -> ExpVal
(define aplicar-procedimiento
  (lambda (procV lrands)
    (if (procval? procV)
        (cases procval procV
          (closure (lid body old-env)
            (if (= (length lid) (length lrands))
                (evaluar-expresion body (ambiente-extendido lid lrands old-env))
                (eopl:error 'app-exp
                  "Número de argumentos incorrecto: se esperaban ~s y se recibieron ~s"
                  (length lid) (length lrands)))))
        (eopl:error 'app-exp "El operador no evaluó a un procedimiento: ~s" procV))))

;; evaluar-secuencia : Expresion x Listof(Expresion) x Ambiente -> ExpVal
(define evaluar-secuencia
  (lambda (primera resto amb)
    (if (null? resto)
        (evaluar-expresion primera amb)
        (begin
          (evaluar-expresion primera amb)
          (evaluar-secuencia (car resto) (cdr resto) amb)))))

;; como-referencia : ExpVal x Símbolo -> Ref
;; deref y setref solo trabajan sobre referencias; un número no es una.
(define como-referencia
  (lambda (v quien)
    (if (referencia? v)
        v
        (eopl:error quien "Se esperaba una referencia y se obtuvo: ~s" v))))
