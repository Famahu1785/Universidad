#lang eopl

;; Evaluación del lenguaje con paso por referencia: evaluar-programa, una
;; cláusula por cada forma de expresión y evaluar-operando (EOPL §4.5.1).
;;
;; Es el intérprete con asignación con un solo cambio, en app-exp: los
;; operandos ya no se evalúan con evaluar-expresion sino con
;; evaluar-operando, que entrega referencias.

(require "sintaxis.rkt")
(require "almacen.rkt")
(require "valores.rkt")
(require "ambiente.rkt")
(require "primitivas.rkt")

(provide (all-defined-out))


;; evaluar-programa : Programa -> ExpVal
;; Cada programa arranca con el almacén vacío y con celdas nuevas para las
;; variables del ambiente inicial.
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

      ;; Una variable denota una referencia: se busca y se lee su celda.
      (var-exp (id) (deref (apply-env amb id)))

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

      ;; Cada variable del let recibe una celda nueva con su valor.
      (let-exp (ids rands body)
        (let ((lvalues (map (lambda (x) (evaluar-expresion x amb)) rands)))
          (evaluar-expresion body
                             (ambiente-extendido ids (map newref lvalues) amb))))

      (proc-exp (ids body)
        (closure ids body amb))

      ;; Primero los operandos y después el operador. Cada operando se
      ;; convierte en una referencia con evaluar-operando: si es una
      ;; variable, la suya; si no, una celda nueva.
      (app-exp (rator rands)
        (let ((lrefs (map (lambda (x) (evaluar-operando x amb)) rands))
              (procV (evaluar-expresion rator amb)))
          (aplicar-procedimiento procV lrefs)))

      (letrec-exp (procnames idss cuerpos cuerpo-letrec)
        (evaluar-expresion cuerpo-letrec
                           (ambiente-extendido-recursivo procnames idss cuerpos amb)))

      ;; --- Asignación (EOPL §4.3) -------------------------------------------

      ;; set x = e: se busca la referencia de x, se evalúa e y se escribe en
      ;; la celda. Devuelve 1 (el libro devuelve 27): la expresión se usa por
      ;; su efecto, no por su valor.
      (set-exp (id e)
        (let* ((ref (apply-env amb id))
               (val (evaluar-expresion e amb)))
          (begin
            (setref! ref val)
            1)))

      ;; begin e1; ...; en end: evalúa en orden y devuelve el valor de en.
      (begin-exp (exp lexp)
        (evaluar-secuencia exp lexp amb))
      )))

;; aplicar-procedimiento : ExpVal x Listof(Ref) -> ExpVal
;; Los parámetros se ligan a las referencias que llegan.
(define aplicar-procedimiento
  (lambda (procV lrefs)
    (if (procval? procV)
        (cases procval procV
          (closure (lid body old-env)
            (if (= (length lid) (length lrefs))
                (evaluar-expresion body (ambiente-extendido lid lrefs old-env))
                (eopl:error 'app-exp
                  "Número de argumentos incorrecto: se esperaban ~s y se recibieron ~s"
                  (length lid) (length lrefs)))))
        (eopl:error 'app-exp "El operador no evaluó a un procedimiento: ~s" procV))))

;; evaluar-secuencia : Expresion x Listof(Expresion) x Ambiente -> ExpVal
(define evaluar-secuencia
  (lambda (primera resto amb)
    (if (null? resto)
        (evaluar-expresion primera amb)
        (begin
          (evaluar-expresion primera amb)
          (evaluar-secuencia (car resto) (cdr resto) amb)))))
;; evaluar-operando : Expresion x Ambiente -> Ref
;; La regla del paso por referencia (EOPL §4.5.1, p. 132):
;;   • si el operando es una variable, se entrega la referencia que esa
;;     variable ya tiene: el parámetro y la variable comparten la celda;
;;   • si es cualquier otra expresión, se evalúa y se reserva una celda nueva
;;     con el valor, como en el paso por valor.
;; Los let siguen reservando celdas nuevas: solo la aplicación comparte.
(define evaluar-operando
  (lambda (exp amb)
    (cases expresion exp
      (var-exp (id) (apply-env amb id))
      (else (newref (evaluar-expresion exp amb))))))
