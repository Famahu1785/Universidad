#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Punto de entrada de INFERRED: los tres REPL del lenguaje y el
;;;;; ayudante `infer` para inferir el tipo de un programa dado como
;;;;; string.
;;;;;
;;;;;   interpretador        evalúa sin inferir tipos.
;;;;;   interpretador-tipos  infiere y, si el programa tipa, evalúa.
;;;;;   interfaz-checker     solo muestra el tipo externo del programa.
;***********************************************************************************************************************

(require "sintaxis.rkt")
(require "tipos.rkt")
(require "chequeador.rkt")
(require "interprete.rkt")

(provide (all-defined-out))

;; REPL del intérprete sin chequeo de tipos: frontend + evaluación.

(define interpretador
  (sllgen:make-rep-loop  "--> "
    (lambda (pgm) (eval-program  pgm))
    (sllgen:make-stream-parser
      scanner-spec-simple-interpreter
      grammar-simple-interpreter)))

;; REPL del intérprete con inferencia: frontend + inferidor + evaluación.
;; Solo evalúa si type-of-program retorna un valor de tipo `type` sin
;; abortar; en otro caso reporta 'error.

(define interpretador-tipos
  (sllgen:make-rep-loop  "--> "
    (lambda (pgm) (aux-interpretador  pgm))
    (sllgen:make-stream-parser
      scanner-spec-simple-interpreter
      grammar-simple-interpreter)))

(define aux-interpretador
  (lambda (x)
    (if (type? (type-of-program x)) (eval-program  x) 'error)))

;; REPL solo de inferencia: muestra el tipo externo del programa, útil
;; para depurar la inferencia sin ejecutar el cuerpo.

(define interfaz-checker
  (sllgen:make-rep-loop  "-->"
                         (lambda (pgm) (type-to-external-form (type-of-program pgm)))
                         (sllgen:make-stream-parser
                                  scanner-spec-simple-interpreter
                                  grammar-simple-interpreter)))

;***********************************************************************************************************************
;***************************************************    10. Pruebas    *************************************************
;***********************************************************************************************************************

;; Ayuda para inferir el tipo de un programa pasado como string.
(define infer
  (lambda (str)
    (type-to-external-form (type-of-program (scan&parse str)))))

;; Ejemplos canónicos del deck de Clase 10. Descomentar para probar.

;; Ejemplo 1: proc(f,x) (f +(1,x) zero?(x))
;; Esperado: ((int * bool -> tvarN) * int -> tvarN)
;(infer "proc (? f, ? x) (f +(1,x) zero?(x))")

;; Ejemplo 3: identidad polimórfica
;; Esperado: (tvarN -> tvarN)
;(infer "let f = proc (? x) x in f")

;; Ejemplo 4: especialización por uso
;; Esperado: (int -> int)
;(infer "let f = proc (? x) x in let y = (f 5) in f")

;; Ejemplo 6: func con dos parámetros
;; Esperado: ((int * bool -> int) * int -> int)
;(infer "let func = proc (? f, ? x) (f +(x,1) >(x,0))
;        in let res = (func proc (? a, ? b) a 10) in func")

;; Ejemplo 9: occurs check
;; Esperado: error de unificación
;(infer "proc (? f) (f f)")

;; Ejemplo 10: ((f k t) g) con t entero -> int
;(infer "let
;          f = proc (? x, ? y) proc (? a) (a x y)
;          g = proc (? m, ? n) if m then +(n,1) else -(n,1)
;          k = true
;          t = 20
;        in
;          ( (f k t) g )")

;; Ejemplo 11: ((f k t) g) con t de orden superior -> int
;(infer "let
;          f = proc (? x, ? y) proc (? a) (a x y)
;          g = proc (? m, ? n)
;                if m then (n proc (? b) +(b,7))
;                     else (n proc (? q) *(q,3))
;          k = true
;          t = proc (? z) (z 10)
;        in
;          ( (f k t) g )")

;***********************************************************************************************************************
;***********************************************************************************************************************
