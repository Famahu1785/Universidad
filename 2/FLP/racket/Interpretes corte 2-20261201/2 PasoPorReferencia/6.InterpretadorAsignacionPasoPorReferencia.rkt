#lang eopl

;; =============================================================================
;;  Intérprete con PASO POR REFERENCIA (EOPL, 3.ª ed., §4.5.1)
;;
;;  Fundamentos de Interpretación y Compilación de Lenguajes de Programación
;;  Universidad del Valle, sede Tuluá
;;
;;  El lenguaje con asignación, con un cambio en la aplicación: cuando un
;;  operando es una variable, el parámetro recibe la misma referencia de esa
;;  variable, y una asignación al parámetro se ve afuera.
;;
;;    let p = proc(w) set w = 4
;;    in let m = 3 in begin (p m); m end
;;    => 4   (con paso por valor daría 3)
;;
;;  Toda la diferencia está en evaluar-operando, en src/interprete.rkt.
;;
;;    src/sintaxis.rkt    especificación léxica, gramática y datatypes del AST
;;    src/almacen.rkt     el almacén y el TAD referencia
;;    src/valores.rkt     procedimientos como valores (closure)
;;    src/ambiente.rkt    el TAD ambiente, que liga nombres a referencias
;;    src/primitivas.rkt  primitivas aritméticas y de comparación
;;    src/interprete.rkt  evaluar-programa, evaluar-expresion y evaluar-operando
;;    src/interfaz.rkt    el ciclo de lectura, evaluación e impresión
;; =============================================================================

(require "src/sintaxis.rkt")
(require "src/almacen.rkt")
(require "src/valores.rkt")
(require "src/ambiente.rkt")
(require "src/primitivas.rkt")
(require "src/interprete.rkt")
(require "src/interfaz.rkt")

(provide (all-from-out "src/sintaxis.rkt")
         (all-from-out "src/almacen.rkt")
         (all-from-out "src/valores.rkt")
         (all-from-out "src/ambiente.rkt")
         (all-from-out "src/primitivas.rkt")
         (all-from-out "src/interprete.rkt")
         (all-from-out "src/interfaz.rkt"))

(interpretador)
