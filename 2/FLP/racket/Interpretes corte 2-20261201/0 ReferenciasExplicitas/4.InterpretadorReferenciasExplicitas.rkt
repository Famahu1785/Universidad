#lang eopl

;; =============================================================================
;;  Intérprete con REFERENCIAS EXPLÍCITAS (EOPL, 3.ª ed., §4.2)
;;
;;  Fundamentos de Interpretación y Compilación de Lenguajes de Programación
;;  Universidad del Valle, sede Tuluá
;;
;;  El lenguaje con letrec más un almacén: una memoria de celdas que el
;;  programa maneja a mano con newref, deref y setref.
;;
;;    Valores expresados = Número + Booleano + ProcVal + Ref
;;    Valores denotados  = Valores expresados
;;
;;    let c = newref(0)
;;    in begin setref(c, add1(deref(c))); setref(c, add1(deref(c))); deref(c) end
;;    => 2
;;
;;  Desde el REPL, (almacen->lista) muestra el almacén que dejó el último
;;  programa.
;;
;;    src/sintaxis.rkt    especificación léxica, gramática y datatypes del AST
;;    src/almacen.rkt     el almacén y el TAD referencia
;;    src/valores.rkt     procedimientos como valores (closure)
;;    src/ambiente.rkt    el TAD ambiente, con la variante recursiva de letrec
;;    src/primitivas.rkt  primitivas aritméticas y de comparación
;;    src/interprete.rkt  evaluar-programa y la evaluación de expresiones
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
