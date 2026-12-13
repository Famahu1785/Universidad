#lang eopl

;; =============================================================================
;;  Intérprete con ASIGNACIÓN, referencias implícitas (EOPL, 3.ª ed., §4.3)
;;
;;  Fundamentos de Interpretación y Compilación de Lenguajes de Programación
;;  Universidad del Valle, sede Tuluá
;;
;;  El programa ya no maneja referencias: cada variable que se liga recibe
;;  una celda del almacén, y el ambiente guarda la referencia de esa celda.
;;  Leer x es hacer deref de su referencia; set x = e es hacer setref!.
;;
;;    Valores expresados = Número + Booleano + ProcVal
;;    Valores denotados  = Ref(Valor expresado)
;;
;;    let m = 0 in begin set m = add1(m); set m = *(m, 2); m end
;;    => 2
;;
;;  Los procedimientos reciben sus argumentos por valor: cada parámetro
;;  estrena celda. Desde el REPL, (almacen->lista) muestra el almacén que
;;  dejó el último programa; las seis primeras celdas son x, y, z, a, b y c.
;;
;;    src/sintaxis.rkt    especificación léxica, gramática y datatypes del AST
;;    src/almacen.rkt     el almacén y el TAD referencia
;;    src/valores.rkt     procedimientos como valores (closure)
;;    src/ambiente.rkt    el TAD ambiente, que liga nombres a referencias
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
