#lang eopl

;; ============================================================================
;; INTÉRPRETE CON PROCEDIMIENTOS RECURSIVOS (letrec)
;; Basado en: Essentials of Programming Languages (EOPL), Friedman & Wand
;; Capítulo 3: Expresiones (§3.2 - §3.4)
;; ============================================================================
;;
;; Este intérprete extiende el de procedimientos con:
;;   - letrec: definición de procedimientos recursivos y mutuamente recursivos
;;   - ambiente-extendido-recursivo: variante de ambiente que permite
;;     que los procedimientos se refieran a sí mismos (y entre sí)
;;
;; Conjuntos de valores del lenguaje (EOPL §3.4):
;;
;;   Valores expresados = Número + Booleano + ProcVal
;;   Valores denotados  = Número + Booleano + ProcVald
;;
;; Novedad clave respecto al intérprete de procedimientos:
;;   Con proc y let se pueden definir procedimientos, pero NO recursivos,
;;   porque al crear la clausura el nombre del procedimiento aún no está
;;   ligado en el ambiente. letrec resuelve esto con un ambiente especial
;;   que genera clausuras "bajo demanda" apuntando a sí mismo.
;;
;; Ejemplo del problema sin letrec:
;;   let fact = proc(n) if ==(n,0) then 1 else *(n, (fact sub1(n)))
;;   in (fact 5)
;;   => ERROR: fact no está definido en el ambiente de la clausura
;;
;; Solución con letrec:
;;   letrec fact(n) = if ==(n,0) then 1 else *(n, (fact sub1(n)))
;;   in (fact 5)
;;   => 120
;;
;; Las partes viven en src/ y se reúnen aquí:
;;
;;   src/sintaxis.rkt    especificación léxica, gramática y datatypes del AST
;;   src/valores.rkt     procedimientos como valores (procval / closure)
;;   src/ambiente.rkt    el TAD ambiente, con la variante recursiva de letrec
;;   src/primitivas.rkt  primitivas aritméticas y de comparación
;;   src/interprete.rkt  evaluar-programa y la evaluación de expresiones
;;   src/interfaz.rkt    el ciclo de lectura, evaluación e impresión
;;
;; ============================================================================

(require "src/sintaxis.rkt")
(require "src/valores.rkt")
(require "src/ambiente.rkt")
(require "src/primitivas.rkt")
(require "src/interprete.rkt")
(require "src/interfaz.rkt")

(provide (all-from-out "src/sintaxis.rkt"
                       "src/valores.rkt"
                       "src/ambiente.rkt"
                       "src/primitivas.rkt"
                       "src/interprete.rkt"
                       "src/interfaz.rkt"))


(interpretador)
