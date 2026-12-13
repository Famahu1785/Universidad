#lang eopl

;; ============================================================================
;; INTÉRPRETE CON CONDICIONALES Y LIGADURAS LOCALES (let)
;; Basado en: Essentials of Programming Languages (EOPL), Friedman & Wand
;; Capítulo 3: Expresiones (§3.2 - §3.3)
;; ============================================================================
;;
;; Este intérprete extiende el intérprete simple con:
;;   - Valores booleanos (true, false)
;;   - Expresiones condicionales (if-then-else)
;;   - Ligaduras locales (let)
;;   - Primitivas de comparación (>, >=, <, <=, ==)
;;
;; Conjuntos de valores del lenguaje (EOPL §3.1):
;;
;;   Valores expresados = Número + Booleano
;;   Valores denotados  = Número + Booleano
;;
;; Novedades respecto al intérprete simple:
;;   1. Booleanos como nuevos valores expresados y denotados
;;   2. Condicionales: flujo de control basado en valores booleanos
;;   3. let: mecanismo para crear ligaduras locales que extienden el ambiente
;;   4. Primitivas de comparación: producen valores booleanos
;;
;; ============================================================================

;; ----------------------------------------------------------------------------
;; El intérprete está repartido en src/:
;;
;;   src/sintaxis.rkt     especificación léxica, gramática y datatypes del AST
;;   src/ambiente.rkt     TAD ambiente
;;   src/primitivas.rkt   primitivas aritméticas y de comparación
;;   src/interprete.rkt   evaluar-programa y evaluación de expresiones
;;   src/interfaz.rkt     punto de entrada y REPL
;; ----------------------------------------------------------------------------

(require "src/sintaxis.rkt")
(require "src/ambiente.rkt")
(require "src/primitivas.rkt")
(require "src/interprete.rkt")
(require "src/interfaz.rkt")

(provide (all-from-out "src/sintaxis.rkt"
                       "src/ambiente.rkt"
                       "src/primitivas.rkt"
                       "src/interprete.rkt"
                       "src/interfaz.rkt"))


(interpretador)
