#lang eopl

;; ============================================================================
;; INTÉRPRETE SIMPLE DE EXPRESIONES ARITMÉTICAS
;; Basado en: Essentials of Programming Languages (EOPL), Friedman & Wand
;; Capítulo 2 (Representación de datos) y Capítulo 3 (Expresiones)
;; ============================================================================
;;
;; Este intérprete implementa un lenguaje mínimo con:
;;
;;   Valores expresados = Número
;;   Valores denotados  = Número
;;
;; (EOPL §3.1: Todo lenguaje define al menos estos dos conjuntos.
;;  Los valores expresados son los posibles resultados de evaluar una expresión.
;;  Los valores denotados son los valores que pueden estar ligados a variables.)
;;
;; Arquitectura del intérprete (EOPL §3.1 - §3.2):
;;
;;   Código fuente (string)
;;       │
;;       ▼
;;   ┌──────────┐  Especificación léxica
;;   │ Scanner  │  (SLLGEN: tokenización)
;;   └──────────┘
;;       │ tokens
;;       ▼
;;   ┌──────────┐  Especificación gramatical
;;   │  Parser  │  (SLLGEN: análisis sintáctico)
;;   └──────────┘
;;       │ AST (Árbol de Sintaxis Abstracta)
;;       ▼
;;   ┌──────────────────┐
;;   │ evaluar-programa │  Punto de entrada
;;   └──────────────────┘
;;       │
;;       ▼
;;   ┌────────────────────┐
;;   │ evaluar-expresion  │  Recorrido recursivo del AST
;;   │  + apply-env       │  (busca variables en el ambiente)
;;   │  + evaluar-primitiva│ (aplica operaciones aritméticas)
;;   └────────────────────┘
;;       │
;;       ▼
;;     Valor expresado (número)
;;
;; ============================================================================

;; El intérprete está repartido en src/, en orden de dependencia:
;;
;;   src/sintaxis.rkt     especificación léxica, gramática, datatypes y parser
;;   src/ambiente.rkt     TAD ambiente
;;   src/primitivas.rkt   operaciones aritméticas del lenguaje
;;   src/interprete.rkt   evaluar-programa y evaluar-expresion
;;   src/interfaz.rkt     ciclo lectura-evaluación-impresión

(require "src/sintaxis.rkt")
(require "src/ambiente.rkt")
(require "src/primitivas.rkt")
(require "src/interprete.rkt")
(require "src/interfaz.rkt")

(provide (all-from-out "src/sintaxis.rkt"))
(provide (all-from-out "src/ambiente.rkt"))
(provide (all-from-out "src/primitivas.rkt"))
(provide (all-from-out "src/interprete.rkt"))
(provide (all-from-out "src/interfaz.rkt"))

;; Iniciar el intérprete
(interpretador)
