#lang eopl

;; ============================================================================
;; INTÉRPRETE CON PROCEDIMIENTOS (proc y aplicación)
;; Basado en: Essentials of Programming Languages (EOPL), Friedman & Wand
;; Capítulo 3: Expresiones (§3.2 - §3.4)
;; ============================================================================
;;
;; Este intérprete extiende el de condicionales y ligaduras con:
;;   - Procedimientos de primera clase (proc)
;;   - Aplicación de procedimientos (app-exp)
;;   - Clausuras (closures) que capturan el ambiente léxico
;;
;; Conjuntos de valores del lenguaje (EOPL §3.4):
;;
;;   Valores expresados = Número + Booleano + ProcVal
;;   Valores denotados  = Número + Booleano + ProcVal
;;
;; Novedad clave: ProcVal (procedimientos como valores)
;;   Los procedimientos son valores de primera clase: pueden ser
;;   asignados a variables, pasados como argumentos y retornados
;;   como resultados. Esto es fundamental en la programación funcional.
;;
;; Arquitectura del intérprete:
;;
;;   Código fuente (string)
;;       │
;;       ▼
;;   ┌──────────┐  Especificación léxica
;;   │ Scanner  │  (SLLGEN)
;;   └──────────┘
;;       │ tokens
;;       ▼
;;   ┌──────────┐  Especificación gramatical
;;   │  Parser  │  (SLLGEN)
;;   └──────────┘
;;       │ AST
;;       ▼
;;   ┌──────────────────┐
;;   │ evaluar-programa │
;;   └──────────────────┘
;;       │
;;       ▼
;;   ┌────────────────────┐
;;   │ evaluar-expresion  │──── proc-exp ──▶ crea closure (captura ambiente)
;;   │                    │──── app-exp  ──▶ aplica closure (extiende amb capturado)
;;   │  + apply-env       │
;;   │  + evaluar-primitiva│
;;   └────────────────────┘
;;       │
;;       ▼
;;     Valor expresado (número | booleano | procval)
;;
;; ============================================================================

(require "src/sintaxis.rkt")
(require "src/ambiente.rkt")
(require "src/valores.rkt")
(require "src/primitivas.rkt")
(require "src/interprete.rkt")
(require "src/interfaz.rkt")

(provide (all-from-out "src/sintaxis.rkt")
         (all-from-out "src/ambiente.rkt")
         (all-from-out "src/valores.rkt")
         (all-from-out "src/primitivas.rkt")
         (all-from-out "src/interprete.rkt")
         (all-from-out "src/interfaz.rkt"))


(interpretador)
