#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Interpretador INFERRED: condicionales, ligaduras locales, procedimientos,
;;;;; procedimientos recursivos e inferencia de tipos por unificación.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 7.3 (Inferring Types) y 7.4
;;;;; (Type-Variable Substitution), Figuras 7.5 a 7.10.
;;;;;
;;;;; Diferencia con CHECKED (sesión anterior):
;;;;;   - Las anotaciones de tipo en proc-exp y letrec-exp se vuelven
;;;;;     OPCIONALES: cualquier posición admite el símbolo `?`, que el
;;;;;     inferidor reemplaza por una variable de tipo fresca.
;;;;;   - El TAD `type` se extiende con la variante `tvar-type`, que
;;;;;     representa un tipo todavía desconocido como un par
;;;;;     (número-serial, contenedor) donde el contenedor es un vector
;;;;;     de tamaño 1, vacío hasta la primera unificación.
;;;;;   - `check-equal-type!` deja de ser igualdad estructural y se
;;;;;     transforma en un unificador a la Robinson, con detección de
;;;;;     ocurrencia.
;;;;;
;;;;; Estructura (los módulos viven en src/, en este orden de dependencia):
;;;;;   sintaxis.rkt    especificación léxica, gramática SLLGEN, sintaxis
;;;;;                   abstracta, scanner y parser
;;;;;   valores.rkt     valores expresados: el TAD procval (closure)
;;;;;   ambiente.rkt    TAD ambiente y búsqueda de ligaduras
;;;;;   primitivas.rkt  primitivas del lenguaje
;;;;;   tipos.rkt       TAD `type`, variables de tipo y ambiente de tipos
;;;;;   chequeador.rkt  reglas de tipado y unificación
;;;;;   interprete.rkt  eval-program y eval-expression
;;;;;   interfaz.rkt    los tres REPL y el ayudante `infer`
;;;;;
;;;;; Regla obligatoria del curso para if-exp:
;;;;;   La cláusula if-exp en eval-expression DEBE evaluar la prueba,
;;;;;   verificar boolean? y abortar con eopl:error si falla. Nunca
;;;;;   delegar al `if` de Racket sobre el resultado de eval-expression
;;;;;   sin verificar el tipo. La regla aplica también aquí, aunque la
;;;;;   inferencia ya garantice que en programas bien tipados la prueba
;;;;;   será booleana: protege la ejecución contra programas que
;;;;;   evitaron el chequeador.

;; Definición BNF del lenguaje INFERRED
;;
;;  <program>            ::= <expression>
;;                           <a-program (exp)>
;;  <expression>         ::= <number>
;;                           <lit-exp (datum)>
;;                       ::= <identifier>
;;                           <var-exp (id)>
;;                       ::= true | false
;;                           <true-exp ()> | <false-exp ()>
;;                       ::= <primitive> ({<expression>}*(,))
;;                           <primapp-exp (prim rands)>
;;                       ::= if <expression> then <expression> else <expression>
;;                           <if-exp (test-exp true-exp false-exp)>
;;                       ::= let {<identifier> = <expression>}* in <expression>
;;                           <let-exp (ids rands body)>
;;                       ::= proc ({<optional-type-exp> <identifier>}*(,)) <expression>
;;                           <proc-exp (arg-texps ids body)>
;;                       ::= (<expression> {<expression>}*)
;;                           <app-exp (rator rands)>
;;                       ::= letrec {<optional-type-exp> <identifier>
;;                                   ({<optional-type-exp> <identifier>}*(,))
;;                                   = <expression>}*
;;                                   in <expression>
;;                           <letrec-exp (result-texps proc-names
;;                                        arg-texpss idss bodies letrec-body)>
;;  <type-exp>           ::= int
;;                           <int-type-exp ()>
;;                       ::= bool
;;                           <bool-type-exp ()>
;;                       ::= ( {<type-exp>}*(*) -> <type-exp> )
;;                           <proc-type-exp (arg-texps result-texp)>
;;  <optional-type-exp>  ::= ?
;;                           <no-type-exp ()>
;;                       ::= <type-exp>
;;                           <a-type-exp (texp)>
;;  <primitive>          ::= + | - | * | add1 | sub1 | < | > | zero?

;***********************************************************************************************************************
;***********************************************************************************************************************

(require "src/sintaxis.rkt")
(require "src/valores.rkt")
(require "src/ambiente.rkt")
(require "src/primitivas.rkt")
(require "src/tipos.rkt")
(require "src/chequeador.rkt")
(require "src/interprete.rkt")
(require "src/interfaz.rkt")

(provide (all-from-out "src/sintaxis.rkt"))
(provide (all-from-out "src/valores.rkt"))
(provide (all-from-out "src/ambiente.rkt"))
(provide (all-from-out "src/primitivas.rkt"))
(provide (all-from-out "src/tipos.rkt"))
(provide (all-from-out "src/chequeador.rkt"))
(provide (all-from-out "src/interprete.rkt"))
(provide (all-from-out "src/interfaz.rkt"))

;; Lanza el REPL con inferencia activa. Comentar si solo se carga el
;; archivo para tests programáticos.
(interpretador-tipos)
