#lang eopl

;Autores: Carlos Andrés Delgado S

;***********************************************************************************************************************
;;;;; Interpretador CHECKED: condicionales, ligaduras locales, procedimientos,
;;;;; procedimientos recursivos y chequeador estático de tipos.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 7.1, Figuras 7.1, 7.4 y 7.5.
;;;;;
;;;;; Estructura del archivo (alineada con la terminología EOPL):
;;;;;   1. Especificación léxica  (scanner)
;;;;;   2. Especificación sintáctica (gramática SLLGEN)
;;;;;   3. Sintaxis abstracta (define-datatype generado por SLLGEN)
;;;;;   4. Frontend e interfaz REPL (parser + interpretador)
;;;;;   5. Intérprete (value-of / eval-expression)
;;;;;   6. TAD type y chequeador (type-of-expression)
;;;;;   7. TAD procedimiento (closure) y aplicación
;;;;;   8. TAD ambiente y TAD ambiente de tipos
;;;;;   9. Funciones auxiliares
;;;;;  10. Pruebas
;;;;;
;;;;; Regla obligatoria del curso para if-exp:
;;;;;   La cláusula if-exp en eval-expression DEBE evaluar la prueba,
;;;;;   verificar boolean? y abortar con eopl:error si falla. Nunca
;;;;;   delegar al `if` de Racket sobre el resultado de eval-expression
;;;;;   sin verificar el tipo.

;; Definición BNF de las expresiones del lenguaje CHECKED
;;
;;  <program>       ::= <expression>
;;                      <a-program (exp)>
;;  <expression>    ::= <number>
;;                      <lit-exp (datum)>
;;                  ::= <identifier>
;;                      <var-exp (id)>
;;                  ::= true | false
;;                      <true-exp ()> | <false-exp ()>
;;                  ::= <primitive> ({<expression>}*(,))
;;                      <primapp-exp (prim rands)>
;;                  ::= if <expression> then <expression> else <expression>
;;                      <if-exp (test-exp true-exp false-exp)>
;;                  ::= let {<identifier> = <expression>}* in <expression>
;;                      <let-exp (ids rands body)>
;;                  ::= proc ({<type-exp> <identifier>}*(,)) <expression>
;;                      <proc-exp (arg-texps ids body)>
;;                  ::= (<expression> {<expression>}*)
;;                      <app-exp (proc rands)>
;;                  ::= letrec {<type-exp> <identifier>
;;                              ({<type-exp> <identifier>}*(,))
;;                              = <expression>}*
;;                              in <expression>
;;                      <letrec-exp (result-texps proc-names
;;                                   arg-texpss idss bodies letrec-body)>
;;  <type-exp>      ::= int
;;                      <int-type-exp ()>
;;                  ::= bool
;;                      <bool-type-exp ()>
;;                  ::= ( {<type-exp>}*(*) -> <type-exp> )
;;                      <proc-type-exp (arg-texps result-texp)>
;;  <primitive>     ::= + | - | * | add1 | sub1 | < | > | and | zero?

;;;;; El contenido vive en src/, repartido en módulos que dependen unos de
;;;;; otros en una sola dirección:
;;;;;
;;;;;   sintaxis.rkt    -> especificación léxica y gramatical, datatypes de
;;;;;                      SLLGEN, scanner y parser
;;;;;   valores.rkt     -> valores expresados (procval / clausura)
;;;;;   ambiente.rkt    -> TAD ambiente y búsqueda lineal de símbolos
;;;;;   primitivas.rkt  -> primitivas del lenguaje
;;;;;   tipos.rkt       -> TAD type y TAD ambiente de tipos
;;;;;   interprete.rkt  -> eval-program, eval-expression y apply-procedure
;;;;;   chequeador.rkt  -> reglas de tipamiento y type-of-program
;;;;;   interfaz.rkt    -> los dos REPL

(require "src/sintaxis.rkt"
         "src/valores.rkt"
         "src/ambiente.rkt"
         "src/primitivas.rkt"
         "src/tipos.rkt"
         "src/interprete.rkt"
         "src/chequeador.rkt"
         "src/interfaz.rkt")

(provide (all-from-out "src/sintaxis.rkt"
                       "src/valores.rkt"
                       "src/ambiente.rkt"
                       "src/primitivas.rkt"
                       "src/tipos.rkt"
                       "src/interprete.rkt"
                       "src/chequeador.rkt"
                       "src/interfaz.rkt"))

;***********************************************************************************************************************
;***********************************************************************************************************************


;***********************************************************************************************************************
;***************************************************    Pruebas    *****************************************************
;***********************************************************************************************************************

(show-the-datatypes)
just-scan
scan&parse
(just-scan "add1(x)")
(just-scan "add1(   x   )%cccc")
(just-scan "add1(  +(5, x)   )%cccc")
(just-scan "add1(  +(5, %ccccc x) ")
(scan&parse "add1(x)")
(scan&parse "add1(   x   )%cccc")
(scan&parse "add1(  +(5, x)   )%cccc")
(scan&parse "add1(  +(5, %cccc
x)) ")
(scan&parse "if -(x,4) then +(y,11) else *(y,10)")
(scan&parse "let fun1 = proc((bool -> int) a,
                             (bool -> int) b, bool t,
                             (int -> bool) f, int x)
                            if t then (a (f x))
                            else (b (f x))
             in
                let fun2 = proc(int x, int y)
                              proc(bool z)
                                 if z then +(x, y) else *(x,y)
                    fun3 = proc(int w)
                              zero?(w)
                in
                   (fun1 (fun2 j k) (fun2 m 8) true fun3 4)")

(define caso1 (primapp-exp (incr-prim) (list (lit-exp 5))))
(define exp-numero (lit-exp 8))
(define exp-ident (var-exp 'c))
(define exp-app (primapp-exp (add-prim) (list exp-numero exp-ident)))
(define programa (a-program exp-app))
(define una-expresion-dificil (primapp-exp (mult-prim)
                                           (list (primapp-exp (incr-prim)
                                                              (list (var-exp 'v)
                                                                    (var-exp 'y)))
                                                 (var-exp 'x)
                                                 (lit-exp 200))))
(define un-programa-dificil
    (a-program una-expresion-dificil))

