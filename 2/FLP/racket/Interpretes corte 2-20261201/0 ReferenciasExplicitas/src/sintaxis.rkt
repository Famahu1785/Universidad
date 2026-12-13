#lang eopl

;; Especificación léxica y gramatical del lenguaje con referencias explícitas,
;; y la generación de los datatypes de sintaxis abstracta (EOPL §4.2).

(provide (all-defined-out))


;; =============================================================================
;;  ESPECIFICACIÓN LÉXICA
;; =============================================================================

(define especificacion-lexica
  '(
    (espacio-blanco (whitespace) skip)
    (comentario ("%" (arbno (not #\newline))) skip)
    (identificador (letter (arbno (or letter digit "?" "$"))) symbol)
    (numero (digit (arbno digit)) number)
    (numero ("-" digit (arbno digit)) number)
    (numero (digit (arbno digit) "." digit (arbno digit)) number)
    (numero ("-" digit (arbno digit) "." digit (arbno digit)) number)
    )
  )


;; =============================================================================
;;  ESPECIFICACIÓN GRAMATICAL
;;
;;  La del lenguaje con letrec, más cuatro producciones:
;;
;;    newref(e)          reserva una celda con el valor de e y devuelve su
;;                       referencia
;;    deref(e)           lee la celda a la que apunta la referencia e
;;    setref(e1, e2)     escribe el valor de e2 en la celda de e1
;;    begin e; ...; e end
;;                       evalúa en orden y devuelve el valor de la última
;; =============================================================================

(define especificacion-gramatical
  '(
    (programa (expresion) a-program)

    (expresion (numero) lit-exp)
    (expresion (identificador) var-exp)
    (expresion ("true") true-exp)
    (expresion ("false") false-exp)
    (expresion ("if" expresion "then" expresion "else" expresion) if-exp)
    (expresion ("let" (arbno identificador "=" expresion) "in" expresion) let-exp)

    (expresion ("proc" "(" (separated-list identificador ",") ")" expresion) proc-exp)
    (expresion ("(" expresion (arbno expresion) ")") app-exp)

    (expresion ("letrec"
                (arbno identificador "(" (separated-list identificador ",") ")" "=" expresion)
                "in" expresion) letrec-exp)

    ;; --- Referencias explícitas (EOPL §4.2) -------------------------------
    (expresion ("newref" "(" expresion ")") newref-exp)
    (expresion ("deref" "(" expresion ")") deref-exp)
    (expresion ("setref" "(" expresion "," expresion ")") setref-exp)
    (expresion ("begin" expresion (arbno ";" expresion) "end") begin-exp)

    (expresion (primitiva "(" (separated-list expresion ",") ")") prim-exp)
    (primitiva ("+") sum-prim)
    (primitiva ("-") minus-prim)
    (primitiva ("*") mult-prim)
    (primitiva ("/") div-prim)
    (primitiva ("add1") add-prim)
    (primitiva ("sub1") sub-prim)
    (primitiva (">") mayor-prim)
    (primitiva (">=") mayorigual-prim)
    (primitiva ("<") menor-prim)
    (primitiva ("<=") menorigual-prim)
    (primitiva ("==") igual-prim)
    )
  )

(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)
