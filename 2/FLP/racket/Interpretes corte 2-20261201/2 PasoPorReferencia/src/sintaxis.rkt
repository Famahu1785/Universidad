#lang eopl

;; Especificación léxica y gramatical del lenguaje con paso por referencia, y
;; la generación de los datatypes de sintaxis abstracta (EOPL §4.5.1).
;;
;; La gramática es la misma del lenguaje con asignación: el paso por
;; referencia no cambia lo que se escribe, cambia lo que hace la aplicación.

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
;;  La del lenguaje con letrec, más dos producciones:
;;
;;    set x = e          escribe el valor de e en la celda de x
;;    begin e; ...; e end
;;                       evalúa en orden y devuelve el valor de la última
;;
;;  No hay newref, deref ni setref: el programa no ve las referencias. Las
;;  reserva el intérprete, una por cada variable que se liga.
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

    ;; --- Asignación (EOPL §4.3) -------------------------------------------
    (expresion ("set" identificador "=" expresion) set-exp)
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
