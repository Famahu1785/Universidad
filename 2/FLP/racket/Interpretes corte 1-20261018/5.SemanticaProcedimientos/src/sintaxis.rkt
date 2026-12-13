#lang eopl

;; ============================================================================
;; SINTAXIS: especificación léxica, especificación gramatical y datatypes
;; ============================================================================
;; Trae el front-end del lenguaje: el scanner, la gramática BNF con
;; procedimientos y aplicación, y los define-datatype que SLLGEN genera a
;; partir de ellas (programa, expresion, primitiva).

(provide (all-defined-out))

;; ============================================================================
;; 1. FRONT-END: Especificación Léxica (Scanner)
;; ============================================================================
;; (Sin cambios respecto a los intérpretes anteriores)

(define especificacion-lexica
  '(
    ;; Espacios en blanco: se ignoran
    (espacio-blanco (whitespace) skip)

    ;; Comentarios: desde % hasta fin de línea
    (comentario ("%" (arbno (not #\newline))) skip)

    ;; Identificadores: letra seguida de letras, dígitos, ? o $
    (identificador (letter (arbno (or letter digit "?" "$"))) symbol)

    ;; Números enteros y decimales (positivos y negativos)
    (numero (digit (arbno digit)) number)
    (numero ("-" digit (arbno digit)) number)
    (numero (digit (arbno digit)"." digit (arbno digit)) number)
    (numero ("-" digit (arbno digit)"." digit (arbno digit)) number)
    )
  )


;; ============================================================================
;; 2. FRONT-END: Especificación Gramatical (Parser)
;; ============================================================================
;; EOPL §3.4 - Se extiende la gramática con procedimientos y aplicación.
;;
;; Gramática BNF extendida:
;;
;;   <programa>   ::= <expresion>
;;                     a-program(exp)
;;
;;   <expresion>  ::= <numero>
;;                     lit-exp(dato)
;;                 ::= <identificador>
;;                     var-exp(id)
;;                 ::= "true"
;;                     true-exp()
;;                 ::= "false"
;;                     false-exp()
;;                 ::= "if" <expresion> "then" <expresion> "else" <expresion>
;;                     if-exp(condicion, consecuente, alternativa)
;;                 ::= "let" {<identificador> "=" <expresion>}* "in" <expresion>
;;                     let-exp(ids, rands, body)
;;                 ::= "proc" "(" {<identificador>}*(,) ")" <expresion>
;;                     proc-exp(ids, body)
;;                 ::= "(" <expresion> {<expresion>}* ")"
;;                     app-exp(rator, rands)
;;                 ::= <primitiva> "(" {<expresion>}*(,) ")"
;;                     prim-exp(prim, args)
;;
;;   <primitiva>  ::= "+" | "-" | "*" | "/" | "add1" | "sub1"
;;                 ::= ">" | ">=" | "<" | "<=" | "=="

(define especificacion-gramatical
  '(
    ;; Un programa es una expresión a evaluar
    (programa (expresion) a-program)

    ;; ---- Expresiones heredadas ----
    (expresion (numero) lit-exp)
    (expresion (identificador) var-exp)
    (expresion ("true") true-exp)
    (expresion ("false") false-exp)
    (expresion ("if" expresion "then" expresion "else" expresion) if-exp)
    (expresion ("let" (arbno identificador "=" expresion) "in" expresion) let-exp)

    ;; ---- NUEVO: Procedimientos (EOPL §3.4) ----

    ;; Definición de procedimiento (proc-exp):
    ;; Crea un procedimiento con parámetros formales y cuerpo.
    ;; Los parámetros se separan por comas usando separated-list.
    ;; Ejemplo: proc(x, y) +(x, y)
    ;;   => (proc-exp (x y) (prim-exp (sum-prim) ((var-exp x) (var-exp y))))
    (expresion ("proc" "(" (separated-list identificador ",") ")" expresion) proc-exp)

    ;; Aplicación de procedimiento (app-exp):
    ;; El operador (rator) es cualquier expresión que evalúe a un procval.
    ;; Los operandos (rands) son cero o más expresiones (arbno).
    ;; Sintaxis: (<rator> <rand1> <rand2> ...)
    ;; Ejemplo: (f 3 4) aplica f a los argumentos 3 y 4
    ;; Nota: usa arbno (no separated-list) => argumentos separados por espacio.
    (expresion ("(" expresion (arbno expresion) ")") app-exp)

    ;; ---- Primitivas aritméticas y de comparación (heredadas) ----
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


;; ============================================================================
;; 3. GENERACIÓN AUTOMÁTICA DE DATATYPES (AST)
;; ============================================================================
;; SLLGEN genera los define-datatype para programa, expresion, primitiva.
;; Ahora incluye: proc-exp y app-exp.

(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)
