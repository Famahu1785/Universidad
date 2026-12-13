#lang eopl

;; ============================================================================
;; SINTAXIS: especificación léxica, especificación gramatical y AST
;; ============================================================================
;; Trae el scanner, la gramática BNF del lenguaje con condicionales y
;; ligaduras locales, y la generación automática de los datatypes
;; programa, expresion y primitiva.

(provide (all-defined-out))


;; ============================================================================
;; 1. FRONT-END: Especificación Léxica (Scanner)
;; ============================================================================
;; (Sin cambios respecto al intérprete simple)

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
;; EOPL §3.3 - Se extiende la gramática del intérprete simple con:
;;   - Literales booleanos: true, false
;;   - Condicional:         if <exp> then <exp> else <exp>
;;   - Ligadura local:      let {<id> = <exp>}* in <exp>
;;   - Comparaciones:       >, >=, <, <=, ==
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
;;                 ::= <primitiva> "(" {<expresion>}*(,) ")"
;;                     prim-exp(prim, args)
;;
;;   <primitiva>  ::= "+" | "-" | "*" | "/" | "add1" | "sub1"
;;                 ::= ">" | ">=" | "<" | "<=" | "=="

(define especificacion-gramatical
  '(
    ;; Un programa es una expresión a evaluar
    (programa (expresion) a-program)

    ;; ---- Expresiones heredadas del intérprete simple ----

    ;; Literal numérico
    (expresion (numero) lit-exp)

    ;; Variable: su valor se obtiene del ambiente
    (expresion (identificador) var-exp)

    ;; ---- NUEVO: Literales booleanos (EOPL §3.3) ----
    ;; Los booleanos se agregan como nuevos valores expresados.
    ;; true y false son palabras reservadas del lenguaje.
    (expresion ("true") true-exp)
    (expresion ("false") false-exp)

    ;; ---- NUEVO: Condicional if-then-else (EOPL §3.3) ----
    ;; Semántica: evalúa la condición; si es #true evalúa el consecuente,
    ;; si es #false evalúa la alternativa.
    ;; Ejemplo: if >(x, 0) then x else -(0, x)
    (expresion ("if" expresion "then" expresion "else" expresion) if-exp)

    ;; ---- NUEVO: Ligaduras locales let (EOPL §3.3.2) ----
    ;; Semántica: evalúa todas las expresiones rands en el ambiente actual,
    ;; luego extiende el ambiente con las nuevas ligaduras ids=valores
    ;; y evalúa el cuerpo body en ese ambiente extendido.
    ;;
    ;; Usa arbno para permitir cero o más ligaduras simultáneas.
    ;; Ejemplo: let x = 5 y = 10 in +(x, y)  => 15
    ;;
    ;; Nota: las expresiones se evalúan ANTES de extender el ambiente,
    ;; por lo tanto no son mutuamente recursivas (a diferencia de letrec).
    (expresion ("let" (arbno identificador "=" expresion) "in" expresion) let-exp)

    ;; ---- Primitivas aritméticas (heredadas) ----
    (expresion (primitiva "(" (separated-list expresion ",") ")") prim-exp)
    (primitiva ("+") sum-prim)
    (primitiva ("-") minus-prim)
    (primitiva ("*") mult-prim)
    (primitiva ("/") div-prim)
    (primitiva ("add1") add-prim)
    (primitiva ("sub1") sub-prim)

    ;; ---- NUEVO: Primitivas de comparación (producen booleanos) ----
    ;; Permiten construir condiciones para el if-then-else.
    ;; Ejemplo: >(5, 3) => #true,  ==(2, 3) => #false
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
;; Ahora incluye: true-exp, false-exp, if-exp, let-exp y las
;; primitivas de comparación.

(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)
