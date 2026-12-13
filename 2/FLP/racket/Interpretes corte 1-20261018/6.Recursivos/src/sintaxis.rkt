#lang eopl

;; ============================================================================
;; SINTAXIS: especificación léxica, gramatical y datatypes del AST
;; ============================================================================
;; Trae la especificación léxica del scanner, la gramática BNF del lenguaje
;; y la generación automática con SLLGEN de los datatypes programa,
;; expresion y primitiva que representan la sintaxis abstracta.

(provide (all-defined-out))

;; ============================================================================
;; 1. FRONT-END: Especificación Léxica (Scanner)
;; ============================================================================
;; (Sin cambios respecto a intérpretes anteriores)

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
;; EOPL §3.4 - Se extiende la gramática con letrec para procedimientos
;; recursivos y mutuamente recursivos.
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
;;                 ::= "letrec" {<id> "(" {<id>}*(,) ")" "=" <exp>}* "in" <exp>
;;                     letrec-exp(procnames, idss, cuerpos, cuerpo-letrec)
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

    ;; ---- Procedimientos (EOPL §3.4) ----
    (expresion ("proc" "(" (separated-list identificador ",") ")" expresion) proc-exp)
    (expresion ("(" expresion (arbno expresion) ")") app-exp)

    ;; ---- NUEVO: Procedimientos recursivos letrec (EOPL §3.4) ----
    ;; Permite definir uno o más procedimientos que pueden referirse
    ;; a sí mismos y entre sí (recursión mutua).
    ;;
    ;; Sintaxis:
    ;;   letrec
    ;;     <nombre1>(<params1>) = <cuerpo1>
    ;;     <nombre2>(<params2>) = <cuerpo2>
    ;;     ...
    ;;   in <expresion>
    ;;
    ;; Ejemplo simple:
    ;;   letrec fact(n) = if ==(n,0) then 1 else *(n, (fact sub1(n)))
    ;;   in (fact 5)
    ;;
    ;; Ejemplo de recursión mutua:
    ;;   letrec
    ;;     par?(n) = if ==(n,0) then true else (impar? sub1(n))
    ;;     impar?(n) = if ==(n,0) then false else (par? sub1(n))
    ;;   in (par? 10)
    (expresion ("letrec" (arbno identificador "(" (separated-list identificador ",") ")" "=" expresion) "in" expresion) letrec-exp) 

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
;; Ahora incluye: letrec-exp.

(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)
