#lang eopl

;; ============================================================================
;; SINTAXIS
;; ============================================================================
;; Especificación léxica, especificación gramatical, generación automática de
;; los datatypes del AST, y las funciones scanner y parser que llevan de una
;; cadena de texto al árbol de sintaxis abstracta.
;; ============================================================================

(provide (all-defined-out))


;; ============================================================================
;; 1. FRONT-END: Especificación Léxica (Scanner)
;; ============================================================================
;; EOPL §2.1 - El scanner transforma el código fuente (cadena de texto) en
;; una secuencia de tokens (unidades léxicas significativas).
;;
;; Cada regla tiene la forma: (nombre-token (patrón-regex) acción)
;;   - skip:   descarta el token (espacios, comentarios)
;;   - symbol: convierte a símbolo de Scheme
;;   - number: convierte a número de Scheme
;;
;; Ejemplo: "+(x, 23)" => tokens: [+, (, x, ,, 23, )]

(define especificacion-lexica
  '(
    ;; Espacios en blanco: se ignoran (no generan tokens)
    (espacio-blanco (whitespace) skip)

    ;; Comentarios: desde % hasta fin de línea, se ignoran
    (comentario ("%" (arbno (not #\newline))) skip)

    ;; Identificadores: inician con letra, seguida de letras, dígitos, ? o $
    ;; Ejemplo: x, factorial, es-par?, valor$1
    (identificador (letter (arbno (or letter digit "?" "$"))) symbol)

    ;; Números enteros positivos: uno o más dígitos
    ;; Ejemplo: 0, 42, 100
    (numero (digit (arbno digit)) number)

    ;; Números enteros negativos: signo menos seguido de dígitos
    ;; Ejemplo: -1, -42
    (numero ("-" digit (arbno digit)) number)

    ;; Números decimales positivos: dígitos.dígitos
    ;; Ejemplo: 3.14, 0.5
    (numero (digit (arbno digit)"." digit (arbno digit)) number)

    ;; Números decimales negativos: -dígitos.dígitos
    ;; Ejemplo: -3.14, -0.001
    (numero ("-" digit (arbno digit)"." digit (arbno digit)) number)
    )
  )


;; ============================================================================
;; 2. FRONT-END: Especificación Gramatical (Parser)
;; ============================================================================
;; EOPL §3.1 - La gramática define la sintaxis concreta del lenguaje y
;; simultáneamente describe la estructura del AST (sintaxis abstracta).
;;
;; Cada regla tiene la forma:
;;   (no-terminal (producción) constructor-AST)
;;
;; La gramática en notación BNF de este lenguaje es:
;;
;;   <programa>   ::= <expresion>
;;                     a-program(exp)
;;
;;   <expresion>  ::= <numero>
;;                     lit-exp(dato)
;;                 ::= <identificador>
;;                     var-exp(id)
;;                 ::= <primitiva> "(" {<expresion>}*(,) ")"
;;                     prim-exp(prim, args)
;;
;;   <primitiva>  ::= "+" | "-" | "*" | "/" | "add1" | "sub1"

(define especificacion-gramatical
  '(
    ;; Un programa es simplemente una expresión a evaluar
    (programa (expresion) a-program)

    ;; Expresión literal: un número es una expresión
    ;; Ejemplo: 42 => (lit-exp 42)
    (expresion (numero) lit-exp)

    ;; Expresión variable: un identificador es una expresión
    ;; cuyo valor se busca en el ambiente
    ;; Ejemplo: x => (var-exp x)
    (expresion (identificador) var-exp)

    ;; Expresión primitiva: aplicación de una operación a una lista de argumentos
    ;; Usa separated-list para permitir cero o más argumentos separados por coma
    ;; Ejemplo: +(2, 3) => (prim-exp (sum-prim) ((lit-exp 2) (lit-exp 3)))
    (expresion (primitiva "(" (separated-list expresion ",") ")") prim-exp)

    ;; Primitivas aritméticas del lenguaje
    (primitiva ("+") sum-prim)     ;; Suma n-aria:       +(a,b,c,...) = a+b+c+...
    (primitiva ("-") minus-prim)   ;; Resta n-aria:      -(a,b,c,...) = a-(b+c+...)
    (primitiva ("*") mult-prim)    ;; Multiplicación:    *(a,b,c,...) = a*b*c*...
    (primitiva ("/") div-prim)     ;; División n-aria:   /(a,b,c,...) = a/(b*c*...)
    (primitiva ("add1") add-prim)  ;; Sucesor:           add1(a) = a+1
    (primitiva ("sub1") sub-prim)  ;; Predecesor:        sub1(a) = a-1
    )
  )


;; ============================================================================
;; 3. GENERACIÓN AUTOMÁTICA DE DATATYPES (AST)
;; ============================================================================
;; EOPL usa SLLGEN para generar automáticamente los define-datatype
;; correspondientes a cada producción de la gramática.
;; Esto crea los constructores del AST: a-program, lit-exp, var-exp,
;; prim-exp, sum-prim, minus-prim, etc.
;; También genera los predicados: programa?, expresion?, primitiva?

(sllgen:make-define-datatypes especificacion-lexica especificacion-gramatical)

;;Definir el scaner
(define scanner
  (lambda (exp)
   ((sllgen:make-string-scanner especificacion-lexica especificacion-gramatical)
    exp)))

;;Definir el parser
(define parser
  (lambda (exp)
   ((sllgen:make-string-parser especificacion-lexica especificacion-gramatical)
    exp)))
