#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Sintaxis del lenguaje INFERRED: especificación léxica, gramática
;;;;; SLLGEN, los datatypes de sintaxis abstracta que SLLGEN genera a
;;;;; partir de ellas, y el frontend (scanner y parser sueltos).
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 7.3 (Inferring Types).
;;;;;
;;;;; De aquí salen los datatypes program, expression, primitive,
;;;;; type-exp y optional-type-exp que usan los demás módulos.
;***********************************************************************************************************************

(provide (all-defined-out))

;***********************************************************************************************************************
;**********************************************    1. Especificación Léxica   ******************************************
;***********************************************************************************************************************

(define scanner-spec-simple-interpreter
'((white-sp
   (whitespace) skip)
  (comment
   ("%" (arbno (not #\newline))) skip)
  (identifier
   (letter (arbno (or letter digit "?"))) symbol)
  (number
   (digit (arbno digit)) number)
  (number
   ("-" digit (arbno digit)) number)))

;***********************************************************************************************************************
;********************************************    2. Especificación Sintáctica  *****************************************
;***********************************************************************************************************************

;; Misma gramática que CHECKED pero con `tipo-exp-opcional` en proc-exp y
;; letrec-exp. La nueva categoría sintáctica admite tanto un tipo concreto
;; (a-type-exp) como el símbolo `?` (no-type-exp). El inferidor sabrá
;; convertir cada `?` en una variable de tipo fresca.

(define grammar-simple-interpreter
  '((program (expression) a-program)
    (expression (number) lit-exp)
    (expression (identifier) var-exp)
    (expression
     (primitive "(" (separated-list expression ",")")")
     primapp-exp)
    (expression ("if" expression "then" expression "else" expression)
                if-exp)
    (expression ("let" (arbno identifier "=" expression) "in" expression)
                let-exp)
    (expression ( "(" expression (arbno expression) ")")
                app-exp)

    ; características adicionales
    (expression ("false") false-exp)
    (expression ("true") true-exp)
    (expression ("proc" "(" (separated-list optional-type-exp identifier ",") ")" expression)
                proc-exp)
    (expression ("letrec" (arbno optional-type-exp identifier
                                 "(" (separated-list optional-type-exp identifier ",") ")"
                                 "=" expression) "in" expression)
                letrec-exp)
    ;;;;;;

    (primitive ("+") add-prim)
    (primitive ("-") substract-prim)
    (primitive ("*") mult-prim)
    (primitive ("add1") incr-prim)
    (primitive ("sub1") decr-prim)
    (primitive (">") mayor-prim)
    (primitive ("<") menor-prim)

    ; características adicionales
    (primitive ("zero?") zero-test-prim)
    (type-exp ("int") int-type-exp)
    (type-exp ("bool") bool-type-exp)
    (type-exp ("(" (separated-list type-exp "*") "->" type-exp ")")
              proc-type-exp)
    (optional-type-exp ("?")
      no-type-exp)
    (optional-type-exp (type-exp)
      a-type-exp)
    ;;;;;;;;
    ))

;***********************************************************************************************************************
;***********************************************************************************************************************


;***********************************************************************************************************************
;************************    3. Tipos de datos para la sintaxis abstracta de la gramática   ****************************
;***********************************************************************************************************************

;; SLLGEN genera automáticamente los datatypes program, expression,
;; primitive, type-exp y optional-type-exp con sus constructores. Las
;; declaraciones manuales quedan abajo como referencia documental.

;(define-datatype program program?
;  (a-program
;   (exp expression?)))
;
;(define-datatype expression expression?
;  (lit-exp
;   (datum number?))
;  (var-exp
;   (id symbol?))
;  (primapp-exp
;   (prim primitive?)
;   (rands (list-of expression?)))
;  (if-exp
;   (test-exp expression?)
;   (true-exp expression?)
;   (false-exp expression?))
;  (let-exp
;   (ids (list-of symbol?))
;   (rans (list-of expression?))
;   (body expression?))
;  (proc-exp
;   (arg-texps (list-of optional-type-exp?))
;   (ids (list-of symbol?))
;   (body expression?))
;  (app-exp
;   (proc expression?)
;   (args (list-of expression?)))
;  (letrec-exp
;   (result-texps (list-of optional-type-exp?))
;   (proc-names (list-of symbol?))
;   (arg-texpss (list-of (list-of optional-type-exp?)))
;   (idss (list-of (list-of symbol?)))
;   (bodies (list-of expression?))
;   (letrec-body expression?)))
;
;(define-datatype primitive primitive?
;  (add-prim) (substract-prim) (mult-prim)
;  (incr-prim) (decr-prim)
;  (zero-test-prim) (menor-prim) (mayor-prim))

;; Construidos automáticamente:

(sllgen:make-define-datatypes scanner-spec-simple-interpreter grammar-simple-interpreter)

(define show-the-datatypes
  (lambda () (sllgen:list-define-datatypes scanner-spec-simple-interpreter grammar-simple-interpreter)))

;***********************************************************************************************************************
;*******************************************   4. Parser, Scanner, Interfaz   ******************************************
;***********************************************************************************************************************

;; Frontend: análisis léxico (scanner) y sintáctico (parser) integrados.

(define scan&parse
  (sllgen:make-string-parser scanner-spec-simple-interpreter grammar-simple-interpreter))

;; Analizador léxico (scanner) suelto.

(define just-scan
  (sllgen:make-string-scanner scanner-spec-simple-interpreter grammar-simple-interpreter))

;***********************************************************************************************************************
;***********************************************************************************************************************
