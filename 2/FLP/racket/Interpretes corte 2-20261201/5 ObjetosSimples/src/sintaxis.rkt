#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Sintaxis de SIMPLE-OBJECTS: especificación léxica, gramática
;;;;; SLLGEN, los datatypes de sintaxis abstracta que SLLGEN genera a
;;;;; partir de ella (program, expression, primitive, class-decl,
;;;;; method-decl) y el frontend que convierte una cadena en AST.
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 9.2, Figura 9.1.
;***********************************************************************************************************************

(provide (all-defined-out))

;***********************************************************************************************************************
;**********************************************    1. Especificación Léxica   ******************************************
;***********************************************************************************************************************

(define the-lexical-spec
  '((whitespace (whitespace) skip)
    (comment ("%" (arbno (not #\newline))) skip)
    (identifier
      (letter (arbno (or letter digit "_" "-" "?")))
      symbol)
    (number (digit (arbno digit)) number)))

;***********************************************************************************************************************
;********************************************    2. Especificación Sintáctica  *****************************************
;***********************************************************************************************************************

(define the-grammar
  '((program ((arbno class-decl) expression) a-program)

    (expression (number) lit-exp)
    (expression (identifier) var-exp)
    (expression
      (primitive "(" (separated-list expression ",") ")")
      primapp-exp)
    (expression
      ("if" expression "then" expression "else" expression)
      if-exp)
   (expression
      ("let" (arbno  identifier "=" expression) "in" expression)
      let-exp)
    (expression
      ("proc" "(" (separated-list identifier ",") ")" expression)
      proc-exp)
    (expression
      ("(" expression (arbno expression) ")")
      app-exp)
    (expression
      ("letrec"
        (arbno identifier "(" (separated-list identifier ",") ")"
          "=" expression)
        "in" expression)
      letrec-exp)
    (expression ("set" identifier "=" expression) varassign-exp)
    (expression
      ("begin" expression (arbno ";" expression) "end")
      begin-exp)

    (primitive ("+")     add-prim)
    (primitive ("-")     subtract-prim)
    (primitive ("*")     mult-prim)
    (primitive ("add1")  incr-prim)
    (primitive ("sub1")  decr-prim)
    (primitive ("zero?") zero-test-prim)
    (primitive ("list") list-prim)
    (primitive ("cons") cons-prim)
    (primitive ("nil")  nil-prim)
    (primitive ("car")  car-prim)
    (primitive ("cdr")  cdr-prim)
    (primitive ("null?") null?-prim)

    ;; --- Producciones nuevas para POO (EOPL Fig. 9.1) -----------------

    (class-decl
      ("class" identifier
        "extends" identifier
         (arbno "field" identifier)
         (arbno method-decl)
         )
      a-class-decl)

    (method-decl
      ("method" identifier
        "("  (separated-list identifier ",") ")"
        expression
        )
      a-method-decl)

    ;; Debug: imprime el ambiente global de clases.
    (expression ("mostrar") mostrar-exp)

    (expression
      ("new" identifier "(" (separated-list expression ",") ")")
      new-object-exp)

    (expression
      ("send" expression identifier
        "("  (separated-list expression ",") ")")
      method-app-exp)

    (expression
      ("super" identifier "("  (separated-list expression ",") ")")
      super-call-exp)
    ))

;***********************************************************************************************************************
;***********************************************************************************************************************


;***********************************************************************************************************************
;************************    3. Tipos de datos para la sintaxis abstracta de la gramática   ****************************
;***********************************************************************************************************************

;; SLLGEN genera automáticamente los datatypes program, expression,
;; primitive, class-decl y method-decl.

(sllgen:make-define-datatypes the-lexical-spec the-grammar)

(define list-the-datatypes
  (lambda () (sllgen:list-define-datatypes the-lexical-spec the-grammar)))

;***********************************************************************************************************************
;***********************************************************************************************************************


;***********************************************************************************************************************
;*******************************************   4. Parser y Scanner   ***************************************************
;***********************************************************************************************************************

;; Frontend: análisis léxico (scanner) y sintáctico (parser) integrados.

(define scan&parse
  (sllgen:make-string-parser the-lexical-spec the-grammar))

(define just-scan
  (sllgen:make-string-scanner the-lexical-spec the-grammar))

;***********************************************************************************************************************
;***********************************************************************************************************************
