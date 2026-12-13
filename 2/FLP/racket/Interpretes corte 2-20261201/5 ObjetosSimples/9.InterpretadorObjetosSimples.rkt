#lang eopl

;Autores: Carlos Andrés Delgado S.

;***********************************************************************************************************************
;;;;; Interpretador SIMPLE-OBJECTS: lenguaje orientado a objetos sobre
;;;;; el intérprete LETREC con asignación, usando representación de
;;;;; objetos como LISTA DE PARTES (estilo C++ con subobjetos).
;;;;;
;;;;; Referencia: Friedman & Wand, Essentials of Programming Languages,
;;;;; 3rd ed., MIT Press, 2008. Sección 9.1 (Object-Oriented Languages),
;;;;; Sección 9.2 (An Object-Oriented Language) y Sección 9.3 (Inheritance
;;;;; Using Lists of Parts), Figuras 9.5 y 9.6.
;;;;;
;;;;; Idea de la representación SIMPLE:
;;;;;   Un objeto se representa como una LISTA de partes. Cada parte
;;;;;   tiene la forma (a-part class-name fields-vector). La cadena de
;;;;;   partes va desde la clase más específica hasta `object`, que se
;;;;;   representa por la lista vacía. Esta es la representación que usan
;;;;;   los compiladores de C++ para objetos sin tablas virtuales
;;;;;   separadas: una sucesión de subobjetos enlazados.
;;;;;
;;;;; Regla obligatoria del curso para if-exp:
;;;;;   La cláusula if-exp en eval-expression DEBE evaluar la prueba,
;;;;;   verificar que el valor sea 0 o 1, y abortar con eopl:error en
;;;;;   otro caso. Este lenguaje hereda la convención legacy del libro
;;;;;   donde 1 representa verdadero y 0 falso (ver `zero-test-prim`).
;;;;;   La regla se aplica en su variante adaptada: chequeamos contra
;;;;;   el dominio de booleanos del lenguaje (0/1) en vez de boolean?,
;;;;;   nunca delegamos al `if` de Racket sin validación.

;; Definición BNF del lenguaje OO (versión SIMPLE)
;;
;;  <program>           ::= {<class-decl>}* <expression>
;;                          <a-program (c-decls exp)>
;;  <class-decl>        ::= class <id> extends <id>
;;                            {field <id>}* {<method-decl>}*
;;                          <a-class-decl (class-name super-name field-ids m-decls)>
;;  <method-decl>       ::= method <id> ({<id>}*(,)) <expression>
;;                          <a-method-decl (method-name ids body)>
;;  <expression>        ::= <number>
;;                          <lit-exp (datum)>
;;                      ::= <identifier>
;;                          <var-exp (id)>
;;                      ::= <primitive> ({<expression>}*(,))
;;                          <primapp-exp (prim rands)>
;;                      ::= if <expression> then <expression> else <expression>
;;                          <if-exp (test-exp true-exp false-exp)>
;;                      ::= let {<id> = <expression>}* in <expression>
;;                          <let-exp (ids rands body)>
;;                      ::= proc ({<id>}*(,)) <expression>
;;                          <proc-exp (ids body)>
;;                      ::= (<expression> {<expression>}*)
;;                          <app-exp (rator rands)>
;;                      ::= letrec {<id> ({<id>}*(,)) = <expression>}* in <expression>
;;                          <letrec-exp (proc-names idss bodies letrec-body)>
;;                      ::= set <id> = <expression>
;;                          <varassign-exp (id rhs-exp)>
;;                      ::= begin <expression> {;<expression>}* end
;;                          <begin-exp (exp1 exps)>
;;                      ::= new <id> ({<expression>}*(,))
;;                          <new-object-exp (class-name rands)>
;;                      ::= send <expression> <id> ({<expression>}*(,))
;;                          <method-app-exp (obj-exp method-name rands)>
;;                      ::= super <id> ({<expression>}*(,))
;;                          <super-call-exp (method-name rands)>
;;                      ::= mostrar
;;                          <mostrar-exp ()> ;; debug: imprime el class-env
;;  <primitive>         ::= + | - | * | add1 | sub1 | zero?
;;                       | list | cons | nil | car | cdr | null?
;;
;; Convención de booleanos: 1 = verdadero, 0 = falso. La primitiva
;; zero? retorna 1 cuando su argumento es 0 y 0 en otro caso.

;***********************************************************************************************************************
;***********************************************************************************************************************

;***********************************************************************************************************************
;;;;; El contenido vive en src/, un módulo por parte:
;;;;;
;;;;;   src/sintaxis.rkt     especificación léxica, gramática SLLGEN,
;;;;;                        datatypes de sintaxis abstracta y parser
;;;;;   src/ambiente.rkt     TAD referencia y TAD ambiente
;;;;;   src/valores.rkt      TAD procedimiento (closure) y letrec
;;;;;   src/primitivas.rkt   primitivas del lenguaje
;;;;;   src/clases.rkt       TAD `part`, ambiente de clases y selectores
;;;;;   src/interprete.rkt   eval-program, evaluación y despacho de métodos
;;;;;   src/interfaz.rkt     REPL y atajo `run`
;;;;;
;;;;; Este archivo los reúne y reexporta: cargarlo da acceso a todos los
;;;;; nombres del intérprete y arranca el REPL.
;***********************************************************************************************************************

(require "src/sintaxis.rkt")
(require "src/ambiente.rkt")
(require "src/valores.rkt")
(require "src/primitivas.rkt")
(require "src/clases.rkt")
(require "src/interprete.rkt")
(require "src/interfaz.rkt")

(provide (all-from-out "src/sintaxis.rkt"))
(provide (all-from-out "src/ambiente.rkt"))
(provide (all-from-out "src/valores.rkt"))
(provide (all-from-out "src/primitivas.rkt"))
(provide (all-from-out "src/clases.rkt"))
(provide (all-from-out "src/interprete.rkt"))
(provide (all-from-out "src/interfaz.rkt"))

;***********************************************************************************************************************
;***************************************************    Pruebas    *****************************************************
;***********************************************************************************************************************

;; Ejemplos del deck de Clase 11. Descomentar la línea correspondiente
;; para ejecutar.
;;
;; Cada ejemplo se muestra en dos formas equivalentes:
;;   - explícita: (eval-program (scan&parse "<programa>"))
;;   - atajo:     (run "<programa>")
;; La explícita deja ver el flujo: el frontend (scan&parse) construye
;; el AST y eval-program lo evalúa.

;; --- Ejemplo 1: contadores con dos campos -----------------------------

;(eval-program (scan&parse "
; class c1 extends object
;   field i field j
;   method initialize(x) begin set i = x; set j = -(0,x) end
;   method countup(d)    begin set i = +(i,d); set j = -(j,d) end
;   method getstate()    list(i,j)
; let
;   o1 = new c1(3)
; in begin send o1 countup(2); send o1 getstate() end"))
;
;(run "
; class c1 extends object
;   field i field j
;   method initialize(x) begin set i = x; set j = -(0,x) end
;   method countup(d)    begin set i = +(i,d); set j = -(j,d) end
;   method getstate()    list(i,j)
; let
;   o1 = new c1(3)
; in begin send o1 countup(2); send o1 getstate() end")

;; --- Ejemplo 2: despacho dinámico vía self ----------------------------

;(eval-program (scan&parse "
; class c1 extends object
;   method initialize() 1
;   method m1() 1
;   method m2() 2
;   method m3() send self m2()
; class c2 extends c1
;   method initialize() 1
;   method m2() 3
; let
;   o1 = new c1()
;   o2 = new c2()
; in list(send o1 m3(), send o2 m3())"))
;
;(run "
; class c1 extends object
;   method initialize() 1
;   method m1() 1
;   method m2() 2
;   method m3() send self m2()
; class c2 extends c1
;   method initialize() 1
;   method m2() 3
; let
;   o1 = new c1()
;   o2 = new c2()
; in list(send o1 m3(), send o2 m3())")

;; --- Ejemplo 3: ejemplo trabajado del deck (p1 y p2) ------------------

;(eval-program (scan&parse "
; class p1 extends object
;   field a field b
;   method initialize(x,y) begin set a = x; set b = y end
;   method sum(x) begin set a = +(a,1); +(a,b,x, send self m1()) end
;   method m1() 1
; class p2 extends p1
;   field c field d field e
;   method initialize(x,y,z)
;     begin
;       super initialize(x,y);
;       set c = +(x,1); set d = +(y,2); set e = z
;     end
;   method sum(s) +(c,d,e, send self m1())
; let
;   o1 = new p1(2,3)
;   o2 = new p2(3,4,5)
; in list(send o1 sum(2), send o2 sum(3))"))
;
;(run "
; class p1 extends object
;   field a field b
;   method initialize(x,y) begin set a = x; set b = y end
;   method sum(x) begin set a = +(a,1); +(a,b,x, send self m1()) end
;   method m1() 1
; class p2 extends p1
;   field c field d field e
;   method initialize(x,y,z)
;     begin
;       super initialize(x,y);
;       set c = +(x,1); set d = +(y,2); set e = z
;     end
;   method sum(s) +(c,d,e, send self m1())
; let
;   o1 = new p1(2,3)
;   o2 = new p2(3,4,5)
; in list(send o1 sum(2), send o2 sum(3))")


;; Lanza el REPL con el intérprete OO. Comentar si solo se carga el
;; archivo para tests programáticos.
(read-eval-print)
