#lang eopl

;; El almacén: la memoria donde viven las celdas, y el TAD referencia con que
;; el intérprete las nombra (EOPL §4.2, pp. 111-112).

(provide (all-defined-out))


;; =============================================================================
;;  TAD REFERENCIA
;;
;;  Una referencia es la posición de una celda en el almacén. Se envuelve en
;;  un datatype y no se deja como un entero desnudo: así el lenguaje distingue
;;  la referencia 0 del número 0, y deref(5) es un error y no la lectura de la
;;  sexta celda.
;; =============================================================================

(define-datatype referencia referencia?
  (a-ref (pos integer?)))


;; =============================================================================
;;  EL ALMACÉN
;;
;;  Una lista de valores expresados: la celda k es el elemento k de la lista.
;;  Es la misma representación del libro, la más sencilla posible, y alcanza
;;  para ver lo que importa:
;;
;;    • el almacén solo crece, y crece por newref;
;;    • setref! cambia el contenido de una celda y deja las demás quietas;
;;    • la referencia no cambia nunca: lo que cambia es lo que hay en la celda.
;;
;;  Es global y se modifica con set!. El almacén es justamente la parte del
;;  intérprete que no puede ser funcional: un efecto tiene que sobrevivir a la
;;  expresión que lo produjo.
;;
;;    empty-store       : () -> Almacen
;;    initialize-store! : () -> no especificado     (deja el almacén vacío)
;;    newref            : ExpVal -> Ref              (agrega una celda al final)
;;    deref             : Ref -> ExpVal              (lee la celda)
;;    setref!           : Ref x ExpVal -> no especificado  (escribe la celda)
;; =============================================================================

(define el-almacen 'sin-inicializar)

(define empty-store
  (lambda () '()))

(define initialize-store!
  (lambda ()
    (set! el-almacen (empty-store))))

;; newref : ExpVal -> Ref
;; La celda nueva va al final, así que su posición es el tamaño que tenía el
;; almacén antes de crecer.
(define newref
  (lambda (val)
    (let ((siguiente (length el-almacen)))
      (set! el-almacen (append el-almacen (list val)))
      (a-ref siguiente))))

;; deref : Ref -> ExpVal
(define deref
  (lambda (ref)
    (cases referencia ref
      (a-ref (pos)
        (if (< pos (length el-almacen))
            (list-ref el-almacen pos)
            (eopl:error 'deref "La referencia ~s no apunta a ninguna celda del almacén" pos))))))

;; setref! : Ref x ExpVal -> no especificado
;; Arma un almacén igual al anterior salvo en la posición pos, y lo deja en
;; lugar del viejo.
(define setref!
  (lambda (ref val)
    (cases referencia ref
      (a-ref (pos)
        (set! el-almacen (reemplazar-celda el-almacen pos val))))))

;; reemplazar-celda : Listof(ExpVal) x Int x ExpVal -> Listof(ExpVal)
(define reemplazar-celda
  (lambda (celdas pos val)
    (cond
      [(null? celdas)
       (eopl:error 'setref! "La referencia no apunta a ninguna celda del almacén")]
      [(= pos 0) (cons val (cdr celdas))]
      [else (cons (car celdas) (reemplazar-celda (cdr celdas) (- pos 1) val))])))

;; almacen->lista : () -> Listof(List(Int, ExpVal))
;; El almacén con la posición de cada celda, para mirarlo desde el REPL:
;; (almacen->lista) => ((0 4) (1 2) (2 5) ...)
(define almacen->lista
  (lambda ()
    (letrec
        ((numerar
          (lambda (celdas pos)
            (if (null? celdas)
                '()
                (cons (list pos (car celdas))
                      (numerar (cdr celdas) (+ pos 1)))))))
      (numerar el-almacen 0))))
