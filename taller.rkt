#lang racket
;; ============================================
;; Ejercicio 1 – Contar elementos positivos en una lista
;; ============================================
;; Objetivo:
;; Usar `filter` y `length` para determinar cuántos elementos positivos contiene una lista.

(define (contar-positivos lista)
  ;; Filtra los elementos mayores que 0 y cuenta cuántos hay
  (length (filter (lambda (x) (> x 0)) lista)))

;; Ejemplo de uso
(define ejemplo '(3 -2 7 0 -5 9))

(displayln "Ejercicio 1 - Contar elementos positivos:")
(displayln (format "Lista: ~a" ejemplo))
(displayln (format "Resultado: ~a elementos positivos."
                   (contar-positivos ejemplo)))
(newline)



