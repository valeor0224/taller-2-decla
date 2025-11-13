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


;; ============================================
;; Ejercicio 2 – Generar lista de cuadrados pares
;; ============================================
;; Objetivo:
;; Practicar el uso combinado de `filter` y `map`.
;; 1. Filtrar los números pares de una lista.
;; 2. Calcular el cuadrado de cada número par.

(define (cuadrados-pares lista)
  ;; Primero filtra los números pares, luego aplica el cuadrado
  (map (lambda (x) (* x x))
       (filter even? lista)))

;; Ejemplo de uso
(define ejemplo2 '(1 2 3 4 5 6 7 8))

(displayln "Ejercicio 2 - Generar lista de cuadrados pares:")
(displayln (format "Lista original: ~a" ejemplo2))
(displayln (format "Resultado: ~a" (cuadrados-pares ejemplo2))) ; => '(4 16 36 64)
(newline)



;; ============================================
;; Ejercicio 3 – Calcular el factorial de un número
;; ============================================
;; Objetivo:
;; Implementar recursión simple en Racket.
;; El factorial de n (n!) se define como:
;;   n! = n × (n - 1) × (n - 2) × ... × 1
;; Caso base: 0! = 1


(define (factorial n)
  ;; Caso base: si n es 0, el resultado es 1
  (if (= n 0)
      1
      ;; Paso recursivo: n * factorial(n - 1)
      (* n (factorial (- n 1)))))

;; Ejemplo de uso
(define ejemplo3 5)

(displayln "Ejercicio 3 - Calcular el factorial de un número:")
(displayln (format "n = ~a" ejemplo3))
(displayln (format "Resultado: ~a" (factorial ejemplo3))) ; => 120
(newline)


;; ============================================
;; Ejercicio 4 – Elevar cada número al cubo
;; ============================================
;; Objetivo:
;; Aplicar funciones lambda dentro de map.
;; La función (map f lista) aplica f a cada elemento de la lista.

(define (cubos lista)
  ;; Usamos una función anónima (lambda) para elevar cada número al cubo.
  (map (lambda (x) (* x x x)) lista))

;; Ejemplo de uso
(define ejemplo4 '(2 3 4))

(displayln "Ejercicio 4 - Elevar cada número al cubo:")
(displayln (format "Lista original: ~a" ejemplo4))
(displayln (format "Resultado: ~a" (cubos ejemplo4))) ; => '(8 27 64)
(newline)


;; ============================================
;; Ejercicio 5 – Sumar todos los elementos impares
;; ============================================
;; Objetivo:
;; Usar `filter` y `foldl` combinados para obtener una suma condicional.
;;
;; Pasos:
;; 1. Filtrar los números impares usando `filter` y `odd?`.
;; 2. Sumar los resultados con `foldl`.


(define (sumar-impares lista)
  ;; Filtra los números impares y luego los suma con foldl
  (foldl + 0 (filter odd? lista)))

;; Ejemplo de uso
(define ejemplo5 '(1 2 3 4 5 6 7))

(displayln "Ejercicio 5 - Sumar todos los elementos impares:")
(displayln (format "Lista original: ~a" ejemplo5))
(displayln (format "Resultado: ~a" (sumar-impares ejemplo5))) ; => 16
(newline)

;; ============================================
;; Ejercicio 6 – Determinar si una lista contiene números negativos
;; ============================================
;; Objetivo:
;; Usar `ormap` con una función lambda para verificar condiciones.
;; `ormap` recorre la lista y devuelve #t si al menos un elemento cumple la condición.


(define (contiene-negativos? lista)
  ;; Verifica si algún elemento es menor que 0
  (ormap (lambda (x) (< x 0)) lista))

;; Ejemplo de uso
(define ejemplo6 '(5 9 -3 2))

(displayln "Ejercicio 6 - Determinar si una lista contiene números negativos:")
(displayln (format "Lista: ~a" ejemplo6))
(displayln (format "Resultado: ~a" (contiene-negativos? ejemplo6))) ; => #t
(newline)



;; ============================================
;; Ejercicio 7 – Calcular la suma acumulada de una lista
;; ============================================
;; Objetivo:
;; Reforzar el uso de `foldl` para crear acumuladores personalizados.
;; La suma acumulada produce una nueva lista donde cada elemento
;; representa la suma de todos los anteriores hasta esa posición.

(define (suma-acumulada lista)
  ;; Usamos foldl para mantener un acumulador con las sumas parciales.
  (reverse
   (foldl
    (lambda (x acc)
      (let ([nueva-suma (+ x (if (null? acc) 0 (first acc)))])
        (cons nueva-suma acc)))
    '()  ; acumulador inicial (lista vacía)
    lista)))

;; Ejemplo de uso
(define ejemplo7 '(1 2 3 4))

(displayln "Ejercicio 7 - Calcular la suma acumulada de una lista:")
(displayln (format "Lista original: ~a" ejemplo7))
(displayln (format "Resultado: ~a" (suma-acumulada ejemplo7))) ; => '(1 3 6 10)
(newline)



;; ============================================
;; Ejercicio 8 – Concatenar cadenas de texto en una lista
;; ============================================
;; Objetivo:
;; Practicar `foldl` con operaciones sobre cadenas.
;; Combinar todas las cadenas de una lista en una sola.

(define (concatenar-cadenas lista)
  ;; Usamos foldr para mantener el orden correcto de las cadenas.
  (foldr string-append "" lista))

;; Ejemplo de uso
(define ejemplo8 '("Hola" " " "Mundo"))

(displayln "Ejercicio 8 - Concatenar cadenas de texto en una lista:")
(displayln (format "Lista original: ~a" ejemplo8))
(displayln (format "Resultado: ~a" (concatenar-cadenas ejemplo8))) ; => "Hola Mundo"
(newline)



;; ============================================
;; Ejercicio 9 – Generar lista con el doble de los números mayores que 5
;; ============================================
;; Objetivo:
;; Combinar `map` y `filter` con condiciones lógicas.
;; Primero filtrar los números mayores que 5, y luego duplicarlos.


(define (dobles-mayores-que-5 lista)
  ;; 1. Filtrar los números mayores que 5.
  ;; 2. Aplicar map para multiplicarlos por 2.
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) lista)))

;; Ejemplo de uso
(define ejemplo9 '(3 6 8 2 10))

(displayln "Ejercicio 9 - Generar lista con el doble de los números mayores que 5:")
(displayln (format "Lista original: ~a" ejemplo9))
(displayln (format "Resultado: ~a" (dobles-mayores-que-5 ejemplo9))) ; => '(12 16 20)
(newline)


;; ============================================
;; Ejercicio 10 – Invertir el orden de una lista
;; ============================================
;; Objetivo:
;; Usar `foldl` o recursión para invertir el orden de los elementos.


(define (invertir-lista lista)
  ;; foldl recorre de izquierda a derecha, agregando cada elemento al frente del acumulador.
  (foldl (lambda (x acc) (cons x acc)) '() lista))

;; Ejemplo de uso
(define ejemplo10 '(1 2 3 4))

(displayln "Ejercicio 10 - Invertir el orden de una lista:")
(displayln (format "Lista original: ~a" ejemplo10))
(displayln (format "Resultado (foldl): ~a" (invertir-lista ejemplo10))) ; => '(4 3 2 1)
(newline)



;; ============================================
;; Ejercicio 11 – Crear una función que reciba una función como parámetro
;; ============================================
;; Objetivo:
;; Comprender la naturaleza de las funciones de orden superior.
;; Una función puede recibir otra función como argumento y aplicarla
;; a todos los elementos de una lista.


;; Definimos una función de orden superior
(define (aplicar-funcion f lista)
  (map f lista))

;; Ejemplo: función cuadrado
(define (cuadrado x)
  (* x x))

;; Ejemplo de uso
(define ejemplo11 '(1 2 3 4))

(displayln "Ejercicio 11 - Crear una función que reciba una función como parámetro:")
(displayln (format "Lista original: ~a" ejemplo11))
(displayln (format "Resultado (aplicando 'cuadrado'): ~a"
                   (aplicar-funcion cuadrado ejemplo11))) ; => '(1 4 9 16)
(newline)







;; ============================================
;; Ejercicio 12 – Reto integrador: combinar múltiples funciones
;; ============================================
;; Objetivo:
;; Usar `map`, `filter` y `foldl` para calcular el promedio
;; de los números mayores a 5 en una lista.


(define (promedio-mayores-que lista)
  ;; Paso 1: Filtrar los números mayores que 5
  (define mayores (filter (lambda (x) (> x 5)) lista))

  ;; Paso 2: Aplicar map para transformarlos (por ejemplo, identidad o duplicado)
  ;; Aquí usamos map para ilustrar el proceso — podrías aplicar cualquier función.
  (define transformados (map (lambda (x) x) mayores))

  ;; Paso 3: Calcular la suma con foldl
  (define suma (foldl + 0 transformados))

  ;; Paso 4: Calcular el promedio (como número decimal)
  (if (null? transformados)
      0
      (exact->inexact (/ suma (length transformados)))))

;; Ejemplo de uso
(define ejemplo12 '(3 8 10 4 9 2 7))

(displayln "Ejercicio 12 - Reto integrador: combinar múltiples funciones")
(displayln (format "Lista original: ~a" ejemplo12))
(displayln (format "Resultado (promedio de >5): ~a"
                   (promedio-mayores-que ejemplo12))) ; => 8.5
(newline)
