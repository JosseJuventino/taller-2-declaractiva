#lang racket 

; Ejercicio 1
(define positivos (filter (lambda (x) (> x 0)) '(3 -2 7 0 -5 9)))
(displayln (length positivos)) ;3

; Ejercicio 2 – Generar lista de cuadrados pares
(define (cuadradopar l)
  (map (lambda (x) (* x x))
       (filter even? l)))

(displayln (cuadradopar '(1 2 3 4 5 6 7 8)))

; Ejercicio 3 - Calcular el factorial de un número
(define (factorial n)
  (if (= n 0)
      1 
      (* n (factorial (- n 1)))))

(displayln (factorial 5))

; Ejercicio 4 - Elevar cada número al cubo
(define cubo (map (lambda (x) (* x x x)) '(2 3 4)))
(displayln cubo)

; Ejercicio 5 – Sumar todos los elementos impares
(define (sumaimp l)
  (foldl + 0 (filter (lambda (x) (= (modulo x 2) 1)) l))
)

(displayln (sumaimp '(1 2 3 4 5 6 7)))

; Ejercicio 6 – Determinar si una lista contiene números negativos
(define (tiene-negativos l)
  (ormap (lambda (x) (< x 0)) l))

(displayln (tiene-negativos '(5 9 -3 2))) 

; Ejercicio 7 – Calcular la suma acumulada de una lista
(define (suma-acumulada l)
  (foldl
    (lambda (x acc)
      (append acc (list (+ x (if (null? acc) 0 (last acc)))))) ; suma acumulativa
    '()
    l))

(displayln (suma-acumulada '(1 2 3 4)))

; Ejercicio 8 - Concatenar cadenas de texto en una lista
(define (concat-cadenas l)
  (foldr string-append "" l))

(displayln (concat-cadenas '("Hola" " " "Mundo"))) 

; Ejercicio 9 - Generar lista con el doble de los números mayores que 5
(define (lmay5 l)
  (map (lambda (x) (* x 2)) 
       (filter (lambda (x) (> x 5)) l)))

(displayln (lmay5 '(3 6 8 2 10)))

; Ejercicio 10 - Invertir el orden de una lista
(define (invertir l)
  (foldl (lambda (x acc) (cons x acc)) '() l))

(displayln (invertir '(1 2 3 4)))

;Ejercicio 11 – Crear una función que reciba una función como parámetro
(define (aplica-a-lista f l)
  (map f l))
(define (cuadrado x) (* x x))
(displayln (aplica-a-lista cuadrado '(1 2 3 4)))

; Ejercicio 12
(define (promedio-mayores-a-5 l)
  (let* ([m (filter (lambda (x) (> x 5)) l)]
         [n (length m)])
    (if (zero? n)
        0.0
        (/ (foldl + 0.0 m) n))))  ; 0.0 fuerza resultado inexacto
(displayln (promedio-mayores-a-5 '(3 8 10 4 9 2 7))) 