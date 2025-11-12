#lang racket

;Taller 2 

;; Ejercicio 1 – Contar elementos positivos en una lista
(define (contar-positivos lista)
  (length (filter (lambda (x) (> x 0)) lista)))

;; Ejercicio 2 – Generar lista de cuadrados pares
(define (cuadrados-pares lista)
  (map (lambda (x) (* x x))
       (filter even? lista)))

;; Ejercicio 3 – Calcular el factorial de un número
(define (factorial n)
  (if (= n 0) 1 (* n (factorial (- n 1)))))

;; Ejercicio 4 – Elevar cada número al cubo
(define (cubos lista)
  (map (lambda (x) (* x x x)) lista))

;; Ejercicio 5 – Sumar todos los elementos impares
(define (suma-impares lista)
  (foldl + 0 (filter odd? lista)))

;; Ejercicio 6 – Determinar si una lista contiene números negativos
(define (contiene-negativos? lista)
  (ormap (lambda (x) (< x 0)) lista))

;; Ejercicio 7 – Calcular la suma acumulada de una lista
(define (suma-acumulada lista)
  (foldl (lambda (x acc)
           (append acc (list (+ x (if (null? acc) 0 (last acc))))))
         '()
         lista))

;; Ejercicio 8 – Concatenar cadenas de texto en una lista
(define (concatenar-cadenas lista)
  (foldr string-append "" lista))

;; Ejercicio 9 – Generar lista con el doble de los números mayores que 5
(define (doble-mayores-5 lista)
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) lista)))

;; Ejercicio 10 – Invertir el orden de una lista
(define (invertir-lista lista)
  (foldl (lambda (x acc) (cons x acc)) '() lista))

;; Ejercicio 11 – Crear una función que reciba una función como parámetro
(define (aplicar-funcion f lista)
  (map f lista))

;; Ejercicio 12 – Promedio de los números mayores a 5
(define (promedio-mayores-5 lista)
  (let* ((mayores (filter (lambda (x) (> x 5)) lista))
         (suma    (foldl + 0 mayores)))
    (/ (exact->inexact suma) (length mayores))))


;; Ejecutar e imprimir funciones
(module+ main
  (define (mostrar valor)
    (cond
      [(list? valor)
       (displayln (string-join (map ~a valor) " "))]
      [else (displayln valor)]))

  (mostrar (contar-positivos '(3 -2 7 0 -5 9)))           
  (mostrar (cuadrados-pares '(1 2 3 4 5 6 7 8)))          
  (mostrar (factorial 5))                                 
  (mostrar (cubos '(2 3 4)))                              
  (mostrar (suma-impares '(1 2 3 4 5 6 7)))               
  (mostrar (contiene-negativos? '(5 9 -3 2)))             
  (mostrar (suma-acumulada '(1 2 3 4)))                   
  (mostrar (concatenar-cadenas '("Hola" " " "Mundo")))    
  (mostrar (doble-mayores-5 '(3 6 8 2 10)))               
  (mostrar (invertir-lista '(1 2 3 4)))                   
  (mostrar (aplicar-funcion (lambda (x) (* x x)) '(1 2 3 4))) 
  (mostrar (promedio-mayores-5 '(3 8 10 4 9 2 7)))        
)

