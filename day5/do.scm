(import (srfi :1))
(load "../aoc.scm")

(define (APP A)  (lambda (x) (+ (* x 10) A)))
(define (MUL A)  (lambda (x) (* x A)))
(define (DIV A)  (lambda (x) (quotient x A)))
(define (-> A B) (lambda (x) (digits->number (map (lambda (d) (if (= d A) B d)) (number->digits x)))))
(define (OCT)    (lambda (x) (number->octal x)))
(define (BKSP)   (lambda (x) (quotient x 10)))

(define buttons (list (DIV 3) (MUL 5) (MUL 8) (BKSP) (APP 9) (-> 1 9) (APP 2) (OCT) (-> 0 3)))

(define (safety-press button n)
  (let ((n-would-be (button n)))
    (if (< n-would-be 10000) n-would-be n)))

(define (solve-1 n)
  (delete-duplicates (map (lambda (b) (safety-press b n)) buttons)))

(define (solve-2 lst)
  (delete-duplicates (apply append (map solve-1 lst))))

(display (apply + (solve-2 (solve-2 (solve-1 0))))) (newline)
(display (apply + (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-1 0))))))))))))))) (newline)
