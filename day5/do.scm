(import (srfi :1))
(load "../aoc.scm")

(define (APP A)  (lambda (time) (+ (* time 10) A)))
(define (MUL A)  (lambda (time) (* time A)))
(define (DIV A)  (lambda (time) (quotient time A)))
(define (-> A B) (lambda (time) (digits->number (map (lambda (d) (if (= d A) B d)) (number->digits time)))))
(define (OCT)    (lambda (time) (number->octal time)))
(define (BKSP)   (lambda (time) (quotient time 10)))

(define buttons (list (DIV 3) (MUL 5) (MUL 8) (BKSP) (APP 9) (-> 1 9) (APP 2) (OCT) (-> 0 3)))

(define (safety-press button time)
  (let ((time-would-be (button time)))
    (if (< time-would-be 10000) time-would-be time)))

(define (press-all time)
  (delete-duplicates! (map (lambda (button) (safety-press button time)) buttons)))

(define (press-again times)
  (delete-duplicates! (apply append (map press-all times))))

(display (apply + (press-again (press-again (press-all 0))))) (newline)
(display (apply + (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-all 0)))))))))))))) (newline)
