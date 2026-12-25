(import (srfi :1))

; converts a list of digits to a number
; (digits->number '(1 2 3)) => 123
(define (digits->number digits) (fold (lambda (d n) (+ d (* n 10))) 0 digits))

; converts a number to a list of digits
; (number->digits 123) => '(1 2 3)
(define (number->digits number)
  (cond ((zero? number) (list 0))
        (else (reverse (unfold (lambda (x) (= x 0))
                               (lambda (x) (remainder x 10))
                               (lambda (x) (quotient x 10))
                               number)))))

; convert a decimal number to a octal number
; (number->octal 493) => 755
(define (number->octal number)
  (cond ((zero? number) 0)
        ((zero? (quotient number 8)) number)
        (else
          (let ((q (quotient number 8))
                (r (remainder number 8)))
            (+ (* 10 (number->octal q)) r)))))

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
  (delete-duplicates! (append-map press-all times)))

(display (list (apply + (press-again (press-again (press-all 0))))
               (apply + (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-again (press-all 0))))))))))))))) (newline)
