(import (srfi :1))
(load "input.scm")

(define (frequencies xs . eql?)
  (if (null? xs) xs
    (let loop ((xs (cdr xs)) (prev (car xs)) (k 1) (result '()))
      (cond ((null? xs) (reverse (cons (cons prev k) result)))
            (((if (pair? eql?) (car eql?) equal?) (car xs) prev) (loop (cdr xs) prev (+ k 1) result))
            (else (loop (cdr xs) (car xs) 1 (cons (cons prev k) result)))))))

(display (map (lambda (pred?) (apply * (map car (take (sort (lambda (a b) (pred? (cdr a) (cdr b))) (frequencies (sort < input))) 3)))) (list > <))) (newline)
