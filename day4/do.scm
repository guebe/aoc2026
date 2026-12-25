(import (srfi :1))
(load "input.scm")

; returns a better wildcard or #f if the wildcard does not match
(define (refine barcode wildcard)
  (cond ((eq? barcode '?) wildcard)
        ((eq? wildcard '?) barcode)
        ((eq? barcode wildcard) barcode)
        (else #f)))

(define (try? barcode wildcard acc)
  (cond ((null? barcode) #t)
        ((null? wildcard) (try? barcode (reverse acc) '()))
        ((refine (car barcode) (car wildcard)) => (lambda (x) (try? (cdr barcode) (cdr wildcard) (cons x acc))))
        (else #f)))

(define (shortest barcode)
  (find (lambda (n) (try? barcode (make-list n '?) '())) (iota (length barcode) 1)))

(display (list (apply + (map shortest input))
               (shortest (apply append input)))) (newline)
