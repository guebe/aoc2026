(import (srfi :1))
(load "input.scm")

; returns a better wildcard or #f if the wildcard does not match
(define (refine b w)
  (cond ((eq? b '?) w)
        ((eq? w '?) b)
        ((eq? b w) b)
        (else #f)))

(define (try? barcode wildcard acc)
  (cond ((null? barcode) #t)
        ((null? wildcard) (try? barcode (reverse acc) '()))
        ((refine (car barcode) (car wildcard)) => (lambda (x) (try? (cdr barcode) (cdr wildcard) (cons x acc))))
        (else #f)))

(define (shortest barcode)
  (find (lambda (n) (try? barcode (make-list n '?) '())) (iota (length barcode) 1)))

(display (apply + (map shortest input))) (newline)
(display (shortest (apply append input))) (newline)
