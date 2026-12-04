(import (srfi 1))
(load "../aoc.scm")
(load "input.scm")

(define (refine-one b w)
  (cond ((eq? b '?) w)
        ((eq? w '?) b)
        ((eq? b w) b)
        (else #f)))

; returns a better wildcard or #f if the wildcard does not match
(define (refine barcode wildcard acc)
  (cond ((or (null? wildcard) (null? barcode)) (reverse acc))
        ((refine-one (car barcode) (car wildcard)) => (lambda (x) (refine (cdr barcode) (cdr wildcard) (cons x acc))))
        (else #f)))

(define (try? barcode wildcard)
  (cond ((null? barcode) #t)
        ((refine barcode wildcard '()) => (lambda (x) (try? (drop barcode (length x)) x)))
        (else #f)))

(define (shortest barcode)
  (find (lambda (n) (try? barcode (make-list n '?))) (iota (length barcode) 1)))

(display (apply + (map shortest input)))
(newline)
(display (shortest (apply append input)))
(newline)
