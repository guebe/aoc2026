(import (srfi 1))
(load "../aoc.scm")
(load "input.scm")

(define (refine-one b w)
  (cond ((eq? b '?) w)
        ((eq? w '?) b)
        ((eq? b w) b)
        (else #f)))

; idea is to define a binary operation on a barcode and a wildcard
; result is a refined (more specialized) wildcard or #f (if the wildcard does not match)
(define (refine barcode wildcard)
  (let ((x (map refine-one barcode wildcard)))
    (if (memq #f x) #f x)))

(define (barcode-iter barcode n)
  (barcode-iter-helper (append barcode (make-list (padding-length (length barcode) n) '?)) n (make-list n '?)))

(define (barcode-iter-helper barcode n wildcard)
  (cond ((null? barcode) #t)
        ((refine barcode wildcard) => (lambda (x) (barcode-iter-helper (drop barcode n) n x)))
        (else #f)))

(define (barcode-dist barcode)
  (find (lambda (n) (barcode-iter barcode n)) (iota (length barcode) 1)))

(display (apply + (map barcode-dist input)))
(newline)
(display (barcode-dist (apply append input)))
(newline)
