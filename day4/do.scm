(import (srfi 1))
(load "input.scm")

(define (barcode-or-inner x)
  (let ((b (car x))
        (w (cadr x)))
    (cond ((eqv? b '?) w)
          ((eqv? w '?) b)
          ((eqv? b w) b)
          (else 'oh-no-no-no-no))))

; idea is to define a binary operation on a barcode and a wildcard
; result is a refined (more specialized) wildcard or #f (if the wildcard does not match)
(define (barcode-or barcode wildcard)
  ;(display barcode)
  ;(display " ---- ")
  ;(display wildcard)
  ;(newline)
  (let ((new-wildcard (map barcode-or-inner (zip barcode wildcard))))
    (if (member 'oh-no-no-no-no new-wildcard)
        #f
        new-wildcard)))

(define (get-rest barcode n)
  (let ((x (modulo (length barcode) n)))
    (if (= x 0)
      x
      (- n x))))

(define (barcode-iter barcode n)
  (barcode-iter-helper (append barcode (make-list (get-rest barcode n) '?)) n (make-list n '?)))

(define (barcode-iter-helper barcode n wildcard)
  (cond ((null? barcode) #t)
        ((barcode-or barcode wildcard) => (lambda (x) (barcode-iter-helper (drop barcode n) n x)))
        (else #f)))

(define (barcode-dist barcode)
  (find (lambda (x) (barcode-iter barcode x)) (drop (iota (+ 1 (length barcode))) 1)))

(display (apply + (map barcode-dist '(
(r g b r g b r g b r)
(? r v) 
(o ? ? v ? ? ? y) 
(? ? b g ? v ? ?) 
(? ? b ? ? ? ? ?) 
(? ? ?) 
))))
(newline)
(display (apply + (map barcode-dist input)))
(newline)
(display (barcode-dist '(
r r o ? ? 
? g 
? g ? ? ? 
? ? r ? ? ? ? ? 
? ? g ? 
? ? 
y y ? v ? o 
? ? ? v 
b ? g ? ? 
? y ? ? v ? o r 
? ? ? ? r ? o 
? ? 
? ? ? ? ? 
? r ? ? v ? r 
)))
(newline)
(display (barcode-dist (apply append input)))
(newline)


