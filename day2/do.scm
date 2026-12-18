(import (srfi :1))
(load "input.scm")

(define (run program waypoints n)
  (if (null? program) n
      (let ((k (+ 1 (list-index (lambda (x) (eq? x (car program))) (cdr waypoints)))))
        (run (cdr program) (drop waypoints k) (+ n k)))))

(define (further a b)
  (< (list-index (lambda (x) (eq? x a)) '(r v b g y o))
     (list-index (lambda (x) (eq? x b)) '(r v b g y o))))

(display (run input (circular-list 'r 'o 'y 'g 'b 'v) 0)) (newline)
(display (run (sort further input) (circular-list 'r 'o 'y 'g 'b 'v) 0)) (newline)
