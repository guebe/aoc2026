(import (srfi 1))
(load "../aoc.scm")
(load "input.scm")

(define (solve program waypoints f n)
  (cond ((null? program) n)
        (else (let* ((next (f program))
                     (i (+ 1 (list-index (lambda (x) (eq? x next)) (cdr waypoints)))))
                (solve (delete-first next program) (drop waypoints i) f (+ i n))))))

(define (furthest program)
  (find (lambda (x) (member x program)) '(r v b g y o)))

(display (solve input (circular-list 'r 'o 'y 'g 'b 'v) car 0)) (newline)
(display (solve input (circular-list 'r 'o 'y 'g 'b 'v) furthest 0)) (newline)
