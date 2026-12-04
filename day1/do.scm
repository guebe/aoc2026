(import (srfi 95)
        (srfi 1))
(load "../aoc.scm")
(load "input.scm")

(define (solve in sort-pred)
  (apply * (map car (take (sort (frequencies in) sort-pred) 3))))

(display (solve input (lambda (a b) (> (cdr a) (cdr b))))) (newline)
(display (solve input (lambda (a b) (< (cdr a) (cdr b))))) (newline)
