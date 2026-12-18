(import (srfi :1))
(load "../aoc.scm")
(load "input.scm")

(define (solve in sort-pred)
  (apply * (map car (take (sort sort-pred (frequencies (sort < in))) 3))))

(display (solve input (lambda (a b) (> (cdr a) (cdr b))))) (newline)
(display (solve input (lambda (a b) (< (cdr a) (cdr b))))) (newline)
