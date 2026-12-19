(import (srfi :1))
(load "../aoc.scm")
(load "input.scm")

(display (map (lambda (pred?) (apply * (map car (take (sort (lambda (a b) (pred? (cdr a) (cdr b))) (frequencies (sort < input))) 3)))) (list > <))) (newline)
