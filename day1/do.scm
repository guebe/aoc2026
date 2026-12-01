(import (srfi 95)
        (srfi 1))

(load "../aoc.scm")

(define example '(57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76))

(define (solve in sort-pred)
  (apply * (map car (take (sort (group-consecutive (sort in >) =) sort-pred) 3))))

(define (part1 in)
  (solve in (lambda (a b) (> (length a) (length b)))))

(define (part2 in)
  (solve in (lambda (a b) (< (length a) (length b)))))

(load "input.scm")

(display (part1 example))
(newline)
(display (part1 input))
(newline)
(display (part2 example))
(newline)
(display (part2 input))
(newline)
