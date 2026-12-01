(import (srfi 95)
        (srfi 1))

(define example '(57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76 43 43 76))

(define (my-partition lst)
  (define (loop rest current result)
    (cond ((null? rest) (cons current result))
          ((not (= (car current) (car rest))) (loop (cdr rest) (list (car rest)) (cons current result)))
          (else (loop (cdr rest) (cons (car rest) current) result))))
  (loop (cdr lst) (list (car lst)) '()))

(define (solve in sort-pred)
  (apply * (map car (take (sort (my-partition (sort in >)) sort-pred) 3))))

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

