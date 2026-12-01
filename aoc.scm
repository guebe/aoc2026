; generic helpers for aoc
; (c) EBE

; groups consecutive list elements by predicate into sub-lists while the
; original order remains, O(n)
; (group-consecutive '(1 1 1 2 2 a a) equal?) -> ((1 1 1) (2 2) (a a))
(define (group-consecutive lst pred)
  (define (loop rest current result)
    (cond ((null? rest) (reverse (cons current result)))
          ((pred (car current) (car rest)) (loop (cdr rest) (cons (car rest) current) result))
          (else (loop (cdr rest) (list (car rest)) (cons current result)))))
  (if (null? lst)
      '()
      (loop (cdr lst) (list (car lst)) '())))

