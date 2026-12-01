; generic helpers for aoc
; (c) EBE

; groups consecutive list elements by predicate into sub-lists while
; order is preserved.
; implementation is tail-recursive. time and space complexity: O(n)
; (group-consecutive '(1 1 1 2 2 a a) equal?) -> ((1 1 1) (2 2) (a a))
(define (group-consecutive lst pred)
  (define (loop rest current result)
    (cond ((null? rest) ; current group ends because list ends
           (reverse (cons (reverse current) result)))
          ((pred (car current) (car rest)) ; current group continues
           (loop (cdr rest) (cons (car rest) current) result))
          (else ; current group ends because predicate failed
           (loop (cdr rest) (list (car rest)) (cons (reverse current) result)))))
  (if (null? lst)
      '()
      (loop (cdr lst) (list (car lst)) '())))
