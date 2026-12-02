; generic helpers for advent of code
; code herein are complementary extensions to srfi-1
; same design rules and copyright apply
; (c) EBE

; groups consecutive list elements by predicate into sub-lists while
; order is preserved.
; (group-consecutive '(1 1 1 2 2 a a) equal?) => ((1 1 1) (2 2) (a a))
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

; deletes the first occurrence of x from list while order is preserved.
; (delete-first 4 '(3 4 5 4 1)) => (3 5 4 1)
(define (delete-first x lst)
  (define (loop tail acc)
    (cond ((null? tail) (reverse acc))
          ((equal? x (car tail)) (append (reverse acc) (cdr tail)))
          (else (loop (cdr tail) (cons (car tail) acc)))))
  (loop lst '()))
