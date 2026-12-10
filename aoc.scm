; generic helpers for advent of code
; code herein are complementary extensions to srfi-1
; same design rules and copyright apply
; 
; (c) EBE

; groups consecutive list elements by predicate into sub-lists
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

; deletes the first occurrence of x from list
; (delete-first 4 '(3 4 5 4 1)) => (3 5 4 1)
(define (delete-first x lst)
  (define (loop tail acc)
    (cond ((null? tail) (reverse acc))
          ((equal? x (car tail)) (append (reverse acc) (cdr tail)))
          (else (loop (cdr tail) (cons (car tail) acc)))))
  (loop lst '()))

(define (grid-ref grid x y)
  (vector-ref (vector-ref grid y) x))

; returns grid contents or default (if out of bounds)
(define (grid-ref/default grid x y default)
  (if (and (>= x 0)
           (>= y 0)
           (< y (vector-length grid)))
      (let ((row (vector-ref grid y)))
        (if (< x (vector-length row))
            (vector-ref row x)
            default))
      default))

(define (grid-set grid x y val)
  (vector-set! (vector-ref grid y) x val))

; fold over grid coordinates using an accumulator
; (kons grid x y acc) is called in row-major order
(define (grid-fold-coordinates kons knil grid)
  (define len-y (vector-length grid))
  (define (loop x y acc)
    (cond ((= y len-y) acc)
          ((= x (vector-length (vector-ref grid y))) (loop 0 (+ y 1) acc))
          (else (loop (+ x 1) y (kons grid x y acc)))))
  (loop 0 0 knil))

; Calls proc for every coordinate in the grid
; (proc grid x y) is called in row-major order
(define (grid-for-each-coordinates proc grid)
  (define len-y (vector-length grid))
  (define (loop x y)
    (cond ((= y len-y) grid)
          ((= x (vector-length (vector-ref grid y))) (loop 0 (+ y 1)))
          (else (proc grid x y) (loop (+ x 1) y))))
  (loop 0 0))

; returns padding length needed to make m a multiple of n
; returned value is in range [0 .. n-1]
(define (padding-length m n) (modulo (- m) n))

; creates an association list containing pairs of elements and counts
(define (frequencies lst)
  (define (loop tail acc)
    (cond ((null? tail) acc)
          ((assoc (car tail) acc) => (lambda (x) (set-cdr! x (+ 1 (cdr x)))
                                                 (loop (cdr tail) acc)))
          (else (loop (cdr tail) (cons (cons (car tail) 1) acc)))))
  (loop lst '()))

; converts a list of digits to a number
; (digits->number '(1 2 3)) => 123
(define (digits->number digits)
  (fold (lambda (d n) (+ d (* n 10))) 0 digits))

; converts a number to a list of digits
; (number->digits 123) => '(1 2 3)
(define (number->digits number)
  (cond ((zero? number) (list 0))
        (else (reverse (unfold (lambda (x) (= x 0))
                               (lambda (x) (remainder x 10))
                               (lambda (x) (quotient x 10))
                               number)))))

; convert a decimal number to a octal number
; (number->octal 493) => 755
(define (number->octal number)
  (cond ((zero? number) 0)
        ((zero? (quotient number 8)) number)
        (else
          (let ((q (quotient number 8))
                (r (remainder number 8)))
            (+ (* 10 (number->octal q)) r)))))

; prepends every element of lst to every list in seq (list of lists containing accumulated button presses)
; because of this inner iteration we create a new list which is concatenated-away finally
(define (extend seq lst)
  (apply append
         (map (lambda (s)
                (map (lambda (btn) (cons btn s)) lst))
              seq)))

; duplications are allowed
(define (combinations L n)
  (if (= n 0)
      '(()) ; our starting sequence is one empty button press sequence
      (extend (combinations L (- n 1)) L)))

