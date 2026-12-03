(import (srfi 1)
	(srfi 95))
(load "../aoc.scm")
(load "input.scm")
(define example #(
#(\# \. \. \. \#)
#(\. \. \. \. \.)
#(\. \. \. \. \.)
#(\. \. \. \. \.)
#(\# \. \. \. \#)
))

(define (grid-ref grid x y)
  (vector-ref (vector-ref grid y) x))

(define (grid-ref/default grid x y default)
  (if (and (>= x 0)
           (>= y 0)
           (< y (vector-length grid)))
      (let ((row (vector-ref grid y)))
        (if (< x (vector-length row))
            (vector-ref row x)
            default))
      default))

(define (display-grid grid x y)
  (if (= x 0) (newline))
  (display (grid-ref grid x y)))

(define (walk-subgrid grid x y i len cnt)
  (cond ((>= i len) cnt)
	(else
	  (if (and (eqv? (grid-ref grid (+ x i) y) '\#)
	           (eqv? (grid-ref grid (+ x i) (+ y i)) '\#)
	           (eqv? (grid-ref grid x (+ y i)) '\#))
	      (begin
	        ;(display "match")
	        ;(display (list x y i))
	        ;(newline)
	        (walk-subgrid grid x y (+ i 1) len (+ cnt 1)))
	      (begin
	        ;(display "nomatch ")
	        ;(display (list x y i))
	        ;(newline)
	        (walk-subgrid grid x y (+ i 1) len cnt))))))

(define (walk-subgrid-2 grid x y i j len cnt)
  (cond ((and (>= i len) (>= j x)) cnt)
	((>= i len) (walk-subgrid-2 grid x y 1 (+ j 1) len cnt))
	(else
	  (let* ((x2 (+ x i))
	 	 (y2 (+ y j))
	 	 (x3 (- x2 j))
	 	 (y3 (+ y2 i))
	 	 (x4 (- x3 i))
	 	 (y4 (- y3 j)))
	  (if (and (eqv? (grid-ref/default grid x2 y2 '\.) '\#)
	           (eqv? (grid-ref/default grid x3 y3 '\.) '\#)
	           (eqv? (grid-ref/default grid x4 y4 '\.) '\#))
	      (begin
	        (walk-subgrid-2 grid x y (+ i 1) j len (+ cnt 1)))
	      (begin
	        (walk-subgrid-2 grid x y (+ i 1) j len cnt)))))))

(define (walk grid len x y cnt)
  (cond ((and (>= (+ 1 x) len) (>= (+ 2 y) len)) cnt)
	((= x len) (walk grid len 0 (+ y 1) cnt))
	(else
	  (begin
	    (if (eqv? (grid-ref grid x y) '\#)
	        (begin 
	            (walk grid len (+ x 1) y (+ cnt (walk-subgrid-2 grid x y 1 0 (min (- len x) (- len y)) 0))))
	    (walk grid len (+ x 1) y cnt))))))

(define (solve in)
  (walk in (vector-length (vector-ref in 0)) 0 0 0))

;(display (solve example))
;(newline)
(display (solve input))
(newline)
