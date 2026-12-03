(import (srfi 1)
	(srfi 95))
;(load "../aoc.scm")
(load "input.scm")
(define example #(
#(\# \. \. \. \#)
#(\. \. \. \. \.)
#(\. \. \. \. \.)
#(\. \. \. \. \.)
#(\# \. \. \. \#)
))

(define example #(
#(\# \# \. \. \#)
#(\. \. \. \. \.)
#(\. \. \. \. \.)
#(\. \# \. \. \#)
#(\# \. \. \. \#)
))

(define example #(
#(\# \# \. \. \#)
#(\. \. \. \. \.)
#(\. \. \. \. \.)
#(\. \# \. \# \#)
#(\# \. \. \# \#)
))

(define (grid-ref grid x y)
  (vector-ref (vector-ref grid y) x))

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

(define (walk grid len x y cnt)
  (cond ((and (>= (+ 1 x) len) (>= (+ 2 y) len)) cnt)
	((= x len) (walk grid len 0 (+ y 1) cnt))
	(else
	  (begin
	    (if (eqv? (grid-ref grid x y) '\#)
	        (begin 
	            (walk grid len (+ x 1) y (+ cnt (walk-subgrid grid x y 1 (min (- len x) (- len y)) 0))))
	    (walk grid len (+ x 1) y cnt))))))

(define (solve in)
  (walk in (vector-length (vector-ref in 0)) 0 0 0))

;(display (solve example))
;(newline)
(display (solve input))
(newline)
