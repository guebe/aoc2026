(import (srfi 1)
        (srfi 95))
(load "../aoc.scm")
(load "input.scm")
(define waypoints (circular-list 'r 'o 'y 'g 'b 'v))
(define example '(o b b v b))

(define (solve program waypoints distance)
  (if (null? program)
      distance
      (let ((not-waypoint? (lambda (x) (not (eqv? x (car program))))))
        (solve (cdr program)
               (drop-while not-waypoint? (cdr waypoints))
               (+ (length (take-while not-waypoint? (cdr waypoints))) 1 distance)))))

(display (solve example waypoints 0))
(newline)
(display (solve input waypoints 0))
(newline)
