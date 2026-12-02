(import (srfi 1))
(load "../aoc.scm")
(load "input.scm")
(define waypoints (circular-list 'r 'o 'y 'g 'b 'v))
(define example '(r y b r y b))

(define (furthest program waypoints)
  (let ((furthest-waypoints (cons (car waypoints) (reverse (take (cdr waypoints) 5)))))
    (find (lambda (x) (member x program)) furthest-waypoints)))

(define (solve program waypoints distance)
  (if (null? program)
      distance
      (let* ((next (furthest program waypoints))
             (not-waypoint? (lambda (x) (not (eqv? x next)))))
        (solve (delete-first next program)
               (drop-while not-waypoint? (cdr waypoints))
               (+ (length (take-while not-waypoint? (cdr waypoints))) 1 distance)))))

(display (solve example waypoints 0))
(newline)
(display (solve input waypoints 0))
(newline)
