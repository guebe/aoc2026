(load "input.scm")

; find all squares brute-force
(define (count-squares grid x y)
  (define cnt 0)
  (do ((dx 1 (+ dx 1)))
      ((= dx (min (- (vector-length grid) x) (- (vector-length grid) y))))
      (when (and (eq? (grid-ref grid (+ x dx) y) #\#)
                 (eq? (grid-ref grid (+ x dx) (+ y dx)) #\#)
                 (eq? (grid-ref grid x (+ y dx)) #\#))
            (set! cnt (+ cnt 1))))
  cnt)

; find all rotated-squares brute-force
; the ranges for dx and dy are derived by access to the rotated squares:
; X: [(x - dy)..(x + dx)] => dy <= x,                        dx <= grid-length - 1 - x
; Y: [0..(y + dy + dx)]   => dy <= grid-length - 1 - y - dx, dx <= grid-length - 1 - y - dy
; now we have to add 1 to make the stop condition
(define (count-squares-rotated grid x y)
  (define cnt 0)
  (do ((dx 1 (+ dx 1)))
      ((= dx (min (- (vector-length grid) x) (- (vector-length grid) y))))
    (do ((dy 0 (+ dy 1)))
        ((= dy (min (- (vector-length grid) y dx) (+ x 1))))
        (when (and (eq? (grid-ref grid (+ x dx) (+ y dy)) #\#)
                   (eq? (grid-ref grid (+ x dx (- dy)) (+ y dy dx)) #\#)
                   (eq? (grid-ref grid (- x dy) (+ y dx)) #\#))
              (set! cnt (+ cnt 1)))))
  cnt)

(define (corners grid f)
  (define result 0)
  (do ((y 0 (+ y 1)))
      ((= y (vector-length grid)))
    (do ((x 0 (+ x 1)))
        ((= x (vector-length grid)))
        (when (eq? (grid-ref grid x y) #\#)
              (set! result (+ result (f grid x y))))))
  result)

(define (grid-ref grid x y) (string-ref (vector-ref grid y) x))
(display (list (corners input count-squares) (corners input count-squares-rotated))) (newline)
