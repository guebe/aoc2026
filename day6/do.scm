; grid:  o r n .  neighbors:  2 3 3 2  coordinates:  1 2 x
;        d O R .              3 4 4 3                2
;        e D . .              . . . .                y
;
; this algorithm builds up a 2d array recursively from neighbor relations:
; ----- row1 ------->
; |---- row2 ------->
; c c ...
; o o .    first we process row1 and col1
; l l .    we determine the coordinates from the number of neighbors solely
; 1 2      after removing row1 and col1 from the input the next iteration
; | |      can work exactly the same until there is no more
; v v
(import (srfi :1)
        (srfi :25)
        (srfi :69))

(define (make-lights lst) ; adds the missing 'backlinks' to the original input
  (let ((L (alist->hash-table lst)))
    (for-each (lambda (l) (for-each (lambda (k) (hash-table-update!/default L k (lambda (v) (cons (car l) v)) '())) (cdr l))) lst) L))

(define (get-row-or-col o r acc) ; gets the row or col recursively using number of neighbors
  (let* ((possible (delete o (hash-table-ref lights r)))
         (n (if (<= (length (hash-table-ref lights (car possible))) 3) (car possible) (cadr possible))))
    (cond ((= (length (hash-table-ref lights n)) 2) (reverse (cons n acc)))
          (else (get-row-or-col r n (cons n acc))))))

(define (get-O d o r) (car (delete o (lset-intersection = (hash-table-ref lights d) (hash-table-ref lights r)))))

(define (array-insert! lst x y fx fy) ; inserts a whole row or col into the array
  (cond ((null? lst) #f)
        (else (begin (array-set! grid x y (car lst))
                     (array-insert! (cdr lst) (fx x) (fy y) fx fy)))))

(define (array-process!) ; determine result for part-2
  (do ((y (array-start grid 0) (+ y 1)))
      ((= y (array-end grid 0)))
    (do ((x (array-start grid 1) (+ x 1)))
        ((= x (array-end grid 1)))
        (when (= (array-ref grid x y) 2026) (set! cord (cons (+ x 19) (+ y 25)))))))

(define (build-array! d o r x y) ; builds the array recursively one row and one col at a time
  (let* ((n (get-row-or-col o r '()))
         (e (get-row-or-col o d '())))
    (array-insert! (cons o (cons r n)) x y add1 values) ; values is used as identity
    (array-insert! (cons d e) x (+ y 1) values add1)
    (cond ((= (length n) 1) #f)
          (else (let* ((O (get-O d o r))
                       (R (get-O O r (car n)))
                       (D (get-O (car e) d O))
                       (keys-delete (append e n (list d o r))))
                  (for-each (lambda (k) (hash-table-delete! lights k)) keys-delete)
                  (for-each (lambda (k) (hash-table-update! lights k (lambda (v) (lset-difference = v keys-delete)))) (hash-table-keys lights))
                  (build-array! D O R (+ x 1) (+ y 1)))))))

(load "input.scm")
(define lights (make-lights input))
(define grid (make-array (shape 1 42 1 42)))
(define cord '())
(build-array! 1356 1112 932 1 1) ; there are 8 possibilities for the origin - this is the one where the deltas to the given points is valid - determined by informed-guessing to keep the code as simple as possible
(array-process!)
(display (list (array-ref grid 21 21)
	       (string-append (number->string (car cord)) "," (number->string (cdr cord))))) (newline)
