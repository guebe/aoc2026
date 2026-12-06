; grid:  o r n .  neighbors:  2 3 3 2  coordinates:  1 2 x
;        d O R .              3 4 4 3                2
;        e D . .              . . . .                y
(import (srfi :1)
        (srfi :25)
        (srfi :69))

(define (make-lights lst) ; adds the missing 'backlinks' to the original input
  (let ((L (alist->hash-table lst)))
    (for-each (lambda (l) (for-each (lambda (k) (hash-table-update!/default L k (lambda (v) (cons (car l) v)) '())) (cdr l))) lst) L))

; determine the lights of the outer ring (less than 4 neighbors) and removes
; them, update the remaining lights to remove the now deleted neighbors
(define (remove-outer-shell!)
  (let ((keys-del (filter (lambda (key) (< (length (hash-table-ref lights key)) 4)) (hash-table-keys lights))))
    (for-each (lambda (del) (hash-table-delete! lights del)) keys-del)
    (for-each (lambda (key) (hash-table-update! lights key (lambda (value) (lset-difference = value keys-del)))) (hash-table-keys lights))))

(define (get-row-or-col o r acc) ; gets the row or col recursively using number of neighbors
  (let* ((possible (delete o (hash-table-ref lights r)))
         (n (if (<= (length (hash-table-ref lights (car possible))) 3) (car possible) (cadr possible))))
    (cond ((= (length (hash-table-ref lights n)) 2) (reverse (cons n acc)))
          (else (get-row-or-col r n (cons n acc))))))

(define (get-O d o r) (car (delete o (lset-intersection = (hash-table-ref lights d) (hash-table-ref lights r)))))
(define (display-space n) (if (> n 0) (begin (display " ") (display-space (- n 1)))))
(define (display-align-number x n) (display-space (- n (string-length (number->string x)))) (display x))

(define (array-insert! lst x y fx fy)
  (cond ((null? lst) #f)
        (else (begin (array-set! grid x y (car lst))
                     (array-insert! (cdr lst) (fx x) (fy y) fx fy)))))

(define (array-process! print)
  (do ((y (array-start grid 0) (+ y 1)))
      ((= y (array-end grid 0)))
    (do ((x (array-start grid 1) (+ x 1)))
        ((= x (array-end grid 1)))
        (if print (display-align-number (array-ref grid x y) 5))
        (if (= (array-ref grid x y) 2026) (set! cord (cons (+ x 19) (+ y 25)))))
    (if print (newline))))

(define (build-array! d o r x y) ; builds the array recursively
  (let* ((n (get-row-or-col o r '()))
         (e (get-row-or-col o d '())))
    (array-insert! (cons o (cons r n)) x y add1 values)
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
(define lights (make-lights input)) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (display (caar (hash-table->alist lights))) (newline)
(define lights (make-lights input)) (define grid (make-array (shape 1 42 1 42))) (build-array! 1356 1112 932 1 1) (define cord '()) (array-process! #f) (display (car cord)) (display ",") (display (cdr cord)) (newline)
