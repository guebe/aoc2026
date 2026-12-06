(import (srfi :1)
        (srfi :69))

; determine the lights of the outer ring (less than 4 neighbors) and removes
; them; update the remaining lights to remove the now deleted neighbors
(define (remove-outer-shell!)
  (let ((keys-del (filter (lambda (key) (< (length (hash-table-ref lights key)) 4)) (hash-table-keys lights))))
    (for-each (lambda (del) (hash-table-delete! lights del)) keys-del)
    (for-each (lambda (key) (hash-table-update! lights key (lambda (value) (lset-difference = value keys-del)))) (hash-table-keys lights))))

(define (make-lights lst) ; creates the missing 'backlinks' to the original input
  (let ((lights (alist->hash-table lst)))
    (for-each (lambda (in) (for-each (lambda (key) (hash-table-update!/default lights key (lambda (value) (cons (car in) value)) '())) (cdr in))) lst)
    lights))

(define (display-lights) (display (hash-table->alist lights)))
(define (display-len-lights) (display (length (hash-table->alist lights))))

;(define input '((7 8) (6 9 8) (1 4 6) (5 7 6 2) (9 2 4) (3 1) (8 3)))
(load "input.scm")
(define lights (make-lights input))
(remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (display-lights) (newline)
