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

(define (display-lights l) (display (hash-table->alist l)))
(define (display-light l k) (display k) (display ": ")(display  (hash-table-ref l k)))
(define (display-len-lights l) (display (length (hash-table->alist l))))

;(define input '((7 8) (6 9 8) (1 4 6) (5 7 6 2) (9 2 4) (3 1) (8 3)))
(load "input.scm")
(define lights (make-lights input))
(define all-lights (make-lights input))
(display-light all-lights 156)(newline)
(display-light all-lights 1453)(newline)
(display-light all-lights 204)(newline)
(display-light all-lights 1356)(newline)
(remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (remove-outer-shell!) (display-lights lights) (newline)

(define (get-line-rec x o acc c)
  (let* ((xx (delete o (hash-table-ref all-lights x))))
    ;(display xx) (newline)
    ;(display-lights all-lights) (newline)
    (let* (
         (a (car xx))
         (b (cadr xx))
         (a-len (length (hash-table-ref all-lights a)))
         (b-len (length (hash-table-ref all-lights b)))
         (n (if (< a-len b-len) a b))
         (n-len (min a-len b-len)))
    (cond ((= c 39) (reverse (cons n acc)))
          (else (get-line-rec n x (cons n acc) (+ c 1)))))))

(define (align x)
  (if (> x 0)
      (begin (display " ")
             (align (- x 1)))))

(define (display-col x)
  (let* ((str (number->string x))
         (len (string-length str)))
    (align (- 5 len))(display str) ))

(define (display-r R)
  (for-each display-col R))

(define (get-line o r c)
  (let* ((R (cons o (cons r (get-line-rec r o '() 1)))))
    (display-r R) (newline)
    (cond ((= c 40) #f)
          (else
            (let* ((o2 (car (delete r (hash-table-ref all-lights o))))
                   (r2 (car (delete o (lset-intersection = (hash-table-ref all-lights r) (hash-table-ref all-lights o2))))))
              (for-each (lambda (k) (hash-table-delete! all-lights k)) R)
              (for-each (lambda (k) (hash-table-update! all-lights k (lambda (v) (lset-difference = v R)))) (hash-table-keys all-lights))
              (get-line o2 r2 (+ c 1)))))))

(get-line 1112 1356 1)
