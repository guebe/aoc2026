(import (srfi :1)
        (srfi :69))

(define (make-lights lst) ; creates the missing 'backlinks' to the original input
  (let ((lights (alist->hash-table lst)))
    (for-each (lambda (in) (for-each (lambda (key) (hash-table-update!/default lights key (lambda (value) (cons (car in) value)) '())) (cdr in))) lst)
    lights))

(define (display-lights l) (display (hash-table->alist l)))
(define (display-light l k) (display k) (display ": ")(display  (hash-table-ref l k)))
(define (display-len-lights l) (display (length (hash-table->alist l))))

(load "input.scm")
(define all-lights (make-lights input))

(define (get-line-rec x o acc c)
  (let* ((xx (delete o (hash-table-ref all-lights x))))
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

(get-line 1112 932 1)
