(import (srfi 1))

(define (at region p) (string-ref (vector-ref region (cdr p)) (car p)))
(define (put! region p v) (string-set! (vector-ref region (cdr p)) (car p) v))
(define (++ a b) (cons (+ (car a) (car b)) (+ (cdr a) (cdr b))))

(define (robots region)
  (define result '())
  (do ((y 0 (+ y 1)))
      ((= y (vector-length region)))
    (do ((x 0 (+ x 1)))
        ((= x (string-length (vector-ref region 0))))
        (if (char=? (at region (cons x y)) #\@)
            (set! result (cons (cons x y) result)))))
  result)

(define (neighbors region p)
  (filter (lambda (q) (memv (at region q) '(#\. #\S)))
          (map (lambda (d) (++ d p)) '((1 . 0) (-1 . 0) (0 . 1) (0 . -1)))))

(define (distance! region queue) ; this is a simplified recursive bfs search
  (let* ((entry (car queue))
         (p (car entry))
         (n (cdr entry)))
    (cond ((char=? (at region p) #\S) n)
          (else (put! region p #\*) ; mark visited
                (distance! region (append (cdr queue) (map (lambda (q) (cons q (+ n 1))) (neighbors region p))))))))

(load "input.scm")
(display (apply * (map (lambda (region) (apply + (map (lambda (robot) (distance! region (list (cons robot 0)))) (robots region)))) input)))
(newline)
