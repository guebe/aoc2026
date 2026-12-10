(import (srfi 1))

(define (M region p) (string-ref (vector-ref region (cdr p)) (car p)))
(define (S! region p v) (string-set! (vector-ref region (cdr p)) (car p) v))
(define (P x y) (cons x y))
(define (Y region) (vector-length region))
(define (X region) (string-length (vector-ref region 0)))
(define (P+ a b) (cons (+ (car a) (car b)) (+ (cdr a) (cdr b))))

(define (robots region)
  (define result '())
  (do ((y 0 (+ y 1)))
      ((= y (Y region)))
    (do ((x 0 (+ x 1)))
        ((= x (X region)))
        (if (char=? (M region (P x y)) #\@)
            (set! result (cons (P x y) result)))))
  result)

(define (neighbors region p)
  (filter (lambda (q) (let ((c (M region q))) (or (char=? c #\.) (char=? c #\S))))
          (map (lambda (d) (P+ d p)) '((1 . 0) (-1 . 0) (0 . 1) (0 . -1)))))

(define (distance-shelter! region queue) ; this is a simplified recursive bfs search
  (let* ((entry (car queue))
         (p (car entry))
         (n (cdr entry)))
    (cond ((char=? (M region p) #\S) n)
          (else (S! region p #\*) ; mark visited
                (distance-shelter! region (append (cdr queue) (map (lambda (q) (cons q (+ n 1))) (neighbors region p))))))))

(load "input.scm")
(display (apply * (map (lambda (region) (apply + (map (lambda (r) (distance-shelter! region (list (cons r 0)))) (robots region)))) input)))
(newline)
