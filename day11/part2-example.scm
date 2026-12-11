; the algorithm was developed solving a few last lines of the example manually
; read from bottom to top:
;
; 2380 = acc + 1 => acc = 2379 if acc > 2380 else 2380 LEFT Contradiction, RIGHT OK (2380)
; 2381 = acc + 1 => acc = 2380 if acc > 2380 else 2381 LEFT Contradiction, RIGHT Contradiction
; 2384 = acc + 1 => acc = 2383 if acc > 2380 else 2384 LEFT OK (2383), RIGHT Contradiction
; 2385 = acc + 1 => acc = 2384 if acc > 2380 else 2385 LEFT OK (2384), RIGHT Contradiction
; 2384 = 4765 - acc => acc = 2381 if acc < 2382 else 2384 LEFT OK, RIGHT OK (2381 2384)
; 2385 = 4765 - acc => acc = 2380 if acc < 2382 else 2385 LEFT OK, RIGHT OK (2380 2385)
; 2384 = acc + -1 => acc = 2385 if acc < 2384 else acc = 2384 LEFT Contradiction, RIGHT OK (2384)
; 2385 = acc + -1 => acc = 2386 if acc < 2384 else acc = 2385 LEFT Contradiction, RIGHT OK (2385)
; 2385 = 4769 - acc => acc = 2384 if acc < 2385 else acc = 2385 LEFT OK, RIGHT OK (2384 2385)
; 2026 = acc + -359 => acc = 2386 (2385)
; (2026)

(import (srfi 1))

; the following forms are supported by these functions (notice the swapped arguments):
; acc = acc-in + int => acc-in = acc - int  => (modify op+ int)
; acc = int - acc-in => acc-in = int - acc  => (modify op- int)
(define (op+ acc int) (- acc int))
(define (op- acc int) (- int acc))
(define (accumulate acc op int) (map (lambda (x) (op x int)) acc))

; the following forms are supported by this function:
; acc = acc + int if acc > limit  => (if-modify op+ int > limit)
; acc = int - acc if acc > limit  => (if-modify op- int > limit)
; acc = acc + int if acc < limit  => (if-modify op+ int < limit)
; acc = int - acc if acc < limit  => (if-modify op- int < limit)
(define (accumulate-if acc op int cmp limit)
  (let ((if-values (map (lambda (x) (op x int)) acc))
	(else-values acc))
    (append (filter (lambda (x) (cmp x limit)) if-values)
            (filter (lambda (x) (not (cmp x limit))) else-values))))

; the input was reversed using tac; then converted to scheme code using the following
; regular expressions
; s/acc = acc + \([-0-9]\+\)$/(accumulate acc op+ \1)
; s/acc = \([-0-9]\+\) - acc$/(accumulate acc op- \1)
; s/acc = acc + \([-0-9]\+\) if acc \([<>]\) \([-0-9]\+\)$/(accumulate-if acc op+ \1 \2 \3)
; s/acc = \([-0-9]\+\) - acc if acc \([<>]\) \([-0-9]\+\)$/(accumulate-if acc op- \1 \2 \3)
(define acc (list 2026))
(set! acc (accumulate acc op+ -359))
(set! acc (accumulate-if acc op- 4769 < 2385))
(set! acc (accumulate-if acc op+ -1 < 2384))
(set! acc (accumulate-if acc op- 4765 < 2382))
(set! acc (accumulate-if acc op+ 1 > 2380))
(set! acc (accumulate-if acc op- 4773 > 2385))
(set! acc (accumulate acc op- 3937))
(set! acc (accumulate-if acc op+ -8 > 1554))
(set! acc (accumulate acc op+ 513))
(set! acc (accumulate-if acc op- 2109 > 1055))
(set! acc (accumulate acc op- 1538))
(set! acc (accumulate-if acc op+ 48 < 460))
(display acc) (newline)
(display (length acc)) (newline)
