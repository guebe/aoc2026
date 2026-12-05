(import (srfi :1))

(define (digits->number digits)
  (fold (lambda (d acc) (+ (* acc 10) d)) 0 digits))

(define (number->digits number)
  (let ((res (reverse (unfold (lambda (x) (= x 0))
          (lambda (x) (remainder x 10))
          (lambda (x) (quotient x 10))
          number))))
    (if (null? res) (list 0) res)))

(define (number->octal number)
  (cond ((zero? number) 0)
        ((zero? (quotient number 8)) number)
        (else
          (let ((q (quotient number 8))
                (r (remainder number 8)))
            (+ (* 10 (number->octal q)) r)))))

(define (APP A)
  (lambda (x) (+ (* x 10) A)))

(define (MUL A)
  (lambda (x) (* x A)))

(define (DIV A)
  (lambda (x) (quotient x A)))

(define (-> A B)
  (lambda (x) (digits->number (map (lambda (x) (if (= x A) B x)) (number->digits x)))))

(define (OCT)
  (lambda (x) (number->octal x)))

(define (BKSP)
  (lambda (x) (quotient x 10)))

; prepends every element of lst to every list in seq (list of lists containing accumulated button presses)
; because of this inner iteration we create a new list which is concatenated-away finally
(define (extend seq lst)
  (apply append
         (map (lambda (s)
                (map (lambda (btn) (cons btn s)) lst))
              seq)))

(define (combinations L n)
  (if (= n 0)
      '(()) ; our starting sequence is one empty button press sequence
      (extend (combinations L (- n 1)) L)))

; this calculates all possible button combinations up to 3 presses
;   double presses are ok
;   that is all one presses plus all two presses plus all 3 presses
;   giving (+ (expt n-buttons 3) (expt n-buttons 2) buttons) possible combination of button presses
;
; each button press is represented by a function which gets a number and returns a new number
;
; the button presses are stored in a list
;
; to bress all buttons in order of the list we fold-over the button presses list
; calling the press function on the accumulator until no more button in the list.
; 
; The resulting numbers produce alot of duplicates which we remove.
;
; Finally we sum all the numbers

(define buttons (list (APP 9) (MUL 9) (DIV 2) (-> 1 9) (OCT) (BKSP)))
(define buttons (list (DIV 3) (MUL 5) (MUL 8) (BKSP) (APP 9) (-> 1 9) (APP 2) (OCT) (-> 0 3)))

(define (safety-press button n)
  (let ((n-would-be-if-pressed (button n)))
    (if (< n-would-be-if-pressed 10000) n-would-be-if-pressed n))) ; FIXME check again

(define (solve-1 n)
  (delete-duplicates (map (lambda (b) (safety-press b n)) buttons)))

(define (solve-2 lst)
  (delete-duplicates (apply append (map solve-1 lst))))

(display (apply + (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-2 (solve-1 0))))))))))))))) (newline)
;(display (apply + (delete-duplicates (map (lambda (presses) (fold (lambda (press n) (let ((n-would-be (press n))) (if (safety-feature-needed? n-would-be) n n-would-be))) 0 presses)) (append (combinations buttons 1) (combinations buttons 2) (combinations buttons 3)(combinations buttons 4)(combinations buttons 5)(combinations buttons 6)(combinations buttons 7)(combinations buttons 8)(combinations buttons 9)(combinations buttons 10)))))) (newline)

;(display (apply + (delete-duplicates (map (lambda (presses) (fold (lambda (press n) (press n)) 0 presses)) (append (combinations buttons2 1) (combinations buttons2 2) (combinations buttons2 3)))))) (newline)
