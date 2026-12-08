(import (srfi :1))

(define (generate-password seed offset len i)
  (if (> (length seed) (+ offset len))
      (begin
        (display (list->string (take (drop seed (- offset 1)) len)))
        (newline))
      (let* ((window (take (drop seed i) (+ i 1)))
             (seed-new (append seed (reverse window))))
        (display "Step ") (display (+ i 1)) (display ":") (newline)
        (display (list->string seed)) (newline)
        (display (list->string seed-new)) (newline) (newline)
        (generate-password seed-new offset len (+ i 1)))))

;(generate-password (string->list "abcde") 60 8 0)
(generate-password (string->list "mqgvswdt") 1243 16 0)
