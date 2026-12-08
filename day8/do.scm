; from the example:
; abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccd
;           ^^^^^^^^^^^                                       vvvvvvvvvvv
; abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
;
; the idea is to create the seed only up to the ^^^ markers. The password is
; already there, just reversed and at a different offset. This works also for
; long offsets because the ^^^ marker moves linear while the vvv marker moves
; quadratic. In the code i and j corresponds to ^^^ and vvv marker.
(import (srfi :13))

(define (create-seed! seed limit i j)
  (cond ((>= j limit) seed)
        (else (string-copy! seed j (string-reverse (substring seed i (+ i i 1))))
              (create-seed! seed limit (+ i 1) (+ j i 1)))))

(define (make-seed-string init size)
  (let ((str (make-string size)))
    (string-copy! str 0 init)
    str))

(define (retrieve-password init start len i j)
  (let* ((seed (create-seed! (make-seed-string init (* i 3)) (* i 2) 0 (string-length init)))
         (password (string-reverse (substring seed (- i 1) (+ i i -1))))
         (offset (- (+ start i) 1 j)))
    (substring password offset (+ offset len))))

(define (create-password init start len i j)
  (cond ((>= j (+ start len)) (retrieve-password init start len i j))
        (else (create-password init start len (+ i 1) (+ j i 1)))))

(display (create-password "mqgvswdt" 1243 16 0 8)) (newline)
(display (create-password "mqgvswdt" 100000000001243 16 0 8)) (newline)
