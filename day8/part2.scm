(import (srfi :1))

(define (string-reverse str)
  (list->string (reverse (string->list str))))

(define (generate-seed! seed i current limit)
  (if (>= current limit)
      seed
      (let ((reversed (string-reverse (substring seed i (+ i i 1)))))
        (string-copy! reversed 0 seed current (+ i 1))
        (generate-seed! seed (+ i 1) (+ current i 1) limit))))

(define (make-seed-string seed limit)
  (let ((str (make-string limit)))
    (string-copy! seed 0 str 0 (string-length seed))
    str))

(define (gimme-seed seed offset len i seed-orig)
  ; we only need approx. 2*i seed length to reconstruct the password. the source position of the seed only grows linearly, the destination position quadratically.
  (let* ((s (generate-seed! (make-seed-string seed-orig (* i 3)) 0 (string-length seed-orig) (* i 2)))
         ; the password is now already in the seed it only needs to be reversed and the offset needs to be subtracted
         (password (string-reverse (substring s (- i 1) (+ 1 (* (- i 1) 2)))))
         (password-offset (max 0 (- (+ offset i) 1 seed)))
         (pass (substring password password-offset (+ password-offset len))))
    (display pass) (newline)))

(define (generate-password-dry-run seed offset len i f seed-orig)
  (if (> seed (+ offset len))
      (f seed offset len i seed-orig)
      (generate-password-dry-run (+ seed i 1) offset len (+ i 1) f seed-orig)))

(generate-password-dry-run 5 60 8 0 gimme-seed "abcde")
(generate-password-dry-run 8 1243 16 0 gimme-seed "mqgvswdt")
(generate-password-dry-run 5 100000000000060 8 0 gimme-seed "abcde")
(generate-password-dry-run 8 100000000001243 16 0 gimme-seed "mqgvswdt")

