(import (srfi :1))

(define (generate-seed! seed i current limit)
  (if (>= current limit)
      seed
      (let* ((reversed (list->string (reverse (string->list (substring seed i (+ i i 1)))))))
        (string-copy! reversed 0 seed current (+ i 1))
        (generate-seed! seed (+ i 1) (+ current i 1) limit))))

(define (init-string seed limit)
  (let ((str (make-string (* limit 2)))) ; this is too big most likely
    (string-copy! seed 0 str 0 (string-length seed))
    str))

(define (gimme-seed seed offset len i seed-orig)
  ; we only need 2*i seed length to reconstruct the password. the source position of the seed only grows linearly, the destination position quadratically
  (let* ((s (generate-seed! (init-string seed-orig (* i 2)) 0 (string-length seed-orig) (* i 2)))
         ; the password is now already in the seed it only needs to be reversed and the offset needs to be shifted
 	 (password (reverse (string->list (substring s (- i 1) (+ 1 (* (- i 1) 2))))))
	 (password-offset (+ 1 (- seed i)))
	 ; following code is wrong but it fixes first error by chance :-) - of course depends on input
 	 ;(password (reverse (string->list (substring s i (* i 2)))))
	 ;(password-offset (+ 0 (- seed i)))
	 (pass (take (drop password (max 0 (- offset password-offset))) len)))
    (display seed)
    (newline)
    (display i)
    (newline)
    (display password-offset)
    (newline)
    (display offset)
    (newline)
    (display (list->string pass))
    (newline)
    (newline)))

(define (generate-password-dry-run seed offset len i f seed-orig)
  (if (> seed (+ offset len))
      (f seed offset len i seed-orig)
      (let* ((window (+ i 1))
	     (seed-new (+ seed window)))
        (generate-password-dry-run seed-new offset len window f seed-orig))))

(define big 100000000000000)
(generate-password-dry-run (length (string->list "abcde")) 60 8 0 gimme-seed "abcde")
(generate-password-dry-run (length (string->list "mqgvswdt")) 1243 16 0 gimme-seed "mqgvswdt")
(generate-password-dry-run (length (string->list "abcde")) (+ big 60) 8 0 gimme-seed "abcde")
(generate-password-dry-run (length (string->list "mqgvswdt")) (+ big 1243) 16 0 gimme-seed "mqgvswdt")

