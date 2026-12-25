(define input '#(
".........."
".|.F..|..."
"..|....-.."
"...L.F-..J"
"L...#...-."
".....-...|"
"..7#L..|.."
"|........."
"..||..-.-."
".........."
))

(define input '#(
"...#.."
"......"
"F...F."
"L..7.."
"......"
"...#.."
))

(load "input.scm")

(define (l-open? x) (memv x (string->list "-FL")))
(define (r-open? x) (memv x (string->list "-7J")))
(define (u-open? x) (memv x (string->list "|F7")))
(define (d-open? x) (memv x (string->list "|LJ")))
(define (l-clos? x) (memv x (string->list "#|7J")))
(define (r-clos? x) (memv x (string->list "#|LF")))
(define (u-clos? x) (memv x (string->list "#-LJ")))
(define (d-clos? x) (memv x (string->list "#-F7")))

; repair open traces facing us.
; repair traces which has only one possibility left (two closed).
; those two left might be points or open traces (we do not care).
(define (repair-trace lrud)
  (let ((l (car lrud))
        (r (cadr lrud))
        (u (caddr lrud))
        (d (cadddr lrud)))
    (cond ((and (l-open? l) (r-open? r)) #\-)
          ((and (u-open? u) (d-open? d)) #\|)
          ((and (l-open? l) (u-open? u)) #\J)
          ((and (u-open? u) (r-open? r)) #\L)
          ((and (r-open? r) (d-open? d)) #\F)
          ((and (d-open? d) (l-open? l)) #\7)
          ((and (l-clos? l) (r-clos? r)) #\|)
          ((and (u-clos? u) (d-clos? d)) #\-)
          ((and (l-clos? l) (u-clos? u)) #\F)
          ((and (u-clos? u) (r-clos? r)) #\7)
          ((and (r-clos? r) (d-clos? d)) #\J)
          ((and (d-clos? d) (l-clos? l)) #\L)
          (else #f))))

(define (neighbors/default grid x y)
  (map (lambda (d) (grid-ref/default grid (+ x (car d)) (+ y (cdr d)) #\#))
       '((-1 . 0) (1 . 0) (0 . -1) (0 . 1))))

(define (repair-grid! grid)
  (define result #f)
  (do ((y 0 (+ y 1)))
      ((= y (vector-length grid)))
    (do ((x 0 (+ x 1)))
        ((= x (vector-length grid)))
        (when (char=? (grid-ref grid x y) #\.)
          (let ((trace (repair-trace (neighbors/default grid x y))))
            (when trace
              (begin
                (grid-set! grid x y trace)
                (set! result #t)))))))
  (and result (repair-grid! grid)))

(define char/microseconds '((#\| . 2) (#\- . 3) (#\F . 5) (#\7 . 7) (#\L . 11) (#\J . 13)))

(define (microseconds grid x y)
  (let* ((s (grid-ref grid x y))
         (entry (assv s char/microseconds))
         (us (if entry (cdr entry) 0)))
    (* us (+ 1 (* 1000 x) y))))

(define (count-grid grid)
  (define result 0)
  (do ((y 0 (+ y 1)))
      ((= y (vector-length grid)))
    (do ((x 0 (+ x 1)))
        ((= x (vector-length grid)))
        (set! result (+ result (microseconds grid x y)))))
  result)

(define (grid-ref/default grid x y default)
  (if (and (>= x 0) (>= y 0) (< y (vector-length grid)) (< x (string-length (vector-ref grid 0))))
      (string-ref (vector-ref grid y) x) default))
(define (grid-ref grid x y) (string-ref (vector-ref grid y) x))
(define (grid-set! grid x y v) (string-set! (vector-ref grid y) x v))
(repair-grid! input)
(display (count-grid input)) (newline)
