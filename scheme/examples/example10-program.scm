; a small complete program: factorial and fibonacci, with comments
#| This is a block comment
   spanning multiple lines. |#

(define (factorial n)
  (if (<= n 1)
      1
      (* n (factorial (- n 1)))))

(define (fib n)
  (let loop ((a 0) (b 1) (i 0))
    (if (= i n)
        a
        (loop b (+ a b) (+ i 1)))))

(define (range-list a b)
  (if (>= a b)
      '()
      (cons a (range-list (+ a 1) b))))

(display (factorial 10))
(newline)
(display (map fib (range-list 0 10)))
(newline)

(define (make-counter)
  (let ((n 0))
    (lambda ()
      (set! n (+ n 1))
      n)))

(define c (make-counter))
(display (list (c) (c) (c)))
