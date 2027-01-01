; define and lambda forms
(define x 10)
(define (square x) (* x x))
(define (add . args) (apply + args))
(define (f a b . rest) (list a b rest))
(define square2 (lambda (x) (* x x)))
(define make-adder (lambda (n) (lambda (x) (+ x n))))
((lambda (x y) (+ x y)) 3 4)
(define-values (q r) (floor/ 7 2))
