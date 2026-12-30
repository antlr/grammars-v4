#lang htdp/bsl

(define (square x) (* x x))

(define (sum-of-squares a b) (+ (square a) (square b)))

(check-expect (square 5) 25)
(check-expect (sum-of-squares 3 4) 25)
