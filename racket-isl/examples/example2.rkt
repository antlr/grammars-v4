#lang htdp/isl

(define (square-sum x y)
  (local [(define (square n) (* n n))]
    (+ (square x) (square y))))

(check-expect (square-sum 3 4) 25)
