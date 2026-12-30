#lang htdp/bsl

(define-struct point (x y))

(define (point-sum p) (+ (point-x p) (point-y p)))

(check-expect (point-sum (make-point 2 3)) 5)
