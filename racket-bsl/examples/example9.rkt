#lang htdp/bsl

(define (identity x) x)

(define (is-positive? x) (> x 0))

(check-random (identity 5) (identity 5))
(check-within (identity 3.14) 3.14 0.01)
(check-member-of (identity 1) 1 2 3)
(check-satisfied 5 is-positive?)
(check-error (identity 1) "error")
