#lang htdp/bsl

(define (in-range n lo hi) (and (>= n lo) (<= n hi)))

(define (outside n lo hi) (or (< n lo) (> n hi)))

(define (pick-larger a b) (if (> a b) a b))

(check-expect (in-range 5 1 10) #true)
(check-expect (outside 50 1 10) #true)
(check-expect (pick-larger 3 7) 7)
