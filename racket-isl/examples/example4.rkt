#lang htdp/isl

(define (sign n)
  (cond
    [(< n 0) -1]
    [(> n 0) 1]
    [else 0]))

(check-expect (sign -5) -1)
(check-expect (sign 5) 1)
