#lang htdp/isl

(define-struct point (x y))

(define (point-sum p)
  (+ (point-x p) (point-y p)))

(define p1 (make-point 3 4))
(check-expect (point-sum p1) 7)
