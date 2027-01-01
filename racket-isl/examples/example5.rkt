#lang htdp/isl

(define (dist2 x1 y1 x2 y2)
  (let* ([dx (- x2 x1)]
         [dy (- y2 y1)])
    (let ([sq (+ (* dx dx) (* dy dy))])
      sq)))

(check-expect (dist2 0 0 3 4) 25)
