#lang htdp/isl

(define (sum-to n)
  (recur loop ([i n] [acc 0])
    (if (= i 0)
        acc
        (loop (- i 1) (+ acc i)))))

(check-expect (sum-to 5) 15)
