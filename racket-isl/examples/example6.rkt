#lang htdp/isl

(define (even-via-letrec n)
  (letrec ([even? (lambda (m) (if (= m 0) #true (odd? (- m 1))))]
           [odd? (lambda (m) (if (= m 0) #false (even? (- m 1))))])
    (even? n)))

(check-expect (even-via-letrec 10) #true)
