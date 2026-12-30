#lang htdp/isl

(define fruits ’(apple banana cherry))

(define (first-fruit lst)
  (first lst))

(check-expect (first-fruit fruits) ’apple)
(check-member-of (first-fruit fruits) ’apple ’banana ’cherry)
