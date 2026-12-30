#lang htdp/bsl

(define double (lambda (x) (* x 2)))

(check-expect (double 21) 42)
