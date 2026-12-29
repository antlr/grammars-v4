#lang htdp/bsl

(define (wrap-red x) (cons ’red x))

(check-expect (car (wrap-red ’())) ’red)
