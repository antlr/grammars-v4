#lang htdp/isl

(define counter 0)

(define bump (λ ( ) (begin (set! counter (+ counter 1)) counter)))

(check-expect (and (> (bump) 0) (or #false (> counter 0) #true) #true) #true)
