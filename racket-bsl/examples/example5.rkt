#lang htdp/bsl

(define (classify n)
    (cond
        [(< n 0) "negative"]
        [(= n 0) "zero"]
        [else "positive"]))

(check-expect (classify -5) "negative")
(check-expect (classify 0) "zero")
(check-expect (classify 5) "positive")
