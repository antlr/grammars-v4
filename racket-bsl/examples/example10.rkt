#lang htdp/bsl

(define first-letter #\a)

(define space-char #\space)

(define greeting "hello world")

(check-expect first-letter #\a)
(check-expect #t #true)
(check-expect #f #false)
(check-expect greeting "hello world")
