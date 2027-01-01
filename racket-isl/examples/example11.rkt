#lang htdp/isl

(define (greet) "hello")

(define (always-true) (and #true #true))
(define (always-false) (or #false #false))

(define empty-fn (lambda () 42))

(check-expect (always-true) #true)
(check-expect (always-false) #false)
(check-expect (empty-fn) 42)
(check-expect (greet) "hello")
(check-expect (string-append "abc" "def") "abcdef")
