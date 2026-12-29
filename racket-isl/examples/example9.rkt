#lang htdp/isl

(require rackunit)
(require "helpers.rkt")
(require (one-twentieth "mylib.rkt"))

(define (approx-pi x)
  3.14)

(check-within (approx-pi 1) 3.1 0.1)
