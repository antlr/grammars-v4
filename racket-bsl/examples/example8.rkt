#lang htdp/bsl

(require "helpers.rkt")

(require rackunit)

(require (planet "my-lib.rkt"))

(define (triple x) (* x 3))

(check-expect (triple 4) 12)
