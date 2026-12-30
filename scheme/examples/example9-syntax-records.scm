; define-syntax, let-syntax, define-record-type
(define-syntax my-if
  (syntax-rules ()
    ((_ c t e) (cond (c t) (else e)))))

(let-syntax ((double (syntax-rules () ((_ x) (* 2 x)))))
  (double 21))

(define-record-type point
  (make-point x y)
  point?
  (x point-x set-point-x!)
  (y point-y set-point-y!))

(define p (make-point 3 4))
(point-x p)
