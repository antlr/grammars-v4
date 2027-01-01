; let, let*, letrec, named let, let-values
(let ((x 1) (y 2)) (+ x y))
(let* ((x 1) (y (+ x 1))) (* x y))
(letrec ((even? (lambda (n) (if (= n 0) #t (odd? (- n 1)))))
         (odd? (lambda (n) (if (= n 0) #f (even? (- n 1))))))
  (even? 10))
(let loop ((i 0) (acc 0))
  (if (= i 10)
      acc
      (loop (+ i 1) (+ acc i))))
(let-values (((a b) (values 1 2))) (+ a b))
