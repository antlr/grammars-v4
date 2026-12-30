(defun classify (n)
  (cond
    ((< n 0) :negative)
    ((= n 0) :zero)
    ((> n 0) :positive)
    (t :unknown)))

(let* ((a 1)
       (b (+ a 1))
       (c (list a b (* a b))))
  (dolist (x c)
    (format t "~a~%" x)))

(defparameter *tree* '(+ (* 2 3) (- 10 (/ 4 2))))
