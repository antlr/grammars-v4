(defun factorial (n)
  (if (<= n 1)
      1
      (* n (factorial (- n 1)))))

(defun greet (name)
  (let ((greeting "Hello"))
    (format t "~a, ~a!~%" greeting name)))
