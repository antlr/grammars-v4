(defparameter *v* #(1 2 3 4 5))

(defparameter *nested-v* #(#(1 2) #(3 4) "a vector of vectors"))

(let ((v #(a b c)))
  (aref v 0))
