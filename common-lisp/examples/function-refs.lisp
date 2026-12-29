(mapcar #'car '((1 2) (3 4) (5 6)))

(defun apply-twice (f x)
  (funcall f (funcall f x)))

(apply-twice #'1+ 5)

(sort (list 3 1 2) #'<)
