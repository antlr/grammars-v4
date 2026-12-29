(defparameter *list* '(1 2 3 4 5))

(defmacro my-when (test &rest body)
  `(if ,test
       (progn ,@body)
       nil))

(setf *x* (quote (a b c)))
