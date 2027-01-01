(make-instance 'person :name "Ada" :age 36)

(defun configure (&key (verbose nil) (level :info))
  (list :verbose verbose :level level))

(cl-user::my-function 1 2)

(common-lisp:car (common-lisp::cons 1 2))
