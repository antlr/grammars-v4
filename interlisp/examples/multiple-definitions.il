; DEFINEQ takes an indefinite number of (NAME DEFINITION) arguments and
; defines them all, returning the list of names defined.
(DEFINEQ
  (ADD1P (LAMBDA (X) (EQ X 1)))
  (SQUARE (LAMBDA (X) (ITIMES X X))))
