; The PRETTYPRINT comment feature treats a form beginning with the atom *
; as an ordinary quoted-looking expression, printed as a right-margin
; comment; it is not special reader syntax, just an ordinary list headed
; by the symbol *.
(DEFINEQ
  (FACTORIAL
    (LAMBDA (N)
      (* COMPUTES N FACTORIAL)
      (COND
        ((ZEROP N) (* 0 FACTORIAL IS 1) 1)
        (T (ITIMES N (FACTORIAL (SUB1 N))))))))
