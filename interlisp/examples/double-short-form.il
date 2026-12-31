; The short form of DEFINEQ omits the explicit LAMBDA: (NAME ARGS . BODY)
; is equivalent to (NAME (LAMBDA ARGS . BODY)).
(DEFINEQ (DOUBLE (X) (IPLUS X X)))
