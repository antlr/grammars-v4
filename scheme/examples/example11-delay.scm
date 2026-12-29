; delay / force style promises, string and char edge cases
(define p (delay (+ 1 2)))
(define p2 (delay-force p))
(display #\|)
(display #\()
(display "a \\ backslash and \"quote\"")
(define sym-with-bars |a symbol with spaces|)
