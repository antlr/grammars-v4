; do loops, begin, set!
(do ((i 0 (+ i 1))
     (acc 0 (+ acc i)))
    ((= i 5) acc))
(begin
  (display "a")
  (display "b")
  (newline))
(define counter 0)
(set! counter (+ counter 1))
(begin (set! counter 10) counter)
