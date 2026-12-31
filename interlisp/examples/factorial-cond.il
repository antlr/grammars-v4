(DEFINEQ
  (FACT
    (LAMBDA (N)
      (COND
        ((ZEROP N) 1)
        (T (ITIMES N (FACT (SUB1 N))))))))
