(DEFINEQ
  (TREE-SUM
    (LAMBDA (TREE)
      (COND
        ((NULL TREE) 0)
        ((ATOM TREE) TREE)
        (T (IPLUS (TREE-SUM (CAR TREE)) (TREE-SUM (CDR TREE))))))))

(TREE-SUM (QUOTE ((1 2) (3 (4 5)) 6)))
