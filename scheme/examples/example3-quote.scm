; quote, quasiquote, unquote, unquote-splicing
'a
'(1 2 3)
(quote (a b c))
`(1 2 ,(+ 1 2))
`(1 ,@(list 2 3) 4)
(quasiquote (a (unquote (+ 1 2)) b))
''a
'(a . b)
