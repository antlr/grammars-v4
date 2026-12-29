sig Num { }

pred test1 { let x = Num | some x }

pred test2 { all n: Num | some n }

pred test3 { no n: Num | no n }

pred test4 { sum n: Num | #n }
