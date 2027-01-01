If[x > 0, Print["positive"], Print["non-positive"]]
While[x < 10, x = x + 1]
For[i = 1, i <= 10, i++, Print[i]]
Which[x < 0, "negative", x == 0, "zero", True, "positive"]
