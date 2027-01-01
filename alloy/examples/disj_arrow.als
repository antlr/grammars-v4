sig Left { }

sig Right { }

sig Rel { map: Left -> Right }

pred disjointPair { all disj a, b: Left | a != a }

fact { all l: Left, r: Right | l -> r in Rel.map }
