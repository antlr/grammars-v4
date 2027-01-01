x /. x -> 5
{a, b, c} /. a -> 1
expr //. x_ + 0 :> x
rules = {a -> 1, b -> 2};
{a, b} /. rules
