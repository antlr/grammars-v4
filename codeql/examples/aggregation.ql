import codeql.util.Boolean

predicate isValue(int i) {
  i = 1 or i = 2 or i = 3 or i = 4 or i = 5
}

int total() {
  result = sum(int i | isValue(i) | i)
}

int highest() {
  result = max(int i | isValue(i) | i order by i)
}

string concatenated() {
  result = concat(int i | isValue(i) | i.toString(), ", " order by i)
}

predicate allPositive() {
  forall(int i | isValue(i) | i > 0)
}

predicate existsOdd() {
  exists(int i | isValue(i) and i % 2 = 1)
}

predicate anyExample() {
  any(int i | isValue(i) | i) > 0
}

int boundedExample(int x) {
  x in [1 .. 5] and
  result = pragma[only_bind_out](x)
}

from int n
where n in [1, 2, 3]
select n, pragma[only_bind_into](n + 1)
