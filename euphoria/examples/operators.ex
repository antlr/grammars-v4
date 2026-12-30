-- arithmetic, comparison, concatenation, and logical operators
atom a, b
sequence s1, s2, s3
integer flag

a = 10
b = 3

atom sum, diff, prod, quot
sum = a + b
diff = a - b
prod = a * b
quot = a / b

s1 = "foo"
s2 = "bar"
s3 = s1 & s2

flag = (a > b) and (b != 0)
flag = (a = 10) or (b = 0)
flag = not flag
flag = (a > 0) xor (b > 0)
