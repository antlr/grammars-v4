REBOL [
    Title: "Control constructs"
]

n: 10

if n > 5 [
    print "n is big"
]

either n > 5 [
    print "big branch"
] [
    print "small branch"
]

total: 0
repeat i 5 [
    total: total + i
]

count: 0
while [count < 3] [
    count: count + 1
]

foreach item [1 2 3] [
    print item
]

print total
print count
