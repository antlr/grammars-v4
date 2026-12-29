extends Node

func run():
    for i in range(10):
        if i == 3:
            continue
        if i == 7:
            break
        print(i)

    var n = 0
    while n < 5:
        n += 1
        print(n)

    assert(n == 5, "n should be 5")

    return n
