extends Node

export(float) var speed = 5.0
export(int, 0, 100) var percent = 50

func apply():
    var a = 1
    a += 2
    a -= 1
    a *= 3
    a /= 2
    a %= 2
    a &= 1
    a |= 2
    a ^= 1

    var node = $Path/To/Node
    var dict = {a: 1, b: 2}
    return a
