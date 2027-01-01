extends Node

const SPEED = 5
const GREETING = "hi"

class Helper:
    var value = 1

    func double():
        return value * 2

remote func take_damage(amount):
    pass

static func utility(x):
    return x + 1

func use_helper():
    var h = Helper.new()
    var d = h.double()
    var is_int = d is int
    var casted = d as float
    var chosen = d if d > 0 else -d
    return chosen
