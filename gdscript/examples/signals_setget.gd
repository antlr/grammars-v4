extends Node

signal health_changed(old_value, new_value)
signal died

export(int) var max_health = 100
var health = 100 setget set_health, get_health

func set_health(value):
    var old = health
    health = value
    emit_signal("health_changed", old, health)
    if health <= 0:
        emit_signal("died")

func get_health():
    return health
