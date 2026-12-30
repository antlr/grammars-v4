// A class definition with slot/property declarations and default values.
person <: thing(age:integer = 0, name:string, father:person)

// A subclass that adds a slot of its own.
woman <: person(husband:person)
