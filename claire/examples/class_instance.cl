// Instantiating a class with explicit slot values, and updating a slot.
(
    let p:person := person(name = "ada", age = 36) in
    (
        p.age := p.age + 1
    )
)
