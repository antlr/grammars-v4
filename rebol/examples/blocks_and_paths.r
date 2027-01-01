REBOL [
    Title: "Blocks and paths"
]

colors: ["red" "green" "blue"]
first-color: colors/1

person: object [
    name: "Alice"
    address: object [
        city: "Springfield"
    ]
]

city-name: person/address/city

; a refined call (path with a trailing refinement)
mixed: append/only colors "yellow"

print first-color
print city-name
print mixed
