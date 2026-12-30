REBOL [
    Title: "Word forms"
]

; set-word, get-word, lit-word, and ordinary words
name: "Fred"
age: 42
greeting: join "Hello, " name

get-name: :name
word-value: 'name

print greeting
print get-name
print word-value
