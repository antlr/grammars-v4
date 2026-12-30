REBOL [
    Title: "String-like literals"
]

a-string: "A plain string with an escaped quote: ^" here."
a-multiline: {
    This is a brace string.
    It can span multiple lines
    and {nest braces} without ending early.
}
a-char: #"A"
a-tag: <html>
a-closing-tag: </html>
a-binary: #{DEADBEEF}
an-issue: #red-card

print a-string
print a-multiline
print a-char
print a-tag
print a-binary
print an-issue
