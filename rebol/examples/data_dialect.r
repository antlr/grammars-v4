REBOL [
    Title: "Plain data, no special dialect handling"
]

; REBOL treats nested blocks as pure data unless evaluated; this grammar
; parses them the same way whether they are meant as a PARSE rule set,
; a VID layout spec, or plain configuration data.
config: [
    name: "widget"
    size: 100x50
    tags: [#core #ui]
    enabled: true
    notes: {Just a block of data.}
]

grammar-like-block: [
    some [digit | alpha]
    end
]

print config
print grammar-like-block
