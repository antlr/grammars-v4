; "%" is the single-escape character for building a symbol out of an
; otherwise-special character; "|" is the multiple-escape character.
(DEFINEQ (A%(PAREN (LAMBDA NIL T)))
(DEFINEQ (|FOO BAR| (LAMBDA NIL T)))
