# VBScript Grammar

[VBScript](https://en.wikipedia.org/wiki/VBScript) (Visual Basic Scripting
Edition, 1996) is Microsoft's lightweight, interpreted dialect of Visual
Basic. It was the default scripting language for classic ASP server-side web
pages, for Windows Script Host (`.vbs` / `.wsf`) administration scripts, and,
for a time, for client-side scripting in Internet Explorer.

## Source

[Microsoft VBScript overview](https://learn.microsoft.com/en-us/previous-versions/t0aew7h6(v=vs.85))

## Specification

[VBScript Language Reference](https://learn.microsoft.com/en-us/previous-versions/d1wf56tt(v=vs.85))
(statements, functions, operators and keywords). This grammar was written and
checked against that reference.

## Notes

### Scope, compared to `vb6/` and `vba/`

VBScript is a much smaller language than VB6/VBA, and this grammar is scoped
accordingly rather than reusing `vb6/VisualBasic6Parser.g4` or
`vba/vba6/vba.g4` wholesale:

* **No static typing.** Every VBScript variable is a `Variant`; there is no
  `As <type>` clause, no type-hint suffix characters (`$`, `%`, `&`, ...), and
  no `Dim`/`Const` type declarations. `vb6`/`vba` both model typed
  declarations because VB6/VBA support them.
* **No `Declare`/`Lib`/`Alias`.** VBScript cannot call native DLL entry
  points directly the way VB6/VBA can; that whole statement family is absent.
* **No built-in file-I/O statements.** VB6/VBA have `Open`, `Close`, `Print
  #`, `Get`, `Put`, `Seek`, `Line Input`, etc. as language keywords. VBScript
  has none of these; file access goes entirely through the `FileSystemObject`
  COM object, which this grammar parses as ordinary member-call expressions
  (`fso.OpenTextFile(...)`), not as dedicated statement syntax.
* **No forms/controls grammar.** `vb6/` models `.frm` control blocks
  (`BeginPropertyBlock`, control arrays, etc.); VBScript has no UI designer
  surface at all.
* **No whitespace-sensitive member-call disambiguation.** `vb6`/`vba` carry
  an explicit `WS` lexer token through the parser to distinguish `A.B` from
  `A .B` inside `With` blocks, because VB6/VBA's grammar is sensitive to that
  spacing. VBScript's own syntax does not require that distinction (member
  access is always written `obj.Member`, and the only "leading dot" form is
  the unambiguous implicit-`With`-target call, e.g. `.Add "a", 1`), so this
  grammar skips the whitespace-token machinery and just skips whitespace
  normally.
* **`Class`/`End Class` is supported**, including `Public`/`Private` fields
  declared without `Dim` (e.g. `Private mName`), `Property Get/Let/Set`, and
  `New`/`Me`, since classes are one of the few OOP-ish features VBScript does
  have (added in VBScript 5.0).
* **`On Error Resume Next` / `On Error Goto 0`** are supported; VBScript has
  no other `On Error`/`On ... GoSub`/line-number-based error handling that
  VB6 retains for backward compatibility.

### Other notes

* Comments are a leading `'` or a `Rem` statement, both to end of line.
* Line continuation is `_` preceded by whitespace at the end of a physical
  line; it is treated as whitespace, not a statement separator.
* `:` is a statement separator, usable to put multiple statements on one
  physical line, the same as a newline.
* `If`/`Then`/`Else` supports both the single-line form (`If x Then y Else
  z`, no `End If`) and the block form (`If x Then` ... `ElseIf` ... `Else`
  ... `End If`).

Entry rule: `script`
