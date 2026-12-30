Sub Greet(name)
    WScript.Echo "Hello, " & name & "!"
End Sub

Function Add(a, b)
    Add = a + b
End Function

Function Max(a, b)
    If a > b Then
        Max = a
    Else
        Max = b
    End If
End Function

Call Greet("World")
Greet "Again"

Dim result
result = Add(2, 3)
result = Max(result, 10)
WScript.Echo result
