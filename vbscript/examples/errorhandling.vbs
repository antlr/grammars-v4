On Error Resume Next

Dim x
x = 1 / 0

If Err.Number <> 0 Then
    WScript.Echo "Error: " & Err.Description
    Err.Clear
End If

On Error Goto 0
