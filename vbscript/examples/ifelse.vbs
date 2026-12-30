Dim score
score = 85

If score >= 90 Then
    WScript.Echo "A"
ElseIf score >= 80 Then
    WScript.Echo "B"
ElseIf score >= 70 Then
    WScript.Echo "C"
Else
    WScript.Echo "F"
End If

If score > 50 Then WScript.Echo "Passed" Else WScript.Echo "Failed"

If score = 85 Then WScript.Echo "Exactly 85"
