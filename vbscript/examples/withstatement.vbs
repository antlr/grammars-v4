Dim dict
Set dict = CreateObject("Scripting.Dictionary")

With dict
    .Add "a", 1
    .Add "b", 2
    .Item("a") = 10
End With

Dim fso
Set fso = CreateObject("Scripting.FileSystemObject")

With fso
    If .FileExists("C:\temp\test.txt") Then
        WScript.Echo "found"
    End If
End With
