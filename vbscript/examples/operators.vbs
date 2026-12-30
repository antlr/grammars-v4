Dim a, b, c
a = 5
b = 2

c = a + b
c = a - b
c = a * b
c = a / b
c = a \ b
c = a Mod b
c = a ^ b
c = "x" & "y"

Dim flag1, flag2, result
flag1 = True
flag2 = False
result = flag1 And flag2
result = flag1 Or flag2
result = Not flag1
result = flag1 Xor flag2

If a > b And b > 0 Then
    result = True
End If

If a <> b Or a = 5 Then
    result = False
End If

Dim o
Set o = Nothing
If o Is Nothing Then
    WScript.Echo "o is nothing"
End If
