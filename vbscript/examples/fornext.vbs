Dim i, total
total = 0

For i = 1 To 10
    total = total + i
Next

For i = 10 To 1 Step -1
    WScript.Echo i
Next

Dim arr(2)
arr(0) = "x"
arr(1) = "y"
arr(2) = "z"

Dim item
For Each item In arr
    WScript.Echo item
Next
