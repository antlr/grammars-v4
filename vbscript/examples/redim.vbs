Dim data()
ReDim data(5)

Dim i
For i = 0 To 5
    data(i) = i * i
Next

ReDim Preserve data(10)

Erase data

Function Sum(values)
    Dim total, j
    total = 0
    For j = 0 To UBound(values)
        total = total + values(j)
    Next
    Sum = total
End Function
