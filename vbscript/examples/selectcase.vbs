Dim day
day = 3

Select Case day
    Case 1
        WScript.Echo "Monday"
    Case 2, 3
        WScript.Echo "Tuesday or Wednesday"
    Case 4, 5
        WScript.Echo "Thursday or Friday"
    Case Else
        WScript.Echo "Weekend"
End Select
