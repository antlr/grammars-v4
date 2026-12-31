Attribute VB_Name = "CCTEST10"
#If Win16 Then
    b = 1
#Elseif Mac Then
    b = 2
#Elseif Win32 =< Win64 Then
    b = 3
#Elseif Win64 => Win32 Then
    b = 4
#Endif
