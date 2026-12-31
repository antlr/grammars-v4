Attribute VB_Name = "CCTEST5"
#Const conLevel = 7

#If CDbl(Abs(conLevel)) Mod 3 = 1 Then
    Debug.Print "level mod one"
#Elseif conLevel \ 2 = 3 Then
    Debug.Print "level div two"
#Endif
