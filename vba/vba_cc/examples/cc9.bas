Attribute VB_Name = "CCTEST9"
#Const conP = 1
#Const conQ = 0

#If conP And conQ Then
    a = 1
#Elseif conP Or conQ Then
    a = 2
#Elseif conP Xor conQ Then
    a = 3
#Elseif conP Eqv conQ Then
    a = 4
#Elseif conP Imp conQ Then
    a = 5
#Elseif Not conP Then
    a = 6
#Else
    a = 0
#Endif
