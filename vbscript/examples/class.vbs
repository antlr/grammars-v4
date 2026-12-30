Class Animal
    Private mName
    Public Sound

    Public Sub Init(n)
        mName = n
        Sound = "..."
    End Sub

    Public Function Speak()
        Speak = mName & " says " & Sound
    End Function

    Public Property Get Name()
        Name = mName
    End Property

    Public Property Let Name(n)
        mName = n
    End Property
End Class

Dim pet
Set pet = New Animal
pet.Init "Rex"
pet.Sound = "Woof"
WScript.Echo pet.Speak()
WScript.Echo pet.Name
