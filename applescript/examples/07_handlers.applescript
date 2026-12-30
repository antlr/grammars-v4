-- Handler (subroutine) definitions and calls
on greet(personName)
	display dialog "Hello, " & personName
end greet

on add(a, b)
	return a + b
end add

to square(n)
	return n * n
end square

set total to add(2, 3)
set s to square(4)
greet("World")
