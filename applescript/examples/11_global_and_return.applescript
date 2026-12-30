-- global variables and return statements
global counter, total

set counter to 0
set total to 0

on bump()
	set counter to counter + 1
	return counter
end bump

bump()
bump()
