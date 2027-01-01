(* Block comment at the top of the file
   spanning multiple lines *)
set a to 10
set b to 3

-- arithmetic operators
set sum to a + b
set diff to a - b
set prod to a * b
set quot to a / b
set remainder to a mod b

-- English-word comparisons and boolean operators
if a is not equal to b and a is greater than or equal to 10 then
	log "a dominates"
end if

if not (a is less than b) or b is equal to 3 then
	log "ok"
end if
