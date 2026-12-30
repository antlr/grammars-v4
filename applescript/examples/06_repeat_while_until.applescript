-- repeat while / repeat until / plain repeat with exit repeat
set counter to 0

repeat while counter is less than 5
	set counter to counter + 1
end repeat

repeat until counter is equal to 0
	set counter to counter - 1
end repeat

repeat
	set counter to counter + 1
	if counter is greater than 3 then exit repeat
end repeat

repeat 3 times
	log "again"
end repeat
