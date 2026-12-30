-- List and record literals
set numbers to {1, 2, 3, 4, 5}
set empty to {}
set person to {name:"Tom", age:42, city:"Seattle"}
set nested to {1, {2, 3}, "four", person}

if numbers contains 3 then
	log "found it"
end if
