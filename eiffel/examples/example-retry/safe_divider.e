class
	SAFE_DIVIDER

create
	make

feature {NONE} -- Initialization

	make
		do
		end

feature -- Access

	attempts: INTEGER

feature -- Operations

	divide (a, b: INTEGER): INTEGER
		local
			divisor: INTEGER
		do
			attempts := attempts + 1
			if attempts > 1 then
				divisor := 1
			else
				divisor := b
			end
			Result := a // divisor
		rescue
			attempts := attempts + 1
			retry
		end

end
