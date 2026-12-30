deferred class
	SHAPE

feature -- Access

	area: REAL
		deferred
		ensure
			non_negative: Result >= 0
		end

feature -- Output

	describe: STRING
		do
			Result := "A shape with area " + area.out
		end

end
