class
	CIRCLE

inherit
	SHAPE
		redefine
			area
		end

create
	make

feature {NONE} -- Initialization

	make (a_radius: REAL)
		require
			positive: a_radius > 0
		do
			radius := a_radius
		ensure
			radius_set: radius = a_radius
		end

feature -- Access

	radius: REAL

	area: REAL
		do
			Result := 3.14159 * radius * radius
		end

end
