export fn main() void = {
	for :outer (let i = 0; i < 10; i += 1) {
		for (let j = 0; j < 10; j += 1) {
			if (j == 5) {
				break :outer;
			};
			continue;
		};
	};
};
