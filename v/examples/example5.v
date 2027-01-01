struct Counter {
	count int
}

fn (c Counter) get() int {
	return c.count
}

fn main() {
	c := Counter{count: 5}
	println('$c')
}
