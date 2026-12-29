package main

main :: proc() {
	x := 10

	if x > 5 {
		x = x - 1
	} else if x == 5 {
		x = 0
	} else {
		x = x + 1
	}

	for i := 0; i < 10; i += 1 {
		if i == 5 {
			break
		}
		if i == 2 {
			continue
		}
	}

	arr := []int{1, 2, 3, 4, 5}
	for v, idx in arr {
		_ = v
		_ = idx
	}

	n := 0
	for n < 3 {
		n += 1
	}

	defer x = 0

	switch x {
	case 0:
		x = 1
	case 1, 2:
		x = 2
	case:
		x = -1
	}
}
