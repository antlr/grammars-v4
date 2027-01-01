package main

ODIN_OS_WINDOWS :: true

foreign import libc "system:c"

foreign libc {
	strlen :: proc(s: cstring) -> int ---
}

main :: proc() {
	when ODIN_OS_WINDOWS {
		x := 1
	} else {
		x := 2
	}

	n := strlen("hello")
}
