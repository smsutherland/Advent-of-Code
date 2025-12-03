package day01

import (
	"strconv"
	"strings"
)

const (
	left  int = -1
	right int = 1
)

func Run(input string) (int64, int64) {

	lines := strings.Split(input, "\n")

	dial := 50
	var num_zeros int64
	var zeros_passed int64

	for _, line := range lines {
		if len(line) == 0 {
			continue
		}
		var d int

		if line[0] == 'L' {
			d = left
		} else {
			d = right
		}

		int_part := line[1:]
		amt, err := strconv.ParseInt(int_part, 10, 0)
		amt_int := int(amt)
		if err != nil {
			panic(err)
		}
		amt_int *= d

		was_zero := dial == 0
		dial += amt_int

		if dial > 0 {
			zeros_passed += int64(dial / 100)
		} else {
			zeros_passed += int64(-dial / 100)
			if !was_zero {
				zeros_passed += 1
			}
		}

		dial = mod_euclid(dial, 100)
		dial %= 100
		if dial == 0 {
			num_zeros++
		}
	}

	return num_zeros, zeros_passed
}

func mod_euclid(a int, b int) int {
	r := a % b
	if r < 0 {
		r += abs(b)
	}
	return r
}

func abs(a int) int {
	if a < 0 {
		return -a
	} else {
		return a
	}
}
