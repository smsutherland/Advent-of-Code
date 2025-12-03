package day03

import (
	"strings"
)

func Run(input string) (int64, int64) {
	input = strings.TrimSuffix(input, "\n")
	banks := strings.Split(input, "\n")
	total_joltage1 := int64(0)
	total_joltage2 := int64(0)
	for _, b := range banks {
		joltages := make([]byte, len(b))
		for i := 0; i < len(b); i++ {
			joltages[i] = b[i] & 0xF
		}

		total_joltage1 += max_joltage(joltages, 2)
		total_joltage2 += max_joltage(joltages, 12)
	}
	return total_joltage1, total_joltage2
}

func argmax(arr []byte) (int, byte) {
	argmax := 0
	max_val := byte(0)
	for i, v := range arr {
		if v > max_val {
			max_val = v
			argmax = i
		}
	}
	return argmax, max_val
}

func max_joltage(joltages []byte, num_bats int) int64 {
	starting_index := 0
	value := int64(0)
	for i := range num_bats {
		tail := joltages[starting_index : len(joltages)-num_bats+i+1]
		index, digit := argmax(tail)
		starting_index += index + 1
		value *= 10
		value += int64(digit)
	}
	return value
}
