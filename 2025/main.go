package main

import (
	"fmt"
	"github.com/smsutherland/Advent-of-Code/2025/days/day01"
	"github.com/smsutherland/Advent-of-Code/2025/days/day02"
	"github.com/smsutherland/Advent-of-Code/2025/days/day03"
	"os"
	"strconv"
)

func main() {
	args := os.Args[1:]
	if len(args) != 1 {
		fmt.Fprintln(os.Stderr, "Provide a day number 1-12")
		return
	}

	day, err := strconv.ParseUint(args[0], 10, 64)
	if err != nil {
		fmt.Fprintln(os.Stderr, "Provide a day number 1-12")
		fmt.Fprintf(os.Stderr, "`%s` is not a valid day number\n", args[0])
		return
	}

	input, err := read_input(day)
	if err != nil {
		panic(err)
	}

	var result1 int64
	var result2 int64
	switch day {
	case 1:
		result1, result2 = day01.Run(input)
	case 2:
		result1, result2 = day02.Run(input)
	case 3:
		result1, result2 = day03.Run(input)
	default:
		fmt.Fprintf(os.Stderr, "Day %d has not been added yet\n", day)
		return
	}

	fmt.Printf("Day %d: %d, %d\n", day, result1, result2)
}

func read_input(day uint64) (string, error) {
	contents, err := os.ReadFile(fmt.Sprintf("input/input%02d", day))
	if err != nil {
		return "", err
	}
	return string(contents), nil
}
