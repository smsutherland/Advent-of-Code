package day02

import (
	"strconv"
	"strings"
)

func Run(input string) (int64, int64) {
	is_invalid_id2(1010)

	input = strings.TrimSuffix(input, "\n")
	ranges := strings.Split(input, ",")
	sum_invalid1 := int64(0)
	sum_invalid2 := int64(0)
	for _, r := range ranges {
		parts := strings.Split(r, "-")

		start, err := strconv.ParseInt(parts[0], 10, 64)
		if err != nil {
			panic(err)
		}
		end, err := strconv.ParseInt(parts[1], 10, 64)
		if err != nil {
			panic(err)
		}

		for id := start; id <= end; id++ {
			if is_invalid_id1(id) {
				sum_invalid1 += id
			}
			if is_invalid_id2(id) {
				sum_invalid2 += id
			}
		}
	}

	return sum_invalid1, sum_invalid2
}

func is_invalid_id1(id int64) bool {
	cutoff := int64(10)
	for cutoff*cutoff < id {
		cutoff *= 10
	}
	id2 := id % cutoff
	id /= cutoff
	return id2 == id && id >= cutoff/10
}

func is_invalid_id2(id int64) bool {
	for cutoff := int64(10); cutoff*cutoff/10 < id; cutoff *= 10 {
		id2 := id % cutoff
		if id2 < cutoff/10 {
			continue
		}
		id3 := id2
		for id3 < id {
			id3 *= cutoff
			id3 += id2
		}
		if id3 == id {
			return true
		}
	}
	return false
}
