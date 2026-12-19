package day2

import (
	"os"
	"strings"

	"dberk.nl/golang2026/internal/report"
)

func deoptimizePath(input []int) []int {
	counts := map[int]int{}
	for _, r := range input {
		counts[r] += 1
	}

	deopt := make([]int, 0, len(input))
	for _, c := range []int{0, 6, 5, 4, 3, 2, 1} {
		for range counts[c] {
			deopt = append(deopt, c)
		}
	}

	return deopt
}

func measureDistance(input []int) int {
	d := 0

	cur := 0
	for _, c := range input {
		if c <= cur {
			d += 7 - (cur - c + 1)
		} else {
			d += c - cur
		}

		cur = c
	}

	return d
}

func Day2() error {
	bs, err := os.ReadFile("./internal/day2/day2.txt")
	if err != nil {
		return err
	}

	input := make([]int, 0, len(bs))
	for _, b := range bs[:len(bs)-1] {
		i := strings.Index("roygbv", string(b))
		if i < 0 {
			continue
		}
		input = append(input, i)
	}

	part1 := measureDistance(input)
	deopt := deoptimizePath(input)
	part2 := measureDistance(deopt)

	report.ReportAnswers(2, "Fulminating Farmland", part1, part2)

	return nil
}

// 6300 is wrong
