package day1

import (
	"os"

	"dberk.nl/golang2015/internal/report"
)

func parseInput(input []byte) []int {
	parsed := make([]int, 0, len(input))

	floor := 0
	for _, r := range input {
		switch r {
		case '(':
			floor += 1

		case ')':
			floor -= 1
		}

		parsed = append(parsed, floor)
	}

	return parsed
}

func part1(floors []int) int {
	return floors[len(floors)-1]
}

func part2(floors []int) int {
	for idx, floor := range floors {
		if floor == -1 {
			return idx + 1
		}
	}

	return -1
}

func Day1() error {
	bs, err := os.ReadFile("./internal/day1/day1.txt")
	if err != nil {
		return err
	}

	floors := parseInput(bs)
	report.ReportAnswers(1, "Not Quite Lisp", part1(floors), part2(floors))

	return nil
}
