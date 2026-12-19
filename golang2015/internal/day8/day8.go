package day8

import (
	"os"
	"strings"

	"dberk.nl/golang2015/internal/report"
)

func part1(lines []string) int {
	total := 0
	actual := 0

	for _, line := range lines {
		total += len(line)

		for idx := 1; idx < len(line)-1; {
			r := line[idx]
			if r != '\\' {
				// Normal char
				actual += 1
				idx += 1
				continue
			}

			if line[idx+1] == 'x' {
				// \xNN
				actual += 1
				idx += 4
				continue
			}

			// Single char preceded by slash
			actual += 1
			idx += 2
		}
	}

	return total - actual
}

func part2(lines []string) int {
	total := 0
	expanded := 0

	for _, line := range lines {
		if len(line) == 0 {
			continue
		}

		total += len(line)
		expanded += 2 // start and final double quote

		for _, r := range line {
			switch r {
			case '"':
				fallthrough
			case '\\':
				expanded += 2

			default:
				expanded += 1
			}
		}
	}

	return expanded - total
}

func Day8() error {
	bs, err := os.ReadFile("internal/day8/day8.txt")
	if err != nil {
		return err
	}

	// TODO: get util function that removes empty line
	lines := strings.Split(string(bs), "\n")

	report.ReportAnswers(8, "Matchsticks", part1(lines), part2(lines))

	return nil
}
