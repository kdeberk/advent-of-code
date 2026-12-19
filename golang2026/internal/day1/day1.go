package day1

import (
	"bufio"
	"os"
	"sort"
	"strconv"

	"dberk.nl/golang2026/internal/report"
)

func Day1() error {
	f, err := os.Open("./internal/day1/day1.txt")
	if err != nil {
		return err
	}

	uniq := map[int]int{}

	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		l := scanner.Text()

		n, err := strconv.Atoi(l)
		if err != nil {
			return err
		}

		uniq[n] += 1
	}

	counts := []int{}
	for _, c := range uniq {
		counts = append(counts, c)
	}
	sort.Ints(counts)

	p1 := counts[len(counts)-3]
	p2 := counts[2]

	part1 := 1
	part2 := 1
	for k, c := range uniq {
		if c >= p1 {
			part1 *= k
		}

		if c <= p2 {
			part2 *= k
		}
	}

	report.ReportAnswers(1, "Dusty Shed", part1, part2)

	return nil
}
