package day15

import (
	"bufio"
	"fmt"
	"io"
	"os"

	"dberk.nl/golang2015/internal/report"
)

type ingredient struct {
	name string
	scores []int
}

func parseInput(r io.Reader) ([]*ingredient, error) {
	rs := []*ingredient{}

	scanner := bufio.NewScanner(r)
	for scanner.Scan() {
		l := scanner.Text()

		var name string
		var capacity, durability, flavor, texture, calories int

		_, err := fmt.Sscanf(l, "%s capacity %d, durability %d, flavor %d, texture %d, calories %d", &name, &capacity, &durability, &flavor, &texture, &calories)
		if err != nil {
			return nil, fmt.Errorf("reading line '%s': %w", l, err)
		}

		rs = append(rs, &ingredient{name[:len(name)-1], []int{capacity, durability, flavor, texture, calories}})
	}

	return rs, scanner.Err()
}

func bestScore(ing []*ingredient, scores []int, remaining int, maxCalories int) int {
	if (len(ing) == 1) {
		for idx := range(len(scores)) {
			scores[idx] += ing[0].scores[idx] * remaining
		}

		if maxCalories != -1 && scores[4] != maxCalories {
			return 0
		}

		total := 1
		for _, score := range scores[:4] {
			total *= max(score, 0)
		}

		return total
	}

	best := 0
	for n := range(remaining) {
		copy := append([]int{}, scores...)
		for idx := range(len(scores)) {
			copy[idx] += ing[0].scores[idx] * n
		}

		best = max(best, bestScore(ing[1:], copy, remaining - n, maxCalories))
	}

	return best
}


func Day15() error {
	f, err := os.Open("internal/day15/day15.txt")
	if err != nil {
		return err
	}
	defer f.Close()

	ing, err := parseInput(f)
	if err != nil {
		return err
	}

	part1 := bestScore(ing, []int{0, 0, 0, 0}, 100, -1)
	part2 := bestScore(ing, []int{0, 0, 0, 0, 0}, 100, 500)

	report.ReportAnswers(15, "Science for Hungry People", part1, part2)

	return nil
}
