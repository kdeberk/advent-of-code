package day13

import (
	"bufio"
	"fmt"
	"io"
	"os"
	"sort"

	"dberk.nl/golang2015/internal/report"
	"dberk.nl/golang2015/internal/utils"
)

type family struct {
  members []string
	weights map[string]map[string]int
}

func parseInput(r io.Reader) (*family, error) {
	uniq := map[string]bool{}
	weights := map[string]map[string]int{}

	scanner := bufio.NewScanner(r)
	for scanner.Scan() {
		l := scanner.Text()

		var namea, affect, nameb string
		var score int

		_, err := fmt.Sscanf(l, "%s would %s %d happiness units by sitting next to %s", &namea, &affect, &score, &nameb)
		if err != nil {
			return nil, fmt.Errorf("reading line '%s': %w", l, err)
		}

		// Skip the . at the end of the line
		nameb = nameb[:len(nameb)-1]

		uniq[namea] = true
		uniq[nameb] = true
		if affect == "lose" {
			score *= -1
		}

		if _, ok := weights[namea]; !ok {
			weights[namea] = map[string]int{}
		}

		if _, ok := weights[nameb]; !ok {
			weights[nameb] = map[string]int{}
		}

		weights[namea][nameb] += score
		weights[nameb][namea] += score
	}

	members := []string{}
	for m := range uniq {
		members = append(members, m)
	}

	sort.Strings(members)

	return &family{
		members,
		weights,
	}, scanner.Err()
}

func findBestHapiness(f *family) int {
	best := 0

	first := f.members[0]
	for order := range utils.Permutations(f.members[1:]) {
		hap := f.weights[first][order[len(order)-1]]

		prev := first
		for _, m := range order {
			hap += f.weights[prev][m]
			prev = m
		}

		best = max(best, hap)
	}

	return best
}


func Day13() error {
	f, err := os.Open("internal/day13/day13.txt")
	if err != nil {
		return err
	}
	defer f.Close()

	n, err := parseInput(f)
	if err != nil {
		return err
	}

	part1 := findBestHapiness(n)
	n.members = append(n.members, "you")
	part2 := findBestHapiness(n)

	report.ReportAnswers(13, "Knights of the Dinner Table", part1, part2)

	return nil
}
