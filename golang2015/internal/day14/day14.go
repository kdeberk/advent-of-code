package day14

import (
	"bufio"
	"fmt"
	"io"
	"os"

	"dberk.nl/golang2015/internal/report"
)

type reindeer struct {
	name string
	running, speed, resting int
}

func oldMeasure(rs []*reindeer, nsec int) int {
	best := 0

	for _, r := range rs {
		cycle := r.running + r.resting
		full := nsec / cycle
		final := min(r.running, nsec % cycle)
		dist :=  (full * r.running + final) * r.speed

		best = max(best, dist)
	}

	return best
}

func newMeasure(rs []*reindeer, nsec int) int {
	dists := map[string]int{}
	scores := map[string]int{}

	for sec := range nsec {
		bestDist := 0

		for _, r := range rs {
			x := sec % (r.running + r.resting)
			if x < r.running {
				dists[r.name] += r.speed
			}

			bestDist = max(bestDist, dists[r.name])
		}

		for n, d := range dists {
			if d == bestDist {
				scores[n] += 1
			}
		}
	}

	bestScore := 0
	for _, score := range scores {
		bestScore = max(bestScore, score)
	}

	return bestScore
}

func parseInput(r io.Reader) ([]*reindeer, error) {
	rs := []*reindeer{}

	scanner := bufio.NewScanner(r)
	for scanner.Scan() {
		l := scanner.Text()

		var name string
		var running, speed, resting int

		_, err := fmt.Sscanf(l, "%s can fly %d km/s for %d seconds, but then must rest for %d seconds.", &name, &speed, &running, &resting)
		if err != nil {
			return nil, fmt.Errorf("reading line '%s': %w", l, err)
		}

		rs = append(rs, &reindeer{name, running, speed, resting})
	}

	return rs, scanner.Err()
}


func Day14() error {
	f, err := os.Open("internal/day14/day14.txt")
	if err != nil {
		return err
	}
	defer f.Close()

	rs, err := parseInput(f)
	if err != nil {
		return err
	}

	part1 := oldMeasure(rs, 2503)
	part2 := newMeasure(rs, 2503)

	report.ReportAnswers(14, "Reindeer Olympics", part1, part2)

	return nil
}
