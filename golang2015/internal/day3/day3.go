package day3

import (
	"fmt"
	"os"

	"dberk.nl/golang2015/internal/report"
)

type pos struct {
	x, y int
}

func (p *pos) location() string {
	return fmt.Sprintf("%d:%d", p.x, p.y)
}

func (p *pos) move(dir byte) {
	switch dir {
	case '^':
		p.y -= 1
	case 'v':
		p.y += 1
	case '<':
		p.x -= 1
	case '>':
		p.x += 1
	}
}

func part1(directions []byte) int {
	houses := map[string]int{}

	santa := &pos{}
	houses[santa.location()] = 1

	for _, dir := range directions {
		santa.move(dir)
		houses[santa.location()] += 1
	}

	return len(houses)
}

func part2(directions []byte) int {
	houses := map[string]int{}

	santa := &pos{}
	robo := &pos{}

	houses[santa.location()] = 2

	for idx, dir := range directions {
		if idx%2 == 0 {
			santa.move(dir)
			houses[santa.location()] += 1

			continue
		}

		robo.move(dir)
		houses[robo.location()] += 1
	}

	return len(houses)
}

func Day3() error {
	bs, err := os.ReadFile("internal/day3/day3.txt")
	if err != nil {
		return err
	}

	report.ReportAnswers(3, "Perfectly Spherical Houses in a Vacuum", part1(bs), part2(bs))

	return nil
}
