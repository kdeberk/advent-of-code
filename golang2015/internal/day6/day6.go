package day6

import (
	"bufio"
	"fmt"
	"io"
	"os"
	"strings"

	"dberk.nl/golang2015/internal/report"
)

type instruction struct {
	on             bool
	off            bool
	toggle         bool
	tx, ty, bx, by int
}

func parseLine(l string) (instruction, error) {
	var tx, ty, bx, by int

	if strings.HasPrefix(l, "toggle") {
		_, err := fmt.Sscanf(l, "toggle %d,%d through %d,%d", &tx, &ty, &bx, &by)

		return instruction{
			toggle: true,
			tx:     tx,
			ty:     ty,
			bx:     bx,
			by:     by,
		}, err
	}

	var on string
	_, err := fmt.Sscanf(l, "turn %s %d,%d through %d,%d", &on, &tx, &ty, &bx, &by)

	return instruction{
		on:     on == "on",
		off:    on == "off",
		toggle: true,
		tx:     tx,
		ty:     ty,
		bx:     bx,
		by:     by,
	}, err
}

func parseInput(r io.Reader) ([]instruction, error) {
	input := []instruction{}

	scanner := bufio.NewScanner(r)
	for scanner.Scan() {
		line := scanner.Text()
		ins, err := parseLine(line)
		if err != nil {
			return nil, fmt.Errorf("'%s': %w", line, err)
		}

		input = append(input, ins)
	}

	_ = scanner.Err()

	return input, nil
}

func part1(ins []instruction) int {
	grid := make([]bool, 1_000_000)
	for _, in := range ins {
		for x := in.tx; x <= in.bx; x++ {
			for y := in.ty; y <= in.by; y++ {
				idx := x*1000 + y

				if in.on {
					grid[idx] = true
				} else if in.off {
					grid[idx] = false
				} else {
					grid[idx] = !grid[idx]
				}
			}
		}
	}

	nLit := 0
	for _, bulb := range grid {
		if bulb {
			nLit += 1
		}
	}

	return nLit
}

func part2(ins []instruction) int {
	grid := make([]int, 1_000_000)
	for _, in := range ins {
		for x := in.tx; x <= in.bx; x++ {
			for y := in.ty; y <= in.by; y++ {
				idx := x*1000 + y

				if in.on {
					grid[idx] += 1
				} else if in.off {
					grid[idx] = max(grid[idx]-1, 0)
				} else {
					grid[idx] += 2
				}
			}
		}
	}

	brightness := 0
	for _, bulb := range grid {
		brightness += bulb
	}

	return brightness
}

func Day6() error {
	f, err := os.Open("internal/day6/day6.txt")
	if err != nil {
		return err
	}
	defer f.Close()

	ins, err := parseInput(f)
	if err != nil {
		return err
	}

	report.ReportAnswers(6, "Probably a Fire Hazard", part1(ins), part2(ins))

	return nil
}
