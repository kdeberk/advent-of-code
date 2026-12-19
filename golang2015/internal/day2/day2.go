package day2

import (
	"bufio"
	"io"
	"os"
	"strconv"
	"strings"

	"dberk.nl/golang2015/internal/report"
)

type box struct {
	l, w, h int
}

func parseLine(l string) box {
	strFragments := strings.Split(l, "x")
	intFragments := make([]int, 3)

	for idx, str := range strFragments {
		i, _ := strconv.Atoi(str)
		intFragments[idx] = i
	}

	return box{
		l: intFragments[0],
		w: intFragments[1],
		h: intFragments[2],
	}
}

func parseInput(r io.Reader) []box {
	input := []box{}

	scanner := bufio.NewScanner(r)
	for scanner.Scan() {
		input = append(input, parseLine(scanner.Text()))
	}

	_ = scanner.Err()
	return input
}

func part1(boxes []box) int {
	total := 0

	for _, box := range boxes {
		a := box.l * box.w
		b := box.w * box.h
		c := box.h * box.l
		smallest := min(a, b, c)

		total += 2*a + 2*b + 2*c + smallest
	}

	return total
}

func part2(boxes []box) int {
	total := 0

	for _, box := range boxes {
		ribbon := min(
			2*(box.w+box.h),
			2*(box.w+box.l),
			2*(box.h+box.l),
		)
		bow := box.w * box.h * box.l

		total += ribbon + bow
	}

	return total
}

func Day2() error {
	f, err := os.Open("internal/day2/day2.txt")
	if err != nil {
		return err
	}
	defer f.Close()

	dimensions := parseInput(f)
	report.ReportAnswers(2, "Not Quite Lisp", part1(dimensions), part2(dimensions))

	return nil
}
