package day2

import (
	"strings"
	"testing"
)

func TestPart1(t *testing.T) {
	test := func(input string, expected int) {
		r := strings.NewReader(input)

		output := part1(parseInput(r))

		if output != expected {
			t.Errorf("part1('%s') equals %d, expected %d", input, output, expected)
		}
	}

	test("2x3x4", 58)
	test("1x1x10", 43)
}

func TestPart2(t *testing.T) {
	test := func(input string, expected int) {
		r := strings.NewReader(input)

		output := part2(parseInput(r))

		if output != expected {
			t.Errorf("part2('%s') equals %d, expected %d", input, output, expected)
		}
	}

	test("2x3x4", 34)
	test("1x1x10", 14)

}
