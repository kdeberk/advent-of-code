package day3

import (
	"testing"
)

func TestPart1(t *testing.T) {
	test := func(input string, expected int) {
		output := part1([]byte(input))

		if output != expected {
			t.Errorf("part1('%s') equals %d, expected %d", input, output, expected)
		}
	}

	test(">", 2)
	test("^>v<", 4)
	test("^v^v^v^v^v", 2)
}

func TestPart2(t *testing.T) {
	test := func(input string, expected int) {
		output := part2([]byte(input))

		if output != expected {
			t.Errorf("part2('%s') equals %d, expected %d", input, output, expected)
		}
	}

	test("^v", 3)
	test("^>v<", 3)
	test("^v^v^v^v^v", 11)
}
