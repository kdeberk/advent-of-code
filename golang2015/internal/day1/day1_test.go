package day1

import "testing"

func TestPart1(t *testing.T) {
	test := func(input string, expected int) {
		output := part1(parseInput([]byte(input)))

		if output != expected {
			t.Errorf("part1('%s') equals %d, expected %d", input, output, expected)
		}
	}

	test("(())", 0)
	test("()()", 0)
	test("(((", 3)
	test("(()(()(", 3)
	test("))(((((", 3)
	test("())", -1)
	test("))(", -1)
	test(")))", -3)
	test(")())())", -3)
}

func TestPart2(t *testing.T) {
	test := func(input string, expected int) {
		output := part2(parseInput([]byte(input)))

		if output != expected {
			t.Errorf("part2('%s') equals %d, expected %d", input, output, expected)
		}
	}

	test(")", 1)
	test("()())", 5)
}
