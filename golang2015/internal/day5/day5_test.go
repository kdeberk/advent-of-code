package day5

import (
	"testing"
)

func TestPart1(t *testing.T) {
	test := func(input string, expected bool) {
		output := part1([]string{input}) == 1

		if expected != output {
			t.Errorf("part1('%s') equals %v, expected %v", input, output, expected)
		}
	}

	test("ugknbfddgicrmopn", true)
	test("aaa", true)
	test("jchzalrnumimnmhp", false)
	test("haegwjzuvuyypxyu", false)
	test("dvszwmarrgswjxmb", false)
}

func TestPart2(t *testing.T) {
	test := func(input string, expected bool) {
		output := part2([]string{input}) == 1

		if output != expected {
			t.Errorf("part2('%s') equals %v, expected %v", input, output, expected)
		}
	}

	test("xyxy", true)
	test("aaa", false)
	test("qjhvhtzxzqqjkmpb", true)
	test("xxyxx", true)
	test("uurcxstgmygtbstg", false)
	test("ieodomkazucvgmuy", false)
}
