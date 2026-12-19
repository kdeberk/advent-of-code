package day7

import (
	"strings"
	"testing"
)

func TestPart1(t *testing.T) {
	test := func(input string, expected uint16) {
		ins, _ := parseInput(strings.NewReader(input))
		c := newCircuit(ins)
		output := c.getSignal("a")

		if expected != output {
			t.Errorf("part1('%s') equals %v, expected %v", input, output, expected)
		}
	}

	test(`123 -> x
456 -> y
x AND y -> a
x OR y -> e
x LSHIFT 2 -> f
y RSHIFT 2 -> g
NOT x -> h
NOT y -> i`, 72)
}
