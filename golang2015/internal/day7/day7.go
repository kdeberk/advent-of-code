package day7

import (
	"bufio"
	"fmt"
	"io"
	"os"
	"strconv"
	"strings"

	"dberk.nl/golang2015/internal/report"
)

type operand struct {
	type_   string
	literal uint16
	wire    string
}

type instruction struct {
	left  operand
	right operand
	op    string
	dst   string
}

func parseOperand(s string) operand {
	if n, err := strconv.Atoi(s); err == nil {
		return operand{
			type_:   "literal",
			literal: uint16(n),
		}
	}

	return operand{
		type_: "wire",
		wire:  s,
	}
}

func parseLine(l string) (instruction, error) {
	frags := strings.Split(l, " ")

	switch len(frags) {
	case 3:
		return instruction{
			left: parseOperand(frags[0]),
			op:   "SET",
			dst:  frags[2],
		}, nil

	case 4:
		return instruction{
			left: parseOperand(frags[1]),
			op:   frags[0],
			dst:  frags[3],
		}, nil

	case 5:
		return instruction{
			left:  parseOperand(frags[0]),
			right: parseOperand(frags[2]),
			op:    frags[1],
			dst:   frags[4],
		}, nil
	}

	return instruction{}, fmt.Errorf("could not parse %s", l)
}

func parseInput(r io.Reader) ([]instruction, error) {
	input := []instruction{}

	scanner := bufio.NewScanner(r)
	for scanner.Scan() {
		line := scanner.Text()
		ins, err := parseLine(line)
		if err != nil {
			return nil, err
		}

		input = append(input, ins)
	}

	_ = scanner.Err()

	return input, nil
}

type circuit struct {
	cache map[string]uint16
	wires map[string]instruction
}

func newCircuit(ins []instruction) *circuit {
	cache := map[string]uint16{}
	wires := map[string]instruction{}
	for _, in := range ins {
		wires[in.dst] = in
	}

	return &circuit{cache, wires}
}

func (c *circuit) getSignal(wire string) uint16 {
	getValue := func(op operand) uint16 {
		if op.type_ == "literal" {
			return op.literal
		}

		if val, ok := c.cache[op.wire]; ok {
			return val
		}

		val := c.getSignal(op.wire)
		c.cache[op.wire] = val
		return val
	}

	in := c.wires[wire]
	left := getValue(in.left)

	switch in.op {
	case "SET":
		return left

	case "NOT":
		return ^left

	case "OR":
		right := getValue(in.right)
		return left | right

	case "AND":
		right := getValue(in.right)
		return left & right

	case "LSHIFT":
		right := getValue(in.right)
		return left << right

	case "RSHIFT":
		right := getValue(in.right)
		return left >> right

	default:
		fmt.Println("unknown op", in.op)
		return 0
	}
}

func (c *circuit) resetSignals() {
	c.cache = map[string]uint16{}
}

func Day7() error {
	f, err := os.Open("internal/day7/day7.txt")
	if err != nil {
		return err
	}
	defer f.Close()

	ins, err := parseInput(f)
	if err != nil {
		return err
	}

	c := newCircuit(ins)
	part1 := c.getSignal("a")

	c.resetSignals()
	c.cache["b"] = part1
	part2 := c.getSignal("a")

	report.ReportAnswers(7, "Some Assembly Required", int(part1), int(part2))

	return nil
}
