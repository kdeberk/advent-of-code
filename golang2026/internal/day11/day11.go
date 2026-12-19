package day11

import (
	"bufio"
	"fmt"
	"os"
	"sort"
	"strconv"

	"dberk.nl/golang2026/internal/report"
)

func runInstruction(s string, acc int) int {
	var limit int
	var l, op, r, cmp string

	_, err := fmt.Sscanf(s, "acc = %s %s %s if acc %s %d", &l, &op, &r, &cmp, &limit)
	if err != nil {
		fmt.Sscanf(s, "acc = %s %s %s", &l, &op, &r)
	}

	if limit != 0 && (cmp == ">" && acc <= limit || cmp == "<" && acc >= limit) {
		return acc
	}

	if l == "acc" {
		x, _ := strconv.Atoi(r)
		if op == "-" {
			return acc - x
		}

		return acc + x
	}

	x, _ := strconv.Atoi(l)
	if op == "-" {
		return x - acc
	}

	return x + acc
}

type range_ [2]int

func newRange(n, m int) range_ {
	return range_{min(n, m), max(n, m)}
}

func (r range_) overlap(o range_) bool {
	if o[0] < r[0] {
		return o.overlap(r)
	}

	return o[0] <= r[1] && r[1] <= o[1]
}

func (r range_) adjacent(o range_) bool {
	if o[0] < r[0] {
		return o.adjacent(r)
	}

	return (r[1] + 1) == o[0]
}

func (r range_) merge(o range_) range_ {
	return newRange(r[0], o[1])
}

func (r range_) add(i int) range_ {
	return newRange(r[0]+i, r[1]+i)
}

func (r range_) subtractFrom(i int) range_ {
	return newRange(i-r[0], i-r[1])
}

func (r range_) before(i int) range_ {
	return newRange(r[0], min(r[1], i-1))
}

func (r range_) after(i int) range_ {
	return newRange(max(r[0], i+1), r[1])
}

func (r range_) lessThan(i int) bool {
	return r[0] < i
}

func (r range_) greaterThan(i int) bool {
	return r[1] > i
}

func (r range_) size() int {
	return r[1] - r[0] + 1
}

func revertInstruction(s string, rs []range_) []range_ {
	var limit int
	var l, op, r, cmp string

	_, err := fmt.Sscanf(s, "acc = %s %s %s if acc %s %d", &l, &op, &r, &cmp, &limit)
	if err != nil {
		fmt.Sscanf(s, "acc = %s %s %s", &l, &op, &r)
	}

	var inputs []range_
	for _, output := range rs {
		if l == "acc" {
			// acc = acc +/- N
			x, _ := strconv.Atoi(r)
			if op == "-" {
				return nil
			} else {
				inputs = append(inputs, output.add(-x))
			}
		} else {
			// acc = N +/- acc
			x, _ := strconv.Atoi(l)
			if op == "-" {
				inputs = append(inputs, output.subtractFrom(x))
			} else {
				return nil
			}
		}
	}

	var filtered []range_
	if limit == 0 {
		filtered = inputs
	} else {
		for _, output := range rs {
			// Outputs that satisfy the condition can not bypass the condition
			if cmp == "<" {
				if output[1] < limit {
					// Only use the input instead
					continue
				}

				if output[0] < limit {
					filtered = append(filtered, newRange(limit, output[1]))
					continue
				}

				filtered = append(filtered, output)
				continue
			}

			if output[0] > limit {
				// Only use the input instead
				continue
			}

			if output[1] > limit {
				filtered = append(filtered, newRange(output[0], limit))
				continue
			}

			filtered = append(filtered, output)
		}

		for _, input := range inputs {
			// Inputs that satisfy the condition may pass

			if cmp == "<" {
				if input[1] < limit {
					filtered = append(filtered, input)
					continue
				}

				if input[0] < limit {
					filtered = append(filtered, newRange(input[0], limit-1))
					continue
				}

				continue
			}

			if input[0] > limit {
				filtered = append(filtered, input)
				continue
			}

			if input[1] > limit {
				filtered = append(filtered, newRange(limit+1, input[1]))
				continue
			}
		}
	}

	sort.Slice(filtered, func(idx, jdx int) bool {
		return filtered[idx][0] < filtered[jdx][0]
	})

	var merged []range_
	for idx := 0; idx < len(filtered); idx++ {
		if idx == len(filtered)-1 {
			merged = append(merged, filtered[idx])
			continue
		}

		cur, nxt := filtered[idx], filtered[idx+1]

		if cur.overlap(nxt) || cur.adjacent(nxt) {
			merged = append(merged, cur.merge(nxt))
			idx++
			continue
		}

		merged = append(merged, cur)
	}

	return merged
}

func readInstructions(p string) ([]string, error) {
	f, err := os.Open(p)
	if err != nil {
		return nil, err
	}

	var is []string

	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		l := scanner.Text()
		is = append(is, l)
	}

	return is, scanner.Err()
}

func runInstructions(is []string, acc int) int {
	for _, i := range is {
		acc = runInstruction(i, acc)
	}

	return acc
}

func revertInstructions(is []string, acc int) int {
	rs := []range_{{acc, acc}}

	for idx := len(is) - 1; 0 <= idx; idx-- {
		rs = revertInstruction(is[idx], rs)
	}

	size := 0
	for _, ra := range rs {
		size += ra.size()
	}

	return size
}

func Day11() error {
	is, err := readInstructions("internal/day11/day11.txt")
	if err != nil {
		return err
	}

	part1 := runInstructions(is, 2026)
	part2 := revertInstructions(is, 2026)
	report.ReportAnswers(11, "Sprawling Warehouse", part1, part2)

	return nil
}

// TODO: we need to collapse lines into a single one
// We might end up with a single line that mentions all statements that make it true
