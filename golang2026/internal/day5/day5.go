package day5

import (
	"fmt"
	"os"
	"strconv"
	"strings"

	"dberk.nl/golang2026/internal/report"
)

type microwave struct {
	digits int
}

type button interface {
	press(m microwave) microwave
}

type backspace struct{ txt string }

func (_ backspace) press(m microwave) microwave {
	return microwave{m.digits / 10}
}

type octal struct{ txt string }

func (_ octal) press(m microwave) microwave {
	o := fmt.Sprintf("%o", m.digits)
	d, _ := strconv.Atoi(o)

	return microwave{d}
}

type adder struct {
	txt string
	add int
}

func (b adder) press(m microwave) microwave {
	return microwave{10*m.digits + b.add}
}

type divider struct {
	txt string
	div int
}

func (b divider) press(m microwave) microwave {
	return microwave{m.digits / b.div}
}

type multiplier struct {
	txt string
	mlt int
}

func (b multiplier) press(m microwave) microwave {
	return microwave{m.digits * b.mlt}
}

type replacer struct {
	txt      string
	src, dst rune
}

func (b replacer) press(m microwave) microwave {
	rs := []rune{}
	for _, r := range fmt.Sprintf("%d", m.digits) {
		if r == b.src {
			rs = append(rs, b.dst)
		} else {
			rs = append(rs, r)
		}
	}

	d, _ := strconv.Atoi(string(rs))

	return microwave{d}
}

func readLines(p string) ([]button, error) {
	bs, err := os.ReadFile(p)
	if err != nil {
		return nil, err
	}

	buts := []button{}

	line := strings.Trim(string(bs), " \n")

	for str := range strings.SplitSeq(line, " ") {
		switch str {
		case "[bksp]":
			buts = append(buts, backspace{str})
			continue
		case "[oct]":
			buts = append(buts, octal{str})
			continue
		}

		if len(str) == 6 {
			buts = append(buts, replacer{str, rune(str[1]), rune(str[4])})
			continue
		}

		switch str[1] {
		case '*':
			buts = append(buts, multiplier{str, int(str[2] - '0')})
		case '/':
			buts = append(buts, divider{str, int(str[2] - '0')})
		default:
			buts = append(buts, adder{str, int(str[1] - '0')})
		}
	}

	return buts, nil
}

func sum(bs []button, maxDepth int) int {
	type state struct {
		m microwave
		d int
	}

	seen := map[int]bool{}
	var cur state
	q := []state{{microwave{0}, 0}}
	for 0 < len(q) {
		cur, q = q[0], q[1:]

		if seen[cur.m.digits] {
			continue
		}

		seen[cur.m.digits] = true
		if cur.d == maxDepth {
			continue
		}

		for _, b := range bs {
			nxt := state{b.press(cur.m), cur.d + 1}

			if nxt.m.digits > 9999 {
				continue
			}

			q = append(q, nxt)
		}
	}

	sum := 0
	for k := range seen {
		sum += k
	}

	return sum
}

func Day5() error {
	bs, err := readLines("internal/day5/day5.txt")
	if err != nil {
		return err
	}

	part1 := sum(bs, 3)
	part2 := sum(bs, 100)

	report.ReportAnswers(5, "Rhythmic Factory", part1, part2)

	return nil
}
