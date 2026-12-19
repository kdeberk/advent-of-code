package day7

import (
	"bufio"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"strconv"
	"strings"

	"dberk.nl/golang2026/internal/geo"
	"dberk.nl/golang2026/internal/report"
)

type expression struct {
	kind string
	l, r *expression
	op   string
	ref  string
	val  int
}

type instructions struct {
	refs   map[string]bool
	xs, ys map[string][]*expression
}

func (e *expression) Z3() string {
	switch e.kind {
	case "constant":
		if e.val < 0 {
			return fmt.Sprintf("(- 0 %d)", -e.val)
		}
		return fmt.Sprintf("%d", e.val)

	case "binary":
		return fmt.Sprintf("(%s %s %s)", e.op, e.l.Z3(), e.r.Z3())

	case "ref":
		return fmt.Sprintf("%s", e.ref)
	}

	fmt.Println("no string for e", e)
	return ""
}

func readLines(p string) (*instructions, error) {
	parseCoord := func(s string) geo.Coord {
		fr := strings.Split(s, ",")
		x, _ := strconv.Atoi(fr[0])
		y, _ := strconv.Atoi(fr[1])
		return geo.NewCoord(x, y)
	}

	constant := func(x int) *expression {
		return &expression{kind: "constant", val: x}
	}

	reference := func(name string) *expression {
		return &expression{kind: "ref", ref: name}
	}

	binaryop := func(op string, l, r *expression) *expression {
		return &expression{kind: "binary", op: op, l: l, r: r}
	}

	f, err := os.Open(p)
	if err != nil {
		return nil, err
	}

	refs := map[string]bool{}
	xs := map[string][]*expression{}
	ys := map[string][]*expression{}

	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		l := scanner.Text()

		fr := strings.Split(l, " ")
		name := fr[0]

		switch len(fr) {
		case 4:
			{
				c := parseCoord(fr[3])
				refs[name] = true
				xs[name] = append(xs[name], constant(c.X))
				ys[name] = append(ys[name], constant(c.Y))
			}

		case 5:
			{
				c := parseCoord(fr[2])
				from := fr[4]
				xs[name] = append(xs[name], binaryop("+", constant(c.X), reference(from)))
				ys[name] = append(ys[name], binaryop("+", constant(c.Y), reference(from)))

				refs[name] = true
				refs[from] = true
			}

		case 6:
			{
				from := min(fr[3], fr[5])
				to := max(fr[3], fr[5])

				expr := binaryop("+", reference(from), binaryop("/", binaryop("-", reference(to), reference(from)), constant(2)))
				xs[name] = append(xs[name], expr)
				ys[name] = append(ys[name], expr)

				refs[name] = true
				refs[from] = true
				refs[to] = true
			}
		}

	}

	return &instructions{refs, xs, ys}, scanner.Err()
}

func solveSet(names []string, refs map[string]bool, exprss map[string][]*expression) (map[string]int, error) {
	f, err := os.OpenFile("/tmp/day7.z3", os.O_CREATE|os.O_WRONLY|os.O_TRUNC, 0777)
	if err != nil {
		return nil, err
	}

	for name := range refs {
		fmt.Fprintf(f, "(declare-const %s Real)\n", name)
	}

	for name, exprs := range exprss {
		for _, expr := range exprs {
			fmt.Fprintf(f, "(assert (= %s %s))\n", name, expr.Z3())
		}
	}
	fmt.Fprint(f, "(check-sat)")
	for _, name := range names {
		fmt.Fprintf(f, "(get-value (%s))", name)
	}
	f.Close()

	cmd := exec.Command("z3", "/tmp/day7.z3")
	out, err := cmd.CombinedOutput()

	lines := strings.Split(string(out), "\n")
	if lines[0] != "sat" {
		return nil, fmt.Errorf("could not solve: %s", lines[0])
	}

	solutions := map[string]int{}
	for _, l := range lines[1:] {
		if l == "" {
			continue
		}

		var name string
		var value int
		fmt.Sscanf(l, "((%s %d.0))", &name, &value)
		solutions[name] = value
	}

	return solutions, nil
}

func solve(names []string, ins *instructions) (map[string]geo.Coord, error) {
	xs, errX := solveSet(names, ins.refs, ins.xs)
	ys, errY := solveSet(names, ins.refs, ins.ys)

	if errX != nil || errY != nil {
		return nil, errors.Join(errX, errY)
	}

	solutions := map[string]geo.Coord{}
	for _, name := range names {
		solutions[name] = geo.NewCoord(xs[name], ys[name])
	}

	return solutions, nil
}

func Day7() error {
	ins, err := readLines("internal/day7/day7.txt")
	if err != nil {
		return err
	}

	solutions, err := solve([]string{"SHOVEL", "X"}, ins)
	if err != nil {
		return err
	}

	part1 := solutions["SHOVEL"].String()
	part2 := solutions["X"].String()
	report.ReportStringAnswers(7, "Lava Flows", part1, part2)

	return nil
}
