package day9

import (
	"bufio"
	"fmt"
	"os"
	"slices"

	"dberk.nl/golang2026/internal/geo"
	"dberk.nl/golang2026/internal/report"
)

type grid struct {
	w, h int
	grid [][]byte
}

func (g *grid) valueAt(c geo.Coord) byte {
	if c.X == -1 || c.X == g.w || c.Y == -1 || c.Y == g.h {
		return '#'
	}
	return g.grid[c.Y][c.X]
}

func (g *grid) set(c geo.Coord, b byte) {
	if c.X == -1 || c.X == g.w || c.Y == -1 || c.Y == g.h {
		return
	}
	g.grid[c.Y][c.X] = b
}

func readGrid(p string) (*grid, error) {
	f, err := os.Open(p)
	if err != nil {
		return nil, err
	}

	g := [][]byte{}

	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		l := scanner.Text()

		if len(l) == 0 {
			continue
		}

		g = append(g, []byte(l))
	}

	return &grid{
		w:    len(g[0]),
		h:    len(g),
		grid: g,
	}, scanner.Err()
}

func possibleChoices(g *grid, c geo.Coord) []byte {
	contains := func(r byte, oneOf ...byte) bool {
		return slices.Contains(oneOf, r)
	}

	up := g.valueAt(c.North())
	down := g.valueAt(c.South())
	left := g.valueAt(c.West())
	right := g.valueAt(c.East())

	connectUp := contains(up, 'F', '7', '|')
	connectDown := contains(down, 'J', 'L', '|')
	connectLeft := contains(left, 'F', 'L', '-')
	connectRight := contains(right, 'J', '7', '-')

	switch {
	case connectUp && connectDown:
		return []byte{'|'}
	case connectUp && connectRight:
		return []byte{'L'}
	case connectUp && connectLeft:
		return []byte{'J'}
	case connectLeft && connectRight:
		return []byte{'-'}
	case connectDown && connectLeft:
		return []byte{'7'}
	case connectDown && connectRight:
		return []byte{'F'}
	}

	canGoUp := up == '.' || connectUp
	canGoDown := down == '.' || connectDown
	canGoLeft := left == '.' || connectLeft
	canGoRight := right == '.' || connectRight

	// Add all possible
	possible := map[byte]bool{
		'-': true,
		'|': true,
		'L': true,
		'J': true,
		'F': true,
		'7': true,
	}

	remove := func(opt ...byte) {
		for _, o := range opt {
			possible[o] = false
		}
	}

	if !canGoRight {
		remove('L', 'F', '-')
	}

	if !canGoLeft {
		remove('7', 'J', '-')
	}

	if !canGoDown {
		remove('7', 'F', '|')
	}

	if !canGoUp {
		remove('J', 'L', '|')
	}

	if connectRight {
		remove('|', '7', 'J')
	}

	if connectLeft {
		remove('|', 'F', 'L')
	}

	if connectUp {
		remove('-', 'F', '7')
	}

	if connectDown {
		remove('-', 'L', 'J')
	}

	remaining := []byte{}
	for k, v := range possible {
		if v == true {
			remaining = append(remaining, k)
		}
	}

	return remaining
}

func derivePoints(g *grid) {
	changed := true
	set := func(x, y int, v byte) {
		g.grid[y][x] = v
		changed = true
	}

	for changed {
		changed = false

		for x := 0; x < g.w; x++ {
			for y := 0; y < g.w; y++ {
				if g.grid[y][x] != '.' {
					continue
				}

				possible := possibleChoices(g, geo.NewCoord(x, y))

				if len(possible) == 1 {
					set(x, y, possible[0])
				}
			}
		}
	}
}

func calculateCost(g *grid) int {
	score := 0

	costs := map[byte]int{
		'|': 2,
		'-': 3,
		'F': 5,
		'7': 7,
		'L': 11,
		'J': 13,
	}

	for y := 0; y < g.h; y++ {
		for x := 0; x < g.w; x++ {
			score += costs[g.grid[y][x]] * (1 + y + 1000*x)
		}
	}

	return score
}

func nextPosition(g *grid, c geo.Coord, dir geo.Coord) (geo.Coord, geo.Coord) {
	switch g.valueAt(c) {
	case '-':
		if dir.X == 1 {
			return c.East(), dir
		}
		return c.West(), dir
	case '|':
		if dir.Y == 1 {
			return c.South(), dir
		}
		return c.North(), dir
	case '7':
		if dir.X != 0 {
			return c.South(), geo.South
		}
		return c.West(), geo.West
	case 'L':
		if dir.X != 0 {
			return c.North(), geo.North
		}
		return c.East(), geo.East
	case 'F':
		if dir.X != 0 {
			return c.South(), geo.South
		}
		return c.East(), geo.East
	case 'J':
		if dir.X != 0 {
			return c.North(), geo.North
		}
		return c.West(), geo.West
	case '.':
		return c.Add(dir), dir
	}

	return c, dir
}

func detectLoop(g *grid, start geo.Coord, maxDepth int) bool {
	visited := map[geo.Coord]bool{}

	var n1, n2 geo.Coord
	switch g.valueAt(start) {
	case '-':
		n1, n2 = start.West(), start.East()
	case '|':
		n1, n2 = start.South(), start.North()
	case '7':
		n1, n2 = start.South(), start.West()
	case 'L':
		n1, n2 = start.North(), start.East()
	case 'F':
		n1, n2 = start.South(), start.East()
	case 'J':
		n1, n2 = start.North(), start.West()
	}

	type state struct {
		c, dir geo.Coord
		d      int
	}

	var cur state
	q := []state{{n1, n1.Difference(start), 0}, {n2, n2.Difference(start), 0}}
	for 0 < len(q) {
		cur, q = q[0], q[1:]
		c, dir, d := cur.c, cur.dir, cur.d

		if g.valueAt(c) == '.' {
			return false
		}

		if _, ok := visited[c]; ok {
			return true
		}
		visited[c] = true

		if cur.d == maxDepth {
			continue
		}

		nxt, nxtDir := nextPosition(g, c, dir)
		q = append(q, state{nxt, nxtDir, d + 1})
	}

	return false
}

func detectInvalidNeighbors(g *grid, center geo.Coord) bool {
	for _, nei := range center.Neighbors() {
		if g.valueAt(nei) != '.' {
			continue
		}

		choices := possibleChoices(g, nei)
		if 1 < len(choices) {
			continue
		}

		if len(choices) == 0 {
			return true
		}

		if len(choices) == 1 {
			g.set(nei, choices[0])
			loop := detectLoop(g, nei, 500)
			g.set(nei, '.')

			if loop {
				return true
			}
		}
	}

	return false
}

func derivePointsByRemovingImpossible(g *grid) int {
	nChanged := 0

	for y := 0; y < g.h; y++ {
		for x := 0; x < g.w; x++ {
			c := geo.NewCoord(x, y)

			if g.valueAt(c) != '.' {
				continue
			}

			choices := possibleChoices(g, c)
			if len(choices) == 1 {
				g.set(c, choices[0])
				nChanged += 1
				continue
			}

			remaining := []byte{}
			for _, choice := range choices {
				g.set(c, choice)
				if !detectInvalidNeighbors(g, c) {
					remaining = append(remaining, choice)
				}
			}

			if 1 < len(remaining) {
				g.set(c, '.')
				continue
			}

			g.set(c, remaining[0])
		}
	}

	return nChanged
}

func renderGrid(g *grid, c geo.Coord) {
	fmt.Println()
	for y := range g.h {
		for x := range g.w {
			if x == c.X && y == c.Y {
				fmt.Printf("\033[0;101m%c\033[0;0m", g.grid[y][x])
				continue
			}

			fmt.Printf("%c", g.grid[y][x])
		}
		fmt.Println()
	}
	fmt.Println()
}

func Day9() error {
	g, err := readGrid("internal/day9/day9.txt")
	if err != nil {
		return err
	}

	derivePoints(g)
	part1 := calculateCost(g)
	for 0 < derivePointsByRemovingImpossible(g) {
	}
	part2 := calculateCost(g)

	report.ReportAnswers(9, "Peaceful Parlor", part1, part2)

	return nil
}
