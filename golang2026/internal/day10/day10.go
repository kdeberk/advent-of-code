package day10

import (
	"bufio"
	"os"
	"strings"

	"dberk.nl/golang2026/internal/geo"
	"dberk.nl/golang2026/internal/heap"
	"dberk.nl/golang2026/internal/report"
)

type node struct {
	c     geo.Coord
	d     int
	edges map[byte]*node
}

type maze struct {
	nodes            map[geo.Coord]*node
	robots, shelters []geo.Coord
}

func readMazes(p string) ([]*maze, error) {
	f, err := os.Open(p)
	if err != nil {
		return nil, err
	}

	var ms []*maze
	constructMaze := func(grid [][]byte) *maze {
		ns := map[geo.Coord]*node{}
		robots := []geo.Coord{}
		shelters := []geo.Coord{}

		for y := range len(grid) {
			for x := range len(grid[0]) {
				c := geo.NewCoord(x, y)

				if '#' == grid[y][x] {
					continue
				}

				ns[c] = &node{edges: map[byte]*node{}, c: c}

				switch grid[y][x] {
				case '@':
					robots = append(robots, c)

				case 'S':
					shelters = append(shelters, c)
				}
			}
		}

		visited := map[geo.Coord]bool{}

		var cur geo.Coord
		q := []geo.Coord{}
		for _, c := range shelters {
			q = append(q, c)
		}

		for 0 < len(q) {
			cur, q = q[0], q[1:]

			if _, ok := visited[cur]; ok {
				continue
			}
			visited[cur] = true

			towards := ns[cur]
			for _, dir := range []byte{'L', 'D', 'R', 'U'} {
				var opp byte
				var nei geo.Coord
				switch dir {
				case 'L':
					nei = cur.West()
					opp = 'R'
				case 'R':
					nei = cur.East()
					opp = 'L'
				case 'U':
					nei = cur.North()
					opp = 'D'
				case 'D':
					nei = cur.South()
					opp = 'U'
				}

				if _, ok := visited[nei]; ok {
					continue
				}

				away, ok := ns[nei]
				if !ok {
					continue
				}
				away.d = towards.d + 1

				away.edges[opp] = towards
				towards.edges[dir] = away
				q = append(q, nei)
			}
		}

		return &maze{ns, robots, shelters}
	}

	var grid [][]byte
	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		l := scanner.Text()

		if 0 < len(strings.Trim(l, "\n ")) {
			grid = append(grid, []byte(l))
			continue
		}

		ms = append(ms, constructMaze(grid))
		grid = nil
	}

	ms = append(ms, constructMaze(grid))

	return ms, scanner.Err()
}

func findShelters(m *maze, cs []geo.Coord) int {
	type state struct {
		ns []*node
		d  int
	}

	// gScore[n] is currently known cost of cheapest path from start to n
	gScores := map[string]int{}
	// fScore[n] = gScore[n] + d, represents our best guess to how cheap a path would be
	fScores := map[string]int{}

	gScore := func(key string) int {
		if sc, ok := gScores[key]; ok {
			return sc
		}
		return 100_000
	}

	ns := []*node{}
	for _, c := range cs {
		ns = append(ns, m.nodes[c])
	}

	heuristic := func(ns []*node) int {
		m := 0
		for _, n := range ns {
			m = max(m, n.d)
		}
		return m
	}

	calcKey := func(ns []*node) string {
		ss := []string{}
		for _, n := range ns {
			ss = append(ss, n.c.String())
		}
		return strings.Join(ss, ";")
	}

	allAtShelter := func(ns []*node) bool {
		for _, n := range ns {
			if 0 < n.d {
				return false
			}
		}
		return true
	}

	h := heap.NewHeap[state]()

	key := calcKey(ns)
	h.Push(key, state{ns, 0}, 0)
	fScores[key] = heuristic(ns)
	gScores[key] = 0

	for {
		cur, _, _ := h.Pop()
		ns, d := cur.ns, cur.d

		if allAtShelter(ns) {
			return d
		}

		curKey := calcKey(ns)
		for _, dir := range []byte{'R', 'L', 'D', 'U'} {
			nNs := []*node{}
			for _, n := range ns {
				nei, ok := n.edges[dir]
				if !ok {
					nNs = append(nNs, n)
					continue
				}

				nNs = append(nNs, nei)
			}

			neiKey := calcKey(nNs)

			tentativeGScore := gScore(curKey) + 1
			if tentativeGScore < gScore(neiKey) {
				gScores[neiKey] = tentativeGScore
				fScores[neiKey] = tentativeGScore + heuristic(nNs)

				h.Push(neiKey, state{nNs, d + 1}, fScores[neiKey])
			}
		}
	}
}

func Day10() error {
	ms, err := readMazes("internal/day10/day10.txt")
	if err != nil {
		return err
	}

	part1 := 1
	for _, m := range ms {
		d := 0
		for _, r := range m.robots {
			d += m.nodes[r].d
		}

		part1 *= d
	}

	part2 := 1
	for _, m := range ms {
		part2 *= findShelters(m, m.robots)
	}

	report.ReportAnswers(10, "Icy Expanse", part1, part2)

	return nil
}
