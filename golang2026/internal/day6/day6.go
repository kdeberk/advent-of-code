package day6

import (
	"bufio"
	"fmt"
	"os"
	"strconv"
	"strings"

	"dberk.nl/golang2026/internal/geo"
	"dberk.nl/golang2026/internal/report"
)

type graph struct {
	edges map[int]map[int]bool
}

func readLines(p string) (*graph, error) {
	f, err := os.Open(p)
	if err != nil {
		return nil, err
	}

	edges := map[int]map[int]bool{}
	link := func(e0, e1 int) {
		if _, ok := edges[e0]; !ok {
			edges[e0] = map[int]bool{}
		}
		edges[e0][e1] = true
	}

	scanner := bufio.NewScanner(f)
	for scanner.Scan() {
		l := scanner.Text()

		fr := strings.Split(l, "-")
		n0, err := strconv.Atoi(fr[0])
		if err != nil {
			return nil, err
		}

		for s := range strings.SplitSeq(fr[1], ",") {
			n1, err := strconv.Atoi(s)
			if err != nil {
				return nil, err
			}

			link(n0, n1)
			link(n1, n0)
		}
	}

	return &graph{edges}, scanner.Err()
}

type corners []int

func findCorners(g *graph) corners {
	corners := corners{}

	for n, es := range g.edges {
		if len(es) == 2 {
			corners = append(corners, n)
		}
	}

	return corners
}

// maps corners to nodes to distances to the corners
type distances map[int]map[int]int

func calcDistances(g *graph, cs corners) distances {
	dss := distances{}

	for _, c := range cs {
		ds := map[int]int{}

		type state struct {
			pos, d int
		}

		var cur state
		q := []state{{c, 0}}
		for 0 < len(q) {
			cur, q = q[0], q[1:]

			if _, ok := ds[cur.pos]; ok {
				continue
			}

			ds[cur.pos] = cur.d
			for nei := range g.edges[cur.pos] {
				q = append(q, state{nei, cur.d + 1})
			}
		}

		dss[c] = ds
	}

	return dss
}

func findCenter(g *graph, dss distances) int {
	for n := range g.edges {
		d := -1

		for _, ds := range dss {
			switch {
			case d == -1:
				d = ds[n]
			case d != ds[n]:
				goto nextNode
			}
		}

		return n
	nextNode:
	}

	return -1
}

func labelCoords(g *graph, dss distances, tl, tr int) map[int]geo.Coord {
	coords := map[int]geo.Coord{}

	type state struct {
		pos, x, y int
	}

	var cur state
	q := []state{{tl, 0, 0}}
	for 0 < len(q) {
		cur, q = q[0], q[1:]

		if _, ok := coords[cur.pos]; ok {
			continue
		}

		coords[cur.pos] = geo.NewCoord(cur.x, cur.y)

		dTr := dss[tr][cur.pos]
		for nei := range g.edges[cur.pos] {
			dTr_ := dss[tr][nei]

			if dTr < dTr_ {
				// We're moving away from top right
				q = append(q, state{nei, cur.x, cur.y + 1})
			} else {
				q = append(q, state{nei, cur.x + 1, cur.y})
			}
		}
	}

	return coords
}

func Day6() error {
	g, err := readLines("internal/day6/day6.txt")
	if err != nil {
		return err
	}

	cs := findCorners(g)
	dss := calcDistances(g, cs)
	part1 := findCenter(g, dss)
	part2 := ""

	light1 := geo.NewCoord(30, 47)
	light2 := geo.NewCoord(59, 29)
	dLights := light2.Difference(light1)

	for _, tl := range cs {
		for _, tr := range cs {
			coords := labelCoords(g, dss, tl, tr)

			dCoords := coords[2].Difference(coords[1])

			if dCoords.Equal(dLights) {
				o := light1.Difference(coords[1])
				x := coords[2026].Add(o)
				part2 = x.String()
				goto report
			}
		}
	}

report:
	report.ReportStringAnswers(6, "Obscured Airfield", fmt.Sprint(part1), part2)

	return nil
}

// TODO: swap x and y
