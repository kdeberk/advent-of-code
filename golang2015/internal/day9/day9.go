package day9

import (
	"bufio"
	"io"
	"os"
	"strconv"
	"strings"

	"dberk.nl/golang2015/internal/report"
)

type graph struct {
	nodes []string
	edges map[string]map[string]int
}

func constructGraph(r io.Reader) (*graph, error) {
	uniq := map[string]bool{}
	edges := map[string]map[string]int{}

	scanner := bufio.NewScanner(r)
	for scanner.Scan() {
		line := scanner.Text()

		if len(line) == 0 {
			continue
		}

		frags := strings.Split(line, " ")
		src, dst, rawDist := frags[0], frags[2], frags[4]

		dist, err := strconv.Atoi(rawDist)
		if err != nil {
			return nil, err
		}

		uniq[src] = true
		uniq[dst] = true

		if _, ok := edges[src]; !ok {
			edges[src] = map[string]int{}
		}
		edges[src][dst] = dist

		if _, ok := edges[dst]; !ok {
			edges[dst] = map[string]int{}
		}
		edges[dst][src] = dist
	}

	nodes := make([]string, 0, len(uniq))
	for node := range uniq {
		nodes = append(nodes, node)
	}
	//	sort.Strings(nodes)

	return &graph{
		nodes,
		edges,
	}, scanner.Err()
}

type state struct {
	node string
	vst  map[string]bool
	dst  int
}

func Day9() error {
	f, err := os.Open("internal/day9/day9.txt")
	if err != nil {
		return err
	}
	defer f.Close()

	g, err := constructGraph(f)
	if err != nil {
		return err
	}

	min, max := 1_000, 0

	q := make([]*state, 0, len(g.nodes))

	for _, start := range g.nodes {
		q = append(q, &state{
			node: start,
			vst:  map[string]bool{start: true},
			dst:  0,
		})
	}

	for 0 < len(q) {
		c := q[0]
		q = q[1:]

		if len(c.vst) == len(g.nodes) {
			if c.dst < min {
				min = c.dst
			}

			if max < c.dst {
				max = c.dst
			}

			continue
		}

		for _, nxt := range g.nodes {
			if _, ok := c.vst[nxt]; ok {
				continue
			}

			vst := map[string]bool{nxt: true}
			for n := range c.vst {
				vst[n] = true
			}

			dst := c.dst + g.edges[c.node][nxt]

			q = append(q, &state{nxt, vst, dst})
		}
	}

	report.ReportAnswers(9, "All in a Single Night", min, max)

	return nil
}
