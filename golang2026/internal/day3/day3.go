package day3

import (
	"bufio"
	"io"
	"os"

	"dberk.nl/golang2026/internal/report"
)

type forestMap struct {
	w, h  int
	idxss [][]int
	grid  [][]rune
}

func (m *forestMap) isTree(x, y int) bool {
	if x < 0 || x >= m.w || y < 0 || y >= m.h {
		return false
	}

	return m.grid[y][x] == '#'
}

func readMap(r io.Reader) (*forestMap, error) {
	scanner := bufio.NewScanner(r)

	idxss := [][]int{}
	grid := [][]rune{}

	for scanner.Scan() {
		l := scanner.Text()

		idxs := []int{}
		for idx, r := range l {
			if r == '#' {
				idxs = append(idxs, idx)
			}
		}

		grid = append(grid, []rune(l))
		idxss = append(idxss, idxs)
	}

	w := len(grid[0])
	h := len(grid)

	return &forestMap{w, h, idxss, grid}, scanner.Err()
}

func countGridAligned(m *forestMap) int {
	count := 0

	for y, idxs := range m.idxss {
		for jdx, x := range idxs {
			for _, x_ := range idxs[jdx+1:] {
				w := x_ - x
				y_ := y + w

				if m.isTree(x, y_) && m.isTree(x_, y_) {
					count += 1
				}
			}
		}
	}

	return count
}

func countRotated(m *forestMap) int {
	count := 0

	for y0, idxs := range m.idxss {
		for _, x0 := range idxs {
			for x1 := x0 + 1; x1 < m.w; x1 += 1 {
				for y1 := y0 + 1; y1 < m.h; y1 += 1 {
					dx := x1 - x0
					dy := y1 - y0

					x2 := x0 - dy
					y2 := y0 + dx
					x3 := x1 - dy
					y3 := y1 + dx

					if m.isTree(x1, y1) && m.isTree(x2, y2) && m.isTree(x3, y3) {
						count += 1
					}
				}
			}
		}
	}

	return count
}

func Day3() error {
	f, err := os.Open("./internal/day3/day3.txt")
	if err != nil {
		return err
	}

	forestMap, err := readMap(f)
	if err != nil {
		return err
	}

	part1 := countGridAligned(forestMap)
	part2 := part1 + countRotated(forestMap)

	report.ReportAnswers(3, "Foggy Forest", part1, part2)

	return nil
}
