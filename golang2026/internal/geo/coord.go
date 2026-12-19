package geo

import "fmt"

type Coord struct {
	X, Y int
}

func NewCoord(x, y int) Coord {
	return Coord{x, y}
}

func (c Coord) Difference(o Coord) Coord {
	return Coord{X: c.X - o.X, Y: c.Y - o.Y}
}

func (c Coord) Add(o Coord) Coord {
	return Coord{X: c.X + o.X, Y: c.Y + o.Y}
}

func (c Coord) Equal(o Coord) bool {
	return c.X == o.X && c.Y == o.Y
}

func (c Coord) String() string {
	return fmt.Sprintf("%d,%d", c.X, c.Y)
}

func (c Coord) West() Coord {
	return Coord{X: c.X - 1, Y: c.Y}
}

func (c Coord) East() Coord {
	return Coord{X: c.X + 1, Y: c.Y}
}

func (c Coord) North() Coord {
	return Coord{X: c.X, Y: c.Y - 1}
}

func (c Coord) South() Coord {
	return Coord{X: c.X, Y: c.Y + 1}
}

func (c Coord) Neighbors() []Coord {
	return []Coord{c.West(), c.East(), c.South(), c.North()}
}

var West, East, South, North Coord

func init() {
	West = Coord{-1, 0}
	East = Coord{1, 0}
	North = Coord{0, -1}
	South = Coord{0, 1}
}
