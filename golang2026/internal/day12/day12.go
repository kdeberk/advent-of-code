package day12

import (
	"fmt"
	"os"
	"strings"

	"dberk.nl/golang2026/internal/geo"
	"dberk.nl/golang2026/internal/report"
)

type door rune
type distances map[door]map[door]int

type room struct {
	name      rune
	w, h      int
	recursive [][]byte
	mundane   [][]byte
}

func (r *room) doors() map[door]geo.Coord {
	return map[door]geo.Coord{
		'W': {X: 0, Y: r.h / 2},
		'E': {X: r.w - 1, Y: r.h / 2},
		'N': {X: r.w / 2, Y: 0},
		'S': {X: r.w / 2, Y: r.h - 1},
	}
}

func readRooms(p string) (map[rune]*room, error) {
	bs, err := os.ReadFile(p)
	if err != nil {
		return nil, err
	}

	rooms := map[rune]*room{}
	for roomFragment := range strings.SplitSeq(string(bs), "\n\n\n") {
		frags := strings.Split(roomFragment, "\n\n")

		var name rune
		fmt.Sscanf(frags[0], "Room \"%c\"", &name)

		var recursive [][]byte
		for l := range strings.SplitSeq(frags[1], "\n") {
			recursive = append(recursive, []byte(l))
		}

		var mundane [][]byte
		for l := range strings.SplitSeq(frags[2], "\n") {
			mundane = append(mundane, []byte(l))
		}

		rooms[name] = &room{
			name:      name,
			w:         len(recursive),
			h:         len(recursive),
			recursive: recursive,
			mundane:   mundane,
		}
	}

	return rooms, nil
}

func calcMundaneDistances(r *room) distances {
	ds := distances{}

	doors := r.doors()
	for entrance := range doors {
		type state struct {
			c geo.Coord
			d int
		}

		visited := map[geo.Coord]int{}

		var cur state
		q := []state{{doors[entrance], 0}}
		for 0 < len(q) {
			cur, q = q[0], q[1:]

			if _, ok := visited[cur.c]; ok {
				continue
			}
			visited[cur.c] = cur.d

			for _, nei := range cur.c.Neighbors() {
				if nei.X < 0 || nei.X == r.w || nei.Y < 0 || nei.Y == r.h {
					continue
				}

				if r.mundane[nei.Y][nei.X] == '#' {
					continue
				}

				if nei.X == 0 || nei.X == (r.w-1) || nei.Y == 0 || nei.Y == (r.h-1) {
				}

				q = append(q, state{nei, cur.d + 1})
			}
		}

		ds[entrance] = map[door]int{}
		for exit := range doors {
			if d, ok := visited[doors[exit]]; ok {
				ds[entrance][exit] = d
			}
		}
	}

	return ds
}

func calcRecursiveDistances(r *room, rds map[rune]distances) distances {
	ds := distances{}

	doors := r.doors()
	for entrance := range doors {
		type state struct {
			c    geo.Coord
			d    door
			dist int
		}

		type loc struct {
			c geo.Coord
			d door
		}

		visited := map[loc]int{}

		var cur state
		q := []state{{doors[entrance], entrance, 0}}
		for 0 < len(q) {
			cur, q = q[0], q[1:]

			k := loc{cur.c, cur.d}
			if _, ok := visited[k]; ok {
				continue
			}
			visited[k] = cur.dist

			curName := rune(r.recursive[cur.c.Y][cur.c.X])

			// Try to enter the opposite door in the next room
			switch cur.d {
			case 'W':
				if 0 < cur.c.X {
					q = append(q, state{cur.c.West(), 'E', cur.dist + 1})
				}
			case 'E':
				if cur.c.X < r.w-1 {
					q = append(q, state{cur.c.East(), 'W', cur.dist + 1})
				}
			case 'N':
				if 0 < cur.c.Y {
					q = append(q, state{cur.c.North(), 'S', cur.dist + 1})
				}
			case 'S':
				if cur.c.Y < r.h-1 {
					q = append(q, state{cur.c.South(), 'N', cur.dist + 1})
				}
			}

			// Try to get to the other doors in this room.
			dists := rds[rune(curName)]
			for exit, d := range dists[cur.d] {
				q = append(q, state{cur.c, exit, cur.dist + d})
			}
		}

		ds[entrance] = map[door]int{}
		for exit := range doors {
			if d, ok := visited[loc{doors[exit], exit}]; ok {
				ds[entrance][exit] = d
			}
		}
	}

	return ds
}

func Day12() error {
	rooms, err := readRooms("internal/day12/day12.txt")
	if err != nil {
		return err
	}

	rDs := map[rune]distances{}
	for _, room := range rooms {
		rDs[room.name] = calcMundaneDistances(room)
	}

	for range 9 {
		nxt := map[rune]distances{}
		for _, r := range rooms {
			nxt[r.name] = calcRecursiveDistances(r, rDs)
		}
		rDs = nxt
	}

	part1 := rDs['T']['W']['E']
	report.ReportAnswers(12, "Unfathomable Workshop", part1, 0)

	return nil
}
