package main

import (
	"fmt"
	"os"

	"dberk.nl/golang2015/internal/day1"
	"dberk.nl/golang2015/internal/day10"
	"dberk.nl/golang2015/internal/day11"
	"dberk.nl/golang2015/internal/day12"
	"dberk.nl/golang2015/internal/day13"
	"dberk.nl/golang2015/internal/day14"
	"dberk.nl/golang2015/internal/day15"
	"dberk.nl/golang2015/internal/day2"
	"dberk.nl/golang2015/internal/day3"
	"dberk.nl/golang2015/internal/day4"
	"dberk.nl/golang2015/internal/day5"
	"dberk.nl/golang2015/internal/day6"
	"dberk.nl/golang2015/internal/day7"
	"dberk.nl/golang2015/internal/day8"
	"dberk.nl/golang2015/internal/day9"
)

func main() {
	days := [](func() error){
		day1.Day1,
		day2.Day2,
		day3.Day3,
		day4.Day4,
		day5.Day5,
		day6.Day6,
		day7.Day7,
		day8.Day8,
		day9.Day9,
		day10.Day10,
		day11.Day11,
		day12.Day12,
		day13.Day13,
		day14.Day14,
		day15.Day15,
	}

	for idx, fn := range days {
		if idx == 3 {
			// Day4 is slow
			continue
		}

		if err := fn(); err != nil {
			fmt.Fprintf(os.Stderr, "Day %d: %s\n", idx+1, err.Error())
			os.Exit(1)
		}
	}
}
