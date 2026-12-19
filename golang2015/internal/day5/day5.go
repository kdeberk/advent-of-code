package day5

import (
	"fmt"
	"os"
	"strings"

	"dberk.nl/golang2015/internal/report"
)

func part1(lines []string) int {
	isNice := func(l string) bool {
		nVowels := 0
		hasDoubleLetters := false

		prev := rune(0)
		for _, r := range l {
			if r == 'a' || r == 'e' || r == 'i' || r == 'o' || r == 'u' {
				nVowels += 1
			}

			if r == prev {
				hasDoubleLetters = true
			}

			pair := fmt.Sprintf("%c%c", prev, r)
			if pair == "ab" || pair == "cd" || pair == "pq" || pair == "xy" {
				return false
			}

			prev = r
		}

		return nVowels >= 3 && hasDoubleLetters
	}

	nNice := 0
	for _, l := range lines {
		if isNice(l) {
			nNice += 1
		}
	}

	return nNice
}

func part2(lines []string) int {
	isNice := func(l string) bool {
		pairs := map[string]bool{}

		hasRepeat := false
		hasPair := false

		prev, prev2 := rune(0), rune(0)
		prevPair := ""

		for _, r := range l {
			if r == prev2 {
				hasRepeat = true
			}

			pair := fmt.Sprintf("%c%c", prev, r)
			if pairs[pair] {
				hasPair = true
			}
			// store pair an iteration later, to prevent matching on overlapping pairs.
			pairs[prevPair] = true

			prev2, prev = prev, r
			prevPair = pair
		}

		return hasPair && hasRepeat
	}

	nNice := 0
	for _, l := range lines {
		if isNice(l) {
			nNice += 1
		}
	}

	return nNice
}

func Day5() error {
	bs, err := os.ReadFile("internal/day5/day5.txt")
	if err != nil {
		return err
	}

	lines := strings.Split(string(bs), "\n")
	report.ReportAnswers(5, "Doesn't He Have Intern-Elves For This?", part1(lines), part2(lines))

	return nil
}
