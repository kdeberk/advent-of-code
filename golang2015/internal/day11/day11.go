package day11

import (
	"dberk.nl/golang2015/internal/report"
)

const alphabet = "abcdefghjkmnpqrstuvwx"

var suffixes []string

func init() {
	suffixes = []string{}
	for _, r := range alphabet {
		suffixes = append(suffixes, string([]rune{r, r, r + 1, r + 2, r + 2}))
	}
}

func isBiggerThan(pw1, pw2 []byte) bool {
	for idx := range len(pw1) {
		c1, c2 := pw1[idx], pw2[idx]
		switch {
		case c1 < c2:
			return false
		case c1 > c2:
			return true
		}
	}

	return false
}

func incPrefix(prefix []byte) []byte {
	for idx := len(prefix) - 1; 0 <= idx; idx-- {
		if prefix[idx] == 'z' {
			prefix[idx] = 'a'
			continue
		}

		prefix[idx] += 1
		break
	}

	return prefix
}

func nxtPassword(pw []byte) []byte {
	prefix := append([]byte{}, pw[:3]...)

	for {
		for _, suffix := range suffixes {
			cand := append(prefix, suffix...)
			if isBiggerThan(cand, pw) {
				return cand
			}
		}

		incPrefix(prefix)
	}
}

func Day11() error {
	input := "hxbxwxba"
	part1 := nxtPassword([]byte(input))
	part2 := nxtPassword(part1)

	report.ReportStringAnswers(11, "Corporate Policy", string(part1), string(part2))
	return nil
}
