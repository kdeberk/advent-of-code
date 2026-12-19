package day4

import (
	"bufio"
	"io"
	"os"

	"dberk.nl/golang2026/internal/report"
)

func readLines(r io.Reader) ([]string, error) {
	ss := []string{}
	scanner := bufio.NewScanner(r)

	for scanner.Scan() {
		ss = append(ss, scanner.Text())
	}

	return ss, scanner.Err()
}

func findCheapest(str string) int {
	for len_ := 1; ; len_++ {
		for off := 0; off <= len_; off++ {

			// we need to also iterate over all i <= l
			// make sure that all str[i*j] == str[i*j']

			p := '?'

			for i := 0; ; i++ {
				idx := off + i*len_
				if len(str) <= idx {
					break
				}

				r := rune(str[idx])

				if p == '?' && r != '?' {
					p = r
					continue
				}

				if p == '?' || r == '?' {
					continue
				}

				if r != p {
					goto noMatch
				}
			}
		}

		return len_

	noMatch:
	}
}

func Day4() error {
	f, err := os.Open("./internal/day4/day4.txt")
	if err != nil {
		return err
	}

	lines, err := readLines(f)
	if err != nil {
		return err
	}

	part1 := 0
	var long string
	for _, line := range lines {
		part1 += findCheapest(line)
		long += line
	}

	part2 := findCheapest(long)

	report.ReportAnswers(4, "Perilous Pier", part1, part2)

	return nil
}
