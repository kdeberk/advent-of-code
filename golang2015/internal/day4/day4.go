package day4

import (
	"crypto/md5"
	"fmt"

	"dberk.nl/golang2015/internal/report"
)

func Day4() error {
	part1, part2 := 0, 0

	md5.New()
	for i := 0; ; i++ {
		sum := md5.Sum(fmt.Appendf([]byte("iwrupvqb"), "%d", i))

		if part1 == 0 {
			if sum[0] == 0 && sum[1] == 0 && sum[2] < 16 {
				part1 = i
				continue
			}
		}

		if sum[0] == 0 && sum[1] == 0 && sum[2] == 0 {
			part2 = i
			break
		}
	}

	report.ReportAnswers(4, "The Ideal Stocking Stuffer", part1, part2)

	return nil
}
