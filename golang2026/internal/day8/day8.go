package day8

import (
	"math"

	"dberk.nl/golang2026/internal/report"
)

func valueAt(seed string, i int) byte {
	if i < len(seed) {
		return seed[i]
	}

	i -= len(seed)
	n := int((math.Sqrt(1+float64(i*8)) - 1) / 2)
	start := ((n + 1) * n) / 2
	pos := i - start

	return valueAt(seed, 2*n-pos)
}

func passwordAt(seed string, start, l int) string {
	bs := make([]byte, 0, l)

	for i := start - 1; i < start+l-1; i++ {
		bs = append(bs, valueAt(seed, i))
	}

	return string(bs)
}

func Day8() error {
	seed := "rqfdhsgw"
	start := 1298
	length := 16

	part1 := passwordAt(seed, start, length)
	part2 := passwordAt(seed, start+100000000000000, length)

	report.ReportStringAnswers(8, "Word Pass", part1, part2)

	return nil
}
