package day14

import (
	"fmt"
	"testing"
)

func TestDay13(t *testing.T) {
	type testCase struct {
		r *reindeer
		nsec int
		exp int
	}

	tCs := []testCase{
		{ &reindeer{ "Comet", 10, 14, 127 }, 1000, 1120 },
		{ &reindeer{ "Vixen", 11, 16, 162 }, 1000, 1056 },
	}

	for _, tC := range tCs {
		t.Run(fmt.Sprintf("%s running for %d secs", tC.r.name, tC.nsec), func (t *testing.T) {
			got := oldMeasure(tC.r, tC.nsec)

			if got != tC.exp {
				t.Errorf("expected %d, got %d", tC.exp, got)
			}
		})
	}
}
