package day4

import (
	"fmt"
	"reflect"
	"testing"
)

func TestFindCheapest(t *testing.T) {
	type testCase struct {
		in  string
		exp int
	}

	tCs := []testCase{
		{"rgbrgbrgbr", 3},
		{"?rv", 2},
		{"o??v???y", 5},
	}

	for _, tC := range tCs {
		t.Run(fmt.Sprintf("%s", tC.in), func(t *testing.T) {
			got := findCheapest(tC.in)

			if !reflect.DeepEqual(tC.exp, got) {
				t.Errorf("expected %d, got %d", tC.exp, got)
			}
		})
	}
}
