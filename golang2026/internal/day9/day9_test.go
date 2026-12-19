package day9

import "testing"

func TestValidLine(t *testing.T) {
	for _, l := range []string{
		"F-7#F7",
		"L7|FJ|",
		"FJLJFJ",
		"L7F7L7",
		"FJ|L7|",
		"L-J#LJ",
	} {
		if validLine([]byte(l)) != true {
			t.Errorf("expected %s to be valid", l)
		}
	}
}
