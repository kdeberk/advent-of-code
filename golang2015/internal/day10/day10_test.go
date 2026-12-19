package day10

import "testing"

func TestLookAndSay(t *testing.T) {
	tCs := []struct {
		in       string
		expected string
	}{
		{"1", "11"},
		{"11", "21"},
		{"21", "1211"},
		{"22", "22"},
	}

	for _, tC := range tCs {
		t.Run(tC.in, func(t *testing.T) {
			out := lookAndSay(tC.in)
			if out != tC.expected {
				t.Errorf("lookAndSay(\"%s\") = \"%s\"; expected \"%s\"", tC.in, out, tC.expected)
			}
		})
	}
}
