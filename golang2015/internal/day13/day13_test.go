package day13

import (
	"os"
	"testing"
)

func TestDay13(t *testing.T) {
	f, err := os.Open("day13_test.txt")
	if err != nil {
		t.Error(err)
		return
	}
	defer f.Close()

	n, err := parseInput(f)
	if err != nil {
		t.Error(err)
	}

	hap := findBestHapiness(n)
	if hap != 330 {
		t.Errorf("Expected 330, got %d", hap)
	}
}
