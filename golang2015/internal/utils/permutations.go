package utils

import (
	"slices"
	"strings"
)

// Implementation of Knuths L algorithm
func Permutations(a []string) func(func([]string) bool) {
	a = append([]string{}, a...)
	slices.Sort(a)

	return func(yield func([]string) bool) {
		n := len(a) - 1

		for {
			j := n - 1

			for greaterThanOrEqual(a[j], a[j+1]) {
				j -= 1
				if j < 0 {
					return
				}
			}

			l := n
			for greaterThanOrEqual(a[j], a[l]) {
				l -= 1
			}
			a[j], a[l] = a[l], a[j]
			yield(a)

			k := j + 1
			l = n
			for k < l {
				a[k], a[l] = a[l], a[k]
				yield(a)

				k += 1
				l -= 1
			}
		}
	}
}

func greaterThanOrEqual(a, b string) bool {
	return strings.Compare(a, b) >= 1
}
