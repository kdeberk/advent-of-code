package day10

import (
	"cmp"
	"slices"
	"strings"

	"dberk.nl/golang2015/internal/report"
)

var elements map[string]string
var elementOrder []string
var decayed map[string][]string

func init() {
	elements = map[string]string{
		"H":  "22",
		"He": "13112221133211322112211213322112",
		"Li": "312211322212221121123222112",
		"Be": "111312211312113221133211322112211213322112",
		"B":  "1321132122211322212221121123222112",
		"C":  "3113112211322112211213322112",
		"N":  "111312212221121123222112",
		"O":  "132112211213322112",
		"F":  "31121123222112",
		"Ne": "111213322112",
		"Na": "123222112",
		"Mg": "3113322112",
		"Al": "1113222112",
		"Si": "1322112",
		"P":  "311311222112",
		"S":  "1113122112",
		"Cl": "132112",
		"Ar": "3112",
		"K":  "1112",
		"Ca": "12",
		"Sc": "3113112221133112",
		"Ti": "11131221131112",
		"V":  "13211312",
		"Cr": "31132",
		"Mn": "111311222112",
		"Fe": "13122112",
		"Co": "32112",
		"Ni": "11133112",
		"Cu": "131112",
		"Zn": "312",
		"Ga": "13221133122211332",
		"Ge": "31131122211311122113222",
		"As": "11131221131211322113322112",
		"Se": "13211321222113222112",
		"Br": "3113112211322112",
		"Kr": "11131221222112",
		"Rb": "1321122112",
		"Sr": "3112112",
		"Y":  "1112133",
		"Zr": "12322211331222113112211",
		"Nb": "1113122113322113111221131221",
		"Mo": "13211322211312113211",
		"Tc": "311322113212221",
		"Ru": "132211331222113112211",
		"Rh": "311311222113111221131221",
		"Pd": "111312211312113211",
		"Ag": "132113212221",
		"Cd": "3113112211",
		"In": "11131221",
		"Sn": "13211",
		"Sb": "3112221",
		"Te": "1322113312211",
		"I":  "311311222113111221",
		"Xe": "11131221131211",
		"Cs": "13211321",
		"Ba": "311311",
		"La": "11131",
		"Ce": "1321133112",
		"Pr": "31131112",
		"Nd": "111312",
		"Pm": "132",
		"Sm": "311332",
		"Eu": "1113222",
		"Gd": "13221133112",
		"Tb": "3113112221131112",
		"Dy": "111312211312",
		"Ho": "1321132",
		"Er": "311311222",
		"Tm": "11131221133112",
		"Yb": "1321131112",
		"Lu": "311312",
		"Hf": "11132",
		"Ta": "13112221133211322112211213322113",
		"W":  "312211322212221121123222113",
		"Re": "111312211312113221133211322112211213322113",
		"Os": "1321132122211322212221121123222113",
		"Ir": "3113112211322112211213322113",
		"Pt": "111312212221121123222113",
		"Au": "132112211213322113",
		"Hg": "31121123222113",
		"Tl": "111213322113",
		"Pb": "123222113",
		"Bi": "3113322113",
		"Po": "1113222113",
		"At": "1322113",
		"Rn": "311311222113",
		"Fr": "1113122113",
		"Ra": "132113",
		"Ac": "3113",
		"Th": "1113",
		"Pa": "13",
		"U":  "3",
	}

	// Ordering elements by length is important, it stabilizes the decay. For example, there are two 'valid' decays for Sc
	// and we want to make sure we get the one that Conway defined.
	elementOrder = []string{}
	for el := range elements {
		elementOrder = append(elementOrder, el)
	}
	slices.SortFunc(elementOrder, func(a, b string) int {
		return cmp.Compare(len(elements[a]), len(elements[b]))
	})

	decayed = map[string][]string{}
	for el, seq := range elements {
		decayed[el] = decay(lookAndSay(seq))
	}
}

func lookAndSay(s string) string {
	bs := []rune{}

	cnt := 1
	prv := rune(s[0])
	for _, r := range s[1:] {
		if r == prv {
			cnt += 1
			continue
		}

		bs = append(bs, rune('0'+cnt), prv)
		prv = r
		cnt = 1
	}

	bs = append(bs, rune('0'+cnt), prv)

	return string(bs)
}

func decay(s string) []string {
	type state struct {
		els []string
		seq string
	}

	q := []*state{{[]string{}, s}}

	for 0 < len(q) {
		q0 := q[0]
		q = q[1:]

		if len(q0.seq) == 0 {
			return q0.els
		}

		for _, el := range elementOrder {
			prefix := elements[el]
			if !strings.HasPrefix(q0.seq, prefix) {
				continue
			}

			q = append(q, &state{
				els: append(append([]string{}, q0.els...), el),
				seq: q0.seq[len(prefix):],
			})
		}
	}

	return nil
}

func Day10() error {
	input := "1113222113"

	var counts map[string]int

	measureLength := func() int {
		total := 0
		for el, cnt := range counts {
			total += cnt * len(elements[el])
		}
		return total
	}

	els := decay(input)
	counts = map[string]int{}
	for _, el := range els {
		counts[el] += 1
	}

	part1, part2 := 0, 0
	for idx := range 50 {
		nxt := map[string]int{}

		for el, cnt := range counts {
			for _, el := range decayed[el] {
				nxt[el] += cnt
			}
		}

		counts = nxt

		if idx == 39 {
			part1 = measureLength()
		}
	}

	part2 = measureLength()

	report.ReportAnswers(10, "Elves Look, Elves Say", part1, part2)
	return nil
}
