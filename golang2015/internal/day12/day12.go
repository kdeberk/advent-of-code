package day12

import (
	"encoding/json"
	"os"
	"reflect"

	"dberk.nl/golang2015/internal/report"
)

func walk(val any) int {
	switch reflect.TypeOf(val).Kind() {
	case reflect.Float64:
		return int(val.(float64))

	case reflect.Map:
		total := 0
		for _, v := range val.(map[string]any) {
			total += walk(v)
		}
 		return total

	case reflect.Slice:
		total := 0
		for _, el := range val.([]any) {
			total += walk(el)
		}
 		return total

	default:
		return 0
	}
}

func walkIgnoringRed(val any) int {
	switch reflect.TypeOf(val).Kind() {
	case reflect.Float64:
		return int(val.(float64))

	case reflect.Map:
		total := 0
		for _, v := range val.(map[string]any) {
			if str, ok := v.(string); ok && str == "red" {
				return 0
			}

			total += walkIgnoringRed(v)
		}
 		return total

	case reflect.Slice:
		total := 0
		for _, el := range val.([]any) {
			total += walkIgnoringRed(el)
		}
 		return total

	default:
		return 0
	}
}

func Day12() error {
	f, err := os.Open("internal/day12/day12.txt")
	if err != nil {
		return err
	}
	defer f.Close()

	dec := json.NewDecoder(f)
	var doc any
	if err = dec.Decode(&doc); err != nil {
		return err
	}

	part1 := walk(doc)
	part2 := walkIgnoringRed(doc)

	report.ReportAnswers(12, "JSAbacusFramework.io", part1, part2)

	return nil
}
