package report

import "fmt"

func ReportAnswers(day int, title string, part1, part2 int) {
	fmt.Printf("Day %d: %s\n\tPart 1: %d\n\tPart 2: %d\n", day, title, part1, part2)
}

func ReportStringAnswers(day int, title string, part1, part2 string) {
	fmt.Printf("Day %d: %s\n\tPart 1: %s\n\tPart 2: %s\n", day, title, part1, part2)
}
