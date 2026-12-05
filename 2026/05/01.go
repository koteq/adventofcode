package main

import (
	"bytes"
	"fmt"
)

func solve(input []byte) int {
	buttons := bytes.Fields(input)
	var actions [](func(m *Microwave))
	for _, button := range buttons {
		actions = append(actions, Parse(button))
	}

	reachable := make(map[int]struct{})
	combinations := AllRepeat(actions, 3)
	for _, combination := range combinations {
		m := Microwave{}
		for _, action := range combination {
			action(&m)
		}
		reachable[m.display] = struct{}{}
	}

	var sum int
	for num := range reachable {
		sum += num
	}

	return sum
}

func main() {
	input := []byte("[/3] [1->9] [1] [*5] [6] [bksp] [0->8] [oct] [*7]")
	answer := solve(input)
	answer2 := solve2(input)

	fmt.Printf("part one %d\npart two %d", answer, answer2)
}
