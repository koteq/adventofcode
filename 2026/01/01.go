package main

import (
	"fmt"
	"os"
	"slices"
	"strconv"
	"strings"
)

func parse(input string) []int {
	var ids []int
	lines := strings.Split(strings.TrimSpace(input), "\n")
	for _, line := range lines {
		id, err := strconv.Atoi(line)
		if err != nil {
			panic(err)
		}
		ids = append(ids, id)
	}
	return ids
}

func mostCommon(train []int, n int) []int {
	m := make(map[int]int)
	for _, id := range train {
		m[id] += 1
	}

	keys := make([]int, 0, len(m))
	for k := range m {
		keys = append(keys, k)
	}

	slices.SortStableFunc(keys, func(a, b int) int {
		return m[b] - m[a]
	})

	return keys
}

func solve(ids []int) int {
	return ids[0] * ids[1] * ids[2]
}

func main() {
	input, err := os.ReadFile("in")
	if err != nil {
		panic(err)
	}
	train := parse(string(input))
	ids := mostCommon(train, 3)
	answer := solve(ids)
	answer2 := solve2(ids)
	fmt.Printf("answer: %v\nanswer 2: %v\n", answer, answer2)
}
