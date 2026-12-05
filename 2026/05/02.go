package main

import "bytes"

func bfs(actions [](func(m *Microwave))) map[int]struct{} {
	queue := []int{0}
	visited := map[int]struct{}{0: {}}

	for len(queue) > 0 {
		pos := queue[0]
		queue = queue[1:]

		for _, action := range actions {
			m := Microwave{pos}
			action(&m)
			newPos := m.display
			_, ok := visited[newPos]
			if !ok {
				visited[newPos] = struct{}{}
				queue = append(queue, newPos)
			}
		}
	}

	return visited
}

func solve2(input []byte) int {
	buttons := bytes.Fields(input)
	var actions [](func(m *Microwave))
	for _, button := range buttons {
		actions = append(actions, Parse(button))
	}

	visited := bfs(actions)

	var sum int
	for num := range visited {
		sum += num
	}
	return sum
}
