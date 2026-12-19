package main

import (
	"bytes"
	"fmt"
	"math"
	"os"
	"slices"
)

type Coord struct {
	x, y int
}

type Path map[Coord]struct{}

func (p Path) Adjacent(at Coord) []Coord {
	var adj []Coord
	for _, offset := range []Coord{{1, 0}, {0, 1}, {-1, 0}, {0, -1}} {
		pos := Coord{at.x + offset.x, at.y + offset.y}
		_, ok := p[pos]
		if ok {
			adj = append(adj, pos)
		}
	}
	return adj
}

type Region struct {
	path     Path
	robots   []Coord
	shelters []Coord
}

func NewRegion(input [][]byte) *Region {
	r := Region{path: make(Path)}
	for y, row := range input {
		for x, chr := range row {
			if chr == '.' || chr == '@' || chr == 'S' {
				pos := Coord{x, y}
				r.path[pos] = struct{}{}
				if chr == '@' {
					r.robots = append(r.robots, pos)
				} else if chr == 'S' {
					r.shelters = append(r.shelters, pos)
				}
			}
		}
	}
	return &r
}

func (r *Region) FewestInstructions() int {
	total := 0
	for _, robot := range r.robots {
		total += r.ShortestPathToShelter(robot)
	}
	return total
}

func (r *Region) ShortestPathToShelter(src Coord) int {
	type State struct {
		pos  Coord
		dist int
	}
	result := math.MaxInt
	queue := []State{{src, 0}}
	visited := map[Coord]struct{}{}
	for len(queue) > 0 {
		curr := queue[0]
		queue = queue[1:]
		for _, adj := range r.path.Adjacent(curr.pos) {
			if _, ok := visited[adj]; !ok {
				dist := curr.dist + 1
				visited[adj] = struct{}{}
				queue = append(queue, State{adj, dist})
				if slices.Contains(r.shelters, adj) {
					result = min(result, dist)
				}
			}
		}
	}
	return result
}

func solve(input []byte) int {
	input = bytes.TrimSpace(input)
	var regions []Region
	for regInput := range bytes.SplitSeq(input, []byte("\n\n")) {
		regions = append(regions, *NewRegion(bytes.Fields(regInput)))
	}
	answer := 1
	for _, region := range regions {
		answer *= region.FewestInstructions()
	}
	return answer
}

func main() {
	input, err := os.ReadFile("in")
	if err != nil {
		panic(err)
	}
	answer := solve(input)
	answer2 := solve2(input)
	fmt.Printf("part one %d\npart two %d\n", answer, answer2)
}
