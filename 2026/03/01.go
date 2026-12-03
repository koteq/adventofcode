package main

import (
	"bytes"
	"fmt"
	"os"
)

type Puzzle struct {
	trees  map[Coord]struct{}
	width  int
	height int
}

type Coord struct {
	x, y int
}

func NewPuzzle(input []byte) *Puzzle {
	width := bytes.IndexByte(input, '\n')
	height := len(input) / width
	trees := make(map[Coord]struct{})
	for i, b := range input {
		if b == '#' {
			x := i % (width + 1)
			y := i / (width + 1)
			trees[Coord{x, y}] = struct{}{}
		}
	}
	return &Puzzle{trees, width, height}
}

func (p Puzzle) CountGridAllignedSquares() int {
	var count int
	for c, _ := range p.trees {
		for sz := 1; sz < min(p.width-c.x, p.height-c.y); sz++ {
			_, r := p.trees[Coord{c.x + sz, c.y}]
			_, b := p.trees[Coord{c.x, c.y + sz}]
			_, br := p.trees[Coord{c.x + sz, c.y + sz}]
			if r && b && br {
				count += 1
			}
		}
	}
	return count
}

func solve(input []byte) int {
	p := NewPuzzle(input)
	return p.CountGridAllignedSquares()
}

func main() {
	input, err := os.ReadFile("in")
	if err != nil {
		panic(err)
	}
	solution := solve(input)
	fmt.Print(solution)
}
