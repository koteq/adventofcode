package main

func (p Puzzle) CountSquaresWithRotation() int {
	var count int
	for c, _ := range p.trees {
		for sz := 1; sz <= max(p.width, p.height); sz++ {
			for rt := 0; rt < sz; rt++ {
				_, r := p.trees[Coord{c.x + sz - rt, c.y + rt}]
				_, b := p.trees[Coord{c.x - rt, c.y + sz - rt}]
				_, br := p.trees[Coord{c.x + sz - (2 * rt), c.y + sz}]
				if r && b && br {
					count += 1
				}
			}
		}
	}
	return count
}

func solve2(input []byte) int {
	p := NewPuzzle(input)
	return p.CountSquaresWithRotation()
}
