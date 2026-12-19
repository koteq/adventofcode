package main

import (
	"bytes"
	"fmt"
	"os"
	"strconv"
)

type Instruction struct {
	fields [][]byte
}

func NewInstruction(input []byte) Instruction {
	return Instruction{bytes.Fields(input)}
}

func (op Instruction) Run(c *Computor) {
	if len(op.fields) > 5 {
		y, _ := strconv.Atoi(string(op.fields[8]))
		if op.fields[7][0] == '<' {
			if c.acc >= y {
				return
			}
		} else {
			if c.acc <= y {
				return
			}
		}
	}

	if op.fields[3][0] == '+' {
		x, _ := strconv.Atoi(string(op.fields[4]))
		c.acc += x
	} else {
		x, _ := strconv.Atoi(string(op.fields[2]))
		c.acc = x - c.acc
	}
}

type Computor struct {
	acc int
}

func (c *Computor) Run(instructions []Instruction) {
	for _, instr := range instructions {
		instr.Run(c)
	}
}

func parse(input []byte) []Instruction {
	input = bytes.TrimSpace(input)
	lines := bytes.Lines(input)
	var result []Instruction
	for line := range lines {
		result = append(result, NewInstruction(line))
	}
	return result
}

func solve(input []byte) int {
	computor := Computor{2026}
	instructions := parse(input)
	for _, instr := range instructions {
		instr.Run(&computor)
	}
	return computor.acc
}

func main() {
	input, err := os.ReadFile("in")
	if err != nil {
		panic(err)
	}
	answer := solve(input)
	fmt.Printf("part one %d\n", answer)
}
