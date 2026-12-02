package main

import (
	"bytes"
	"fmt"
	"os"
)

var waypoints = []byte("roygbv")

type Move struct {
	a, b byte
}

func (m Move) String() string {
	return fmt.Sprintf("%c-%c", m.a, m.b)
}

func buildDistMatrix(waypoints []byte) map[Move]int {
	matrix := make(map[Move]int)
	l := len(waypoints)
	for i, a := range waypoints {
		for j, b := range waypoints {
			matrix[Move{a, b}] = (j - i + l) % l
			if i == j {
				matrix[Move{a, b}] = l
			}
		}
	}
	return matrix
}

func calcDist(program []byte, waypoints []byte) int {
	dist := 0
	distMatrix := buildDistMatrix(waypoints)
	for i, wp := range []byte(program) {
		prevWp := waypoints[0]
		if i > 0 {
			prevWp = program[i-1]
		}
		dist += distMatrix[Move{prevWp, wp}]
	}
	return dist
}

func main() {
	data, err := os.ReadFile("in")
	if err != nil {
		panic(err)
	}
	program := bytes.TrimSpace(data)
	dist := calcDist(program, waypoints)
	dist2 := calcDist(rearrangeForMaxDistance(program, waypoints), waypoints)
	fmt.Printf("part one: %v\npart two: %v", dist, dist2)
}
