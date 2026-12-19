package main

import (
	"bytes"
	"container/heap"
	"fmt"
	"slices"
	"strings"
)

type Item struct {
	pos      []Coord
	priority int
}

// See https://pkg.go.dev/container/heap
type MinHeap []*Item

func (pq MinHeap) Len() int {
	return len(pq)
}

func (pq MinHeap) Less(i, j int) bool {
	return pq[i].priority < pq[j].priority
}

func (pq MinHeap) Swap(i, j int) {
	pq[i], pq[j] = pq[j], pq[i]
}

func (pq *MinHeap) Push(x any) {
	*pq = append(*pq, x.(*Item))
}

func (pq *MinHeap) Pop() any {
	old := *pq
	n := len(old)
	x := old[n-1]
	old[n-1] = nil
	*pq = old[:n-1]
	return x
}

func hash(cs []Coord) string {
	elems := make([]string, len(cs))
	for i, c := range cs {
		elems[i] = fmt.Sprintf("%d:%d", c.x, c.y)
	}
	return strings.Join(elems, ",")
}

func (p Path) AdjacentBroadcast(robots []Coord) [][]Coord {
	robotsLen := len(robots)
	results := make([][]Coord, 4)
	for i, offset := range []Coord{{1, 0}, {0, 1}, {-1, 0}, {0, -1}} {
		result := make([]Coord, robotsLen)
		for j, robot := range robots {
			newPos := Coord{robot.x + offset.x, robot.y + offset.y}
			_, ok := p[newPos]
			if ok {
				result[j] = newPos
			} else {
				result[j] = robot
			}
		}
		results[i] = result
	}
	return results
}

func abs(i int) int {
	if i < 0 {
		return -i
	}
	return i
}

func (r *Region) h(pos []Coord) int {
	toShelters := make([]int, len(pos))
	for i, p := range pos {
		s := r.shelters[i]
		manhattan := abs(p.x-s.x) + abs(p.y-s.y)
		toShelters[i] = manhattan
	}
	return slices.Max(toShelters)
}

func (r *Region) Sheltered(pos []Coord) bool {
	sheltered := true
	for i, p := range pos {
		if s := r.shelters[i]; p != s {
			sheltered = false
		}
	}
	return sheltered
}

// TODO
// this naive BFS works with small number of robots
// it fails on the second puzzle where there ^12 robots
// I think A* (Dejkstra with heuristic) should solve it
// just need to replace the queue with a priority one
// References:
// https://en.wikipedia.org/wiki/A*_search_algorithm
// https://www.redblobgames.com/pathfinding/a-star/introduction.html
// https://www.geeksforgeeks.org/artificial-intelligence/a-algorithm-and-its-heuristic-search-strategy-in-artificial-intelligence/
func (r *Region) ShortestBroadcastPathToShelter() int {
	queue := MinHeap{&Item{r.robots, 0}}
	dists := map[string]int{hash(r.robots): 0}
	for queue.Len() > 0 {
		curr := heap.Pop(&queue).(*Item)
		if r.Sheltered(curr.pos) {
			return dists[hash(curr.pos)]
		}
		for _, adj := range r.path.AdjacentBroadcast(curr.pos) {
			adjh := hash(adj)
			new_dist := dists[hash(curr.pos)] + 1
			if prev_dist, ok := dists[adjh]; !ok || new_dist < prev_dist {
				dists[adjh] = new_dist
				priority := new_dist + r.h(adj)
				heap.Push(&queue, &Item{adj, priority})
			}
		}
	}
	panic("path not found")
}

func solve2(input []byte) int {
	input = bytes.TrimSpace(input)
	var regions []Region
	for regInput := range bytes.SplitSeq(input, []byte("\n\n")) {
		regions = append(regions, *NewRegion(bytes.Fields(regInput)))
	}
	answer := 1
	for _, region := range regions {
		shortest := region.ShortestBroadcastPathToShelter()
		answer *= shortest
		// fmt.Printf("Region %d, shortest %d\n", i, shortest)
	}
	return answer
}
