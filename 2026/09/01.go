package main

import (
	"bytes"
	"fmt"
	"maps"
	"os"
	"slices"
	"strings"
)

type Direction byte

const (
	Above Direction = iota
	Below
	Left
	Right
)

var toOpposite = map[Direction]Direction{
	Above: Below,
	Below: Above,
	Left:  Right,
	Right: Left,
}

func (d Direction) Opposite() Direction {
	return toOpposite[d]
}

type Tile byte

const (
	Obstruction Tile = 0b0000
	NoConnection

	Damaged Tile = 0b1111
	AnyConnection
)

var toTile = map[byte]Tile{
	'#': 0b0000,
	'.': 0b1111,
	'|': 0b0011,
	'-': 0b1100,
	'F': 0b1010,
	'7': 0b0110,
	'L': 0b1001,
	'J': 0b0101,
}

var validTiles = slices.Collect(maps.Values(toTile))

func InvertMap[K, V comparable](m map[K]V) map[V]K {
	inv := make(map[V]K, len(m))
	for k, v := range m {
		inv[v] = k
	}
	return inv
}

var tileToByte = InvertMap(toTile)

var tileToPrintTime = map[Tile]int{
	toTile['|']: 2,
	toTile['-']: 3,
	toTile['F']: 5,
	toTile['7']: 7,
	toTile['L']: 11,
	toTile['J']: 13,
}

func (t Tile) Set(d Direction) Tile {
	t |= 1 << d
	return t
}

func (t Tile) UnSet(d Direction) Tile {
	t &^= 1 << d
	return t
}

func (t Tile) Has(d Direction) bool {
	return t&(1<<d) != 0
}

func (t Tile) IsValid() bool {
	return slices.Contains(validTiles, t)
}

func (t Tile) String() string {
	return string(tileToByte[t])
}

func ParseTile(input byte) Tile {
	tile, ok := toTile[input]
	if !ok {
		panic(fmt.Sprintf("Invalid tile '%s'", string(input)))
	}
	return tile
}

type Mainboard struct {
	tiles         [][]Tile
	width, height int
}

func ParseMainboard(input []byte) *Mainboard {
	input = bytes.TrimSpace(input)
	lines := bytes.Fields(input)
	height := len(lines)
	width := len(lines[0])

	tiles := make([][]Tile, height)
	for y, line := range lines {
		tiles[y] = make([]Tile, width)
		for x, b := range line {
			tiles[y][x] = ParseTile(b)
		}
	}

	return &Mainboard{tiles, width, height}
}

func (mb *Mainboard) TryConnect(x, y int) bool {
	if mb.tiles[y][x] != Damaged {
		return false
	}

	connA := Tile(0)
	connB := Tile(0)
	for _, d := range []Direction{Above, Below, Left, Right} {
		ox, oy := 0, 0
		switch {
		case d == Above && y > 0:
			oy = -1
		case d == Below && y < mb.height-1:
			oy = 1
		case d == Left && x > 0:
			ox = -1
		case d == Right && x < mb.width-1:
			ox = 1
		default:
			continue
		}
		t := mb.tiles[y+oy][x+ox]
		if t.Has(d.Opposite()) {
			connA = connA.Set(d)
			if t != Damaged {
				connB = connB.Set(d)
			}
		}
	}

	for _, c := range []Tile{connA, connB} {
		if c != NoConnection && c != AnyConnection && c.IsValid() {
			// fmt.Printf("Connect %s -> %s at %d:%d\n", mb.tiles[y][x], c, x, y)
			mb.tiles[y][x] = c
			return true
		}
	}

	return false
}

func (mb *Mainboard) ConnectDamaged() {
	changed := true
	for changed {
		changed = false
		for y, row := range mb.tiles {
			for x := range row {
				changed = changed || mb.TryConnect(x, y)
			}
		}
	}
}

func (mb *Mainboard) PrintTime() int {
	totalTime := 0
	for y, row := range mb.tiles {
		for x, t := range row {
			time, ok := tileToPrintTime[t]
			if ok {
				mult := 1 + y + x*1000
				totalTime += time * mult
			}
		}
	}
	return totalTime
}

func (mb *Mainboard) String() string {
	var lines []string
	for _, row := range mb.tiles {
		line := make([]byte, mb.width)
		for x, t := range row {
			line[x] = tileToByte[t]
		}
		lines = append(lines, string(line))
	}
	return strings.Join(lines, "\n")
}

func solve(input []byte) int {
	mb := ParseMainboard(input)
	mb.ConnectDamaged()
	return mb.PrintTime()
}

func main() {
	input, err := os.ReadFile("in")
	if err != nil {
		panic(err)
	}
	answer := solve(input)
	fmt.Printf("part one %d\n", answer)
}
