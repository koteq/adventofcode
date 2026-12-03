package main

import (
	"testing"
)

func TestExamplesPartTwo(t *testing.T) {
	tests := []struct {
		input []byte
		want  int
	}{
		{input: []byte(`#...#
.....
.....
.....
#...#`), want: 1},
		{input: []byte(`.#...
....#
.....
#....
...#.`), want: 1},
		{input: []byte(`..#..
.....
#...#
.....
..#..`), want: 1},
		{input: []byte(`....#..
.......
#......
.......
......#
.......
..#....`), want: 1},
		{input: []byte(`#..#..#
.......
.......
#..#..#
.......
.......
#..#..#`), want: 6},
		{input: []byte(`..#....
....#..
.#....#
...#...
#....#.
..#....
....#..`), want: 6},
		{input: []byte(`#.###
.##.#
##.##
.#.#.
.##.#`), want: 5},
		{input: []byte(`#######
#######
#######
#######
#######
#######
#######`), want: 196},
	}
	for _, tt := range tests {
		got := solve2(tt.input)
		if got != tt.want {
			t.Errorf("input %s; got %d; want %d", tt.input, got, tt.want)
		}
	}
}
