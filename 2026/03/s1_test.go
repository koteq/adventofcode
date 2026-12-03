package main

import (
	"testing"
)

func TestExamples(t *testing.T) {
	tests := []struct {
		input []byte
		want  int
	}{
		{input: []byte(`#...#
.....
.....
.....
#...#`), want: 1},
		{input: []byte(`.#..#
.....
.....
.#..#
.....`), want: 1},
		{input: []byte(`.....
.....
.##..
.##..
.....`), want: 1},
		{input: []byte(`#.###
.##.#
##.##
.#.#.
.##.#`), want: 1},
		{input: []byte(`#..#
.##.
.##.
#..#`), want: 2},
		{input: []byte(`#...#
.....
..#.#
.....
#.#.#`), want: 2},
		{input: []byte(`#...#..
.......
..#...#
.......
#...#..
.......
..#...#`), want: 2},
		{input: []byte(`.##..
.##.#
.....
#.##.
..##.`), want: 2},
		{input: []byte(`#.#.#
.....
#.#.#
.....
#.#.#`), want: 5},
		{input: []byte(`#####
#####
#####
#####
#####`), want: 30},
	}
	for _, tt := range tests {
		got := solve(tt.input)
		if got != tt.want {
			t.Errorf("got %d; want %d", got, tt.want)
		}
	}
}
