package main

import (
	"testing"
)

func TestExamplePartTwo(t *testing.T) {
	input := []byte("[9] [*9] [/2] [1->9] [oct] [bksp]")
	got := solve2(input)
	want := 35332647
	if got != want {
		t.Errorf("got %d; want %d", got, want)
	}
}
