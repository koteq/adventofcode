package main

import (
	"testing"
)

func TestExample(t *testing.T) {
	input := []byte("[9] [*9] [/2] [1->9] [oct] [bksp]")
	got := solve(input)
	want := 4268
	if got != want {
		t.Errorf("got %d; want %d", got, want)
	}
}
