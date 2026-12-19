package main

import (
	"testing"
)

func TestExample(t *testing.T) {
	input := []byte(`acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359
`)
	computor := Computor{2026}
	instructions := parse(input)
	for _, instr := range instructions {
		instr.Run(&computor)
	}
	got := computor.acc
	want := 3545
	if got != want {
		t.Errorf("got %d; want %d", got, want)
	}
}
