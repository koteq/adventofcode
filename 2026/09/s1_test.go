package main

import (
	"fmt"
	"testing"
)

func TestConnectDamaged(t *testing.T) {
	input := []byte(`...#..
......
F...F.
L..7..
......
...#..`)
	mb := ParseMainboard(input)
	mb.ConnectDamaged()

	want := `F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ`
	got := fmt.Sprintf("%s", mb)
	if got != want {
		t.Errorf("got:\n%s\n\nwant:\n%s", got, want)
	}
}

func TestPrintTime(t *testing.T) {
	input := []byte(`...#..
......
F...F.
L..7..
......
...#..`)
	mb := ParseMainboard(input)
	mb.ConnectDamaged()
	got := mb.PrintTime()
	want := 290521
	if got != want {
		t.Errorf("got %d; want %d", got, want)
	}
}

func TestLarger(t *testing.T) {
	input := []byte(`..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........`)
	mb := ParseMainboard(input)
	mb.ConnectDamaged()
	got := mb.PrintTime()
	want := 1853455
	if got != want {
		t.Errorf("got %d; want %d", got, want)
	}
}
