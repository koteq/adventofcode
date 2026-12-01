package main

import (
	"os"
	"reflect"
	"testing"
)

func TestMostCommon(t *testing.T) {
	input, err := os.ReadFile("s1")
	if err != nil {
		panic(err)
	}
	train := parse(string(input))
	got := mostCommon(train, 3)
	want := []int{57, 43, 76}

	if !reflect.DeepEqual(got, want) {
		t.Errorf("got: %v; want: %v", got, want)
	}
}

func TestMostAnswer(t *testing.T) {
	input, err := os.ReadFile("s1")
	if err != nil {
		panic(err)
	}
	train := parse(string(input))
	ids := mostCommon(train, 3)
	got := solve(ids)
	want := 186276

	if got != want {
		t.Errorf("got: %v; want: %v", got, want)
	}
}
