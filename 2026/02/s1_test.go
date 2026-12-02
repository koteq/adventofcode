package main

import (
	"testing"
)

func TestExamples(t *testing.T) {
	got0, want0 := calcDist([]byte("obbvb"), waypoints), 16
	got1, want1 := calcDist([]byte("roygbv"), waypoints), 11
	got2, want2 := calcDist([]byte("vbgyor"), waypoints), 30
	got3, want3 := calcDist([]byte("vvvvvv"), waypoints), 35
	if got0 != want0 {
		t.Errorf("got %v; want %v", got0, want0)
	}
	if got1 != want1 {
		t.Errorf("got %v; want %v", got1, want1)
	}
	if got2 != want2 {
		t.Errorf("got %v; want %v", got2, want2)
	}
	if got3 != want3 {
		t.Errorf("got %v; want %v", got3, want3)
	}
}
