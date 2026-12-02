package main

import (
	"reflect"
	"testing"
)

func TestExamplesPartTwo(t *testing.T) {
	tests := []struct {
		program []byte
		want    int
	}{
		{program: []byte("vrvbvg"), want: 33},
		{program: []byte("groovyyoyo"), want: 55},
		{program: []byte("roygbvroygbvroygbv"), want: 103},
	}
	for _, tt := range tests {
		got := calcDist(rearrangeForMaxDistance(tt.program, waypoints), waypoints)
		if !reflect.DeepEqual(got, tt.want) {
			t.Errorf("got %v; want %v", got, tt.want)
		}
	}
}
