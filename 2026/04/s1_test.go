package main

import (
	"testing"
)

func TestExamples(t *testing.T) {
	tests := []struct {
		barcode []byte
		want    int
	}{
		{[]byte("rgbrgbrgbr"), 3},
		{[]byte("?rv"), 2},
		{[]byte("o??v???y"), 5},
		{[]byte("??bg?v??"), 4},
		{[]byte("??b?????"), 1},
		{[]byte("???"), 1},
	}
	for _, tt := range tests {
		got := calculateInstructions(tt.barcode)
		if got != tt.want {
			t.Errorf("got %d; want %d; barcode %s", got, tt.want, tt.barcode)
		}
	}
}
