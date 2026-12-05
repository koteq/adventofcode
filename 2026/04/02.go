package main

import (
	"slices"
)

func solve2(barcodes [][]byte) int {
	barcode := slices.Concat(barcodes...)
	return calculateInstructions(barcode)
}
