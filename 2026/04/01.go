package main

import (
	"bytes"
	"fmt"
	"os"
)

func calculateInstructions(barcode []byte) int {
	barcodeLen := len(barcode)
IncreasingInstructionCountLoop:
	for instCnt := 1; instCnt < barcodeLen; instCnt++ {
		buf := make([]byte, instCnt)
		copy(buf, barcode)
		for offset := 1; offset <= barcodeLen/instCnt; offset++ {
			for i := 0; i < instCnt; i++ {
				pos := instCnt*offset + i
				got := byte('?')
				if pos < barcodeLen {
					got = barcode[pos]
				}
				want := buf[i]
				switch {
				case got == '?':
					// ok
				case want == '?':
					// narrow down
					buf[i] = got
				case got == want:
					// ok
				default:
					// mismatch
					continue IncreasingInstructionCountLoop
				}
			}
		}
		return instCnt
	}
	return barcodeLen
}

func solve(barcodes [][]byte) int {
	var total int
	for _, barcode := range barcodes {
		total += calculateInstructions(barcode)
	}
	return total
}

func main() {
	input, _ := os.ReadFile("in")
	barcodes := bytes.Fields(input)
	answer := solve(barcodes)
	answer2 := solve2(barcodes)
	fmt.Printf("part one %d\npart two %d", answer, answer2)
}
