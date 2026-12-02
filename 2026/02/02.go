package main

import "slices"

func rearrangeForMaxDistance(program, waypoints []byte) []byte {
	counts := make(map[byte]int)
	for _, step := range program {
		counts[step] += 1
	}
	var result []byte
	l := len(waypoints)
	for _, wp := range slices.Backward(append(waypoints[1:l], waypoints[0])) {
		for j := 0; j < counts[wp]; j++ {
			result = append(result, wp)
		}
	}
	return result
}
