package main

func solve2(ids []int) int {
	l := len(ids)
	return ids[l-1] * ids[l-2] * ids[l-3]
}
