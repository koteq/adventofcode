package main

// I'm too lazy to write one
// https://github.com/mxschmitt/golang-combinations
func AllRepeat[T any](set []T, m int) (subsets [][]T) {
	if m < 1 {
		return nil
	}

	var generateCombos func([]T, int)
	generateCombos = func(current []T, depth int) {
		if depth == 0 {
			subset := make([]T, len(current))
			copy(subset, current)
			subsets = append(subsets, subset)
			return
		}

		for _, item := range set {
			generateCombos(append(current, item), depth-1)
		}
	}

	for length := 1; length <= m; length++ {
		generateCombos([]T{}, length)
	}

	return subsets
}
