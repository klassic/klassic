package main

import "fmt"

func sort(a []int32, from, to int32) {
	if from < to {
		pivot := a[(from+to)/2]
		i, j := from, to
		for i <= j {
			for a[i] < pivot {
				i++
			}
			for a[j] > pivot {
				j--
			}
			if i <= j {
				a[i], a[j] = a[j], a[i]
				i++
				j--
			}
		}
		sort(a, from, j)
		sort(a, i, to)
	}
}

func main() {
	n := int32(5000000)
	a := make([]int32, n)
	seed := int64(42)
	for i := range a {
		seed = (seed*1103515245 + 12345) % 2147483648
		a[i] = int32(seed)
	}
	sort(a, 0, n-1)
	fmt.Println(a[0])
	fmt.Println(a[n/2])
}
