package main

import "fmt"

func steps(n int64) int32 {
	var count int32
	for n != 1 {
		if n%2 == 0 {
			n = n / 2
		} else {
			n = 3*n + 1
		}
		count++
	}
	return count
}

func main() {
	var best int32
	for i := int32(1); i < 2000000; i++ {
		s := steps(int64(i))
		if s > best {
			best = s
		}
	}
	fmt.Println(best)
}
