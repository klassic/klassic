package main

import "fmt"

func countPrimes(limit int32) int32 {
	composite := make([]bool, limit+1)
	var count int32
	for i := int32(2); i <= limit; i++ {
		if !composite[i] {
			count++
			for j := int64(i) * int64(i); j <= int64(limit); j += int64(i) {
				composite[j] = true
			}
		}
	}
	return count
}

func main() {
	var total int32
	for round := int32(0); round < 10; round++ {
		total += countPrimes(5000000 + round)
	}
	fmt.Println(total)
}
