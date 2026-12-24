package main

import (
	"fmt"
	"strconv"
)

func main() {
	counts := map[string]int32{}
	seed := int32(1)
	for i := 0; i < 1000000; i++ {
		seed = (seed*137 + 187) % 30011
		counts["w"+strconv.Itoa(int(seed))]++
	}
	fmt.Println(len(counts))
	fmt.Println(counts["w1000"])
}
