package main

import (
	"fmt"
	"maps"
)

// The stock of a shop after each change, to look at any of them later. The
// maps of Go share nothing, so each version is a copy.
func main() {
	stock := map[int32]int32{}
	for item := int32(0); item < 2000; item++ {
		stock[item] = 100
	}

	history := []map[int32]int32{stock}
	seed := int32(1)
	for len(history) <= 5000 {
		seed = (seed*137 + 187) % 30011
		item := seed % 2000
		stock = maps.Clone(stock)
		stock[item] += seed%7 - 3
		history = append(history, stock)
	}

	total := int32(0)
	for day := 0; day <= 5000; day++ {
		for item := int32(0); item < 20; item++ {
			total += history[day][item*97]
		}
	}
	fmt.Println(total)
	fmt.Println(history[0][1000])
	fmt.Println(history[5000][1000])
}
