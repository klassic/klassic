package main

import "fmt"

func twice(f func(int32) int32, x int32) int32 { return f(f(x)) }

func mapped(xs []int32, f func(int32) int32) []int32 {
	var out []int32
	for _, x := range xs {
		out = append(out, f(x))
	}
	return out
}

func filtered(xs []int32, f func(int32) bool) []int32 {
	var out []int32
	for _, x := range xs {
		if f(x) {
			out = append(out, x)
		}
	}
	return out
}

func fold(xs []int32, start int32, f func(int32, int32) int32) int32 {
	for _, x := range xs {
		start = f(start, x)
	}
	return start
}

func main() {
	xs := make([]int32, 1000)
	for i := range xs {
		xs[i] = int32(i)
	}
	var total int64
	for round := int32(0); round < 5000; round++ {
		ys := mapped(xs, func(x int32) int32 { return twice(func(y int32) int32 { return y + round }, x) })
		zs := filtered(ys, func(x int32) bool { return x%3 == 0 })
		total += int64(fold(zs, 0, func(a, x int32) int32 { return a + x }))
	}
	fmt.Println(total)
}
