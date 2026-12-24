package main

import "fmt"

func multiply(a, b []float64, n int32) []float64 {
	c := make([]float64, n*n)
	for i := int32(0); i < n; i++ {
		for j := int32(0); j < n; j++ {
			sum := 0.0
			for k := int32(0); k < n; k++ {
				sum += a[i*n+k] * b[k*n+j]
			}
			c[i*n+j] = sum
		}
	}
	return c
}

func main() {
	n := int32(400)
	a := make([]float64, n*n)
	b := make([]float64, n*n)
	for i := int32(0); i < n*n; i++ {
		a[i] = float64(i % 7)
		b[i] = float64(i % 5)
	}
	c := multiply(multiply(a, b, n), b, n)
	fmt.Println(c[n+3] == c[n+8])
	fmt.Println(int32(c[n*n-1] / 1000.0))
}
