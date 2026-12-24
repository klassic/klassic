package main

import "fmt"

func inside(size int32) int32 {
	var count int32
	for y := int32(0); y < size; y++ {
		for x := int32(0); x < size; x++ {
			cr := 2.0*float64(x)/float64(size) - 1.5
			ci := 2.0*float64(y)/float64(size) - 1.0
			zr, zi := 0.0, 0.0
			n := int32(0)
			for n < 50 && zr*zr+zi*zi <= 4.0 {
				zr, zi = zr*zr-zi*zi+cr, 2.0*zr*zi+ci
				n++
			}
			if n == 50 {
				count++
			}
		}
	}
	return count
}

func main() { fmt.Println(inside(2000)) }
