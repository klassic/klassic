package main

import "fmt"

type Point struct{ x, y float64 }

func step(p Point, angle float64) Point {
	return Point{p.x*angle - p.y*0.5, p.x*0.5 + p.y*angle}
}

func norm(p Point) float64 { return p.x*p.x + p.y*p.y }

func main() {
	p := Point{1, 0}
	total := 0.0
	for i := 0; i < 20000000; i++ {
		p = step(p, 0.8660254037844386)
		total += norm(p)
	}
	fmt.Println(int32(total/1000.0 + 0.5))
}
