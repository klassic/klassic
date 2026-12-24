package main

import "fmt"

type Tree struct{ left, right *Tree }

func build(depth int32) *Tree {
	if depth == 0 {
		return nil
	}
	return &Tree{build(depth - 1), build(depth - 1)}
}

func count(tree *Tree) int32 {
	if tree == nil {
		return 1
	}
	return count(tree.left) + count(tree.right)
}

func main() {
	kept := build(18)
	var total int32
	for i := 0; i < 60; i++ {
		total += count(build(16))
	}
	fmt.Println(total + count(kept))
}
