package main

import "fmt"

func free(rows []int32, column, row int32) bool {
	for i := int32(0); i < column; i++ {
		other := rows[i]
		if other == row || other-row == column-i || row-other == column-i {
			return false
		}
	}
	return true
}

func place(rows []int32, column, n int32) int32 {
	if column == n {
		return 1
	}
	var found int32
	for row := int32(0); row < n; row++ {
		if free(rows, column, row) {
			rows[column] = row
			found += place(rows, column+1, n)
		}
	}
	return found
}

func main() { fmt.Println(place(make([]int32, 11), 0, 11)) }
