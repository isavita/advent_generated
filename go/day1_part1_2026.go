package main

import (
	"bufio"
	"fmt"
	"os"
	"strconv"
	"strings"
)

func main() {
	file, err := os.Open("input.txt")
	if err != nil {
		panic(err)
	}
	defer file.Close()

	counts := make(map[int]int)
	scanner := bufio.NewScanner(file)
	for scanner.Scan() {
		line := strings.TrimSpace(scanner.Text())
		if line == "" {
			continue
		}
		id, err := strconv.Atoi(line)
		if err != nil {
			continue
		}
		counts[id]++
	}
	if err := scanner.Err(); err != nil {
		panic(err)
	}

	// Keep a sorted list of at most 3 entries: O(k * 3) instead of O(k log k).
	type entry struct {
		id    int
		count int
	}
	top := make([]entry, 0, 3)
	for id, c := range counts {
		pos := len(top)
		for pos > 0 && top[pos-1].count < c {
			pos--
		}
		if pos < 3 {
			if len(top) < 3 {
				top = append(top, entry{})
			}
			copy(top[pos+1:], top[pos:])
			top[pos] = entry{id, c}
		}
	}

	prod := 1
	for _, e := range top {
		prod *= e.id
	}
	fmt.Println(prod)
}
