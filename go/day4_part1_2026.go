package main

import (
	"bufio"
	"fmt"
	"os"
)

func validPeriod(s []byte, p int) bool {
	n := len(s)

	for start := 0; start < min(p, n-p); start++ {
		color := s[start]

		for i := start + p; i < n; i += p {
			c := s[i]

			if c == '?' {
				continue
			}

			if color == '?' {
				color = c
			} else if c != color {
				return false
			}
		}
	}

	return true
}

func minInstructions(s []byte) int {
	for p := 1; p < len(s); p++ {
		if validPeriod(s, p) {
			return p
		}
	}

	return len(s)
}

func main() {
	file, err := os.Open("input.txt")
	if err != nil {
		panic(err)
	}
	defer file.Close()

	scanner := bufio.NewScanner(file)
	total := 0

	for scanner.Scan() {
		total += minInstructions(scanner.Bytes())
	}

	if err := scanner.Err(); err != nil {
		panic(err)
	}

	fmt.Println(total)
}
