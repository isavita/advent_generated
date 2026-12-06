package main

import (
	"fmt"
	"io"
	"os"
)

type entry struct {
	id, count int
}

type counter struct {
	slots    [16]entry
	used     int
	overflow map[int]int
}

func (c *counter) add(id int) {
	if c.overflow != nil {
		c.overflow[id]++
		return
	}

	// Multiplicative hashing: use the highest 4 bits.
	i := (uint64(id) * 0x9e3779b97f4a7c15) >> 60

	for {
		e := &c.slots[i]

		if e.count == 0 {
			// Fall back to a regular map above 50% load.
			if c.used == 8 {
				c.overflow = make(map[int]int, 16)

				for _, v := range c.slots {
					if v.count != 0 {
						c.overflow[v.id] = v.count
					}
				}

				c.overflow[id]++
				return
			}

			*e = entry{id, 1}
			c.used++
			return
		}

		if e.id == id {
			e.count++
			return
		}

		// Linear probing with wraparound.
		i = (i + 1) & 15
	}
}

func (c *counter) product() int {
	var first, second, third entry

	consider := func(e entry) {
		if e.count == 0 {
			return
		}

		switch {
		case first.count == 0 || e.count < first.count:
			first, second, third = e, first, second

		case second.count == 0 || e.count < second.count:
			second, third = e, second

		case third.count == 0 || e.count < third.count:
			third = e
		}
	}

	if c.overflow != nil {
		for id, n := range c.overflow {
			consider(entry{id, n})
		}
	} else {
		for _, e := range c.slots {
			consider(e)
		}
	}

	if third.count == 0 {
		panic("fewer than three distinct IDs")
	}

	return first.id * second.id * third.id
}

func solve(r io.Reader) int {
	var counts counter
	var buf [1024]byte

	id := 0
	haveDigits := false

	for {
		n, err := r.Read(buf[:])

		for _, b := range buf[:n] {
			digit := b - '0'

			if digit <= 9 {
				id = id*10 + int(digit)
				haveDigits = true
			} else if b == '\n' {
				if haveDigits {
					counts.add(id)

					id = 0
					haveDigits = false
				}
			} else if b != '\r' {
				panic("invalid input")
			}
		}

		if err == io.EOF {
			break
		}

		if err != nil {
			panic(err)
		}
	}

	// Handle the last ID if there is no trailing newline.
	if haveDigits {
		counts.add(id)
	}

	return counts.product()
}

func main() {
	file, err := os.Open("input.txt")
	if err != nil {
		panic(err)
	}
	defer file.Close()

	fmt.Println(solve(file))
}
