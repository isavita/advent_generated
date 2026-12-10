package main

import (
	"bytes"
	"fmt"
	"math/bits"
	"os"
)

const (
	vertical byte = 1 << iota
	horizontal
	cornerF
	corner7
	cornerL
	cornerJ

	all = vertical | horizontal |
		cornerF | corner7 | cornerL | cornerJ
)

// Shapes connecting in each direction:
// up, right, down, left.
var connects = [4]byte{
	vertical | cornerL | cornerJ,
	horizontal | cornerF | cornerL,
	vertical | cornerF | corner7,
	horizontal | corner7 | cornerJ,
}

var costs = [6]int64{2, 3, 5, 7, 11, 13}

func encode(c byte) byte {
	switch c {
	case '#':
		return 0
	case '.':
		return all
	case '|':
		return vertical
	case '-':
		return horizontal
	case 'F':
		return cornerF
	case '7':
		return corner7
	case 'L':
		return cornerL
	case 'J':
		return cornerJ
	default:
		panic("invalid tile")
	}
}

func singleton(m byte) bool {
	return m != 0 && m&(m-1) == 0
}

func solve(data []byte) int64 {
	data = bytes.TrimSpace(data)

	if len(data) == 0 {
		return 0
	}

	first, _, _ := bytes.Cut(data, []byte{'\n'})

	w := len(bytes.TrimSuffix(first, []byte{'\r'}))
	h := 1 + bytes.Count(data, []byte{'\n'})

	// Pad the grid with obstructions on all four sides.
	stride := w + 2
	grid := make([]byte, (h+2)*stride)

	for y := 1; y <= h; y++ {
		var line []byte

		line, data, _ = bytes.Cut(data, []byte{'\n'})
		line = bytes.TrimSuffix(line, []byte{'\r'})

		if len(line) != w {
			panic("nonrectangular board")
		}

		for x, c := range line {
			grid[y*stride+x+1] = encode(c)
		}
	}

	offsets := [4]int{-stride, 1, stride, -1}
	queue := make([]uint32, 0, w*h)

	// Phase 1: Initial deductions.
	for y := 1; y <= h; y++ {
		for i := y*stride + 1; i <= y*stride+w; i++ {
			m := grid[i]

			if m == 0 || singleton(m) {
				continue
			}

			for d, off := range offsets {
				neighbor := grid[i+off]
				opposite := connects[d^2]

				if neighbor&opposite == 0 {
					// Connection is impossible.
					m &^= connects[d]
				} else if neighbor&^opposite == 0 {
					// Connection is required.
					m &= connects[d]
				}
			}

			if m == 0 {
				panic("contradictory tile constraints")
			}

			grid[i] = m

			if singleton(m) {
				queue = append(queue, uint32(i))
			}
		}
	}

	// Phase 2: Propagate newly discovered shapes.
	for head := 0; head < len(queue); head++ {
		i := int(queue[head])
		m := grid[i]

		for d, off := range offsets {
			j := i + off
			old := grid[j]

			if old == 0 || singleton(old) {
				continue
			}

			next := old

			if m&connects[d] != 0 {
				// Neighbour must connect back.
				next &= connects[d^2]
			} else {
				// Neighbour must not connect back.
				next &^= connects[d^2]
			}

			if next == 0 {
				panic("contradictory tile constraints")
			}

			if next == old {
				continue
			}

			grid[j] = next

			if singleton(next) {
				queue = append(queue, uint32(j))
			}
		}
	}

	// Phase 3: Calculate total printing time.
	var total int64

	for y := 0; y < h; y++ {
		for x := 0; x < w; x++ {
			m := grid[(y+1)*stride+x+1]

			if singleton(m) {
				cost := costs[bits.TrailingZeros8(m)]
				total += cost * int64(1+y+1000*x)
			}
		}
	}

	return total
}

func main() {
	data, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}

	fmt.Println(solve(data))
}
