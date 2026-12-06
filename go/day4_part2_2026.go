package main

import (
	"fmt"
	"os"
)

const (
	mod  uint32 = 2013265921
	root uint32 = 31
)

// Modular multiplication.
func mul(a, b uint32) uint32 {
	return uint32(uint64(a) * uint64(b) % uint64(mod))
}

// Modular exponentiation.
func pow(a, e uint32) uint32 {
	r := uint32(1)

	for e != 0 {
		if e&1 != 0 {
			r = mul(r, a)
		}

		a = mul(a, a)
		e >>= 1
	}

	return r
}

// In-place Number Theoretic Transform.
func ntt(a []uint32, inverse bool) {
	n := len(a)

	// Bit-reversal permutation.
	for i, j := 1, 0; i < n; i++ {
		bit := n >> 1

		for j&bit != 0 {
			j ^= bit
			bit >>= 1
		}

		j ^= bit

		if i < j {
			a[i], a[j] = a[j], a[i]
		}
	}

	g := root

	if inverse {
		g = pow(g, mod-2)
	}

	// Butterfly operations.
	for length := 2; length <= n; length <<= 1 {
		half := length / 2
		step := pow(g, (mod-1)/uint32(length))

		for i := 0; i < n; i += length {
			w := uint32(1)

			for j := i; j < i+half; j++ {
				u := a[j]
				v := mul(a[j+half], w)

				x := u + v
				y := u + mod - v

				if x >= mod {
					x -= mod
				}

				if y >= mod {
					y -= mod
				}

				a[j], a[j+half] = x, y
				w = mul(w, step)
			}
		}
	}

	if inverse {
		inv := pow(uint32(n), mod-2)

		for i := range a {
			a[i] = mul(a[i], inv)
		}
	}
}

// Calculate conflict scores for every possible distance.
func conflictScores(s []byte) []uint32 {
	n := len(s)

	if n > 1<<26 {
		panic("barcode too long for this NTT modulus")
	}

	size := 1

	for size < 2*n-1 {
		size <<= 1
	}

	// Only two buffers, reused throughout the calculation.
	q := make([]uint32, size)
	work := make([]uint32, size)

	// Initially q = Q and work = M.
	for i, b := range s {
		if b != 0 {
			work[i] = 1
			q[i] = uint32(b) * uint32(b)
		}
	}

	ntt(q, false)
	ntt(work, false)

	// Calculate Q*M + M*Q in the frequency domain.
	for k := 0; k <= size/2; k++ {
		j := (size - k) & (size - 1)

		v := mul(q[k], work[j]) +
			mul(work[k], q[j])

		if v >= mod {
			v -= mod
		}

		q[k], q[j] = v, v
	}

	// Reuse work for A instead of allocating another buffer.
	clear(work)

	for i, b := range s {
		work[i] = uint32(b)
	}

	ntt(work, false)

	// Subtract 2*A*A from the accumulated correlation.
	for k := 0; k <= size/2; k++ {
		j := (size - k) & (size - 1)

		v := mul(work[k], work[j])
		v += v

		if v >= mod {
			v -= mod
		}

		x := q[k] + mod - v

		if x >= mod {
			x -= mod
		}

		q[k], q[j] = x, x
	}

	// Return to the distance domain.
	ntt(q, true)

	return q[:n]
}

// Constant-memory period checking from Part One,
// additionally counting the number of comparisons.
func checkPeriod(s []byte, p int) (bool, int) {
	n := len(s)
	checks := 0

	for start := 0; start < min(p, n-p); start++ {
		color := s[start]

		for i := start + p; i < n; i += p {
			checks++
			c := s[i]

			if c == 0 {
				continue
			}

			if color == 0 {
				color = c
			} else if c != color {
				return false, checks
			}
		}
	}

	return true, checks
}

func minInstructions(s []byte) int {
	n := len(s)

	// Spend at most approximately 16*n comparisons
	// before switching to the NTT algorithm.
	budget := int64(n) * 16
	p := 1

	for ; p < n; p++ {
		ok, checks := checkPeriod(s, p)

		if ok {
			return p
		}

		budget -= int64(checks)

		if budget <= 0 {
			p++
			break
		}
	}

	if p >= n {
		return n
	}

	// Expensive input: switch to O(n log n).
	conflict := conflictScores(s)

	for ; p < n; p++ {
		d := p

		for ; d < n && conflict[d] == 0; d += p {
		}

		if d >= n {
			return p
		}
	}

	return n
}

// Remove whitespace and encode colours in-place.
// No second input buffer is required.
func compact(data []byte) []byte {
	n := 0

	for _, b := range data {
		var c byte

		switch b {
		case '?':
			c = 0
		case 'r':
			c = 1
		case 'o':
			c = 2
		case 'y':
			c = 3
		case 'g':
			c = 4
		case 'b':
			c = 5
		case 'v':
			c = 6
		case '\n', '\r', ' ', '\t':
			continue
		default:
			panic("invalid barcode character")
		}

		data[n] = c
		n++
	}

	return data[:n]
}

func main() {
	data, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}

	fmt.Println(minInstructions(compact(data)))
}
