package main

import (
	"bufio"
	"fmt"
	"io"
	"math/big"
	"os"
	"strconv"
	"strings"
)

type term struct {
	name string
	c    int64
}

type rule struct {
	terms [3]term
	x, y  int64
}

func coordinates(s string) (int64, int64) {
	a, b, ok := strings.Cut(s, ",")
	if !ok {
		panic("invalid coordinates")
	}

	x, err := strconv.ParseInt(a, 10, 64)
	if err != nil {
		panic(err)
	}

	y, err := strconv.ParseInt(b, 10, 64)
	if err != nil {
		panic(err)
	}

	return x, y
}

func parse(r io.Reader) []rule {
	var rules []rule
	scanner := bufio.NewScanner(r)

	for scanner.Scan() {
		f := strings.Fields(scanner.Text())

		if len(f) == 0 {
			continue
		}

		var eq rule

		switch {
		case len(f) == 4 && f[2] == "at":
			// A = (x, y)
			eq.terms[0] = term{f[0], 1}
			eq.x, eq.y = coordinates(f[3])

		case len(f) == 5 && f[3] == "from":
			// A - B = (dx, dy)
			eq.terms = [3]term{
				{f[0], 1},
				{f[4], -1},
			}
			eq.x, eq.y = coordinates(f[2])

		case len(f) == 6 && f[2] == "between":
			// 2A - B - C = 0
			eq.terms = [3]term{
				{f[0], 2},
				{f[3], -1},
				{f[5], -1},
			}

		default:
			panic("invalid instruction: " + scanner.Text())
		}

		rules = append(rules, eq)
	}

	if err := scanner.Err(); err != nil {
		panic(err)
	}

	return rules
}

// Sparse linear equation with two right-hand sides.
type row struct {
	a    map[int]*big.Rat
	x, y big.Rat
}

// dst -= factor * src
func subMul(dst, factor, src *big.Rat) {
	var t big.Rat
	dst.Sub(dst, t.Mul(factor, src))
}

func solve(rules []rule, target string) (string, string) {
	// Index equations by the locations they mention.
	incident := make(map[string][]int)

	for i, eq := range rules {
		for _, t := range eq.terms {
			if t.name != "" {
				incident[t.name] = append(
					incident[t.name], i,
				)
			}
		}
	}

	// Discover the connected component containing X.
	ids := map[string]int{target: 0}
	names := []string{target}
	var order []int

	seen := make([]bool, len(rules))

	for head := 0; head < len(names); head++ {
		for _, i := range incident[names[head]] {
			if seen[i] {
				continue
			}

			seen[i] = true
			order = append(order, i)

			for _, t := range rules[i].terms {
				if t.name == "" {
					continue
				}

				if _, ok := ids[t.name]; !ok {
					ids[t.name] = len(names)
					names = append(names, t.name)
				}
			}
		}
	}

	// Eliminate larger IDs first.
	// The target has ID zero, so it is eliminated last.
	pivots := make([]*row, len(names))

	for k := len(order) - 1; k >= 0; k-- {
		eq := rules[order[k]]

		r := &row{
			a: make(map[int]*big.Rat, 3),
		}

		r.x.SetInt64(eq.x)
		r.y.SetInt64(eq.y)

		for _, t := range eq.terms {
			if t.name == "" {
				continue
			}

			j := ids[t.name]

			if v := r.a[j]; v != nil {
				v.Add(v, big.NewRat(t.c, 1))

				if v.Sign() == 0 {
					delete(r.a, j)
				}
			} else {
				r.a[j] = big.NewRat(t.c, 1)
			}
		}

		for {
			p := -1

			for j := range r.a {
				p = max(p, j)
			}

			if p == -1 {
				if r.x.Sign() != 0 || r.y.Sign() != 0 {
					panic("inconsistent instructions")
				}

				break
			}

			factor := r.a[p]
			delete(r.a, p)

			old := pivots[p]

			if old == nil {
				// Normalise the pivot coefficient to 1.
				for _, v := range r.a {
					v.Quo(v, factor)
				}

				r.x.Quo(&r.x, factor)
				r.y.Quo(&r.y, factor)

				pivots[p] = r
				break
			}

			// Eliminate the current variable.
			for j, v := range old.a {
				dst := r.a[j]

				if dst == nil {
					dst = new(big.Rat)
				}

				subMul(dst, factor, v)

				if dst.Sign() == 0 {
					delete(r.a, j)
				} else {
					r.a[j] = dst
				}
			}

			subMul(&r.x, factor, &old.x)
			subMul(&r.y, factor, &old.y)
		}
	}

	result := pivots[0]

	if result == nil {
		panic("target coordinates are not uniquely determined")
	}

	return result.x.RatString(), result.y.RatString()
}

func main() {
	file, err := os.Open("input.txt")
	if err != nil {
		panic(err)
	}
	defer file.Close()

	x, y := solve(parse(file), "X")

	fmt.Printf("%s,%s\n", x, y)
}
