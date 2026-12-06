package main

import (
	"fmt"
	"os"
	"strconv"
	"strings"
)

type Button struct {
	kind     byte
	a, b     uint64
	from, to string
}

func number(s string) uint64 {
	n, err := strconv.ParseUint(s, 10, 64)
	if err != nil {
		panic(err)
	}
	return n
}

func parseButton(token string) Button {
	s := token[1 : len(token)-1]

	switch s {
	case "oct":
		return Button{kind: 'o'}
	case "bksp":
		return Button{kind: 'b'}
	}

	if from, to, ok := strings.Cut(s, "->"); ok {
		if len(from) == 1 && len(to) == 1 {
			return Button{
				kind: 'r',
				a:    number(from),
				b:    number(to),
			}
		}

		return Button{kind: 's', from: from, to: to}
	}

	switch s[0] {
	case '*':
		return Button{kind: '*', a: number(s[1:])}
	case '/':
		return Button{kind: '/', a: number(s[1:])}
	default:
		scale := uint64(1)

		for range s {
			scale *= 10
		}

		return Button{
			kind: 'a',
			a:    number(s),
			b:    scale,
		}
	}
}

func replaceDigit(x, from, to uint64) uint64 {
	var result uint64
	place := uint64(1)

	for {
		digit := x % 10

		if digit == from {
			digit = to
		}

		result += digit * place
		x /= 10

		if x == 0 {
			return result
		}

		place *= 10
	}
}

func octal(x uint64) uint64 {
	var result uint64
	place := uint64(1)

	for x != 0 {
		result += (x & 7) * place
		x >>= 3
		place *= 10
	}

	return result
}

func (b Button) apply(x uint64) uint64 {
	switch b.kind {
	case 'a':
		return x*b.b + b.a
	case '*':
		return x * b.a
	case '/':
		return x / b.a
	case 'b':
		return x / 10
	case 'o':
		return octal(x)
	case 'r':
		return replaceDigit(x, b.a, b.b)
	case 's':
		return number(strings.ReplaceAll(
			strconv.FormatUint(x, 10),
			b.from,
			b.to,
		))
	default:
		panic("unknown button")
	}
}

func solve(buttons []Button) uint64 {
	seen := map[uint64]struct{}{0: {}}

	frontier := []uint64{0}
	var next []uint64
	var sum uint64

	for depth := 1; depth <= 3 && len(frontier) > 0; depth++ {
		next = next[:0]

		for _, x := range frontier {
			for _, b := range buttons {
				y := b.apply(x)

				if _, ok := seen[y]; ok {
					continue
				}

				seen[y] = struct{}{}
				sum += y

				if depth < 3 {
					next = append(next, y)
				}
			}
		}

		frontier, next = next, frontier
	}

	return sum
}

func main() {
	data, err := os.ReadFile("input.txt")
	if err != nil {
		panic(err)
	}

	tokens := strings.Fields(string(data))
	buttons := make([]Button, len(tokens))

	for i, token := range tokens {
		buttons[i] = parseButton(token)
	}

	fmt.Println(solve(buttons))
}
