package main

import (
	"fmt"
	"os"
	"strconv"
	"strings"
)

const limit = 10000

type Button struct {
	kind     byte
	a, b     int
	from, to string
}

// Clamp numbers to avoid integer overflow.
func number(s string) int {
	n := 0

	for i := 0; i < len(s); i++ {
		d := s[i] - '0'
		if d > 9 {
			panic("invalid number")
		}

		if n < limit {
			n = min(n*10+int(d), limit)
		}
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
		a := number(s[1:])
		if a == 0 {
			panic("division by zero")
		}
		return Button{kind: '/', a: a}
	default:
		scale := 1

		for range s {
			scale = min(scale*10, limit)
		}

		return Button{
			kind: 'a',
			a:    number(s),
			b:    scale,
		}
	}
}

func (b Button) apply(x int) int {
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
		result, place := 0, 1

		for x != 0 {
			result += (x & 7) * place
			x >>= 3
			place *= 10
		}

		return result

	case 'r':
		result, place := 0, 1

		for {
			digit := x % 10

			if digit == b.a {
				digit = b.b
			}

			result += digit * place
			x /= 10

			if x == 0 {
				return result
			}

			place *= 10
		}

	case 's':
		return number(strings.ReplaceAll(
			strconv.Itoa(x), b.from, b.to,
		))

	default:
		panic("unknown button")
	}
}

func solve(buttons []Button) int {
	var seen [(limit + 63) / 64]uint64
	var queue [limit]uint16

	// Start from zero.
	seen[0] = 1
	queue[0] = 0

	tail, sum := 1, 0

	for head := 0; head < tail; head++ {
		x := int(queue[head])

		for _, b := range buttons {
			y := b.apply(x)

			// Ignore operations exceeding four digits.
			if y >= limit {
				continue
			}

			word := y >> 6
			mask := uint64(1) << (y & 63)

			// Already discovered.
			if seen[word]&mask != 0 {
				continue
			}

			seen[word] |= mask

			queue[tail] = uint16(y)
			tail++

			sum += y
		}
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
