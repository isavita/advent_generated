package main

import (
    "bufio"
    "fmt"
    "math/big"
    "os"
    "sort"
    "strconv"
    "strings"
)

type cond struct {
    kind byte // 0 = none, '<', '>'
    y    int64
}

type instr struct {
    kind byte // '+' : acc += x ; '-' : acc = x - acc
    x    int64
    c    cond
}

type iv struct{ lo, hi int64 } // inclusive

func abs64(a int64) int64 {
    if a < 0 {
        return -a
    }
    return a
}

func parse(path string) ([]instr, int64) {
    f, err := os.Open(path)
    if err != nil {
        panic(err)
    }
    defer f.Close()
    var prog []instr
    sumX, maxY := int64(0), int64(0)
    sc := bufio.NewScanner(f)
    for sc.Scan() {
        line := strings.TrimSpace(sc.Text())
        if line == "" {
            continue
        }
        var in instr
        if i := strings.Index(line, " if "); i >= 0 {
            cs := strings.TrimSpace(line[i+4:])
            line = strings.TrimSpace(line[:i])
            if j := strings.Index(cs, "<"); j >= 0 {
                in.c.kind = '<'
                in.c.y, _ = strconv.ParseInt(strings.TrimSpace(cs[j+1:]), 10, 64)
            } else if j := strings.Index(cs, ">"); j >= 0 {
                in.c.kind = '>'
                in.c.y, _ = strconv.ParseInt(strings.TrimSpace(cs[j+1:]), 10, 64)
            } else {
                panic("bad condition: " + cs)
            }
        }
        switch {
        case strings.HasPrefix(line, "acc = acc + "):
            in.kind = '+'
            in.x, _ = strconv.ParseInt(strings.TrimSpace(strings.TrimPrefix(line, "acc = acc + ")), 10, 64)
        case strings.HasPrefix(line, "acc = ") && strings.HasSuffix(line, " - acc"):
            in.kind = '-'
            mid := strings.TrimSpace(line[len("acc = ") : len(line)-len(" - acc")])
            in.x, _ = strconv.ParseInt(mid, 10, 64)
        default:
            panic("bad instruction: " + line)
        }
        sumX += abs64(in.x)
        if abs64(in.c.y) > maxY {
            maxY = abs64(in.c.y)
        }
        prog = append(prog, in)
    }
    bound := abs64(2026) + sumX + maxY + 16
    return prog, bound
}

func simulate(prog []instr, x int64) int64 {
    acc := x
    for _, in := range prog {
        run := true
        switch in.c.kind {
        case '<':
            run = acc < in.c.y
        case '>':
            run = acc > in.c.y
        }
        if !run {
            continue
        }
        if in.kind == '+' {
            acc += in.x
        } else {
            acc = in.x - acc
        }
    }
    return acc
}

func clip(in []iv, lo, hi int64) []iv {
    var out []iv
    for _, t := range in {
        l, h := t.lo, t.hi
        if l < lo {
            l = lo
        }
        if h > hi {
            h = hi
        }
        if l <= h {
            out = append(out, iv{l, h})
        }
    }
    return out
}

func normalize(ivs []iv) []iv {
    sort.Slice(ivs, func(i, j int) bool { return ivs[i].lo < ivs[j].lo })
    var out []iv
    for _, t := range ivs {
        if n := len(out); n > 0 && t.lo <= out[n-1].hi+1 {
            if t.hi > out[n-1].hi {
                out[n-1].hi = t.hi
            }
        } else {
            out = append(out, t)
        }
    }
    return out
}

func preimage(T []iv, in instr, B int64) []iv {
    var parts []iv
    for _, t := range T {
        var a []iv
        if in.kind == '+' {
            a = []iv{{t.lo - in.x, t.hi - in.x}}
        } else {
            a = []iv{{in.x - t.hi, in.x - t.lo}}
        }
        switch in.c.kind {
        case 0:
            parts = append(parts, a...)
        case '<':
            parts = append(parts, clip(a, -B, in.c.y-1)...)
        case '>':
            parts = append(parts, clip(a, in.c.y+1, B)...)
        }
        if in.c.kind != 0 {
            switch in.c.kind {
            case '<':
                parts = append(parts, clip([]iv{t}, in.c.y, B)...)
            case '>':
                parts = append(parts, clip([]iv{t}, -B, in.c.y)...)
            }
        }
    }
    return normalize(parts)
}

func main() {
    prog, B := parse("input.txt")
    fmt.Fprintf(os.Stderr, "value bound: %d\n", B)
    target := int64(2026)

    T := []iv{{target, target}}
    for i := len(prog) - 1; i >= 0; i-- {
        T = preimage(T, prog[i], B)
        minLo, maxHi := T[0].lo, T[0].hi
        for _, t := range T {
            if t.lo < minLo {
                minLo = t.lo
            }
            if t.hi > maxHi {
                maxHi = t.hi
            }
        }
        fmt.Fprintf(os.Stderr, "backward %d/%d: %d intervals, range [%d, %d]\n",
            len(prog)-i, len(prog), len(T), minLo, maxHi)
    }

    // Verify sample points of every final interval by running the program forward.
    for _, t := range T {
        for _, x := range []int64{t.lo, t.hi, t.lo + (t.hi-t.lo)/2} {
            if simulate(prog, x) != target {
                panic(fmt.Sprintf("verification failed for %d in [%d,%d]", x, t.lo, t.hi))
            }
        }
    }

    count := big.NewInt(0)
    for _, t := range T {
        count.Add(count, big.NewInt(t.hi-t.lo+1))
    }
    if len(T) <= 50 {
        for _, t := range T {
            if t.lo == t.hi {
                fmt.Fprintf(os.Stderr, "[%d]\n", t.lo)
            } else {
                fmt.Fprintf(os.Stderr, "[%d..%d]\n", t.lo, t.hi)
            }
        }
    }
    fmt.Println(count)
}
