package main

import (
    "bufio"
    "fmt"
    "math"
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

    var seed string
    var start, length int64
    sc := bufio.NewScanner(file)
    sc.Buffer(make([]byte, 1<<20), 1<<20)
    for sc.Scan() {
        line := strings.TrimSpace(sc.Text())
        switch {
        case strings.HasPrefix(line, "Seed:"):
            seed = strings.TrimSpace(strings.TrimPrefix(line, "Seed:"))
        case strings.HasPrefix(line, "Password start:"):
            v, err := strconv.ParseInt(strings.TrimSpace(strings.TrimPrefix(line, "Password start:")), 10, 64)
            if err != nil {
                panic(err)
            }
            start = v
        case strings.HasPrefix(line, "Password length:"):
            v, err := strconv.ParseInt(strings.TrimSpace(strings.TrimPrefix(line, "Password length:")), 10, 64)
            if err != nil {
                panic(err)
            }
            length = v
        }
    }
    if seed == "" || start < 1 || length < 1 {
        panic("missing or invalid parameters")
    }

    n := int64(len(seed))
    total := func(N int64) int64 { return n + N*(N+1)/2 } // length after step N

    var charAt func(P int64) byte
    charAt = func(P int64) byte {
        if P <= n {
            return seed[P-1]
        }
        // Minimal N with total(N) >= P: float estimate, then correct.
        N := int64(math.Sqrt2*math.Sqrt(float64(P-n))) - 2
        if N < 1 {
            N = 1
        }
        for total(N) < P {
            N++
        }
        for N > 1 && total(N-1) >= P {
            N--
        }
        prev := n + (N-1)*N/2 // length before step N
        s := 2*N + prev - P   // source position of the letter at P
        return charAt(s)
    }

    var out strings.Builder
    for i := int64(0); i < length; i++ {
        out.WriteByte(charAt(start + i))
    }
    fmt.Println(out.String())
}
