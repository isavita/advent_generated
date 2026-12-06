package main

import (
    "bufio"
    "fmt"
    "math/bits"
    "os"
    "strings"
)

func main() {
    file, err := os.Open("input.txt")
    if err != nil {
        panic(err)
    }
    defer file.Close()

    var rows [][]uint64
    sc := bufio.NewScanner(file)
    sc.Buffer(make([]byte, 1<<20), 1<<20)
    for sc.Scan() {
        line := strings.TrimRight(sc.Text(), "\r\n ")
        w := (len(line) + 63) / 64
        if w == 0 {
            continue // skip blank lines
        }
        word := make([]uint64, w)
        for i := 0; i < len(line); i++ {
            if line[i] == '#' {
                word[i>>6] |= 1 << (uint(i) & 63)
            }
        }
        rows = append(rows, word)
    }

    total := 0
    for d := 1; d < len(rows); d++ {
        ws, wb := d>>6, uint(d&63) // word shift and bit shift for ">> d"
        for r := 0; r+d < len(rows); r++ {
            a, b := rows[r], rows[r+d]
            n := len(a)
            if len(b) < n {
                n = len(b) // ragged rows: missing columns are just ground
            }
            for i := 0; i < n; i++ {
                m := a[i] & b[i]
                if m == 0 {
                    continue
                }
                // m shifted right by d: bit c here means column c+d was also set
                k := i + ws
                if k >= n {
                    continue
                }
                s := (a[k] & b[k]) >> wb
                if wb > 0 && k+1 < n {
                    s |= (a[k+1] & b[k+1]) << (64 - wb)
                }
                total += bits.OnesCount64(m & s)
            }
        }
    }
    fmt.Println(total)
}
