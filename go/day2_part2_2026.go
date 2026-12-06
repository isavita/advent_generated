package main

import (
    "fmt"
    "os"
    "strings"
)

func main() {
    data, err := os.ReadFile("input.txt")
    if err != nil {
        panic(err)
    }
    const order = "roygbv"
    var counts [6]int
    for _, c := range string(data) {
        if idx := strings.IndexRune(order, c); idx >= 0 {
            counts[idx]++
        }
    }

    total := 0
    pos := 0 // robot's position mod 6, starting on red
    n := 0
    for _, c := range counts {
        n += c
    }
    for ; n > 0; n-- {
        best, bestDist := -1, 0
        for i := 0; i < 6; i++ {
            if counts[i] == 0 {
                continue
            }
            d := ((i-pos+5)%6) + 1
            if d > bestDist {
                bestDist, best = d, i
            }
        }
        total += bestDist
        counts[best]--
        pos = best
    }
    fmt.Println(total)
}
