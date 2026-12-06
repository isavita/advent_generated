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
    pos := 0 // robot's position mod 6; starts on red at index 0
    total := 0
    for _, c := range string(data) {
        idx := strings.IndexRune(order, c)
        if idx < 0 {
            continue // skip newlines/whitespace
        }
        dist := ((idx-pos+5)%6) + 1
        total += dist
        pos = idx // landing waypoint is always color c
    }
    fmt.Println(total)
}
