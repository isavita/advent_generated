package main

import (
    "bufio"
    "fmt"
    "os"
    "strings"
)

func main() {
    file, err := os.Open("input.txt")
    if err != nil {
        panic(err)
    }
    defer file.Close()

    var grid [][]bool
    sc := bufio.NewScanner(file)
    sc.Buffer(make([]byte, 1<<20), 1<<20)
    for sc.Scan() {
        line := strings.TrimRight(sc.Text(), "\r\n ")
        if line == "" {
            continue
        }
        row := make([]bool, len(line))
        for i := 0; i < len(line); i++ {
            row[i] = line[i] == '#'
        }
        grid = append(grid, row)
    }
    H := len(grid)
    W := 0
    for _, r := range grid {
        if len(r) > W {
            W = len(r)
        }
    }
    at := func(y, x int) bool {
        return y >= 0 && y < H && x >= 0 && x < len(grid[y]) && grid[y][x]
    }

    total := 0
    for a := 1; a < H; a++ {
        for b := 0; a+b < H; b++ {
            for y := 0; y+a+b < H; y++ {
                for x := b; x+a < W; x++ {
                    if at(y, x) && at(y+b, x+a) && at(y+a, x-b) && at(y+a+b, x+a-b) {
                        total++
                    }
                }
            }
        }
    }
    fmt.Println(total)
}
