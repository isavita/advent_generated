package main

import (
    "bufio"
    "fmt"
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

    acc := int64(2026)
    sc := bufio.NewScanner(file)
    for sc.Scan() {
        line := strings.TrimSpace(sc.Text())
        if line == "" {
            continue
        }

        // Split off the optional condition.
        run := true
        if i := strings.Index(line, " if "); i >= 0 {
            cond := strings.TrimSpace(line[i+4:])
            line = strings.TrimSpace(line[:i])
            if j := strings.Index(cond, "<"); j >= 0 {
                y, _ := strconv.ParseInt(strings.TrimSpace(cond[j+1:]), 10, 64)
                run = acc < y
            } else if j := strings.Index(cond, ">"); j >= 0 {
                y, _ := strconv.ParseInt(strings.TrimSpace(cond[j+1:]), 10, 64)
                run = acc > y
            } else {
                panic("bad condition: " + cond)
            }
        }
        if !run {
            continue
        }

        // Execute the instruction.
        switch {
        case strings.HasPrefix(line, "acc = acc + "):
            x, err := strconv.ParseInt(strings.TrimSpace(strings.TrimPrefix(line, "acc = acc + ")), 10, 64)
            if err != nil {
                panic(err)
            }
            acc += x
        case strings.HasPrefix(line, "acc = ") && strings.HasSuffix(line, " - acc"):
            mid := strings.TrimSpace(line[len("acc = ") : len(line)-len(" - acc")])
            x, err := strconv.ParseInt(mid, 10, 64)
            if err != nil {
                panic(err)
            }
            acc = x - acc
        default:
            panic("bad instruction: " + line)
        }
    }
    if err := sc.Err(); err != nil {
        panic(err)
    }
    fmt.Println(acc)
}
