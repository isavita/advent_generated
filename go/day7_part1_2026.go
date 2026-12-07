package main

import (
    "bufio"
    "fmt"
    "os"
    "strconv"
    "strings"
)

type rule struct {
    kind   int // 0: at, 1: from, 2: between
    x, y   int64
    dx, dy int64
    base   string
    a, b   string
}

type pt struct{ x, y int64 }

func main() {
    file, err := os.Open("input.txt")
    if err != nil {
        panic(err)
    }
    defer file.Close()

    rules := map[string]rule{}
    sc := bufio.NewScanner(file)
    sc.Buffer(make([]byte, 1<<20), 1<<20)
    for sc.Scan() {
        line := strings.TrimSpace(sc.Text())
        if line == "" {
            continue
        }
        parts := strings.SplitN(line, " is ", 2)
        name, body := strings.TrimSpace(parts[0]), strings.TrimSpace(parts[1])
        switch {
        case strings.HasPrefix(body, "at "):
            xy := strings.SplitN(strings.TrimPrefix(body, "at "), ",", 2)
            x, _ := strconv.ParseInt(strings.TrimSpace(xy[0]), 10, 64)
            y, _ := strconv.ParseInt(strings.TrimSpace(xy[1]), 10, 64)
            rules[name] = rule{kind: 0, x: x, y: y}
        case strings.HasPrefix(body, "between "):
            rest := strings.TrimPrefix(body, "between ")
            k := strings.Index(rest, " and ")
            a := strings.TrimSpace(rest[:k])
            b := strings.TrimSpace(rest[k+5:])
            rules[name] = rule{kind: 2, a: a, b: b}
        default: // "dx,dy from NAME"
            k := strings.Index(body, " from ")
            off := strings.SplitN(body[:k], ",", 2)
            dx, _ := strconv.ParseInt(strings.TrimSpace(off[0]), 10, 64)
            dy, _ := strconv.ParseInt(strings.TrimSpace(off[1]), 10, 64)
            rules[name] = rule{kind: 1, dx: dx, dy: dy, base: strings.TrimSpace(body[k+6:])}
        }
    }

    memo := map[string]pt{}
    inProgress := map[string]bool{}
    var resolve func(string) (pt, error)
    resolve = func(name string) (pt, error) {
        if p, ok := memo[name]; ok {
            return p, nil
        }
        if inProgress[name] {
            return pt{}, fmt.Errorf("circular definition at %s", name)
        }
        r, ok := rules[name]
        if !ok {
            return pt{}, fmt.Errorf("no rule for %s", name)
        }
        inProgress[name] = true
        var p pt
        switch r.kind {
        case 0:
            p = pt{r.x, r.y}
        case 1:
            bp, err := resolve(r.base)
            if err != nil {
                return pt{}, err
            }
            p = pt{bp.x + r.dx, bp.y + r.dy}
        case 2:
            ap, err := resolve(r.a)
            if err != nil {
                return pt{}, err
            }
            bp, err := resolve(r.b)
            if err != nil {
                return pt{}, err
            }
            p = pt{(ap.x + bp.x) / 2, (ap.y + bp.y) / 2}
        }
        delete(inProgress, name)
        memo[name] = p
        return p, nil
    }

    p, err := resolve("SHOVEL")
    if err != nil {
        panic(err)
    }
    fmt.Printf("%d,%d\n", p.x, p.y)
}
