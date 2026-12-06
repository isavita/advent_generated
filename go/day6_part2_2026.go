package main

import (
    "bufio"
    "fmt"
    "os"
    "strconv"
    "strings"
)

type pt struct{ x, y int }

func abs(a int) int { if a < 0 { return -a }; return a }

func main() {
    file, err := os.Open("input.txt")
    if err != nil { panic(err) }
    defer file.Close()

    adj := map[int]map[int]bool{}
    ensure := func(id int) { if adj[id] == nil { adj[id] = map[int]bool{} } }
    sc := bufio.NewScanner(file)
    sc.Buffer(make([]byte, 1<<20), 1<<20)
    for sc.Scan() {
        line := strings.TrimSpace(sc.Text())
        if line == "" { continue }
        parts := strings.SplitN(line, "-", 2)
        a, err := strconv.Atoi(strings.TrimSpace(parts[0]))
        if err != nil { panic(err) }
        ensure(a)
        for _, f := range strings.Split(parts[1], ",") {
            b, err := strconv.Atoi(strings.TrimSpace(f))
            if err != nil { panic(err) }
            ensure(b)
            adj[a][b] = true
            adj[b][a] = true
        }
    }

    N := len(adj)
    n := 1
    for n*n < N { n++ }
    if n*n != N { panic("light count is not a perfect square") }

    var corners []int
    for id, nbrs := range adj {
        if len(nbrs) == 2 { corners = append(corners, id) }
    }
    if len(corners) != 4 { panic("expected exactly 4 corners") }

    bfs := func(src int) map[int]int {
        dist := map[int]int{src: 0}
        q := []int{src}
        for len(q) > 0 {
            u := q[0]; q = q[1:]
            for v := range adj[u] {
                if _, seen := dist[v]; !seen {
                    dist[v] = dist[u] + 1
                    q = append(q, v)
                }
            }
        }
        return dist
    }

    A := corners[0]
    dA := bfs(A)
    B := 0
    for _, c := range corners[1:] {
        if dA[c] == n-1 { B = c; break }
    }
    if B == 0 { panic("no adjacent corner found") }
    dB := bfs(B)

    pos := make(map[int]pt, N)
    for id := range adj {
        s := dA[id] + dB[id] - (n - 1)
        if s%2 != 0 { panic("triangulation failed: odd sum") }
        y := s / 2
        pos[id] = pt{x: dA[id] - y, y: y}
    }

    // sanity checks: unique positions, every wire unit-length
    seen := map[pt]int{}
    for id, p := range pos {
        if other, dup := seen[p]; dup { panic(fmt.Sprintf("nodes %d and %d collide", id, other)) }
        seen[p] = id
    }
    for u, nbrs := range adj {
        for v := range nbrs {
            if abs(pos[u].x-pos[v].x)+abs(pos[u].y-pos[v].y) != 1 {
                panic("wire longer than unit distance")
            }
        }
    }

    T := map[int]pt{1: {47, 30}, 2: {29, 59}, 3: {56, 35}}
    mats := []func(pt) pt{
        func(p pt) pt { return pt{p.x, p.y} },
        func(p pt) pt { return pt{-p.x, p.y} },
        func(p pt) pt { return pt{p.x, -p.y} },
        func(p pt) pt { return pt{-p.x, -p.y} },
        func(p pt) pt { return pt{p.y, p.x} },
        func(p pt) pt { return pt{-p.y, p.x} },
        func(p pt) pt { return pt{p.y, -p.x} },
        func(p pt) pt { return pt{-p.y, -p.x} },
    }
    for _, m := range mats {
        t := pt{T[1].x - m(pos[1]).x, T[1].y - m(pos[1]).y}
        match := true
        for _, id := range []int{2, 3} {
            mp := m(pos[id])
            if mp.x+t.x != T[id].x || mp.y+t.y != T[id].y { match = false; break }
        }
        if match {
            ans := m(pos[2026])
            fmt.Printf("%d,%d\n", ans.x+t.x, ans.y+t.y)
            return
        }
    }
    panic("no orientation matches the three anchors")
}
