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

    adj := map[int]map[int]bool{}
    ensure := func(id int) {
        if adj[id] == nil {
            adj[id] = map[int]bool{}
        }
    }

    sc := bufio.NewScanner(file)
    sc.Buffer(make([]byte, 1<<20), 1<<20)
    for sc.Scan() {
        line := strings.TrimSpace(sc.Text())
        if line == "" {
            continue
        }
        parts := strings.SplitN(line, "-", 2)
        a, err := strconv.Atoi(strings.TrimSpace(parts[0]))
        if err != nil {
            panic(err)
        }
        ensure(a)
        for _, f := range strings.Split(parts[1], ",") {
            b, err := strconv.Atoi(strings.TrimSpace(f))
            if err != nil {
                panic(err)
            }
            ensure(b)
            adj[a][b] = true // set semantics deduplicate reversed duplicates
            adj[b][a] = true
        }
    }

    n := 1
    for n*n < len(adj) {
        n++
    }
    if n*n != len(adj) {
        panic("light count is not a perfect square")
    }

    var corners []int
    for id, nbrs := range adj {
        if len(nbrs) == 2 {
            corners = append(corners, id)
        }
    }
    if len(corners) != 4 {
        panic("expected exactly 4 corners")
    }

    bfs := func(src int) map[int]int {
        dist := map[int]int{src: 0}
        queue := []int{src}
        for len(queue) > 0 {
            u := queue[0]
            queue = queue[1:]
            for v := range adj[u] {
                if _, seen := dist[v]; !seen {
                    dist[v] = dist[u] + 1
                    queue = append(queue, v)
                }
            }
        }
        return dist
    }

    cornerDists := make([]map[int]int, 0, 4)
    for _, c := range corners {
        cornerDists = append(cornerDists, bfs(c))
    }

    for id := range adj {
        equidistant := true
        for _, d := range cornerDists {
            if d[id] != n-1 {
                equidistant = false
                break
            }
        }
        if equidistant {
            fmt.Println(id)
            return
        }
    }
    panic("no middle light found")
}
