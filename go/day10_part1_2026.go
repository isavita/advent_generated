package main

import (
    "fmt"
    "math/big"
    "os"
    "strings"
)

type pt struct{ r, c int }

const INF = int64(1) << 40

func bfs(region []string, start pt) map[pt]int64 {
    dist := map[pt]int64{start: 0}
    queue := []pt{start}
    for len(queue) > 0 {
        cur := queue[0]
        queue = queue[1:]
        for _, d := range [4]pt{{-1, 0}, {1, 0}, {0, -1}, {0, 1}} {
            n := pt{cur.r + d.r, cur.c + d.c}
            if n.r < 0 || n.r >= len(region) || n.c < 0 || n.c >= len(region[n.r]) {
                continue
            }
            if region[n.r][n.c] == '#' {
                continue
            }
            if _, seen := dist[n]; !seen {
                dist[n] = dist[cur] + 1
                queue = append(queue, n)
            }
        }
    }
    return dist
}

// Hungarian algorithm (potential-based, O(n^3)) on a square cost matrix.
// INF entries are allowed as long as some finite-cost perfect matching exists.
func hungarian(a [][]int64) int64 {
    n := len(a)
    if n == 0 {
        return 0
    }
    u := make([]int64, n+1)
    v := make([]int64, n+1)
    p := make([]int, n+1)
    way := make([]int, n+1)
    for i := 1; i <= n; i++ {
        p[0] = i
        j0 := 0
        minv := make([]int64, n+1)
        used := make([]bool, n+1)
        for j := 0; j <= n; j++ {
            minv[j] = INF
        }
        for {
            used[j0] = true
            i0 := p[j0]
            delta := INF
            j1 := 0
            for j := 1; j <= n; j++ {
                if !used[j] {
                    cur := a[i0-1][j-1] - u[i0] - v[j]
                    if cur < minv[j] {
                        minv[j] = cur
                        way[j] = j0
                    }
                    if minv[j] < delta {
                        delta = minv[j]
                        j1 = j
                    }
                }
            }
            for j := 0; j <= n; j++ {
                if used[j] {
                    u[p[j]] += delta
                    v[j] -= delta
                } else {
                    minv[j] -= delta
                }
            }
            j0 = j1
            if p[j0] == 0 {
                break
            }
        }
        for {
            j1 := way[j0]
            p[j0] = p[j1]
            j0 = j1
            if j0 == 0 {
                break
            }
        }
    }
    var cost int64
    for j := 1; j <= n; j++ {
        cost += a[p[j]-1][j-1]
    }
    return cost
}

func regionMin(regionIdx int, region []string) int64 {
    var robots, shelters []pt
    for r, line := range region {
        for c := 0; c < len(line); c++ {
            switch line[c] {
            case '@':
                robots = append(robots, pt{r, c})
            case 'S':
                shelters = append(shelters, pt{r, c})
            }
        }
    }
    if len(shelters) < len(robots) {
        panic(fmt.Sprintf("region %d: more robots (%d) than shelters (%d)",
            regionIdx, len(robots), len(shelters)))
    }
    // Square matrix; dummy rows (more shelters than robots) cost 0.
    n := len(shelters)
    cost := make([][]int64, n)
    for i := range cost {
        cost[i] = make([]int64, n)
    }
    for i, rb := range robots {
        d := bfs(region, rb)
        for j, sh := range shelters {
            if dist, ok := d[sh]; ok {
                cost[i][j] = dist
            } else {
                cost[i][j] = INF // robot i simply cannot use shelter j
            }
        }
    }
    total := hungarian(cost)
    if total >= INF/2 {
        panic(fmt.Sprintf("region %d: no feasible assignment of %d robots to %d shelters",
            regionIdx, len(robots), len(shelters)))
    }
    return total
}

func main() {
    data, err := os.ReadFile("input.txt")
    if err != nil {
        panic(err)
    }
    text := strings.ReplaceAll(string(data), "\r", "")

    var regions [][]string
    var cur []string
    for _, line := range strings.Split(text, "\n") {
        if strings.TrimSpace(line) == "" {
            if len(cur) > 0 {
                regions = append(regions, cur)
                cur = nil
            }
        } else {
            cur = append(cur, strings.TrimRight(line, " \t"))
        }
    }
    if len(cur) > 0 {
        regions = append(regions, cur)
    }

    product := big.NewInt(1)
    for i, region := range regions {
        m := regionMin(i+1, region)
        fmt.Fprintf(os.Stderr, "region %d: minimum %d\n", i+1, m)
        product.Mul(product, big.NewInt(m))
    }
    fmt.Println(product)
}
