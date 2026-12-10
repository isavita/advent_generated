package main

import (
    "container/heap"
    "fmt"
    "math/big"
    "os"
    "sort"
    "strings"
)

type pt struct{ r, c int }

type pitem struct {
    f, g int32
    key  string
}

type pqueue []pitem

func (q pqueue) Len() int { return len(q) }
func (q pqueue) Less(i, j int) bool {
    if q[i].f != q[j].f {
        return q[i].f < q[j].f
    }
    return q[i].g > q[j].g
}
func (q pqueue) Swap(i, j int)       { q[i], q[j] = q[j], q[i] }
func (q *pqueue) Push(x interface{}) { *q = append(*q, x.(pitem)) }
func (q *pqueue) Pop() interface{} {
    old := *q
    it := old[len(old)-1]
    *q = old[:len(old)-1]
    return it
}

const INF1 = int32(1) << 30

type automaton struct {
    nbr   [][4]int // -1 = blocked
    start int
    goal  int
    dist1 []int32 // single-robot BFS distance to shelter (moves only)
}

func buildAutomaton(region []string, cells []pt) (*automaton, string) {
    minr, minc := 1<<30, 1<<30
    for _, p := range cells {
        if p.r < minr {
            minr = p.r
        }
        if p.c < minc {
            minc = p.c
        }
    }
    type rel struct {
        r, c int
        ch   byte
    }
    rels := make([]rel, 0, len(cells))
    for _, p := range cells {
        rels = append(rels, rel{p.r - minr, p.c - minc, region[p.r][p.c]})
    }
    sort.Slice(rels, func(i, j int) bool {
        if rels[i].r != rels[j].r {
            return rels[i].r < rels[j].r
        }
        return rels[i].c < rels[j].c
    })
    var kb strings.Builder
    for _, x := range rels {
        if x.r > 255 || x.c > 255 {
            panic("component bounding box too large for canonical key")
        }
        kb.WriteByte(byte(x.r))
        kb.WriteByte(byte(x.c))
        kb.WriteByte(x.ch)
    }
    key := kb.String()

    n := len(rels)
    idx := make(map[[2]int]int, n)
    start, goal := -1, -1
    for i, x := range rels {
        idx[[2]int{x.r, x.c}] = i
        switch x.ch {
        case '@':
            start = i
        case 'S':
            goal = i
        }
    }
    aut := &automaton{nbr: make([][4]int, n), start: start, goal: goal}
    dirs := [4][2]int{{-1, 0}, {1, 0}, {0, -1}, {0, 1}}
    for i, x := range rels {
        for d, dd := range dirs {
            if j, ok := idx[[2]int{x.r + dd[0], x.c + dd[1]}]; ok {
                aut.nbr[i][d] = j
            } else {
                aut.nbr[i][d] = -1
            }
        }
    }
    rev := make([][]int, n)
    for q := 0; q < n; q++ {
        for d := 0; d < 4; d++ {
            if p := aut.nbr[q][d]; p >= 0 {
                rev[p] = append(rev[p], q)
            }
        }
    }
    aut.dist1 = make([]int32, n)
    for i := range aut.dist1 {
        aut.dist1[i] = INF1
    }
    aut.dist1[goal] = 0
    bq := []int{goal}
    for qi := 0; qi < len(bq); qi++ {
        p := bq[qi]
        for _, q := range rev[p] {
            if aut.dist1[q] == INF1 {
                aut.dist1[q] = aut.dist1[p] + 1
                bq = append(bq, q)
            }
        }
    }
    return aut, key
}

func regionBroadcastMin(regionIdx int, region []string) int64 {
    H := len(region)
    W := 0
    for _, l := range region {
        if len(l) > W {
            W = len(l)
        }
    }
    compID := make([][]int, H)
    for r := range compID {
        compID[r] = make([]int, W)
        for c := 0; c < W; c++ {
            compID[r][c] = -1
        }
    }
    var compCells [][]pt
    for r := 0; r < H; r++ {
        for c := 0; c < len(region[r]); c++ {
            if region[r][c] == '#' || compID[r][c] != -1 {
                continue
            }
            var cells []pt
            queue := []pt{{r, c}}
            compID[r][c] = 0
            for len(queue) > 0 {
                p := queue[0]
                queue = queue[1:]
                cells = append(cells, p)
                for _, d := range [4]pt{{-1, 0}, {1, 0}, {0, -1}, {0, 1}} {
                    q := pt{p.r + d.r, p.c + d.c}
                    if q.r < 0 || q.r >= H || q.c < 0 || q.c >= len(region[q.r]) {
                        continue
                    }
                    if region[q.r][q.c] == '#' || compID[q.r][q.c] != -1 {
                        continue
                    }
                    compID[q.r][q.c] = 0
                    queue = append(queue, q)
                }
            }
            compCells = append(compCells, cells)
        }
    }

    // One automaton per DISTINCT component shape; identical copies move in lockstep.
    var autos []*automaton
    seen := map[string]bool{}
    for ci, cells := range compCells {
        var robots, shelters int
        for _, p := range cells {
            switch region[p.r][p.c] {
            case '@':
                robots++
            case 'S':
                shelters++
            }
        }
        if robots == 0 && shelters == 0 {
            continue
        }
        if robots != 1 || shelters != 1 {
            panic(fmt.Sprintf("region %d: component %d has %d robots / %d shelters",
                regionIdx, ci+1, robots, shelters))
        }
        aut, key := buildAutomaton(region, cells)
        if seen[key] {
            continue
        }
        seen[key] = true
        autos = append(autos, aut)
    }
    g := len(autos)
    fmt.Fprintf(os.Stderr, "region %d: %d components, %d distinct\n", regionIdx, len(compCells), g)

    startPos := make([]int, g)
    h0 := int32(0)
    for i, a := range autos {
        if a.dist1[a.start] == INF1 {
            panic(fmt.Sprintf("region %d: a robot can never reach its shelter", regionIdx))
        }
        startPos[i] = a.start
        if a.dist1[a.start] > h0 {
            h0 = a.dist1[a.start]
        }
    }
    encodePos := func(pos []int) string {
        b := make([]byte, 2*g)
        for i, p := range pos {
            b[2*i] = byte(p >> 8)
            b[2*i+1] = byte(p)
        }
        return string(b)
    }
    isGoal := func(pos []int) bool {
        for i, a := range autos {
            if pos[i] != a.goal {
                return false
            }
        }
        return true
    }
    if isGoal(startPos) {
        return 0
    }
    fmt.Fprintf(os.Stderr, "region %d: h0=%d\n", regionIdx, h0)

    startKey := encodePos(startPos)
    best := map[string]int32{startKey: 0}
    pq := &pqueue{}
    heap.Push(pq, pitem{f: h0, g: 0, key: startKey})
    pos := make([]int, g)
    nxt := make([]int, g)
    pops := 0
    for pq.Len() > 0 {
        it := heap.Pop(pq).(pitem)
        if bg, ok := best[it.key]; !ok || bg != it.g {
            continue
        }
        pops++
        if pops%1000000 == 0 {
            fmt.Fprintf(os.Stderr, "region %d: pops=%d heap=%d\n", regionIdx, pops, pq.Len())
        }
        for i := 0; i < g; i++ {
            pos[i] = int(it.key[2*i])<<8 | int(it.key[2*i+1])
        }
        if isGoal(pos) {
            return int64(it.g)
        }
        g2 := it.g + 1
        for d := 0; d < 4; d++ {
            moved := false
            for i := 0; i < g; i++ {
                if j := autos[i].nbr[pos[i]][d]; j >= 0 {
                    nxt[i] = j
                    moved = true
                } else {
                    nxt[i] = pos[i]
                }
            }
            if !moved {
                continue
            }
            key2 := encodePos(nxt)
            if bg, ok := best[key2]; !ok || g2 < bg {
                h := int32(0)
                for i := 0; i < g; i++ {
                    if d1 := autos[i].dist1[nxt[i]]; d1 > h {
                        h = d1
                    }
                }
                best[key2] = g2
                heap.Push(pq, pitem{f: g2 + h, g: g2, key: key2})
            }
        }
    }
    panic(fmt.Sprintf("region %d: no broadcast sequence found", regionIdx))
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
        m := regionBroadcastMin(i+1, region)
        fmt.Fprintf(os.Stderr, "region %d: minimum %d\n", i+1, m)
        product.Mul(product, big.NewInt(m))
    }
    fmt.Println(product)
}
