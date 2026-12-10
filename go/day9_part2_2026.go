package main

import (
    "bytes"
    "fmt"
    "math/bits"
    "os"
)

const (
    vertical byte = 1 << iota
    horizontal
    cornerF
    corner7
    cornerL
    cornerJ

    all = vertical | horizontal |
        cornerF | corner7 | cornerL | cornerJ
)

// Shapes connecting in each direction: up, right, down, left.
var connects = [4]byte{
    vertical | cornerL | cornerJ,
    horizontal | cornerF | cornerL,
    vertical | cornerF | corner7,
    horizontal | corner7 | cornerJ,
}

var costs = [6]int64{2, 3, 5, 7, 11, 13}

func encode(c byte) byte {
    switch c {
    case '#':
        return 0
    case '.':
        return all
    case '|':
        return vertical
    case '-':
        return horizontal
    case 'F':
        return cornerF
    case '7':
        return corner7
    case 'L':
        return cornerL
    case 'J':
        return cornerJ
    default:
        panic("invalid tile")
    }
}

func singleton(m byte) bool { return m != 0 && m&(m-1) == 0 }

var offs [4]int32 // up, right, down, left; set from stride

type undoRec struct {
    kind uint8 // 0: mask, 1: done, 2: parent, 3: size
    idx  int32
    val  int32
}

type mark struct{ logLen, qLen int }

type board struct {
    grid      []byte
    done      []bool
    parent    []int32
    sz        []int32
    log       []undoRec
    queue     []int32
    open      []int32
    traceList []int32
    assigned  int
}

func (b *board) mark() mark { return mark{len(b.log), len(b.queue)} }

func (b *board) rollback(m mark) {
    for k := len(b.log) - 1; k >= m.logLen; k-- {
        u := b.log[k]
        switch u.kind {
        case 0:
            b.grid[u.idx] = byte(u.val)
        case 1:
            b.done[u.idx] = false
            b.assigned--
        case 2:
            b.parent[u.idx] = u.val
        case 3:
            b.sz[u.idx] = u.val
        }
    }
    b.log = b.log[:m.logLen]
    b.queue = b.queue[:m.qLen]
}

func (b *board) setMask(i int32, m byte) {
    if b.grid[i] == m {
        return
    }
    b.log = append(b.log, undoRec{kind: 0, idx: i, val: int32(b.grid[i])})
    b.grid[i] = m
}

func (b *board) find(x int32) int32 {
    for b.parent[x] != x {
        x = b.parent[x]
    }
    return x
}

// union merges the components of a and c. An edge inside an existing
// component closes a loop, which is only legal for the final full cycle.
func (b *board) union(a, c int32) bool {
    ra, rb := b.find(a), b.find(c)
    if ra == rb {
        return b.sz[ra] == int32(len(b.traceList)) && b.assigned == len(b.traceList)
    }
    if b.sz[ra] < b.sz[rb] {
        ra, rb = rb, ra
    }
    b.log = append(b.log,
        undoRec{kind: 2, idx: rb, val: b.parent[rb]},
        undoRec{kind: 3, idx: ra, val: b.sz[ra]})
    b.parent[rb] = ra
    b.sz[ra] += b.sz[rb]
    return true
}

func (b *board) assign(i int32, shape byte) bool {
    b.log = append(b.log, undoRec{kind: 1, idx: i, val: 0})
    b.done[i] = true
    b.assigned++
    b.setMask(i, shape)

    for d, o := range offs {
        n := i + o
        nb := b.grid[n]
        if shape&connects[d] != 0 {
            // i connects toward n.
            if nb == 0 {
                return false
            }
            if b.done[n] {
                if nb&connects[d^2] == 0 {
                    return false
                }
                if !b.union(i, n) {
                    return false
                }
            } else {
                nm := nb & connects[d^2]
                if nm == 0 {
                    return false
                }
                b.setMask(n, nm)
                b.queue = append(b.queue, n)
            }
        } else {
            // i does not connect toward n.
            if nb == 0 {
                continue
            }
            if b.done[n] {
                if nb&connects[d^2] != 0 {
                    return false
                }
                continue
            }
            nm := nb &^ connects[d^2]
            if nm == 0 {
                return false
            }
            b.setMask(n, nm)
            b.queue = append(b.queue, n)
        }
    }
    return true
}

func (b *board) propagate(from int) bool {
    for head := from; head < len(b.queue); head++ {
        i := b.queue[head]
        if b.done[i] {
            continue
        }
        m := b.grid[i]
        if m == 0 {
            return false
        }
        if singleton(m) {
            if !b.assign(i, m) {
                return false
            }
        }
    }
    return true
}

func (b *board) verify() bool {
    if b.assigned != len(b.traceList) {
        return false
    }
    root := b.find(b.traceList[0])
    for _, i := range b.traceList {
        if b.find(i) != root {
            return false
        }
    }
    return true
}

var nodes int64

func (b *board) search(ptr int) bool {
    for ptr < len(b.open) && b.done[b.open[ptr]] {
        ptr++
    }
    if ptr == len(b.open) {
        return b.verify()
    }
    i := b.open[ptr]
    nodes++

    // Collect remaining candidates for this tile.
    var cands [6]byte
    n := 0
    for m := b.grid[i]; m != 0; {
        bit := m & (-m)
        m &^= bit
        cands[n] = bit
        n++
    }

    // Heuristic: try shapes touching assigned neighbours first.
    score := func(shape byte) int {
        s := 0
        for d, o := range offs {
            if shape&connects[d] != 0 && b.done[i+o] {
                s++
            }
        }
        return s
    }
    for a := 1; a < n; a++ {
        for c := a; c > 0 && score(cands[c]) > score(cands[c-1]); c-- {
            cands[c], cands[c-1] = cands[c-1], cands[c]
        }
    }

    for k := 0; k < n; k++ {
        mk := b.mark()
        qs := len(b.queue)
        if b.assign(i, cands[k]) && b.propagate(qs) && b.search(ptr+1) {
            return true
        }
        b.rollback(mk)
    }
    return false
}

func solve2(data []byte) int64 {
    data = bytes.TrimSpace(data)
    if len(data) == 0 {
        return 0
    }

    first, _, _ := bytes.Cut(data, []byte{'\n'})
    w := len(bytes.TrimSuffix(first, []byte{'\r'}))
    h := 1 + bytes.Count(data, []byte{'\n'})

    stride := w + 2
    grid := make([]byte, (h+2)*stride)

    for y := 1; y <= h; y++ {
        var line []byte
        line, data, _ = bytes.Cut(data, []byte{'\n'})
        line = bytes.TrimSuffix(line, []byte{'\r'})
        if len(line) != w {
            panic("nonrectangular board")
        }
        for x, c := range line {
            grid[y*stride+x+1] = encode(c)
        }
    }

    offs = [4]int32{-int32(stride), 1, int32(stride), -1}

    // ---- Part 1: initial deductions ----
    queue := make([]int32, 0, w*h)
    for y := 1; y <= h; y++ {
        for i := y*stride + 1; i <= y*stride+w; i++ {
            m := grid[i]
            if m == 0 || singleton(m) {
                continue
            }
            for d, o := range offs {
                neighbor := grid[int(i)+int(o)]
                opposite := connects[d^2]
                if neighbor&opposite == 0 {
                    m &^= connects[d]
                } else if neighbor&^opposite == 0 {
                    m &= connects[d]
                }
            }
            if m == 0 {
                panic("contradictory tile constraints")
            }
            grid[i] = m
            if singleton(m) {
                queue = append(queue, int32(i))
            }
        }
    }

    // ---- Part 1: propagate to fixpoint ----
    for head := 0; head < len(queue); head++ {
        i := queue[head]
        m := grid[i]
        for d, o := range offs {
            j := int(i) + int(o)
            old := grid[j]
            if old == 0 || singleton(old) {
                continue
            }
            next := old
            if m&connects[d] != 0 {
                next &= connects[d^2]
            } else {
                next &^= connects[d^2]
            }
            if next == 0 {
                panic("contradictory tile constraints")
            }
            if next == old {
                continue
            }
            grid[j] = next
            if singleton(next) {
                queue = append(queue, int32(j))
            }
        }
    }

    // ---- Part 2: complete to a single closed loop ----
    b := &board{
        grid:   grid,
        done:   make([]bool, len(grid)),
        parent: make([]int32, len(grid)),
        sz:     make([]int32, len(grid)),
    }
    for i := range b.parent {
        b.parent[i] = int32(i)
        b.sz[i] = 1
    }
    for i, m := range grid {
        if m != 0 {
            b.traceList = append(b.traceList, int32(i))
        }
    }

    // Assign every tile that is already determined.
    for y := 1; y <= h; y++ {
        for x := 1; x <= w; x++ {
            i := y*stride + x
            if singleton(grid[i]) {
                b.queue = append(b.queue, int32(i))
            }
        }
    }
    if !b.propagate(0) {
        panic("determined tiles are inconsistent with a single loop")
    }

    // Whatever is still free becomes the search space.
    for y := 1; y <= h; y++ {
        for x := 1; x <= w; x++ {
            i := y*stride + x
            if grid[i] != 0 && !b.done[i] {
                b.open = append(b.open, int32(i))
            }
        }
    }
    fmt.Fprintf(os.Stderr, "free tiles to search: %d\n", len(b.open))

    if !b.search(0) {
        panic("no single-loop completion found")
    }
    fmt.Fprintf(os.Stderr, "search nodes: %d\n", nodes)

    var total int64
    for y := 0; y < h; y++ {
        for x := 0; x < w; x++ {
            m := grid[(y+1)*stride+x+1]
            if singleton(m) {
                total += costs[bits.TrailingZeros8(m)] * int64(1+y+1000*x)
            }
        }
    }
    return total
}

func main() {
    data, err := os.ReadFile("input.txt")
    if err != nil {
        panic(err)
    }
    fmt.Println(solve2(data))
}
