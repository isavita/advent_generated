package main

import (
	"bufio"
	"container/heap"
	"fmt"
	"io"
	"os"
	"strings"
	"time"
)

const (
	N = iota
	E
	S
	W
)

type Edge struct {
	to int
	w  int64
	id int
}
type Port struct{ pos, node int }
type Graph struct {
	size  int
	adj   [][]Edge
	ports [4][]Port
	edges int
}

func (g *Graph) node() int {
	id := len(g.adj)
	g.adj = append(g.adj, nil)
	return id
}
func (g *Graph) add(u, v int, w int64) {
	if u == v {
		return
	}
	g.adj[u] = append(g.adj[u], Edge{v, w, g.edges})
	g.adj[v] = append(g.adj[v], Edge{u, w, g.edges})
	g.edges++
}

// Keep only components with at least two boundary ports, and contract
// all non-boundary degree-2 vertices. Every retained distance is exact.
func compress(g *Graph) *Graph {
	n := len(g.adj)
	ports := make([]int, n)
	for _, side := range g.ports {
		for _, p := range side {
			ports[p.node]++
		}
	}
	degree := make([]int, n)
	removed := make([]bool, n)
	queue := make([]int, 0, n/4)
	for u, a := range g.adj {
		degree[u] = len(a)
		if ports[u] == 0 && degree[u] <= 1 {
			queue = append(queue, u)
		}
	}
	for head := 0; head < len(queue); head++ {
		u := queue[head]
		if removed[u] {
			continue
		}
		removed[u] = true
		for _, e := range g.adj[u] {
			if removed[e.to] {
				continue
			}
			degree[e.to]--
			if ports[e.to] == 0 && degree[e.to] == 1 {
				queue = append(queue, e.to)
			}
		}
	}
	// Only visit components that have a boundary vertex. An internal
	// cycle or a component with a single port cannot help a path.
	seen, keep := make([]bool, n), make([]bool, n)
	for u, count := range ports {
		if count == 0 || seen[u] {
			continue
		}
		queue = append(queue[:0], u)
		seen[u] = true
		count = 0
		for head := 0; head < len(queue); head++ {
			v := queue[head]
			count += ports[v]
			for _, e := range g.adj[v] {
				if !removed[e.to] && !seen[e.to] {
					seen[e.to] = true
					queue = append(queue, e.to)
				}
			}
		}
		if count >= 2 {
			for _, v := range queue {
				keep[v] = true
			}
		}
	}
	out := &Graph{size: g.size}
	ids := make([]int, n)
	for u := range ids {
		ids[u] = -1
		if keep[u] && (ports[u] != 0 || degree[u] != 2) {
			ids[u] = out.node()
		}
	}
	for u, id := range ids {
		if id < 0 {
			continue
		}
		for _, e := range g.adj[u] {
			if !keep[e.to] {
				continue
			}
			v, prev, w := e.to, e.id, e.w
			for ids[v] < 0 {
				for _, next := range g.adj[v] {
					if next.id != prev && keep[next.to] {
						v, prev, w = next.to, next.id, w+next.w
						break
					}
				}
			}
			if id < ids[v] {
				out.add(id, ids[v], w)
			}
		}
	}
	for s, side := range g.ports {
		for _, p := range side {
			if ids[p.node] >= 0 {
				out.ports[s] = append(out.ports[s], Port{p.pos, ids[p.node]})
			}
		}
	}
	return out
}

type Room struct{ recursive, mundane []string }

func parse(r io.Reader) map[byte]Room {
	scanner := bufio.NewScanner(r)
	rooms := make(map[byte]Room)
	var name byte
	var sections [2][]string
	section := 0
	active := false
	save := func() {
		if !active {
			return
		}
		if len(sections[0]) == 0 || len(sections[1]) == 0 {
			panic("missing room diagram")
		}
		rooms[name] = Room{sections[0], sections[1]}
	}
	for scanner.Scan() {
		line := strings.TrimSpace(scanner.Text())
		if strings.HasPrefix(line, `Room "`) {
			save()
			if len(line) < 9 || line[7] != '"' {
				panic("expected single ASCII room name")
			}
			name, sections, section, active = line[6], [2][]string{}, 0, true
		} else if active {
			if line == "" {
				if len(sections[0]) != 0 {
					section = 1
				}
			} else {
				sections[section] = append(sections[section], line)
			}
		}
	}
	if err := scanner.Err(); err != nil {
		panic(err)
	}
	save()
	return rooms
}

// A mundane room: one vertex per open cell; unit-weight grid edges.
func base(grid []string) *Graph {
	n := len(grid)
	g := &Graph{size: n}
	ids := make([]int, n*n)
	for i := range ids {
		ids[i] = -1
	}
	for y, row := range grid {
		if len(row) != n {
			panic("non-square mundane room")
		}
		for x := 0; x < n; x++ {
			if row[x] != '.' {
				continue
			}
			u := g.node()
			ids[y*n+x] = u
			if y == 0 {
				g.ports[N] = append(g.ports[N], Port{x, u})
			}
			if x == n-1 {
				g.ports[E] = append(g.ports[E], Port{y, u})
			}
			if y == n-1 {
				g.ports[S] = append(g.ports[S], Port{x, u})
			}
			if x == 0 {
				g.ports[W] = append(g.ports[W], Port{y, u})
			}
			if x > 0 && ids[y*n+x-1] >= 0 {
				g.add(u, ids[y*n+x-1], 1)
			}
			if y > 0 && ids[(y-1)*n+x] >= 0 {
				g.add(u, ids[(y-1)*n+x], 1)
			}
		}
	}
	return compress(g)
}

type Instance struct {
	g   *Graph
	off int
}

// Ports on each side are sorted by coordinate. Match in linear time.
func join(g *Graph, a Instance, sa int, b Instance, sb int) {
	pa, pb := a.g.ports[sa], b.g.ports[sb]
	for i, j := 0, 0; i < len(pa) && j < len(pb); {
		switch {
		case pa[i].pos < pb[j].pos:
			i++
		case pa[i].pos > pb[j].pos:
			j++
		default:
			g.add(a.off+pa[i].node, b.off+pb[j].node, 1)
			i++
			j++
		}
	}
}
func build(grid []string, prev map[byte]*Graph) *Graph {
	n := len(grid)
	childSize := prev[grid[0][0]].size
	g := &Graph{size: n * childSize}
	instances := make([]Instance, n*n)
	for y, row := range grid {
		if len(row) != n {
			panic("non-square recursive room")
		}
		for x := 0; x < n; x++ {
			child := prev[row[x]]
			if child == nil || child.size != childSize {
				panic("invalid child room")
			}
			off := len(g.adj)
			g.adj = append(g.adj, make([][]Edge, len(child.adj))...)
			for u, adj := range child.adj {
				for _, e := range adj {
					if u < e.to {
						g.add(off+u, off+e.to, e.w)
					}
				}
			}
			inst := Instance{child, off}
			instances[y*n+x] = inst
			if x > 0 {
				join(g, instances[y*n+x-1], E, inst, W)
			}
			if y > 0 {
				join(g, instances[(y-1)*n+x], S, inst, N)
			}
			for s, side := range child.ports {
				if (s == N && y != 0) || (s == S && y != n-1) || (s == W && x != 0) || (s == E && x != n-1) {
					continue
				}
				offset := x * childSize
				if s == E || s == W {
					offset = y * childSize
				}
				for _, p := range side {
					g.ports[s] = append(g.ports[s], Port{offset + p.pos, off + p.node})
				}
			}
		}
	}
	return compress(g)
}

type Item struct {
	node int
	dist int64
}
type PQ []Item

func (p PQ) Len() int           { return len(p) }
func (p PQ) Less(i, j int) bool { return p[i].dist < p[j].dist }
func (p PQ) Swap(i, j int)      { p[i], p[j] = p[j], p[i] }
func (p *PQ) Push(x any)        { *p = append(*p, x.(Item)) }
func (p *PQ) Pop() any          { a := *p; x := a[len(a)-1]; *p = a[:len(a)-1]; return x }

func shortest(g *Graph) int64 {
	const inf = int64(1<<63 - 1)
	dist := make([]int64, len(g.adj))
	target := make([]bool, len(g.adj))
	for i := range dist {
		dist[i] = inf
	}
	for _, p := range g.ports[E] {
		target[p.node] = true
	}
	pq := &PQ{}
	for _, p := range g.ports[W] {
		if dist[p.node] != 0 {
			dist[p.node] = 0
			heap.Push(pq, Item{p.node, 0})
		}
	}
	for pq.Len() > 0 {
		item := heap.Pop(pq).(Item)
		u, d := item.node, item.dist
		if d != dist[u] {
			continue
		}
		if target[u] {
			return d
		}
		for _, e := range g.adj[u] {
			nd := d + e.w
			if nd < dist[e.to] {
				dist[e.to] = nd
				heap.Push(pq, Item{e.to, nd})
			}
		}
	}
	return -1
}

func solve(rooms map[byte]Room, expansions int) int64 {
	prev := make(map[byte]*Graph)
	for name, r := range rooms {
		prev[name] = base(r.mundane)
	}
	// Initial T is already recursive, hence expansions+1 build steps.
	for level := 1; level <= expansions; level++ {
		start := time.Now()
		next := make(map[byte]*Graph)
		for name, r := range rooms {
			next[name] = build(r.recursive, prev)
		}
		prev = next
		t := prev['T']
		fmt.Fprintf(os.Stderr, "level %d: T nodes=%d edges=%d ports N/E/S/W=%d/%d/%d/%d (%.1fs)\n",
			level, len(t.adj), t.edges,
			len(t.ports[N]), len(t.ports[E]), len(t.ports[S]), len(t.ports[W]),
			time.Since(start).Seconds())
	}
	return shortest(build(rooms['T'].recursive, prev))
}

func main() {
	path := "input.txt"
	expansions := 8
	if len(os.Args) > 1 {
		path = os.Args[1]
	}
	if len(os.Args) > 2 {
		fmt.Sscanf(os.Args[2], "%d", &expansions)
	}
	f, err := os.Open(path)
	if err != nil {
		panic(err)
	}
	defer f.Close()
	rooms := parse(f)
	sizes := map[int]bool{}
	for _, r := range rooms {
		sizes[len(r.recursive)] = true
	}
	fmt.Fprintf(os.Stderr, "rooms: %d, grid size(s): %v, expansions: %d\n", len(rooms), sizes, expansions)
	fmt.Println(solve(rooms, expansions))
}
