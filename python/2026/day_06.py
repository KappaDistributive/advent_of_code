from collections import deque
from itertools import product
from pathlib import Path


def parse(data: str) -> dict[int, list[int]]:
    result: dict[int, list[int]] = {}
    for line in data.splitlines():
        splits = line.split("-")
        source = int(splits[0])
        destinations: list[int] = list(map(int, splits[1].split(",")))
        if source not in result:
            result[source] = destinations
        else:
            for dest in destinations:
                if dest not in result[source]:
                    result[source].append(dest)
        # Ensure adj is symmetric, i.e.
        # forall u,v: v in adj[u] <-> u in adj[v]
        for dest in destinations:
            if dest not in result:
                result[dest] = []
            if source not in result[dest]:
                result[dest].append(source)
    return result


Point = tuple[int, int]


def bfs(adj: dict[int, list[int]], s: int) -> dict[int, int]:
    dist = {s: 0}
    q = deque([s])
    while q:
        u = q.popleft()
        for w in adj[u]:
            if w not in dist:
                dist[w] = dist[u] + 1
                q.append(w)
    return dist


def graph_center(adj: dict[int, list[int]]):
    def ecc(s):
        return max(bfs(adj, s).values())

    e = {v: ecc(v) for v in adj}
    r = min(e.values())
    return [v for v in adj if e[v] == r], r


def part_one(adj: dict[int, list[int]]) -> int:
    centers, _ = graph_center(adj)
    assert len(centers) == 1
    return centers[0]


def embed(adj: dict[int, list[int]]) -> dict[int, Point]:
    """Grid coordinates are determined, up to symmetry,
    via distances from two adjacent corners."""
    corners = [v for v in adj if len(adj[v]) == 2]
    a = corners[0]
    da = bfs(adj, a)
    side = max(da.values()) // 2  # = N - 1
    b = next(c for c in corners if da[c] == side)
    db = bfs(adj, b)
    return {v: ((da[v] - db[v] + side) // 2, (da[v] + db[v] - side) // 2) for v in adj}


# The 8 symmetries of the square (dihedral group D4), each written as
# (swap, sx, sy): optionally swap the axes, then scale x by sx and y by sy.
Symmetry = tuple[bool, int, int]
SYMMETRIES: list[Symmetry] = list(product((False, True), (1, -1), (1, -1)))


def transform(sym: Symmetry, p: Point) -> Point:
    swap, sx, sy = sym
    x, y = (p[1], p[0]) if swap else p
    return sx * x, sy * y


def locate(adj: dict[int, list[int]], anchors: dict[int, Point], target: int) -> Point:
    # embed() is only correct up to an unknown symmetry f and translation t:
    #     true(k) == transform(f, pos[k]) + t    for every vertex k
    pos = embed(adj)

    for sym in SYMMETRIES:
        offsets = set()
        for k, (ax, ay) in anchors.items():
            mx, my = transform(sym, pos[k])
            offsets.add((ax - mx, ay - my))
        if len(offsets) == 1:
            (dx, dy) = offsets.pop()
            x, y = transform(sym, pos[target])
            return x + dx, y + dy

    raise ValueError("no orientation matches the anchors")


def part_two(adj: dict[int, list[int]]) -> Point:
    return locate(adj, {1: (47, 30), 2: (29, 59), 3: (56, 35)}, 2026)


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_06.txt"
    with open(path, "r") as f:
        data = parse(f.read())

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
