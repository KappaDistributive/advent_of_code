from collections import deque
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


def graph_center(adj: dict[int, list[int]]):
    def ecc(s):
        dist = {s: 0}
        q = deque([s])
        while q:
            u = q.popleft()
            for w in adj[u]:
                if w not in dist:
                    dist[w] = dist[u] + 1
                    q.append(w)
        return max(dist.values())

    e = {v: ecc(v) for v in adj}
    r = min(e.values())
    return [v for v in adj if e[v] == r], r


def part_one(adj: dict[int, list[int]]) -> int:
    print(graph_center(adj))
    return 0


def part_two(_: dict[int, list[int]]) -> int:
    return 0


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_06.txt"
    with open(path, "r") as f:
        data = parse(f.read())

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
