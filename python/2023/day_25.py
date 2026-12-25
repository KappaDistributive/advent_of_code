from collections import deque
from pathlib import Path


class Graph:

    def __init__(self, data: list[str]):
        self.adj: dict[str, set[str]] = {}
        for line in data:
            nodes: list[str] = [x.removesuffix(":") for x in line.split(" ")]
            for end in nodes[1:]:
                self.add_edge(nodes[0], end)

    def add_edge(self, u: str, v: str) -> None:
        self.adj.setdefault(u, set()).add(v)
        self.adj.setdefault(v, set()).add(u)

    def remove_edge(self, u: str, v: str) -> None:
        self.adj.get(u, set()).discard(v)
        self.adj.get(v, set()).discard(u)

    def has_edge(self, u: str, v: str) -> bool:
        return v in self.adj.get(u, set())

    def edges(self) -> set[frozenset[str]]:
        return {frozenset((u, v)) for u, ngbrs in self.adj.items() for v in ngbrs}

    def reachable(self, u: str) -> set[str]:
        result: set[str] = {u}
        frontier: set[str] = {u}
        while frontier:
            consider: set[str] = set()
            for node in frontier:
                for v in self.adj.get(node, set()):
                    if v not in result:
                        consider.add(v)
            result.update(consider)
            frontier = consider
        return result

    def connected_components(self) -> set[frozenset[str]]:
        components: set[frozenset[str]] = set()
        seen: set[str] = set()
        for node in self.adj:
            if node not in seen:
                component = self.reachable(node)
                seen.update(component)
                components.add(frozenset(component))
        return components


def min_cut_side(graph: Graph, s: str, t: str, cut_size: int = 3) -> set[str] | None:
    """Push unit flow from s to t along edge-disjoint paths.

    Returns the nodes on s's side of the cut if the max flow is exactly
    cut_size, or None if more than cut_size edge-disjoint paths exist.
    """
    flow: dict[tuple[str, str], int] = {}

    def residual(u: str, v: str) -> int:
        return 1 - flow.get((u, v), 0)

    def bfs() -> tuple[dict[str, str], set[str]]:
        parent: dict[str, str] = {s: s}
        queue: deque[str] = deque([s])
        while queue:
            u = queue.popleft()
            if u == t:
                break
            for v in graph.adj[u]:
                if v not in parent and residual(u, v) > 0:
                    parent[v] = u
                    queue.append(v)
        return parent, set(parent)

    for _ in range(cut_size + 1):
        parent, visited = bfs()
        if t not in parent:
            return visited
        v = t
        while v != s:
            u = parent[v]
            flow[(u, v)] = flow.get((u, v), 0) + 1
            flow[(v, u)] = flow.get((v, u), 0) - 1
            v = u
    return None


def part_one(data: list[str]) -> int:
    graph = Graph(data)
    nodes = list(graph.adj)
    s = nodes[0]
    for t in nodes[1:]:
        side = min_cut_side(graph, s, t)
        if side is not None:
            return len(side) * (len(nodes) - len(side))
    return 0


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2023/input_25.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
