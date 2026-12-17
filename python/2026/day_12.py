import re
from collections.abc import Callable, Iterable, Iterator
from dataclasses import dataclass, field
from enum import Enum
from heapq import heappop, heappush
from itertools import count
from pathlib import Path

START_ROOM = "T"


class Side(Enum):
    N = (0, -1)
    E = (1, 0)
    S = (0, 1)
    W = (-1, 0)

    @property
    def opposite(self) -> "Side":
        return {Side.N: Side.S, Side.S: Side.N, Side.E: Side.W, Side.W: Side.E}[self]


@dataclass(eq=False)
class Room:
    name: str
    size: int
    # Recursive mode: children[y][x] is the Room deployed at that cell.
    children: tuple[tuple["Room", ...], ...] = field(default=(), repr=False)
    # Mundane mode: floor[y][x] is True for empty space, False for wall.
    floor: tuple[tuple[bool, ...], ...] = field(default=(), repr=False)
    # Mundane mode: door[side] = (x, y) of the single opening on that edge.
    door: dict[Side, tuple[int, int]] = field(default_factory=dict)

    def child_cells(self) -> Iterator[tuple[int, int, "Room"]]:
        for y, row in enumerate(self.children):
            for x, child in enumerate(row):
                yield x, y, child

    def neighbours(self, x: int, y: int) -> Iterator[tuple[int, int]]:
        for dx, dy in (s.value for s in Side):
            nx, ny = x + dx, y + dy
            if 0 <= nx < self.size and 0 <= ny < self.size and self.floor[ny][nx]:
                yield nx, ny


def parse(lines: list[str]) -> dict[str, Room]:
    blocks: list[list[str]] = []
    current: list[str] = []
    for line in lines + [""]:
        if line.strip():
            current.append(line.strip())
        elif current:
            blocks.append(current)
            current = []
    assert len(blocks) % 3 == 0, "expected header/template/layout triples"

    raw: dict[str, tuple[list[str], list[str]]] = {}
    for i in range(0, len(blocks), 3):
        header, template, layout = blocks[i : i + 3]
        match = re.fullmatch(r'Room "(.)":', header[0])
        assert match and len(header) == 1, f"unexpected header: {header}"
        raw[match.group(1)] = (template, layout)

    sizes = {len(t) for t, _ in raw.values()}
    assert len(sizes) == 1, f"rooms differ in size: {sizes}"
    n = sizes.pop()

    rooms = {name: Room(name, n) for name in raw}
    for name, (template, layout) in raw.items():
        assert len(layout) == n and all(len(r) == n for r in template + layout)
        assert set("".join(layout)) <= set("#.")
        room = rooms[name]
        room.children = tuple(tuple(rooms[c] for c in row) for row in template)
        room.floor = tuple(tuple(c == "." for c in row) for row in layout)

        edges = {
            Side.N: [(x, 0) for x in range(n)],
            Side.S: [(x, n - 1) for x in range(n)],
            Side.W: [(0, y) for y in range(n)],
            Side.E: [(n - 1, y) for y in range(n)],
        }
        for side, cells in edges.items():
            openings = [(x, y) for x, y in cells if room.floor[y][x]]
            assert len(openings) == 1, f"room {name} {side}: {openings}"
            room.door[side] = openings[0]

    assert START_ROOM in rooms
    return rooms


RoomGrid = list[list[Room]]


def expand(room: Room, n: int) -> RoomGrid:
    """Map of rooms after deploying `room` recursively and doing n expansions.

    n=0 is just room's own template. Side length is size ** (n + 1).
    """
    grid: RoomGrid = [list(row) for row in room.children]
    for _ in range(n):
        grid = [
            [child for cell in row for child in cell.children[sub_y]]
            for row in grid
            for sub_y in range(room.size)
        ]
    return grid


def deploy(grid: RoomGrid) -> list[list[bool]]:
    """Deploy every room of the map in mundane mode. True = floor."""
    return [
        [f for cell in row for f in cell.floor[sub_y]]
        for row in grid
        for sub_y in range(grid[0][0].size)
    ]


def resolve(room: Room, n: int) -> list[list[bool]]:
    """n recursive expansions of `room`, then mundane deployment."""
    return deploy(expand(room, n))


def render_rooms(grid: RoomGrid) -> str:
    return "\n".join("".join(cell.name for cell in row) for row in grid)


def render_floor(floor: list[list[bool]]) -> str:
    return "\n".join("".join("." if f else "#" for f in row) for row in floor)


# DoorDistances[a][b] = steps from door a to door b (absent = unreachable).
type DoorDistances = dict[Side, dict[Side, int]]
# A door inside a recursive room: (child x, child y, door of that child).
type Port = tuple[int, int, Side]


def dijkstra[T](
    start: T, neighbours: Callable[[T], Iterable[tuple[T, int]]]
) -> dict[T, int]:
    dist = {start: 0}
    heap = [(0, 0, start)]
    tie = count(1)  # nodes needn't be orderable
    while heap:
        d, _, node = heappop(heap)
        if d > dist[node]:
            continue
        for nxt, w in neighbours(node):
            if d + w < dist.get(nxt, d + w + 1):
                dist[nxt] = d + w
                heappush(heap, (d + w, next(tie), nxt))
    return dist


def mundane_distances(room: Room) -> DoorDistances:
    def step(cell: tuple[int, int]) -> Iterator[tuple[tuple[int, int], int]]:
        return ((nb, 1) for nb in room.neighbours(*cell))

    result: DoorDistances = {}
    for a in Side:
        dist = dijkstra(room.door[a], step)
        result[a] = {
            b: dist[room.door[b]] for b in Side if b != a and room.door[b] in dist
        }
    return result


def recursive_distances(room: Room, inner: dict[Room, DoorDistances]) -> DoorDistances:
    n, mid = room.size, room.size // 2

    def step(port: Port) -> Iterator[tuple[Port, int]]:
        x, y, side = port
        for other, w in inner[room.children[y][x]][side].items():
            yield (x, y, other), w
        (dx, dy), back = side.value, side.opposite
        if 0 <= x + dx < n and 0 <= y + dy < n:
            yield (x + dx, y + dy, back), 1

    def edge(side: Side, i: int) -> Port:
        match side:
            case Side.N:
                return i, 0, side
            case Side.S:
                return i, n - 1, side
            case Side.W:
                return 0, i, side
            case Side.E:
                return n - 1, i, side

    boundary = {edge(s, i): i == mid for s in Side for i in range(n)}
    seen: set[Port] = set()
    for port in boundary:
        if port not in seen:
            component = dijkstra(port, step).keys()
            seen |= component
            ports = [p for p in boundary if p in component]
            assert len(ports) <= 1 or all(boundary[p] for p in ports), room.name

    result: DoorDistances = {}
    for a in Side:
        dist = dijkstra(edge(a, mid), step)
        result[a] = {
            b: dist[edge(b, mid)] for b in Side if b != a and edge(b, mid) in dist
        }
    return result


def part_one(lines: list[str]) -> int:
    rooms = parse(lines).values()
    distances = {room: mundane_distances(room) for room in rooms}
    for _ in range(9):
        distances = {room: recursive_distances(room, distances) for room in rooms}
    start = next(room for room in rooms if room.name == START_ROOM)
    return distances[start][Side.W][Side.E]


def part_two(_: list[str]) -> int:
    return 0


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_12.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
