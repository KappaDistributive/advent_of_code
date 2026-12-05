import heapq
from enum import Enum, auto
from functools import total_ordering
from pathlib import Path

Point = tuple[int, int]


def extract_depth(data: list[str]) -> int:
    return int(data[0].split(":")[1])


def extract_target(data: list[str]) -> Point:
    x, y = data[1].split(":")[1].split(",")
    return int(x), int(y)


@total_ordering
class Tool(Enum):
    NEITHER = auto()
    TORCH = auto()
    CLIMBING_GEAR = auto()

    def __lt__(self, other: object) -> bool:
        # Arbitrary but consistent order, so states can sit in a heap.
        if not isinstance(other, Tool):
            return NotImplemented
        return self.value < other.value


class GroundType(Enum):
    ROCKY = 0
    WET = 1
    NARROW = 2

    def __str__(self) -> str:
        return {GroundType.ROCKY: ".", GroundType.WET: "=", GroundType.NARROW: "|"}[
            self
        ]

    @property
    def allowed_tools(self) -> frozenset[Tool]:
        return ALLOWED_TOOLS[self]

    def allows(self, tool: Tool) -> bool:
        return tool in self.allowed_tools

    def other_tool(self, tool: Tool) -> Tool:
        """The tool to switch to from `tool`, which must be allowed here."""
        (other,) = self.allowed_tools - {tool}
        return other


ALLOWED_TOOLS = {
    GroundType.ROCKY: frozenset({Tool.CLIMBING_GEAR, Tool.TORCH}),
    GroundType.WET: frozenset({Tool.CLIMBING_GEAR, Tool.NEITHER}),
    GroundType.NARROW: frozenset({Tool.TORCH, Tool.NEITHER}),
}


class Cave:
    def __init__(self, data: list[str], divisor: int = 20183) -> None:
        self.divisor = divisor
        self.depth = extract_depth(data)
        self.target = extract_target(data)
        # erosion[y][x]; grown on demand and always filled in row-major order,
        # so every cell's left and upper neighbours already exist.
        self._erosion: list[list[int]] = []
        self._width = 0

    def _grow(self, width: int, height: int) -> None:
        width = max(width, self._width)
        for y in range(height):
            if y == len(self._erosion):
                self._erosion.append([])
            row = self._erosion[y]
            for x in range(len(row), width):
                if (x, y) in ((0, 0), self.target):
                    index = 0
                elif y == 0:
                    index = x * 16807
                elif x == 0:
                    index = y * 48271
                else:
                    index = row[x - 1] * self._erosion[y - 1][x]
                row.append((index + self.depth) % self.divisor)
        self._width = width

    def erosion_level(self, position: Point) -> int:
        x, y = position
        if y >= len(self._erosion) or x >= self._width:
            # Double to keep the number of regrowths logarithmic.
            self._grow(max(2 * x, self._width, 1), max(2 * y, len(self._erosion), 1))
        return self._erosion[y][x]

    def ground_type(self, position: Point) -> GroundType:
        return GroundType(self.erosion_level(position) % 3)

    def risk_level(self) -> int:
        tx, ty = self.target
        return sum(
            self.ground_type((x, y)).value for y in range(ty + 1) for x in range(tx + 1)
        )

    def __str__(self) -> str:
        tx, ty = self.target
        return "\n".join(
            "".join(str(self.ground_type((x, y))) for x in range(tx + 1))
            for y in range(ty + 1)
        )


def part_one(data: list[str]) -> int:
    return Cave(data).risk_level()


State = tuple[int, int, Tool]


class Direction(Enum):
    RIGHT = (1, 0)
    LEFT = (-1, 0)
    DOWN = (0, 1)
    UP = (0, -1)

    def step(self, position: Point) -> Point:
        dx, dy = self.value
        x, y = position
        return x + dx, y + dy


def in_cave(position: Point) -> bool:
    """The cave extends infinitely right and down from the mouth at 0,0."""
    x, y = position
    return x >= 0 and y >= 0


def moves(cave: Cave, x: int, y: int, tool: Tool) -> list[Point]:
    """Adjacent positions that can be entered while holding `tool`."""
    neighbours = (direction.step((x, y)) for direction in Direction)
    return [
        neighbour
        for neighbour in neighbours
        if in_cave(neighbour) and cave.ground_type(neighbour).allows(tool)
    ]


def fastest_route(cave: Cave) -> int:
    start: State = (0, 0, Tool.TORCH)
    goal: State = (*cave.target, Tool.TORCH)
    best: dict[State, int] = {start: 0}
    queue: list[tuple[int, State]] = [(0, start)]
    while queue:
        minutes, state = heapq.heappop(queue)
        assert isinstance(minutes, int)
        if state == goal:
            return minutes
        if minutes > best[state]:
            continue
        x, y, tool = state
        ground = cave.ground_type((x, y))
        candidates = [((x, y, ground.other_tool(tool)), minutes + 7)]
        candidates.extend(
            ((nx, ny, tool), minutes + 1) for nx, ny in moves(cave, x, y, tool)
        )
        for next_state, next_minutes in candidates:
            if next_minutes < best.get(next_state, next_minutes + 1):
                best[next_state] = next_minutes
                heapq.heappush(queue, (next_minutes, next_state))
    raise ValueError("Target unreachable")


def part_two(data: list[str]) -> int:
    return fastest_route(Cave(data))


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2018/input_22.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()
    print(f"Part one: {part_one(data)}")
    print(f"Part two: {part_two(data)}")
