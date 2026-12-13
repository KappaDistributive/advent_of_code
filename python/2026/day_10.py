from collections import deque
from dataclasses import dataclass
from heapq import heappop, heappush
from math import prod
from pathlib import Path


@dataclass(frozen=True, order=True)
class Point:
    x: int
    y: int

    def __add__(self, other: "Point") -> "Point":
        return Point(self.x + other.x, self.y + other.y)


def get_offset(direction: str) -> Point:
    assert direction in "udlr"
    match direction:
        case "u":
            return Point(0, -1)
        case "d":
            return Point(0, 1)
        case "l":
            return Point(-1, 0)
        case "r":
            return Point(1, 0)
        case _:
            raise RuntimeError("This should never happen.")


class Area:

    def __init__(self, lines: list[str]):
        self.robots: list[Point] = []
        self.area: list[str] = []
        self.height: int = len(lines)
        self.width: int = len(lines[0])
        for y in range(len(lines)):
            self.area.append(lines[y].replace("@", "."))
            for x in range(len(lines[0])):
                symbol = lines[y][x]
                if symbol == "@":
                    self.robots.append(Point(x, y))

    def is_free(self, pos: Point) -> bool:
        return self.area[pos.y][pos.x] != "#"

    def is_safe(self, pos: Point) -> bool:
        return self.area[pos.y][pos.x] == "S"

    def step(self, pos: Point, direction: str) -> Point:
        """Move `pos` one tile in `direction`, staying put if blocked."""
        new_pos = pos + get_offset(direction)
        return new_pos if self.is_free(new_pos) else pos

    def shelter_distances(self) -> dict[Point, int]:
        """Fewest steps from every reachable tile to the nearest shelter.

        Runs a single multi-source BFS outwards from all shelters; moves are
        symmetric, so this equals the distance from each tile to safety.
        """
        shelters = [
            Point(x, y)
            for y in range(self.height)
            for x in range(self.width)
            if self.is_safe(Point(x, y))
        ]
        distances = {pos: 0 for pos in shelters}
        queue = deque(shelters)
        while queue:
            pos = queue.popleft()
            for direction in "udlr":
                new_pos = self.step(pos, direction)
                if new_pos not in distances:
                    distances[new_pos] = distances[pos] + 1
                    queue.append(new_pos)
        return distances

    def min_steps(self) -> int:
        """Fewest steps to make all robots safe, moving one robot at a time.

        Every robot is walled off in its own maze, so they never interact and
        the shortest paths can simply be added up.
        """
        distances = self.shelter_distances()
        return sum(distances[robot] for robot in self.robots)

    def min_broadcast_steps(self) -> int:
        """Fewest broadcast instructions until every robot sits in a shelter.

        A* over the joint robot positions. Each instruction moves every robot
        at most one tile, so the largest remaining single-robot distance is an
        admissible heuristic.
        """
        distances = self.shelter_distances()

        def heuristic(positions: tuple[Point, ...]) -> int:
            return max(distances[pos] for pos in positions)

        start = tuple(self.robots)
        best = {start: 0}
        queue = [(heuristic(start), 0, start)]
        while queue:
            _, steps, positions = heappop(queue)
            if steps > best[positions]:
                continue
            if all(self.is_safe(pos) for pos in positions):
                return steps
            for direction in "udlr":
                new_positions = tuple(self.step(pos, direction) for pos in positions)
                if steps + 1 < best.get(new_positions, steps + 2):
                    best[new_positions] = steps + 1
                    heappush(
                        queue,
                        (steps + 1 + heuristic(new_positions), steps + 1, new_positions),
                    )
        raise ValueError("Robots cannot all reach safety simultaneously.")

    def at(self, pos: Point) -> str:
        if pos in self.robots:
            return "@"
        return self.area[pos.y][pos.x]

    def __str__(self) -> str:
        buffer: list[str] = []
        for y in range(self.height):
            for x in range(self.width):
                buffer.append(self.at(Point(x, y)))
            buffer.append("\n")
        return "".join(buffer)


def parse(data: str) -> list[Area]:
    areas: list[Area] = []
    lines = data.splitlines()
    buffer: list[str] = []
    for line in lines:
        if not line:
            areas.append(Area(buffer))
            buffer = []
        else:
            buffer.append(line)
    if buffer:
        areas.append(Area(buffer))

    return areas


def part_one(data: str) -> int:
    areas = parse(data)
    result: int = 1
    for area in areas:
        steps = area.min_steps()
        # print(area)
        # print(f" --> {steps}")
        result *= steps
    return result


def part_two(data: str) -> int:
    return prod(area.min_broadcast_steps() for area in parse(data))


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_10.txt"
    with open(path, "r") as f:
        data = f.read()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
