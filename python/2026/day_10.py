from collections import deque
from dataclasses import dataclass
from pathlib import Path


@dataclass(frozen=True)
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

    def bfs(self, robot: int) -> int:
        """Fewest steps for a single robot to reach safety."""
        start = self.robots[robot]
        seen = {start}
        queue = deque([(start, 0)])
        while queue:
            pos, steps = queue.popleft()
            if self.area[pos.y][pos.x] == "S":
                return steps
            for direction in "udlr":
                new_pos = pos + get_offset(direction)
                if new_pos not in seen and self.area[new_pos.y][new_pos.x] != "#":
                    seen.add(new_pos)
                    queue.append((new_pos, steps + 1))
        raise ValueError(f"Robot {robot} cannot reach safety.")

    def min_steps(self) -> int:
        """Fewest steps to make all robots safe, moving one robot at a time.

        Every robot is walled off in its own maze, so they never interact and
        the shortest paths can simply be added up.
        """
        return sum(self.bfs(robot) for robot in range(len(self.robots)))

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


def part_two(_: str) -> int:
    return 0


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_10.txt"
    with open(path, "r") as f:
        data = f.read()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
