from enum import Enum
from functools import cache
from pathlib import Path

Point = tuple[int, int]


def extract_depth(data: list[str]) -> int:
    return int(data[0].split(":")[1])


def extract_target(data: list[str]) -> Point:
    x, y = data[1].split(":")[1].split(",")
    return int(x), int(y)


class GroundType(Enum):
    ROCKY = 0
    WET = 1
    NARROW = 2

    def __str__(self) -> str:
        return {GroundType.ROCKY: ".", GroundType.WET: "=", GroundType.NARROW: "|"}[
            self
        ]


class Cave:
    def __init__(self, data: list[str], divisor: int = 20183) -> None:
        self.divisor = divisor
        self.depth = extract_depth(data)
        self.target = extract_target(data)
        self.geological_index = cache(self._geological_index)

    def _geological_index(self, position: Point) -> int:
        x, y = position
        if position in ((0, 0), self.target):
            return 0
        if y == 0:
            return x * 16807
        if x == 0:
            return y * 48271
        return self.erosion_level((x - 1, y)) * self.erosion_level((x, y - 1))

    def erosion_level(self, position: Point) -> int:
        return (self.geological_index(position) + self.depth) % self.divisor

    def ground_type(self, position: Point) -> GroundType:
        return GroundType(self.erosion_level(position) % 3)

    def risk_level(self) -> int:
        tx, ty = self.target
        # Fill row by row so the memoised recursion never goes deep.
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


def part_two(data: list[str]) -> int:
    # Not yet solved in the C++ version either.
    return 2


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2018/input_22.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()
    print(f"Part one: {part_one(data)}")
    print(f"Part two: {part_two(data)}")
