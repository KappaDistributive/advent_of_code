from collections import Counter
from collections.abc import Iterator
from pathlib import Path

OFFSETS: tuple[tuple[int, int], ...] = ((0, -1), (1, 0), (0, 1), (-1, 0))
SIZE = 5

Bug = tuple[int, int, int]  # (level, x, y)


def parse(lines: list[str]) -> set[Bug]:
    return {
        (0, x, y)
        for y, line in enumerate(lines)
        for x, symbol in enumerate(line)
        if symbol == "#"
    }


def neighbours(level: int, x: int, y: int) -> Iterator[Bug]:
    for o_x, o_y in OFFSETS:
        n_x, n_y = x + o_x, y + o_y
        if 0 <= n_x < SIZE and 0 <= n_y < SIZE:
            yield level, n_x, n_y


def step(bugs: set[Bug]) -> set[Bug]:
    counts = Counter(n for bug in bugs for n in neighbours(*bug))
    return {
        cell
        for cell, n in counts.items()
        if n == 1 or (n == 2 and cell not in bugs)
    }


def biodiversity(bugs: set[Bug]) -> int:
    return sum(2 ** (y * SIZE + x) for _, x, y in bugs)


def part_one(bugs: set[Bug]) -> int:
    history = [bugs]
    while True:
        next_bugs = step(bugs)
        if next_bugs in history:
            break
        history.append(next_bugs)
        bugs = next_bugs
    return biodiversity(next_bugs)


def part_two(bugs: set[Bug]) -> int:
    return -1


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2019/input_24.txt"
    with open(path, "r") as f:
        data = parse([line.strip() for line in f])

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
