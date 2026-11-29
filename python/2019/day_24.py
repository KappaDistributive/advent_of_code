from collections import Counter
from collections.abc import Callable, Iterator
from pathlib import Path

OFFSETS: tuple[tuple[int, int], ...] = ((0, -1), (1, 0), (0, 1), (-1, 0))
SIZE = 5
CENTRE = SIZE // 2

Bug = tuple[int, int, int]  # (level, x, y); level + 1 is the inner grid
Neighbours = Callable[[int, int, int], Iterator[Bug]]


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


def recursive_neighbours(level: int, x: int, y: int) -> Iterator[Bug]:
    for o_x, o_y in OFFSETS:
        n_x, n_y = x + o_x, y + o_y
        if not (0 <= n_x < SIZE and 0 <= n_y < SIZE):
            # off the edge: the tile next to the centre of the outer grid
            yield level - 1, CENTRE + o_x, CENTRE + o_y
        elif (n_x, n_y) == (CENTRE, CENTRE):
            # into the centre: the inner grid's edge facing us
            for i in range(SIZE):
                if o_x == 0:
                    yield level + 1, i, 0 if o_y == 1 else SIZE - 1
                else:
                    yield level + 1, 0 if o_x == 1 else SIZE - 1, i
        else:
            yield level, n_x, n_y


def step(bugs: set[Bug], neighbours: Neighbours = neighbours) -> set[Bug]:
    counts = Counter(n for bug in bugs for n in neighbours(*bug))
    return {
        cell for cell, n in counts.items() if n == 1 or (n == 2 and cell not in bugs)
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


def part_two(bugs: set[Bug], minutes: int = 200) -> int:
    bugs = {bug for bug in bugs if bug[1:] != (CENTRE, CENTRE)}
    for _ in range(minutes):
        bugs = step(bugs, recursive_neighbours)
    return len(bugs)


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2019/input_24.txt"
    with open(path, "r") as f:
        data = parse([line.strip() for line in f])

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
