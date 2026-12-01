from collections import Counter
from math import prod
from pathlib import Path


def part_one(data: list[int]) -> int:
    c = Counter(data)
    return prod(value for value, _ in c.most_common(3))


def part_two(data: list[int]) -> int:
    c = Counter(data)
    return prod(value for value, _ in c.most_common()[:-4:-1])


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_01.txt"
    with open(path, "r") as f:
        data = list(map(int, f.read().splitlines()))

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
