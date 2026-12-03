from collections import Counter
from pathlib import Path

PATTERN: str = "roygbv"


def distances() -> dict[tuple[str, str], int]:
    result = {}
    for start in PATTERN:
        for end in PATTERN:
            if start == end:
                result[(start, end)] = len(PATTERN)
                continue
            idx = PATTERN.find(start)
            dist = 0
            while PATTERN[(idx + dist) % len(PATTERN)] != end:
                dist += 1
            result[(start, end)] = dist
    return result


def part_one(data: str) -> int:
    dist = distances()
    result: int = 0
    start = "r"
    for end in data:
        result += dist[(start, end)]
        start = end
    return result


def part_two(data: str) -> int:
    dist = distances()
    c = Counter(data)
    result = 0
    start = "r"
    for end in "rvbgyo":
        if c[end] > 0:
            result += dist[(start, end)] + (c[end] - 1) * len(PATTERN)
            start = end
    return result


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_02.txt"
    with open(path, "r") as f:
        data = f.read().strip()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
