from pathlib import Path

Point = tuple[int, int]


def find(label: str, data: list[str]) -> int:
    return next(i for i, s in enumerate(data) if s.split(" ")[0] == label)


def backtrack(label: str, data: list[str]) -> Point:
    idx = find(label, data)
    entry = data[idx]
    splits = entry.split(" ")
    if "is at" in entry:
        coord = tuple(map(int, splits[-1].split(",")))
        assert len(coord) == 2
        return coord
    if "from" in entry:
        coord = tuple(map(int, splits[2].split(",")))
        assert len(coord) == 2
        other = backtrack(splits[-1], data)
        return (coord[0] + other[0], coord[1] + other[1])
    else:
        assert "between" in entry
        left = backtrack(splits[3], data)
        right = backtrack(splits[5], data)
        return ((left[0] + right[0]) // 2, (left[1] + right[1]) // 2)


def part_one(data: list[str]) -> int:
    print(backtrack("SHOVEL", data))
    return 0


def part_two(_: list[str]) -> int:
    return 0


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_07.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
