from pathlib import Path

OFFSETS: tuple[tuple[int, int], ...] = ((0, -1), (1, 0), (0, 1), (-1, 0))


def count(map: list[list[str]], x: int, y: int, symbol: str) -> int:
    result = 0
    for o_x, o_y in OFFSETS:
        if x + o_x < 0 or x + o_x >= len(map[0]):
            continue
        if y + o_y < 0 or y + o_y >= len(map):
            continue
        if map[y + o_y][x + o_x] == symbol:
            result += 1
    return result


def step(map: list[list[str]]) -> list[list[str]]:
    result: list[list[str]] = [[]]
    for y in range(len(map)):
        for x in range(len(map[0])):
            curr = map[y][x]
            if curr == "#":
                if count(map, x, y, "#") == 1:
                    result[-1].append("#")
                else:
                    result[-1].append(".")
            else:
                assert curr == "."
                if count(map, x, y, "#") in (1, 2):
                    result[-1].append("#")
                else:
                    result[-1].append(".")
        if y + 1 < len(map):
            result.append([])
    return result


def biodiversity(map: list[list[str]]) -> int:
    result = 0
    factor = 1
    for y in range(len(map)):
        for x in range(len(map[0])):
            if map[y][x] == "#":
                result += factor
            factor *= 2
    return result


def part_one(map: list[list[str]]) -> int:
    history = [map]
    while True:
        next_map = step(map)
        if next_map in history:
            break
        history.append(next_map)
        map = next_map
    return biodiversity(next_map)


def part_two(map: list[list[str]]) -> int:
    return -1


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2019/input_24.txt"
    data = []
    with open(path, "r") as f:
        while x := f.readline():
            data.append(list(x.strip()))

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
