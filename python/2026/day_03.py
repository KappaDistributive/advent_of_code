from pathlib import Path


def part_one(data: list[str]) -> int:
    width: int = len(data[0])
    height: int = len(data)
    count: int = 0

    for y in range(width):
        for x in range(height):
            upper_left = data[y][x]
            if upper_left != "#":
                continue
            for stride in range(1, min(height - y, width - x)):
                if data[y][x + stride] != "#":
                    continue
                if data[y + stride][x] == "#" and data[y + stride][x + stride] == "#":
                    count += 1

    return count


def part_two(data: list[str]) -> int:
    """
    We have an offset (o_x, o_y) and a starting point (s_x, s_y).
    We have to check that all 3 points are reachable via the offset and its 90° rotation (-o_y, o_x).
    * (s_x + o_x, s_y + o_y)
    * (s_x - o_y, s_y + o_x)
    * (s_x + o_x - o_y, s_y + o_y + o_x)

    ....#..
    .......
    #......
    .......
    ......#
    .......
    ..#....

    Offsets may be negative.
    To avoid multi-counts, we keep track of a set of all identified corners in a uniform order.
    """
    width: int = len(data[0])
    height: int = len(data)
    corners: set[tuple[int, ...]] = set()

    for y in range(width):
        for x in range(height):
            upper_left = data[y][x]
            if upper_left != "#":
                continue
            for o_x in range(-width + 1, width):
                for o_y in range(-height + 1, height):
                    if o_x == 0 and o_y == 0:
                        continue
                    p0 = (x, y)
                    p1 = (x + o_x, y + o_y)
                    p2 = (x - o_y, y + o_x)
                    p3 = (x + o_x - o_y, y + o_y + o_x)
                    if all(
                        0 <= p[0] < width and 0 <= p[1] < height for p in (p1, p2, p3)
                    ) and all(data[p[1]][p[0]] == "#" for p in (p1, p2, p3)):
                        code = tuple(z for c in sorted((p0, p1, p2, p3)) for z in c)
                        corners.add(code)
    return len(corners)


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_03.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
