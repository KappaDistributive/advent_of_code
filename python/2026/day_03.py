from pathlib import Path


def part_one(data: list[str]) -> int:
    width: int = len(data[0])
    height: int = len(data)
    count: int = 0

    for y in range(width):
        for x in range(height):
            upper_left = data[y][x]
            if upper_left != '#':
                continue
            for stride in range(1, min(height - y, width - x)):
                if data[y][x + stride] != '#':
                    continue
                if data[y + stride][x] == '#' and data[y + stride][x + stride] == '#':
                    count += 1

    return count
    

def part_two(_: list[str]) -> int:
    return 0

if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_03.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
