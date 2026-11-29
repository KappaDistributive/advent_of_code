from pathlib import Path

Point = tuple[int, int]
Instruction = tuple[str, int]


def prepare(data: str, part_two: bool = False) -> list[Instruction]:
    result: list[Instruction] = []

    def prepare_entry(entry: str) -> Instruction:
        parts = entry.split(" ")
        if part_two:
            match v := parts[2][-2]:
                case "0":
                    direction = "R"
                case "1":
                    direction = "D"
                case "2":
                    direction = "L"
                case "3":
                    direction = "U"
                case _:
                    raise ValueError(f"Invalid direction: {v}")
            return (direction, int(parts[2][2:-2], 16))
        else:
            return (parts[0], int(parts[1]))

    for row in data.split("\n"):
        if row.strip():
            result.append(prepare_entry(row))
    return result


def offset(direction: str) -> Point:
    match direction:
        case "U":
            return (0, -1)
        case "R":
            return (1, 0)
        case "D":
            return (0, 1)
        case "L":
            return (-1, 0)
        case _:
            raise RuntimeError(f"Invalid direction: {direction}")


def solve(instructions: list[Instruction]) -> int:
    # Shoelace formula over the corner points gives the polygon area through
    # the cell centres; Pick's theorem then adds the outer half of the trench.
    x = y = 0
    twice_area = 0
    perimeter = 0
    for direction, steps in instructions:
        dx, dy = offset(direction)
        nx, ny = x + dx * steps, y + dy * steps
        twice_area += x * ny - nx * y
        perimeter += steps
        x, y = nx, ny
    return abs(twice_area) // 2 + perimeter // 2 + 1


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2023/input_18_mock.txt"
    with open(path, "r") as f:
        data = f.read()
    print(f"Part One: {solve(prepare(data))}")
    print(f"Part Two: {solve(prepare(data, True))}")
