from pathlib import Path

Point = tuple[int, int]
Instruction = tuple[str, int, str]


def prepare(data: str) -> list[Instruction]:
    result: list[Instruction] = []

    def prepare_entry(entry: str) -> Instruction:
        parts = entry.split(" ")
        return (parts[0], int(parts[1]), parts[2][1:-1])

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


def walk(pos: Point, instruction: Instruction) -> list[Point]:
    o_x, o_y = offset(instruction[0])
    path = []
    for _ in range(instruction[1]):
        pos = (pos[0] + o_x, pos[1] + o_y)
        path.append(pos)
    return path


def part_one(instructions: list[Instruction]) -> int:
    positions = [(0, 0)]
    for instruction in instructions:
        positions += walk(positions[-1], instruction)
    boundary: set[Point] = set(positions)

    # Cells on the trench that connect to the cell directly above them.
    # Crossing exactly these while scanning a row flips inside/outside, which
    # handles horizontal runs and corners (L/J vs F/7) correctly.
    connects_up: set[Point] = set()
    for a, b in zip(positions, positions[1:] + positions[:1]):
        if a[0] == b[0] and a[1] != b[1]:
            connects_up.add(max(a, b, key=lambda p: p[1]))

    min_x = min(p[0] for p in boundary)
    max_x = max(p[0] for p in boundary)
    min_y = min(p[1] for p in boundary)
    max_y = max(p[1] for p in boundary)

    count: int = 0
    for y in range(min_y, max_y + 1):
        inside = False
        for x in range(min_x, max_x + 1):
            if (x, y) in boundary:
                count += 1
                if (x, y) in connects_up:
                    inside = not inside
            elif inside:
                count += 1
    return count


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2023/input_18.txt"
    with open(path, "r") as f:
        instructions = prepare(f.read())
    print(f"Part One: {part_one(instructions)}")
    # print(f"Part Two: {part_two(data)}")
