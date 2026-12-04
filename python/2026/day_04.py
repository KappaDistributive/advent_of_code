from pathlib import Path

COLORS: str = "roygbv"


def legal(barcode: str, instructions: str) -> bool:
    candidate = instructions * ((len(barcode) // len(instructions)) + 1)
    assert len(candidate) >= len(barcode)
    for idx in range(len(barcode)):
        if barcode[idx] != "?" and barcode[idx] != candidate[idx]:
            return False
    return True


def build(barcode: str, length: int) -> str | None:
    """
    Returns an instruction of length `length` that generates `barcode`.
    If no such instruction exists, returns `None`.
    """
    slots: list[str | None] = [None] * length
    for idx, color in enumerate(barcode):
        if color == "?":
            continue
        slot = slots[idx % length]
        if slot is None:
            slots[idx % length] = color
        elif slot != color:
            return None
    return "".join(slot or COLORS[0] for slot in slots)


def solve(barcode: str) -> str:
    for length in range(1, len(barcode) + 1):
        instruction = build(barcode, length)
        if instruction is not None:
            assert legal(barcode, instruction)
            return instruction
    raise ValueError(f"no instruction fits {barcode}")


def part_one(data: list[str]) -> int:
    result: int = 0
    for barcode in data:
        result += len(solve(barcode))
    return result


def part_two(data: list[str]) -> int:
    barcode = "".join(data)
    return len(solve(barcode))


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_04.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
