from pathlib import Path

COLORS: str = "roygbv"


def legal(barcode: str, instructions: str) -> bool:
    candidate = instructions * ((len(barcode) // len(instructions)) + 1)
    assert len(candidate) >= len(barcode)
    for idx in range(len(barcode)):
        if barcode[idx] != "?" and barcode[idx] != candidate[idx]:
            return False
    return True


def solve(barcode: str) -> str:
    return ""


def part_one(data: list[str]) -> int:
    result: int = 0
    for barcode in data:
        print(f"Working on barcode: {barcode}")
        candidates: set[str] = set(COLORS)
        searching: bool = True
        while searching:
            for instruction in candidates:
                if legal(barcode, instruction):
                    print(f"{barcode} -> {instruction} ({len(instruction)})")
                    searching = False
                    result += len(instruction)
                    break
            if searching:
                new_candidates: set[str] = set()
                for instruction in candidates:
                    for color in COLORS:
                        new_candidates.add(instruction + color)
                candidates = new_candidates
    return result


def part_two(data: list[str]) -> int:
    return 2


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_04.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
