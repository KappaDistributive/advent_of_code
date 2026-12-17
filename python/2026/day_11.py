from pathlib import Path


class Conditional:

    def __init__(self, data: str):
        self.trivial: bool = not ("if" in data)
        self.greater: bool = ">" in data
        if not self.trivial and not self.greater:
            assert "<" in data, data
        self.comparator = 0
        if not self.trivial:
            self.comparator = int(data.split(" ")[-1])

    def __call__(self, value: int) -> bool:
        if self.trivial:
            return True
        if self.greater:
            return value > self.comparator
        return value < self.comparator

    def __str__(self) -> str:
        if self.trivial:
            return ""
        pieces: list[str] = ["acc"]
        if self.greater:
            pieces.append(">")
        else:
            pieces.append("<")
        pieces.append(str(self.comparator))
        return " ".join(pieces)


def extract(data: str) -> int:
    splits = data.split(" ")
    value: int = 0

    for entry in splits:
        if all(x in "-0123456789" for x in entry):
            value = int(entry)
            break
    return value


class Instruction:

    def __init__(self, data: str):
        self.delta: int = extract(data)
        self.invert: bool = "-acc" in data or "- acc" in data
        self.conditional = Conditional(data)

    def __str__(self) -> str:
        pieces: list[str] = ["acc = "]
        if self.invert:
            pieces.append("-acc +")
        else:
            pieces.append("acc +")
        pieces.append(str(self.delta))
        pieces.append(str(self.conditional))
        return " ".join(pieces)

    def __call__(self, value: int) -> int:
        if not self.conditional(value):
            return value
        if self.invert:
            value = -value
        return value + self.delta


def parse(data: list[str]) -> list[Instruction]:
    result: list[Instruction] = []
    for entry in data:
        result.append(Instruction(entry))
    return result


def part_one(data: list[str]) -> int:
    instructions = parse(data)
    value: int = 2026
    for instruction in instructions:
        value = instruction(value)

    return value


def part_two(_: list[str]) -> int:
    return 0


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_11.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
