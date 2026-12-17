from math import inf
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


Interval = tuple[float, float]  # inclusive bounds; ±inf for unbounded ends


def merge(intervals: list[Interval]) -> list[Interval]:
    result: list[Interval] = []
    for lo, hi in sorted(intervals):
        if result and lo <= result[-1][1] + 1:
            result[-1] = (result[-1][0], max(result[-1][1], hi))
        else:
            result.append((lo, hi))
    return result


def preimage(instruction: Instruction, intervals: list[Interval]) -> list[Interval]:
    conditional = instruction.conditional
    applies: Interval
    skips: list[Interval]
    if conditional.trivial:
        applies, skips = (-inf, inf), []
    elif conditional.greater:
        applies, skips = (conditional.comparator + 1, inf), [
            (-inf, conditional.comparator)
        ]
    else:
        applies, skips = (-inf, conditional.comparator - 1), [
            (conditional.comparator, inf)
        ]

    result: list[Interval] = []
    for a, b in intervals:
        # Values for which the condition fails are passed through unchanged.
        for lo, hi in skips:
            if max(a, lo) <= min(b, hi):
                result.append((max(a, lo), min(b, hi)))
        # Values for which the condition holds are transformed: invert the map.
        if instruction.invert:
            src = (instruction.delta - b, instruction.delta - a)
        else:
            src = (a - instruction.delta, b - instruction.delta)
        lo, hi = max(src[0], applies[0]), min(src[1], applies[1])
        if lo <= hi:
            result.append((lo, hi))
    return merge(result)


def acceptable_inputs(instructions: list[Instruction], target: int) -> list[Interval]:
    intervals: list[Interval] = [(target, target)]
    for instruction in reversed(instructions):
        intervals = preimage(instruction, intervals)
    return intervals


def part_two(data: list[str]) -> int:
    instructions = parse(data)
    return int(sum(hi - lo + 1 for lo, hi in acceptable_inputs(instructions, 2026)))


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_11.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
