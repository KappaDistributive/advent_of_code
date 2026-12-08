from math import isqrt
from pathlib import Path


def parse(data: str) -> tuple[str, int, int]:
    lines = data.splitlines()
    assert len(lines) == 3
    seed = lines[0].split(" ")[1]
    pw_start = int(lines[1].split(" ")[2])
    pw_length = int(lines[2].split(" ")[2])
    return seed, pw_start, pw_length


def expand(data: str, step: int) -> str:
    section = data[step - 1 : step + step - 1]
    return data + section[::-1]


def part_one(seed: str, pw_start, pw_length: int) -> str:
    buffer = seed
    step = 1
    while len(buffer) < pw_start + pw_length:
        buffer = expand(buffer, step)
        step += 1
    return buffer[pw_start - 1 : pw_start + pw_length - 1]


def char_at(seed: str, pos: int) -> str:
    """
    Incrementally trace back where `pos` came from until it sits within the seed.
    """
    n = len(seed)
    while pos >= n:
        s = (isqrt(8 * (pos - n) + 1) - 1) // 2 + 1
        start = n + s * (s - 1) // 2
        pos = (s - 1) + (s - 1 - (pos - start))
    return seed[pos]


def part_two(seed: str, pw_start, pw_length: int) -> str:
    pw_start += 100000000000000
    return "".join(
        char_at(seed, p) for p in range(pw_start - 1, pw_start + pw_length - 1)
    )


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_08.txt"
    with open(path, "r") as f:
        seed, pw_start, pw_length = parse(f.read())

    print(f"Part One: {part_one(seed, pw_start, pw_length)}")
    print(f"Part Two: {part_two(seed, pw_start, pw_length)}")
