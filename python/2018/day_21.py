from pathlib import Path

from device import OPCODES, Instruction, Registers


def parse(data: list[str]) -> tuple[int, list[Instruction]]:
    ip_reg = int(data[0].split()[1])
    program: list[Instruction] = []
    for line in data[1:]:
        if not line:
            continue
        parts = line.split()
        program.append((parts[0], int(parts[1]), int(parts[2]), int(parts[3])))
    return ip_reg, program


def run(
    ip_reg: int,
    program: list[Instruction],
    registers: Registers,
    stop_at: int | None = None,
) -> Registers:
    instruction_pointer = 0
    while 0 <= instruction_pointer < len(program):
        if instruction_pointer == stop_at:
            break
        registers[ip_reg] = instruction_pointer
        name, a, b, c = program[instruction_pointer]
        OPCODES[name](registers, a, b, c)
        instruction_pointer = registers[ip_reg] + 1
    return registers


def sum_of_divisors(n: int) -> int:
    total = 0
    i = 1
    while i * i <= n:
        if n % i == 0:
            total += i
            if i != n // i:
                total += n // i
        i += 1
    return total


def part_one(data: list[str]) -> int:
    ip_reg, program = parse(data)
    # The exit condition for the program is when register 0 equals register 3.
    # The program will halt when this condition is met. Therefore, we can
    # return the value in register 3, which is the value that register 0
    # must equal for the program to halt.
    registers = run(ip_reg, program, [0] * 6, 28)
    return registers[3]


def part_two(data: list[str]) -> int:
    _, program = parse(data)
    # Decompiled, instructions 6-27 form a hash loop: register 1 is seeded from
    # the previous register 3, then consumed one byte at a time (instructions
    # 17-25 are just a slow `r1 //= 256`). Every time register 1 drops below
    # 256, register 3 is compared to register 0 at instruction 28. The sequence
    # of compared values eventually cycles; the last new value before the
    # cycle is the one that makes the program run the longest while halting.
    seed = program[7][1]
    multiplier = program[11][2]
    seen: set[int] = set()
    last = 0
    r3 = 0
    while True:
        r1 = r3 | 0x10000
        r3 = seed
        while True:
            r3 = (((r3 + (r1 & 0xFF)) & 0xFFFFFF) * multiplier) & 0xFFFFFF
            if r1 < 256:
                break
            r1 //= 256
        if r3 in seen:
            return last
        seen.add(r3)
        last = r3


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2018/input_21.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()
    print(f"Part one: {part_one(data)}")
    print(f"Part two: {part_two(data)}")
