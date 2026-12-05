from itertools import product
from pathlib import Path


def apply(rule: str, x: int) -> int:
    if not rule:
        return x
    if rule == "[bksp]":
        return x // 10
    if rule == "[oct]":
        return int(f"{x:o}")
    if rule[1] == "*":
        return x * int(rule[2:-1])
    if rule[1] == "/":
        return x // int(rule[2:-1])
    if "->" in rule:
        splits = rule.split("->")
        before = splits[0][1:]
        after = splits[1][:-1]
        return int(str(x).replace(before, after))
    return 10 * x + int(rule[1:-1])


def apply_two(rule: str, x: int) -> int:
    y = apply(rule, x)
    if y >= 10_000:
        return x
    return y


def part_one(rules: list[str]) -> int:
    rules.append("")
    reachable: set[int] = set()
    for c in product(rules, repeat=3):
        x = 0
        for rule in c:
            x = apply(rule, x)
        reachable.add(x)
    return sum(reachable)


def part_two(rules: list[str]) -> int:
    reachable: set[int] = {0}
    new_reachable: set[int] = {0}
    while new_reachable:
        new_reachable = set()
        for x in reachable:
            for rule in rules:
                y = apply_two(rule, x)
                if y not in reachable:
                    new_reachable.add(y)
        reachable.update(new_reachable)
    return sum(reachable)


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_05.txt"
    with open(path, "r") as f:
        data = f.read().split()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
