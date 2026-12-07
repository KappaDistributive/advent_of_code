from math import gcd
from pathlib import Path

Point = tuple[int, int]
Row = dict[str | None, int]


def equations(data: list[str], axis: int) -> list[Row]:
    """Each line maps to sparse row {var: coeff, None: const}
    which represent the linear equationsum(coeff*var) == const."""
    result: list[Row] = []
    for entry in data:
        s = entry.split(" ")
        if "is at" in entry:
            result.append({s[0]: 1, None: int(s[-1].split(",")[axis])})
        elif "from" in entry:  # A - B = d
            result.append({s[0]: 1, s[-1]: -1, None: int(s[2].split(",")[axis])})
        else:  # 2A - B - C = 0
            row = {s[0]: 2, None: 0}
            for o in (s[3], s[5]):
                row[o] = row.get(o, 0) - 1
            result.append(row)
    return result


def eliminate(row: Row, prow: Row, var: str) -> Row:
    """Integer combination of row and prow that cancels var in row."""
    p, f = prow[var], row[var]
    out = {k: p * row.get(k, 0) - f * prow.get(k, 0) for k in row.keys() | prow.keys()}
    out = {k: v for k, v in out.items() if k is None or v != 0}
    g = gcd(*out.values())
    return {k: v // g for k, v in out.items()} if g > 1 else out


def solve_axis(label: str, data: list[str], axis: int) -> int:
    pivots: dict[str, Row] = {}  # var -> row where var is the only pivot var
    for row in equations(data, axis):
        for var, prow in pivots.items():  # eliminate existing pivots
            if var in row:
                row = eliminate(row, prow, var)
        var = next((k for k in row if k is not None and row[k] != 0), None)
        if var is None:
            assert row[None] == 0, "inconsistent input"
            continue
        for pvar, prow in pivots.items():  # back-substitute new pivot
            if var in prow:
                pivots[pvar] = eliminate(prow, row, var)
        pivots[var] = row
    row = pivots[label]
    assert set(row) == {label, None}, f"{label} is not uniquely determined"
    return row[None] // row[label]


def solve(label: str, data: list[str]) -> Point:
    return solve_axis(label, data, 0), solve_axis(label, data, 1)


def part_one(data: list[str]) -> tuple[int, int]:
    return solve("SHOVEL", data)


def part_two(data: list[str]) -> tuple[int, int]:
    return solve("X", data)


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_07.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
